(in-package #:concurrency-protocol/conformance)

;;; The kernel, the scheduler hook and THREAD-SLEEP. "The host" is the stack
;;; that calls RUN-SCHEDULER: here, the one that runs these tests.

(defvar *early-lock* (make-lock :name "made at load"))
(defvar *early-semaphore* (make-semaphore :name "made at load" :count 1))
(defvar *early-condition-variable* (make-condition-variable :name "made at load"))

(defun end-other-threads ()
  "Other cases leave threads that still wait for a timeout."
  (dolist (thread (remove (current-thread) (all-threads)))
    (destroy-thread thread))
  (run-scheduler))

(defmacro with-fibers (&body body)
  "Run BODY under the fiber kernel, else skip. Every thread must be gone after it."
  `(if (fibersp)
       (progn (end-other-threads)
         ,@body
         (ok (eq (run-scheduler) :idle) "no thread is left"))
       (skip "this kernel's threads run by themselves")))

(defun thread-calling (function &rest args)
  (make-thread (lambda () (apply function args)) :name "conformance fiber"))

(defun status-list ()
  (multiple-value-list (scheduler-status)))

;;; Which kernel

(deftest features-name-the-kernel
  (let ((features (concurrency-features)))
    (ok (member (concurrency-kernel) '(:threads :fibers)))
    (ok (eq (getf features :kernel) (concurrency-kernel)))
    (ok (equal (loop for key in '(:parallelism :preemption :interrupts :host-bindings
                                  :unhandled-signal)
                     collect (getf features key :missing))
               (if (fibersp)
                   '(nil nil :at-switch :visible :fails)
                   '(t t :any-time :hidden :returns))))))

(deftest select-the-kernel-in-use
  (let ((kernel (concurrency-kernel)))
    (ok (eq (select-concurrency-kernel kernel) kernel))
    (ok (eq (concurrency-kernel) kernel))
    (ok (signals (select-concurrency-kernel :coroutines) 'type-error))))

(deftest objects-made-before-the-kernel-was-chosen-work
  ;; a library makes its locks at load, often in another process
  (ok (eq (join-thread (thread-calling (lambda () (with-lock (*early-lock*) :locked)))
                       :timeout *long*)
          :locked))
  (call-while-held *early-lock*
                   (lambda (holder)
                     (declare (ignore holder))
                     (ng (acquire-lock *early-lock* :wait nil))))
  (ok (wait-on-semaphore *early-semaphore* :timeout 0) "the permit it was made with")
  (ng (wait-on-semaphore *early-semaphore* :timeout 0))
  (signal-semaphore *early-semaphore*)
  (ok (= (semaphore-count *early-semaphore*) 1))
  (ng (with-lock (*early-lock*)
        (condition-wait *early-condition-variable* *early-lock* :timeout 0.01))))

;;; THREAD-SLEEP

(deftest thread-sleep-sleeps
  (multiple-value-bind (value seconds) (timed (thread-sleep 0.05))
    (ok (null value))
    (ok (<= 0.045 seconds 5)))
  (ok (null (thread-sleep 0)))
  (ok (signals (thread-sleep -1) 'type-error))
  (ok (signals (thread-sleep nil) 'type-error)))

(deftest sleeping-threads-sleep-side-by-side
  (multiple-value-bind (values seconds)
      (timed (join-all (loop repeat 10 collect (thread-calling (lambda () (thread-sleep 0.2) 1)))))
    (ok (= (reduce #'+ values) 10))
    (ok (< seconds 1.5) "ten sleeps of 0.2 s take far less than 2 s")))

;;; The hook where threads need no host

(deftest native-threads-need-no-scheduler
  (if (fibersp)
      (skip "the fiber kernel has one")
      (let* ((go (make-semaphore))
             (thread (thread-calling (lambda () (wait-on-semaphore go :timeout *long*)))))
        (ok (equal (multiple-value-list (run-scheduler)) '(:native nil)))
        (ok (equal (multiple-value-list (run-scheduler :time-limit 0)) '(:native nil)))
        (ok (equal (status-list) '(:native nil)))
        (signal-semaphore go)
        (ok (join-thread thread :timeout *long*)))))

(deftest run-scheduler-checks-the-limit
  (ok (signals (run-scheduler :time-limit -1) 'type-error))
  (ok (signals (run-scheduler :time-limit :soon) 'type-error)))

;;; The hook of the fiber kernel

(deftest a-new-thread-waits-for-the-scheduler
  (with-fibers
    (ok (equal (status-list) '(:idle nil)))
    (let* ((ran nil)
           (thread (thread-calling (lambda () (setf ran t) :value))))
      (ng ran "MAKE-THREAD does not switch")
      (ok (thread-alive-p thread))
      (ok (equal (status-list) '(:runnable nil)))
      (ng ran "SCHEDULER-STATUS runs nothing")
      (ok (equal (multiple-value-list (run-scheduler)) '(:idle nil)))
      (ok ran)
      (ng (thread-alive-p thread))
      (ok (eq (join-thread thread) :value)))))

(deftest a-parked-thread-resumes-in-a-later-run
  ;; the shape of a request: a later message from the host brings the answer
  (with-fibers
    (let* ((answer (make-semaphore))
           (log '())
           (thread (thread-calling (lambda ()
                                     (push :asked log)
                                     (wait-on-semaphore answer)
                                     (push :answered log)
                                     :done))))
      (ok (equal (multiple-value-list (run-scheduler)) '(:parked nil)))
      (ok (equal log '(:asked)))
      (ok (equal (multiple-value-list (run-scheduler)) '(:parked nil)) "nothing to do")
      (signal-semaphore answer)
      (ok (equal log '(:asked)) "a wake-up does not switch")
      (ok (equal (status-list) '(:runnable nil)))
      (ok (eq (run-scheduler) :idle))
      (ok (equal log '(:answered :asked)))
      (ok (eq (join-thread thread) :done)))))

(deftest the-scheduler-tells-the-next-deadline
  (with-fibers
    (let ((early (thread-calling (lambda () (thread-sleep 0.1) :early)))
          (late (thread-calling (lambda () (wait-on-semaphore (make-semaphore) :timeout 30)))))
      (multiple-value-bind (status seconds) (run-scheduler)
        (ok (eq status :waiting))
        (ok (typep seconds '(real (0) 0.1)) "the earliest one, in seconds from now"))
      (sleep 0.12)
      (ok (equal (status-list) '(:runnable nil)) "due")
      (multiple-value-bind (status seconds) (run-scheduler)
        (ok (eq status :waiting))
        (ok (< 20 seconds 30)))
      (ng (thread-alive-p early))
      (destroy-thread late)
      (ok (eq (run-scheduler) :idle)))))

(deftest threads-take-turns-in-order
  (with-fibers
    (let ((turns '()))
      (dotimes (i 3)
        (thread-calling (lambda (i) (loop repeat 3 do (push i turns) (thread-yield))) i))
      (run-scheduler)
      (ok (equal (reverse turns) '(0 1 2 0 1 2 0 1 2))))))

(deftest a-time-limit-returns-to-the-host
  (with-fibers
    (let* ((stop nil)
           (count 0)
           (thread (thread-calling (lambda ()
                                     (loop until stop do (incf count) (thread-yield))
                                     :stopped))))
      (multiple-value-bind (status seconds) (timed (run-scheduler :time-limit 0.05))
        (ok (eq status :runnable))
        (ok (<= 0.045 seconds 2)))
      (ok (equal (status-list) '(:runnable nil)))
      (let ((before count))
        (ok (equal (multiple-value-list (run-scheduler :time-limit 0)) '(:runnable nil)))
        (ok (> count before) "a limit of 0 still makes progress"))
      (setf stop t)
      (ok (eq (run-scheduler) :idle))
      (ok (eq (join-thread thread) :stopped)))))

(deftest deadlines-pass-while-other-threads-yield
  (with-fibers
    (let* ((slept nil)
           (spinner (thread-calling (lambda ()
                                      (loop with end = (+ (now) *long*)
                                            until (or slept (> (now) end)) do (thread-yield))
                                      slept))))
      (thread-calling (lambda () (thread-sleep 0.02) (setf slept t)))
      (run-scheduler)
      (ok (eq (join-thread spinner) t)))))

(deftest the-host-stays-out-of-a-thread-s-error
  (with-fibers
    (let ((failing (thread-calling (lambda () (error 'conformance-boom))))
          (other (thread-calling (lambda () :fine))))
      (ok (eq (run-scheduler) :idle) "RUN-SCHEDULER does not signal it")
      (ok (eq (join-thread other) :fine))
      (ok (typep (handler-case (join-thread failing)
                   (thread-failed (c) (thread-failed-cause c)))
                 'conformance-boom)))))

(deftest run-scheduler-belongs-to-the-host
  (with-fibers
    (let ((thread (thread-calling (lambda ()
                                    (thread-calling (constantly nil))
                                    (list (scheduler-status)
                                          (handler-case (run-scheduler)
                                            (scheduler-busy () :busy)))))))
      (ok (equal (join-thread thread :timeout *long*) '(:runnable :busy))))))

;;; A wait that nothing can end

(defun unwakeable-object (function)
  "What the UNWAKEABLE-WAIT that FUNCTION signals names, else :NO-CONDITION."
  (handler-case (progn (funcall function) :no-condition)
    (unwakeable-wait (c) (unwakeable-wait-object c))))

(deftest a-host-wait-that-nothing-can-end-signals
  (with-fibers
    (let ((semaphore (make-semaphore :name "never"))
          (lock (make-lock :name "never"))
          (cv (make-condition-variable :name "never"))
          (stop (make-semaphore)))
      (ok (eq (unwakeable-object (lambda () (wait-on-semaphore semaphore))) semaphore))
      (signal-semaphore semaphore)
      (ok (= (semaphore-count semaphore) 1) "the wait left no waiter behind")
      (with-lock (lock)
        (ok (eq (unwakeable-object (lambda () (condition-wait cv lock))) cv))
        (ok (signals (acquire-lock lock) 'lock-already-owned) "the lock is held again"))
      (let ((holder (thread-calling (lambda () (with-lock (lock) (wait-on-semaphore stop))))))
        (ok (eq (unwakeable-object (lambda () (join-thread holder))) holder))
        (ok (eq (unwakeable-object (lambda () (acquire-lock lock))) lock))
        (ok (eq (unwakeable-object (lambda () (with-lock (lock) :ran))) lock))
        (signal-semaphore stop)
        (ok (join-thread holder))))))

(deftest an-unwakeable-wait-can-be-retried
  (with-fibers
    (let ((semaphore (make-semaphore))
          (times 0))
      (ok (eq t (handler-bind ((unwakeable-wait (lambda (c)
                                                  (declare (ignore c))
                                                  (incf times)
                                                  (signal-semaphore semaphore)
                                                  (invoke-restart 'retry))))
                  (wait-on-semaphore semaphore))))
      (ok (= times 1))
      (ok (= (semaphore-count semaphore) 0)))))

(deftest a-host-wait-runs-the-others-and-waits-for-deadlines
  (with-fibers
    (let ((semaphore (make-semaphore)))
      (thread-calling (lambda () (thread-sleep 0.05) (signal-semaphore semaphore)))
      (multiple-value-bind (value seconds) (timed (wait-on-semaphore semaphore))
        (ok value "a sleeping thread can still end the wait")
        (ok (<= 0.045 seconds 5)))
      (multiple-value-bind (value seconds) (timed (wait-on-semaphore semaphore :timeout 0.05))
        (ng value "a wait with a timeout ends by itself")
        (ok (<= 0.045 seconds 5))))))

(deftest a-thread-may-wait-for-the-host
  ;; no error in the thread: the host may still wake it, in a later run
  (with-fibers
    (let* ((semaphore (make-semaphore))
           (thread (thread-calling (lambda () (wait-on-semaphore semaphore)))))
      (ok (eq (run-scheduler) :parked))
      (ok (thread-alive-p thread))
      (signal-semaphore semaphore)
      (ok (eq (join-thread thread) t)))))

;;; Interrupts act at the next switch

(deftest interrupts-and-destroys-act-in-the-next-run
  (with-fibers
    (let* ((log '())
           (never (make-semaphore))
           (host (current-thread))
           (parked (thread-calling (lambda ()
                                     (unwind-protect (wait-on-semaphore never)
                                       (push :cleaned log)))))
           (unstarted nil))
      (run-scheduler)
      (ok (eq (interrupt-thread parked (lambda () (push (eq (current-thread) parked) log)))
              parked))
      (ok (null log))
      (ok (eq (run-scheduler) :parked) "it goes on waiting afterwards")
      (ok (equal log '(t)))
      (destroy-thread parked)
      (setf unstarted (thread-calling (lambda () (push :ran log))))
      (destroy-thread unstarted)
      (ok (equal log '(t)))
      (ok (eq (run-scheduler) :idle))
      (ok (equal log '(:cleaned t)) "cleanups run; an unstarted thread never does")
      (dolist (thread (list parked unstarted))
        (ok (signals (join-thread thread) 'thread-failed)))
      ;; a thread interrupts itself at once, and the host when it runs again
      (setf log '())
      (thread-calling (lambda ()
                        (interrupt-thread (current-thread) (lambda () (push :self log)))
                        (push :after log)
                        (interrupt-thread host (lambda ()
                                                 (push (eq (current-thread) host) log)))
                        (push :later log)))
      (run-scheduler)
      (ok (equal log '(t :later :after :self))))))

(deftest an-interrupt-may-wait-itself
  ;; and the wait it interrupts still sees its wake-up
  (with-fibers
    (flet ((waiter-with-interrupt (semaphore other log)
             (let ((target (current-thread)))
               (thread-calling (lambda ()
                                 (interrupt-thread target
                                                   (lambda ()
                                                     (funcall log (wait-on-semaphore other))))
                                 (signal-semaphore semaphore)
                                 (thread-yield)
                                 (thread-sleep 0.01)
                                 (signal-semaphore other)))
               (wait-on-semaphore semaphore))))
      (let* ((log '())
             (log-it (lambda (value) (push value log))))
        (ok (eq t (waiter-with-interrupt (make-semaphore) (make-semaphore) log-it)) "the host")
        (ok (eq t (join-thread (thread-calling #'waiter-with-interrupt
                                               (make-semaphore) (make-semaphore) log-it)))
            "a thread")
        (ok (equal log '(t t)))))))

(deftest a-destroy-ends-a-loop-that-yields
  (with-fibers
    (multiple-value-bind (leaks stuck)
        (destroy-mid-loop-leaks
         100 (lambda (lock) (with-lock (lock) (thread-yield))))
      (ok (zerop leaks) "every lock free after the join")
      (ok (zerop stuck) (format nil "~D destroys missed" stuck)))))

;;; Bindings

(deftest threads-keep-their-bindings-across-switches
  (with-fibers
    (let ((seen '()))
      (flet ((body (value)
               (let ((*probe* value))
                 (thread-yield)
                 (push (eq *probe* value) seen)
                 (setf *probe* (list value))
                 (thread-sleep 0.01)
                 (push (equal *probe* (list value)) seen))))
        (dolist (value '(:a :b :c)) (thread-calling #'body value)))
      (join-thread (thread-calling (lambda () (push (eq *probe* :global) seen))))
      (loop while (eq (run-scheduler) :waiting) do (sleep 0.005))
      (ok (equal seen '(t t t t t t t)))
      (ok (eq *probe* :global)))))

;;; Changing the kernel

(deftest the-kernel-cannot-change-under-live-threads
  (with-fibers
    (let* ((stop (make-semaphore))
           (thread (thread-calling (lambda () (wait-on-semaphore stop)))))
      (ok (eq (handler-case (select-concurrency-kernel :threads)
                (kernel-not-available (c) (kernel-not-available-kernel c)))
              :threads))
      (ok (eq (concurrency-kernel) :fibers))
      (ok (eq (select-concurrency-kernel :fibers) :fibers) "no change is no error")
      (signal-semaphore stop)
      (ok (join-thread thread)))))
