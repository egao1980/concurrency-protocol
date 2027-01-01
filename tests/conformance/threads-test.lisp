(in-package #:concurrency-protocol/conformance)

;;; make-thread, join-thread

(deftest make-thread-returns-a-thread
  (let ((thread (make-thread (lambda () :done) :name "conformance make")))
    (ok (threadp thread))
    (ok (typep thread 'thread))
    (ng (threadp 42))
    (ok (eq (join-thread thread :timeout *long*) :done))))

(deftest make-thread-accepts-a-function-name
  (ok (eql (join-thread (make-thread 'forty-two) :timeout *long*) 42)))

(deftest make-thread-checks-its-arguments
  (ok (signals (make-thread 42) 'type-error))
  (ok (signals (make-thread (lambda () t) :name 42) 'type-error)))

(deftest join-thread-returns-all-values
  (ok (equal (multiple-value-list
              (join-thread (make-thread (lambda () (values 1 2 3))) :timeout *long*))
             '(1 2 3)))
  (ok (equal (multiple-value-list
              (join-thread (make-thread (lambda () (values))) :timeout *long*))
             '())))

(deftest join-thread-twice-returns-the-same-values
  (let ((thread (make-thread (lambda () (values :a (list 1 2))))))
    (let ((first (multiple-value-list (join-thread thread :timeout *long*)))
          (second (multiple-value-list (join-thread thread :timeout *long*))))
      (ok (equal first '(:a (1 2))))
      (ok (eq (second first) (second second)) "the same objects"))))

(deftest join-thread-from-several-threads
  (let* ((gate (make-semaphore))
         (target (make-thread (lambda () (wait-on-semaphore gate :timeout *long*) :target)
                              :name "conformance join target"))
         (joiners (start-threads (lambda (i)
                                   (declare (ignore i))
                                   (join-thread target :timeout *long*)))))
    (thread-sleep 0.05)
    (signal-semaphore gate)
    (ok (equal (join-all joiners) (make-list *threads* :initial-element :target)))))

(deftest join-thread-without-timeout-waits
  (let ((thread (make-thread (lambda () (thread-sleep 0.2) :late))))
    (multiple-value-bind (value seconds) (timed (join-thread thread))
      (ok (eq value :late))
      (ok (>= seconds 0.15)))))

;;; join-thread: errors and timeouts

(define-condition conformance-boom (error)
  ((n :initarg :n :reader conformance-boom-n)))

(deftest join-thread-signals-thread-failed
  (let* ((cause (make-condition 'conformance-boom :n 42))
         (thread (make-thread (lambda () (error cause)) :name "conformance failing"))
         (c (handler-case (progn (join-thread thread :timeout *long*) nil)
              (thread-failed (c) c))))
    (ok (typep c 'thread-failed))
    (ok (typep c 'concurrency-error))
    (ok (and c (eq (thread-failed-thread c) thread)))
    (ok (and c (eq (thread-failed-cause c) cause)) "the same condition object")
    (ok (wait-until (lambda () (not (thread-alive-p thread)))))
    (ok (signals (join-thread thread :timeout *long*) 'thread-failed)
        "every join signals again")))

(deftest join-thread-failed-use-value
  (let* ((thread (make-thread (lambda () (error "conformance boom"))))
         (value (handler-bind ((thread-failed (lambda (c) (use-value :fallback c))))
                  (join-thread thread :timeout *long*))))
    (ok (eq value :fallback))))

(deftest non-error-signals-do-not-end-a-thread
  (let ((thread (make-thread (lambda ()
                               (signal 'simple-condition :format-control "note")
                               :still-here))))
    (ok (eq (join-thread thread :timeout *long*) :still-here))))

(deftest join-thread-timeout
  (let* ((gate (make-semaphore))
         (thread (make-thread (lambda () (wait-on-semaphore gate :timeout *long*) :released)
                              :name "conformance slow")))
    (multiple-value-bind (c seconds)
        (timed (handler-case (progn (join-thread thread :timeout 0.2) nil)
                 (join-timeout (c) c)))
      (ok (typep c 'join-timeout))
      (ok (typep c 'concurrency-timeout))
      (ok (and c (eq (join-timeout-thread c) thread)))
      (ok (and c (eql (concurrency-timeout-seconds c) 0.2)))
      (ok (>= seconds 0.15))
      (ok (< seconds 10)))
    (ok (signals (join-thread thread :timeout 0) 'join-timeout) "zero: no wait")
    (ok (thread-alive-p thread) "a timeout leaves the thread running")
    (signal-semaphore gate)
    (ok (eq (join-thread thread :timeout *long*) :released))))

(deftest join-thread-timeout-use-value
  (let* ((gate (make-semaphore))
         (thread (make-thread (lambda () (wait-on-semaphore gate :timeout *long*) :released)))
         (value (handler-bind ((join-timeout (lambda (c) (use-value :gave-up c))))
                  (join-thread thread :timeout 0.05))))
    (ok (eq value :gave-up))
    (signal-semaphore gate)
    (join-thread thread :timeout *long*)))

(deftest join-thread-timeout-retry
  (let* ((gate (make-semaphore))
         (thread (make-thread (lambda () (wait-on-semaphore gate :timeout *long*) :released)))
         (timeouts 0)
         (value (handler-bind ((join-timeout
                                 (lambda (c)
                                   (incf timeouts)
                                   (when (= timeouts 1) (signal-semaphore gate))
                                   (invoke-restart (find-restart 'retry c)))))
                  (join-thread thread :timeout 0.05))))
    (ok (eq value :released))
    (ok (>= timeouts 1))))

(deftest join-thread-checks-timeout
  (let ((thread (make-thread (lambda () t))))
    (ok (signals (join-thread thread :timeout -1) 'type-error))
    (ok (signals (join-thread thread :timeout :never) 'type-error))
    (join-thread thread :timeout *long*)))

;;; name, current, all, alive

(deftest thread-name-is-the-given-string
  (let ((thread (make-thread (lambda () t) :name "conformance named")))
    (ok (equal (thread-name thread) "conformance named"))
    (join-thread thread :timeout *long*)))

(deftest thread-name-defaults-to-a-string
  (let ((thread (make-thread (lambda () t))))
    (ok (stringp (thread-name thread)))
    (join-thread thread :timeout *long*)))

(deftest current-thread-in-a-new-thread-is-that-thread
  (let ((thread (make-thread #'current-thread)))
    (ok (eq (join-thread thread :timeout *long*) thread))))

(deftest current-thread-in-any-thread
  (let ((me (current-thread)))
    (ok (threadp me))
    (ok (eq me (current-thread)) "one object per thread")
    (ok (stringp (thread-name me)))
    (ok (thread-alive-p me))
    (ok (member me (all-threads)))))

(deftest all-threads-lists-live-threads
  (let* ((gate (make-semaphore))
         (thread (make-thread (lambda () (wait-on-semaphore gate :timeout *long*))
                              :name "conformance listed")))
    (ok (every #'threadp (all-threads)))
    (ok (member thread (all-threads)))
    (signal-semaphore gate)
    (join-thread thread :timeout *long*)
    (ok (wait-until (lambda () (not (member thread (all-threads)))))
        "a finished thread leaves the list")))

(deftest all-threads-has-one-object-per-thread
  ;; #12: also for a thread that is just starting or ending
  (let* ((makers (start-threads
                  (lambda (index)
                    (declare (ignore index))
                    (loop repeat 200
                          collect (let ((thread (make-thread (lambda () nil)
                                                             :name "conformance probe")))
                                    (join-thread thread :timeout *long*)
                                    thread)))
                  :count 4))
         (listed (loop while (some #'thread-alive-p makers)
                       ;; without preemption this loop has to let the makers run
                       unless (feature :preemption) do (thread-yield)
                       append (remove "conformance probe" (all-threads)
                                      :key #'thread-name :test-not #'equal)))
         (made (reduce #'append (join-all makers))))
    (ok (null (set-difference listed made))
        "every listed probe is an object MAKE-THREAD returned")))

(deftest finished-threads-are-collected
  ;; #13: nothing in the library keeps a thread that has ended
  (let ((threads (make-weak-hash-table :test 'eql :weakness :value)))
    (dotimes (i 500)
      (let ((thread (make-thread (lambda () nil) :name "conformance litter")))
        (join-thread thread :timeout *long*)
        (setf (gethash i threads) thread)))
    (ok (cons-until (lambda () (< (hash-table-count threads) 50))))))

(deftest thread-alive-p-follows-the-thread
  (let* ((gate (make-semaphore))
         (thread (make-thread (lambda () (wait-on-semaphore gate :timeout *long*)))))
    (ok (thread-alive-p thread))
    (signal-semaphore gate)
    (join-thread thread :timeout *long*)
    (ng (thread-alive-p thread))))

(deftest thread-yield-returns
  (ok (progn (thread-yield) t))
  (ok (eq (join-thread (make-thread (lambda () (thread-yield) :yielded)) :timeout *long*)
          :yielded)))

;;; interrupt-thread

(deftest interrupt-thread-runs-in-the-target
  (let* ((stop (a:make-atomic-flag))
         (seen (a:make-atomic-reference))
         (thread (make-thread (lambda ()
                                (loop until (a:atomic-flag-value stop) do (thread-yield))
                                :stopped)
                              :name "conformance spinner")))
    (ok (eq (interrupt-thread thread (lambda ()
                                       (setf (a:atomic-reference-value seen) (current-thread))
                                       (a:atomic-flag-test-and-set stop)))
            thread))
    (ok (eq (join-thread thread :timeout *long*) :stopped))
    (ok (eq (a:atomic-reference-value seen) thread))))

(deftest interrupt-thread-reaches-a-sleeping-thread
  (let* ((ready (a:make-atomic-flag))
         (thread (make-thread (lambda ()
                                (catch 'conformance-stop
                                  (a:atomic-flag-test-and-set ready)
                                  (thread-sleep *long*)
                                  :slept))
                              :name "conformance sleeper")))
    (ok (wait-until (lambda () (a:atomic-flag-value ready))))
    (multiple-value-bind (value seconds)
        (timed (progn (interrupt-thread thread (lambda () (throw 'conformance-stop :interrupted)))
                      (join-thread thread :timeout *long*)))
      (ok (eq value :interrupted))
      (ok (< seconds 10)))))

(deftest interrupt-thread-sees-thread-bindings
  (let* ((ready (a:make-atomic-flag))
         (thread (make-thread (lambda ()
                                (let ((*probe* :in-thread))
                                  (catch 'conformance-stop
                                    (a:atomic-flag-test-and-set ready)
                                    (thread-sleep *long*)
                                    :slept)))
                              :name "conformance bound sleeper")))
    (ok (wait-until (lambda () (a:atomic-flag-value ready))))
    (interrupt-thread thread (lambda () (throw 'conformance-stop *probe*)))
    (ok (eq (join-thread thread :timeout *long*) :in-thread))))

(deftest interrupt-thread-on-a-finished-thread
  (let ((thread (make-thread (lambda () t))))
    (join-thread thread :timeout *long*)
    (ok (null (interrupt-thread thread (lambda () t))))))

;;; destroy-thread

(deftest destroy-thread-unwinds-and-join-signals
  (let* ((ready (a:make-atomic-flag))
         (cleaned (a:make-atomic-flag))
         (thread (make-thread (lambda ()
                                (unwind-protect
                                     (progn (a:atomic-flag-test-and-set ready)
                                            (thread-sleep *long*)
                                            :slept)
                                  (a:atomic-flag-test-and-set cleaned)))
                              :name "conformance doomed")))
    (ok (wait-until (lambda () (a:atomic-flag-value ready))))
    (multiple-value-bind (c seconds)
        (timed (progn (destroy-thread thread)
                      (handler-case (progn (join-thread thread :timeout *long*) nil)
                        (thread-failed (c) c))))
      (ok (typep c 'thread-failed))
      (ok (and c (eq (thread-failed-thread c) thread)))
      (ok (and c (null (thread-failed-cause c))) "destroyed: no cause")
      (ok (< seconds 10)))
    (ok (a:atomic-flag-value cleaned) "unwind-protect cleanup ran")
    (ng (thread-alive-p thread))))

(deftest signal-of-an-error-with-no-handler-returns
  ;; #5: SIGNAL returns NIL when nothing handles the condition (CLHS)
  (let ((thread (make-thread (lambda ()
                               (signal 'simple-error :format-control "just signalled")
                               :survived)
                             :name "conformance signaller")))
    (ecase (feature :unhandled-signal)
      (:returns (ok (eq :survived (join-thread thread :timeout *long*))))
      (:fails (ok (typep (handler-case (join-thread thread :timeout *long*)
                           (thread-failed (c) (thread-failed-cause c)))
                         'simple-error)
                  "it fails the thread, and JOIN-THREAD says why"))))
  (let ((thread (make-thread (lambda ()
                               (handler-case (signal 'simple-error :format-control "handled")
                                 (error () :handled)))
                             :name "conformance handler")))
    (ok (eq :handled (join-thread thread :timeout *long*))))
  (let ((c (handler-case (progn (join-thread (make-thread (lambda ()
                                                            (error "really failed")
                                                            :survived)
                                                          :name "conformance failer")
                                             :timeout *long*)
                           nil)
             (thread-failed (c) c))))
    (ok (typep c 'thread-failed) "ERROR still ends the thread")
    (ok (and c (typep (thread-failed-cause c) 'simple-error)) "with the cause")))

;;; call-with-stack-guard (#15)

(defun exhaust-stack ()
  "Recurse without end through frames of different sizes: on ABCL that nearly
always leaves the frame stack misaligned; one function alone seldom does."
  (1+ (exhaust-stack-3 0 0 0)))

(defun exhaust-stack-1 (n)
  (1+ (if (oddp n) (exhaust-stack) (exhaust-stack-3 (1+ n) n n))))

(defun exhaust-stack-3 (n m k)
  (declare (ignore m k))
  (1+ (exhaust-stack-1 n)))

(deftest stack-guard-passes-ordinary-exits
  (ok (equal '(1 2 3) (multiple-value-list
                       (stack-concurrency:call-with-stack-guard (lambda () (values 1 2 3))))))
  (ok (null (multiple-value-list
             (stack-concurrency:call-with-stack-guard (lambda () (values))))))
  (ok (= 42 (stack-concurrency:call-with-stack-guard 'forty-two)) "a function name")
  (ok (eq :thrown (catch 'out
                    (stack-concurrency:call-with-stack-guard (lambda () (throw 'out :thrown)))
                    :fell-through)))
  (ok (eq :returned (block out
                      (stack-concurrency:call-with-stack-guard
                       (lambda () (return-from out :returned)))
                      :fell-through)))
  (ok (signals (stack-concurrency:call-with-stack-guard (lambda () (error 'conformance-boom)))
               'conformance-boom))
  (ok (signals (stack-concurrency:call-with-stack-guard 42) 'type-error)))

(deftest stack-guard-signals-exhaustion-and-the-thread-goes-on
  (if (eq :ecl (stack-concurrency:concurrency-implementation))
      (skip "a stack overflow in a thread ends the ECL process")
      (flet ((outcome (function)
               (handler-case
                   (stack-concurrency:join-thread
                    (stack-concurrency:make-thread
                     (lambda ()
                       (loop repeat 5
                             collect (handler-case
                                         (stack-concurrency:call-with-stack-guard function)
                                       (storage-condition () :exhausted))
                             ;; the thread still handles ordinary errors
                             collect (handler-case (error 'conformance-boom)
                                       (conformance-boom () :handled)))))
                    :timeout *long*)
                 (stack-concurrency:thread-failed () :thread-lost)))
             (exhaust-under-a-handler ()
               (handler-case (exhaust-stack) (conformance-boom () :wrong))))
        (let ((expected (loop repeat 5 collect :exhausted collect :handled)))
          (ok (= 10 (count expected (loop repeat 10 collect (outcome 'exhaust-stack))
                           :test #'equal)))
          (ok (= 10 (count expected (loop repeat 10 collect (outcome #'exhaust-under-a-handler))
                           :test #'equal))
              "with a handler inside the guarded function")))))
