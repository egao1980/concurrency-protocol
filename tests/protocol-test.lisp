(in-package #:concurrency-protocol/tests)

;;; What is not behaviour: the implementation keyword, the condition tree,
;;; reports. The behaviour cases are in concurrency-protocol/conformance.

(deftest implementation-keyword
  (ok (member (concurrency-implementation) '(:sbcl :ccl :ecl :abcl :miser))
      "this suite runs on SBCL, CCL, ECL, ABCL and Miser"))

(deftest features-per-implementation
  ;; the README table
  (destructuring-bind (locks semaphores)
      (if (eq (concurrency-kernel) :fibers)
          '(:fibers :fibers)
          (ecase (concurrency-implementation)
            ((:sbcl :abcl :miser) '(:native :native))
            (:ccl '(:tokens :tokens))
            (:ecl '(:tokens :native))))
    (ok (equal (append (list :locks locks :semaphores semaphores
                             :condition-variables :tokens :joins :tokens)
                       (if (eq (concurrency-kernel) :fibers)
                           '(:kernel :fibers :parallelism nil :preemption nil
                             :interrupts :at-switch :host-bindings :visible
                             :unhandled-signal :fails)
                           '(:kernel :threads :parallelism t :preemption t
                             :interrupts :any-time :host-bindings :hidden
                             :unhandled-signal :returns)))
               (concurrency-features)))))

(deftest only-miser-has-the-fiber-kernel
  (if (eq (concurrency-implementation) :miser)
      (skip "the conformance suite runs on it")
      (let ((condition (handler-case (select-concurrency-kernel :fibers)
                         (kernel-not-available (c) c))))
        (ok (typep condition 'kernel-not-available))
        (ok (eq (kernel-not-available-kernel condition) :fibers))
        (ok (eq (kernel-not-available-reason condition) :unsupported))
        (ok (eq (concurrency-kernel) :threads))
        (ok (eq (select-concurrency-kernel :automatic) :threads)))))

(deftest nickname
  (ok (eq (find-package '#:stack-concurrency) (find-package '#:concurrency-protocol))))

#+miser
(deftest a-generator-inside-a-thread-cannot-park
  ;; a fiber of the program's own, resumed by the thread that made it
  (if (not (eq (concurrency-kernel) :fibers))
      (skip "native threads wait with their whole stack")
      (let* ((lock (make-lock))
             (gate (make-semaphore :count 1))
             (thread (make-thread
                      (lambda ()
                        (let ((generator (miser-fiber:make-fiber
                                          (lambda ()
                                            (with-lock (lock)
                                              (miser-fiber:yield-fiber (wait-on-semaphore gate)))
                                            (handler-case (wait-on-semaphore gate)
                                              (cannot-park (c) (cannot-park-object c)))))))
                          (list (miser-fiber:resume-fiber generator)
                                (progn (thread-yield) (miser-fiber:resume-fiber generator))
                                (semaphore-count gate)
                                (progn (thread-sleep 0.01) :slept)))))))
        (ok (equal (join-thread thread :timeout 10) (list t gate 0 :slept))
            "what does not wait works; what would is an error, and the thread goes on")
        (signal-semaphore gate)
        (progn
          (ok (= (semaphore-count gate) 1) "no waiter was left behind")
          (flet ((refused (function)
                   (let ((thread (make-thread
                                  (lambda ()
                                    (miser-fiber:resume-fiber
                                     (miser-fiber:make-fiber
                                      (lambda ()
                                        (handler-case (progn (funcall function) :no-condition)
                                          (cannot-park (c)
                                            (eq (cannot-park-object c) (current-thread)))))))))))
                     (join-thread thread :timeout 10))))
            (ok (eq t (refused #'thread-yield)))
            (ok (eq t (refused (lambda () (thread-sleep 0.01))))))))))

(deftest-parametrize condition-tree
    ((child parent)
     ('unsupported-implementation 'concurrency-error)
     ('concurrency-timeout 'concurrency-error)
     ('lock-error 'concurrency-error)
     ('lock-timeout 'concurrency-timeout)
     ('lock-timeout 'lock-error)
     ('lock-not-owned 'lock-error)
     ('lock-already-owned 'lock-error)
     ('unwakeable-wait 'concurrency-error)
     ('cannot-park 'concurrency-error)
     ('join-timeout 'concurrency-timeout)
     ('kernel-not-available 'concurrency-error)
     ('scheduler-busy 'concurrency-error)
     ('thread-failed 'concurrency-error)
     ('concurrency-error 'error))
  (ok (subtypep child parent) (format nil "~S is a ~S" child parent)))

(deftest unsupported-implementation-report
  (let ((c (make-condition 'unsupported-implementation
                           :operation 'make-thread :implementation "Example Lisp")))
    (ok (eq (unsupported-implementation-operation c) 'make-thread))
    (ok (equal (unsupported-implementation-implementation c) "Example Lisp"))
    (ok (search "MAKE-THREAD" (princ-to-string c)))
    (ok (search "Example Lisp" (princ-to-string c))))
  (ok (equal (unsupported-implementation-implementation
              (make-condition 'unsupported-implementation :operation 'make-lock))
             (lisp-implementation-type))
      "implementation defaults to this Lisp"))

(deftest-parametrize condition-reports
    ((type initargs needle)
     ('lock-timeout '(:lock :the-lock :seconds 0.5) "0.5")
     ('lock-not-owned '(:lock :the-lock) "THE-LOCK")
     ('cannot-park '(:object :the-semaphore) "THE-SEMAPHORE")
     ('scheduler-busy '() "RUN-SCHEDULER")
     ('kernel-not-available '(:kernel :threads :reason :threads-alive) "alive")
     ('kernel-not-available '(:kernel :fibers :reason :unsupported) "FIBERS")
     ('unwakeable-wait '(:object :the-semaphore) "THE-SEMAPHORE")
     ('lock-already-owned '(:lock :the-lock) "THE-LOCK")
     ('join-timeout '(:thread :the-thread :seconds 2) "THE-THREAD")
     ('thread-failed '(:thread :the-thread :cause nil) "THE-THREAD")
     ('thread-failed '(:thread :the-thread :cause :the-cause) "THE-CAUSE"))
  (ok (search needle (princ-to-string (apply #'make-condition type initargs)))))

(deftest thread-failed-cause-defaults-to-nil
  (ok (null (thread-failed-cause (make-condition 'thread-failed :thread nil)))))

(defun start-foreign-thread (function)
  "Start a thread the way code without this library does."
  #+sbcl (sb-thread:make-thread function)
  #+ccl (ccl:process-run-function "foreign" function)
  #+ecl (mp:process-run-function "foreign" function)
  #+abcl (threads:make-thread function)
  #+miser (miser-thread:make-thread function))

(deftest finished-foreign-threads-are-collected
  ;; #13: their THREAD object must not stay in the library
  (if (eq (concurrency-kernel) :fibers)
      (skip "the fiber kernel is for images with one native thread")
      (let ((threads (make-weak-hash-table :test 'eql :weakness :value))
            (done (make-semaphore)))
        (dotimes (i 500)
          (let ((i i))
            (start-foreign-thread (lambda ()
                                    (setf (gethash i threads) (current-thread))
                                    (signal-semaphore done))))
          ;; one thread at a time writes the table
          (wait-on-semaphore done :timeout 10))
        (ok (cons-until (lambda () (< (hash-table-count threads) 50)))))))
