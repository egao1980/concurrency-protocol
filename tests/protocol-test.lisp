(in-package #:concurrency-protocol/tests)

;;; What is not behaviour: the implementation keyword, the condition tree,
;;; reports. The behaviour cases are in concurrency-protocol/conformance.

(deftest implementation-keyword
  (ok (member (concurrency-implementation) '(:sbcl :ccl :ecl :abcl :miser))
      "this suite runs on SBCL, CCL, ECL, ABCL and Miser"))

(deftest features-per-implementation
  ;; the README table
  (destructuring-bind (locks semaphores)
      (ecase (concurrency-implementation)
        ((:sbcl :abcl :miser) '(:native :native))
        (:ccl '(:tokens :tokens))
        (:ecl '(:tokens :native)))
    (ok (equal (list :locks locks :semaphores semaphores
                     :condition-variables :tokens :joins :tokens)
               (concurrency-features)))))

(deftest nickname
  (ok (eq (find-package '#:stack-concurrency) (find-package '#:concurrency-protocol))))

(deftest-parametrize condition-tree
    ((child parent)
     ('unsupported-implementation 'concurrency-error)
     ('concurrency-timeout 'concurrency-error)
     ('lock-error 'concurrency-error)
     ('lock-timeout 'concurrency-timeout)
     ('lock-timeout 'lock-error)
     ('lock-not-owned 'lock-error)
     ('lock-already-owned 'lock-error)
     ('join-timeout 'concurrency-timeout)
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
  (let ((threads (make-weak-hash-table :test 'eql :weakness :value))
        (done (make-semaphore)))
    (dotimes (i 500)
      (let ((i i))
        (start-foreign-thread (lambda ()
                                (setf (gethash i threads) (current-thread))
                                (signal-semaphore done))))
      ;; one thread at a time writes the table
      (wait-on-semaphore done :timeout 10))
    (ok (cons-until (lambda () (< (hash-table-count threads) 50))))))
