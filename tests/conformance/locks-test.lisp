(in-package #:concurrency-protocol/conformance)

;;; Construction

(deftest make-lock-basics
  (let ((lock (make-lock :name "conformance lock")))
    (ok (lockp lock))
    (ok (typep lock 'lock))
    (ng (recursive-lock-p lock))
    (ok (equal (lock-name lock) "conformance lock"))
    (ng (lockp 42))
    (ng (recursive-lock-p 42))))

(deftest make-recursive-lock-basics
  (let ((lock (make-recursive-lock :name "conformance recursive")))
    (ok (lockp lock))
    (ok (recursive-lock-p lock))
    (ok (typep lock 'recursive-lock))
    (ok (typep lock 'lock))
    (ok (equal (lock-name lock) "conformance recursive"))))

(deftest lock-name-defaults-to-a-string-or-nil
  (ok (typep (lock-name (make-lock)) '(or null string)))
  (ok (typep (lock-name (make-recursive-lock)) '(or null string))))

;;; acquire-lock, release-lock

(deftest acquire-and-release
  (let ((lock (make-lock)))
    (ok (eq (acquire-lock lock) t))
    (ng (try-from-other-thread lock) "held: others cannot take it")
    (release-lock lock)
    (ok (try-from-other-thread lock) "released: others can")))

(deftest acquire-without-wait-on-a-held-lock
  (let ((lock (make-lock)))
    (call-while-held lock
                     (lambda (holder)
                       (declare (ignore holder))
                       (multiple-value-bind (got seconds) (timed (acquire-lock lock :wait nil))
                         (ok (null got))
                         (ok (< seconds 1)))
                       (multiple-value-bind (got seconds) (timed (acquire-lock lock :timeout 0))
                         (ok (null got) "timeout 0 does not wait")
                         (ok (< seconds 1)))))))

(deftest acquire-with-timeout-on-a-held-lock
  (let ((lock (make-lock)))
    (call-while-held lock
                     (lambda (holder)
                       (declare (ignore holder))
                       (multiple-value-bind (got seconds) (timed (acquire-lock lock :timeout 0.2))
                         (ok (null got))
                         (ok (>= seconds 0.15))
                         (ok (< seconds 10)))))))

(deftest acquire-with-timeout-gets-a-released-lock
  (let* ((lock (make-lock))
         (waiter nil))
    (acquire-lock lock)
    (setf waiter (make-thread (lambda ()
                                (when (acquire-lock lock :timeout *long*)
                                  (release-lock lock)
                                  :got))
                              :name "conformance waiter"))
    (thread-sleep 0.1)
    (release-lock lock)
    (ok (eq (join-thread waiter :timeout *long*) :got))))

(deftest acquire-lock-checks-timeout
  (let ((lock (make-lock)))
    (ok (signals (acquire-lock lock :timeout -1) 'type-error))
    (ok (signals (acquire-lock lock :timeout "1") 'type-error))))

(deftest acquire-a-held-plain-lock-again
  (let* ((lock (make-lock))
         (c (progn (acquire-lock lock)
                   (handler-case (progn (acquire-lock lock :timeout 0.1) nil)
                     (lock-already-owned (c) c)))))
    (ok (typep c 'lock-already-owned))
    (ok (typep c 'lock-error))
    (ok (and c (eq (lock-error-lock c) lock)))
    (ok (signals (acquire-lock lock :wait nil) 'lock-already-owned))
    (release-lock lock)
    (ok (try-from-other-thread lock) "the signal left one hold")))

(deftest release-a-lock-nobody-holds
  (let* ((lock (make-lock))
         (c (handler-case (progn (release-lock lock) nil)
              (lock-not-owned (c) c))))
    (ok (typep c 'lock-not-owned))
    (ok (typep c 'lock-error))
    (ok (and c (eq (lock-error-lock c) lock)))))

(deftest release-a-lock-another-thread-holds
  (let ((lock (make-lock)))
    (call-while-held lock
                     (lambda (holder)
                       (declare (ignore holder))
                       (ok (signals (release-lock lock) 'lock-not-owned))))
    (ok (try-from-other-thread lock) "the holder released it")))

(deftest recursive-lock-counts-holds
  (let ((lock (make-recursive-lock)))
    (ok (eq (acquire-lock lock) t))
    (ok (eq (acquire-lock lock) t) "the owner takes it again")
    (ok (eq (acquire-lock lock :wait nil) t))
    (release-lock lock)
    (release-lock lock)
    (ng (try-from-other-thread lock) "one hold left")
    (release-lock lock)
    (ok (try-from-other-thread lock))
    (ok (signals (release-lock lock) 'lock-not-owned))))

;;; with-lock

(deftest with-lock-returns-the-body-values
  (let ((lock (make-lock)))
    (ok (equal (multiple-value-list (with-lock (lock) (values 1 2))) '(1 2)))
    (ok (try-from-other-thread lock))))

(deftest with-lock-holds-the-lock-in-the-body
  (let ((lock (make-lock)))
    (ok (null (with-lock (lock) (try-from-other-thread lock))))))

(deftest with-lock-releases-on-non-local-exit
  (let ((lock (make-lock)))
    (catch 'conformance-out
      (with-lock (lock) (throw 'conformance-out :out)))
    (ok (try-from-other-thread lock) "after THROW")
    (ignore-errors (with-lock (lock) (error "conformance")))
    (ok (try-from-other-thread lock) "after an error")))

(deftest with-lock-nests-on-a-recursive-lock
  (let ((lock (make-recursive-lock)))
    (ok (eq (with-lock (lock) (with-lock (lock) :inner)) :inner))
    (ok (try-from-other-thread lock))))

(deftest with-lock-on-a-held-plain-lock
  (let ((lock (make-lock)))
    (ok (signals (with-lock (lock) (with-lock (lock) :inner)) 'lock-already-owned))
    (ok (try-from-other-thread lock))))

(deftest with-lock-timeout
  (let ((lock (make-lock))
        (ran nil))
    (call-while-held
     lock
     (lambda (holder)
       (declare (ignore holder))
       (multiple-value-bind (c seconds)
           (timed (handler-case (progn (with-lock (lock :timeout 0.2) (setf ran t)) nil)
                    (lock-timeout (c) c)))
         (ok (typep c 'lock-timeout))
         (ok (typep c 'concurrency-timeout))
         (ok (typep c 'lock-error))
         (ok (and c (eq (lock-error-lock c) lock)))
         (ok (and c (eql (concurrency-timeout-seconds c) 0.2)))
         (ok (>= seconds 0.15))
         (ok (< seconds 10))
         (ng ran "the body did not run"))))))

(deftest with-lock-timeout-use-value
  (let ((lock (make-lock))
        (ran nil))
    (call-while-held
     lock
     (lambda (holder)
       (declare (ignore holder))
       (let ((value (handler-bind ((lock-timeout (lambda (c) (use-value :skipped c))))
                      (with-lock (lock :timeout 0.05) (setf ran t) :ran))))
         (ok (eq value :skipped))
         (ng ran))))))

(deftest with-lock-timeout-retry
  (let* ((lock (make-lock))
         (held (make-semaphore))
         (done (make-semaphore))
         (holder (make-thread (lambda ()
                                (acquire-lock lock)
                                (signal-semaphore held)
                                (wait-on-semaphore done :timeout *long*)
                                (release-lock lock))
                              :name "conformance holder"))
         (timeouts 0))
    (wait-on-semaphore held :timeout *long*)
    (let ((value (handler-bind ((lock-timeout
                                  (lambda (c)
                                    (incf timeouts)
                                    (when (= timeouts 1) (signal-semaphore done))
                                    (invoke-restart (find-restart 'retry c)))))
                   (with-lock (lock :timeout 0.05) :ran))))
      (ok (eq value :ran))
      (ok (>= timeouts 1)))
    (join-thread holder :timeout *long*)))

(deftest with-lock-checks-timeout
  (let ((lock (make-lock)))
    (ok (signals (with-lock (lock :timeout -1) t) 'type-error))))

;;; Mutual exclusion under contention

(deftest harness-sees-lost-updates
  ;; without a lock the same harness loses updates; else the cases below prove nothing
  (let ((cell (list 0)))
    (run-threads (lambda (i)
                   (declare (ignore i))
                   (dotimes (k *iterations*) (racy-incf cell))))
    (ok (< (car cell) (* *threads* *iterations*))
        (format nil "racy counter lost ~D updates"
                (- (* *threads* *iterations*) (car cell))))))

(deftest-parametrize with-lock-excludes-under-contention
    ((constructor) :ids ("lock" "recursive-lock")
     ('make-lock)
     ('make-recursive-lock))
  (let ((lock (funcall constructor))
        (cell (list 0)))
    (run-threads (lambda (i)
                   (declare (ignore i))
                   (dotimes (k *iterations*)
                     (with-lock (lock) (racy-incf cell)))))
    (ok (= (car cell) (* *threads* *iterations*)))))

(deftest acquire-release-excludes-under-contention
  (let ((lock (make-lock))
        (inside (a:make-atomic-integer))
        (overlaps (a:make-atomic-integer))
        (cell (list 0)))
    (run-threads (lambda (i)
                   (declare (ignore i))
                   (dotimes (k *iterations*)
                     (acquire-lock lock)
                     (when (> (a:atomic-integer-incf inside) 1)
                       (a:atomic-integer-incf overlaps))
                     (racy-incf cell)
                     (a:atomic-integer-decf inside)
                     (release-lock lock))))
    (ok (= (car cell) (* *threads* *iterations*)))
    (ok (zerop (a:atomic-integer-value overlaps)) "never two holders")))

(deftest acquire-with-timeout-excludes-under-contention
  (let ((lock (make-lock))
        (cell (list 0))
        (misses (a:make-atomic-integer)))
    (run-threads (lambda (i)
                   (declare (ignore i))
                   (dotimes (k (floor *iterations* 4))
                     (if (acquire-lock lock :timeout 0.001)
                         (progn (racy-incf cell) (release-lock lock))
                         (a:atomic-integer-incf misses)))))
    (ok (= (+ (car cell) (a:atomic-integer-value misses))
           (* *threads* (floor *iterations* 4)))
        "every attempt either got the lock or timed out")))

(defun destroy-mid-loop-leaks (rounds body)
  "ROUNDS times: a thread loops (FUNCALL BODY lock) on a fresh lock until
destroyed; join it. → (values locks-another-thread-could-not-take-after
threads-that-did-not-end). A thread the destroy missed is stopped by a flag."
  (let ((leaks 0)
        (stuck 0)
        (deadline (+ (now) 60)))
    (dotimes (i rounds)
      (let* ((lock (make-lock :name "conformance doomed lock"))
             (started (a:make-atomic-flag))
             (stop (a:make-atomic-flag))
             (thread (make-thread (lambda ()
                                    (a:atomic-flag-test-and-set started)
                                    (loop until (a:atomic-flag-value stop)
                                          do (funcall body lock)))
                                  :name "conformance lock loop")))
        (wait-until (lambda () (a:atomic-flag-value started)))
        (destroy-thread thread)
        (handler-case (join-thread thread :timeout 5)
          (thread-failed () nil)
          (join-timeout ()
            (incf stuck)
            (a:atomic-flag-test-and-set stop)
            (handler-case (join-thread thread :timeout *long*)
              (error () nil))))
        (unless (try-from-other-thread lock)
          (incf leaks))
        (when (> (now) deadline) (return))))
    (values leaks stuck)))

(deftest destroy-thread-during-with-lock-frees-the-lock
  ;; #4: the unwind of DESTROY-THREAD must not skip WITH-LOCK's release
  ;; #6: and the thread must get it at all
  (cond ((eq (concurrency-implementation) :abcl)
         (skip "ABCL has no without-interrupts"))
        ((not (feature :preemption))
         (skip "no preemption: A-DESTROY-ENDS-A-LOOP-THAT-YIELDS"))
        (t
         (let ((count (list 0)))
           (multiple-value-bind (leaks stuck)
               (destroy-mid-loop-leaks
                500 (lambda (lock) (with-lock (lock) (incf (car count)))))
             (ok (zerop leaks) "every lock free after the join")
             (ok (zerop stuck) (format nil "~D destroys missed" stuck)))))))

(deftest destroy-thread-ends-a-loop-over-unwind-protect
  ;; #6 without a lock: CCL loses the most signals here
  (if (not (feature :preemption))
      (skip "no preemption: the loop never lets another thread run")
      (let ((count 0))
        (multiple-value-bind (leaks stuck)
            (destroy-mid-loop-leaks
             100 (lambda (lock)
                   (declare (ignore lock))
                   (unwind-protect (incf count) (decf count))))
          (declare (ignore leaks))
          (ok (zerop stuck) (format nil "~D destroys missed" stuck))))))
