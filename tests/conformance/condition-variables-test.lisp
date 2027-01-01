(in-package #:concurrency-protocol/conformance)

(deftest make-condition-variable-basics
  (let ((cv (make-condition-variable :name "conformance cv")))
    (ok (condition-variable-p cv))
    (ok (typep cv 'condition-variable))
    (ng (condition-variable-p 42))
    (ok (equal (condition-variable-name cv) "conformance cv"))))

(deftest condition-wait-timeout
  (let ((cv (make-condition-variable))
        (lock (make-lock)))
    (acquire-lock lock)
    (multiple-value-bind (woken seconds) (timed (condition-wait cv lock :timeout 0.2))
      (ok (null woken))
      (ok (>= seconds 0.15))
      (ok (< seconds 10)))
    (ng (try-from-other-thread lock) "the lock is held again after a timeout")
    (release-lock lock)
    (ok (try-from-other-thread lock))))

(deftest condition-wait-checks-its-arguments
  (let ((cv (make-condition-variable))
        (lock (make-lock)))
    (ok (signals (condition-wait cv lock :timeout 0.1) 'lock-not-owned)
        "the caller must hold the lock")
    (with-lock (lock)
      (ok (signals (condition-wait cv lock :timeout -1) 'type-error)))))

(deftest condition-wait-releases-the-lock-while-waiting
  (let* ((cv (make-condition-variable))
         (lock (make-lock))
         (ready (a:make-atomic-flag))
         (waiter (make-thread (lambda ()
                                (with-lock (lock)
                                  (a:atomic-flag-test-and-set ready)
                                  (condition-wait cv lock :timeout 2)
                                  :back))
                              :name "conformance cv waiter")))
    (ok (wait-until (lambda () (a:atomic-flag-value ready))))
    (ok (with-lock (lock :timeout 5) :got) "others get the lock during the wait")
    (with-lock (lock) (condition-broadcast cv))
    (ok (eq (join-thread waiter :timeout *long*) :back))))

(deftest condition-notify-wakes-a-waiter
  (let* ((cv (make-condition-variable))
         (lock (make-lock))
         (ready (list nil))
         (waiter (make-thread (lambda ()
                                (with-lock (lock)
                                  (loop until (car ready)
                                        do (condition-wait cv lock :timeout *long*))
                                  :woken))
                              :name "conformance cv waiter")))
    (thread-sleep 0.05)
    (multiple-value-bind (value seconds)
        (timed (progn (with-lock (lock)
                        (setf (car ready) t)
                        (condition-notify cv))
                      (join-thread waiter :timeout *long*)))
      (ok (eq value :woken))
      (ok (< seconds 10)))))

(defun start-waiters (cv lock count timeout)
  "COUNT threads that each wait once on CV. Returns once all are inside CONDITION-WAIT."
  (let* ((waiting (list 0))
         (threads (start-threads (lambda (i)
                                   (declare (ignore i))
                                   (with-lock (lock)
                                     (incf (car waiting))
                                     (condition-wait cv lock :timeout timeout)))
                                 :count count
                                 :name "conformance cv waiter")))
    ;; a waiter bumps the count and waits without letting the lock go in
    ;; between, so once we see COUNT under the lock all of them are waiting
    (unless (wait-until (lambda () (with-lock (lock) (= (car waiting) count))) :timeout *long*)
      (error "waiters never started"))
    threads))

(deftest condition-broadcast-wakes-every-waiter
  (let* ((cv (make-condition-variable))
         (lock (make-lock))
         (waiters (start-waiters cv lock *threads* *long*)))
    (multiple-value-bind (results seconds)
        (timed (progn (with-lock (lock) (condition-broadcast cv))
                      (join-all waiters)))
      (ok (every (lambda (x) (eq x t)) results) "all woken, none timed out")
      (ok (< seconds 10)))))

(deftest condition-notify-wakes-at-least-one
  (let* ((cv (make-condition-variable))
         (lock (make-lock))
         (waiters (start-waiters cv lock 3 2)))
    (with-lock (lock) (condition-notify cv))
    (let ((results (join-all waiters)))
      (ok (>= (count t results) 1)))))

(deftest notify-and-broadcast-need-no-waiters
  (let ((cv (make-condition-variable))
        (lock (make-lock)))
    (ok (progn (condition-notify cv) (condition-broadcast cv) t) "without the lock")
    (ok (with-lock (lock) (condition-notify cv) (condition-broadcast cv) t) "with it")))

(deftest condition-variable-producer-consumer
  ;; a bounded queue of 4 under one lock and two condition variables
  (let* ((lock (make-lock))
         (not-empty (make-condition-variable))
         (not-full (make-condition-variable))
         (queue (list))
         (items (* (floor *threads* 2) 200))
         (consumed (a:make-atomic-integer))
         (sum (a:make-atomic-integer)))
    (join-all
     (start-threads
      (lambda (i)
        (if (evenp i)
            (dotimes (k 200)
              (with-lock (lock)
                (loop while (>= (length queue) 4)
                      do (condition-wait not-full lock :timeout *long*))
                (push (1+ k) queue)
                (condition-notify not-empty)))
            (dotimes (k 200)
              (let ((item (with-lock (lock)
                            (loop while (null queue)
                                  do (condition-wait not-empty lock :timeout *long*))
                            (prog1 (pop queue) (condition-notify not-full)))))
                (a:atomic-integer-incf sum item)
                (a:atomic-integer-incf consumed)))))))
    (ok (= (a:atomic-integer-value consumed) items))
    (ok (= (a:atomic-integer-value sum) (* (floor *threads* 2) (/ (* 200 201) 2))))
    (ok (null queue))))

(deftest destroy-thread-during-condition-wait-frees-the-lock
  ;; #4: CONDITION-WAIT re-locks in a protected cleanup, WITH-LOCK releases
  (if (eq (concurrency-implementation) :abcl)
      (skip "ABCL has no without-interrupts")
      (let ((cv (make-condition-variable)))
        (multiple-value-bind (leaks stuck)
            (destroy-mid-loop-leaks
             200 (lambda (lock)
                   (with-lock (lock)
                     (condition-wait cv lock :timeout 0.0005))))
          (ok (zerop leaks)
              (format nil "every lock free after the join (~D destroys missed, #6)" stuck))))))
