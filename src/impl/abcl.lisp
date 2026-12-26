;;;; ABCL kernel: threads mutexes and threads, java.util.concurrent.Semaphore parkers.
;;;; ABCL has no without-interrupts: Lisp interrupts run at the next safepoint.
(in-package #:concurrency-protocol)

(defconstant +supported+ t)

(defun %implementation () :abcl)

(defmacro %without-interrupts (&body body)
  `(progn ,@body))

(defun %make-guard (name)
  (declare (ignore name))
  (threads:make-mutex))

(defmacro %with-guard ((guard) &body body)
  "Run BODY holding GUARD. BODY must not block or signal."
  `(threads:with-mutex (,guard) ,@body))

(defun %make-parker () (java:jnew "java.util.concurrent.Semaphore" 0))

(defconstant +park-slice-nanos+ 50000000
  "Longest single Java wait, so pending Lisp interrupts run between slices.")

(defun %park (parker seconds)
  "Wait at most one slice for PARKER: → true when unparked, NIL otherwise.
Callers loop until their deadline, so a short return is a spurious wake-up."
  (let ((nanos (if seconds
                   (max 0 (min +park-slice-nanos+ (round (* seconds 1000000000))))
                   +park-slice-nanos+)))
    (handler-case
        (java:jcall (load-time-value
                     (java:jmethod "java.util.concurrent.Semaphore" "tryAcquire"
                                   "long" "java.util.concurrent.TimeUnit"))
                    parker nanos
                    (load-time-value
                     (java:jfield "java.util.concurrent.TimeUnit" "NANOSECONDS")))
      (java:java-exception () nil))))

(defun %unpark (parker)
  (java:jcall (load-time-value (java:jmethod "java.util.concurrent.Semaphore" "release"))
              parker))

(defun %spawn (name thunk) (threads:make-thread thunk :name name))

(defun %current-native () (threads:current-thread))

(defun %native-threads () (threads:mapcar-threads #'identity))

(defun %native-alive-p (native) (threads:thread-alive-p native))

(defun %native-name (native) (threads:thread-name native))

(defun %interrupt (native function)
  "→ T once FUNCTION is queued for NATIVE, NIL when NATIVE has ended."
  (handler-case (progn (threads:interrupt-thread native function) t)
    (error () nil)))

(defun %native-kill (native)
  (handler-case (progn (threads:destroy-thread native) t)
    (error () nil)))

(defun %yield () (threads:yield))

(defun %make-weak-table (test weakness)
  (make-hash-table :test test :weakness weakness))

;;; Native fast paths: java.util.concurrent ReentrantLock (timed tryLock)
;;; and Semaphore (timed tryAcquire, availablePermits). Waits run in slices
;;; so Lisp interrupts get in between.

(defconstant +native-locks+ t)
(defconstant +native-semaphores+ t)

(defmacro %allow-interrupts (&body body)
  `(progn ,@body))

(defmacro %with-local-interrupts (&body body)
  "No without-interrupts here: just BODY."
  `(progn ,@body))

(defun %debugger-bindings (hook)
  "→ (values variables values) that make INVOKE-DEBUGGER call HOOK first."
  (values '(*debugger-hook*) (list hook)))

(defun %sliced (try-slice seconds)
  "Call (TRY-SLICE nanos) until it returns true (→ T) or SECONDS pass (→ NIL).
SECONDS NIL: no limit; 0: one try that does not wait."
  (let ((deadline (and seconds
                       (+ (get-internal-real-time)
                          (ceiling (* seconds internal-time-units-per-second))))))
    (loop
      (let ((nanos (if deadline
                       (max 0 (min +park-slice-nanos+
                                   (round (* (- deadline (get-internal-real-time))
                                             1000000000)
                                          internal-time-units-per-second)))
                       +park-slice-nanos+)))
        (when (handler-case (funcall try-slice nanos)
                (java:java-exception () nil))
          (return t))
        (when (and deadline (>= (get-internal-real-time) deadline))
          (return nil))))))

(defun %nl-make (name)
  (declare (ignore name))
  (java:jnew "java.util.concurrent.locks.ReentrantLock"))

(defun %nl-grab (lock seconds)
  "SECONDS NIL: wait; 0: try; else at most SECONDS. → true when taken."
  (%sliced (lambda (nanos)
             (java:jcall (load-time-value
                          (java:jmethod "java.util.concurrent.locks.ReentrantLock" "tryLock"
                                        "long" "java.util.concurrent.TimeUnit"))
                         lock nanos
                         (load-time-value
                          (java:jfield "java.util.concurrent.TimeUnit" "NANOSECONDS"))))
           seconds))

(defun %nl-release (lock)
  (java:jcall (load-time-value
               (java:jmethod "java.util.concurrent.locks.ReentrantLock" "unlock"))
              lock))

(defun %ns-make (name count)
  (declare (ignore name))
  (java:jnew "java.util.concurrent.Semaphore" (the (signed-byte 32) count)))

(defun %ns-signal (semaphore n)
  (java:jcall (load-time-value
               (java:jmethod "java.util.concurrent.Semaphore" "release" "int"))
              semaphore n))

(defun %ns-wait (semaphore seconds)
  "SECONDS NIL: wait; 0: try; else at most SECONDS. → true when a permit was taken."
  (%sliced (lambda (nanos)
             (java:jcall (load-time-value
                          (java:jmethod "java.util.concurrent.Semaphore" "tryAcquire"
                                        "long" "java.util.concurrent.TimeUnit"))
                         semaphore nanos
                         (load-time-value
                          (java:jfield "java.util.concurrent.TimeUnit" "NANOSECONDS"))))
           seconds))

(defun %ns-count (semaphore)
  (java:jcall (load-time-value
               (java:jmethod "java.util.concurrent.Semaphore" "availablePermits"))
              semaphore))
