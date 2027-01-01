;;;; SBCL kernel: sb-thread mutexes, semaphores and threads.
(in-package #:concurrency-protocol)

(defconstant +supported+ t)

(defun %implementation () :sbcl)

(defmacro %without-interrupts (&body body)
  `(sb-sys:without-interrupts ,@body))

(defun %make-guard (name) (sb-thread:make-mutex :name name))

(defmacro %with-guard ((guard) &body body)
  "Run BODY holding GUARD with interrupts deferred. BODY must not block or signal."
  `(sb-sys:without-interrupts (sb-thread:with-mutex (,guard) ,@body)))

(defun %make-parker () (sb-thread:make-semaphore :name "concurrency-protocol parker"))

(defun %park (parker seconds)
  "Block until PARKER is unparked (→ true) or SECONDS pass (→ NIL); NIL SECONDS: no limit."
  (if seconds
      (sb-thread:wait-on-semaphore parker :timeout seconds)
      (sb-thread:wait-on-semaphore parker)))

(defun %unpark (parker) (sb-thread:signal-semaphore parker))

(defun %spawn (name thunk) (sb-thread:make-thread thunk :name name))

(defun %current-native () sb-thread:*current-thread*)

(defun %native-threads () (sb-thread:list-all-threads))

(defun %native-alive-p (native) (sb-thread:thread-alive-p native))

(defun %native-name (native) (sb-thread:thread-name native))

(defun %interrupt (native function)
  "→ T once FUNCTION is queued for NATIVE, NIL when NATIVE has ended."
  (handler-case (progn (sb-thread:interrupt-thread native function) t)
    (sb-thread:interrupt-thread-error () nil)))

(defun %native-kill (native)
  (handler-case (progn (sb-thread:terminate-thread native) t)
    (sb-thread:interrupt-thread-error () nil)))

(defun %yield () (sb-thread:thread-yield))

(defun %make-weak-table (test weakness)
  (make-hash-table :test test :weakness weakness))

(defun %call-with-stack-guard (function) (funcall function))

;;; Native fast paths: SBCL has a timed mutex grab and an exact-count semaphore.

(defconstant +native-locks+ t)
(defconstant +native-semaphores+ t)

(defconstant +fibers+ nil)

(defmacro %allow-interrupts (&body body)
  "Inside %WITHOUT-INTERRUPTS: run BODY (a blocking wait) so that its own
wait may take interrupts; they stay deferred around it (SBCL's
ALLOW-WITH-INTERRUPTS, as WITH-MUTEX does around GRAB-MUTEX)."
  `(sb-sys:allow-with-interrupts ,@body))

(defmacro %with-local-interrupts (&body body)
  "Lexically inside %WITHOUT-INTERRUPTS: run BODY with interrupts enabled."
  `(sb-sys:with-local-interrupts ,@body))

(defun %debugger-bindings (hook)
  "→ (values variables values) that make INVOKE-DEBUGGER call HOOK first."
  (values '(sb-ext:*invoke-debugger-hook* *debugger-hook*) (list hook hook)))

(defun %nl-make (name) (sb-thread:make-mutex :name name))

(defun %nl-grab (mutex seconds)
  "SECONDS NIL: wait; 0: try; else at most SECONDS. → true when taken."
  (cond ((null seconds) (sb-thread:grab-mutex mutex))
        ((zerop seconds) (sb-thread:grab-mutex mutex :waitp nil))
        (t (sb-thread:grab-mutex mutex :timeout seconds))))

(defun %nl-release (mutex) (sb-thread:release-mutex mutex))

(defun %ns-make (name count) (sb-thread:make-semaphore :name name :count count))

(defun %ns-signal (semaphore n) (sb-thread:signal-semaphore semaphore n))

(defun %ns-wait (semaphore seconds)
  "SECONDS NIL: wait; 0: try; else at most SECONDS. → true when a permit was taken."
  (cond ((null seconds) (sb-thread:wait-on-semaphore semaphore))
        ((zerop seconds) (sb-thread:try-semaphore semaphore))
        (t (sb-thread:wait-on-semaphore semaphore :timeout seconds))))

(defun %ns-count (semaphore) (sb-thread:semaphore-count semaphore))
