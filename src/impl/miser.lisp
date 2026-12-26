;;;; Miser kernel: MISER-THREAD mutexes, semaphores and threads (the SBCL shape).
(in-package #:concurrency-protocol)

(defconstant +supported+ t)

(defun %implementation () :miser)

(defmacro %without-interrupts (&body body)
  `(miser-thread:without-interrupts ,@body))

(defun %make-guard (name) (miser-thread:make-mutex :name name))

(defmacro %with-guard ((guard) &body body)
  "Run BODY holding GUARD with interrupts deferred. BODY must not block or signal."
  `(miser-thread:without-interrupts (miser-thread:with-mutex (,guard) ,@body)))

(defun %make-parker () (miser-thread:make-semaphore :name "concurrency-protocol parker"))

(defun %park (parker seconds)
  "Block until PARKER is unparked (â true) or SECONDS pass (â NIL); NIL SECONDS: no limit."
  (if seconds
      (miser-thread:wait-on-semaphore parker :timeout seconds)
      (miser-thread:wait-on-semaphore parker)))

(defun %unpark (parker) (miser-thread:signal-semaphore parker))

(defun %spawn (name thunk) (miser-thread:make-thread thunk :name name))

(defun %current-native () miser-thread:*current-thread*)

(defun %native-threads () (miser-thread:list-all-threads))

(defun %native-alive-p (native) (miser-thread:thread-alive-p native))

(defun %native-name (native) (miser-thread:thread-name native))

(defun %interrupt (native function)
  "â T once FUNCTION is queued for NATIVE, NIL when NATIVE has ended."
  (handler-case (progn (miser-thread:interrupt-thread native function) t)
    (miser-thread:interrupt-thread-error () nil)))

(defun %native-kill (native)
  (handler-case (progn (miser-thread:terminate-thread native) t)
    (miser-thread:interrupt-thread-error () nil)))

(defun %yield () (miser-thread:thread-yield))

(defun %make-weak-table (test weakness)
  (make-hash-table :test test :weakness weakness))

(defun %call-with-stack-guard (function) (funcall function))

;;; Native fast paths: MISER-THREAD has a timed mutex grab and an exact-count semaphore.

(defconstant +native-locks+ t)
(defconstant +native-semaphores+ t)

(defmacro %allow-interrupts (&body body)
  "Inside %WITHOUT-INTERRUPTS: run BODY (a blocking wait) so that its own
wait may take interrupts; they stay deferred around it."
  `(miser-thread:allow-with-interrupts ,@body))

(defmacro %with-local-interrupts (&body body)
  "Lexically inside %WITHOUT-INTERRUPTS: run BODY with interrupts enabled."
  `(miser-thread:with-local-interrupts ,@body))

(defun %debugger-bindings (hook)
  "â (values variables values) that make INVOKE-DEBUGGER call HOOK first.
Miser, like SBCL, runs *INVOKE-DEBUGGER-HOOK* before *DEBUGGER-HOOK*, and
with no REPL (-e, -l, other threads) that hook exits: bind both."
  (values '(miser-ext:*invoke-debugger-hook* *debugger-hook*) (list hook hook)))

(defun %nl-make (name) (miser-thread:make-mutex :name name))

(defun %nl-grab (mutex seconds)
  "SECONDS NIL: wait; 0: try; else at most SECONDS. â true when taken."
  (cond ((null seconds) (miser-thread:grab-mutex mutex))
        ((zerop seconds) (miser-thread:grab-mutex mutex :waitp nil))
        (t (miser-thread:grab-mutex mutex :timeout seconds))))

(defun %nl-release (mutex) (miser-thread:release-mutex mutex))

(defun %ns-make (name count) (miser-thread:make-semaphore :name name :count count))

(defun %ns-signal (semaphore n) (miser-thread:signal-semaphore semaphore n))

(defun %ns-wait (semaphore seconds)
  "SECONDS NIL: wait; 0: try; else at most SECONDS. â true when a permit was taken."
  (cond ((null seconds) (miser-thread:wait-on-semaphore semaphore))
        ((zerop seconds) (miser-thread:try-semaphore semaphore))
        (t (miser-thread:wait-on-semaphore semaphore :timeout seconds))))

(defun %ns-count (semaphore) (miser-thread:semaphore-count semaphore))
