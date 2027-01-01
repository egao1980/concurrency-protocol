;;;; ECL kernel: mp locks, semaphores and processes.
(in-package #:concurrency-protocol)

(defconstant +supported+ t)

(defun %implementation () :ecl)

(defmacro %without-interrupts (&body body)
  `(mp:without-interrupts ,@body))

(defun %make-guard (name) (mp:make-lock :name name))

(defmacro %with-guard ((guard) &body body)
  "Run BODY holding GUARD with interrupts deferred. BODY must not block or signal."
  `(mp:without-interrupts (mp:with-lock (,guard) ,@body)))

(defun %make-parker () (mp:make-semaphore :name "concurrency-protocol parker" :count 0))

(defun %park (parker seconds)
  "Block until PARKER is unparked (→ true) or SECONDS pass (→ NIL); NIL SECONDS: no limit."
  (if seconds
      (mp:wait-on-semaphore parker :timeout seconds)
      (progn (mp:wait-on-semaphore parker) t)))

(defun %unpark (parker) (mp:signal-semaphore parker))

(defun %spawn (name thunk) (mp:process-run-function name thunk))

(defun %current-native () mp:*current-process*)

(defun %native-threads () (mp:all-processes))

(defun %native-alive-p (native) (mp:process-active-p native))

(defun %native-name (native) (mp:process-name native))

(defun %interrupt (native function)
  "→ T once FUNCTION is queued for NATIVE, NIL when NATIVE has ended."
  (handler-case (progn (mp:interrupt-process native function) t)
    (error () nil)))

(defun %native-kill (native)
  (handler-case (progn (mp:process-kill native) t)
    (error () nil)))

(defun %yield () (mp:process-yield))

(defun %make-weak-table (test weakness)
  (make-hash-table :test test :weakness weakness))

(defun %call-with-stack-guard (function) (funcall function))

;;; Native semaphores (timed wait, exact count). No timed lock grab
;;; (mp:get-lock takes no timeout), so locks use the grant tokens.

(defconstant +native-locks+ nil)
(defconstant +native-semaphores+ t)

(defconstant +fibers+ nil)

(defmacro %allow-interrupts (&body body)
  "Inside %WITHOUT-INTERRUPTS: run BODY (a blocking wait) open to interrupts."
  `(mp:with-local-interrupts ,@body))

(defmacro %with-local-interrupts (&body body)
  "Lexically inside %WITHOUT-INTERRUPTS: run BODY with interrupts enabled."
  `(mp:with-local-interrupts ,@body))

(defun %debugger-bindings (hook)
  "→ (values variables values) that make INVOKE-DEBUGGER call HOOK first."
  (values '(ext:*invoke-debugger-hook* *debugger-hook*) (list hook hook)))

(defun %ns-make (name count) (mp:make-semaphore :name name :count count))

(defun %ns-signal (semaphore n) (mp:signal-semaphore semaphore n))

(defun %ns-wait (semaphore seconds)
  "SECONDS NIL: wait; 0: try; else at most SECONDS. → T when a permit was taken."
  (and (if seconds
           (mp:wait-on-semaphore semaphore :timeout seconds)
           (mp:wait-on-semaphore semaphore))
       t))

(defun %ns-count (semaphore) (mp:semaphore-count semaphore))
