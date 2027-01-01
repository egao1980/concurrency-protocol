;;;; Clozure CL kernel: CCL locks, semaphores and processes.
(in-package #:concurrency-protocol)

(defconstant +supported+ t)

(defun %implementation () :ccl)

(defmacro %without-interrupts (&body body)
  `(ccl:without-interrupts ,@body))

(defun %make-guard (name) (ccl:make-lock name))

(defmacro %with-guard ((guard) &body body)
  "Run BODY holding GUARD with interrupts deferred. BODY must not block or signal."
  `(ccl:without-interrupts (ccl:with-lock-grabbed (,guard) ,@body)))

(defun %make-parker () (ccl:make-semaphore))

(defun %park (parker seconds)
  "Block until PARKER is unparked (→ true) or SECONDS pass (→ NIL); NIL SECONDS: no limit."
  (if seconds
      (ccl:timed-wait-on-semaphore parker seconds)
      (progn (ccl:wait-on-semaphore parker) t)))

(defun %unpark (parker) (ccl:signal-semaphore parker))

(defun %spawn (name thunk) (ccl:process-run-function name thunk))

(defun %current-native () ccl:*current-process*)

(defun %native-threads () (ccl:all-processes))

(defun %native-alive-p (native) (not (ccl:process-exhausted-p native)))

(defun %native-name (native) (ccl:process-name native))

(defun %no-op () nil)

(defun %interrupt (native function)
  "→ T once FUNCTION is queued for NATIVE, NIL when NATIVE has ended.
CCL queues FUNCTION and signals NATIVE, but loses the signal when it lands
while an UNWIND-PROTECT or a binding of the interrupt level unwinds (#6).
Any later signal runs the whole queue, so signal again, for at most about
50 ms, until FUNCTION has started."
  (let ((started nil))
    (handler-case
        (progn
          (ccl:process-interrupt native (lambda ()
                                          (setf started t)
                                          (funcall function)))
          (ccl:process-allow-schedule)
          (loop repeat 50
                until (or started (ccl:process-exhausted-p native))
                do (sleep 0.001)
                   (unless started
                     (ccl:process-interrupt native #'%no-op)))
          t)
      (error () nil))))

(defun %native-kill (native)
  (handler-case (progn (ccl:process-kill native) t)
    (error () nil)))

(defun %yield () (ccl:process-allow-schedule))

(defun %make-weak-table (test weakness)
  ;; CCL has weak keys for EQ tables only, weak values for every test
  (make-hash-table :test test :weak weakness))

(defun %call-with-stack-guard (function) (funcall function))

;;; No native fast paths: CCL has no timed lock grab and hides semaphore
;;; counts, so locks and semaphores use the grant tokens in common.lisp.

(defconstant +native-locks+ nil)
(defconstant +native-semaphores+ nil)

(defconstant +fibers+ nil)

(defmacro %allow-interrupts (&body body)
  "Inside %WITHOUT-INTERRUPTS: run BODY (a blocking wait) open to interrupts."
  `(ccl:with-interrupts-enabled ,@body))

(defmacro %with-local-interrupts (&body body)
  "Lexically inside %WITHOUT-INTERRUPTS: run BODY with interrupts enabled."
  `(ccl:with-interrupts-enabled ,@body))

(defun %debugger-bindings (hook)
  "→ (values variables values) that make an unhandled error call HOOK. CCL's
break loop skips *DEBUGGER-HOOK* in batch mode (--batch) or when
*BREAK-ON-ERRORS* is false, so the thread binds both."
  (values '(*debugger-hook* ccl:*break-on-errors* ccl::*batch-flag*)
          (list hook t nil)))
