;;;; No implementation for this Lisp: every public operator signals
;;;; UNSUPPORTED-IMPLEMENTATION (see DEFINE-OPERATOR). The kernel below only
;;;; lets the common code load; no public operator reaches it.
(in-package #:concurrency-protocol)

(defconstant +supported+ nil)

(defun %unsupported (operation)
  (error 'unsupported-implementation :operation operation))

(defun %implementation () nil)
(defmacro %without-interrupts (&body body) `(progn ,@body))
(defun %make-guard (name) (declare (ignore name)) nil)
(defmacro %with-guard ((guard) &body body) `(progn ,guard ,@body))
(defun %make-parker () nil)
(defun %park (parker seconds) (declare (ignore parker seconds)) (%unsupported '%park))
(defun %unpark (parker) (declare (ignore parker)) (%unsupported '%unpark))
(defun %spawn (name thunk) (declare (ignore name thunk)) (%unsupported '%spawn))
(defun %current-native () (%unsupported '%current-native))
(defun %native-threads () (%unsupported '%native-threads))
(defun %native-alive-p (native) (declare (ignore native)) (%unsupported '%native-alive-p))
(defun %native-name (native) (declare (ignore native)) (%unsupported '%native-name))
(defun %interrupt (native function)
  (declare (ignore native function))
  (%unsupported '%interrupt))
(defun %native-kill (native) (declare (ignore native)) (%unsupported '%native-kill))
(defun %yield () (%unsupported '%yield))
(defun %make-weak-table (test weakness)
  (declare (ignore weakness))
  (make-hash-table :test test))

(defun %call-with-stack-guard (function) (declare (ignore function)) (%unsupported 'call-with-stack-guard))

(defconstant +native-locks+ nil)
(defconstant +native-semaphores+ nil)

(defconstant +fibers+ nil)
(defmacro %allow-interrupts (&body body) `(progn ,@body))

(defmacro %with-local-interrupts (&body body) `(progn ,@body))

(defun %debugger-bindings (hook) (values '(*debugger-hook*) (list hook)))
