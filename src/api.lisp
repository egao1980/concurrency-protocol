(in-package #:concurrency-protocol)

;;; CONTRACT STUBS. Every operator signals UNIMPLEMENTED (not a
;;; CONCURRENCY-ERROR, so no test can pass on it). The solver replaces this
;;; file with per-Lisp implementations; the API is in the capability brief
;;; (cl-stack docs/capabilities/concurrency.md) and in tests/.

(define-condition unimplemented (error)
  ((operation :initarg :operation :reader unimplemented-operation))
  (:report (lambda (c s)
             (format s "concurrency-protocol stub: ~S is not implemented yet"
                     (unimplemented-operation c)))))

(defun unimplemented (operation)
  (error 'unimplemented :operation operation))

(defclass thread () ()
  (:documentation "A thread. CURRENT-THREAD returns one for any thread, made here or not."))
(defclass lock () ()
  (:documentation "A mutual-exclusion lock. Not recursive."))
(defclass recursive-lock (lock) ()
  (:documentation "A lock its owner may acquire again; released as many times."))
(defclass semaphore () ()
  (:documentation "A counting semaphore."))
(defclass condition-variable () ()
  (:documentation "A condition variable, used with a LOCK."))

(defvar *default-special-bindings* '()
  "Alist (SYMBOL . VALUE) bound in every new thread; MAKE-THREAD's :INITIAL-BINDINGS win.")

(defun concurrency-implementation () (unimplemented 'concurrency-implementation))

;;; threads
(defun threadp (object) (declare (ignore object)) (unimplemented 'threadp))
(defun make-thread (function &key name initial-bindings)
  (declare (ignore function name initial-bindings))
  (unimplemented 'make-thread))
(defun join-thread (thread &key timeout)
  (declare (ignore thread timeout))
  (unimplemented 'join-thread))
(defun thread-name (thread) (declare (ignore thread)) (unimplemented 'thread-name))
(defun current-thread () (unimplemented 'current-thread))
(defun all-threads () (unimplemented 'all-threads))
(defun thread-alive-p (thread) (declare (ignore thread)) (unimplemented 'thread-alive-p))
(defun interrupt-thread (thread function)
  (declare (ignore thread function))
  (unimplemented 'interrupt-thread))
(defun thread-yield () (unimplemented 'thread-yield))
(defun destroy-thread (thread) (declare (ignore thread)) (unimplemented 'destroy-thread))

;;; locks
(defun lockp (object) (declare (ignore object)) (unimplemented 'lockp))
(defun recursive-lock-p (object) (declare (ignore object)) (unimplemented 'recursive-lock-p))
(defun make-lock (&key name) (declare (ignore name)) (unimplemented 'make-lock))
(defun make-recursive-lock (&key name) (declare (ignore name)) (unimplemented 'make-recursive-lock))
(defun lock-name (lock) (declare (ignore lock)) (unimplemented 'lock-name))
(defun acquire-lock (lock &key (wait t) timeout)
  (declare (ignore lock wait timeout))
  (unimplemented 'acquire-lock))
(defun release-lock (lock) (declare (ignore lock)) (unimplemented 'release-lock))
(defun call-with-lock (lock function &key timeout)
  (declare (ignore lock function timeout))
  (unimplemented 'with-lock))
(defmacro with-lock ((lock &key timeout) &body body)
  "Run BODY holding LOCK. :TIMEOUT runs out → LOCK-TIMEOUT (restarts RETRY, USE-VALUE)."
  `(call-with-lock ,lock (lambda () ,@body) :timeout ,timeout))

;;; semaphores
(defun semaphorep (object) (declare (ignore object)) (unimplemented 'semaphorep))
(defun make-semaphore (&key name (count 0))
  (declare (ignore name count))
  (unimplemented 'make-semaphore))
(defun semaphore-name (semaphore) (declare (ignore semaphore)) (unimplemented 'semaphore-name))
(defun semaphore-count (semaphore) (declare (ignore semaphore)) (unimplemented 'semaphore-count))
(defun signal-semaphore (semaphore &key (count 1))
  (declare (ignore semaphore count))
  (unimplemented 'signal-semaphore))
(defun wait-on-semaphore (semaphore &key timeout)
  (declare (ignore semaphore timeout))
  (unimplemented 'wait-on-semaphore))

;;; condition variables
(defun condition-variable-p (object) (declare (ignore object)) (unimplemented 'condition-variable-p))
(defun make-condition-variable (&key name)
  (declare (ignore name))
  (unimplemented 'make-condition-variable))
(defun condition-variable-name (cv) (declare (ignore cv)) (unimplemented 'condition-variable-name))
(defun condition-wait (condition-variable lock &key timeout)
  (declare (ignore condition-variable lock timeout))
  (unimplemented 'condition-wait))
(defun condition-notify (condition-variable)
  (declare (ignore condition-variable))
  (unimplemented 'condition-notify))
(defun condition-broadcast (condition-variable)
  (declare (ignore condition-variable))
  (unimplemented 'condition-broadcast))
