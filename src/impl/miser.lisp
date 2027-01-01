;;;; Miser kernel: MISER-THREAD mutexes, semaphores and threads (the SBCL shape).
(in-package #:concurrency-protocol)

(defconstant +supported+ t)

(defun %implementation () :miser)

;;; Two kernels, chosen in the running process: native threads here, fibers
;;; (impl/miser-fibers.lisp) for images that cannot make a thread. One saved
;;; world may run with either, so nothing below is decided at load or save time.

(defconstant +fibers+ t)                ; this Lisp has the fiber kernel too

(defstruct (strand (:constructor %make-strand (&optional name thunk))
                   (:copier nil))
  "What a native thread is to the other kernel: a thread that is a fiber. The
host has a strand too, without a fiber."
  (name nil :read-only t)
  (thunk nil)
  (fiber nil)                           ; made at the first switch to it
  ;; :runnable = in the ready queue (the host: woken); :ended = never again
  (state :running :type (member :runnable :running :parked :ended))
  (deadline nil)                        ; internal real time, while it sleeps
  (pending '())                         ; interrupts, oldest first
  (deferred nil))                       ; true while interrupts must wait

(defvar *host* (%make-strand)
  "The strand of the stack that is no thread of the fiber kernel.")

(defvar *running* nil
  "NIL = kernel not decided yet in this process, :THREADS, or under the fiber
kernel the strand that runs. Only assigned, never bound: a fiber that the
program makes inside a thread does not see that thread's bindings.")

(declaim (inline %fibers-p))
(defun %fibers-p ()
  "True under the fiber kernel. One test under the native one."
  (let ((running *running*))
    (cond ((eq running :threads) nil)
          (running t)
          (t (not (eq (%decide-kernel) :threads))))))

(declaim (inline %os-thread))
(defun %os-thread () miser-thread:*current-thread*)

(defmacro %without-interrupts (&body body)
  `(miser-thread:without-interrupts ,@body))

(defun %make-guard (name) (miser-thread:make-mutex :name name))

(defmacro %with-guard ((guard) &body body)
  "Run BODY holding GUARD with interrupts deferred. BODY must not block or signal."
  `(miser-thread:without-interrupts (miser-thread:with-mutex (,guard) ,@body)))

(defun %make-parker ()
  (if (%fibers-p)
      *running*
      (miser-thread:make-semaphore :name "concurrency-protocol parker")))

(defun %park (parker seconds)
  "Block until PARKER is unparked (→ true) or SECONDS pass (→ NIL); NIL SECONDS:
no limit. Native threads only: see %FIBER-PARK."
  (if seconds
      (miser-thread:wait-on-semaphore parker :timeout seconds)
      (miser-thread:wait-on-semaphore parker)))

(defun %unpark (parker)
  (if (strand-p parker)
      (%wake-strand parker)
      (miser-thread:signal-semaphore parker)))

(defun %spawn (name thunk)
  (if (%fibers-p)
      (%spawn-strand name thunk)
      (miser-thread:make-thread thunk :name name)))

(defun %current-native ()
  "The host is its native thread under both kernels."
  (if (and (%fibers-p) (not (eq *running* *host*)))
      *running*
      (%os-thread)))

(defun %native-threads ()
  (let ((natives (miser-thread:list-all-threads)))
    (if (%fibers-p) (append (%live-strands) natives) natives)))

(defun %native-alive-p (native) (miser-thread:thread-alive-p native))

(defun %native-name (native) (miser-thread:thread-name native))

(defun %interrupt (native function)
  "→ T once FUNCTION is queued for NATIVE, NIL when NATIVE has ended."
  (cond ((strand-p native) (%interrupt-strand native function))
        ((and (%fibers-p) (eq native (%os-thread))) (%interrupt-strand *host* function))
        (t (handler-case (progn (miser-thread:interrupt-thread native function) t)
             (miser-thread:interrupt-thread-error () nil)))))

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
