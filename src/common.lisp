;;;; Written once for every Lisp, on the kernel in impl/<lisp>.lisp.
;;;;
;;;; Kernel every Lisp supplies (enough on its own: the grant tokens below
;;;; build locks, semaphores, condition variables and joins from it):
;;;;   +supported+ %implementation %without-interrupts %allow-interrupts
;;;;   %with-local-interrupts %debugger-bindings
;;;;   %make-guard %with-guard  %make-parker %park %unpark
;;;;   %spawn %current-native %native-threads %native-alive-p %native-name
;;;;   %interrupt %native-kill %yield %make-weak-table
;;;; Optional native fast paths, where the Lisp has the exact operation:
;;;;   +native-locks+      %nl-make %nl-grab %nl-release
;;;;   +native-semaphores+ %ns-make %ns-signal %ns-wait %ns-count
;;;; A false flag means that object runs on grant tokens.
(in-package #:concurrency-protocol)

;;; Public operators

(defmacro define-operator (name-and-options lambda-list &body body)
  "DEFUN a public operator. On a Lisp with no implementation the body is
dropped and the operator signals UNSUPPORTED-IMPLEMENTATION naming
:OPERATION (default: the operator itself)."
  (declare (ignorable lambda-list))
  (destructuring-bind (name &key (operation name))
      (if (listp name-and-options) name-and-options (list name-and-options))
    ;; +SUPPORTED+ is a constant, so one branch is dead on every Lisp
    (declare (ignorable operation))
    (let ((doc (when (and (stringp (first body)) (rest body))
                 (list (first body)))))
      (declare (ignorable doc))
      (if +supported+
          `(defun ,name ,lambda-list ,@body)
          `(defun ,name (&rest arguments)
             ,@doc
             (declare (ignore arguments))
             (error 'unsupported-implementation :operation ',operation))))))

;;; Timeouts: non-negative reals in seconds, NIL = no limit

(defmacro %fiber-lisp-or (fiber-lisp other)
  "FIBER-LISP on a Lisp that has the fiber kernel too, else OTHER. Decided at
macroexpansion, so the other branch is never compiled."
  (declare (ignorable fiber-lisp other))
  (if +fibers+ fiber-lisp other))

(defmacro %when-fibers (fibers threads)
  "FIBERS under the fiber kernel, THREADS under the native one. One test where
the Lisp has both, none elsewhere."
  (declare (ignorable fibers))
  (if +fibers+ `(if (%fibers-p) ,fibers ,threads) threads))

(defmacro %native-or (flag native portable)
  "NATIVE when the kernel constant FLAG is true, else PORTABLE, decided at
macroexpansion. The fiber kernel always takes PORTABLE."
  (if (symbol-value flag) `(%when-fibers ,portable ,native) portable))

(defmacro %native-or-by (me flag native portable)
  "%NATIVE-OR where ME, from %ME, already tells the kernel."
  (declare (ignorable me))
  (cond ((not (symbol-value flag)) portable)
        (+fibers+ `(if (strand-p ,me) ,portable ,native))
        (t native)))

;;; Slots of objects made before the kernel is known: only the constants count

(defmacro %native-slot (flag form)
  (if (symbol-value flag) form nil))

(defmacro %token-slot (flag form)
  (if (and (symbol-value flag) (not +fibers+)) nil form))

;;; What the fiber kernel adds to a wait; the plain form on every other Lisp

(defmacro %waiting ((object &key (after-retry nil after-retry-p)) form)
  "→ FORM's values. FORM leaves by a throw when the fiber kernel cannot wait:
signal why, for OBJECT. RETRY evaluates FORM again, or returns AFTER-RETRY."
  (declare (ignorable object after-retry after-retry-p))
  (if +fibers+
      (let ((wait (gensym "WAIT")) (reason (gensym "REASON")))
        `(block ,wait
           (loop
             (let ((,reason (catch '%no-wait (return-from ,wait ,form))))
               (%refuse-wait ,object ,reason)
               ,@(when after-retry-p `((return-from ,wait ,after-retry)))))))
      form))

(defmacro %deferring-own-interrupts (form)
  (if +fibers+
      `(flet ((form () ,form))
         (if (%fibers-p) (%call-deferring #'form) (form)))
      form))

(defmacro %then-deliver (form)
  "→ FORM's value, after the interrupts that it deferred."
  (if +fibers+
      `(prog1 ,form
         (when (%fibers-p) (%deliver *running*)))
      form))

(defmacro %failing-on-serious-condition ((condition &body failure) &body body)
  "The outermost level of a thread. The bottom of a fiber catches every serious
condition, also one just signalled, and an ABORT there would reach the host."
  (declare (ignorable condition failure))
  (if +fibers+
      `(flet ((body () ,@body))
         (if (%fibers-p)
             (restart-case (handler-bind ((serious-condition (lambda (,condition) ,@failure)))
                             (body))
               (abort () :report "End the thread." nil))
             (body)))
      `(progn ,@body)))

(defmacro %me ()
  "Who holds a lock: the native thread, or the strand (the host has one too)."
  '(%fiber-lisp-or (%when-fibers *running* (%os-thread)) (%current-native)))

(defmacro %check-timeout (place)
  `(check-type ,place (or null (real 0))))

(defun %immediate-p (timeout)
  "True for a :TIMEOUT that must not wait at all."
  (and timeout (zerop timeout)))

(defun %deadline (timeout)
  "Internal real time at which TIMEOUT seconds from now run out, or NIL."
  (and timeout
       (+ (get-internal-real-time)
          (ceiling (* timeout internal-time-units-per-second)))))

(defun %seconds-left (deadline)
  (/ (float (- deadline (get-internal-real-time)) 1d0)
     internal-time-units-per-second))

(defconstant +longest-park+ 100000d0
  "Longest single park in seconds; longer waits park again.")

;;; Grant tokens. A blocked thread parks on its token; whoever frees the
;;; resource (lock, permit, notify, thread end) grants the first token under
;;; the same guard, so ownership moves before the waiter wakes.

(defstruct (waitq (:constructor %make-waitq ()) (:copier nil) (:predicate nil))
  (head nil :type list)
  (tail nil :type list))

(defstruct (token (:constructor %make-token (owner queue)) (:copier nil) (:predicate nil))
  (owner nil :read-only t)
  (queue nil :read-only t)
  (state :waiting :type (member :waiting :granted :withdrawn))
  (parker (%make-parker) :read-only t))

(defun %enqueue (queue owner)
  "Under QUEUE's guard: → a new waiting token for OWNER at the end of QUEUE."
  (%when-fibers (%check-may-park) nil)  ; before anything is queued
  (let* ((token (%make-token owner queue))
         (cell (list token)))
    (if (waitq-head queue)
        (setf (cdr (waitq-tail queue)) cell)
        (setf (waitq-head queue) cell))
    (setf (waitq-tail queue) cell)
    token))

(defun %dequeue (queue)
  "Under QUEUE's guard: → the first waiting token, taken off QUEUE, or NIL."
  (let ((cell (waitq-head queue)))
    (when cell
      (setf (waitq-head queue) (cdr cell))
      (unless (cdr cell) (setf (waitq-tail queue) nil))
      (%fiber-lisp-or
       ;; skip a thread left behind in the process that saved the world
       (let ((parker (token-parker (car cell))))
         (if (and (strand-p parker) (eq (strand-state parker) :ended))
             (%dequeue queue)
             (car cell)))
       (car cell)))))

(defun %withdraw (token)
  "Under the guard: take a waiting TOKEN off its queue."
  (let* ((queue (token-queue token))
         (head (delete token (waitq-head queue) :test #'eq :count 1)))
    (setf (token-state token) :withdrawn
          (waitq-head queue) head
          (waitq-tail queue) (last head))))

(defun %grant (token)
  "Under the guard: TOKEN's waiter got what it waited for; wake it."
  (setf (token-state token) :granted)
  (%unpark (token-parker token)))

(defun %guarded-wait (guard decide deadline &key before-park on-granted-unwind)
  "Call DECIDE under GUARD. It returns (VALUES :DONE value) to finish with
VALUE at once, or (VALUES :WAIT token) after %ENQUEUE. Then call
BEFORE-PARK and park: → T once the token is granted, NIL when DEADLINE
passes first (the token is withdrawn). On a non-local exit a waiting token
is withdrawn and a granted one is passed on by ON-GRANTED-UNWIND, called
under GUARD."
  (let ((token nil)
        (finished nil))
    (unwind-protect
         (multiple-value-bind (action value)
             (%with-guard (guard)
               (multiple-value-bind (action value) (funcall decide)
                 (if (eq action :wait)
                     (setf token value)
                     (setf finished t))
                 (values action value)))
           (if (not (eq action :wait))
               value
               (progn
                 (when before-park (funcall before-park))
                 (loop
                   (when (eq (token-state token) :granted)
                     (setf finished t)
                     (return t))
                   (let ((left (and deadline (%seconds-left deadline))))
                     (when (and left (<= left 0))
                       (return (%with-guard (guard)
                                 (setf finished t)
                                 (or (eq (token-state token) :granted)
                                     (progn (%withdraw token) nil)))))
                     (%when-fibers (%fiber-park deadline)
                                   (%park (token-parker token)
                                          (if left (min left +longest-park+) nil))))))))
      (unless finished
        (when token
          (%with-guard (guard)
            (if (eq (token-state token) :granted)
                (when on-granted-unwind (funcall on-granted-unwind))
                (%withdraw token))))))))
