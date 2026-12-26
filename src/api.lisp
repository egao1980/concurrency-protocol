(in-package #:concurrency-protocol)

;;; Objects. Plain structures. A lock or semaphore holds the Lisp's own
;;; object where the kernel has a native fast path (+NATIVE-LOCKS+,
;;; +NATIVE-SEMAPHORES+); otherwise it is a guard, explicit owner / count
;;; state and a queue of grant tokens (see common.lisp). Condition
;;; variables and joins always use grant tokens.

(defstruct (thread (:constructor %make-thread-object (name &optional (state :running)))
                   (:conc-name %thread-)
                   (:predicate %threadp)
                   (:copier nil))
  "A thread. CURRENT-THREAD returns one for any thread, made here or not."
  (name nil :read-only t)
  (native nil)
  (guard (%make-guard "concurrency-protocol thread") :read-only t)
  ;; :running, then :done / :failed / :destroyed; :foreign = not made here
  (state :running)
  (results nil)
  (cause nil)
  (destroy-requested nil)
  ;; interrupts sent before the thread runs Lisp code wait here: some Lisps
  ;; (ABCL) drop a native interrupt that arrives that early
  (started nil)
  (pending '())
  (joiners (%make-waitq) :read-only t))

(defun %new-native-lock (name)
  (declare (ignorable name))
  (%native-or +native-locks+ (%nl-make name) nil))

(defstruct (lock (:constructor %make-lock (name &aux (native (%new-native-lock name))))
                 (:conc-name %lock-)
                 (:predicate %lockp)
                 (:copier nil))
  "A mutual-exclusion lock. Not recursive."
  (name nil :read-only t)
  (native nil :read-only t)             ; native mutex, with +NATIVE-LOCKS+
  (guard (%native-or +native-locks+ nil (%make-guard "concurrency-protocol lock"))
         :read-only t)
  ;; OWNER is written only by the thread that holds the lock (or hands it
  ;; over under the guard), so the owner may read it without the guard
  (owner nil)                           ; native thread holding it, or NIL
  (count 0 :type unsigned-byte)         ; holds by OWNER
  (waiters (%native-or +native-locks+ nil (%make-waitq)) :read-only t))

(defstruct (recursive-lock (:include lock)
                           (:constructor %make-recursive-lock
                                         (name &aux (native (%new-native-lock name))))
                           (:conc-name %recursive-lock-)
                           (:predicate %recursive-lock-p)
                           (:copier nil))
  "A lock its owner may acquire again; released as many times.")

(defun %new-native-semaphore (name count)
  (declare (ignorable name count))
  (%native-or +native-semaphores+ (%ns-make name count) nil))

(defstruct (semaphore (:constructor %make-semaphore
                                    (name initial &aux
                                          (native (%new-native-semaphore name initial))
                                          (permits (%native-or +native-semaphores+ 0 initial))))
                      (:conc-name %semaphore-)
                      (:predicate %semaphorep)
                      (:copier nil))
  "A counting semaphore."
  (name nil :read-only t)
  (native nil :read-only t)             ; native semaphore, with +NATIVE-SEMAPHORES+
  (guard (%native-or +native-semaphores+ nil (%make-guard "concurrency-protocol semaphore"))
         :read-only t)
  (permits 0 :type unsigned-byte)
  (waiters (%native-or +native-semaphores+ nil (%make-waitq)) :read-only t))

(defstruct (condition-variable (:constructor %make-condition-variable (name))
                               (:conc-name %cv-)
                               (:predicate %condition-variable-p)
                               (:copier nil))
  "A condition variable, used with a LOCK."
  (name nil :read-only t)
  (guard (%make-guard "concurrency-protocol condition variable") :read-only t)
  (waiters (%make-waitq) :read-only t))

(defmethod print-object ((object thread) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (format stream "~S ~(~A~)" (%thread-name object) (%thread-state object))))

(defmethod print-object ((object lock) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (prin1 (%lock-name object) stream)))

(defmethod print-object ((object semaphore) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (prin1 (%semaphore-name object) stream)))

(defmethod print-object ((object condition-variable) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (prin1 (%cv-name object) stream)))

(defvar *default-special-bindings* '()
  "Alist (SYMBOL . VALUE) bound in every new thread; MAKE-THREAD's :INITIAL-BINDINGS win.")

(define-operator concurrency-implementation ()
  "→ :SBCL, :CCL, :ECL, :ABCL or :MISER."
  (%implementation))

(define-operator concurrency-features ()
  "→ a fresh plist (:LOCKS how :SEMAPHORES how :CONDITION-VARIABLES how
:JOINS how). How is :NATIVE where the operations use the Lisp's own object,
:TOKENS where they run on this library's grant tokens."
  (list :locks (%native-or +native-locks+ :native :tokens)
        :semaphores (%native-or +native-semaphores+ :native :tokens)
        :condition-variables :tokens
        :joins :tokens))

;;; Threads

(defvar *self* nil
  "The THREAD object of a thread made by MAKE-THREAD, bound in that thread.")

(defvar *destroy-tag* nil
  "Bound to the thread object while DESTROY-THREAD may throw to it.")

(defvar *registry-guard* (%make-guard "concurrency-protocol registry"))

(defvar *registry* (%make-weak-table 'eq #+ccl :value #-ccl :key-and-value)
  "Native thread → THREAD object. Guarded by *REGISTRY-GUARD*. An entry stays
from the spawn until nobody uses the THREAD object: ALL-THREADS may still see
the native thread of one that has ended (#12). The two reference each other,
so ABCL needs both weak to drop an entry (#13); CCL has no such table and
drops it with weak values alone.")

(defun %spawn-registered (thread thunk)
  "Start THUNK in a native thread for THREAD. Under the registry guard, so that
ALL-THREADS never sees the native thread without its THREAD object."
  (let ((failure nil))
    (%with-guard (*registry-guard*)
      (handler-case (let ((native (%spawn (%thread-name thread) thunk)))
                      (setf (%thread-native thread) native
                            (gethash native *registry*) thread))
        (error (condition) (setf failure condition))))
    (when failure (error failure))))

(defun %native-label (native)
  (let ((name (%native-name native)))
    (cond ((stringp name) name)
          (name (princ-to-string name))
          (t "Anonymous thread"))))

(defun %wrapper (native)
  "Under the registry guard: → the THREAD object of NATIVE, made on first use."
  (or (gethash native *registry*)
      (let ((thread (%make-thread-object (%native-label native) :foreign)))
        (setf (%thread-native thread) native
              (gethash native *registry*) thread))))

(defun %finish (thread state results cause)
  "Store how THREAD ended and wake every joiner."
  (%without-interrupts
    (%with-guard ((%thread-guard thread))
      (setf (%thread-results thread) results
            (%thread-cause thread) cause
            (%thread-state thread) state)
      (loop for token = (%dequeue (%thread-joiners thread))
            while token do (%grant token)))))

(defun %trampoline (thread function symbols bound-values)
  (lambda ()
    (let ((*self* thread)
          (state :destroyed)
          (results nil)
          (cause nil))
      ;; MAKE-THREAD stores the same object, maybe only later
      (setf (%thread-native thread) (%current-native))
      (unwind-protect
           (catch thread
             (let ((*destroy-tag* thread))
               (unless (%thread-destroy-requested thread)
                 (block run
                   ;; an error fails the thread only where it would enter the debugger:
                   ;; a SIGNAL nobody handles returns NIL (#5)
                   (let ((hook (lambda (condition hook)
                                 (declare (ignore hook))
                                 (when (typep condition 'error)
                                   (setf cause condition state :failed)
                                   (return-from run)))))
                     (multiple-value-bind (hook-variables hook-values) (%debugger-bindings hook)
                       (progv hook-variables hook-values
                         (progv symbols bound-values
                           ;; from here on interrupts go to the native thread
                           (dolist (early (%with-guard ((%thread-guard thread))
                                            (setf (%thread-started thread) t)
                                            (shiftf (%thread-pending thread) '())))
                             (funcall early))
                           (setf results (multiple-value-list (funcall function))
                                 state :done)))))))))
        (%finish thread state results cause)))))

(define-operator threadp (object)
  (%threadp object))

(define-operator make-thread (function &key name initial-bindings)
  "Start a thread calling FUNCTION (a function or symbol). It sees global
values plus *DEFAULT-SPECIAL-BINDINGS* (read now) and :INITIAL-BINDINGS,
which win. → the thread"
  (check-type function (or function symbol))
  (check-type name (or null string))
  (check-type initial-bindings list)
  (let ((bindings (remove-duplicates (append initial-bindings *default-special-bindings*)
                                     :key #'car :from-end t))
        (thread (%make-thread-object (or name "Anonymous thread"))))
    (%spawn-registered thread (%trampoline thread function
                                           (mapcar #'car bindings) (mapcar #'cdr bindings)))
    thread))

(defun %await-end (thread timeout)
  "→ T once THREAD has ended, NIL when TIMEOUT runs out first."
  (if (eq (%thread-state thread) :foreign)
      (let ((deadline (%deadline timeout)))
        (loop (unless (%native-alive-p (%thread-native thread)) (return t))
              (when (and deadline (<= (%seconds-left deadline) 0)) (return nil))
              (sleep 0.01)))
      (%guarded-wait (%thread-guard thread)
                     (lambda ()
                       (cond ((not (eq (%thread-state thread) :running)) (values :done t))
                             ((%immediate-p timeout) (values :done nil))
                             (t (values :wait (%enqueue (%thread-joiners thread)
                                                        (%current-native))))))
                     (%deadline timeout))))

(define-operator join-thread (thread &key timeout)
  "Wait for THREAD. → all values its function returned, every time.
THREAD-FAILED (restart USE-VALUE) when it ended with an error or was
destroyed; JOIN-TIMEOUT (restarts RETRY, USE-VALUE) when TIMEOUT runs out."
  (check-type thread thread)
  (%check-timeout timeout)
  (loop (when (%await-end thread timeout) (return))
        (restart-case (error 'join-timeout :thread thread :seconds timeout)
          (retry ()
            :report "Wait for the thread again, with the same timeout.")
          (use-value (value)
            :report "Return a value from JOIN-THREAD."
            :interactive (lambda ()
                           (format *query-io* "Value: ")
                           (force-output *query-io*)
                           (list (read *query-io*)))
            (return-from join-thread value))))
  (ecase (%thread-state thread)
    (:done (values-list (%thread-results thread)))
    ((:failed :destroyed)
     (restart-case (error 'thread-failed :thread thread :cause (%thread-cause thread))
       (use-value (value)
         :report "Return a value from JOIN-THREAD."
         :interactive (lambda ()
                        (format *query-io* "Value: ")
                        (force-output *query-io*)
                        (list (read *query-io*)))
         value)))
    (:foreign (values))))

(define-operator thread-name (thread)
  (check-type thread thread)
  (%thread-name thread))

(define-operator current-thread ()
  "→ the THREAD object of the calling thread, the same one every time."
  (or *self*
      (let ((native (%current-native)))
        (%with-guard (*registry-guard*) (%wrapper native)))))

(define-operator thread-alive-p (thread)
  (check-type thread thread)
  (case (%thread-state thread)
    (:running t)
    (:foreign (and (%native-alive-p (%thread-native thread)) t))
    (t nil)))

(define-operator all-threads ()
  "→ the live threads"
  (let* ((natives (%native-threads))
         (threads (%with-guard (*registry-guard*) (mapcar #'%wrapper natives))))
    (remove-if-not #'thread-alive-p threads)))

(define-operator interrupt-thread (thread function)
  "Run FUNCTION in THREAD, inside its dynamic bindings. → THREAD, or NIL
when it is not alive."
  (check-type thread thread)
  (check-type function (or function symbol))
  (let ((route (if (eq (%thread-state thread) :foreign)
                   (and (%native-alive-p (%thread-native thread)) :native)
                   (%with-guard ((%thread-guard thread))
                     (cond ((not (eq (%thread-state thread) :running)) nil)
                           ((%thread-started thread) :native)
                           (t (setf (%thread-pending thread)
                                    (append (%thread-pending thread) (list function)))
                              :queued))))))
    (case route
      (:queued thread)
      (:native (and (%interrupt (%thread-native thread) function) thread))
      (t nil))))

(define-operator thread-yield ()
  (%yield)
  nil)

(define-operator destroy-thread (thread)
  "End THREAD by unwinding it: cleanups run, JOIN-THREAD signals
THREAD-FAILED with no cause. → THREAD"
  (check-type thread thread)
  (case (%thread-state thread)
    (:running
     (setf (%thread-destroy-requested thread) t)
     (%interrupt (%thread-native thread)
                 (lambda ()
                   (when (eq *destroy-tag* thread)
                     (throw thread nil)))))
    (:foreign
     (%native-kill (%thread-native thread))))
  thread)

(define-operator call-with-stack-guard (function)
  "Call FUNCTION → its values. Stack exhaustion in it reaches the caller's
handlers as a STORAGE-CONDITION and the thread stays usable. Every other exit
(a throw, a return, a condition) passes through. Only ABCL needs help here
(#15, armedbear/abcl#807); on ECL a stack overflow in a thread still ends the
process."
  (check-type function (or function symbol))
  (%call-with-stack-guard function))

;;; Locks

(define-operator lockp (object)
  (%lockp object))

(define-operator recursive-lock-p (object)
  (%recursive-lock-p object))

(define-operator make-lock (&key name)
  (%make-lock name))

(define-operator make-recursive-lock (&key name)
  (%make-recursive-lock name))

(define-operator lock-name (lock)
  (check-type lock lock)
  (%lock-name lock))

(defun %hand-off (lock)
  "Under LOCK's guard: give LOCK to the first waiter, or free it."
  (let ((next (%dequeue (%lock-waiters lock))))
    (cond (next
           (setf (%lock-owner lock) (token-owner next)
                 (%lock-count lock) 1)
           (%grant next))
          (t
           (setf (%lock-owner lock) nil
                 (%lock-count lock) 0)))))

(defun %take (lock me may-wait timeout)
  "Take LOCK for native thread ME, waiting up to TIMEOUT when MAY-WAIT.
→ T, NIL (busy or timed out), or :ALREADY when ME holds a plain LOCK."
  (%native-or +native-locks+
              (cond ((eq (%lock-owner lock) me)
                     (cond ((%recursive-lock-p lock)
                            (incf (%lock-count lock))
                            t)
                           (t :already)))
                    (t
                     ;; owner checked first: a native grab of a held mutex may error
                     (%without-interrupts
                       (when (%allow-interrupts
                               (%nl-grab (%lock-native lock) (if may-wait timeout 0)))
                         (setf (%lock-owner lock) me
                               (%lock-count lock) 1)
                         t))))
              (%guarded-wait (%lock-guard lock)
                             (lambda ()
                               (let ((owner (%lock-owner lock)))
                                 (cond ((eq owner me)
                                        (cond ((%recursive-lock-p lock)
                                               (incf (%lock-count lock))
                                               (values :done t))
                                              (t (values :done :already))))
                                       ((null owner)
                                        (setf (%lock-owner lock) me
                                              (%lock-count lock) 1)
                                        (values :done t))
                                       ((not may-wait) (values :done nil))
                                       (t (values :wait (%enqueue (%lock-waiters lock) me))))))
                             (%deadline timeout)
                             :on-granted-unwind (lambda () (%hand-off lock)))))

(defun %held-count (lock me)
  "→ how many times native thread ME holds LOCK. Only ME's own holds
decide the answer, so no guard is needed."
  (if (eq (%lock-owner lock) me) (%lock-count lock) 0))

(defun %release-one (lock me)
  "Give up one hold of LOCK. → NIL when ME does not hold it."
  (%native-or +native-locks+
              (when (eq (%lock-owner lock) me)
                (%without-interrupts
                  (when (zerop (decf (%lock-count lock)))
                    (setf (%lock-owner lock) nil)
                    (%nl-release (%lock-native lock))))
                t)
              (%with-guard ((%lock-guard lock))
                (when (eq (%lock-owner lock) me)
                  (when (zerop (decf (%lock-count lock)))
                    (%hand-off lock))
                  t))))

(defun %release-all (lock)
  "The owner gives up every hold of LOCK. → how many it had"
  (%native-or +native-locks+
              (%without-interrupts
                (prog1 (%lock-count lock)
                  (setf (%lock-owner lock) nil
                        (%lock-count lock) 0)
                  (%nl-release (%lock-native lock))))
              (%with-guard ((%lock-guard lock))
                (prog1 (%lock-count lock)
                  (%hand-off lock)))))

(defun %release-above (lock me entry)
  "Release one hold of LOCK when ME holds it more than ENTRY times."
  (when (> (%held-count lock me) entry)
    (%release-one lock me)))

(define-operator acquire-lock (lock &key (wait t) timeout)
  "Take LOCK. → T, or NIL when WAIT is NIL or TIMEOUT runs out (0: no
wait). LOCK-ALREADY-OWNED when this thread holds a plain LOCK."
  (check-type lock lock)
  (%check-timeout timeout)
  (let ((result (%take lock (%current-native)
                       (and wait (not (%immediate-p timeout)))
                       timeout)))
    (when (eq result :already)
      (error 'lock-already-owned :lock lock))
    result))

(define-operator release-lock (lock)
  "Give up one hold of LOCK. LOCK-NOT-OWNED unless this thread holds it."
  (check-type lock lock)
  (unless (%release-one lock (%current-native))
    (error 'lock-not-owned :lock lock))
  t)

(defun %call-with-free-lock (lock me function)
  "CALL-WITH-LOCK for the common case: a plain native LOCK that ME does not
hold, no timeout. The same shape and the same guarantees in one step (#17)."
  (declare (type function function))
  (%without-interrupts
    (unwind-protect
         (progn
           (loop until (%allow-interrupts (%nl-grab (%lock-native lock) nil)))
           (setf (%lock-owner lock) me
                 (%lock-count lock) 1)
           (%with-local-interrupts (funcall function)))
      ;; The body may have released it.
      (when (eq (%lock-owner lock) me)
        (setf (%lock-owner lock) nil
              (%lock-count lock) 0)
        (%nl-release (%lock-native lock))))))

(define-operator (call-with-lock :operation with-lock) (lock function &key timeout)
  (check-type lock lock)
  (%check-timeout timeout)
  (when (and +native-locks+ (null timeout) (functionp function)
             (not (%recursive-lock-p lock)))
    (let ((me (%current-native)))
      (unless (eq (%lock-owner lock) me)
        (return-from call-with-lock
          (%call-with-free-lock lock me function)))))
  (let* ((me (%current-native))
         (entry (%held-count lock me)))
    (when (and (plusp entry) (not (%recursive-lock-p lock)))
      (error 'lock-already-owned :lock lock))
    ;; WITH-MUTEX's shape (#4): interrupts are deferred except while waiting
    ;; and in the body, so an unwind (DESTROY-THREAD) can neither land between
    ;; a grab and its record nor cut the release short. The cleanup reads
    ;; the hold count, so no window can leak a hold.
    (%without-interrupts
      (unwind-protect
           (%with-local-interrupts
            (loop (when (%take lock me (not (%immediate-p timeout)) timeout)
                    (return))
                  (restart-case (error 'lock-timeout :lock lock :seconds timeout)
                    (retry ()
                      :report "Wait for the lock again, with the same timeout.")
                    (use-value (value)
                      :report "Return a value from WITH-LOCK without running its body."
                      :interactive (lambda ()
                                     (format *query-io* "Value: ")
                                     (force-output *query-io*)
                                     (list (read *query-io*)))
                      (return-from call-with-lock value))))
            (funcall function))
        (%release-above lock me entry)))))

(defmacro with-lock ((lock &key timeout) &body body)
  "Run BODY holding LOCK. :TIMEOUT runs out → LOCK-TIMEOUT (restarts RETRY, USE-VALUE)."
  (let ((function (gensym "BODY")))
    `(flet ((,function () ,@body))
       (declare (dynamic-extent #',function))
       (call-with-lock ,lock #',function
                       ,@(when timeout `(:timeout ,timeout))))))

;;; Semaphores

(define-operator semaphorep (object)
  (%semaphorep object))

(define-operator make-semaphore (&key name (count 0))
  (check-type count (integer 0))
  (%make-semaphore name count))

(define-operator semaphore-name (semaphore)
  (check-type semaphore semaphore)
  (%semaphore-name semaphore))

(define-operator semaphore-count (semaphore)
  (check-type semaphore semaphore)
  (%native-or +native-semaphores+
              (%ns-count (%semaphore-native semaphore))
              (%with-guard ((%semaphore-guard semaphore))
                (%semaphore-permits semaphore))))

(defun %post (semaphore n)
  "Under SEMAPHORE's guard: hand N permits to waiters, the rest to the count."
  (let ((queue (%semaphore-waiters semaphore)))
    (loop repeat n
          do (let ((next (%dequeue queue)))
               (if next
                   (%grant next)
                   (incf (%semaphore-permits semaphore)))))))

(define-operator signal-semaphore (semaphore &key (count 1))
  (check-type semaphore semaphore)
  (check-type count (integer 1))
  (%native-or +native-semaphores+
              (%ns-signal (%semaphore-native semaphore) count)
              (%with-guard ((%semaphore-guard semaphore))
                (%post semaphore count)))
  t)

(define-operator wait-on-semaphore (semaphore &key timeout)
  "Take one permit. → T, or NIL when TIMEOUT runs out (0: no wait)."
  (check-type semaphore semaphore)
  (%check-timeout timeout)
  (%native-or +native-semaphores+
              (and (%ns-wait (%semaphore-native semaphore)
                             (if (%immediate-p timeout) 0 timeout))
                   t)
              (%guarded-wait (%semaphore-guard semaphore)
                             (lambda ()
                               (cond ((plusp (%semaphore-permits semaphore))
                                      (decf (%semaphore-permits semaphore))
                                      (values :done t))
                                     ((%immediate-p timeout) (values :done nil))
                                     (t (values :wait (%enqueue (%semaphore-waiters semaphore)
                                                                (%current-native))))))
                             (%deadline timeout)
                             :on-granted-unwind (lambda () (%post semaphore 1)))))

;;; Condition variables

(define-operator condition-variable-p (object)
  (%condition-variable-p object))

(define-operator make-condition-variable (&key name)
  (%make-condition-variable name))

(define-operator condition-variable-name (condition-variable)
  (check-type condition-variable condition-variable)
  (%cv-name condition-variable))

(defun %notify (condition-variable n)
  "Under CONDITION-VARIABLE's guard: wake up to N waiters (NIL: all)."
  (let ((queue (%cv-waiters condition-variable)))
    (loop for i from 0
          while (or (null n) (< i n))
          do (let ((next (%dequeue queue)))
               (if next (%grant next) (return))))))

(defun %relock (lock me holds)
  "Take LOCK again for ME, untimed, and restore its hold count."
  (loop until (eq (%take lock me t nil) t))
  (setf (%lock-count lock) holds))

(define-operator condition-wait (condition-variable lock &key timeout)
  "Release LOCK and wait for a notify. → T when woken, NIL when TIMEOUT
runs out; LOCK is held again either way, and on a non-local exit."
  (check-type condition-variable condition-variable)
  (check-type lock lock)
  (%check-timeout timeout)
  (let ((me (%current-native))
        (holds 0))
    (when (zerop (%held-count lock me))
      (error 'lock-not-owned :lock lock))
    ;; the re-lock runs in a cleanup an interrupt cannot cut short (#4)
    (%without-interrupts
      (unwind-protect
           (%with-local-interrupts
            ;; the token is queued before LOCK is let go: no lost notify
            (%guarded-wait (%cv-guard condition-variable)
                           (lambda ()
                             (values :wait (%enqueue (%cv-waiters condition-variable) me)))
                           (%deadline timeout)
                           :before-park (lambda ()
                                          (%without-interrupts
                                            (setf holds (%release-all lock))))
                           :on-granted-unwind (lambda () (%notify condition-variable 1))))
        (when (plusp holds)
          (%relock lock me holds))))))

(define-operator condition-notify (condition-variable)
  "Wake at least one waiter. The lock is not needed."
  (check-type condition-variable condition-variable)
  (%with-guard ((%cv-guard condition-variable))
    (%notify condition-variable 1))
  nil)

(define-operator condition-broadcast (condition-variable)
  "Wake every waiter. The lock is not needed."
  (check-type condition-variable condition-variable)
  (%with-guard ((%cv-guard condition-variable))
    (%notify condition-variable nil))
  nil)

;;; Weak hash tables

(define-operator make-weak-hash-table (&key (weakness :value)
                                            (test (if (eq weakness :key) 'eq 'eql)))
  "→ a CL hash table that drops an entry once nothing else references its
value (:WEAKNESS :VALUE) or its key (:KEY, only with :TEST EQ). TEST is EQ,
EQL, EQUAL or EQUALP. A collection drops entries at some later time, so
GETHASH may still find one. An entry whose key references its value, or the
other way round, may stay for good. The table has no lock: threads that
share it need one."
  (check-type weakness (member :key :value))
  (if (eq weakness :key)
      (check-type test (eql eq))
      (check-type test (member eq eql equal equalp)))
  (%make-weak-table test weakness))
