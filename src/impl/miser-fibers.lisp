;;;; Miser's fiber kernel: threads are fibers (MISER-FIBER) of the one native
;;;; thread, a wait parks its fiber, and the host drives the rest with
;;;; RUN-SCHEDULER. The waits themselves are the grant tokens of common.lisp; here
;;;; is what parks, wakes and runs a strand.
;;;;
;;;; A thread's strand is in exactly one place:
;;;;   :running   it is *RUNNING*
;;;;   :runnable  once in *READY*
;;;;   :parked    in *SLEEPERS* if it has a deadline, else only on a token
;;;;   :ended     nowhere
;;;; and in *STRANDS* until it has ended. The host's strand is in none of them.
;;;; A wake-up is a hint: whoever parked looks at its token again.
(in-package #:concurrency-protocol)

(defvar *ready* '() "Runnable strands, first come, first served.")
(defvar *ready-tail* '() "The last cons of *READY*.")
(defvar *sleepers* '() "Parked strands with a deadline, the earliest first.")
(defvar *strands* (make-hash-table :test 'eq)
  "Every strand that has not ended: what keeps a parked thread from the GC.")
(defvar *delivering* nil
  "True in an interrupt function that runs inside a wait or RUN-SCHEDULER.")

;;; Queues. Interrupts are deferred in the updates: on a native VM a Ctrl-C can
;;; still arrive anywhere.

(defun %push-ready (strand)
  (%without-interrupts
    (let ((cell (list strand)))
      (setf (strand-state strand) :runnable)
      (if *ready*
          (setf (cdr *ready-tail*) cell)
          (setf *ready* cell))
      (setf *ready-tail* cell))))

(defun %pop-ready ()
  (%without-interrupts
    (prog1 (pop *ready*)
      (unless *ready* (setf *ready-tail* '())))))

(defun %set-ready (strands)
  (%without-interrupts
    (setf *ready* strands
          *ready-tail* (last strands))))

(defun %add-sleeper (strand deadline)
  (%without-interrupts
    (setf (strand-deadline strand) deadline
          ;; behind those with the same deadline
          *sleepers* (merge 'list *sleepers* (list strand) #'< :key #'strand-deadline))))

(defun %drop-sleeper (strand)
  (%without-interrupts
    (when (strand-deadline strand)
      (setf *sleepers* (delete strand *sleepers* :test #'eq :count 1)
            (strand-deadline strand) nil))))

(defun %due-p (deadline)
  (and deadline (<= deadline (get-internal-real-time))))

(defun %next-deadline ()
  (and *sleepers* (strand-deadline (first *sleepers*))))

(defun %live-strands ()
  (loop for strand being the hash-keys of *strands* collect strand))

(defun %spawn-strand (name thunk)
  "→ a runnable strand for THUNK. Its fiber is made at the first switch."
  (let ((strand (%make-strand name thunk)))
    (setf (gethash strand *strands*) t)
    (%push-ready strand)
    strand))

(defun %wake-strand (strand)
  "STRAND shall look at what it waits for. Never switches."
  (%without-interrupts
    (when (eq (strand-state strand) :parked)
      (%drop-sleeper strand)
      (if (eq strand *host*)
          (setf (strand-state strand) :runnable)
          (%push-ready strand)))))

(defun %wake-due ()
  "Make the strands whose deadline has passed runnable, the earliest first."
  (loop while (%due-p (%next-deadline))
        do (%wake-strand (first *sleepers*))))

;;; Interrupts: kept on the strand, run by it when it goes on

(defun %own-stack-p (strand)
  "False in a fiber that the program itself resumed inside the thread STRAND."
  (or (eq strand *host*)
      (eq (miser-fiber:current-fiber) (strand-fiber strand))))

(defun %deliverable-p (strand)
  (and (strand-pending strand) (not (strand-deferred strand))))

(defun %deliver (strand)
  "Run the interrupts that came for STRAND, the caller, meanwhile."
  (when (%deliverable-p strand)
    (let ((*delivering* t))
      (loop while (%deliverable-p strand)
            do (funcall (%without-interrupts (pop (strand-pending strand))))))))

(defun %interrupt-strand (strand function)
  "→ T once FUNCTION ran (the caller's own strand) or is queued; NIL when STRAND
has ended."
  (cond ((eq (strand-state strand) :ended) nil)
        ((and (eq strand *running*) (not (strand-deferred strand)) (%own-stack-p strand))
         (funcall function)
         t)
        (t
         (%without-interrupts
           (setf (strand-pending strand) (append (strand-pending strand) (list function))))
         (unless (strand-deferred strand) (%wake-strand strand))
         t)))

(defun %call-deferring (function)
  "Call FUNCTION; interrupts for the calling strand wait until later."
  (let* ((me *running*)
         (before (strand-deferred me)))
    (unwind-protect (progn (setf (strand-deferred me) t)
                      (funcall function))
      (setf (strand-deferred me) before))))

;;; Parking. A wait that is impossible leaves by a throw, so that the operator
;;; signals only after the cleanups: the token is withdrawn, CONDITION-WAIT has
;;; its lock again.

(defun %check-may-park ()
  (unless (%own-stack-p *running*)
    (throw '%no-wait :cannot-park)))

(defun %refuse-wait (object reason)
  "Signal why the wait for OBJECT left by %NO-WAIT. Returns for a RETRY."
  (ecase reason
    (:cannot-park (error 'cannot-park :object object))
    (:unwakeable
     (restart-case (error 'unwakeable-wait :object object)
       (retry ()
         :report "Look again whether the wait can end."
         nil)))))

(defun %switch-away (strand)
  "Back to the scheduler. When Miser refuses (a pinned fiber, a foreign
callback), its error finds STRAND running and in no queue."
  (let ((back nil))
    (unwind-protect (progn (miser-fiber:yield-fiber)
                           (setf back t))
      (unless (or back (eq (strand-state strand) :running))
        (%drop-sleeper strand)
        (%set-ready (remove strand *ready* :test #'eq))
        (setf (strand-state strand) :running)))))

(defun %host-park (me deadline)
  "Run the threads until ME is woken or interrupted or DEADLINE passes."
  (setf (strand-state me) :parked)
  (unwind-protect
       (miser-fiber:with-fiber-thread ()
         (loop
           (when (or (%deliverable-p me)
                     (not (eq (strand-state me) :parked))
                     (%due-p deadline))
             (return))
           (unless (%run-one)
             (let* ((sleeper (%next-deadline))
                    (next (if (and deadline sleeper)
                              (min deadline sleeper)
                              (or deadline sleeper))))
               (if next
                   (sleep (/ (max 0 (- next (get-internal-real-time)))
                             internal-time-units-per-second))
                   (throw '%no-wait :unwakeable))))))
    (setf (strand-state me) :running)))

(defun %fiber-park (deadline)
  "Park the calling strand until it is woken or DEADLINE passes, and run the
interrupts that came meanwhile. May return early."
  (let ((me *running*))
    (cond ((%deliverable-p me))
          ((eq me *host*) (%host-park me deadline))
          (t (%without-interrupts
               (setf (strand-state me) :parked)
               (when deadline (%add-sleeper me deadline)))
             (%switch-away me)))
    (%deliver me)))

(defun %fiber-yield ()
  "To the end of the queue. On the host: one turn for each runnable thread."
  (%check-may-park)
  (let ((me *running*))
    (cond ((eq me *host*)
           (%wake-due)
           (miser-fiber:with-fiber-thread ()
             (loop repeat (length *ready*) while (%run-one))))
          (t (%push-ready me)
             (%switch-away me)))
    (%deliver me)))

(defun %fiber-sleep (deadline)
  (%check-may-park)
  (loop (%fiber-park deadline)
        (when (%due-p deadline) (return))))

;;; The scheduler: runs on the host only

(defun %forget (strand)
  "STRAND has ended. Keep nothing of it but the object."
  (%without-interrupts
    (remhash strand *strands*)
    (setf (strand-state strand) :ended
          (strand-fiber strand) nil
          (strand-thunk strand) nil
          (strand-pending strand) '())))

(defun %resume (strand)
  "Switch to STRAND until it parks, yields or ends."
  (unless (strand-fiber strand)
    (setf (strand-fiber strand)
          (miser-fiber:make-fiber (strand-thunk strand) :name (strand-name strand))))
  (let ((fiber (strand-fiber strand)))
    (setf (strand-state strand) :running
          *running* strand)
    (unwind-protect
         (handler-bind ((miser-fiber:fiber-storage-error
                          ;; no memory for its stacks: this thread fails, no other
                          (lambda (condition)
                            (when (eq (miser-fiber:fiber-state fiber) :new)
                              (miser-fiber:release-fiber fiber)
                              (%finish (%wrapper strand) :failed '() condition)
                              (return-from %resume nil)))))
           (miser-fiber:resume-fiber fiber))
      (setf *running* *host*)
      (cond ((not (miser-fiber:fiber-alive-p fiber))
             (%forget strand))
            ((eq (strand-state strand) :running)
             ;; the switch was refused, and the host gets the error
             (setf (strand-state strand) :runnable)
             (%set-ready (cons strand *ready*)))))))

(defun %run-one ()
  "→ true if there was a strand to switch to"
  (%wake-due)
  (let ((strand (%pop-ready)))
    (when strand
      (%resume strand)
      t)))

(defun %scheduler-status ()
  (let ((now (get-internal-real-time))
        (next (%next-deadline)))
    (cond ((or *ready* (not (eq *running* *host*)) (and next (<= next now)))
           (values :runnable nil))
          (next
           (values :waiting (/ (float (- next now) 1d0) internal-time-units-per-second)))
          ((plusp (hash-table-count *strands*)) (values :parked nil))
          (t (values :idle nil)))))

(defun %run-scheduler (deadline)
  (unless (eq *running* *host*)
    (error 'scheduler-busy))
  (miser-fiber:with-fiber-thread ()
    (loop
      (let* ((ran (%run-one))
             (interrupted (%deliverable-p *host*)))
        (%deliver *host*)
        ;; the limit is looked at after a switch, so 0 makes one
        (when (or (not (or ran interrupted)) (%due-p deadline))
          (return)))))
  (%scheduler-status))

;;; Which kernel

(defvar *requested-kernel* :automatic
  "What SELECT-CONCURRENCY-KERNEL was told. Kept in a saved world.")

(defun %can-make-threads-p ()
  "Only a WebAssembly VM may be without threads, and only trying tells."
  (or (not (equal (machine-type) "WASM32"))
      (handler-case (progn (miser-thread:join-thread
                            (miser-thread:make-thread (constantly t) :name "trial"))
                           t)
        (error () nil))))

(defun %automatic-kernel ()
  (if (%can-make-threads-p) :threads :fibers))

(defun %use-kernel (kernel)
  (setf *running* (if (eq kernel :fibers) *host* :threads)))

(defun %decide-kernel ()
  "→ the new *RUNNING*"
  (%use-kernel (if (eq *requested-kernel* :automatic)
                   (%automatic-kernel)
                   *requested-kernel*)))

(defun %select-kernel (kernel)
  (let ((new (if (eq kernel :automatic) (%automatic-kernel) kernel)))
    (unless (eq new (if (%fibers-p) :fibers :threads))
      (when (or *delivering* (%own-threads-alive-p))
        (error 'kernel-not-available :kernel new :reason :threads-alive))
      (when (and (eq new :threads) (not (%can-make-threads-p)))
        (error 'kernel-not-available :kernel new :reason :unsupported))
      (%use-kernel new))
    (setf *requested-kernel* kernel)
    new))

(defun %start-process ()
  "An init hook: runs in a saved world when it starts, and in the saving process
when that goes on. Miser releases the fibers of the saving process in the new
world, so their threads have ended there, as if destroyed but without cleanups."
  (let ((lost (remove-if-not (lambda (strand)
                               (and (strand-fiber strand)
                                    (miser-fiber:fiber-released-p (strand-fiber strand))))
                             (%live-strands))))
    (when lost
      (mapc #'%forget lost)
      (setf *sleepers* '()
            (strand-state *host*) :running
            (strand-pending *host*) '()
            (strand-deferred *host*) nil)
      (%set-ready (remove :ended *ready* :key #'strand-state))
      (dolist (strand lost)
        (%finish (%wrapper strand) :destroyed '() nil)))
    ;; decide again, unless a thread that goes on is running
    (unless (and (strand-p *running*)
                 (not (eq *running* *host*))
                 (not (eq (strand-state *running*) :ended)))
      (setf *running* nil))))

(pushnew '%start-process miser-sys:*init-hooks*)
