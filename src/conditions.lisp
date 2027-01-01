(in-package #:concurrency-protocol)

(define-condition concurrency-error (error)
  ()
  (:documentation "Root of the conditions concurrency-protocol signals."))

(define-condition unsupported-implementation (concurrency-error)
  ((operation :initarg :operation :reader unsupported-implementation-operation
              :documentation "The operator that was called.")
   (implementation :initarg :implementation
                   :initform (lisp-implementation-type)
                   :reader unsupported-implementation-implementation
                   :documentation "LISP-IMPLEMENTATION-TYPE of this Lisp."))
  (:report (lambda (c s)
             (format s "concurrency-protocol: ~S is not supported on ~A. ~
                        Supported: SBCL, CCL, ECL and ABCL with threads."
                     (unsupported-implementation-operation c)
                     (unsupported-implementation-implementation c))))
  (:documentation "Signalled by every operator on a Lisp with no implementation."))

(define-condition kernel-not-available (concurrency-error)
  ((kernel :initarg :kernel :reader kernel-not-available-kernel)
   ;; :unsupported, or :threads-alive
   (reason :initarg :reason :reader kernel-not-available-reason))
  (:report (lambda (c s)
             (format s "concurrency-protocol: the kernel ~S is not available: ~A"
                     (kernel-not-available-kernel c)
                     (case (kernel-not-available-reason c)
                       (:threads-alive "other threads are alive")
                       (:unsupported "this Lisp, or the machine it runs on, does not support it")
                       (t (kernel-not-available-reason c))))))
  (:documentation "SELECT-CONCURRENCY-KERNEL cannot change to that kernel."))

(define-condition unwakeable-wait (concurrency-error)
  ((object :initarg :object :reader unwakeable-wait-object))
  (:report (lambda (c s)
             (format s "concurrency-protocol: nothing in this image can end the wait for ~S"
                     (unwakeable-wait-object c))))
  (:documentation "A wait outside any thread of the fiber kernel, with no thread that could end
it and no deadline to come. Restart: RETRY."))

(define-condition cannot-park (concurrency-error)
  ((object :initarg :object :reader cannot-park-object))
  (:report (lambda (c s)
             (format s "concurrency-protocol: cannot wait for ~S in a fiber that the program resumed itself; wait in its thread, or make it a thread"
                     (cannot-park-object c))))
  (:documentation "A wait, sleep or yield in a fiber of the program's own, inside a thread of the
fiber kernel."))

(define-condition scheduler-busy (concurrency-error)
  ()
  (:report "concurrency-protocol: RUN-SCHEDULER was called from a thread it runs; only the host may call it")
  (:documentation "RUN-SCHEDULER belongs to the host."))

(define-condition concurrency-timeout (concurrency-error)
  ((seconds :initarg :seconds :reader concurrency-timeout-seconds
            :documentation "The :TIMEOUT that ran out, as given."))
  (:report (lambda (c s)
             (format s "concurrency-protocol: timed out after ~A s"
                     (concurrency-timeout-seconds c))))
  (:documentation "A wait with :TIMEOUT that cannot return NIL ran out of time."))

(define-condition lock-error (concurrency-error)
  ((lock :initarg :lock :reader lock-error-lock))
  (:report (lambda (c s)
             (format s "concurrency-protocol: lock error on ~S" (lock-error-lock c))))
  (:documentation "Root of the lock conditions."))

(define-condition lock-timeout (concurrency-timeout lock-error)
  ()
  (:report (lambda (c s)
             (format s "concurrency-protocol: could not get ~S within ~A s"
                     (lock-error-lock c) (concurrency-timeout-seconds c))))
  (:documentation "WITH-LOCK :TIMEOUT ran out. Restarts: RETRY, USE-VALUE."))

(define-condition lock-not-owned (lock-error)
  ()
  (:report (lambda (c s)
             (format s "concurrency-protocol: ~S is not held by this thread"
                     (lock-error-lock c))))
  (:documentation "RELEASE-LOCK or CONDITION-WAIT on a lock the current thread does not hold."))

(define-condition lock-already-owned (lock-error)
  ()
  (:report (lambda (c s)
             (format s "concurrency-protocol: ~S is already held by this thread ~
                        and is not recursive"
                     (lock-error-lock c))))
  (:documentation "ACQUIRE-LOCK or WITH-LOCK on a non-recursive lock the current thread holds."))

(define-condition join-timeout (concurrency-timeout)
  ((thread :initarg :thread :reader join-timeout-thread))
  (:report (lambda (c s)
             (format s "concurrency-protocol: ~S did not finish within ~A s"
                     (join-timeout-thread c) (concurrency-timeout-seconds c))))
  (:documentation "JOIN-THREAD :TIMEOUT ran out. Restarts: RETRY, USE-VALUE."))

(define-condition thread-failed (concurrency-error)
  ((thread :initarg :thread :reader thread-failed-thread)
   (cause :initarg :cause :initform nil :reader thread-failed-cause
          :documentation "The unhandled error that ended the thread (the same object), or NIL when it was destroyed."))
  (:report (lambda (c s)
             (if (thread-failed-cause c)
                 (format s "concurrency-protocol: ~S ended with an error: ~A"
                         (thread-failed-thread c) (thread-failed-cause c))
                 (format s "concurrency-protocol: ~S was destroyed before it returned"
                         (thread-failed-thread c)))))
  (:documentation "JOIN-THREAD on a thread that did not return normally. Restart: USE-VALUE."))
