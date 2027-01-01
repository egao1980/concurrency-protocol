(defpackage #:concurrency-protocol
  (:use #:cl)
  (:nicknames #:stack-concurrency)
  (:export
   ;; implementation
   #:concurrency-implementation
   #:concurrency-features
   #:concurrency-kernel
   #:select-concurrency-kernel
   ;; threads
   #:thread
   #:threadp
   #:make-thread
   #:join-thread
   #:thread-name
   #:current-thread
   #:all-threads
   #:thread-alive-p
   #:interrupt-thread
   #:thread-yield
   #:thread-sleep
   #:destroy-thread
   #:*default-special-bindings*
   #:run-scheduler
   #:scheduler-status
   ;; locks
   #:lock
   #:recursive-lock
   #:lockp
   #:recursive-lock-p
   #:make-lock
   #:make-recursive-lock
   #:lock-name
   #:acquire-lock
   #:release-lock
   #:with-lock
   ;; semaphores
   #:semaphore
   #:semaphorep
   #:make-semaphore
   #:semaphore-name
   #:semaphore-count
   #:signal-semaphore
   #:wait-on-semaphore
   ;; condition variables
   #:condition-variable
   #:condition-variable-p
   #:make-condition-variable
   #:condition-variable-name
   #:condition-wait
   #:condition-notify
   #:condition-broadcast
   ;; weak hash tables
   #:make-weak-hash-table
   ;; conditions
   #:concurrency-error
   #:unsupported-implementation
   #:unsupported-implementation-operation
   #:unsupported-implementation-implementation
   #:kernel-not-available
   #:kernel-not-available-kernel
   #:kernel-not-available-reason
   #:unwakeable-wait
   #:unwakeable-wait-object
   #:cannot-park
   #:cannot-park-object
   #:scheduler-busy
   #:concurrency-timeout
   #:concurrency-timeout-seconds
   #:lock-error
   #:lock-error-lock
   #:lock-timeout
   #:lock-not-owned
   #:lock-already-owned
   #:join-timeout
   #:join-timeout-thread
   #:thread-failed
   #:thread-failed-thread
   #:thread-failed-cause
   ;; restarts (besides CLHS use-value)
   #:retry
   #:call-with-stack-guard))
