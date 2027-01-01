(in-package #:concurrency-protocol/conformance)

(defparameter *threads* 8
  "Threads in the contention cases.")
(defparameter *iterations* 2000
  "Operations per thread in the contention cases.")
(defparameter *long* 30
  "Timeout (s) for waits that must succeed. Hitting it is a failure.")

(defun now ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defun feature (key)
  (getf (concurrency-features) key))

(defun fibersp ()
  (eq (feature :kernel) :fibers))

(defmacro timed (form)
  "→ FORM's primary value and the seconds it took."
  (let ((start (gensym "START")))
    `(let ((,start (now)))
       (values ,form (float (- (now) ,start) 1d0)))))

(defun wait-until (predicate &key (timeout 10))
  "Poll PREDICATE every millisecond. → T once it is true, NIL after TIMEOUT s."
  (loop with deadline = (+ (now) timeout)
        when (funcall predicate) return t
        when (> (now) deadline) return nil
        do (thread-sleep 0.001)))

(defun start-threads (function &key (count *threads*) (name "conformance worker"))
  "Start COUNT threads that call (FUNCALL FUNCTION index) together. → the threads"
  (let* ((go (a:make-atomic-flag))
         (threads
           (loop for i below count
                 collect (let ((i i))
                           (make-thread
                            (lambda ()
                              (loop until (a:atomic-flag-value go) do (thread-yield))
                              (funcall function i))
                            :name (format nil "~A ~D" name i))))))
    (a:atomic-flag-test-and-set go)
    threads))

(defun join-all (threads)
  "→ the primary values of THREADS, in order"
  (mapcar (lambda (thread) (join-thread thread :timeout *long*)) threads))

(defun run-threads (function &rest args)
  (join-all (apply #'start-threads function args)))

(defun racy-incf (cell)
  "Read, yield, write: loses updates unless the caller excludes others."
  (let ((old (car cell)))
    (thread-yield)
    (setf (car cell) (1+ old))))

(defun call-while-held (lock function)
  "Hold LOCK in another thread while (FUNCALL FUNCTION holder) runs here."
  (let* ((held (make-semaphore :name "conformance held"))
         (done (make-semaphore :name "conformance done"))
         (holder (make-thread (lambda ()
                                (acquire-lock lock)
                                (signal-semaphore held)
                                (wait-on-semaphore done :timeout *long*)
                                (release-lock lock)
                                :released)
                              :name "conformance holder")))
    (unless (wait-on-semaphore held :timeout *long*)
      (error "holder thread never took ~S" lock))
    (unwind-protect (funcall function holder)
      (signal-semaphore done)
      (join-thread holder :timeout *long*))))

(defun try-from-other-thread (lock)
  "→ T when another thread can take LOCK right now (it releases it again)."
  (join-thread (make-thread (lambda ()
                              (when (acquire-lock lock :wait nil)
                                (release-lock lock)
                                t))
                            :name "conformance try")
               :timeout *long*))

(defun cons-until (predicate &key (timeout 30))
  "Make garbage until PREDICATE is true: the portable way to get collections.
→ T, or NIL after TIMEOUT seconds"
  (let ((deadline (+ (now) timeout))
        (junk nil))
    (loop
      (when (funcall predicate) (return t))
      (when (> (now) deadline) (return nil))
      (dotimes (i 200)
        (setf junk (make-array 10000 :initial-element i)))
      (thread-yield)
      ;; read JUNK, so that no compiler drops the allocation
      (unless (vectorp junk) (return nil)))))

(defun forty-two () 42)

(defvar *probe* :global
  "A special variable for the binding cases. Its global value stays :GLOBAL.")
