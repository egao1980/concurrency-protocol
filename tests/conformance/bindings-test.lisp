(in-package #:concurrency-protocol/conformance)

;;; Special bindings in new threads

(deftest new-thread-sees-the-global-value
  (let ((*probe* :parent))
    (ok (eq (join-thread (make-thread (lambda () *probe*)) :timeout *long*)
            (ecase (feature :host-bindings)
              (:hidden :global)
              ;; a fiber runs on top of the stack that waits for it
              (:visible :parent)))
        "the parent's dynamic binding is not inherited"))
  (ok (eq (join-thread (make-thread
                        (lambda ()
                          (let ((*probe* :parent))
                            (join-thread (make-thread (lambda () *probe*)) :timeout *long*))))
                       :timeout *long*)
          :global)
      "nor between two threads, on any kernel"))

(deftest initial-bindings-bind-in-the-new-thread
  (let ((thread (make-thread (lambda () *probe*)
                             :initial-bindings '((*probe* . :given)))))
    (ok (eq (join-thread thread :timeout *long*) :given))))

(deftest initial-bindings-are-values-not-forms
  (let ((thread (make-thread (lambda () *probe*)
                             :initial-bindings '((*probe* . (list 1 2))))))
    (ok (equal (join-thread thread :timeout *long*) '(list 1 2)))))

(deftest initial-bindings-are-thread-local
  (let ((thread (make-thread (lambda ()
                               (setf *probe* :changed)
                               *probe*)
                             :initial-bindings '((*probe* . :given)))))
    (ok (eq (join-thread thread :timeout *long*) :changed))
    (ok (eq *probe* :global) "the global value is untouched")))

(deftest default-special-bindings-apply-to-new-threads
  (let ((*default-special-bindings* '((*probe* . :default))))
    (ok (eq (join-thread (make-thread (lambda () *probe*)) :timeout *long*) :default))
    (ok (eq (join-thread (make-thread (lambda () *probe*)
                                      :initial-bindings '((*probe* . :given)))
                         :timeout *long*)
            :given)
        ":initial-bindings win over the defaults")))

(deftest default-special-bindings-are-read-at-make-thread
  (let ((thread (let ((*default-special-bindings* '((*probe* . :at-creation))))
                  (make-thread (lambda () (thread-sleep 0.05) *probe*)))))
    (ok (eq (join-thread thread :timeout *long*) :at-creation))))
