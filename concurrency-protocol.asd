(defsystem "concurrency-protocol"
  :version "0.5.0"
  :description "Portable threads, locks, semaphores and condition variables for cl-stack: written per Lisp for SBCL, CCL, ECL, ABCL and Miser"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on
  ((:feature :miser "miser-thread")
   (:feature :miser "miser-fiber"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               ;; the kernel: one file per Lisp, on its own primitives
               (:module "impl"
                :components ((:file "sbcl" :if-feature (:and :sbcl :sb-thread))
                             (:file "ccl" :if-feature :ccl)
                             (:file "ecl" :if-feature (:and :ecl :threads))
                             (:file "abcl" :if-feature :abcl)
                             (:file "miser" :if-feature :miser)
                             (:file "miser-fibers" :if-feature :miser)
                             (:file "unsupported"
                              :if-feature (:not (:or (:and :sbcl :sb-thread) :ccl
                                                     (:and :ecl :threads) :abcl :miser)))))
               (:file "common")
               (:file "api"))
  :in-order-to ((test-op (test-op "concurrency-protocol/tests"))))

;;; The behaviour cases, kept apart so that a later implementation file or
;;; backend can run them as a conformance suite:
;;;   (rove:run "concurrency-protocol/conformance")
(defsystem "concurrency-protocol/conformance"
  :depends-on ("concurrency-protocol" (:version "atomic-protocol" "0.1.3") (:version "rove" "0.15.1"))
  :pathname "tests/conformance"
  :serial t
  :components ((:file "package")
               (:file "harness")
               (:file "threads-test")
               (:file "bindings-test")
               (:file "locks-test")
               (:file "semaphores-test")
               (:file "condition-variables-test")
               (:file "weak-tables-test")
               (:file "scheduler-test")))

(defsystem "concurrency-protocol/tests"
  :depends-on ("concurrency-protocol" "concurrency-protocol/conformance" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "protocol-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run
                                  (list (find-system "concurrency-protocol/conformance") c))
               (error "Tests failed: ~A" (component-name c)))))
