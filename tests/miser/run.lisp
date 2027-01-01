;;;; Run the suites on Miser under one kernel, for a Miser that Roswell does not
;;;; manage (a checkout of the fork, its WebAssembly VM). Called by run.sh.
;;;;
;;;; CONCURRENCY_KERNEL       threads (default), fibers or automatic
;;;; CONCURRENCY_TEST_TREES   ":"-separated directories with the systems
;;;; CONCURRENCY_TEST_FASLS   where the compiled files go
;;;; MISER_ASDF               asdf.lisp, for a build without the ASDF module

(let ((asdf (miser-sys:getenv "MISER_ASDF")))
  (if asdf (load asdf) (require "asdf")))

;;; miser-vm miser.mir -l tests/miser/run.lisp

(defpackage #:concurrency-protocol/miser-run
  (:use #:cl)
  (:export #:run-in-world))
(in-package #:concurrency-protocol/miser-run)

(defun env-list (name)
  (uiop:split-string (or (uiop:getenv name) "") :separator ":"))

(asdf:initialize-source-registry
 `(:source-registry
   ,@(loop for directory in (env-list "CONCURRENCY_TEST_TREES")
           unless (string= directory "")
             collect `(:tree ,directory))
   :ignore-inherited-configuration))

(asdf:initialize-output-translations
 `(:output-translations (t (,(uiop:ensure-directory-pathname (uiop:getenv "CONCURRENCY_TEST_FASLS"))
                            :**/ :*.*.*))
                        :ignore-inherited-configuration))

(asdf:load-system "concurrency-protocol/tests")

(defun print-kernel ()
  (format t "~&kernel: ~(~A~)~%features: ~(~S~)~%" (stack-concurrency:concurrency-kernel)
          (stack-concurrency:concurrency-features)))

(defun run-suites (kernel)
  (stack-concurrency:select-concurrency-kernel kernel)
  (print-kernel)
  (rove:run (list (asdf:find-system "concurrency-protocol/conformance")
                  (asdf:find-system "concurrency-protocol/tests"))))

(defun run-in-world (argument)
  "What run.js calls in a saved world: \"passed\" or \"failed\"."
  (declare (ignore argument))
  ;; no selection: the automatic choice is under test. By package, because the
  ;; VM has no source tree
  (print-kernel)
  (if (every #'identity
             (mapcar (lambda (package) (rove:run-suite (find-package package)))
                     '("CONCURRENCY-PROTOCOL/CONFORMANCE" "CONCURRENCY-PROTOCOL/TESTS")))
      "passed"
      "failed"))

(let ((world (uiop:getenv "CONCURRENCY_WORLD")))
  (when world
    (miser-exe:save-the-world world)
    (uiop:quit 0))
  (let ((passed (run-suites (intern (string-upcase (or (uiop:getenv "CONCURRENCY_KERNEL") "threads"))
                                    :keyword))))
    (finish-output)
    (uiop:quit (if passed 0 1))))
