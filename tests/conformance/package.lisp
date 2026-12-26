;;;; Conformance cases for concurrency-protocol. Portable: no reader
;;;; conditionals. Atomic counters and flags come from atomic-protocol.
(defpackage #:concurrency-protocol/conformance
  (:use #:cl #:rove #:concurrency-protocol)
  (:local-nicknames (#:a #:atomic-protocol))
  ;; for the tests of one implementation
  (:export #:cons-until))
