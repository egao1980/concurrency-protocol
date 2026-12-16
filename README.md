# concurrency-protocol

Portable threads, locks, semaphores and condition variables for cl-stack,
written per Lisp for SBCL, CCL, ECL and ABCL (no bordeaux-threads).
Atomics and CAS stay in [atomic-protocol](https://github.com/egao1980/atomic-protocol).

Status: **contract**. The API is fixed by the tests in `tests/` and the
[capability brief](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/concurrency.md);
the operators are stubs until the implementation lands (egao1980/cl-stack#883).

```lisp
(defvar *lock* (stack-concurrency:make-lock :name "jobs"))
(stack-concurrency:join-thread
 (stack-concurrency:make-thread
  (lambda () (stack-concurrency:with-lock (*lock* :timeout 5) :done))
  :name "worker"))
```

Tests: `cl-repo test`. Conformance cases alone: `(rove:run "concurrency-protocol/conformance")`.

MIT License.
