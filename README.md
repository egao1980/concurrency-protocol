# concurrency-protocol

Portable threads, locks, semaphores and condition variables for cl-stack,
written per Lisp for SBCL, CCL, ECL and ABCL (no bordeaux-threads).
Atomics and CAS stay in [atomic-protocol](https://github.com/egao1980/atomic-protocol).

Status: **0.1.0, alpha**. The API is in the
[capability brief](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/concurrency.md)
and the tests in `tests/` (egao1980/cl-stack#883).

How it works: `src/impl/<lisp>.lisp` maps a small kernel (guard mutex,
parker semaphore, native threads) onto each Lisp's own primitives. On that
kernel, `src/common.lisp` and `src/api.lisp` build locks, semaphores,
condition variables and joins from grant tokens: a waiter parks on a token,
and whoever frees the resource hands it over under the guard. Where a Lisp
has the exact operation, locks and semaphores use its native object instead:

| | SBCL | CCL | ECL | ABCL |
|---|---|---|---|---|
| locks | native | tokens | tokens | native |
| semaphores | native | tokens | native | native |
| condition variables, joins | tokens | tokens | tokens | tokens |

A new Lisp needs only the kernel. Lisps without one load the system and
signal `unsupported-implementation` from every operator.

```lisp
(defvar *lock* (stack-concurrency:make-lock :name "jobs"))
(stack-concurrency:join-thread
 (stack-concurrency:make-thread
  (lambda () (stack-concurrency:with-lock (*lock* :timeout 5) :done))
  :name "worker"))
```

Tests: `cl-repo test`. Conformance cases alone: `(rove:run "concurrency-protocol/conformance")`.

MIT License.
