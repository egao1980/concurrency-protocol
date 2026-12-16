---
system: concurrency-protocol
test-system: concurrency-protocol/tests
brief: ../cl-stack/docs/capabilities/concurrency.md
---

# concurrency-protocol 0.1.0: threads, locks, semaphores, condition variables

Queue item: egao1980/cl-stack#883 (epic #882).

Replace the stubs in `src/api.lisp` with a real implementation per Lisp:
SBCL, CCL, ECL and ABCL, written directly on each Lisp's own primitives
(`sb-thread`, CCL processes, ECL `mp`, ABCL `threads` / `java.util.concurrent`).
Every other Lisp signals `unsupported-implementation` from every operator.

- The API, conditions and restarts are in the brief, section
  "concurrency-protocol", and in `src/package.lisp` (the export list is fixed).
- `src/conditions.lisp` is part of the contract: keep its classes, slots,
  initargs and readers. Reports may be improved.
- Layout: like atomic-protocol (`src/impl/<lisp>.lisp` chosen with
  `:if-feature` in the `.asd`). May depend on `atomic-protocol`; must not
  depend on bordeaux-threads or any other third-party library.
- Remove the `unimplemented` stub condition when nothing uses it.
- `tests/` is the spec: `concurrency-protocol/conformance` (behaviour, reusable
  by any later implementation) and `concurrency-protocol/tests` (protocol-level).
  The test-op runs both.
- Done when `cl-repo test --system concurrency-protocol/tests` passes on SBCL.
  CCL, ECL and ABCL run in CI (`test-impl`); a Lisp that cannot pass a case
  gets an issue, not a skipped assertion.
