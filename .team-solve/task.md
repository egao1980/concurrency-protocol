---
system: concurrency-protocol
test-system: concurrency-protocol/tests
brief: ../lane-cl-stack-fiber-kernel-mac-20/docs/capabilities/concurrency.md
---

# concurrency-protocol 0.5.0: a fiber kernel for images with no native threads

Queue item: egao1980/concurrency-protocol#20 (epic egao1980/cl-stack#882).

Implement the section "The fiber kernel (images with no native threads)" of the
brief: on Miser a second kernel, chosen at run time, where a thread is a Miser
fiber (`miser-fiber`) and a wait parks it; the public hook with which the host
drives it; and the same new operators on every other Lisp, where they report
`:threads` and `:native`.

## Fixed

- The API, statuses, features, conditions, restarts and decisions are in the
  brief. `src/package.lisp` has the exports. `src/conditions.lisp` has the
  condition classes: keep classes, slots, initargs and readers.
- `tests/` is the spec. Cases that need parallelism, preemption or native
  threads select themselves by `concurrency-features`.
- Native kernels keep their behaviour and their fast paths: on SBCL, CCL, ECL
  and ABCL no lock, semaphore or wait gets a new run-time check. On native Miser
  an uncontended lock may cost one test of the kernel choice.
- Public interface only: `miser-fiber`, `miser-thread`, `miser-sys` exports, no
  `pkg::internal`. Of these systems a dependency on `miser-fiber` (on Miser
  only) is new; no third-party dependency is.
- Version 0.5.0. The README gets the kernel in its table, a section on the fiber
  kernel with the host loop, what is not honoured, which Miser has
  `miser-fiber` (the fork's build; Roswell's Miser 0.1.0 does not ship it), and
  a changes entry.

## Facts about Miser (measured)

- One saved world runs on the native VM, on the WebAssembly VM with threads and
  on the one without. So nothing about the kernel may be fixed at compile, load
  or save time. `miser-sys:*init-hooks*` run when a world starts.
- On both WebAssembly VMs `(machine-type)` is "WASM32". Without threads,
  `miser-thread:make-thread` signals a SIMPLE-ERROR. `sleep` and timed waits on
  the main stack work.
- A fiber's entry catches SERIOUS-CONDITION below the program's function, so an
  unhandled `(signal <error>)` unwinds it. Keep the cause for `join-thread`.
- The host stack's dynamic bindings stay visible in fibers; those of a suspended
  fiber do not.
- Deadlines: keep them exact. A rational clock plus a single-float interval loses
  the interval.
- `loop ... minimize` over nothing returns 0 on Miser.
- A program's own fiber, resumed inside a thread, returns to the fiber that
  resumed it only by `yield-fiber` or by ending.

## Done when

All of these pass:

```bash
cl-repo test --system concurrency-protocol   # SBCL; what check-feature.sh runs
. .team-solve/miser.env                      # paths of the Miser build on this machine
tests/miser/run.sh threads                   # native Miser, native threads
tests/miser/run.sh fibers                    # native Miser, fibers
tests/miser/run.sh wasm                      # single-threaded WebAssembly VM, automatic choice
```

Each Miser run takes under a minute. Run one Lisp or WebAssembly process at a
time. The coordinator appends the three Miser results to the test log and counts
them in the verdict. CCL, ECL and ABCL run in CI.
