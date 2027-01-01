# concurrency-protocol

Portable threads, locks, semaphores and condition variables for cl-stack,
written per Lisp for SBCL, CCL, ECL, ABCL and Miser (no bordeaux-threads).
Atomics and CAS stay in [atomic-protocol](https://github.com/egao1980/atomic-protocol).

Status: **0.5.0, alpha**. The API is in the
[capability brief](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/concurrency.md)
and the tests in `tests/` (egao1980/cl-stack#883).

How it works: `src/impl/<lisp>.lisp` maps a small kernel (guard mutex,
parker semaphore, native threads) onto each Lisp's own primitives. On that
kernel, `src/common.lisp` and `src/api.lisp` build locks, semaphores,
condition variables and joins from grant tokens: a waiter parks on a token,
and whoever frees the resource hands it over under the guard. Where a Lisp
has the exact operation, locks and semaphores use its native object instead:

| | SBCL | CCL | ECL | ABCL | Miser | Miser, fiber kernel |
|---|---|---|---|---|---|---|
| locks | native | tokens | tokens | native | native | fibers |
| semaphores | native | tokens | native | native | native | fibers |
| condition variables, joins | tokens | tokens | tokens | tokens | tokens | tokens |

`(concurrency-features)` returns this table for the running Lisp, and what the
kernel in use can do (`:kernel`, `:parallelism`, `:preemption`, `:interrupts`,
`:host-bindings`, `:unhandled-signal`).

A new Lisp needs only the kernel. Lisps without one load the system and
signal `unsupported-implementation` from every operator.

```lisp
(defvar *lock* (stack-concurrency:make-lock :name "jobs"))
(stack-concurrency:join-thread
 (stack-concurrency:make-thread
  (lambda () (stack-concurrency:with-lock (*lock* :timeout 5) :done))
  :name "worker"))
```

`make-weak-hash-table` returns a plain CL hash table that drops an entry once
nothing else references its value, for example to share equal objects:

```lisp
(defvar *interned* (stack-concurrency:make-weak-hash-table :test 'equal :weakness :value))
```

`:weakness :key` needs `:test eq`. The table has no lock of its own.

`call-with-stack-guard` calls a function that may exhaust the stack, for
example a server's request handler. The overflow reaches your handlers as a
`storage-condition` and the thread goes on:

```lisp
(handler-case (stack-concurrency:call-with-stack-guard #'handle-request)
  (storage-condition () :too-deep))
```

SBCL, CCL and Miser do this already. ABCL 1.9.3 may instead lose the thread
([armedbear/abcl#807](https://github.com/armedbear/abcl/issues/807)); there the
guard gives the call its own frame stack, so a backtrace inside it ends at the
guard. On ECL a stack overflow in a thread still ends the process.

## The fiber kernel (Miser without native threads)

Miser's single-threaded WebAssembly VM cannot make a thread. There a thread of
this library is a Miser fiber and every wait parks it, so the same code runs:
locks, semaphores, condition variables, joins. What is left is the *host*, the
stack that is no such thread: the function that JavaScript calls, a REPL, a
test. It lets the threads run with `run-scheduler`:

```lisp
;; what JavaScript calls for each message and each timer
(defun on-message (text)
  (deliver text)                       ; signals a semaphore, makes a thread, ...
  (multiple-value-bind (status seconds) (stack-concurrency:run-scheduler :time-limit 0.01)
    (ecase status
      (:runnable "0")                         ; more to run: call again soon
      (:waiting (format nil "~,3F" seconds))  ; call again in SECONDS (setTimeout)
      ((:parked :idle :native) ""))))         ; only a message can go on, or nothing to do
```

- The same host code works everywhere: with native threads, on every Lisp,
  `run-scheduler` does nothing and returns `:native`.
- A wait on the host runs the other threads meanwhile. When nothing in the image
  can end it, it signals `unwakeable-wait` (restart `retry`).
- Use `thread-sleep`. `cl:sleep` in a fiber stops the whole image.
- The kernel is chosen in the running process, also in a saved world: threads,
  except on a WebAssembly VM that cannot make one.
  `(select-concurrency-kernel :fibers)` chooses it on a native Miser too, for
  tests. Change it with no thread alive and no lock held.

Not honoured:

- *Preemption.* A thread that computes holds the image. Call `thread-yield` in
  the loop. `interrupt-thread`, `destroy-thread` and `:time-limit` act at the
  next switch.
- *Hidden host bindings.* Threads see the host's dynamic bindings. Between
  threads nothing leaks.
- *`(signal <error>)` with no handler* fails the thread; elsewhere it returns NIL.
- *Waits in a fiber of your own* (a generator) inside a thread: where it would
  have to park it gets `cannot-park`.
- *Threads across a save.* A thread that had started when the world was saved has
  ended in the new world: `join-thread` signals `thread-failed`, its cleanups did
  not run, and a lock that it held stays held.
- *A lock that cannot be had back.* When the host waits on a condition variable
  and a parked thread keeps the lock, `unwakeable-wait` names the lock. Leave
  that wait without `retry` and the lock is not held.
- *More native threads.* The kernel belongs to the one native thread of the image.

Which Miser: the system needs the module `miser-fiber`, which the fork's build has
([egao1980/miser](https://github.com/egao1980/miser)). Roswell's Miser 0.1.0 does
not ship it, so this version does not load there. `tests/miser/run.sh
threads|fibers|wasm` runs the suites on a build.

## Changes

### 0.5.0

- Miser: a second kernel for images with no native threads, where threads are
  fibers and the host drives them (#20). See above. Miser now needs `miser-fiber`.
- New on every Lisp: `run-scheduler`, `scheduler-status`, `thread-sleep`,
  `concurrency-kernel`, `select-concurrency-kernel`, and the conditions
  `unwakeable-wait`, `cannot-park`, `scheduler-busy`, `kernel-not-available`.
- `concurrency-features` has six more keys.

### 0.4.1

- `with-lock` on a free lock without a timeout costs about 60 ns instead of
  105 (SBCL 2.6.11; `sb-thread:with-mutex`: 47), with the same unwind safety,
  and its body no longer allocates a closure (#17).
- ABCL: `destroy-thread` and `interrupt-thread` no longer miss a thread that is
  leaving an `unwind-protect`; as on CCL, the library signals again for up to
  about 50 ms (#19). ABCL has no `without-interrupts`, so a destroy that lands
  just as a condition wait begins can still get lost (1 in 400 measured).

### 0.4.0

- `call-with-stack-guard`: stack exhaustion reaches handlers on ABCL too, and the thread stays usable (#15).

### 0.3.0

- `make-weak-hash-table`: weak values with any standard test, or weak keys with `eq` (#10).
- `concurrency-features`: which operations run native and which on grant tokens (#3).
- CCL: `destroy-thread` and `interrupt-thread` no longer miss a thread that is leaving an `unwind-protect` or `with-lock`. CCL loses such a signal, so the library signals again for up to about 50 ms (#6).
- `all-threads` returns one object per thread, also for a thread that is starting or ending (#12).
- ABCL: threads not made by `make-thread` leave the library's table when they end (#13).

### 0.2.0

- Miser kernel (`src/impl/miser.lisp`) on `MISER-THREAD`, which Miser ships: native mutexes and semaphores, the SBCL shape. The conformance suite passes on Miser (#8). The system depends on `miser-thread` on Miser only.

### 0.1.1

- `with-lock` and `condition-wait` follow SBCL's `with-mutex` shape: interrupts are deferred except while waiting and in the body, so `destroy-thread` can no longer leave a lock held by a dead thread (#4). Not on ABCL, which has no `without-interrupts`.
- A thread fails only when an error would reach the debugger: `(signal <error>)` with no handler returns NIL, as in CLHS (#5). `error` still ends the thread with `thread-failed` and the cause.

Tests: `cl-repo test`. Conformance cases alone: `(rove:run "concurrency-protocol/conformance")`.

MIT License.
