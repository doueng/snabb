# snabb style

TigerBeetle's TIGER_STYLE ( https://github.com/tigerbeetle/tigerbeetle/blob/main/docs/TIGER_STYLE.md )
adapted to a language runtime: safety first, then performance, then the
developer's comfort, in that order, and no technical debt carried forward.
The runtime is written in Zig; the rules below are written for it and say
what would change for C. The harness (src/, test/) is Clojure under bb and follows the
last section.

## Why a dynamic language needs these rules more, not less

A Clojure program allocates on almost every expression, recurses without a
declared depth and loops until data runs out. The runtime cannot make the
program bounded. It can make itself bounded: every structure the runtime owns
has a fixed capacity chosen at start-up, every loop it runs has an upper bound
it asserts, and when the user's program exceeds a bound the runtime throws a
Clojure exception that names the bound (StackOverflowError, OutOfMemoryError,
"too many open files"), never undefined behaviour and never a silent stall.

## Safety

- **Assert.** At least two assertions per function on average: arguments,
  return values, and the invariants of every structure it touches. Pair
  them: assert a property where data is written and again where it is read
  (a HAMT node's bitmap popcount equals its slot count, on build and on
  lookup). Assertions stay on in release builds (Zig ReleaseSafe); the few
  inner loops that measurably cannot afford one move it to the loop's exit.
- **The Quint rules are assertions too.** Each invariant in model/quint has a
  runtime assertion with the same name in debug builds: `catchRestoresBindings`
  is checked at every catch, `memoOnce` on every LazySeq realisation.
- **Bound every loop and queue.** Loops over runtime structures have a
  constant upper bound in the loop condition or an assertion. Queues (the
  future thread pool's work queue, the GC mark stack, the reader's form
  stack) have fixed capacities; full is an error path that is tested.
- **No recursion in the runtime.** The reader, the analyser, the printer and
  equality use explicit stacks with fixed depth (a form nested deeper than
  the reader's stack is a reader error, as in Clojure). The evaluator's
  Clojure-level recursion runs on the runtime's own fixed call stack.
- **Static allocation of the runtime's own memory.** Everything the runtime
  needs for itself (namespace tables, the symbol and keyword intern tables,
  the call stack, the binding stack, handler stack, the GC's mark stack and
  remembered sets) is allocated once at start-up from one region whose size is
  set by limits, and never resized. User values live in the heap, which is
  one reserved address range, also sized at start-up; running out is
  OutOfMemoryError.
- **No hidden allocation in hot paths.** In Zig every function that allocates
  takes the allocator explicitly; hot paths (dispatch, var deref, keyword
  lookup, arithmetic, seq stepping) have none in their signatures, so the
  compiler shows that they cannot allocate. Allocation of Clojure values is
  explicit bump allocation in the heap, visible at each call site.
- **Errors are values.** Every syscall result is checked; errors propagate as
  Zig error unions to the point where they become a Clojure exception.
- **Limits are named.** Every bound is a constant in one file (limits.zig),
  with a comment saying why it is that size, and each one is exceeded on
  purpose in a test.
- **Simple control flow.** No function longer than 70 lines. Branch on one
  condition at a time; split compound conditions into nested ifs so each
  branch can be asserted and covered. Handle the negative space: every
  `switch` over a tag lists each tag, `else => unreachable` only where an
  assertion upstream proves it.

## Performance

- **Back-of-the-envelope first.** Before writing a component, estimate it
  against the four resources (network, disk, memory, CPU) and their latency
  and bandwidth, and write the estimate in the module's doc comment. The
  budgets in bench/budgets.edn are where these estimates are checked.
- **Batch.** The reader reads the whole file into one buffer and scans it
  with NEON; the printer writes into one buffer and flushes once; the GC
  marks in batches from its stack.
- **Data layout is the design.** Values are 64-bit words (pointer tagging,
  small integers inline); collection nodes are flat arrays with a bitmap;
  hot fields first, cold metadata out of line.
- **Distinguish control plane from data plane.** Analysis, macroexpansion and
  namespace changes may be slower and heavily asserted; the evaluator's inner
  loop and the persistent collections are the data plane and are measured.

## Naming and comments

- Names say what a thing is, with units and bounds last: `stack_depth_max`,
  `timeout_ms`, `nodes_count`. No abbreviations except the Clojure ones a
  reader knows (`ns`, `var`, `seq`, `kw`).
- Comments say why. A comment that restates the code is deleted. Each module
  starts with what it owns and which Quint model specifies it.
- Every Clojure behaviour the runtime chose to match bb rather than JVM
  Clojure cites its corpus case (corpus/core.edn) in a comment.

## Tests

- The differential harness is the test of behaviour; a unit test inside the
  runtime tests a structure's invariants (fuzzing a HAMT against a sorted
  array), not a Clojure behaviour already in the corpus.
- A bug fix adds the program that showed it to corpus/core.edn first.
- No test sleeps to wait for something; it waits on the thing with a bound.

## Zero technical debt

- A stage's gate (docs/index.html) passes completely before the next stage
  starts. Nothing ships with a known failing case outside
  corpus/divergences.edn, which records each intended difference from bb and
  why.
- No TODO comments in the runtime; open work lives in the roadmap.

## If the gate picks C instead of Zig

The rules hold; the mechanisms change. Allocation is visible because only
three functions may call the heap allocator, enforced by a lint over the
sources. Bounds checks are explicit `assert(i < n)` before every array access
in debug builds. Error unions become return codes checked with a
`must_use` attribute.

## The Clojure harness

- Generators (test/snabb/gens) only produce; properties
  (test/snabb/props) only judge; neither imports the other.
- Every loop over external data asserts a bound (`files-max`, `cases-max`,
  `nodes-max`, `runs-max`), and the thread pool has a fixed size.
- Keep files parinfer-stable: closing parens trail, indentation follows
  nesting (parinfer's check).
