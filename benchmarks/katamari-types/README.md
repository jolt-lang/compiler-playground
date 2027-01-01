# Katamari types and JVM interop

These probes cover [issue #51](https://github.com/jolt-lang/compiler-playground/issues/51).
Run them from the repository root with Blood 0.0.26, Babashka, Node,
the Clojure CLI and a JDK with `javap`.

```sh
make bloodbuild light-cljs-build
bb benchmarks/katamari-types/bench.bb
```

The harness checks results, diagnostics, cache behavior, selected operations
and executed calls. Timing differences never determine pass or fail.
The numbers below are medians from three runs on an Apple M3 Ultra macOS VM
with Node 26.12.1, Clojure 1.12.7 and OpenJDK 25.0.2.

## What changed in the event pipeline

The example maps inputs to tagged events, keeps labels with a named
predicate and counts their payloads. Every variant returns `[3 2 0]` for
`[42 "one" "xy" -1 ""]` and the same 18 lengths for the timed input.

* **No inference** uses `--no-katamari-infer` on unannotated code.
* **Stock** uses `--no-katamari-opt`. Inference runs and the emitted JS must
  match the first variant byte for byte.
* **Direct length** replaces the final `count` by `.-length` in the stock
  source. This isolates dispatch on the known input.
* **Per key** computes the tag and payload separately from one boolean.
  The map loses their correlation. Private buffer reuse remains available.
* **String guard** uses the private buffer with an explicit `string?` test,
  direct length on success and generic `count` otherwise.
* **Inferred** compiles the original source with advanced optimization.
  The producer relates each tag to its payload, and `filterv` retains
  only the variant selected by `label?`.

| Variant | Compile (ms) | Peak RSS (MiB) | JS (bytes) | Node (ms per 2,000 calls) | Heap growth (bytes/call) |
| --- | ---: | ---: | ---: | ---: | ---: |
| No inference | 10.8 | 20.8 | 117,681 | 3.140 | 7,728 |
| Stock | 11.5 | 21.7 | 117,681 | 3.139 | 7,722 |
| Direct length | 11.0 | 21.7 | 117,630 | 3.021 | 7,717 |
| Per key | 10.4 | 21.7 | 52,499 | 2.250 | 5,563 |
| String guard | 10.4 | 21.7 | 52,508 | 2.143 | 5,563 |
| Inferred | 10.3 | 21.7 | 52,433 | 2.124 | 5,563 |

The compiler uses the same advanced optimization level in every row.
Compile time is the median of five new processes. Peak RSS comes from a
separate run under `/usr/bin/time`. Sizes include the minified runtime
retained by each program. Eliminating the transient-vector path also makes
unused runtime code removable, so the size change depends on the application.

The [Node driver](measure.mjs) checks the example and the complete
32-element input, warms up for 200 calls, then checks the result after
each of seven timed batches of 2,000 calls. Each variant runs in a fresh
process in every position in a rotating order. The table uses the median
of those process medians. Heap growth is the median change in V8
`heapUsed` over five batches of 200 calls, each starting after an explicit
GC. Collection during a batch can affect this estimate. The counters below
give a separate measure of how many vectors are finalized.

| Variant | Generic `count` sites | Executed generic counts | Executed `string?` tests | `persistent!` calls | Buffer conversions to vector |
| --- | ---: | ---: | ---: | ---: | ---: |
| Stock | 1 | 18 | 32 | 3 | 0 |
| Direct length | 0 | 0 | 32 | 3 | 0 |
| Per key | 1 | 18 | 32 | 0 | 1 |
| String guard | 1 | 0 | 50 | 0 | 1 |
| Inferred | 0 | 0 | 32 | 0 | 1 |

The driver instruments a separate `--pseudo-names` build and resets its
counters after initialization. Each of the last three rows runs
`bufFiltervInPlace` and `bufMapvInPlace` once. All 32 original string tests
are in the producer. Inference removes the 18 consumer tests used by the
explicit guard.

### Invalidated and escaping values

* A direct `case` returns `[43 3 2 1024 0]`. Its one generic count site
  disappears. Changing label payloads to `[1 2]` with the same cache brings
  back the generic site and produces `[43 2 2 1024 2]`.
* The harness also runs separate producer and consumer evaluations and
  passes the escaped vector between lazy ES modules sharing a runtime.
  The consumer retains generic count, accepts a label with a vector payload
  and leaves the original events intact. The results are
  `[[3 2 0] [2] [:sample :label :label :sample :label]]` in both modes.

## Public contracts and a real Jolt visitor

[The shared contract fixture](contracts_shared.cljc) validates an order,
rejects empty item vectors, invalid quantities and extra keys on closed
lines, and exercises both explicit and dynamic signature checks. Both
compilers infer `vector<string min=1>` for `skus` and print the same value.

```clojure
["0.1.0" true false false false :rejected :rejected ["A" "B"] "A"]
```

[The invoke fixture](jolt_ir_visitor.cljc) returns `[2 1]`. The existing
[Jolt IR validator](../../jolt/jolt-core/jolt/ir.clj) accepts its extra
metadata and reports a missing `:args` in the
[changed constructor](jolt_ir_visitor_broken.cljc). Both `explain` commands
pair the `:argv` producer `make-invoke` with the `:args` consumer
`count-invoke-args` without annotations.

For timing, the harness reads `jvm-boolean-prim?` and its inline predicate
set directly from [Jolt's analyzer](../../jolt/jolt-core/jolt/analyzer/hints.clj).
It constructs and validates nodes through `jolt.ir`. Both targets classify
the six nodes as `[false true true false true false]`. The timed workload
finds 12 true results across 24 nodes.

| Variant | Compile (ms) | Peak RSS (MiB) | JS (bytes) | Node (ms per 2,000 calls) | Heap growth (bytes/call) |
| --- | ---: | ---: | ---: | ---: | ---: |
| No inference | 10.9 | 21.1 | 122,842 | 5.377 | 1,906 |
| Stock | 11.8 | 22.0 | 122,842 | 5.294 | 1,909 |
| Inferred | 11.9 | 22.0 | 122,842 | 5.265 | 1,905 |

All three visitor builds emitted byte-identical JavaScript. Inference
with optimizations disabled added 0.9 ms and 0.9 MiB on the visitor and
0.7 ms and 0.9 MiB on the pipeline. A separate `release` build of the
pipeline took 12.8 ms cold and 3.7 ms warm with nine cache entries and
unchanged JS across five reloads.

**Decision.** The pipeline went from 3.139 ms to 2.124 ms per batch. Most
of that gain appeared with private storage and generic dispatch alone.
The explicit guard and the inferred version were essentially tied
(2.143 ms and 2.124 ms). The missing-field diagnostic and removal of the
payload tests are observable, but these results give no evidence of a
general runtime gain on the visitor or across module boundaries. Keep
storage selection and dispatch in each backend. Further expansion of the
shared optimizer needs evidence from an application workload.

## JVM member selection and caching

The [interop probe](jvm_interop_probe.clj) checks both the return value
and the mutated list for the two `remove` overloads. It also covers
`StringBuilder.append`, `String.valueOf`, UTF-16 length, null arguments,
encoding, a static field and a constructor. JVM Clojure and Blood Jolt
agreed on stdout and on all three reflection warning positions. Both
rejected the separate ambiguous `(byte 97)` call before execution.
The harness compiles the probe to JVM classes and compares ten direct
member selections and one reflective call with `javap -c` and `jolt explain`.

| Measurement | Result |
| --- | --- |
| Probe wall time, JVM Clojure / Blood Jolt | 416.2 ms / 5.3 ms |
| Blood Jolt peak RSS, probe / missing-field explanation | 11.0 MiB / 7.3 MiB |
| Blood Jolt startup for `-e 1`, median of five fresh processes | 3.8 ms |
| `require` with a fresh JBC1 cache / median of five hits | 8.6 ms / 4.4 ms |
| Cold `require` peak RSS | 11.8 MiB |
| [Signature resolver source](../../blood-jolt/src/comp/jvm_signatures.blood) | 92,947 bytes |

The cold load created one cache entry. The harness backdates it and
checks that the warm loads leave its modification time unchanged.
The same output and all three warnings must replay. The probe times
include process startup and the resolver size measures source bytes.

**Boxed integers.** Blood Jolt uses one scalar integer representation.
A list created with `[1 8]` on the JVM holds boxed longs. Removing
`(identity (int 1))` through `remove(Object)` returns false there and
leaves the list unchanged. Blood Jolt returns true and leaves `[8]`.
The probe adds explicit integers on both sides to isolate overload
selection. `jolt explain` flags the representation limit on object removal.

## Blood Jolt Tier 2

The harness runs a checked `sum-n` twice for 50,000 iterations each,
then calls it with `{:n "bad"}`. Both Tier 2 and `--no-tier2` print
`[4100000 :rejected]`. With `JOLT_TIER2_THRESHOLD=1`, statistics showed
two promotions, two entries, 699,916 steps and two Katamari keyword
guards. Wall times were 10.0 ms with Tier 2 and 6.7 ms without it.
The counters establish execution of compiled code. This workload shows
no speedup.

The public Var still validates live signatures. Tier 2 uses guarded
keyword facts with deoptimization snapshots. Multi-value unboxed
calling conventions and bounds-check elimination across a Blood Jolt
helper call remain follow-up experiments.

## Annotation coverage

Run the [Jolt](../../code-generators/generated-project/README.md#type-annotations)
and [light-cljs](../../light-cljs/benchmarks/generated-project/README.md#type-annotations)
profile sweeps with `--codes A0,A1,A2,A3` to measure the cost of checking more
functions. Add `A2D3B3`, `A3M3`, `A3G3` or `A3R3` to exercise data-heavy code,
macros, large namespaces or reloads. Use `--reload` to time the reload plan.
Jolt also accepts `A1V2`.

Both generators choose sites deterministically from the same seeded program.
The candidates are worker and group entry points and single fixed-arity
integer functions in the model. Macros, variadic definitions and multi-arity
definitions are outside the denominator. The default `checked` mode uses a
[static subset of operations](../../katamari/benchmarks/annotations.bb) for
which the checker can establish operand types. It never compiles a project
to decide which sites to keep. `A1` signs up to a tenth of eligible functions
at namespace boundaries. `A2` keeps those sites and targets half, prioritizing
APIs and kernels. Both targets round up. `A3` signs the entire eligible set.

For a separate measure of checker coverage, run the following from the
repository root after building both CLIs.

```sh
bb benchmarks/katamari-types/annotations.bb --out /tmp/annotations.edn
bb benchmarks/katamari-types/annotations.bb --codes A0,A1,A2,A3,A3G3 --seeds 1,7,42 --lines 5k
bb benchmarks/katamari-types/annotations.bb --backend light --codes A3 --annotation-return int
bb benchmarks/katamari-types/annotations.bb --codes A3 --isolate --out /tmp/sites.edn
```

This suite uses `--annotation-mode probe`, so every candidate is eligible
regardless of its body. The default signature is `[:-> :int :infer]` for a
unary function. `--annotation-return int` changes the proof required at the
return without changing selection. Each result counts **whole projects**
accepted for a given backend and code. Accepted programs must match
`bb oracle.bb 42 3`. A type rejection records the first diagnostic, while
crashes, runtime failures and checksum mismatches fail the run. Blood can
stop at the first rejected form, so diagnostic counts across compilers
are not comparable. To inspect a rejection, run the corresponding generator
with the reported seed, size and code plus `--annotation-mode probe` and the
same return setting. The generated README includes the run commands.

For a finer measure, `--isolate` first removes all signatures while retaining
the imports and verifies that control. It then restores one signature at a
time and verifies each successful build against the same oracle. The report
identifies each site by namespace and function name. Use small projects for
this mode because it adds a build per signed function. Two signatures that
work independently can still interact when enabled together.

## Measuring compilation on larger projects

The [OSS suite](../../light-cljs/benchmarks/oss-apps/README.md) stages pinned
Logseq, Athens Research and Calva releases. Its leaf edits change real source
strings. The [Blood gate](../blood-gate/README.md) covers cold and warm loads,
reloads and watch events. Keep each revision's cache separate and alternate
the launch order when comparing binaries.

For a smaller experiment without external projects, generate an unannotated
workload from the repository root. The missing-key warnings on this workload
exercise both inference and output caching.

```sh
(
  set -eu
  light="$PWD/light-cljs/target/light-cljs"
  work=$(mktemp -d)
  trap 'rm -rf "$work"' EXIT
  bb light-cljs/benchmarks/generated-project/generate.bb "$work/app" --seed 42 --lines 200k
  cd "$work/app"
  expected=$(bb oracle.bb 42 3)
  for phase in cold prime warm; do
    rm -rf out/light
    if [ "$phase" = cold ]; then
      set -- --no-cache
    else
      set -- --cache-dir "$work/cache"
    fi
    "$light" release bench --jobs 1 --stats "$@" 2> "$phase.log"
    test "$(node run-light.mjs 42 3)" = "$expected"
    sed '/^light-cljs-stats/,$d' "$phase.log" | grep -E '^WARNING |^  ' > "$phase.warnings"
    grep -E '^time\.(wall|prepare-application)-ms|^cache\.output\.reused' "$phase.log"
  done
  cmp cold.warnings warm.warnings
  grep -q '^cache\.output\.reused 1$' warm.log
)
```

The cold build runs analysis, preparation and emission. The prime build
populates a fresh cache. The unchanged build should replay the same warnings
and report zero time in application preparation. The
[CLI smoke test](../../ci/katamari-smoke.sh) also checks that correcting a
missing field invalidates the warning and updates the emitted program.
