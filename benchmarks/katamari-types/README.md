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
  only the variant selected by `label?`. The private pipeline passes the
  tag and payload as fields without constructing persistent event maps.

| Variant | Compile (ms) | Peak RSS (MiB) | JS (bytes) | Node (ms per 2,000 calls) | Heap growth (bytes/call) |
| --- | ---: | ---: | ---: | ---: | ---: |
| No inference | 10.4 | 20.7 | 117,681 | 3.154 | 7,717 |
| Stock | 11.3 | 21.9 | 117,681 | 3.152 | 7,718 |
| Direct length | 11.2 | 21.9 | 117,630 | 3.027 | 7,715 |
| Per key | 10.3 | 21.9 | 41,394 | 1.900 | 2,486 |
| String guard | 10.3 | 21.9 | 41,407 | 1.804 | 2,486 |
| Inferred | 10.2 | 21.8 | 41,333 | 1.802 | 2,489 |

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
GC. Collection during a batch can affect this estimate. These counters
show the operations executed on one 32-element input.

| Variant | Generic `count` sites | Generic counts | `string?` tests | Map literals | Generic field reads | `persistent!` calls | Buffer conversions to vector |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Stock | 1 | 18 | 32 | 32 | 50 | 3 | 0 |
| Direct length | 0 | 0 | 32 | 32 | 50 | 3 | 0 |
| Per key | 1 | 18 | 32 | 0 | 0 | 0 | 1 |
| String guard | 1 | 0 | 50 | 0 | 0 | 0 | 1 |
| Inferred | 0 | 0 | 32 | 0 | 0 | 0 | 1 |

The driver instruments a separate `--pseudo-names` build and resets its
counters after initialization. Each of the last three rows runs
`bufFiltervInPlace` and `bufMapvInPlace` once. All 32 original string tests
are in the producer. Inference removes the 18 consumer tests used by the
explicit guard.

The map counters measure calls to `arrayMapOfLiteral` and `getSite`. The
filter reads 32 tags and the projection reads 18 payloads. The compiler
can use private JavaScript fields for these reads because all uses are
known. A private object can still be allocated for each event.

### Invalidated and escaping values

* A direct `case` returns `[43 3 2 1024 0]`. Its one generic count site
  disappears. Changing label payloads to `[1 2]` with the same cache brings
  back the generic site and produces `[43 2 2 1024 2]`.
* The harness also runs separate producer and consumer evaluations and
  passes the escaped vector between lazy ES modules sharing a runtime.
  The consumer retains generic count, accepts a label with a vector payload
  and leaves the original events intact. The results are
  `[[3 2 0] [2] [:sample :label :label :sample :label]]` in both modes.
* A cached namespace can extend `ILookup` or define only one side of a
  producer and consumer pair. The harness edits the last namespace in
  each of these three projects and compares the result with a clean
  build. The custom lookup must still return `999`. Both callbacks must
  agree on how to read each event across the namespace boundary.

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
| No inference | 10.7 | 21.0 | 122,842 | 5.336 | 1,912 |
| Stock | 11.7 | 22.1 | 122,842 | 5.235 | 1,911 |
| Inferred | 11.7 | 22.1 | 122,842 | 5.256 | 1,911 |

All three visitor builds emitted byte-identical JavaScript. Enabling
inference with optimizations disabled added 1.0 ms to compilation on
the visitor and 0.9 ms on the pipeline. A separate `release` build of
the pipeline took 12.4 ms cold and 3.8 ms warm with nine cache entries. All
five reloads emitted identical JavaScript.

For the event pipeline, the inferred build took 42.8% less time per batch
than stock, with about 68% less measured heap growth per call.
The per-key version gets most of that improvement despite retaining
all 18 generic counts. The explicit guard and the inferred version took
1.804 ms and 1.802 ms. This workload benefits from private storage.
The visitor saw no change in generated code and the cross-module
consumer still has to check payloads.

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
| Probe wall time, JVM Clojure / Blood Jolt | 416.2 ms / 5.7 ms |
| Blood Jolt peak RSS, probe / missing-field explanation | 11.2 MiB / 7.3 MiB |
| Blood Jolt startup for `-e 1`, median of five fresh processes | 3.7 ms |
| `require` with a fresh JBC1 cache / median of five hits | 7.4 ms / 4.1 ms |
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

The checked function reads `:probe/n` in a map that also contains `:n`
and `:other/n`. The harness runs the function twice for 50,000 iterations
each, then calls it with a string value. Both modes must return
`[4100000 :rejected]`.
The harness sets `JOLT_TIER2_THRESHOLD=1` and checks the runtime counters.
These wall times include startup and promotion.

| Read | Tier 2 (ms) | Tier 2 off (ms) | Native entries | Steps | Keyword guards |
| --- | ---: | ---: | ---: | ---: | ---: |
| `(:probe/n r)` | 9.9 | 6.7 | 2 | 699,916 | 2 |
| `(get r :probe/n)` | 9.2 | 6.7 | 2 | 899,910 | 2 |

Both probes entered native code. At this trip count the cost of
compiling the loop outweighed the savings from the guarded reads.
The public Var still checks the live signature on entry.

The [private map loops](map_loops.clj) separate steady-state runtime from
startup. All three functions compute n². Each process runs 12 trials with
n from 500,000 to 500,011. The table uses the last seven timings in each
process. The harness checks every result and inspects the compiler IR for
three native bodies, no map construction or lookup, and no bit mask from
the unused field in the tagged producer.

| Implementation | Tier 2 off (ms) | Compiled (ms) |
| --- | ---: | ---: |
| Two fields, both read | 16.798 | 0.281 |
| Tagged producer, one unused field | 20.865 | 0.273 |
| Arithmetic only | 1.504 | 0.273 |

The compiled loops can use the same arithmetic as the scalar control.
A guarded field read across a call still checks the observed input and
can return to the VM on a mismatch. A map passed to unknown code must
retain its persistent representation. Values with observable effects
still run in source order even when their fields are unused.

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
and report zero time in application preparation. Repeat with
`--code A3` on the generation command to exercise signatures.
The [CLI smoke test](../../ci/katamari-smoke.sh) also changes only signature
metadata, checks that the invalid program fails twice, and verifies that
correcting a missing field clears its warning and updates the program.
