# Blood Jolt vs. Chez Jolt Expression Benchmarks

Compares one-shot CLI `-e` latency (6 expressions) and in-process warm steady-state execution (26 expressions, including 2 collection edit-chain benchmarks) between Chez Jolt and Blood Jolt, asserting exact stdout/checksum equality on every row.

## Combined Chez comparison

For a regression check against pinned Blood as well as Chez, run
`bb benchmarks/blood-gate.bb quick --suite micro`. See the
[gate guide](../blood-gate/README.md) for focused runs and raw samples.

From the repository root, run the expression benchmarks together with the collection and runtime gap benchmarks:

```sh
bb benchmarks/chez-gaps.bb all
bb benchmarks/chez-gaps.bb --list
bb benchmarks/chez-gaps.bb gaps
bb benchmarks/chez-gaps.bb "map kw-get 500k"
```

Select `cli` for process latency, `warm` for in-process expression timing, or `gaps` for in-process batches that include a final explicit GC. The combined runner uses `jolt` on PATH for Chez and `target/blood-jolt/jolt` for Blood. Set `CHEZ_JOLT` and `BLOOD_JOLT` to override them.

Run `bb benchmarks/chez-gaps.bb "gc live object arrays 100k"` to measure explicit collection latency with 100,000 live object arrays. Each array holds sixteen references to a single vector unique to that array. The first warm-up builds the fixture. Each timed sample requests one collection, then checks the array count, first array length, and last payload (checksum 200,015).

Run `bb benchmarks/chez-gaps.bb "private map spans 500k"` to sum the durations of 500,000 spans. Each iteration constructs a map, reads its two namespaced endpoints, and discards it. Tier 2 can keep the endpoints in locals and drop the unused bucket calculation. The durations cycle through 1 to 32, giving a checksum of 8,250,000.

On an Apple M3 Ultra VM, the in-suite case took 18.389 ms at `675dbfbc51` and 0.352 ms at `10c29e14cc`. Disabling Tier 2 on the latter build took 18.447 ms. These are medians across 14 fresh processes per configuration, with two warmups and five measured iterations per process. The isolated map loop took 0.355 ms on the updated build, compared with 0.351 ms for the same arithmetic written directly.

### Tagged map reduction, parser positions and sampled spans

Pass any label below to `bb benchmarks/chez-gaps.bb`. The reduction and parser
build their input vectors during warmup. The sampled trace retains every
1,024th span and reads those maps after the loop.

On an Apple M3 Ultra VM, each workload ran alone in 12 fresh processes per
runtime, rotating all six launch orders twice. Each process warmed up twice
and checked five timed results. Both tables report the median of the process
medians in milliseconds. Each comparison used the same source for both
Blood builds and Chez Jolt 0.8.34.

The first comparison measured the map optimizations against `d40acd22`.

| Label | Checksum | Before (ms) | After (ms) | Chez (ms) |
| --- | ---: | ---: | ---: | ---: |
| `tagged map reduction 100k` | 75,000 | 1.991 | 1.974 | 1.120 |
| `parser position map 100k` | 1,563,000,033 | 4.491 | 1.170 | 2.062 |
| `sampled map spans 500k` | 130,430,073 | 18.026 | 3.847 | 4.221 |

The parser carries line and column in registers and builds the position map
on exit. It finishes on line 1,563 at column 33. VM heap allocations per
parse fell from 100,000 to one. The trace builds a map on the branch that
retains a sample. Allocations fell from 500,520 to 1,009, including the 489
maps and storage for the growing vector. Counts come from the difference
between 13 and three calls in fresh processes, divided by ten. Both loops
ran with zero Tier 2 entries.

The second comparison measures the vector reduction changes against
`7701dac65`. The reduction counts arguments on 50,000 `:invoke` maps among
100,000 prebuilt maps. The first run used the portable analyzer's constructors.
The fixture now builds the same data directly without loading `jolt.ir`.

| Label | Before (ms) | After (ms) | Chez (ms) |
| --- | ---: | ---: | ---: |
| `tagged map reduction 100k` | 1.923 | 1.207 | 1.108 |
| `parser position map 100k` | 1.161 | 1.036 | 2.007 |
| `sampled map spans 500k` | 3.764 | 3.871 | 4.117 |

The tagged-map loop took 37% less time, closing 88% of the gap to Chez.
Blood Jolt reuses the current vector leaf and inlines the literal reducer
after checking the callee, collection and initial value. The baseline JIT
ran the loop with zero Tier 2 entries. The parser also reads successive
vector elements. Sampled spans took 2.8% longer and remained faster than
Chez in all 12 rounds. Run `bb benchmarks/blood-gate.bb quick --case warm`
to check the full warm suite against pinned Blood and Chez.

## Protocol dispatch under AOT

Run `bb benchmarks/chez-gaps.bb "protocol dispatch 500k AOT"` to compare Blood run, Chez run, Chez release build, and Chez build with `--opt --closed-world`. Each mode calls the same protocol method on one record 500,000 times per sample. The runner builds both Chez executables first and rotates execution order across three rounds. Every process warms up twice and times five batches internally. All 60 samples must return 125,020,750,000.

## Sustained requests per second

Run `bb benchmarks/chez-gaps.bb "threaded request throughput"` for natural-GC throughput. Four warmed workers serve 8,192 requests each. A single wall clock spans barrier release through the last join. The hot loop accumulates a checked scalar and leaves GC scheduling to the runtime throughout the run. The runner prints the five-process median for Chez, ordinary Blood, and Blood with a request arena.

## Threaded request throughput and p99

Run `bb benchmarks/chez-gaps.bb threaded` from the repository root. Four persistent futures each retain 4,096 reference arrays, warm up, meet at a start barrier, and serve 8,192 requests each for sustained throughput or 1,024 each for latency. Each request constructs 64 small arrays and returns a checked scalar. Both Blood modes use independent worker heaps. The arena variant also wraps each request in `jolt.arena/call-with-arena`.

The runner compares normal collection with an explicit worker-side `System/gc` every 32 requests, staggered by worker. Throughput includes worker completion, result transfer, and a final coordinator GC call. Request p99 uses the nearest rank over all 4,096 service times, including any collection inside the request interval. It excludes queueing, result transfer, and the final coordinator call. Runs use fresh processes in shuffled order and report medians across five rounds. Explicit GC has runtime-specific scope; these measurements describe application-visible behavior under each policy.

### Profiling the workers

Each future handles its entire batch locally. The coordinator waits on the futures, so inspect the four worker stacks separately. The CLI's `--stats` describes the coordinator's JIT. Workers have their own Sparkplug engines.

On macOS, build a separate binary with symbols and sample both modes from the repository root. Use the normal release binary for timing.

```sh
mkdir -p target/blood-jolt
blood build jolt.cli.main --opt 3 --lto thin --symbols -o target/blood-jolt/profile
for mode in plain arena; do
  target/blood-jolt/profile --stats benchmarks/blood-jolt-expr/threaded-gc.clj rps "$mode" &
  pid=$!
  sample "$pid" 3 1 -file "target/blood-jolt/$mode.sample"
  wait "$pid"
done
```

At `980ea44e4`, automatic GC accounted for 48% of sampled worker scheduler stacks in plain mode and 35% in arena mode on macOS arm64. The corresponding samples after optimization were 23% and 20%. These are approximate shares from individual profiles.

Previously, finite `repeat` grew a vector and converted it to a list, then the array constructor called `vec` to realize the list. The compiler can now fill a fresh local reference array directly when the original functions are in use. Workers use adaptive GC with an 8 MiB allocation threshold per domain. The array's backing storage counts toward this threshold.

To distinguish automatic collections from explicit ones, measure the change in `(jolt.host/gc-count)` inside each worker between warm-up and completion in a separate diagnostic run. In the 1,024-request latency case, the count fell from 261 to 8 per worker in plain mode and from 256 to 8 with arenas. The periodic case still collected 32 times per worker.

### Initial threaded results with direct array fills

Five-process medians from two consecutive `bb benchmarks/chez-gaps.bb threaded` runs on a shared macOS arm64 VM with Blood 0.0.26 and Chez Jolt 0.8.34. The first run used `980ea44e4`. Both runs measured Chez to show host variability. The request bodies and checksums were unchanged.

| Runtime | Sustained req/s | Latency req/s | p99 ms | Periodic GC req/s | GC p99 ms |
| --- | ---: | ---: | ---: | ---: | ---: |
| Blood before | 22,881 | 22,964 | 0.416 | 21,888 | 0.627 |
| Blood after | 157,204 | 145,668 | 0.053 | 127,299 | 0.329 |
| Blood arena before | 13,426 | 14,184 | 0.482 | 14,051 | 0.648 |
| Blood arena after | 155,710 | 140,057 | 0.063 | 125,964 | 0.331 |
| Chez, first run | 36,629 | 37,038 | 0.330 | 16,159 | 1.644 |
| Chez, second run | 33,526 | 37,583 | 0.339 | 14,567 | 1.699 |

### Request arenas with local reference arrays

The first optimization still committed the arena as soon as the request allocated a reference array. The worker heap now owns the array storage. Arena exit rewrites references in escaping arrays and discards the remaining storage. Storing a younger reference into an older array commits the arena. Primitive arrays retain their separate storage and sharing rules.

In a separate diagnostic run, `jolt.arena/call-with-arena-stats` reported 196 discarded objects, 20,752 discarded bytes and no promotions for one request. Automatic collections per worker during the latency run fell from eight to zero with request arenas and stayed at eight in ordinary mode. Both modes still collected 32 times per worker with periodic GC.

We ran two pairs of `bb benchmarks/chez-gaps.bb threaded` on the same shared macOS arm64 VM, reversing build order for the second pair. Each row gives five-process medians. The direct-fill baseline at `6a8ccdbbe` has the same Blood and benchmark sources as the rebased commit `090daffde`.

| Run | Runtime | Sustained req/s | Latency req/s | p99 ms | Periodic GC req/s | GC p99 ms |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| 1 | Blood before | 153,388 | 141,721 | 0.078 | 122,122 | 0.349 |
| 1 | Blood arena before | 150,295 | 141,793 | 0.069 | 118,895 | 0.345 |
| 1 | Chez | 31,972 | 30,503 | 0.377 | 13,302 | 1.824 |
| 2 | Blood after | 148,268 | 116,811 | 0.097 | 128,551 | 0.304 |
| 2 | Blood arena after | 200,672 | 150,257 | 0.045 | 153,492 | 0.192 |
| 2 | Chez | 21,521 | 13,722 | 4.843 | 13,505 | 1.988 |
| 3 | Blood after | 158,907 | 146,513 | 0.060 | 132,333 | 0.297 |
| 3 | Blood arena after | 202,968 | 195,814 | 0.023 | 154,578 | 0.189 |
| 3 | Chez | 35,877 | 32,079 | 0.368 | 16,147 | 1.808 |
| 4 | Blood before | 156,490 | 146,270 | 0.052 | 128,252 | 0.331 |
| 4 | Blood arena before | 154,854 | 145,438 | 0.055 | 125,457 | 0.331 |
| 4 | Chez | 36,931 | 35,642 | 0.354 | 15,621 | 1.716 |

Arena throughput rose 31–34% in both comparisons. Run 2 had unusually high latency across all three modes. Plain Blood's sustained throughput moved in opposite directions across pairs and its latency p99 rose in both. With periodic GC, throughput and p99 improved in both Blood modes in both pairs.

## Build & Run

Requires **Blood `0.0.26`** and Babashka (`bb`):

```sh
cd blood-jolt
blood pkg fetch
mkdir -p ../target/blood-jolt
blood build jolt.cli.main --opt 3 --lto thin -o ../target/blood-jolt/jolt

cd ..
bb benchmarks/chez-gaps.bb all
```

## Baseline (`spike/blood-jolt` `e38eea4f8` vs. Chez Jolt `v0.8.37-39-g3b6a8af19`)

### Category 1: One-shot CLI `-e` latency (median of 7 runs, ms)

| Expression | Chez ms | Blood ms | Relative | Output |
| --- | ---: | ---: | --- | --- |
| `trivial (+ 1 2)` | 101.81 | 3.84 | Blood 26.49x faster | `3` |
| `lazy range 10k` | 102.69 | 7.63 | Blood 13.46x faster | `25005000` |
| `group-by 10k` | 104.12 | 8.91 | Blood 11.69x faster | `17` |
| `defn + fib 25` | 104.61 | 7.35 | Blood 14.23x faster | `75025` |
| `regex re-seq 2k` | 102.23 | 6.98 | Blood 14.64x faster | `6000` |
| `map build 10k` | 104.27 | 10.57 | Blood 9.87x faster | `10000` |

### Category 2: In-process warm expressions (median of 5 runs, ms)

| Expression | Chez ms | Blood ms | Relative | Checksum |
| --- | ---: | ---: | --- | ---: |
| `loop/recur 500k` | 3.77 | 4.52 | Chez 1.20x faster | `375084213` |
| `fib 32` | 18.80 | 55.67 | Chez 2.96x faster | `2178309` |
| `tak 24 16 8` | 6.91 | 20.50 | Chez 2.97x faster | `9` |
| `vec conj 200k` | 4.71 | 33.93 | Chez 7.20x faster | `200000` |
| `vec transient 200k` | 1.85 | 7.07 | Chez 3.83x faster | `200000` |
| `vec nth 500k` | 4.93 | 9.72 | Chez 1.97x faster | `2499750000` |
| `map assoc 50k` | 8.36 | 22.06 | Chez 2.64x faster | `50000` |
| `map kw-get 500k` | 14.77 | 105.44 | Chez 7.14x faster | `12500000` |
| `lazy-seq pipe 200k` | 6.76 | 70.45 | Chez 10.43x faster | `999999517` |
| `transduce pipe 200k` | 6.70 | 7.61 | Chez 1.14x faster | `999999517` |
| `protocol dispatch 500k` | 4.46 | 42.65 | Chez 9.56x faster | `125020750000` |
| `record field 500k` | 4.04 | 28.18 | Chez 6.97x faster | `21000000` |
| `multimethod 200k` | 5.41 | 43.02 | Chez 7.96x faster | `9500000` |
| `sorted-map 20k` | 8.44 | 9.60 | Chez 1.14x faster | `199990000` |
| `regex+split 20k` | 1.68 | 18.96 | Chez 11.31x faster | `80000` |
| `fiber+chan 2k` | 35.30 | 1.91 | Blood 18.44x faster | `5997000` |
| `one-shot call-cc 50k` | 1.40 | 12.47 | Chez 8.90x faster | `1250325000` |
| `multi-shot call/cc 2k` | 0.17 | 3.41 | Chez 19.73x faster | `6000` |
| `dynamic binding 50k` | 4.48 | 5.66 | Chez 1.26x faster | `1250025000` |
| `edit-chain assoc/dissoc 100k` | 10.57 | 69.11 | Chez 6.54x faster | `15001050000` |
| `edit-chain update/cond-> 100k` | 10.21 | 67.41 | Chez 6.60x faster | `5001300000` |

Summary (21 rows): `Blood faster=1 | <=1.5x=4 | <=3x=4 | >3x=12 | geomean Blood/Chez=3.59x`.
