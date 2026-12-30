# Blood Jolt Optimizing Compiler Roadmap — Methodology & Measurement Report (Epic #11)

This document is the consolidated measurement protocol, Wave 1 baseline report, and wave-by-wave tracking ledger for Epic #11 (**Blood Jolt IR-to-machine-code optimizing compiler roadmap**).

## 1. Hardware, OS, and Toolchain Snapshot

| Component | Value (Wave 1 Baseline) |
| --- | --- |
| Base commit | `8f9bb65160fc026f1a91399a7bce45e003d14d23` (`Merge pull request #12`) |
| OS / Kernel | macOS 15.7.3 — `Darwin 24.6.0 RELEASE_ARM64_VMAPPLE arm64` |
| CPU / RAM | Apple M3 Ultra (Virtual), 24 vCPUs, 32 GiB RAM |
| Blood compiler | `blood 0.0.26 (#26b18274, store vintage #33f2e756)` |
| Blood Jolt binary | `target/blood-jolt/jolt` (`jolt 0.9.0-blood`, built with `--opt 3 --lto thin`) |
| Chez Jolt reference | `/opt/homebrew/bin/jolt` (`jolt v0.8.34`) |
| Babashka harness | `babashka v1.13.230` |
| C reference compiler | Apple `clang -O2 -fno-fast-math` |
| Linux verification target | Debian 13 (`trixie`) `x86_64` / `amd64` (see Section 5.5) |

## 2. Measurement Protocol

### 2.1 Suites and Fixtures

1. **`benchmarks/opt-spike/bench.bb`** — Numeric & dispatch microbenchmark suite (`kernels.clj` + scalar `ref.c`):
   - Compares `c-O2`, `blood-interp` (`JOLT_NO_JIT=1`), `blood-run` (Wave 1 baseline: Sparkplug Tier-1 JIT, now explicitly selectable via `jolt run --no-tier2`; current default `jolt run` enables lazy Tier-2 promotion on top of Tier-1), `blood-comp` (`jolt compile --stats --require-native`), `chez-run`, `chez-build`, and `chez-opt-cw` (`--opt --closed-world`).
   - Fails nonzero on any failed subprocess, missing workload row, malformed `OPTBENCH|` output, or normalized checksum disagreement across modes.
2. **`benchmarks/opt-roadmap/partial/`** — Small realistic multi-namespace CLI fixture (`deps.edn`, `partial.util` <- `partial.core` <- `partial.main`, delayed `partial.optional`, and unused sentinel `partial.unused`):
   - Verifies deterministic namespace initialization order (`INIT|<ns>` + `TRACE|...`), checksum agreement across Blood Jolt and Chez Jolt, and that `partial.unused` is **never** loaded or initialized.
   - Measures delayed optional feature loading via `requiring-resolve` invoked **twice** inside the same process (`first-use` vs `second-use` latency) in both fresh-process and persistent-process modes.
3. **`benchmarks/opt-roadmap/bench.bb --case 50k`** — 50k-LOC generated Clojure project (`code-generators/generated-project/generate.bb --preset calibrated --lines 50k --seed 7`; `50,128` LOC, `102` worker namespaces, `126` total loaded namespaces):
   - Verifies every cold, warm, and steady-state result against the independent Babashka oracle (`code-generators/generated-project/oracle.bb`).

### 2.2 Sampling & Statistical Rules

- **Fresh-process latency runs (`--runs 10`):** 10 independent OS processes per scenario (`cold`, `warm`, `optional-cold-feature`, `optional-warm-cache`, and 50k `cold-load` / `warm-load`). Each cold run uses a fresh empty `JOLT_CACHE_DIR` with `JOLT_AOT_CACHE=1`.
- **Persistent-process steady-state batches (`--batches 5`):** 1 long-lived process per scenario, starting from a warm cache, running explicit warmup iterations plus `(System/gc)`, followed by 5 timed steady-state batches (`200` iters/batch on `partial`, `10` iters/batch on `50k`).
- **Aggregations:** Sample count (`:n`), exact `:median`, R-7 linear-interpolated `:p95` (`h = 0.95 * (n - 1)`), `:min`, `:max`, `:mean`, and full `:samples` vector stored in structured EDN (`--out FILE.edn`).
- **Peak RSS & artifact sizes:** Measured via `/usr/bin/time -l` on macOS (`maximum resident set size` in bytes / `1048576`) and `/usr/bin/time -v` on Linux (`Maximum resident set size (kbytes)` / `1024`). Cache directory sizes and future bundle / native-cache artifact sizes are recorded in bytes.
- **Telemetry isolation:** Timed runs do **not** set `JOLT_PROFILE_BOOT=1` so GC/JIT timing hooks do not skew latency. Dedicated untimed probes run with `JOLT_PROFILE_BOOT=1` and `jolt compile --stats` to capture stage timings (`boot_ms`, `discover_ms`, `parse_ms`, `convert_ms`, `expand_ms`, `compile_ms`, `init_ms`, `write_cache_ms`, `cache_hits`, `cache_misses`, `jit_*`, `gc_prof(us)`) and `OptStats` (`compiled_regions`, `code_bytes`, `compile_ns`, `decode`/`ssa`/`opt`/`ra`/`emit`, `entries`, `native_steps`, `exits`).
- **Tracked roadmap dimensions:** Cold startup, warm startup, optional feature first-use vs second-use, steady-state throughput, compile time, Tier-2 promotion / bailout counts, peak RSS, and on-disk artifact sizes.

### 2.3 Future-Wave CLI Flags

`benchmarks/opt-roadmap/bench.bb` accepts `--bundle FILE`, `--summary` / `--no-summary`, `--tier2` / `--no-tier2`, and `--native-cache DIR`. At startup it probes `jolt --help`; flags not yet implemented in the current binary are recorded as `:unsupported-not-yet-implemented` in the EDN report while executing in baseline mode (pass `--strict-flags` once a wave lands to enforce CLI flag support).

---

## 3. Wave 1 Baseline Results (`8f9bb6516`)

### 3.1 `opt-spike` Numeric & Dispatch Kernels

Collected with `bb benchmarks/opt-spike/bench.bb --edn /tmp/opt-spike-baseline.edn`. All 7 Clojure workloads and 2 C reference kernels passed exit-code, row-completeness, and exact cross-mode checksum verification.

| Workload | C `-O2` (ms) | Blood interp (ms) | Blood run (ms) | Blood compile (ms) | Chez run (ms) | Chez build (ms) | Chez opt+cw (ms) | Blood compile vs run | Blood compile vs Chez opt+cw | Checksum |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | --- |
| `sum-squares 500k` | n/a | 48.849 | 3.708 | 1.673 | 3.415 | 2.820 | 2.834 | 2.22x faster | 1.69x faster | `375084213` |
| `fib 32` | n/a | 850.963 | 18.739 | 11.726 | 12.306 | 15.167 | 15.554 | 1.60x faster | 1.33x faster | `2178309` |
| `tak 24 16 8` | n/a | 288.118 | 5.827 | 4.595 | 5.455 | 5.405 | 5.503 | 1.27x faster | 1.20x faster | `9` |
| `protocol dispatch 500k` | n/a | 162.175 | 5.563 | 0.318 | 4.587 | 2.121 | 2.322 | 17.48x faster | 7.30x faster | `125020750000` |
| `record field 500k` | n/a | 125.219 | 3.136 | 0.318 | 3.975 | 2.903 | 3.122 | 9.87x faster | 9.82x faster | `21000000` |
| `double-array gamma 64k` | 0.431 | 40.749 | 33.536 | 0.852 | 0.658 | 0.671 | 0.702 | 39.34x faster | 0.82x (slower) | `206052459` |
| `float-array rgb-pow 32k` | 0.644 | 69.292 | 50.229 | 1.244 | 3.291 | 3.255 | 3.591 | 40.36x faster | 2.89x faster | `70406087` |

**Compile-time & `OptStats` snapshot (`blood-comp` vs Chez AOT build):**

- Blood `compile --stats --require-native`: `compile_ns = 1.626 ms` (`decode = 0.002 ms`, `ssa = 0.321 ms`, `opt = 0.810 ms`, `regalloc = 0.235 ms`, `emit = 0.086 ms`), `regions = 13` (`fn = 13`, `loop = 0`, `skip = 32`), `code = 11,908 B`, `entries = 50`, `native_steps = 129,313,856`, `exits(ok = 50, deopt/preempt/ovf/bnd/guard/div0/nan/depth/dep = 0)`.
- Chez AOT build reference: release build `2,812 ms`, `--opt --closed-world` build `7,042 ms`.

### 3.2 `partial` Multi-Namespace CLI Fixture (`runs=10`, `batches=5`)

Collected with `bb benchmarks/opt-roadmap/bench.bb --case partial --runs 10 --batches 5 --out /tmp/partial-baseline-10.edn`. Checksums matched across Blood Jolt and Chez Jolt (`basic = 625973902`, `optional = 294777874`, `batch = 526004474`), and `partial.unused` was never loaded.

| Scenario / Metric | Blood Jolt median | Blood Jolt p95 | Blood RSS (MB) | Chez Jolt median | Chez Jolt p95 | Chez RSS (MB) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `cold-basic` wall time (10 runs) | 11.05 ms | 12.84 ms | 10.6 | 175.90 ms | 181.68 ms | 152.7 |
| `warm-basic` wall time (10 runs) | 9.72 ms | 10.76 ms | 9.0 | 130.20 ms | 141.62 ms | 136.4 |
| `optional-cold-feature` wall time (10 runs) | 11.01 ms | 11.25 ms | 10.7 | 182.71 ms | 188.17 ms | 152.8 |
| `optional-cold-feature` 1st `requiring-resolve` | 0.723 ms | 0.769 ms | — | 43.747 ms | 46.555 ms | — |
| `optional-cold-feature` 2nd `requiring-resolve` | 0.606 ms | 0.659 ms | — | 0.069 ms | 0.077 ms | — |
| `optional-warm-cache` wall time (10 runs) | 11.01 ms | 11.59 ms | 10.7 | 132.93 ms | 140.83 ms | 136.1 |
| `optional-warm-cache` 1st `requiring-resolve` | 0.724 ms | 0.816 ms | — | 2.372 ms | 2.693 ms | — |
| `optional-warm-cache` 2nd `requiring-resolve` | 0.603 ms | 0.655 ms | — | 0.048 ms | 0.052 ms | — |
| `persistent` ready latency | 8.04 ms | — | 24.5 | 127.44 ms | — | 152.8 |
| `persistent` steady-state `basic` (5 batches × 200 iters) | 0.2495 ms/iter | 0.2575 ms/iter | 24.5 | 0.0768 ms/iter | 0.0785 ms/iter | 152.8 |
| `persistent` 1st `requiring-resolve` | 0.950 ms | — | — | 39.662 ms | — | — |
| `persistent` 2nd `requiring-resolve` | 0.598 ms | — | — | 0.063 ms | — | — |

**Artifacts & Blood Jolt diagnostic probes (`partial`):**

- Cache sizes: Blood `basic` cache `201,710 B` (core JIMG + 3 JBC1 files), Blood `optional` cache `201,710 B`; Chez `basic` cache `78,978 B`, Chez `optional` cache `298,339 B`.
- Cold boot probe (`JOLT_PROFILE_BOOT=1`): `boot_ms = 1`, `core_img = miss`, `ns_count = 3`, `form_count = 29`, `cache_hits = 0`, `cache_misses = 3`, `total_allocs = 3,962`, `jit_compiled = 26`, `jit_ns = 0.405 ms`.
- Warm boot probe (`JOLT_PROFILE_BOOT=1`): `boot_ms = 0`, `core_img = hit`, `ns_count = 3`, `form_count = 29`, `cache_hits = 3`, `cache_misses = 0`, `total_allocs = 1,007`, `jit_compiled = 26`, `jit_ns = 0.418 ms`.
- `compile --stats` probe (`partial.main basic`): `regions = 2 (fn = 2, loop = 0, skip = 52)`, `code = 1,196 B`, `compile_ns = 1.779 ms`, `entries = 0` (expected in Wave 1: `partial` is map/collection-heavy and outside the Wave 0 numeric-only compiler).

> **Baseline Finding (Wave 1):** On `8f9bb6516`, runtime `requiring-resolve` in `blood-jolt/src/jolt_cli.blood:2529` constructs a fresh `Loader` (`make_cli_loader(cfg)`) with empty `loaded` state on every call. As a result:
> 1. Calling `requiring-resolve` twice in the same process emits `TRACE|partial.util,partial.core,partial.main,partial.util,partial.optional,partial.util,partial.optional` instead of `TRACE|partial.util,partial.core,partial.main,partial.optional` (Chez matches the exact single-init trace).
> 2. Second-use `requiring-resolve` latency stays ~`0.60 ms` on Blood Jolt vs `0.048–0.069 ms` on Chez Jolt (~10x slower on repeated dynamic lookup), and `partial.optional` is not persisted into `JOLT_CACHE_DIR`.
> 3. `benchmarks/opt-roadmap/bench.bb` records this finding in baseline mode and enforces exact single-init via `--strict-init` once fixed in Wave 2+.

### 3.3 `50k` Generated Clojure Workload (`calibrated`, seed 7)

Collected with `bb benchmarks/opt-roadmap/bench.bb --case 50k --runs 10 --batches 5 --out /tmp/50k-baseline-10.edn`. Project has `50,128` nonblank lines (`102` worker namespaces, `126` total loaded namespaces). Every sample is verified against `oracle.bb` (`exp-1 = 261341`, `exp-N = 990120`, `exp-work = 123656`, `exp-pipe = 316627`).

| Scenario / Metric | Blood Jolt median | Blood Jolt p95 | Blood RSS (MB) | Chez Jolt median | Chez Jolt p95 | Chez RSS (MB) | Blood vs Chez |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `cold-load` (10 runs) | 114.9 ms | 124.7 ms | 90.9 | 9,715.4 ms | 11,556.3 ms | 519.6 | 84.5x faster |
| `warm-load` (10 runs) | 97.1 ms | 99.9 ms | 91.5 | 958.4 ms | 1,003.9 ms | 363.7 | 9.87x faster |
| `steady-state` full (`5` batches × `10` iters) | 5.06 ms/iter | 5.16 ms/iter | 101.4 | 4.24 ms/iter | 4.47 ms/iter | 412.8 | 1.19x slower |
| `steady-state` workers (`10` iters) | 3.36 ms/iter | — | 101.4 | 2.84 ms/iter | — | 412.8 | 1.18x slower |
| `steady-state` pipelines (`5` iters) | 1.43 ms/iter | — | 101.4 | 1.14 ms/iter | — | 412.8 | 1.26x slower |

**Artifacts & Blood Jolt stage timing probes (`50k`):**

- Warm cache size: Blood `268,118 B` (`261.8 KiB`) vs Chez `63,831,907 B` (`60.9 MiB`).
- Cold boot probe (`JOLT_PROFILE_BOOT=1`): `boot_ms = 1`, `discover_ms = 0`, `parse_ms = 2`, `convert_ms = 14`, `expand_ms = 3`, `compile_ms = 51`, `init_ms = 35`, `write_cache_ms = 2`, `core_img = miss`, `ns_count = 126`, `form_count = 3,392`, `cache_hits = 0`, `cache_misses = 126`, `gc_collections = 3` (`4.47 ms` total, `1.62 ms` max), `total_allocs = 671,467`, `jit_compiled = 2,357`, `jit_entries = 825`, `jit_ns = 22.99 ms`.
- Warm boot probe (`JOLT_PROFILE_BOOT=1`): `boot_ms = 0`, `discover_ms = 0`, `parse_ms = 3`, `convert_ms = 13`, `expand_ms = 3`, `compile_ms = 51`, `init_ms = 37`, `write_cache_ms = 0`, `core_img = hit`, `ns_count = 126`, `form_count = 3,392`, `cache_hits = 8`, `cache_misses = 118`, `gc_collections = 3` (`5.65 ms` total, `2.76 ms` max), `total_allocs = 660,634`, `jit_compiled = 2,357`, `jit_entries = 825`, `jit_ns = 22.87 ms`.

> **Baseline Finding (50k Warm Cache Coverage):** On `8f9bb6516`, only `8 / 126` namespaces in the 50k `calibrated` project hit the JBC1 namespace cache on warm load (`118` cache misses), leaving `compile_ms = 51 ms` and `init_ms = 37 ms` nearly unchanged between cold (`114.9 ms`) and warm (`97.1 ms`) startup. Closing this gap is a primary target of Waves 2–5 (bundle/summary loading & cache coverage).

---

## 4. Wave-by-Wave Roadmap Ledger (Waves 1–11 Completed)

All 14 Epic #11 workstreams (`A1–A5` and `#13–#21`) have been implemented, independently reviewed via cross-family GPT-6.3 Astra `review-loop`, merged with `origin/main` (`59ed0b6c6` -> `bbf8c4d96`), and verified on both macOS ARM64 and Debian 13 (`trixie`) `x86_64`.

| Wave | Workstreams | Key Deliverables | Review Loop |
| --- | --- | --- | --- |
| **Wave 1** | `#13`, Bench, `A2` | Cached ns `init_ns` timing (`#13`), `benchmarks/opt-roadmap/` & hardened `opt-spike/bench.bb`, live-module prescreening & hot-pass speedup (`A2`) | Astra `medium` R2 APPROVE |
| **Wave 2** | `A5a`, `#14`, `#16` | x86-64 assembler encodings (`A5a`), indexed `JBL1` v1 namespace bundles & `VmLoadState` (`#14`), immutable closure capture lifting (`#16`) | Astra `medium`/`high` APPROVE (R1/R3/R4) |
| **Wave 3** | `#15`, `#20a` | Per-arity `JOS1` v1 optimizer summaries (`#15`), experimental `JIMG` v2 memory-mapped core image codec (`#20a`) | Astra `medium`/`high` APPROVE (R2/R4) |
| **Wave 4** | `A3` | Sparkplug and loop-only Opt coexistence (`BAIL_OPT_HEADER`) | Astra `high` R2 APPROVE |
| **Wave 5** | `A1` | Lazy Tier 2 promotion for `jolt run` (`--tier2` / `--no-tier2`, `JOLT_TIER2`, `opt/promotion.blood`) | Astra `high` R3 APPROVE |
| **Wave 6** | `#20b`, `A4` | Mapped core image boot (`JOLT_MAPPED_IMAGE=FILE`, [MAPPED_IMAGE.md](MAPPED_IMAGE.md)), `.Nth`/`.NthDefault`/`.GetKeywordIc` & `byte[]`/`short[]` views + bounded nested native recovery (`A4`) | Astra `high` R2 APPROVE |
| **Wave 7** | `#21a`, `#17` | `JAPP` v1 application snapshot codec & restore hooks (`#21a`), unboxed native function groups (`#17`, `opt/groups.blood`) | Astra `high` APPROVE (R2/R3) |
| **Wave 8** | `#19a`, `A5b` | Bounded relocatable `JNC1` native format codec (`#19a`), full x86-64 SysV AMD64 optimizing backend (`A5b`) | Astra `medium`/`high` APPROVE (R2) |
| **Wave 9** | `#21-train`, `#19b` | `JTR1` v1 PGO training profile codec & selector (`#21-train`), relocatable `JNC1` v2 native code cache & x86-64 lazy promotion (`#19b`) | Astra `medium`/`high` APPROVE |
| **Wave 10** | `#18` | ABCL-style on-demand native entry materialization, `CodePoolCheckpoint` rollback, `verify` spec `promotion_spec.blood`, [ON_DEMAND_PROMOTION.md](ON_DEMAND_PROMOTION.md) | Astra `high` R3 APPROVE |
| **Wave 11** | `#21b` | `jolt snapshot`, `JOLT_APP_IMAGE` / `--app-image`, `JOLT_TRAIN_OUT` / `--train-out`, `jolt compile --training`, [APPLICATION_SNAPSHOTS.md](APPLICATION_SNAPSHOTS.md) | Astra `high` R4 APPROVE |

---

## 4.1 Final Post-Merge Verification & Benchmark Sweep (`2567f541a` / `bbf8c4d96`)

### macOS ARM64 (`Darwin 24.6.0 arm64`, `blood 0.0.26 (#26b18274)`)

- **Workspace checks (`bbf8c4d96`)**: `make bloodlint` (`0 lint findings` across `blood-jolt`, `katamari`, `light-cljs`), `make katamari-test` (`13/13`), `bb benchmarks/blood-gate/test.bb` (`11 tests, 131 assertions, 0 failures`), `make bloodtest` (`888/888`), `make light-cljs-test` (`590/590`), `make katamari-smoke` passed, smoke `(+ 1 (* 2 3))` = `7`.
- **`opt-spike` (7/7 parity, `blood-run=314.4ms`, `blood-comp=193.1ms`, `chez-run=380.3ms`, `chez-build=307.7ms`, `chez-opt-cw=276.7ms`, `c-O2=9.9ms`)**:
  - `OptStats`: `regions=16 (fn=16, loop=0, skip=32)`, `code=22,388B`, `compile_ns=2.054ms`, `groups(compiled=2 specs=3 shared=0 unboxed_calls=15)`, `entries=50`, `exits(ok=50, all bailouts=0)`.

| Workload | C `-O2` (ms) | Blood interp (ms) | Blood run (ms) | Blood compile (ms) | Chez run (ms) | Chez build (ms) | Chez opt+cw (ms) | compile vs opt+cw | Checksum |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | --- |
| `sum-squares 500k` | n/a | 51.319 | 1.677 | 1.733 | 3.714 | 3.065 | 2.846 | 1.64x faster | `375084213` |
| `fib 32` | n/a | 866.078 | 12.206 | 12.430 | 13.428 | 15.055 | 15.223 | 1.22x faster | `2178309` |
| `tak 24 16 8` | n/a | 284.739 | 4.531 | 4.460 | 5.912 | 5.456 | 5.402 | 1.21x faster | `9` |
| `protocol dispatch 500k` | n/a | 164.963 | 0.324 | 0.350 | 4.969 | 2.159 | 2.104 | 6.01x faster | `125020750000` |
| `record field 500k` | n/a | 128.499 | 0.348 | 0.350 | 4.313 | 3.010 | 2.950 | 8.42x faster | `21000000` |
| `double-array gamma 64k` | 0.409 | 41.696 | 0.863 | 0.952 | 0.697 | 0.660 | 0.666 | 0.70x | `206052459` |
| `float-array rgb-pow 32k` | 0.645 | 69.978 | 1.247 | 1.370 | 3.498 | 3.363 | 3.363 | 2.45x faster | `70406087` |

- **`opt-roadmap` `partial` (`runs=10, batches=5, --strict-flags --strict-init --summary --tier2`)**:
  - `cold-basic`: `12.53ms` (p95 `16.19ms`, RSS `12.3MB`) vs Chez `169.22ms` (`152.7MB`).
  - `warm-basic`: `10.62ms` (p95 `11.28ms`, RSS `10.3MB`) vs Chez `117.93ms` (`136.2MB`).
  - `optional (cold feature)`: 1st `0.871ms`, 2nd **`0.098ms`** (vs `0.606ms` baseline, **6.2x faster**).
  - `optional (warm cache)`: 1st `0.699ms`, 2nd **`0.094ms`** (vs `0.603ms` baseline, **6.4x faster**).
  - `persistent steady-state`: `0.2682ms/iter` vs Chez `0.0742ms/iter`.
- **`opt-roadmap` `50k` (`calibrated`, seed 7, `runs=10, batches=5, --strict-flags --summary --tier2`)**:
  - `cold-load`: **`94.1ms`** (p95 `94.6ms`, RSS `90.7MB`) vs Chez `8780.7ms` (`521.2MB`) — **93.3x faster** (`114.9ms` baseline).
  - `warm-load`: **`86.3ms`** (p95 `92.9ms`, RSS `89.6MB`) vs Chez `896.9ms` (`363.6MB`) — **10.4x faster** (`97.1ms` baseline).
  - `steady-state`: **`4.79ms/iter`** (`work=3.30`, `pipe=1.29`) vs Chez `3.96ms/iter` (`5.06ms` baseline).
- **50k warm IR compile (`n=5`, `--summary --stats --compile-only`)**:
  - `calibrated`: **`91.28ms` median** (`max 95.51ms`, `regions=288 [fn=109, loop=179]`, `code=276,700B`).
  - `compute-maxxer`: **`144.98ms` median** (`max 147.57ms`, `regions=757 [fn=184, loop=573]`, `code=754,104B`).
  - `happy-path-bare-metal`: **`204.86ms` median** (`max 205.98ms`, `regions=1,092 [fn=172, loop=920]`, `code=1,273,900B`).
- **`chez-gaps all`**:
  - Summary (`22 rows`): **Blood faster `18`, `<=1.5x` `4`, `<=3x` `0`, `>3x` `0`, geomean Blood/Chez = `0.44x`**.
  - Warm throughput incl. final GC (`17 rows`): **geomean Blood/Chez = `0.62x`**.
  - `protocol dispatch 500k AOT`: Blood `0.327ms` vs Chez `run 4.970ms` / `build 2.168ms` / `opt+cw 2.059ms`.

### Debian 13 (`trixie`) `x86_64` (`Linux 6.12.121+deb13-amd64`, `blood 0.0.26 (#9278c48e)`)

- **`bbf8c4d96` full tests**: `make bloodlint` (`0 lint findings`), `make katamari-test` (`13/13`), `make bloodtest` (`888/888`), `make bloodbuild` + smoke `7`.
- **`2567f541a` (`ci/opt-debian.sh` scoped to `blood-jolt/src/`)**:
  - `make bloodlint`: `ok: check`, `ok: 0 lint findings`.
  - `make bloodbuild` + smoke `7`: passed.
  - `ci/opt-debian.sh --skip-lint-build`: `opt_` release **`167/167`**, `jolt_jit_` release **`177/177`**, native `x86_64` `opt-spike` **7/7 parity verified** (`regions=16`, `code=23,256B`, `compile_ns=2.666ms`, `groups(compiled=2 specs=3 shared=0 unboxed_calls=15)`, `exits(ok=50, all bailouts=0)`): `sum-squares 500k 1.179ms`, `fib 32 12.106ms`, `tak 24 16 8 5.087ms`, `protocol dispatch 500k 0.357ms`, `record field 500k 0.357ms`, `double-array gamma 64k 1.013ms`, `float-array rgb-pow 32k 1.424ms`.
  - Epic `#11` release suites (`promotion_spec`, `promotion_tests`, `snapshot_tests`, `training_tests`, `mapped_image_tests`, `native_format_tests`, `native_cache_tests`, `cli_e2e_tests`): **`118/118 passed`**.

---

## 4.2 Counted array loops and scalar power (base `980ea44e4`)

Both runs of `bb benchmarks/opt-spike/bench.bb` on macOS ARM64 agreed on all
seven checksums, including `206052459` for gamma. To check timing variability,
we also ran 11 rounds with fresh processes, rotating and reversing the order
of the two Blood binaries, Chez modes and C reference. Each cell is the
median of the per-process medians in milliseconds.

| Kernel | Blood run before | Blood run after | Blood compile before | Blood compile after | Chez opt+cw |
| --- | ---: | ---: | ---: | ---: | ---: |
| sum-squares 500k | 1.787 | 1.788 | 1.788 | 1.787 | 3.084 |
| fib 32 | 12.646 | 12.813 | 12.586 | 12.384 | 16.446 |
| tak 24 16 8 | 4.468 | 4.576 | 4.721 | 4.900 | 5.908 |
| protocol dispatch 500k | 0.348 | 0.348 | 0.348 | 0.348 | 2.265 |
| record field 500k | 0.348 | 0.349 | 0.348 | 0.348 | 3.105 |
| double-array gamma 64k | 0.946 | 0.578 | 0.947 | 0.580 | 0.708 |
| float-array rgb-pow 32k | 1.367 | 0.859 | 1.365 | 0.860 | 3.618 |

Gamma also took 0.702 ms in Chez `run`, 0.703 ms in Chez `build` and
0.434 ms in C. In 41 additional Blood-only rounds, gamma improved in
every pair for both modes. The smaller changes in `tak` varied across runs.
Its `compile` median went from 4.505 to 4.497 ms and `run` from 4.461 to 4.521 ms.

### What changed in the generated code

- In the original SSA, representation selection created the unboxed limit
  and two FP literals after loop-invariant code motion. A second pass moves
  them out of the loop. A snapshot at the first header instruction allows
  both bounds checks to run once if the loop executes. A failed check
  resumes before the first iteration so earlier stores and exceptions keep
  their order. The checked increment, backedge poll and return NaN-box
  check remain in place.
- ARM64 gamma shrank from 37 to 22 instructions in the header and body
  combined. The allocator keeps the array pointers in `x25/x26`, limit and
  index in `x27/x28`, and constants and sum in `d8–d10`. The prologue saves
  those registers once. All three per-iteration stack loads disappeared.
  The call still takes `d0/d1` and returns in `d0`, followed by `fsqrt`.
- On System V x86-64, `r14/r15` hold the index and limit. The call uses
  `xmm0/xmm1`, returns in `xmm0` and feeds `sqrtsd`. All XMM registers are
  caller-saved. The frame grew from 10 to 18 spill slots, but the loop now
  reloads five values instead of six. Debian 13 native gamma took 0.806
  and 0.857 ms in two runs, down from 0.961 ms. All seven checksums matched
  `run --no-tier2`.
- The original Blood `pow` wrapper saved thread state and used split
  products. The [new math-table entry](native/pow.c) uses hardware FMA
  for exact residuals and falls back to Blood when the final reduction
  could round differently. The [bitwise test](src/opt/abi_proof_tests.blood)
  compares the selected entry directly with `std.f64.pow`.
- Chez ARM64 uses `flexpt` and `fsqrt` but still checks both flvectors,
  reloads the constants and boxes the accumulator each iteration. Clang
  `-O2 -fno-fast-math` unrolls the C loop four ways and eliminates the
  destination stores because the reference never reads the output array.

## 5. Reproduction Commands

### 5.1 Build Blood Jolt Release Binary

```sh
make bloodbuild
# Equivalent:
# mkdir -p target/blood-jolt
# (cd blood-jolt && blood pkg fetch && blood build jolt.cli.main --opt 3 --lto thin -o ../target/blood-jolt/jolt)
```

### 5.2 Run `opt-spike` Suite

```sh
# Strict standalone run (fails nonzero on any error, missing row, or checksum mismatch):
bb benchmarks/opt-spike/bench.bb

# Save structured EDN alongside markdown table:
bb benchmarks/opt-spike/bench.bb --edn /tmp/opt-spike.edn

# Override binaries explicitly:
BLOOD_JOLT=target/blood-jolt/jolt CHEZ_JOLT=jolt bb benchmarks/opt-spike/bench.bb
```

### 5.3 Run `opt-roadmap` Harness (`partial`, `50k`, `all`)

```sh
# Quick smoke check (partial fixture, 3 runs):
bb benchmarks/opt-roadmap/bench.bb --case partial --runs 3 --out /tmp/partial-smoke.edn

# Full Wave 1 protocol (partial, 10 runs, 5 persistent batches):
bb benchmarks/opt-roadmap/bench.bb --case partial --runs 10 --batches 5 --out /tmp/partial-baseline.edn

# Full Wave 1 protocol (50k generated project, 10 runs, 5 persistent batches):
bb benchmarks/opt-roadmap/bench.bb --case 50k --runs 10 --batches 5 --out /tmp/50k-baseline.edn

# Combined full suite:
bb benchmarks/opt-roadmap/bench.bb --case all --runs 10 --batches 5 --out /tmp/opt-roadmap-all.edn

# Future-wave invocation example (gracefully records unsupported flags before Waves 2-11 land;
# add --strict-flags and --strict-init once target waves are implemented):
bb benchmarks/opt-roadmap/bench.bb --case all --runs 10 --batches 5 \
  --bundle target/opt-roadmap/app.jbundle --summary --tier2 --native-cache /tmp/jolt-nc \
  --out /tmp/opt-roadmap-wave.edn
```

### 5.4 Existing Runtime Regression Gates

```sh
bb benchmarks/chez-gaps.bb all
JOLT_NO_JIT=1 bb benchmarks/chez-gaps.bb all
bb benchmarks/blood-gate.bb quick
```

### 5.5 Debian 13 (`trixie`) `amd64` Verification

On a Debian 13 `x86_64` host or VM (ensure `clang`, `time` for `/usr/bin/time -v`, `bb`, `jolt`, and `blood 0.0.26` are installed):

```sh
# 1. Verify toolchain & GNU time availability
uname -a
blood --version
bb --version
jolt --version
/usr/bin/time -v true 2>&1 | grep -i "Maximum resident set size"

# 2. Lint, test, and build Blood Jolt
make bloodlint
make katamari-test
make bloodtest
make bloodbuild

# 3. Run Debian native x86-64 opt_ / jolt_jit_ release suites and opt-spike parity (run --no-tier2 vs compile --require-native)
ci/opt-debian.sh --skip-lint-build

# 4. Run full opt-spike benchmark comparison & opt-roadmap suites with GNU /usr/bin/time -v RSS capture
bb benchmarks/opt-spike/bench.bb --edn /tmp/opt-spike-linux-amd64.edn
bb benchmarks/opt-roadmap/bench.bb --case partial --runs 10 --batches 5 \
  --out /tmp/opt-roadmap-partial-linux-amd64.edn
bb benchmarks/opt-roadmap/bench.bb --case 50k --runs 10 --batches 5 \
  --out /tmp/opt-roadmap-50k-linux-amd64.edn
```
