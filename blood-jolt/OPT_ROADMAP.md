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

## 4.2 Allocation and collection follow-up on Apple Silicon

This experiment used a fixed snapshot of `main` at `0139ba68cd`, including PRs #42, #45 and #46. The initial PR changes and the revision were rebuilt on that same base as `8d3c77e104` and `f88429a313`. See [PR #44](https://github.com/jolt-lang/compiler-playground/pull/44) for verification after subsequent rebases. All three builds used `make bloodbuild` with Blood 0.0.26 on macOS ARM64 (virtual Apple M3 Ultra). The comparison runtime was Chez Jolt 0.8.34.

### Where time went

The initial investigation used macOS `sample` on symbolized builds, `JOLT_PROFILE_BOOT=1` for GC accounting and a diagnostic build for Tier 2 rejection reasons. Release timings exclude this instrumentation.

- Sparkplug dispatch dominated the `partial` string checksum loop. It calls `(int (.charAt s i))` for every character. Several regions failed Tier 2 prescreening or optimization.
- In `cons-chain`, the runtime spent more time publishing staged cells and allocating heap slots than collecting garbage. The inner loop failed optimization and the function failed prescreening. Frequent promotion polls forced live cells out of the staging area, even when the next outer iteration would discard the chain.
- PR #42 moved object arrays into the heap. The live-array benchmark repeats one vector 16 times per row. A scan optimized only for repetition added work to arrays of nils and integers.
- The regex count benchmark spent most samples restarting the matcher for the next run of characters.

### Runtime changes

Sparkplug skips user-type probes on non-object receivers. ARM64 checks the receiver and method before reading from a 32-character ASCII window. Slow calls and polls invalidate the window before GC can recycle string IDs. Non-ASCII strings use code-point indexing and out-of-range reads use normal interop. Scalar `str` reads argument registers directly. ARM64 also reuses the map lookup stub for unary keyword calls and checks the array-map size before batch edits.

The ARM64 `cons` shortcut checks the callee and uses the existing bounded staging area. After a poll publishes staged cells, a single fiber with the default quantum can resume for 100,000 steps if Tier 2 rejected the entire current function. The longer interval can delay discovery of a hot nested callee until the next poll. Custom quanta, ready peers, pending GC and promotion epoch changes retain their guards.

Conditional edits with two to four active keyword pairs reuse the existing multi-assoc path when the result is guaranteed to fit an array map. The runtime keeps the pairs in order in an eight-slot buffer and avoids allocating a temporary vector.

The heap tracer marks a repeated prefix of references once, using raw identity so distinct objects with equal contents survive. For arrays starting with a non-reference, it skips groups of four words only when their combined tag bits exclude every reference. The first uncertain group and any tail still get individual checks. The sweep borrows a contiguous slice of vector or hash trie nodes once per dead run.

The CLI starts with an 11 MiB allocation window, down from 12 MiB. The 6 MiB minimum and the embedding API's fixed thresholds stay unchanged. Smaller windows reduced peak memory further but raised total collection time on the calibrated workload.

Sparkplug avoids validating a single dynamic binding twice when the Var has no validator. For a positive ASCII character class with `+`, the regex counter detects the start of each matching run in one pass. Splits and negated classes keep the existing matcher. Plain sorts with a built-in comparator check every key before using signed fixnum comparisons. Mixed values retain general comparison, keyed sorts stay stable and user comparators still run on VM frames.

### Release measurements

Both roadmap cases used `--strict-flags --strict-init --summary --tier2` and five batches. The harness used ten startup runs for `partial` and five for calibrated `50k` (seed 7, 102 worker namespaces). The other rows come from `bb benchmarks/chez-gaps.bb all`. Times are medians in milliseconds, per iteration for the roadmap cases and including final GC for `cons-chain` and `vector-sort`. Chez was measured alongside each build.

| Workload | Main | Revision | Chez with main | Chez with revision |
|---|---:|---:|---:|---:|
| `partial` | 0.2998 | 0.0851 | 0.0800 | 0.0771 |
| `cons-chain` | 26.861 | 9.650 | 12.783 | 12.837 |
| GC live object arrays 100k | 5.56 | 3.73 | 8.66 | 8.27 |
| `vector-sort` | 3.106 | 2.667 | 2.935 | 3.089 |
| Calibrated `50k` | 5.29 | 5.49 | 4.39 | 4.99 |
| Dynamic binding 50k | 4.72 | 4.58 | 4.69 | 4.53 |
| Edit chain with `update` and `cond->` 100k | 10.87 | 11.73 | 10.84 | 10.42 |
| Map assoc 50k | 9.50 | 6.18 | 9.43 | 10.14 |

Blood beat Chez on 18 of 22 warm expressions on main and 19 on the revision. The geometric mean of Blood time divided by Chez time went from 0.42 to 0.40 for warm expressions and from 0.62 to 0.57 for the 17 cases including final GC. All 39 checksums matched.

The two suites ran at different times. Six workloads in `chez-gaps` took over 3% longer on the revision. In six alternating pairs of the full warm suite, sorted-map and fiber/channel times fell by 1.5% and 1.0%. Edit-chain went from 7.9% slower in the separate runs to 6.8% faster in those pairs. Map assoc was about a third faster in the full suite, but its time barely changed in the smaller group below. Both results are sensitive to which expressions run first.

Across 12 alternating pairs of each final-GC case, vector reduction with `+` was 0.4% faster and persistent-set disj was 0.6% slower. Three cases won at most two of those pairs, so each ran for another 24. Across all 36 pairs, map reduce-kv took 0.6% longer, queue drain took 0.5% longer and vector rseq took 0.8% longer. The revision beat main in 14, 11 and 9 pairs respectively.

With periodic GC, threaded p99 latency fell from 0.311 to 0.226 ms in plain mode and from 0.202 to 0.114 ms with arenas. Six alternating pairs confirmed lower latency in both modes. Without periodic GC, throughput went from 155,521 to 155,458 requests/s in plain mode and from 198,620 to 199,874 with arenas.

### Comparison with the initial PR

Each group ran main, the initial PR build and the revision in separate processes. Groups cycled through all six orders. The time columns show medians of process medians. For each group, we divided the revision time by the main time and subtracted one. The change column shows the median of these percentages, which can differ from the ratio of the column medians. The last column counts the groups in which the revision beat main.

Roadmap runs used the same warmups and batch sizes as the harness. All three builds loaded the same generated `50k` project. The array tests timed 14 explicit collections after two warmups, with 100,000 rows of 16 slots. The distinct case shared a pool of 16 different vectors across rows. The warm expressions ran as a group of five with checksums enabled.

| Workload | Groups | Main (ms) | Initial PR (ms) | Revised (ms) | Paired change vs main | Faster than main |
|---|---:|---:|---:|---:|---:|---:|
| `partial` per iteration | 12 | 0.2652 | 0.0850 | 0.0855 | -67.7% | 12/12 |
| `cons-chain` including GC | 12 | 27.298 | 9.602 | 9.657 | -64.7% | 12/12 |
| `vector-sort` including GC | 12 | 3.213 | 2.712 | 2.709 | -15.4% | 12/12 |
| GC, repeated vectors | 12 | 5.380 | 3.551 | 3.487 | -35.3% | 12/12 |
| GC, distinct references within each row | 12 | 3.888 | 3.934 | 3.003 | -23.6% | 12/12 |
| GC, integers | 12 | 2.066 | 2.292 | 1.675 | -20.8% | 12/12 |
| GC, nils | 12 | 1.900 | 2.037 | 1.556 | -19.3% | 12/12 |
| Calibrated `50k` per iteration | 60 | 5.343 | 5.450 | 5.447 | +0.7% | 26/60 |
| Dynamic binding 50k | 36 | 4.893 | 4.906 | 4.737 | -2.9% | 24/36 |
| Edit chain with `update` and `cond->` 100k | 36 | 11.355 | 11.429 | 11.600 | +2.0% | 4/36 |
| Map assoc 50k | 36 | 8.546 | 8.495 | 8.567 | +1.3% | 16/36 |
| Regex and split 20k | 36 | 0.451 | 0.452 | 0.292 | -35.5% | 36/36 |
| Vector conj 200k | 36 | 1.710 | 1.627 | 1.676 | -1.8% | 20/36 |

The short edit-chain test took 2.0% longer than main in the five-expression group. The 95% bootstrap interval for the median paired change was 0.8% to 2.7% slower. Running edit-chain alone for four warmups and 40 measured calls per process gave a 0.1% slowdown across 18 groups, with an interval from 1.0% faster to 0.9% slower. The longer test uses the mean of the 40 calls so it includes every pause.

The first 30 groups for `50k` took 2.0% longer on the revision. The second 30 were 0.1% faster. Across both sets the interval ranged from 0.6% faster to 2.4% slower. The 10-iteration worker probe was 5.5% slower and the five-iteration pipeline probe was 7.8% faster. These probes ran back to back after the main batches, so a GC pause could move between sections. In 12 alternating pairs with an explicit GC before each section, 120 iterations of the full workload took 0.5% longer, 60 worker iterations took 1.5% longer and 60 pipeline iterations took 0.7% less time. The intervals above resample complete groups and cannot account for changing load from other builds on this machine.

Restoring only the 12 MiB CLI window in a separate build did not resolve the worker slowdown. In 18 groups, workers took 4.0% longer than main with 12 MiB and 4.3% longer with 11 MiB. Pipelines went from 4.3% slower with 12 MiB to 12.1% faster with 11 MiB. Overall `50k` went from 0.3% slower to 0.7% faster. The revision keeps 11 MiB at the cost of one extra collection in the standard session.

### Startup, memory and GC

Across 12 groups, median warm startup for `partial` went from 10.19 to 9.91 ms. Median peak RSS in its persistent session went from 27.71 to 27.41 MiB. Across 16 pairs each, cold load for `50k` moved from 106.97 to 105.69 ms and warm load from 99.56 to 101.86 ms. Peak RSS during its persistent run was 101.10 MiB on main and 102.04 MiB on the revision.

Separate runs enabled `JOLT_PROFILE_BOOT=1` for 24 groups on `50k` and 12 on each other workload. The table reports the median of each process's longest pause. The chain probe ran one warmup and five measured calls. It allocated 675,854 objects on the revision, down from 8,456,306 on main, and peak RSS fell from 27.48 to 20.34 MiB. Total GC time on calibrated `50k` went from 24.21 to 24.43 ms.

| Workload | Collections on main | Collections on revision | Main max pause (ms) | Revised max pause (ms) |
|---|---:|---:|---:|---:|
| `partial` | 7 | 7 | 0.324 | 0.304 |
| `cons-chain` | 89 | 11 | 0.794 | 0.518 |
| GC live object arrays | 17 | 17 | 8.150 | 5.587 |
| Calibrated `50k` | 20 | 21 | 2.036 | 1.988 |

### Verification

On macOS ARM64, `make bloodlint` reported zero findings, `make bloodtest` passed 900 tests, `make katamari-test` passed 13 tests and the benchmark harness passed 131 assertions. The Katamari smoke checks passed.

A separate run installed a validator after warming up nested bindings, checked rejection and restoration, and traced 5,000 mixed arrays across three collections. Both builds produced the same output. A further 160 conditional edit combinations matched sequential updates in result, metadata and key order, including identity checks for unchanged maps. After warming up scalar `str` and Class interop, both builds also agreed on class, interface, primitive and exception names. These local runs did not exercise the x86-64 probe on native hardware.

---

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
