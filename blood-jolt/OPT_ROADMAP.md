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
   - Measures two calls in the same process. Each interval includes both `requiring-resolve` and invocation of the returned Var on the full optional workload. Section 4.2 separates these costs.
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

## 4.2 Cached `requiring-resolve` on macOS ARM64

The timer in `partial.main/invoke-optional-once!` stops **after** `(f seed)`. That invocation generates 96 records, indexes them, ranks categories and computes two digests. The separate [lookup probe](../benchmarks/opt-roadmap/partial/resolve.clj) reads the clock between resolution and invocation. It checks Var identity, the checksum and the init trace, then measures a loop that resolves the same symbol 100,000 times.

Medians across 20 fresh processes per binary after one cache fill, rotating the order of the binaries, with Blood built using `make bloodbuild` and run with `--summary --tier2` and Chez Jolt v0.8.34.

| Probe | Blood at `980ea44e4` | Blood with fast path | Chez |
| --- | ---: | ---: | ---: |
| Second lookup, including clock overhead | 6.56 µs | 1.52 µs | 2.00 µs |
| Second invocation of `run-optional` | 107.17 µs | 105.85 µs | 48.00 µs |
| Cached lookup, including loop overhead | 1,035 ns/call | 191 ns/call | 243 ns/call |

Temporary `std.perf.now_ns()` probes in the baseline release build measured about 2.88 µs inside the cached CLI host dispatch. Approximate stage medians were 1.46 µs constructing the loader, 0.31 µs checking compiler setup, 0.31 µs formatting and splitting the symbol, 0.23 µs pushing runtime roots, 0.17 µs checking the claim and namespace origin, and 0.08 µs looking up the Var. The remaining time covered dispatch, cleanup and probe overhead. A loaded source identity already avoided filesystem and cache probes. There was no lock wait.

The fast path checks the VM's completed load claim and reads the current Var mapping. Misses still go through the loader. A separate timing cost came from cloning the environment for static `System` clock calls. In a control with 557 environment variables, consecutive clock reads went from about 28 µs apart to 0.17 µs. The batched lookup measurement amortizes clock overhead across the loop.

The unchanged strict harness (`--case partial --runs 10 --batches 5 --strict-flags --strict-init --summary --tier2`) produced the following end-to-end medians. Both runs matched checksums and the exact single-init trace and left `partial.unused` unloaded.

| Optional workload | Blood before | Blood after | Chez in the after run |
| --- | ---: | ---: | ---: |
| Cold feature, first | 0.815 ms | 0.766 ms | 47.779 ms |
| Cold feature, second | 0.099 ms | 0.097 ms | 0.078 ms |
| Warm cache, first | 0.764 ms | 0.780 ms | 2.713 ms |
| Warm cache, second | 0.098 ms | 0.096 ms | 0.048 ms |

In a separate check with 60 pairs per mode, alternating which build ran first, the median first-use difference was −9 µs cold and −13 µs warm. At this point the optional workload alone still exceeded 0.048 ms on Blood. Section 4.3 profiles that work.

To isolate the lookup after building from the repository root, run each command once to populate its cache and repeat for measurements. `FIRST` and `SECOND` report lookup ns, invocation ns and checksum. Divide the total ns in `CACHED` by the iteration count.

```sh
cd benchmarks/opt-roadmap/partial
JOLT_AOT_CACHE=1 ../../../target/blood-jolt/jolt --summary --tier2 run resolve.clj
JOLT_AOT_CACHE=1 jolt run resolve.clj
```

## 4.3 Second invocation of `run-optional` on macOS ARM64

The largest cost was indexing the records. A trace of the second invocation at seed 42 showed 96 keyword lookups, 96 calls to `assoc` and 80 vector appends leaving native code in that reducer alone. Record generation took another 96 constructor exits and 94 append exits. Each of 41 character reads in the ranking digest went through method lookup, field lookup, invocation and integer conversion.

Temporary copies of the fixture placed `System/nanoTime` around each stage in [run-optional](../benchmarks/opt-roadmap/partial/src/partial/optional.clj). Each column shows medians for the second invocation in 20 fresh processes after one cache fill. Every invocation returned 294777874. The extra clock calls change native execution boundaries, so use the unchanged harness below for end-to-end latency.

| Stage | Blood after §4.2 | Blood after §4.3 | Chez |
| --- | ---: | ---: | ---: |
| Generate records | 21.81 µs | 18.04 µs | 15.00 µs |
| Index by category | 33.27 µs | 2.00 µs | 9.00 µs |
| Rank categories | 20.90 µs | 16.27 µs | 9.00 µs |
| Digest ranking | 9.15 µs | 5.96 µs | 3.00 µs |
| Rolling window | 8.06 µs | 8.92 µs | 9.00 µs |

The VM recognizes a pure grouping reducer by its bytecode and current Var roots. It builds the groups in one pass over a vector, preserving key and item order. The optimization handles up to eight immediate keys and 32 items per group. Unsupported inputs, custom lookup and rebound functions fall back before publishing any result. Sorting now handles short lists and comparable vector keys directly. String `charAt` checks the receiver and index before falling back to ordinary interop.

On ARM64, the JIT stages immutable records and vector appends in the existing object mirror, then publishes them in allocation order before returning control to the VM. A separate scheduler trace caught two retries with only one step left in the slice. The next block could never fit. The JIT now uses the existing single-fiber poll when the current slice cannot supply more steps, preserving the native stack and exact step count.

In a persistent process, loading a namespace also invalidated earlier Tier 2 compilation decisions. In one 519 µs second invocation, six rejected retries consumed 436 µs. A speculative retry of a previously rejected function now requires new calls or backedges after invalidation, up to 32 or the configured threshold, whichever is smaller. Active frames remain immediately eligible. Replacing prototypes clears the samples.

The table compares the §4.2 run with ten repetitions of the same strict harness command. The last two columns pool 100 fresh processes per mode and ten persistent sessions. All ten reports verified matching checksums, exact single initialization and no load of `partial.unused`.

| Optional workload | Blood after §4.2 | Blood after §4.3 | Chez after §4.3 |
| --- | ---: | ---: | ---: |
| Cold feature, first | 0.766 ms | 0.638 ms | 36.901 ms |
| Cold feature, second | 97.3 µs | 48.6 µs | 65.5 µs |
| Warm cache, first | 0.780 ms | 0.623 ms | 2.013 ms |
| Warm cache, second | 95.7 µs | 53.8 µs | 50.0 µs |
| Persistent, second | 786.6 µs | 40.4 µs | 67.0 µs |

The warm second call improved by 44%. Chez retained a 3.8 µs median lead. The warm p95 was 61.4 µs for Blood and 64.0 µs for Chez. Ranking showed the largest remaining difference in the instrumented runs. The separate lookup probe measured 178 ns per cached resolution on Blood and 213 ns on Chez, including loop overhead. In 60 pairs per mode with alternating execution order, the median first-use difference from §4.2 was −30 µs cold and −25 µs warm.

## 4.4 Warm-cache ranking on macOS ARM64

The second call to `rank-categories` scored 96 records in eight groups. A temporary copy of [the optional workload](../benchmarks/opt-roadmap/partial/src/partial/optional.clj) timed four parts of the call. The probe collected the lazy rows with `vec` before sorting so the time spent scoring them could be measured separately. Each cell is a median across 20 fresh processes after a cache fill. The extra collection and timer reads perturb execution. Chez reported whole microseconds, so a zero is below the clock's resolution.

| Ranking step | Blood before | Blood after | Chez |
| --- | ---: | ---: | ---: |
| Sort category names | 1.00 µs | 0.96 µs | 2 µs |
| Score and collect rows | 10.15 µs | 7.50 µs | 6 µs |
| Sort rows by total and name | 2.29 µs | 0.98 µs | 1 µs |
| Convert the result to a vector | 0.71 µs | 0.33 µs | 0 µs |

A control that inlined the scoring method left the scoring time unchanged. Replacing the comprehension with a lazy map saved about 1.4 µs, but compiling the general map loop on first use added about 160 µs. Single-source `for` forms with only `:let` modifiers now use a small lazy step for persistent lists and share the existing map step for other inputs. The bindings stay inside the callback. The public `map` Var can still be rebound independently.

After realizing the source once, `sort-by` can order up to eight maps using two to four keyword fields without allocating a key vector for each row. It checks the projector bytecode, comparator, live `name` function and key types. Unsupported projections fall back to the ordinary callback loop with the same realized input. The final `vec` can copy a list of up to 32 items into one vector leaf. The core image fingerprint and namespace cache version changed so old images and expanded forms are rebuilt together.

A second probe placed just two clock reads around the unchanged `rank-categories` call. Across 100 fresh processes per build after a cache fill, the median on the second invocation fell from 12.13 to 11.33 µs. Chez took 10.00 µs. Moving the clock reads to all five stages of `run-optional` gave 14.06, 9.40 and 8.00 µs respectively in 20 processes. Timing boundaries affect native execution, so the end-to-end comparison uses the unchanged fixture.

The strict harness ran ten times per build, alternating the order of each pair. The medians below pool 100 fresh processes per mode and ten persistent sessions. The before column remeasures the §4.3 binary in this session. Its warm median was lower than in the earlier session. Chez also moved from 50 to 47 µs.

| Optional workload | Blood before | Blood after | Chez in the after runs |
| --- | ---: | ---: | ---: |
| Cold feature, first | 0.654 ms | 0.596 ms | 41.048 ms |
| Cold feature, second | 44.9 µs | 41.2 µs | 65.5 µs |
| Warm cache, first | 0.644 ms | 0.584 ms | 2.266 ms |
| Warm cache, second | 45.9 µs | 41.3 µs | 47.0 µs |
| Warm cache, second p95 | 60.3 µs | 53.3 µs | 66.2 µs |
| Persistent, second | 38.6 µs | 36.4 µs | 63.0 µs |

Blood's warm second-call median fell 10% and finished 12% below Chez. Blood had a lower warm median than Chez in all ten after runs. All 20 reports verified matching checksums, exact single initialization and no load of `partial.unused`. A separate check across 14 seeds agreed between the old binary, the new binary and the new interpreter.

## 4.5 Isolated `rank-categories` latency on macOS ARM64

The eight scored rows each created a closure, a lazy tail and a cons cell. The only consumer, `sort-by`, immediately collected all eight rows. A control using eager collection reduced ranking time by about 3 µs. Making every comprehension eager would change when callbacks run and when they throw.

The compiler now checks whether a final `let` binding of a single-source `for` with `:let` modifiers goes straight to a two-argument `sort-by`. It rejects other uses, including a key function that captures the binding. The runtime keeps the original lazy value available until it has checked the list type and the functions used by the ordinary collection path. A rebound consumer can still read just the first row. On a match, the VM calls the mapper in input order and appends each result directly to a persistent vector. Both paths use the same sorting code. An unsupported key projection reuses the collected rows without calling the mapper again.

The table repeats the two-clock probe from §4.4 with a fresh measurement of the previous binary. Each runtime filled its own cache once, then ran in 100 fresh processes with the execution order reversed on alternate trials. The probe timed the second `ranked` binding in `run-optional` at seed 42. It left `rank-categories` unchanged and printed elapsed time after both digests. Inserting `(vec scored)` to time individual steps would change the consumer and disable this optimization.

| Second ranking | Median | Middle 50% | p95 |
| --- | ---: | ---: | ---: |
| Blood after §4.4 | 11.40 µs | 11.08–11.76 µs | 13.13 µs |
| Blood after §4.5 | 8.23 µs | 8.07–8.42 µs | 8.75 µs |
| Chez | 10.00 µs | 10–11 µs | 11.00 µs |

Blood's median fell 28% and finished 1.77 µs below Chez. Blood beat Chez in 98 of 100 trials. The first ranking took 71.83 µs before and 71.63 µs after. Chez took 17.50 µs on that first call and reported times in whole microseconds.

To isolate the call itself, a second set of 100 trials moved the factor calculation ahead of the first clock read. Both arguments were ready before timing began.

```clojure
factor (+ 7 (mod (abs seed) 11))
t (System/nanoTime)
ranked (rank-categories idx factor)
elapsed (- (System/nanoTime) t)
```

| Call with both arguments ready | Blood before | Blood after | Chez |
| --- | ---: | ---: | ---: |
| First, median | 70.69 µs | 70.48 µs | 15.00 µs |
| Second, median | 11.25 µs | 8.00 µs | 10.00 µs |
| Second, p95 | 11.84 µs | 8.68 µs | 11.00 µs |

The second call took 20% less time than Chez at the median and finished faster in 97 of 100 trials. All timed processes produced the expected checksum and initialization trace.

Ten pairs of strict harness runs used the unchanged fixture and alternated which build ran first. The pooled warm second-call median fell from 41.15 to 40.23 µs, compared with 47.00 µs for Chez. Warm first use was 0.593 ms for both Blood builds. Cold first use moved from 0.608 to 0.612 ms. All 20 reports passed the checksum, initialization order and unused namespace checks.

The warm second-call p95 rose from 44.50 to 54.48 µs in the strict sample. The five slowest observations for the new build all came from the first two runs. A separate check with 300 alternating pairs per mode measured warm p95 at 44.55 µs before and 42.63 µs after. Median paired first-use differences were −0.67 µs cold and −1.52 µs warm. The previous binary, new binary and interpreter agreed on 14 seeds. The new binary rebuilt the old core image and namespace cache once and reused them on the next launch.

## 4.6 Counted array loops and scalar power (base `980ea44e4`)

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

## 4.7 Allocation and collection follow-up on Apple Silicon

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

## 4.8 First calls and steady execution after the interop changes

These measurements compare the branch with `main` at `aee6d202c2` on macOS
15.7.3 ARM64 (Apple M3 Ultra VM, Blood 0.0.26, Chez Jolt 0.8.34).
Both Blood binaries used `--opt 3 --lto thin`. The baseline includes
threading, GC and allocation changes from #42 and #44 and the interop
work from #50. This branch also includes the scalar power changes
from #41, which landed on the roadmap branch after that branch had
merged into `main`. Sections 4.2–4.7 use earlier baselines.

### What changed

A warm disk cache restores eligible namespaces. Blood still emits native
code on first execution. Sparkplug reuses verification of immutable
functions, computes block boundaries once, shares ARM64 slow paths and
reuses bounded assembler buffers. Both backends index resume addresses
by bytecode position. An operand inside a wide instruction has no entry.
The lazy optimizer can reject ineligible loops and small arithmetic
functions before building a module index. A bounded check of the
first straight-line call can rule out unsupported host calls before a
full scan. ARM64 compares two signed fixnums in the shared host stub
and falls back on other types.

The runtime batches guarded integer folds and map/filter transducers,
stages short private prefixes of partitions and keeps dynamic bindings
in the VM's existing cells. A guarded native entry handles small arithmetic
functions with one or two fixed arities. Guard misses take the ordinary
VM path. Single-character lookups reuse the character window
from #44. Namespace cache format 18 and core image key `blood-jolt-core-v48`
invalidate stale expansions and helper IDs.

The compiler dispatches each expanded form once and checks date and UUID
metadata only for candidate literals. On parallel cold loads, the loader
can write bytecode and an earlier namespace's summary while encoding
the next entry. It waits for bytecode to succeed before publishing that
entry's summary and drains both writes before executing more code or
reporting failure. A local trace can reuse its Var guards only on
consecutive visits in one native burst while the Var epoch is unchanged.

### Workload timing

The comparisons below alternate process order. Each runtime warmed its
own cache before sampling. The roadmap cases used `--summary --tier2`
on Blood and `JOLT_AOT_CACHE=1` on both sides. All times are medians.

| Partial workload (µs) | Main | This branch | Chez |
|---|---:|---:|---:|
| `run-basic`, first call | 666.60 | 239.10 | 99.00 |
| `run-basic`, steady | 81.40 | 66.98 | 73.94 |
| Optional, first resolution and call | 732.44 | 434.77 | 2,063.50 |
| Optional, second resolution and call | 97.00 | 35.62 | 47.00 |
| Optional body alone, first call | 341.25 | 99.50 | 78.00 |
| Optional body alone, second call | 99.42 | 35.25 | 45.00 |
| Cached `requiring-resolve` per lookup | 0.988 | 0.178 | 0.216 |

The unmodified optional command ran in 100 fresh processes per runtime.
It times the first basic call after loading and both optional calls,
each including resolution and invocation. The separate `resolve.clj`
probe timed the optional body after resolution in 51 processes, each
with a loop of 100,000 cached lookups. Steady basic timings used 21
persistent processes, 100 warmups, a GC and five batches of 200 iterations.

For each stage below, a separate copy of the optional fixture timed one
binding with its arguments ready. Each copy ran in 100 fresh processes
per runtime and printed the elapsed time after both digests. These clocks
perturb the enclosing call, so the individual medians cannot be added.

| Stage (µs) | Main first | Branch first | Chez first | Main second | Branch second | Chez second |
|---|---:|---:|---:|---:|---:|---:|
| Generate records | 96.00 | 37.52 | 18.00 | 20.88 | 13.50 | 14.00 |
| Index by category | 37.58 | 4.50 | 30.00 | 39.33 | 1.58 | 9.00 |
| Rank categories | 169.40 | 34.19 | 13.00 | 29.96 | 7.79 | 10.00 |
| Digest ranking | 18.58 | 7.06 | 4.00 | 5.83 | 2.88 | 3.00 |
| Rolling window | 25.23 | 10.88 | 9.00 | 10.83 | 6.83 | 9.00 |

The calibrated `50k` project used seed 7 and 19 fresh processes per runtime.
After `workload-ready`, each process ran two single iterations with seed 42,
a GC, five ten-iteration batches, then three pairs of ten worker iterations
and five pipeline iterations. All runtimes returned the same checksums.

| Calibrated 50k (ms per iteration) | Main | This branch | Chez |
|---|---:|---:|---:|
| First execution after load | 32.55 | 12.82 | 7.58 |
| Second execution | 5.59 | 4.93 | 4.36 |
| Steady overall | 5.11 | 4.17 | 4.16 |
| Workers | 4.01 | 3.14 | 2.77 |
| Pipelines | 1.10 | 0.98 | 1.20 |

### Remaining costs and checks

The profile counters cover the entire command. In 79 separately
instrumented pairs of the partial command (basic and both optional
calls), the JIT timer fell from 544 to 175 µs. Median promotion attempts
fell from 8 to 0 and JIT bailouts from 37 to 4.

In 19 separately profiled 50k pairs, the JIT timer fell from
22.31 to 7.27 ms and promotion screening from 3.83 to 0.59 ms
across loading and two calls. Separate processes stopped after load,
after one call and after two calls. Both Blood builds reported 8 cache
hits and 118 misses on the warmed project. The branch compiled 2,355
additional functions on the first call and none on the second. The
first-call run recorded 3,254 JIT bailouts on main and zero here.
Raising the compilation threshold slowed later calls.

The first basic call, first optional body, several individual stages
and first 50k execution still cost more than Chez. Worker traces also
showed repeated calls back to the VM for captured writes, delays and
lazy sequences. In the paired measurements, workers took 1.141× as long
as Chez. The median paired ratio for steady 50k overall was 1.008×, with
a nominal 95% interval of 0.974–1.024×. These intervals use order
statistics and assume independent groups. Scheduling and shared hardware
can correlate samples. Overall steady performance varied across runs.

In the strict 10-process, five-batch runs, steady partial took 66.4 vs
74.9 µs per iteration and 50k took 4.21 vs 4.20 ms. Cold and warm 50k
loads took 88.9 and 85.8 ms vs 9,155.7 and 943.8 ms. In a separate check of
101 alternating pairs, median wall time for `partial.main basic 42` on
Blood fell from 6.62 to 6.11 ms with an empty cache and from 5.01 to
4.54 ms with a warm cache. The timer covered process launch through exit.

A separate driver timed the first basic request to an already running
process in 51 groups. Including pipe I/O and command parsing, the median
fell from 924 to 353 µs on Blood. Chez took 2,307 µs. The workload's
internal timer measured 574, 203 and 105 µs respectively.

| Operation (ms) | Main | This branch | Chez |
|---|---:|---:|---:|
| Cons chain including GC | 9.32 | 9.31 | 12.28 |
| Vector sort including GC | 2.60 | 2.25 | 2.89 |
| Double-array gamma, 64k | 0.928 | 0.565 | 0.696 |
| Transducer pipeline, 200k | 7.69 | 1.50 | 6.74 |
| Dynamic binding, 50k | 4.58 | 4.13 | 4.37 |
| Conditional edits with `update`, 100k | 10.87 | 8.44 | 10.14 |
| Live object arrays, 100k | 3.30 | 3.46 | 8.12 |

The first three rows used 13 process groups and the remaining rows used
15. A separate 81-pair repeat of the cons chain measured 9.35 ms on
main and 9.32 ms on the branch, a median paired ratio of 0.997×.

In a separate 61-pair repeat of the live-array test, the medians
were 3.35 ms on main and 3.32 ms here. The median paired
ratio was 1.001× (nominal 95% interval 0.981–1.012×).
The 15-group Chez measurement was 8.12 ms.

The threaded comparison already favored Blood after #42. Five fresh
processes per mode measured 161,338 vs 37,883 requests/s without arenas.
The separate latency run measured p99 of 0.052 vs 0.328 ms.

### Verification

All 1,090 tests passed on macOS ARM64 and Debian x86-64, including
loader and CLI tests.
The full `chez-gaps` suite agreed on checksums with and without JIT. The
14-seed partial check matched both optional results and verified exactly
one initialization per namespace. Seven cache upgrade tests rebuilt all
three cached namespaces on the first launch and hit all three on the next.
The serial and parallel loader builds produced identical bytes for 310
cache files. On Debian, 72 simultaneous cold starts in 12 groups of six
returned the expected results, and all 24 warm checks hit every eligible
cache entry.

The quick and full performance gates passed all 94 and 250 rows, with
six and eleven warnings respectively. Repeating the flagged rows against
current main showed a 6–24% improvement for project timings. Three
microbenchmarks and one memory measurement were within 1.3% of main
by median paired ratio.

The optional stress run stopped after four of the 32 project profiles.
Of 80 rows measured, 76 passed, three cleared on recheck and one failed.
Starting the 50k `macro-hater` watch session took 1.35× as long as the
gate's pin (`07ab72049c`, Blood 0.0.22), then 1.18× on recheck. Both
exceeded the 1.15× limit. In 17 additional groups with the same watch
runner, median startup was 104.1 ms on the pin, 158.6 ms on current
main and 118.7 ms on this branch. The branch beat main in all 17 groups.
The gate failure remains in the partial report. The 200k cases were
not run.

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

# Strict partial comparison used in sections 4.2–4.4 and 4.8
bb benchmarks/opt-roadmap/bench.bb --case partial --runs 10 --batches 5 \
  --strict-flags --strict-init --summary --tier2 --out /tmp/partial-strict.edn

# Full Wave 1 protocol (50k generated project, 10 runs, 5 persistent batches):
bb benchmarks/opt-roadmap/bench.bb --case 50k --runs 10 --batches 5 --out /tmp/50k-baseline.edn

# Strict calibrated comparison used in section 4.8
bb benchmarks/opt-roadmap/bench.bb --case 50k --runs 10 --batches 5 \
  --strict-flags --summary --tier2 --out /tmp/50k-strict.edn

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
