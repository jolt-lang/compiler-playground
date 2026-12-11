# Jolt Cold Analysis & Caching Results (`clj200k` / `portable200k`)

Persistent benchmark log for the `jolt-cold-perf` pellets in this repository.
Every pellet appends one summary row per table (and a short dated note below with exact commands, phase breakdown, and cache stats) after rebuilding `jolt/target/release/jolt`.

## Summary Log — `clj200k` (`.clj`, 199,249 lines, 511 namespaces)

| Date | Pellet | Commit | `CACHE=0` Cold (s) | Default Run 1 (s) | Cache Populate fg / total-to-warm (s) | Warm Hit (s) | Peak RSS `CACHE=0` / Cache (MB) | Cache Files / Size | Notes |
| --- | --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | --- |
| 2026-12-10 | Baseline (`jolt/main` `d380ee7c9`) | `d380ee7c9` | 7.79 *(6.89 `CHECK=0`)* | 8.37 *(0 `.so`)* | 19.74 / 33.70 *(51.61 sync)* | 1.46 *(Run 3)* | 701 / 766 | 2,556 / 211 MB | 2 misses before warm under default `TWO_STAGE=1` |
| 2026-12-10 | `com-e9680260-10` Single-file binary IR cache (`.jirc`) | `79cdd7541` | 7.84 | 9.55 *(511 `.jirc`)* | 9.55 / 9.55 *(Run 1, 0 workers)* | 2.65 *(Run 2, med. of 3)* | 659 / 766 *(583 warm)* | 512 / 37 MB | 511/511 `hit-ir`, 0 corrupt, 0 fallback; `(workload.main/run 1 1)` = `965603` exact match |

## Summary Log — `portable200k` Head-to-Head vs `light-cljs` (`.cljc`, 199,135 lines, 562 namespaces)

| Date | Compiler / Pellet | Commit | Uncached Cold (s) | Cache Populate fg / total-to-warm (s) | Warm Hit (s) | Peak RSS (MB) | Cache Files / Size | Notes |
| --- | --- | --- | ---: | ---: | ---: | ---: | ---: | --- |
| 2026-12-10 | `light-cljs` (`--jobs 1`, med. of 3) | `7f104867b` | 4.35 *(4.90 full)* | 5.28 *(5.91 full)* | 0.55 *(Run 2)* | 527 / 538 | 1,129 / 90 MB | Analysis+cache only (excl. ~475 ms JS emit + ~68 ms write) |
| 2026-12-10 | `light-cljs` (`--jobs 8`) | `7f104867b` | — | 4.68 *(4.94 full)* | — | 628 | 1,129 / 90 MB | `cache.write-ms` 18.5 ms |
| 2026-12-10 | Jolt Baseline (`jolt/main` `d380ee7c9`) | `d380ee7c9` | 8.85 *(7.64 `CHECK=0`)* | 9.32 Run 1 / 21.50 fg / 37.04 warm *(56.51 sync)* | 1.52 *(Run 3)* | 682 / 794 | 2,811–3,373 / 229 MB | `TWO_STAGE=0 ASYNC=1` fg/warm; default `TWO_STAGE=1` Run 2 is 21.66 fg / 36.96 warm |
| 2026-12-10 | Jolt `com-e9680260-10` (`.jirc`) | `79cdd7541` | 9.10 | 9.85 / 9.85 *(Run 1, +0.75 s vs uncached)* | 2.81 *(Run 2, med. of 3)* | 688 / 801 *(611 warm)* | 563 / 40 MB | 562/562 `hit-ir`, 0 corrupt, 0 fallback; `(workload.main/run 1 1)` = `172778` exact match |

## Exclusive Phase Breakdown (`clj200k`)

| Pellet | Mode | Read (ms) | Macro Probe (ms) | Analyze (ms) | Type Check (ms) | Tier-0 Pack (ms) | Tier-0 Exec (ms) | IR Passes (ms) | Scheme Emit (ms) | Cache I/O (ms) | Alloc (GB) / GC (s) |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Baseline (`d380ee7c9`) | `CACHE=0` | 418 | 797 | 3,496 | 881 | 1,629 | 313 | — | — | — | 5.07 / 1.03 |
| Baseline (`d380ee7c9`) | `TWO_STAGE=0 ASYNC=1` | 467 | 771 | 4,155 | 1,003 | 1,871 | 355 | 963 | 9,090 | 840 | 19.17 / 2.13 |

## Detailed Per-Pellet Entries

### Baseline (2026-12-10, Jolt `d380ee7c9`)
- Built `jolt/target/release/jolt` from latest `jolt/main` (`d380ee7c9`).
- Measured `(require 'workload.main)` (excluding `workload.main/run`) on `code-generators/oracle-workloads/out/clj200k` and `portable200k`.
- Tier-0 executed 34,780/34,780 forms on `clj200k` and 38,176/38,176 forms on `portable200k` (0 punts).
- Sampling profile (`JOLT_AOT_CACHE=0 JOLT_PROFILE=sample` on `clj200k`): `string-hash` 9.6%, `string-equal?` 4.5%, `string=?` 1.9% (16.0% string hash/eq); `pmap-fast-get` 4.7%, `vec-reduce-general` 3.4%, `amap-index` 2.9%, `list-length` 1.9%.

### `com-e9680260-10`: Single-file binary IR cache (`.jirc`) (2026-12-10, commit `79cdd7541`)
- Implemented `jolt/host/chez/ir-cache.ss` wired into `compile-eval.ss` and `loader.ss` (default on under two-stage Tier-0 mode; `JOLT_AOT_IR_CACHE=0` restores legacy `.t0` two-stage mode; `JOLT_AOT_TWO_STAGE=0` keeps direct Run-1 `.so` publishing).
- Single atomic `<ns>-<own>.jirc` file per namespace: 36-byte fixed header + 64-bit dual-lane checksums + manifest prefix (`deps`, `res-ctx`, `res`, `ct-state`, `cti`, `full-key`) + per-file interned string/keyword/symbol tables + binary-encoded `jolt.ir` units + `def-ordinals` + refer-replacement warnings. Secondary `<base>.jirc` handles multi-variant `full-key`s for the same source (e.g. `System/getenv` toggles).
- **`clj200k`**:
  - Uncached (`JOLT_AOT_CACHE=0`): **7.84 s** (`require-ms: 7840.15`, real `7.98 s`, RSS 659 MB).
  - Run 1 (cold populate): **9.55 s** (`require-ms: 9546.49`, real `9.66 s`, RSS 766 MB), **512 files** (511 `.jirc` + 1 `release`), **37 MB** on disk (down from 2,556 files / 211 MB; time-to-warm down from 33.70 s async / 51.61 s sync).
  - Run 2 (warm `hit-ir`, 3 runs): **2.79 s / 2.60 s / 2.65 s** (median **2.65 s**, RSS **583–626 MB**; down from 20.07 s second-miss). 511/511 `hit-ir`, 0 `miss-ir`, 0 corrupt, 0 fallback.
  - Oracle check `(workload.main/run 1 1)`: `965603` exact match (cold == warm).
- **`portable200k`**:
  - Uncached (`JOLT_AOT_CACHE=0`): **9.10 s** (`require-ms: 9099.56`, real `9.21 s`, RSS 688 MB).
  - Run 1 (cold populate): **9.85 s** (`require-ms: 9845.61`, real `9.96 s`, RSS 801 MB, **+0.75 s** caching overhead vs `light-cljs`'s +0.93 s single-threaded), **563 files** (562 `.jirc` + 1 `release`), **40 MB** on disk (vs `light-cljs`'s 1,129 files / 90 MB and baseline Jolt's 2,811–3,373 files / 229 MB).
  - Run 2 (warm `hit-ir`, 3 runs): **3.10 s / 2.71 s / 2.81 s** (median **2.81 s**, RSS **611–612 MB**; down from 21.66 s second-miss). 562/562 `hit-ir`, 0 `miss-ir`, 0 corrupt, 0 fallback.
  - Oracle check `(workload.main/run 1 1)`: `172778` exact match (cold == warm).
- Verified with `test/chez/aot-ir-cache-smoke.sh` (10/10 passed) and `test/chez/aot-two-stage-smoke.sh` (5/5 passed). Note: full CI gate suite skipped per user request in playground.

