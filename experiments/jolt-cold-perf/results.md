# Jolt Cold Analysis & Caching Results (`clj200k` / `portable200k`)

Persistent benchmark log for the `jolt-cold-perf` pellets in this repository.
Every pellet appends one summary row per table (and a short dated note below with exact commands, phase breakdown, and cache stats) after rebuilding `jolt/target/release/jolt`.

## Summary Log — `clj200k` (`.clj`, 199,249 lines, 511 namespaces)

| Date | Pellet | Commit | `CACHE=0` Cold (s) | Default Run 1 (s) | Cache Populate fg / total-to-warm (s) | Warm Hit (s) | Peak RSS `CACHE=0` / Cache (MB) | Cache Files / Size | Notes |
| --- | --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | --- |
| 2026-12-10 | Baseline (`jolt/main` `d380ee7c9`) | `d380ee7c9` | 7.79 *(6.89 `CHECK=0`)* | 8.37 *(0 `.so`)* | 19.74 / 33.70 *(51.61 sync)* | 1.46 *(Run 3)* | 701 / 766 | 2,556 / 211 MB | 2 misses before warm under default `TWO_STAGE=1` |
| 2026-12-10 | `com-e9680260-10` Single-file binary IR cache (`.jirc`) | `79cdd7541` | 7.84 | 9.55 *(511 `.jirc`)* | 9.55 / 9.55 *(Run 1, 0 workers)* | 2.65 *(Run 2, med. of 3)* | 659 / 766 *(583 warm)* | 512 / 37 MB | 511/511 `hit-ir`, 0 corrupt, 0 fallback; `(workload.main/run 1 1)` = `965603` exact match |
| 2026-12-10 | `com-e9680260-8` Optimize Chez reader (`reader.ss`) | `d98dc6b05` | 7.17 *(med. of 3)* | 8.31 *(511 `.jirc`)* | 8.31 / 8.31 *(Run 1, 0 workers)* | 2.38 *(Run 2, med. of 3)* | 648 / 643 *(574 warm)* | 512 / 37 MB | `jolt-read-stable` 369.7 → 195.2 ms (-47.2% head-to-head; -53.3% vs 418 ms baseline); reader alloc 251.4 → 86.3 MB (-66%); oracle `965603` exact match |

## Summary Log — `portable200k` Head-to-Head vs `light-cljs` (`.cljc`, 199,135 lines, 562 namespaces)

| Date | Compiler / Pellet | Commit | Uncached Cold (s) | Cache Populate fg / total-to-warm (s) | Warm Hit (s) | Peak RSS (MB) | Cache Files / Size | Notes |
| --- | --- | --- | ---: | ---: | ---: | ---: | ---: | --- |
| 2026-12-10 | `light-cljs` (`--jobs 1`, med. of 3) | `7f104867b` | 4.35 *(4.90 full)* | 5.28 *(5.91 full)* | 0.55 *(Run 2)* | 527 / 538 | 1,129 / 90 MB | Analysis+cache only (excl. ~475 ms JS emit + ~68 ms write) |
| 2026-12-10 | `light-cljs` (`--jobs 8`) | `7f104867b` | — | 4.68 *(4.94 full)* | — | 628 | 1,129 / 90 MB | `cache.write-ms` 18.5 ms |
| 2026-12-10 | Jolt Baseline (`jolt/main` `d380ee7c9`) | `d380ee7c9` | 8.85 *(7.64 `CHECK=0`)* | 9.32 Run 1 / 21.50 fg / 37.04 warm *(56.51 sync)* | 1.52 *(Run 3)* | 682 / 794 | 2,811–3,373 / 229 MB | `TWO_STAGE=0 ASYNC=1` fg/warm; default `TWO_STAGE=1` Run 2 is 21.66 fg / 36.96 warm |
| 2026-12-10 | Jolt `com-e9680260-10` (`.jirc`) | `79cdd7541` | 9.10 | 9.85 / 9.85 *(Run 1, +0.75 s vs uncached)* | 2.81 *(Run 2, med. of 3)* | 688 / 801 *(611 warm)* | 563 / 40 MB | 562/562 `hit-ir`, 0 corrupt, 0 fallback; `(workload.main/run 1 1)` = `172778` exact match |
| 2026-12-10 | Jolt `com-e9680260-8` (`reader.ss`) | `d98dc6b05` | 8.04 *(med. of 3)* | 9.27 / 9.27 *(Run 1)* | 2.63 *(Run 2, med. of 3)* | 640 / 608 *(584 warm)* | 563 / 40 MB | `jolt-read-stable` 444.2 → 214.6 ms (-51.7% head-to-head; -58.0% vs 511 ms baseline); reader alloc 274.4 → 94.2 MB (-66%); oracle `172778` exact match |

## Exclusive Phase Breakdown (`clj200k`)

| Pellet | Mode | Read (ms) | Macro Probe (ms) | Analyze (ms) | Type Check (ms) | Tier-0 Pack (ms) | Tier-0 Exec (ms) | IR Passes (ms) | Scheme Emit (ms) | Cache I/O (ms) | Alloc (GB) / GC (s) |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Baseline (`d380ee7c9`) | `CACHE=0` | 418 | 797 | 3,496 | 881 | 1,629 | 313 | — | — | — | 5.07 / 1.03 |
| Baseline (`d380ee7c9`) | `TWO_STAGE=0 ASYNC=1` | 467 | 771 | 4,155 | 1,003 | 1,871 | 355 | 963 | 9,090 | 840 | 19.17 / 2.13 |
| `com-e9680260-8` (`d98dc6b05`) | `CACHE=0` (read phase) | 195 *(215 `portable200k`)* | — | — | — | — | — | — | — | — | *(reader -66% alloc)* |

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

### `com-e9680260-8`: Optimize Chez Clojure reader (`host/chez/reader.ss`) throughput (2026-12-10, commit `d98dc6b05`)
- Optimized `jolt/host/chez/reader.ss` (no other Jolt files touched):
  - 128-byte ASCII flag, hex-digit, and form-dispatch bytevector tables with inline syntax helpers (`%rdr-ws?`, `%rdr-terminator?`, `%rdr-skip-ws`, etc.) and fixnum inner loops (full Unicode fallback for codepoints >= 128).
  - Unified local-`letrec` reader engine (`rdr-read-form-with`) with 1–2 arg known local calls (`rdr-read-form-at`, `rdr-read-seq-push`, `rdr-read-token-in`, `rdr-read-keyword-in`, `rdr-read-dispatch-in`), inline `#\space`/`#\newline` tracking synced with a mutable per-thread cursor + top-level `prev` checkpoint (eliminating `jolt-read-stable` re-scans from byte 0).
  - Per-thread direct-mapped caches of immortal `symstr` cells (16,384 slots) and bare `keyword-t` objects (4,096 slots), validated by `(get-thread-id)` and reset in `rdr-default-modes!`, avoiding throwaway `substring` allocations and `values.ss` `eq` front-cache churn.
  - Zero-allocation fast paths for plain decimal fixnums, escape-free string literals, regex literals, and `nil`/`true`/`false`; reusable per-thread scratch element stack (`elem-buf`) building `cseqn` lists and `pvec` vectors without temporary conses; direct `make-pmap` for position/tag/set metadata and positioned map/set duplicate checks without `guard`/`rdr-at` continuation captures; skipping outer `cseqn`/pos-meta on `#?` resolution; presence flags guarding `rdr-ctor-call?`/`rdr-eval-result?`.
- **`clj200k`** (Chez 10.4.1 release binary, median of 3):
  - Exclusive `jolt-read-stable` phase: **369.7 ms** (head-to-head base `362.0 / 409.0 / 369.7`) → **195.2 ms** (`195.2 / 402.4 / 184.3`, **-47.2%** vs base, **-53.3%** vs 418 ms baseline). Standalone reader microbench: **253.7 → 101.9 ms** (-60%), alloc **251.4 → 86.3 MB** (-66%).
  - Uncached (`JOLT_AOT_CACHE=0`, median of 3): **7.17 s** (`7166.39 / 7146.76 / 7193.67 ms`, real `7.28 s`, RSS **648 MB**).
  - Run 1 (cold `.jirc`): **8.31 s** (`8306.50 ms`, real `8.68 s`, RSS **643 MB**), **512 files / 37 MB**.
  - Run 2 (warm `.jirc`, median of 3): **2.38 s** (`2340.54 / 2413.20 / 2376.02 ms`, RSS **574 MB**).
  - Oracle check `(workload.main/run 1 1)`: `965603` exact match (cold == warm).
- **`portable200k`** (Chez 10.4.1 release binary, median of 3):
  - Exclusive `jolt-read-stable` phase: **444.2 ms** (head-to-head base `444.2 / 528.3 / 441.1`) → **214.6 ms** (`193.2 / 214.6 / 215.1`, **-51.7%** vs base, **-58.0%** vs 511 ms baseline; well below 250 ms target). Standalone reader microbench: **279.4 → 117.3 ms** (-58%), alloc **274.4 → 94.2 MB** (-66%).
  - Uncached (`JOLT_AOT_CACHE=0`, median of 3): **8.04 s** (`8127.37 / 8041.73 / 7973.10 ms`, real `8.14 s`, RSS **640 MB**).
  - Run 1 (cold `.jirc`): **9.27 s** (`9267.33 ms`, real `9.40 s`, RSS **608 MB**), **563 files / 40 MB**.
  - Run 2 (warm `.jirc`, median of 3): **2.63 s** (`2680.43 / 2631.46 / 2588.32 ms`, RSS **584 MB**).
  - Oracle check `(workload.main/run 1 1)`: `172778` exact match (cold == warm).
- Verified with deep AST + `:line`/`:column`/`:file` metadata + symbol-pooling + map-order parity check across 120 corpus files (3,165 top-level forms, 0 mismatches), plus `make -C jolt readscaling utf8decode unit corpus smoke errorreport portcheck attributioncheck`.
- **Follow-up safety fix (commit `a40d6318c`)**: replaced shared `(elem-buf, sp)` stack with atomic single-slot checkout/return on `st[10]` (eliminating `st[11]`) and re-checked `(eq? (vector-ref st 3) s)` after the scan loop in `rdr-line-col-at*`, isolating `elem-buf` and line/col cursors across re-entrant callbacks (`#_`, `*reader-resolver*`, `#=`, dispatch macros, `#:ns{}`, record ctors), mid-read throws, and preemptive fiber switches on one carrier thread (+4 unit tests in `jolt/test/chez/unit.edn`). Re-measured head-to-head (median of 3): standalone `clj200k` **266.7 → 106.5 ms** (-60.1%, alloc **235.3 → 80.0 MB**, -66.0%), `portable200k` **279.1 → 121.2 ms** (-56.6%, alloc **255.6 → 87.0 MB**, -66.0%); `jolt-read-stable` `clj200k` **215.7 ms** (-48.4% vs 418 ms baseline; **577.8 → 224.8 ms** head-to-head), `portable200k` **248.8 ms** (-51.3% vs 511 ms baseline; **732.7 → 301.9 ms** head-to-head). All gates re-verified: `readscaling`, `utf8decode` (42/42), `unit` (3132/3132), `corpus` (8473/8483, 0 new), `smoke` (346/346), `errorreport` (57/57), `portcheck`, `attributioncheck`.

