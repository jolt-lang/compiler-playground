# Jolt Cold Analysis & Caching Results (`clj200k` / `portable200k`)

Persistent benchmark log for the `jolt-cold-perf` pellets in this repository.
Every pellet appends one summary row per table (and a short dated note below with exact commands, phase breakdown, and cache stats) after rebuilding `jolt/target/release/jolt`.

## Summary Log — `clj200k` (`.clj`, 199,249 lines, 511 namespaces)

| Date | Pellet | Commit | `CACHE=0` Cold (s) | Default Run 1 (s) | Cache Populate fg / total-to-warm (s) | Warm Hit (s) | Peak RSS `CACHE=0` / Cache (MB) | Cache Files / Size | Notes |
| --- | --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | --- |
| 2026-12-10 | Baseline (`jolt/main` `d380ee7c9`) | `d380ee7c9` | 7.79 *(6.89 `CHECK=0`)* | 8.37 *(0 `.so`)* | 19.74 / 33.70 *(51.61 sync)* | 1.46 *(Run 3)* | 701 / 766 | 2,556 / 211 MB | 2 misses before warm under default `TWO_STAGE=1` |
| 2026-12-10 | `com-e9680260-10` Single-file binary IR cache (`.jirc`) | `79cdd7541` | 7.84 | 9.55 *(511 `.jirc`)* | 9.55 / 9.55 *(Run 1, 0 workers)* | 2.65 *(Run 2, med. of 3)* | 659 / 766 *(583 warm)* | 512 / 37 MB | 511/511 `hit-ir`, 0 corrupt, 0 fallback; `(workload.main/run 1 1)` = `965603` exact match |
| 2026-12-10 | `com-e9680260-8` Optimize Chez reader (`reader.ss`) | `d98dc6b05` | 7.17 *(med. of 3)* | 8.31 *(511 `.jirc`)* | 8.31 / 8.31 *(Run 1, 0 workers)* | 2.38 *(Run 2, med. of 3)* | 648 / 643 *(574 warm)* | 512 / 37 MB | `jolt-read-stable` 369.7 → 195.2 ms (-47.2% head-to-head; -53.3% vs 418 ms baseline); reader alloc 251.4 → 86.3 MB (-66%); oracle `965603` exact match |
| 2026-12-10 | `com-e9680260-7` Optimize success-type check (`types*.clj`) | `a949e3163` | 6.87 *(med. of 3)* | 8.26 *(511 `.jirc`)* | 8.26 / 8.26 *(Run 1, 0 workers)* | 2.64 *(Run 2, med. of 3)* | 593 / 600 *(575 warm)* | 512 / 37 MB | `jolt-check-node!` 865.1 → 165.3 ms (-80.9% head-to-head; -81.2% vs 881 ms baseline); checker alloc 712.8 → 36.4 MB (-94.9%); 0 A/B diffs across 34,928 forms; oracle `965603` exact match |
| 2026-12-10 | `com-e9680260-4` Defer Tier-0 fn body packing (`interp.ss`) | `7ba0bc7b8` | 6.33 *(med. of 3)* | 7.42 *(511 `.jirc`)* | 7.42 / 7.42 *(Run 1, 0 workers)* | 1.63 *(Run 2, med. of 3)* | 534 / 534 *(519 warm)* | 512 / 37 MB | `ce-tier0-try-eval` 1,629 → 626.9 ms (-1.00 s, -61.5%; 16,346 deferred / 0 eager); `tier-retained` 32.6 MB; Run 2 warm hit -1.01 s; oracle `965603` exact match |
| 2026-12-10 | `com-e9680260-6` Optimize macro probe & lazy form hashing (`compile-eval.ss`) | `fa0142a13` | 6.01 *(med. of 3)* | 7.05 *(511 `.jirc`)* | 7.05 / 7.05 *(Run 1, 0 workers)* | 1.56 *(Run 2, med. of 3)* | 443 / 522 *(516 warm)* | 512 / 37 MB | `ce-expand-to-top-do` 648.4 → 318.8 ms head-to-head (-50.8%; 316.1 ms post-rebase, -60.3% vs 797 ms baseline); total alloc 3.83 GB (-350 MB head-to-head), GC 0.68 s; oracle `965603` exact match |
| 2026-12-11 | `com-e9680260-5` Reduce analyzer string-hash & pmap overhead | `4e4b8179e` | 4.46 *(med. of 3)* | 5.61 *(511 `.jirc`)* | 5.61 / 5.61 *(Run 1, 0 workers)* | 1.59 *(Run 2, med. of 3)* | 512 / 512 *(502 warm)* | 512 / 37 MB | `jolt-ce-analyze` 3,496 → 2,677.5 ms (-23.4% vs baseline; `ce-analyze-form` 2,895.1 ms; -40.7% head-to-head pre-rebase); analyze alloc 2,790 → 1,658 MB (-40.6%); total alloc 5.07 → 2.54 GB (-49.8%), GC 1.03 → 0.58 s; oracle `965603` exact match |
| 2026-12-11 | `com-e9680260-25` Fix `portcheck` on `interp.ss:$primitive` | `a82ad9ecd` | 3.97 *(med. of 3)* | 5.47 *(511 `.jirc`)* | 5.47 / 5.47 *(Run 1, 0 workers)* | 1.53 *(Run 2, med. of 3)* | 512 / 509 *(512 warm)* | 512 / 37 MB | `portcheck` PASS (0 findings); `t0-pack-fn-ir` excl-GC head-to-head: 284.8 → 287.1 ms cold (+0.8%), 220.1 → 222.1 ms warm (+0.9%; warm require 1,531.4 → 1,533.1 ms); oracle `965603` exact match |
| 2026-12-11 | `com-e9680260-22` `.jirc` v3 pre-packed Tier-0 fns & lazy decode | `78f3c4c4e` | 4.24 *(med. of 3)* | 5.24 *(511 `.jirc`)* | 5.24 / 5.24 *(Run 1, 0 workers)* | 0.63 *(Run 2, med. of 3)* | 513 / 522 *(304 warm)* | 512 / 29 MB | Warm Run 2 **1.70 → 0.63 s** (-62.8% vs audit; -58.6% vs 1.53 s; -56.7% vs 1.46 s `.so`); warm alloc **1,120 → 605 MB** (-46.0%), GC **404 → 113 ms** (-72.1%); 511/511 `hit-ir`; oracle `965603` exact match |
| 2026-12-11 | `com-e9680260-23` `.jirc` v4 4-lane u32 checksum & single-open | `559fca0bc` | 3.93 *(med. of 3)* | 4.75 *(511 `.jirc`)* | 4.75 / 4.75 *(Run 1, 0 workers)* | 0.49 *(Run 2, med. of 3)* | 513 / 517 *(384 warm)* | 512 / 29 MB | `jirc-bv-hash2` **117.7/119.0 → 4.38/4.34 ms** (-96.3% / -96.4% vs `a1b326c84`; -97.2% vs audit); warm Run 2 **0.61 → 0.49 s** (-19.4%); 0 `jirc-read-file`, 511 `jirc-decode-manifest` (down from 1,022); warm alloc **569 MB** (-36 MB); 511/511 `hit-ir`; oracle `965603` exact match |
| 2026-12-11 | `com-e9680260-28` Stop pinning `.jirc` bytevectors for unloaded/already-loaded deps | `94bdb28e7` | 3.93 *(med. of 3)* | 4.77 *(511 `.jirc`)* | 4.77 / 4.77 *(Run 1, 0 workers)* | 0.47 *(Run 2, med. of 3)* | 513 / 551 *(384 warm)* | 512 / 29 MB | `:reload` + dependent (`NARROW=0`): **511 pinned / 29.76 MB → 0 pinned / 0 B** (511 header-only reads, 1 full); warm Run 2 **0.47 s** (no regression vs 0.49 s); 511/511 `hit-ir`; oracle `965603` exact match |
| 2026-12-11 | `com-e9680260-30` Fix Gambit unbound fixnum ops (`reader.ss`) | `7bfed69c5` | 4.60 *(med. of 3, under load)* | 5.47 *(511 `.jirc`)* | 5.47 / 5.47 *(Run 1, 0 workers)* | 0.53 *(Run 2, med. of 3)* | 513 / 553 *(485 warm incl. oracle)* | 512 / 29 MB | Head-to-head standalone `jolt-read-stable` **110.49 → 108.52 ms** (-1.8%, 83.65 MB identical; in-require excl-GC **200.10 → 193.76 ms**, -3.2%); all 7 `gambit*` gates PASS; oracle `965603` exact match |

## Summary Log — `portable200k` Head-to-Head vs `light-cljs` (`.cljc`, 199,135 lines, 562 namespaces)

| Date | Compiler / Pellet | Commit | Uncached Cold (s) | Cache Populate fg / total-to-warm (s) | Warm Hit (s) | Peak RSS (MB) | Cache Files / Size | Notes |
| --- | --- | --- | ---: | ---: | ---: | ---: | ---: | --- |
| 2026-12-10 | `light-cljs` (`--jobs 1`, med. of 3) | `7f104867b` | 4.35 *(4.90 full)* | 5.28 *(5.91 full)* | 0.55 *(Run 2)* | 527 / 538 | 1,129 / 90 MB | Analysis+cache only (excl. ~475 ms JS emit + ~68 ms write) |
| 2026-12-10 | `light-cljs` (`--jobs 8`) | `7f104867b` | — | 4.68 *(4.94 full)* | — | 628 | 1,129 / 90 MB | `cache.write-ms` 18.5 ms |
| 2026-12-10 | Jolt Baseline (`jolt/main` `d380ee7c9`) | `d380ee7c9` | 8.85 *(7.64 `CHECK=0`)* | 9.32 Run 1 / 21.50 fg / 37.04 warm *(56.51 sync)* | 1.52 *(Run 3)* | 682 / 794 | 2,811–3,373 / 229 MB | `TWO_STAGE=0 ASYNC=1` fg/warm; default `TWO_STAGE=1` Run 2 is 21.66 fg / 36.96 warm |
| 2026-12-10 | Jolt `com-e9680260-10` (`.jirc`) | `79cdd7541` | 9.10 | 9.85 / 9.85 *(Run 1, +0.75 s vs uncached)* | 2.81 *(Run 2, med. of 3)* | 688 / 801 *(611 warm)* | 563 / 40 MB | 562/562 `hit-ir`, 0 corrupt, 0 fallback; `(workload.main/run 1 1)` = `172778` exact match |
| 2026-12-10 | Jolt `com-e9680260-8` (`reader.ss`) | `d98dc6b05` | 8.04 *(med. of 3)* | 9.27 / 9.27 *(Run 1)* | 2.63 *(Run 2, med. of 3)* | 640 / 608 *(584 warm)* | 563 / 40 MB | `jolt-read-stable` 444.2 → 214.6 ms (-51.7% head-to-head; -58.0% vs 511 ms baseline); reader alloc 274.4 → 94.2 MB (-66%); oracle `172778` exact match |
| 2026-12-10 | Jolt `com-e9680260-7` (`types*.clj`) | `a949e3163` | 7.99 *(med. of 3)* | 9.69 / 9.69 *(Run 1)* | 3.04 *(Run 2, med. of 3)* | 606 / 610 *(585 warm)* | 563 / 40 MB | `jolt-check-node!` 1,041.2 → 176.4 ms (-83.1% head-to-head; -80.5% vs 906 ms baseline); checker alloc 783.9 → 39.7 MB (-94.9%); 0 A/B diffs across 38,176 forms; oracle `172778` exact match |
| 2026-12-10 | Jolt `com-e9680260-4` (`interp.ss`) | `7ba0bc7b8` | 6.91 *(med. of 3)* | 8.52 / 8.52 *(Run 1)* | 1.77 *(Run 2, med. of 3)* | 547 / 549 *(535 warm)* | 563 / 40 MB | `ce-tier0-try-eval` 1,820 → 711.7 ms (-1.11 s, -60.9%; 17,871 deferred / 0 eager); `tier-retained` 52.2 → 36.6 MB; Run 2 warm hit -1.27 s; oracle `172778` exact match |
| 2026-12-10 | Jolt `com-e9680260-6` (`compile-eval.ss` / macro probe) | `fa0142a13` | 6.35 *(med. of 3)* | 8.00 / 8.00 *(Run 1)* | 1.79 *(Run 2, med. of 3)* | 540 / 542 *(545 warm)* | 563 / 40 MB | `ce-expand-to-top-do` 713.3 → 354.6 ms head-to-head (-50.3%; 358.4 ms post-rebase, -52.0% vs 747 ms baseline); total alloc 4.18 GB (-380 MB head-to-head), GC 0.79 s; oracle `172778` exact match |
| 2026-12-11 | Jolt `com-e9680260-5` (analyzer + host) | `4e4b8179e` | 4.81 *(med. of 3)* | 6.33 / 6.33 *(Run 1)* | 1.78 *(Run 2, med. of 3)* | 528 / 527 *(511 warm)* | 563 / 40 MB | `jolt-ce-analyze` 4,235 → 2,964.2 ms (-30.0% vs baseline; `ce-analyze-form` 3,200.0 ms; -32.8% head-to-head pre-rebase); analyze alloc 3,061 → 1,820 MB (-40.5%); total alloc 5.65 → 2.78 GB (-50.9%), GC 1.32 → 0.65 s; oracle `172778` exact match |
| 2026-12-11 | Jolt `com-e9680260-25` (`interp.ss` `portcheck`) | `a82ad9ecd` | 4.45 *(med. of 3)* | 5.65 / 5.65 *(Run 1)* | 1.54 *(Run 2, med. of 3)* | 533 / 536 *(522 warm)* | 563 / 40 MB | `portcheck`/`adaptercheck`/`gambitcheck` PASS; `sa-u*` macros preserve unchecked Chez codegen; oracle `172778` exact match |
| 2026-12-11 | Jolt `com-e9680260-22` (`.jirc` v3 pre-packed Tier-0) | `78f3c4c4e` | 4.34 *(med. of 3)* | 5.22 / 5.22 *(Run 1, +0.88 s vs uncached)* | 0.65 *(Run 2, med. of 3)* | 533 / 529 *(320 warm)* | 563 / 32 MB | Warm Run 2 **1.79 → 0.65 s** (-63.9% vs audit; -58.0% vs 1.54 s; -57.4% vs 1.52 s `.so`); warm alloc **1,224 → 661 MB** (-46.0%), GC **390 → 118 ms** (-69.7%); 562/562 `hit-ir`; oracle `172778` exact match |
| 2026-12-11 | Jolt `com-e9680260-23` (`.jirc` v4 checksum & single-open) | `559fca0bc` | 4.34 *(med. of 3)* | 5.23 / 5.23 *(Run 1, +0.88 s vs uncached)* | 0.51 *(Run 2, med. of 3)* | 527 / 533 *(379 warm)* | 563 / 32 MB | `jirc-bv-hash2` **126.7/125.1 → 4.74/5.01 ms** (-96.3% / -96.0% vs `a1b326c84`; -97.0% vs audit); warm Run 2 **0.64 → 0.51 s** (-20.6%, **faster than `light-cljs` `0.55 s`**); 0 `jirc-read-file`, 562 `jirc-decode-manifest` (down from 1,124); warm alloc **622 MB** (-39 MB); 562/562 `hit-ir`; oracle `172778` exact match |
| 2026-12-11 | Jolt `com-e9680260-28` (stop pinning `.jirc` bytevectors) | `94bdb28e7` | 4.32 *(med. of 3)* | 5.23 / 5.23 *(Run 1, +0.91 s vs uncached)* | 0.51 *(Run 2, med. of 3)* | 533 / 551 *(381 warm)* | 563 / 32 MB | Warm Run 2 **0.51 s** (no regression vs 0.51 s, faster than `light-cljs` `0.55 s`); 562/562 `hit-ir`; oracle `172778` exact match |
| 2026-12-11 | Jolt `com-e9680260-30` (portable fixnum ops in `reader.ss`) | `7bfed69c5` | 5.19 *(med. of 3, under load)* | 6.21 / 6.21 *(Run 1, under load)* | 0.64 *(Run 2, med. of 3)* | 533 / 552 *(480 warm incl. oracle)* | 563 / 32 MB | Head-to-head standalone `jolt-read-stable` **127.24 → 126.34 ms** (-0.7%, 91.35 MB identical; in-require wall **241.32 → 224.86 ms**, -6.8%); all 7 `gambit*` gates PASS; oracle `172778` exact match |

## Exclusive Phase Breakdown (`clj200k`)

| Pellet | Mode | Read (ms) | Macro Probe (ms) | Analyze (ms) | Type Check (ms) | Tier-0 Pack (ms) | Tier-0 Exec (ms) | IR Passes (ms) | Scheme Emit (ms) | Cache I/O (ms) | Alloc (GB) / GC (s) |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Baseline (`d380ee7c9`) | `CACHE=0` | 418 | 797 | 3,496 | 881 | 1,629 | 313 | — | — | — | 5.07 / 1.03 |
| Baseline (`d380ee7c9`) | `TWO_STAGE=0 ASYNC=1` | 467 | 771 | 4,155 | 1,003 | 1,871 | 355 | 963 | 9,090 | 840 | 19.17 / 2.13 |
| `com-e9680260-8` (`d98dc6b05`) | `CACHE=0` (read phase) | 195 *(215 `portable200k`)* | — | — | — | — | — | — | — | — | *(reader -66% alloc)* |
| `com-e9680260-7` (`a949e3163`) | `CACHE=0` (type-check phase) | — | — | — | 165 *(176 `portable200k`)* | — | — | — | — | — | *(checker -94.9% alloc: 713 → 36 MB)* |
| `com-e9680260-4` (`7ba0bc7b8`) | `CACHE=0` (Tier-0 pack phase) | — | — | — | — | 627 *(712 `portable200k`)* | — | — | — | — | *(`tier-retained` 32.6 / 36.6 MB)* |
| `com-e9680260-6` (`fa0142a13`) | `CACHE=0` (macro-probe phase) | — | 316 *(358 `portable200k`)* | — | — | — | — | — | — | — | 3.83 / 0.68 *(4.18 / 0.79 `portable200k`)* |
| `com-e9680260-5` (`4e4b8179e`) | `CACHE=0` (analyze phase) | — | 297 *(336 `portable200k`)* | 2,678 *(2,964 `portable200k`)* | 164 *(190 `portable200k`)* | — | — | — | — | — | 2.54 / 0.58 *(2.78 / 0.65 `portable200k`; analyze -40.6% alloc)* |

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

### `com-e9680260-7`: Optimize RFC 0006 success-type checking (`jolt.passes.types/check-form`) (2026-12-10, commit `a949e3163`)
- Added a dedicated non-rebuilding type-check walk (`check-walk`) for `jolt.passes.types/check-form` (`jolt/jolt-core/jolt/passes/types.clj`, `types/{check,lattice,narrow}.clj`) plus a trivial leaf/leaf-def short-circuit in `jolt-check-run!` (`jolt/host/chez/compile-eval.ss`):
  - Eliminated `[type node']` tuple allocations, `assoc-ir`/`ann-ir`/`keep-mapped`/`keep-bindings` IR rebuilding, `call-shape` map allocations, and per-call `ares`/`ats` vector allocations on the check-only path.
  - Replaced ~10 per-call `clojure.core` set lookups with a single load-time `core-op-info` dispatch table derived from the same authoritative sets, and unrolled 1–3 arg numeric op checks (preserving exact inner-before-outer diagnostic order).
  - Omitted `:any` entries from `tenv` (`bind-t`), keeping `tenv` empty (`{}`) across most top-level `defn`s; skipped `(binding [*field-type-box* ...])` when `record-shapes` is empty and replaced dead-branch scratch atoms with a `:dead?` flag.
  - Added scalar/any fast-paths in `types/lattice.clj` (`join-t`, `cap`, `truthy-type?`, `erase-decl`, `field-type`, pre-allocated `vec-any`/`vec-num`/`set-any`/`decl-str`/`decl-kw`), `types/check.clj` (`not-number?`, `not-seqable?`, `not-callable?`, `check-num-arg!`, `check-seq-arg!`), and `types/narrow.clj` (`if-narrow-or-nil`, `pred-on`).
  - Ordered `check-walk`'s `case` arms by observed 200k-line AST frequency (`:const` 29%, `:invoke` 25%, `:local` 21%, `:let` 5%, `:if` 4%, `:fn` 3%).
- **`clj200k`** (Chez 10.4.1 release binary, median of 3):
  - Exclusive `jolt-check-node!` phase (34,775 calls): **865.1 ms** (head-to-head base) / **881 ms** (baseline) → **165.3 ms** (`165.0 / 165.3 / 172.5 ms`, **-80.9%** head-to-head, **-81.2%** vs baseline; well below 450 ms target). Checker allocation (`sstats-bytes`): **712.8 → 36.4 MB** (**-94.9%**).
  - Uncached (`JOLT_AOT_CACHE=0`, median of 3): **6.87 s** (`6869.8 / 7048.1 / 6788.5 ms`, real `6.99 s`, RSS **593 MB**; `CHECK=0` median `6.83 s`).
  - Run 1 (cold `.jirc`): **8.26 s** (`8264.1 ms`, real `8.41 s`, RSS **600 MB**), **512 files / 37 MB**.
  - Run 2 (warm `.jirc`, median of 3): **2.64 s** (`2639.6 / 2569.4 / 2762.4 ms`, RSS **575 MB**).
  - Oracle check `(workload.main/run 1 1)`: `965603` exact match (cold == warm). A/B parity of `check-form` vs `infer` across all **34,928** analyzed forms: **0 diffs**.
- **`portable200k`** (Chez 10.4.1 release binary, median of 3):
  - Exclusive `jolt-check-node!` phase (38,175 calls): **1,041.2 ms** (head-to-head base) / **906 ms** (baseline) → **176.4 ms** (`176.4 / 176.4 / 182.4 ms`, **-83.1%** head-to-head, **-80.5%** vs baseline; well below 450 ms target). Checker allocation (`sstats-bytes`): **783.9 → 39.7 MB** (**-94.9%**).
  - Uncached (`JOLT_AOT_CACHE=0`, median of 3): **7.99 s** (`7780.1 / 8076.8 / 7985.5 ms`, real `8.10 s`, RSS **606 MB**; `CHECK=0` median `7.89 s`).
  - Run 1 (cold `.jirc`): **9.69 s** (`9691.7 ms`, real `9.85 s`, RSS **610 MB**), **563 files / 40 MB**.
  - Run 2 (warm `.jirc`, median of 3): **3.04 s** (`3040.0 / 2997.7 / 3052.9 ms`, RSS **585 MB**).
  - Oracle check `(workload.main/run 1 1)`: `172778` exact match (cold == warm). A/B parity of `check-form` vs `infer` across all **38,176** analyzed forms: **0 diffs**.
- Verified with `make -C jolt selfhost rettype infer inferscaling wp narrow unit corpus smoke gambitcheck iridentity attributioncheck` (+19 new regression tests in `jolt/host/chez/run-infer.ss`).

### `com-e9680260-4`: Defer Tier-0 function body packing until first invocation (`host/chez/interp.ss`) (2026-12-10, commit `7ba0bc7b8`)
- Deferred Tier-0 prescan, `const-fold`/`numeric/annotate`, liveness analysis, closure compilation, and `t0-pack` for outermost capture-free `:fn` nodes in `jolt/host/chez/interp.ss`:
  - Single-pass validation and compact bytevector + object-pool encoding (`t0-pack-fn-ir` -> `t0-packed-ir`) using a single-table keyword ID dispatch (`t0-ir-kw-to-id`), snapshotting protocol call sites (keyed by `(ns, name, argc)`) and non-core var cells (so lazy fns survive `remove-ns` / `zj-reset!`), reserving nested `fnsrc` slots, and installing a lightweight arity-wrapper trampoline preserving arity mask, variadic registration, class hooks, metadata, and `fnsrc` metadata.
  - Per-OS-thread packing scratch buffers tagged with `(get-thread-id)` and checked out atomically with `box-cas!` so forked threads, preemptive fibers, re-entrancy, and throws never share a live scratch buffer.
  - Lock-free first-invocation compilation (`t0-force-lazy!`, matching `rt.ss` `deferred-fn-force!`) with atomic commit under `t0-lazy-mu` (no `'compiling` state or `condition-wait`, preventing deadlocks under interrupts and fibers); `t0-live-consts` and nested `fn-classes` are committed only for the winning compile.
  - Direct IR hot tier-up (`t0-compile-fn-ir`) from `t0-packed-ir` without re-analyzing source text or retaining `xlog`, plus lazy callsite scanning on `t0-flush-callsites!`.
  - Added 9 regression checks in `jolt/test/chez/tier0-test.ss` covering deferred arity/variadic/`apply` over infinite seqs, immediate `defmacro` calls, 8-thread concurrent first calls with literal identity, protocol redefinition/arity snapshots, `remove-ns` var-cell snapshots, and hot IR tier-up.
- **`clj200k`** (Chez 10.4.1 release binary, median of 3):
  - Exclusive `ce-tier0-try-eval` (`tier0-pack`) phase: **1,629 ms** (baseline) → **626.9 ms** (`626.9 / 626.5 / 667.7 ms`, **-1,002 ms / -61.5%**; of which `t0-pack-fn-ir` is `343.5 ms` across **16,346** deferred / **0** eager `:fn` nodes). `tier-retained`: **32.6 MB** (vs ~48 MB baseline).
  - Uncached (`JOLT_AOT_CACHE=0`, median of 3): **6.33 s** (`6344.9 / 6332.5 / 6298.3 ms`, real `6.45 s`, RSS **534 MB**; down from 6.87 s / 593 MB after `-7` and 7.79 s / 701 MB baseline).
  - Run 1 (cold `.jirc`): **7.42 s** (`7419.0 ms`, real `7.54 s`, RSS **534 MB**), **512 files / 37 MB**.
  - Run 2 (warm `.jirc`, median of 3): **1.63 s** (`1633.7 / 1661.1 / 1618.1 ms`, RSS **519 MB**; down from 2.64 s / 575 MB after `-7`, **-1.01 s / -38.3%**).
  - Oracle check `(workload.main/run 1 1)`: `965603` exact match (cold == warm).
- **`portable200k`** (Chez 10.4.1 release binary, median of 3):
  - Exclusive `ce-tier0-try-eval` (`tier0-pack`) phase: **1,820 ms** (baseline) → **711.7 ms** (`711.7 / 663.9 / 718.6 ms`, **-1,108 ms / -60.9%**; of which `t0-pack-fn-ir` is `385.9 ms` across **17,871** deferred / **0** eager `:fn` nodes). `tier-retained`: **36.6 MB** (vs **52.2 MB** baseline, **-30%**).
  - Uncached (`JOLT_AOT_CACHE=0`, median of 3): **6.91 s** (`6924.0 / 6860.9 / 6906.4 ms`, real `7.02 s`, RSS **547 MB**; down from 7.99 s / 606 MB after `-7` and 8.85 s / 682 MB baseline).
  - Run 1 (cold `.jirc`): **8.52 s** (`8521.7 ms`, real `8.65 s`, RSS **549 MB**), **563 files / 40 MB**.
  - Run 2 (warm `.jirc`, median of 3): **1.77 s** (`1787.3 / 1772.2 / 1744.3 ms`, RSS **535 MB**; down from 3.04 s / 585 MB after `-7`, **-1.27 s / -41.8%**).
  - Oracle check `(workload.main/run 1 1)`: `172778` exact match (cold == warm).
- Verified with `make -C jolt -j1 tier0 tier0seam tier0census deferredfn fnform threadsafety unit corpus smoke tier0parity attributioncheck`.

### `com-e9680260-6`: Optimize top-level macro probe (`ce-expand-to-top-do`) and eliminate redundant form hashing (2026-12-10, commit `fa0142a13`)
- Optimized top-level macro probing, name-frame initialization, form hashing, and unchanged-form macro-arg walks across `jolt/host/chez/compile-eval.ss`, `jolt/host/chez/converters.ss`, `jolt/host/chez/hasheq.ss`, and `jolt/host/chez/host-contract.ss`:
  - **Lazy `jolt-name-frame`** (`converters.ss` `make-lazy-jolt-name-frame` / `jolt-name-frame-force!`, slot 9): defers form hashing and `jolt-form-occurrences` lookup until first use of slots 0..5 (lexical slots 6..7 stay unforced), capturing `jolt-form-occurrences` at frame creation time, preserving Tier-0 slot-5 reset (`saved5`) and `.jirc` `name-base` capture. Cuts name-base computations by 74% (73,554 → 19,153 calls on `clj200k`, including 93.8% of macro-probe calls).
  - **Fast top-level macro probe & single-pass `do` unrolling** (`compile-eval.ss` lines 1099–1520): short-circuits non-`cseq`, non-symbol, `do`, O(1) `ce-special-head?`, and non-macro heads (via `hc-resolve-cell*` without allocating throwaway `rtab`/`clean` `eq-hashtable`s until macro chain depth >= 2) before creating any frame or `parameterize`; unrolls top-level `(do ...)` children directly (`ce-eval-top-do-children`) with `hc-form-position` hoisted once per `do` and direct realized `cseq` traversal (eliminating double-walk + `apply jolt-list` rebuild).
  - **Lock-free structural form hash & 64-bit fixnum `ce-form-name-base`** (`compile-eval.ss` `ce-form-hash` / `ce-form-name-base`, `hasheq.ss` `hash-ordered-elem` / `hash-ordered` / `pvec-hasheq-cached`): computes bit-for-bit identical Murmur3 hashes (`0/2,000` diffs on `clj200k` and `0/317` diffs on boundary checks) without acquiring `seq-hasheq-mu` or populating the global weak `seq-hasheq-tbl` for interior AST sublists (`seq-hasheq-cached` calls cut 135,009 → 22,793, -83%), and avoids bignum allocations in `ce-form-name-base`.
  - **Zero-allocation unchanged-form walk** (`host-contract.ss` `hc-walk-form` / `hc-walk-cseq` / `hc-walk-pvec` / `hc-walk-map` / `hc-deep-meta?` / `hc-macro-visit`): scans lists, vectors, array-maps, and metadata in place while elements are `eq?` unchanged (cutting `hc-macro-arg/ctx` by -26%).
  - Added 10 regression checks in `jolt/test/chez/tier0-seam-test.ss` covering lazy frame forcing semantics, `ce-form-hash` / `ce-form-name-base` bit-for-bit parity, and zero-hash macro probing on non-macros and non-gensym macros.
- **`clj200k`** (Chez 10.4.1 release binary, median of 3):
  - Exclusive `ce-expand-to-top-do` (40,726 calls): head-to-head vs `aaeff557f` **648.4 → 318.8 ms** (-50.8%); post-rebase on `3f1cd71af`: **316.1 ms** (`322.6 / 303.0 / 316.1 ms`, **-60.3%** vs 797 ms baseline). Total allocated: **3.83 GB** (head-to-head vs `aaeff557f`: **4.82 → 4.47 GB**, **-350 MB**), GC **0.68 s**.
  - Uncached (`JOLT_AOT_CACHE=0`, median of 3): **6.01 s** (`6013.4 / 6092.8 / 5828.5 ms`, real `6.13 s`, RSS **443 MB**; head-to-head vs `aaeff557f`: `7.64 → 6.56 s`, down from `6.33 s` / `534 MB` after `-4`).
  - Run 1 (cold `.jirc`): **7.05 s** (`7049.0 ms`, real `7.17 s`, RSS **522 MB**), **512 files / 37 MB**.
  - Run 2 (warm `.jirc`, median of 3): **1.56 s** (`1558.9 / 1542.4 / 1621.3 ms`, RSS **516 MB**).
  - Oracle check `(workload.main/run 1 1)`: `965603` exact match (cold == warm).
- **`portable200k`** (Chez 10.4.1 release binary, median of 3):
  - Exclusive `ce-expand-to-top-do` (44,726 calls): head-to-head vs `aaeff557f` **713.3 → 354.6 ms** (-50.3%); post-rebase on `3f1cd71af`: **358.4 ms** (`358.4 / 391.2 / 337.7 ms`, **-52.0%** vs 747 ms baseline). Total allocated: **4.18 GB** (head-to-head vs `aaeff557f`: **5.27 → 4.89 GB**, **-380 MB**), GC **0.79 s**.
  - Uncached (`JOLT_AOT_CACHE=0`, median of 3): **6.35 s** (`6320.8 / 6359.9 / 6347.9 ms`, real `6.46 s`, RSS **540 MB**; head-to-head vs `aaeff557f`: `8.44 → 7.80 s`, down from `6.91 s` after `-4`, **-560 ms**).
  - Run 1 (cold `.jirc`): **8.00 s** (`8002.5 ms`, real `8.12 s`, RSS **542 MB**), **563 files / 40 MB**.
  - Run 2 (warm `.jirc`, median of 3): **1.79 s** (`1858.4 / 1778.3 / 1787.2 ms`, RSS **545 MB**).
  - Oracle check `(workload.main/run 1 1)`: `172778` exact match (cold == warm).
- Verified with `make -C jolt -j1 unit corpus smoke tier0 tier0seam tier0parity fnform reprobuildsmoke aotfingerprint iridentity gambitcheck attributioncheck`, `host/chez/run-emit-stable.ss` (94/94), `test/chez/aot-ir-cache-smoke.sh` (10/10), and `test/chez/aot-two-stage-smoke.sh` (5/5). Note: `portcheck` reported only pre-existing `host/chez/interp.ss:$primitive` from `7ba0bc7b8` (0 findings in touched files).

### `com-e9680260-5`: Reduce string-hashing and persistent-map overhead in analyzer hot paths (2026-12-11, commits `39e81a940`, `4e4b8179e`)
- **Caller attribution (before vs after, `clj200k` `JOLT_AOT_CACHE=0`, depth=256 sampler inside `analyze`/`ce-analyze-form`)**:
  - `string-hash`: **672.2 ms (8.44% of analyze)** → **269.6 ms (4.27%, -59.9%)**; full-run `JOLT_PROFILE=sample`: **1,228.0 ms (13.3%)** → **570.3 ms (9.5%, -53.6%)**. Top before callers: `hc-resolve-cell*` (131.4 ms), `ns-sub-ref` (126.9 ms across `hc-resolve-cell*`/`chez-resolve-refer`/`chez-refer-unmapped?`), `hc-macro? -> hc-resolve-cell` (53.7 ms), `intern-symbol-cell` (85.5 ms), `chez-core-excluded?`/`chez-core-refer-cell` (66.3 ms). Top after callers: `intern-symbol-cell` (58.9 ms), `hc-resolve-cell*` (32.3 ms), `hc-intern!` (20.4 ms).
  - `pmap-fast-get`: **577.7 ms (7.25%)** → **214.4 ms (3.40%, -62.9%)**; full-run: **478.2 ms (5.2%)** → **128.5 ms (2.1%, -73.1%)**. Top before callers: `drop-shadowed` (134.8 ms), `hc-resolve-global` (`hc-cell-num-ret` 74.8 ms, `hc-cell-inline-const?` 39.1 ms, `var-private?` 36.1 ms, `hc-cell-arglists-ret?` 24.0 ms), `analyze-list*`/`special-form-name` `pmap-contains?` (60.6 ms), `site-reenv` (30.9 ms), `reduce-ir-children` (31.1 ms). Top after callers: `analyze-symbol` `pmap-contains?` (41.1 ms), `drop-shadowed-1` (31.7 ms).
  - `amap-index`: **287.7 ms (3.61%)** → **205.8 ms (3.26%, -28.5%)**; full-run: **265.8 ms (2.9%)** → **111.6 ms (1.9%, -58.0%)**. Top before callers: `child-env -> pmap-dissoc` (59.5 ms), `site-reenv -> fold-left pmap-dissoc` (42.1 ms), `hc-resolve-global -> amap-from-kvs` (31.7 ms), `analyze-bindings -> pmap-assoc` (24.3 ms).
  - `string-equal?` / `string=?`: inside `analyze`, `string=?` **127.5 ms → 89.4 ms (-29.9%)** (full-run **212.6 → 73.3 ms, -65.5%**; `hc-special? -> member` 22.0 ms eliminated); `string-equal?` full-run **411.7 → 293.2 ms (-28.8%)**.
  - `vec-reduce-general`: **193.6 ms → 131.5 ms (-32.1%)**; `list-length`: **186.6 ms → 44.7 ms (-76.0%)** (full-run both dropped out of top 20).
- **Changes**:
  - **Chez host (`rt.ss`, `ns.ss`, `host-contract.ss`, `collections.ss`, commit `39e81a940`)**:
    - Per-thread namespace-level resolve cache in `host-contract.ss` (validated by `(get-thread-id)`, global+ns resolve epochs, and per-ns/core `ns-cells-index` bucket sizes, with single-symbol eviction in `hc-intern!`) + per-thread `var-cell` `hc-resolve-global` descriptor cache validated by `var-cell-meta` identity (and `var-cell-root` for `^:const`).
    - Routed `var-cell-lookup` through `ns-cells-index` with cached `core-cells-bucket` (zero `string-append` allocation); bumped `jolt-ns-resolve-bump!` on alias/unalias/refer/core-refer/defined transitions and `rebuild-ns-cells-index!`; skipped empty `:exclude` table probes in `chez-core-excluded?`.
    - Replaced `hc-special?` 20-string `member` scan with first/last-char dispatch; merged zero-allocation unchanged fast paths in `hc-walk-form`/`hc-walk-cseq`/`hc-walk-pvec`/`hc-walk-map`/`hc-deep-meta?` with `sa-uvector-ref` and direct `make-pvec` rebuilds; direct `cseqn`/`cseq` vector filling in `hc-elements`.
    - Added string `eq?`/length fast checks in `collections.ss` (`amap-index`, `pmap-fast-get`, `pmap-fast-key=?`) and distinct-keyword 2–5 entry fixed arities in `jolt-hash-map`.
  - **Portable `jolt-core` (`analyzer.clj`, `analyzer/hints.clj`, `analyzer/interop.clj`, `ir.clj`, commit `4e4b8179e`)**:
    - Added `:li-mask` bitmask on `env` (stripped in `site-reenv`) so `drop-shadowed`/`drop-shadowed-1` and `site-reenv` skip absent local-info maps and avoid 15-key `apply dissoc`.
    - Added fast paths to `child-env`, `analyze-body`, `analyze-bindings` (single `form-sym-meta` check, `add-local`), `parse-params`, `analyze-arity`, `analyze-invoke` (0–3 arg unrolled loop), `objx-seg-name` (skip `objx-pos-id` for `:def`, skip `munge`/escape for `:fn`/`:eval`, zero-alloc dot check), `analyze` (`form-list?` before collection checks), and `ir/reduce-ir-children` (`case :op`).
    - Dispatched handled special forms by first character (`handled-special-bare`) and `analyze-special` via `case`; deduplicated `resolve-global`/`form-macro?` in `analyze-macro-call`/`var-symbol-node`; skipped `&env` map construction for core macros that never inspect `&env`; replaced `subs` allocations and linear `num-cast` checks in `analyzer/interop.clj` with char indexing and a static lookup table.
- **`clj200k`** (Chez 10.4.1 release binary, post-rebase on `ee68ed521`, median of 3):
  - Exclusive `jolt-ce-analyze` phase (34,775 calls): **3,496 ms** (baseline) → **2,677.5 ms** (`2677.5 / 2693.1 / 2592.4 ms`, **-23.4%** vs baseline; `ce-analyze-form` **2,895.1 ms**; pre-rebase head-to-head vs `3f1cd71af`: `4,199 → 2,488 ms`, **-40.7%**). `ce-expand-to-top-do`: **297.4 ms** (`297.4 / 298.1 / 283.4 ms`); `jolt-check-node!`: **163.9 ms**. Analyze cumulative alloc: **1,657.8 MB** (`ce-analyze-form` **1,698.6 MB**; down from 2,789.6 MB pre-`-5`, **-40.6%**); total alloc/GC: **2.544 GB / 0.577 s** (down from 5.07 GB / 1.03 s baseline, **-49.8% alloc / -44.0% GC**).
  - Uncached (`JOLT_AOT_CACHE=0`, median of 3): **4.46 s** (`4694.3 / 4464.5 / 4415.3 ms`, real `4.58 s`, RSS **512 MB**; down from `6.01 s` after `-6` and `7.79 s` baseline).
  - Run 1 (cold `.jirc`): **5.61 s** (`5606.0 ms`, real `5.72 s`, RSS **512 MB**), **512 files / 37 MB**.
  - Run 2 (warm `.jirc`, median of 3): **1.59 s** (`1592.5 / 1596.8 / 1541.6 ms`, RSS **502 MB**).
  - Oracle check `(workload.main/run 1 1)`: `965603` exact match (cold == warm).
- **`portable200k`** (Chez 10.4.1 release binary, post-rebase on `ee68ed521`, median of 3):
  - Exclusive `jolt-ce-analyze` phase (38,175 calls): **4,235 ms** (baseline) → **2,964.2 ms** (`2897.6 / 3057.8 / 2964.2 ms`, **-30.0%** vs baseline; `ce-analyze-form` **3,200.0 ms**; pre-rebase head-to-head vs `3f1cd71af`: `4,446 → 2,988 ms`, **-32.8%**). `ce-expand-to-top-do`: **335.6 ms** (`309.8 / 335.6 / 370.5 ms`); `jolt-check-node!`: **190.2 ms**. Analyze cumulative alloc: **1,820.3 MB** (`ce-analyze-form` **1,864.9 MB**; down from 3,061.0 MB pre-`-5`, **-40.5%**); total alloc/GC: **2.776 GB / 0.645 s** (down from 5.65 GB / 1.32 s baseline, **-50.9% alloc / -51.1% GC**).
  - Uncached (`JOLT_AOT_CACHE=0`, median of 3): **4.81 s** (`5072.0 / 4727.5 / 4808.6 ms`, real `4.92 s`, RSS **528 MB**; down from `6.35 s` after `-6` and `8.85 s` baseline).
  - Run 1 (cold `.jirc`): **6.33 s** (`6331.5 ms`, real `6.45 s`, RSS **527 MB**), **563 files / 40 MB**.
  - Run 2 (warm `.jirc`, median of 3): **1.78 s** (`1787.9 / 1753.3 / 1784.3 ms`, RSS **511 MB**).
  - Oracle check `(workload.main/run 1 1)`: `172778` exact match (cold == warm).
- Verified at rebased head with `make -C jolt -j1 selfhost unit corpus smoke iridentity compilescaling nsscaling arraymap hamt tier0seam gambitcheck threadsafety attributioncheck` plus `sh jolt/test/chez/aot-ir-cache-smoke.sh` (10/10).

### `com-e9680260-11`: Audit `.jirc` against superseded pellets `-1`/`-2`/`-3`/`-9` (2026-12-11, measured at `6b9e86f97`)
- Audit-only pellet (zero files changed under `jolt/`). Built `jolt/target/release/jolt` fresh at `6b9e86f97` (Chez 10.4.1, macOS arm64; shared machine, medians of 3 for default-mode timings; oracle `(workload.main/run 1 1)` verified `965603` on `clj200k` and `172778` on `portable200k` cold and warm).

#### Acceptance Criteria Verdicts (`-3`, `-9`, `-1`, `-2`)
| Pellet / Criterion | Target | Measured (`clj200k` / `portable200k` at `6b9e86f97`) | Verdict |
| --- | --- | --- | --- |
| `-3` (1) Run 1 fg, Run 2, total time-to-warm documented | Concrete measurements vs baseline on both workloads | `clj200k`: uncached **4.76 s** (4.25–4.40 s req-only), Run 1 **5.88 s** (+1.12 s), Run 2 **1.70 s** (1.63 s req-only), time-to-warm **5.88 s** (baseline 33.70 s async / 51.61 s sync). `portable200k`: uncached **5.10 s** (4.79 s req-only), Run 1 **6.31 s** (+1.22 s), Run 2 **1.79 s** (1.81 s req-only), time-to-warm **6.31 s** (baseline 37.04 s / 56.51 s). | **met** |
| `-3` (2) Reduce fg admission penalty / achieve Run 2 warm hit without Run 1 regression; close Run 2 gap vs `light-cljs` (`0.55 s`) | Eliminate 12–13 s fg emit pause & 2-miss warm-up; modest Run 1 overhead; competitive warm Run 2 | Run 1 overhead **+1.12 s** (`jirc-write-file!` 992 ms) / **+1.22 s** (`1,120 ms`); 0 workers; 511/511 & 562/562 `hit-ir` on Run 2. **Gaps**: warm Run 2 (**1.70 s / 1.79 s**) is slower than legacy `.so` warm hit (1.43–1.69 s; baseline 1.46 / 1.52 s) and **3.25× `light-cljs` (0.55 s)**; plus `.jirc` fallback dead-end (`loader.ss:2911`) loops `miss-ir` forever on punted/unserializable namespaces. | **partly met** |
| `-3` (3) Exact AOT invalidation semantics (deps, resources, data readers, def ordinals, macro-time evals, read-only cache) + `.jirc` test coverage | All 6 preserved and covered by gates/tests for `.jirc` | All 6 work in live probes (deps, `io/resource` edit, `data_readers.clj` edit, `var-def-ordinal` `[1 2 3]`, macro-time vs runtime evals, empty + pre-populated RO cache). **Gap**: all 8 existing CI AOT smoke tests force `TWO_STAGE=0` or `IR_CACHE=0`; `aotircachesmoke` (11/11 at `6b9e86f97`) is **absent from `CI-GATES`** and omits tests for resources, data readers, def ordinals, macro-time evals, pre-populated RO hit, `:reload`, stack traces, and concurrent writers. | **partly met** |
| `-3` (4) Relevant gates pass (`aotcachesmoke`, `aotworkersmoke`, `aottwostagesmoke`, `aotfingerprint`, `formcacheworker`, `aotcachepathsmoke`, `aotcacheenvsmoke`, `tier0`, `unit`, `smoke`) | All pass | All 10 gates **PASS** (plus `aotircachesmoke` 11/11). | **met** |
| `-3` (5) `jolt/` commits self-contained | Only `jolt/` paths in compiler commits | Verified (`79cdd7541` and follow-ups; 0 `jolt/` edits here). | **met** |
| `-9` (1) Document file count, MB by extension, write time, warm hit (default & legacy) | Concrete numbers on both workloads | Default `.jirc`: `clj200k` **512 files / 35.55 MB** (37 MB `du`; 511 `.jirc` + 1 `.used`), `jirc-write-file!` 992 ms; `portable200k` **563 files / 38.98 MB** (40 MB `du`; 562 `.jirc` + 1 `.used`), `1,120 ms`. Legacy `IR_CACHE=0`: **3,067 files / 211 MB** (`clj200k`: 511 each `.so` 121.72 MB, `.scm` 81.79 MB, `.deps`/`.ct`/`.cti`/`.t0` 0.05 MB) & **3,373 files / 229 MB** (`portable200k`: 562 each `.so` 133.65 MB, `.scm` 89.38 MB, sidecars 0.04 MB). Legacy `TWO_STAGE=0`: **2,556 / 2,811 files, 211 / 229 MB** (`aot-write-sidecars!` 353 / 380 ms + `aot-publish-artifact!` 448 / 455 ms). | **met** |
| `-9` (2) Reduce file count, sidecar I/O, disk footprint (`.scm` cleanup); warm hit >= as fast | Major file/disk/IO cut; warm hit <= 1.46 / 1.52 s | Default path cuts files **-80% to -83%** and disk **-82.5%**, 0 leftover `.scm`/sidecars on normal path, warm kernel `sys` time `0.30–0.34 s → 0.10–0.12 s` (-65%). **Gaps**: warm Run 2 (**1.70 / 1.79 s**) is slower than legacy `.so` warm hit (1.43–1.69 s); `.jirc` is opened & manifest-decoded twice per ns on hit; legacy modes still retain 81.8–89.4 MB `.scm` + 4–5 sidecars; fallback path leaks `.deps`/`.ct`/`.cti`/`.t0`. | **partly met** |
| `-9` (3) Preserve invalidation, RO cache, concurrent safety, stack-trace/source behavior | All preserved | Stack traces preserve file:line (`st.core/boom (./src/st/core.clj:3)`), invalidation & RO cache work. **Gaps**: no concurrent `.jirc` writer test; `jirc-write-file!` uses `.tmp<pid>` without thread-id; invalidation test coverage gap (see `-3` (3)). | **partly met** |
| `-9` (4) Relevant gates pass (`aotcachesmoke`, `aotworkersmoke`, `aottwostagesmoke`, `aotfingerprint`, `aotcachepathsmoke`, `aotcachesourcepathsmoke`, `aotcachestarfilesmoke`, `aotcacheenvsmoke`, `formcacheworker`, `loadercache`) | All pass | All 10 gates **PASS**. | **met** |
| `-9` (5) `jolt/` commits self-contained | Only `jolt/` paths | Verified. | **met** |
| `-1` (1) Parallelize `--aot-worker` `.scm -> .so` compile (`TWO_STAGE=0 ASYNC=1`) | Worker tail reduced >= 3× (<= 4.7 s / 5.2 s) | **Unreachable in default mode** (0 `--aot-worker` processes spawned; time-to-warm 5.88 / 6.31 s). Still reachable when `aot-tier0-cache-mode?` is `#f` (`direct-linking`, `*compile-files*`, `JOLT_TRACE=1`) or opt-out legacy modes. Measured in legacy `TWO_STAGE=0 ASYNC=1`: `clj200k` fg 16.08 s, total **34.14 s**, **tail 17.92 s** (`IR_CACHE=0` Run 2: total 35.63 s, tail 18.67 s); `portable200k` fg 16.77 s, total **37.44 s**, **tail 20.53 s** (`IR_CACHE=0`: total 37.39 s, tail 20.13 s). Unfixed in legacy modes, not worth prioritizing for default loads. | **no longer applicable** |
| `-1` (2) Warm hit 100% clean, 0 corrupt/partial | 100% hits, 0 corrupt | Default Run 2: 511/511 & 562/562 `hit-ir`, 0 corrupt. Legacy `IR_CACHE=0` Run 3: 511/511 & 562/562 `hit` (`.so`), 0 corrupt. | **met** |
| `-1` (3) Relevant gates pass (`aotcachesmoke`, `aotworkersmoke`, `aottwostagesmoke`, `formcacheworker`, `aotcacheenvsmoke`, `lockcheck`) | All pass | All 6 gates **PASS** (`lockcheck`: 0 allowlisted sites). | **met** |
| `-1` (4) `jolt/` commits self-contained | Only `jolt/` paths | Verified. | **met** |
| `-2` (1) Eliminate quadratic string concat in `jolt.backend-scheme` (`ce-emit-node`) | >= 3× speedup in `ce-emit-node` and major cut in +14–15 GB alloc | **Unreachable on default `.jirc` `require`** of `clj200k`/`portable200k` (0 Tier-0 punts → 0 `ce-emit-node` calls). **Still reachable** in `jolt build`, `clojure.core/compile`, `direct-linking`, `JOLT_TRACE=1`, hot tier-up, punted forms, and legacy AOT modes. Measured in legacy `TWO_STAGE=0 ASYNC=1`: `clj200k` `ce-emit-node` **9,677 ms** (34,774 calls), total alloc **16.24 GB** (+13.70 GB over uncached, GC 1.60 s); `portable200k` **10,586 ms** (38,174 calls), total alloc **17.64 GB** (+14.86 GB, GC 1.84 s). Original problem persists unfixed (`backend_scheme.clj` still nests `str`/`str/join`); bypassed on default `.jirc` load, worth revisiting later for `jolt build` speed. | **no longer applicable** |
| `-2` (2) Deterministic emitted Scheme (`run-emit-stable.ss`, `reprobuildsmoke`) | 0 diffs / passes | `run-emit-stable.ss` **94/94 PASS**; `reprobuildsmoke` **3/3 PASS**. | **met** |
| `-2` (3) Relevant gates pass (`selfhost`, `unit`, `corpus`, `smoke`, `reprobuildsmoke`, `aotcachesmoke`, `aotfingerprint`, `gambitcheck`) | All pass | All 8 gates **PASS** (`selfhost` 3-pass fixpoint, `unit`, `corpus`, `smoke` 346/346, `reprobuildsmoke` 3/3, `aotcachesmoke` 61/61, `aotfingerprint` 10/10, `gambitcheck` 0 failures). | **met** |
| `-2` (4) `jolt/` commits self-contained | Only `jolt/` paths | Verified. | **met** |

#### Where Warm Run 2 Time Goes (Instrumented `.jirc` Hit vs `light-cljs` `0.55 s` and Legacy `.so`)
- **`clj200k`** (`1,640 ms` total, **1,120 MB** alloc, **404 ms** GC; require-only RSS **506 MB** vs legacy `.so` **610 MB** / baseline **766 MB**):
  - `jirc-read-file`: **701.9 ms** (42.8%) = `jirc-decode-payload` **503.4 ms** (30.7%) + `jirc-bv-hash2` **154.7 ms** (9.4%, 1,533 calls = 3×/ns) + 2nd `.jirc` open/read **~43.8 ms** (2.7%).
  - `ce-tier0-try-eval`: **520.1 ms** (31.7%, incl. `t0-pack-fn-ir` **246.4 ms** across 16,346 `:fn`s).
  - Key validation & header I/O (`aot-full-key-suffix` 60.2 ms incl. `aot-read-own-key` 30.3 ms, `jirc-read-header` 11.7 ms, `aot-dep-digest` 9.2 ms, `aot-load-key` 2.0 ms): **~62 ms** (3.8%).
  - Actual Tier-0 top-level execution + loader glue + `aot-replay-def-ordinals!` (4.7 ms): **~356 ms** (21.7%).
- **`portable200k`** (`1,729 ms` total, **1,224 MB** alloc, **390 ms** GC; require-only RSS **523 MB** vs legacy `.so` **595–597 MB** / baseline **794 MB**):
  - `jirc-read-file`: **841.4 ms** (48.7%) = `jirc-decode-payload` **639.6 ms** (37.0%) + `jirc-bv-hash2` **167.8 ms** (9.7%, 1,686 calls) + 2nd `.jirc` open/read **~34.0 ms** (2.0%).
  - `ce-tier0-try-eval`: **515.1 ms** (29.8%, incl. `t0-pack-fn-ir` **270.1 ms** across 17,871 `:fn`s).
  - Key validation & header I/O (`aot-full-key-suffix` 102.3 ms incl. `aot-read-own-key` 33.8 ms, `jirc-read-header` 11.5 ms, `aot-dep-digest` 9.2 ms, `aot-load-key` 2.2 ms): **~105 ms** (6.1%).
  - Actual Tier-0 top-level execution + loader glue + `aot-replay-def-ordinals!` (5.2 ms): **~267 ms** (15.4%).
- **Run 1 `.jirc` write overhead**: `jirc-write-file!` **991.6 ms** (`clj200k`: `jirc-encode-payload` 670.3 ms, `jirc-bv-hash2` 153.7 ms, disk write/rename ~168 ms) / **1,120.4 ms** (`portable200k`: encode 779.2 ms, hash 171.7 ms, write/rename ~170 ms). Also calls `jirc-read-header` 2×/ns (`1,022 / 1,124` calls) on an empty cache.

#### Regressions Since Baseline (`d380ee7c9`) & Full Gate Run (`-j1` at `6b9e86f97`)
- **Uncached time**: **No regression** (`clj200k` 7.79 → **4.76 s** median / 4.25–4.40 s req-only, -39%; `portable200k` 8.85 → **5.10 s** / 4.79 s req-only, -42%).
- **Peak RSS**: **No regression** (`clj200k` 701/766 MB → **512 / 508 / 506 MB** uncached/Run1/Run2 req-only; `portable200k` 682/794 MB → **528 / 532 / 523 MB**).
- **Warm cache hit latency (REGRESSION vs baseline `.so`)**: `clj200k` 1.46 s → **1.70 s** (+16%); `portable200k` 1.52 s → **1.79 s** (+18%).
- **CI gate failure (REGRESSION)**: `make -C jolt -j1 portcheck` **FAILS** (`rc=2`) on `host/chez/interp.ss:$primitive` (6 `#3%` calls at lines 2283, 2294, 2311, 2317, 2559, 2560 from `7ba0bc7b8`).
- **All 21 gates run sequentially (`-j1`)**: **20 PASS** (`aotircachesmoke` 11/11, `aotcachesmoke` 61/61, `aotworkersmoke`, `aottwostagesmoke` 5/5, `aotfingerprint` 10/10, `aotcachepathsmoke` 5/5, `aotcachesourcepathsmoke` 8/8, `aotcachestarfilesmoke` 4/4, `aotcacheenvsmoke` 10/10, `formcacheworker`, `loadercache`, `lockcheck`, `tier0` 382/382, `unit`, `corpus`, `smoke` 346/346, `reprobuildsmoke` 3/3, `gambitcheck`, `selfhost`, `run-emit-stable.ss` 94/94, `attributioncheck`), **1 FAIL** (`portcheck`).

#### Gaps and Failures (Ordered by Impact)
1. **Warm Run 2 IR-map decode + Tier-0 re-packing (`1,023–1,155 ms`, 62–67% of warm Run 2; 1,120–1,224 MB alloc)** — accounts for the entire regression vs legacy `.so` warm hits and most of the 3.25× gap vs `light-cljs` (`0.55 s`). Filed as **`com-e9680260-22`**.
2. **`portcheck` CI gate failure (`host/chez/interp.ss:$primitive`)** — breaks `make -C jolt ci` / `test` at HEAD. Filed as **`com-e9680260-25`**.
3. **`.jirc` fallback dead-end bug (`loader.ss:2911`)** — punted or unserializable namespaces write `.deps`/`.ct`/`.cti`/`.t0` on Run 1 and then hit `miss-ir` forever on Runs 2+ (0% cache hits, leaking 4 legacy sidecars/ns). Filed as **`com-e9680260-24`**.
4. **`.jirc` test & CI blind spot** — `aotircachesmoke` is not in `CI-GATES`, all 8 CI AOT smoke scripts opt out of `.jirc`, and 4 of 6 invalidation dimensions (resources, data readers, def ordinals, macro-time evals) plus pre-populated RO hits, `:reload`, stack traces, and concurrent writers have no `.jirc` tests. Filed as **`com-e9680260-26`**.
5. **`.jirc` pure-Scheme checksum (`154–172 ms` on BOTH Run 1 and Run 2) + double-open / double-manifest-decode + thread-unsafe `.tmp<pid>`** — ~170–200 ms avoidable overhead per run. Filed as **`com-e9680260-23`**.
6. *(Opt-out legacy & `jolt build` paths — not filed as pellets per scope)*:
   - Quadratic string concat in `jolt.backend-scheme` (`9.68–10.59 s`, `+13.7–14.9 GB` alloc in `TWO_STAGE=0`; also impacts `jolt build`, `clojure.core/compile`, `direct-linking`, `JOLT_TRACE=1`).
   - Single-threaded `--aot-worker` (`17.92–20.53 s` worker tail, `34.1–37.4 s` total-to-warm in `TWO_STAGE=0`/`IR_CACHE=0`).
   - Legacy `.scm` retention (`81.8–89.4 MB`) and 4–5 separate sidecar files (`2,556–3,373` files) in `TWO_STAGE=0`/`IR_CACHE=0`.

### `com-e9680260-25`: Fix `portcheck` CI gate failure on `host/chez/interp.ss:$primitive` (2026-12-11, commit `a82ad9ecd`)
- Replaced the 8 raw `#3%` primitive calls (6 lines: 2283, 2294, 2311, 2317, 2559, 2560) in `jolt/host/chez/interp.ss` `t0-pack-fn-ir` with portable `capability-unchecked` adapter macros:
  - Used existing `sa-uvector-set!` / `sa-uvector-ref` for the 7 vector operations (matching existing `sa-uvector-ref` calls in `t0-pack-fn-ir`).
  - Added `sa-ubytevector-u8-ref` and `sa-ubytevector-u8-set!` to `jolt/host/scheme-adapter/CONTRACT.txt`, `jolt/host/chez/scheme-adapter-runtime.ss`, `jolt/host/gambit/scheme-adapter-runtime.ss`, `jolt/host/gambit/gambitcheck.ss`, and `jolt/host/scheme-adapter/guile.ss`.
  - Release builds compile at `(optimize-level 2)` (`build-jolt.ss:422`), not level 3: testing plain `bytevector-u8-set!` regressed `t0-pack-fn-ir` (GC-excluded, 16,346 calls) by **+5.4% cold** (`283.8 → 299.1 ms`) and **+3.9% warm** (`211.4 → 219.6 ms`), whereas `sa-ubytevector-u8-set!` preserves the exact `#3%` Chez expansion with zero regression.
- **Head-to-head `t0-pack-fn-ir` on `clj200k`** (interleaved 3x vs unmodified `97d5b40b7`, 16,346 calls):
  - Cold (`JOLT_AOT_CACHE=0`, excl-GC median): **284.8 ms** (`281.0 / 284.8 / 297.0 ms`) → **287.1 ms** (`282.8 / 287.1 / 296.7 ms`, **+0.8%**, noise floor; wall median `330.0 ms` vs `340 ms` baseline).
  - Warm (`JOLT_AOT_CACHE=1` Run 2, excl-GC median): **220.1 ms** (`219.0 / 232.2 / 220.1 ms`) → **222.1 ms** (`224.7 / 222.1 / 218.6 ms`, **+0.9%**, noise floor; warm require median `1,531.4 → 1,533.1 ms`, +0.1%).
- **`clj200k`** (Chez 10.4.1 release binary, median of 3):
  - Uncached (`JOLT_AOT_CACHE=0`): **3.97 s** (`4328.0 / 3972.2 / 3961.8 ms`, real `4.09 s`, RSS **512 MB**).
  - Run 1 (cold `.jirc`): **5.47 s** (`5469.9 ms`, real `5.58 s`, RSS **509 MB**), **512 files / 37 MB**.
  - Run 2 (warm `.jirc`, median of 3): **1.53 s** (`1559.8 / 1533.0 / 1530.1 ms`, real `1.65 s`, RSS **512 MB**).
  - Oracle check `(workload.main/run 1 1)`: `965603` exact match (cold == warm).
- **`portable200k`** (Chez 10.4.1 release binary, median of 3):
  - Uncached (`JOLT_AOT_CACHE=0`): **4.45 s** (`4765.1 / 4447.3 / 4361.2 ms`, real `4.56 s`, RSS **533 MB**).
  - Run 1 (cold `.jirc`): **5.65 s** (`5647.1 ms`, real `5.75 s`, RSS **536 MB**), **563 files / 40 MB**.
  - Run 2 (warm `.jirc`, median of 3): **1.54 s** (`1540.3 / 1523.7 / 1598.6 ms`, real `1.64 s`, RSS **522 MB**).
  - Oracle check `(workload.main/run 1 1)`: `172778` exact match (cold == warm).

### `com-e9680260-22`: Avoid IR-map decode and Tier-0 re-packing on `.jirc` warm hits (2026-12-11, commit `78f3c4c4e`)
- Bumped `.jirc` wire format to v3 (`jolt/host/chez/ir-cache.ss`, `interp.ss`, `compile-eval.ss`, `test/chez/tier0-test.ss`):
  - Added `jirc-tag-packed-fn` (tag 31) serializing pre-packed Tier-0 `:fn` metadata plus a length-prefixed `([fform], pbv, pobjs)` payload directly into `.jirc` instead of full Clojure IR maps.
  - Indexed string/keyword/symbol intern tables lazily in `jirc-decode-payload` and skipped packed `:fn` bodies in O(1) on warm load, decoding individual bodies on first call or tier-up under a per-file mutex with ARM64-safe `box-cas!` retry.
  - Added `t0-compile-prepacked-fn` to re-snapshot current-process `var-cell`s and protocol shims without re-decoding IR maps or running `t0-pack-fn-ir`, preserving exact `fnsrc`, metadata, hot IR tier-up, and `name-frame` `#f` sentinel semantics.
- **`clj200k`** (Chez 10.4.1 release binary, median of 3):
  - Uncached (`JOLT_AOT_CACHE=0`): **4.24 s** (`4236.1 / 4081.0 / 4283.4 ms`, real `4.36 s`, RSS **513 MB**).
  - Run 1 (cold `.jirc`, median of 3): **5.24 s** (`5244.4 / 5239.1 / 5026.6 ms`, real `5.35 s`, RSS **522 MB**; **+1.00 s** over uncached, within `<= +1.2 s`), **512 files / 29 MB** (`30,104 KB`, down from 37 MB, within `<= 50 MB`).
  - Run 2 (warm `.jirc`, median of 3): **0.63 s** (`641.0 / 627.0 / 632.5 ms`, real `0.74 s`, RSS **304 MB**; **-62.8%** vs `1.70 s` audit, **-58.6%** vs `1.53 s` prior commit, **-56.7%** vs `1.46 s` legacy `.so`; target `<= 1.15 s`).
  - Warm heap alloc / GC (`sstats` over `(require 'workload.main)`): **605.0 MB** alloc (**-46.0%** vs `1,120 MB` audit; target `>= 40%` reduction), **112.6 ms** GC (**-72.1%** vs `404 ms`).
  - Oracle check `(workload.main/run 1 1)`: `965603` exact match (cold == warm); **511/511** `hit-ir` (0 miss, 0 corrupt, 0 fallback).
- **`portable200k`** (Chez 10.4.1 release binary, median of 3):
  - Uncached (`JOLT_AOT_CACHE=0`): **4.34 s** (`4341.0 / 4294.5 / 4349.8 ms`, real `4.44 s`, RSS **533 MB**).
  - Run 1 (cold `.jirc`, median of 3): **5.22 s** (`5140.5 / 5221.3 / 5266.4 ms`, real `5.32 s`, RSS **529 MB**; **+0.88 s** over uncached, within `<= +1.2 s`; faster than `light-cljs --jobs 1` `5.28 s`), **563 files / 32 MB** (`33,016 KB`, down from 40 MB, within `<= 50 MB`).
  - Run 2 (warm `.jirc`, median of 3): **0.65 s** (`666.8 / 633.1 / 646.8 ms`, real `0.74 s`, RSS **320 MB**; **-63.9%** vs `1.79 s` audit, **-58.0%** vs `1.54 s` prior commit, **-57.4%** vs `1.52 s` legacy `.so`; target `<= 1.25 s`).
  - Warm heap alloc / GC (`sstats` over `(require 'workload.main)`): **661.3 MB** alloc (**-46.0%** vs `1,224 MB` audit; target `>= 40%` reduction), **118.0 ms** GC (**-69.7%** vs `390 ms`).
  - Oracle check `(workload.main/run 1 1)`: `172778` exact match (cold == warm); **562/562** `hit-ir` (0 miss, 0 corrupt, 0 fallback).
- Verified with `make -C jolt -j1 aotircachesmoke tier0 tier0seam tier0parity threadsafety unit corpus smoke portcheck attributioncheck` (all pass, including 21/21 `aotircachesmoke` after rebase onto `7bce73e3e`).

### `com-e9680260-23`: Eliminate `.jirc` double-open and accelerate payload checksum (2026-12-11, commit `559fca0bc`)
- Re-baselined at `a1b326c84` (post-`com-e9680260-22` v3): `jirc-bv-hash2` was still **117.7 / 119.0 ms** on `clj200k` (Run 1 / Run 2, 1,022 / 1,533 calls) and **126.7 / 125.1 ms** on `portable200k` (1,124 / 1,686 calls), with 2× `.jirc` opens & manifest decodes on warm Run 2 (`1,022 / 1,124` `jirc-decode-manifest`, `511 / 562` `jirc-read-file`) and 2× `jirc-read-header` on cold Run 1 (`1,022 / 1,124`).
- Changes (`jolt/host/chez/ir-cache.ss`, `loader.ss`, `scheme-adapter-runtime.ss`, `host/gambit/{scheme-adapter-runtime,gambitcheck}.ss`, `host/scheme-adapter/{CONTRACT.txt,guile.ss}`, `test/chez/aot-ir-cache-smoke.sh`):
  - Bumped `.jirc` format version to **v4** and replaced byte-by-byte `jirc-bv-hash2` with a zero-allocation 4-lane little-endian `u32` word-at-a-time checksum (28-bit prime multipliers, max product `< 2^60 - 1`, high-bit fold per step + `fmix32` finalizer) via a new `sa-ubytevector-u32-le-ref` adapter macro (preserving `portcheck`/`adaptercheck`/`gambitcheck`).
  - Added `jirc-read-all-bytes` (`file-length` + unbuffered `get-bytevector-n!`, avoiding `get-bytevector-all` buffer doubling), read primary `.jirc` files once in `jirc-read-header` (attaching the bytevector in manifest slot 11), and verified the full payload checksum + decoded directly in `jirc-decode-verified-file` (atomically claiming & clearing slot 11 on consume, miss, or `.so` hit; full payload verification still completes before any payload/lazy decode).
  - Reused the pre-compile memoized header in `aot-publish-ir-artifact!` instead of re-reading from disk on Run 1.
  - Added `(get-thread-id)` and an atomic monotonic sequence counter (`jirc-next-tmp-seq!`) to `jirc-write-file!` temp paths.
  - Added 3 regression cases `(v)`–`(x)` to `aot-ir-cache-smoke.sh` (same-length single-bit payload corruption recovery, Run 1/Run 2 call-count invariants, 8-thread concurrent same-path writes).
- **`clj200k`** (Chez 10.4.1 release binary, median of 3 vs `a1b326c84` baseline):
  - `jirc-bv-hash2`: Run 1 **117.65 → 4.38 ms** (1,022 calls, 29.8 MB, **-96.3% / 26.9× faster**); Run 2 **119.00 → 4.34 ms** (1,533 → 1,022 calls, **-96.4% / 27.4× faster**; well below `<= 25 ms` target).
  - Run 2 opens / manifest decodes: `jirc-read-header` **511** (`21.37 ms` incl. full read), `jirc-read-file` **511 → 0**, `jirc-decode-manifest` **1,022 → 511** (`0.47 ms`), `jirc-decode-verified-file` **511** (`73.17 ms`). Run 1 `jirc-read-header`: **1,022 → 511** (`7.54 → 3.23 ms`).
  - Uncached (`JOLT_AOT_CACHE=0`): **3.93 s** (`3893.2 / 3925.8 / 3950.7 ms`, real `4.03 s`, RSS **513 MB**).
  - Run 1 (cold `.jirc`): **4.75 s** (`4753.5 / 4740.3 / 4805.6 ms`, real `4.86 s`, RSS **517 MB**; down from `4.87 s` at `a1b326c84`), **512 files / 29 MB** (`30,104 KB`).
  - Run 2 (warm `.jirc`): **0.49 s** (`500.5 / 490.0 / 463.0 ms`, real `0.59 s`, RSS **384 MB**; down from **0.61 s** at `a1b326c84`, **-19.4%**). Warm `sstats`: **569.0 MB** alloc (-36.0 MB vs `-22`), **103.3 ms** GC.
  - Oracle `(workload.main/run 1 1)`: `965603` exact match (cold == warm); **511/511** `hit-ir` (0 miss, 0 corrupt).
- **`portable200k`** (Chez 10.4.1 release binary, median of 3 vs `a1b326c84` baseline):
  - `jirc-bv-hash2`: Run 1 **126.69 → 4.74 ms** (1,124 calls, 32.6 MB, **-96.3% / 26.7× faster**); Run 2 **125.09 → 5.01 ms** (1,686 → 1,124 calls, **-96.0% / 25.0× faster**; well below `<= 25 ms` target).
  - Run 2 opens / manifest decodes: `jirc-read-header` **562** (`15.75 ms` incl. full read), `jirc-read-file` **562 → 0**, `jirc-decode-manifest` **1,124 → 562** (`0.48 ms`), `jirc-decode-verified-file` **562** (`76.82 ms`). Run 1 `jirc-read-header`: **1,124 → 562** (`25.84 → 3.44 ms`).
  - Uncached (`JOLT_AOT_CACHE=0`): **4.34 s** (`4344.8 / 4355.7 / 4315.2 ms`, real `4.45 s`, RSS **527 MB**).
  - Run 1 (cold `.jirc`): **5.23 s** (`5239.8 / 5227.9 / 5171.5 ms`, real `5.33 s`, RSS **533 MB**; down from `5.34 s` at `a1b326c84`), **563 files / 32 MB** (`33,016 KB`).
  - Run 2 (warm `.jirc`): **0.51 s** (`511.9 / 509.2 / 506.5 ms`, real `0.61 s`, RSS **379 MB**; down from **0.64 s** at `a1b326c84`, **-20.6%** — faster than `light-cljs` `0.55 s`). Warm `sstats`: **621.8 MB** alloc (-39.5 MB vs `-22`), **116.4 ms** GC.
  - Oracle `(workload.main/run 1 1)`: `172778` exact match (cold == warm); **562/562** `hit-ir` (0 miss, 0 corrupt).
- Verified with `make -C jolt -j1 aotircachesmoke tier0seam unit smoke portcheck adaptercheck gambitcheck attributioncheck`: `aotircachesmoke` 24/24, `tier0seam` 100/100 (+ CLI 11/11), `unit` 3151/3151, `smoke` 346/346, `portcheck` PASS, `adaptercheck` 167/167 PASS, `gambitcheck` 0 failures, `attributioncheck` PASS.

### `com-e9680260-28`: Stop pinning full `.jirc` bytevectors for deps that never load (2026-12-11, commit `94bdb28e7`)
- Scoped full-file `.jirc` reads (`jirc-manifest-bv`, slot 11 of `aot-jirc-hdr-memo`) in `jolt/host/chez/loader.ss` via thread/fiber-local `aot-jirc-bv-scope` (tagged by `ldr-load-ctx`) and `aot-jirc-load-target`:
  - `aot-jirc-header*` passes `read-full? = #t` only during `aot-load-or-compile`'s cache-lookup phase for `aot-jirc-load-target` itself or an unloaded dependency (`(not (ns-dedup-loaded? name))`).
  - Already-loaded dependencies and non-load probes (`prev-hdr0` in `aot-compile-and-cache`, `aot-readers-digest`, `aot-publish-ir-artifact!`, `aot-write-sidecars!`, `aot-assumptions-hold?`) read header-only (`read-full? = #f`).
  - Any unconsumed slot-11 bytevectors in the scope (stale deps, misses, exceptions) are cleared on exit of the outermost `aot-load-or-compile` (skipping fiber park unwinds via `jolt-park-unwinding?`); embedded-fasl and cache-bypass branches also clear any cached slot-11 bytevector.
  - Added smoke case `(z)` in `jolt/test/chez/aot-ir-cache-smoke.sh` (verifying `memo=3 pinned=0 full=1 only=2 file=0` after `:reload` of a macro dep + requiring a dependent, while preserving case `(w)` `hdr=3 file=0 man=3 ver=3`).
- **Pinning reproduction (`clj200k`, `JOLT_AOT_NARROW=0`, load `workload.main` → `:reload` → require dependent `extra.top`)**:
  - Before (`765d76141`): **511** pinned entries / **29.76 MB** (`29,761,801` bytes) permanently retained in `aot-jirc-hdr-memo`.
  - After (`94bdb28e7`): **0** pinned entries / **0 bytes** retained (`only=511` header-only reads, `full=1` for `extra.top`).
- **`clj200k`** (Chez 10.4.1 release binary, median of 3):
  - Uncached (`JOLT_AOT_CACHE=0`): **3.93 s** (`3922.2 / 3975.6 / 3928.3 ms`, real `4.04 s`, RSS **513 MB**).
  - Run 1 (cold `.jirc`, incl. oracle): **4.77 s** (`4770.7 ms`, RSS **551 MB**), **512 files / 29 MB**.
  - Run 2 (warm `.jirc`, median of 3): **0.47 s** (`470.5 / 495.0 / 473.1 ms`, real `0.57 s`, RSS **384 MB**; vs `0.49 s` at `559fca0bc`).
  - Oracle `(workload.main/run 1 1)`: `965603` exact match (cold == warm); **511/511** `hit-ir` (0 miss, 0 corrupt).
- **`portable200k`** (Chez 10.4.1 release binary, median of 3):
  - Uncached (`JOLT_AOT_CACHE=0`): **4.32 s** (`4380.5 / 4317.6 / 4306.1 ms`, real `4.42 s`, RSS **533 MB**).
  - Run 1 (cold `.jirc`, incl. oracle): **5.23 s** (`5225.5 ms`, RSS **551 MB**), **563 files / 32 MB**.
  - Run 2 (warm `.jirc`, median of 3): **0.51 s** (`533.4 / 504.8 / 507.9 ms`, real `0.61 s`, RSS **381 MB**; vs `0.51 s` at `559fca0bc`).
  - Oracle `(workload.main/run 1 1)`: `172778` exact match (cold == warm); **562/562** `hit-ir` (0 miss, 0 corrupt).
- Verified at rebased head `94bdb28e7` with `make -C jolt -j1 aotircachesmoke portcheck lockcheck tier0seam unit attributioncheck`: `aotircachesmoke` 26/26, `portcheck` PASS, `lockcheck` PASS (0 allowlisted), `tier0seam` 100/100 (+ CLI 11/11), `unit` 3151/3151, `attributioncheck` PASS.

### `com-e9680260-30`: Fix Gambit unbound fixnum ops (`fxlogior`, `fxlogtest`, `fxdiv`) in `host/chez/reader.ss` (2026-12-11, commit `7bfed69c5`)
- Replaced the three Chez-only fixnum primitives introduced by `d98dc6b05` in `jolt/host/chez/reader.ss` (no scheme-adapter edits required) with portable R6RS/Gambit equivalents already bound in both Chez and `jolt/host/gambit/prelude-shims.ss`:
  - `fxlogior` → `fxior` (5 boot-time sites in `rdr-char-flags`).
  - `fxdiv` → `fxquotient` (2 boot-time sites in `rdr-max-fx-digits`; both operands non-negative fixnums).
  - `(fxlogtest a b)` → `(not (fxzero? (fxand a b)))` (and `(fxzero? (fxand fl 128))` for negated checks; 10 sites). Chez type inference keeps `(bytevector-u8-ref ...)` as a proven fixnum at `(optimize-level 2)`, emitting zero extra type checks.
- **Head-to-head `jolt-read-stable` (Chez 10.4.1 release binaries, interleaved 3× vs unmodified `ef9584493`)**:
  - **`clj200k`**:
    - Standalone `jolt-read-stable` over all 537 files (13,796 forms, 3 interleaved procs × median of 3 passes after 1 warmup): **110.49 ms** (`134.33 / 108.22 / 110.49`) → **108.52 ms** (`109.06 / 108.36 / 108.52`, **-1.8%**, well within ±2%), alloc **83.65 MB** identical.
    - In-`require` `jolt-read-stable` (`JOLT_AOT_CACHE=0`, 14,157 calls, excl-GC median of 3): **200.10 ms** (`200.10 / 208.55 / 188.54`) → **193.76 ms** (`226.40 / 190.27 / 193.76`, **-3.2%**).
    - End-to-end (`CACHE=0` / Run 1 / Run 2 warm, under background load): **4.60 s** (`4600.6 / 4626.0 / 4603.5 ms`, RSS **513 MB**) / **5.47 s** (RSS **553 MB**, 512 files / 29 MB) / **0.53 s** (`527.7 / 533.3 / 513.4 ms`, RSS **485 MB** incl. oracle); oracle `965603` exact match.
  - **`portable200k`**:
    - Standalone `jolt-read-stable` over all 590 files (15,455 forms, 3 interleaved procs × median of 3 passes after 1 warmup): **127.24 ms** (`128.76 / 127.24 / 125.67`) → **126.34 ms** (`126.34 / 126.78 / 123.81`, **-0.7%**, well within ±2%), alloc **91.35 MB** identical.
    - In-`require` `jolt-read-stable` (`JOLT_AOT_CACHE=0`, 15,854 calls, wall median of 3): **241.32 ms** (`241.32 / 228.16 / 249.51`) → **224.86 ms** (`224.86 / 238.72 / 224.43`, **-6.8%**).
    - End-to-end (`CACHE=0` / Run 1 / Run 2 warm, under background load): **5.19 s** (`4856.8 / 5198.6 / 5189.7 ms`, RSS **533 MB**) / **6.21 s** (RSS **552 MB**, 563 files / 32 MB) / **0.64 s** (`632.2 / 653.2 / 637.0 ms`, RSS **480 MB** incl. oracle); oracle `172778` exact match.
- Verified after final rebase onto `perf/compiler-analysis` (`6298e592b`) with all seven `gambit*` gates (`gambitkernel`, `gambitvars`, `gambitstatics`, `gambitboot`, `gambiteval`, `gambitprofile`, `gambitunbound`), `gambitcheck`, `gambitseedcheck`, `portcheck`, `readscaling`, `utf8decode`, `unit`, `tier0`, `smoke`, and `attributioncheck` (all PASS).




