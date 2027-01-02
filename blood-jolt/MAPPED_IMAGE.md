# Experimental JIMG v2 Memory-Mapped Core Image Boot (`#20b`)

This report documents the CLI integration (`JOLT_MAPPED_IMAGE=FILE`), empirical single-process and multi-process measurements, and architectural recommendation for Blood Jolt's experimental **JIMG v2** memory-mapped core boot image (`jolt.vm.mapped_image`, Epic #11 Issues `#20a` and `#20b`).

---

## 1. Implementation Summary

- **Opt-in environment variable:** `JOLT_MAPPED_IMAGE=FILE` (documented in `jolt --help`). When unset or empty, Blood Jolt retains existing **JIMG v1** (`JOLT_CORE_IMAGE=1`) and fresh-boot (`JOLT_CORE_IMAGE=0`) behavior unchanged.
- **Boot & lifetime path (`blood-jolt/src/jolt_cli.blood`):**
  - On warm hit, `boot_vm` validates the container via `MappedImageHandle.open(path, fp)` (using `std.sys.Fs.open` + `std.sys.Fs.mmap_ro_fd` + linear `std.ReadMap`), reconstructs an owned `Vm` via `MappedImageHandle.thaw_builtin(h, host_lookup)`, rehydrates `RuntimeHost` via `rehydrate_runtime_host`, and **explicitly closes** `MappedImageHandle.close(move h)` on every exit path before returning.
  - No fake owned `Vec<u32>` is ever fabricated over mapped memory; the resulting `Vm` owns its heap, intern tables, and `FnProto.code` buffers cleanly across GC cycles and shutdown.
  - On missing file, stale build fingerprint / schema version mismatch, corruption, truncation, or read-only/unwritable path, `boot_vm` falls back seamlessly to JIMG v1 / fresh boot without failing the user command. When the file was missing or had a stale JIMG v2 fingerprint/schema version, `boot_vm` atomically writes a fresh JIMG v2 image (`write_mapped_image_file`), ignoring write errors cleanly and never clobbering unrelated or corrupted files.
- **Diagnostics (`JOLT_PROFILE_BOOT=1`):** Reports `core_img=mapped_hit|mapped_miss|hit|miss|off` and, on `mapped_hit`, appends `MappedThawStats.format_summary()` (`mapped_total_bytes`, `immutable_section_bytes`, `writable_section_bytes`, `bytecode_section_bytes`, `string_pool_section_bytes`, `copied_code_bytes`, `copied_string_bytes`, `copied_object_count`, `copied_immutable_object_count`, `copied_mutable_object_count`, `copied_proto_count`, `host_call_protos`, `host_rewritten_protos`, `host_rewritten_sites`, `zero_copy_inspected_bytes`).

---

## 2. Measurement Environment & Methodology

| Component | Value |
| --- | --- |
| Base commit / Branch | `bc2e711c7` (`feat/opt-roadmap-epic-11`) -> `feat/mapped-image-boot` |
| OS / Kernel | macOS 15.7.3 (Build `24G419`), `Darwin 24.6.0 RELEASE_ARM64_VMAPPLE arm64` |
| CPU / RAM / VM Page Size | Apple M3 Ultra (Virtual), 24 vCPUs, 32 GiB RAM, **`16,384 B` (16 KiB) OS page size** |
| Blood compiler | `blood 0.0.26 (#26b18274, store vintage #33f2e756)` |
| Measured binary | Release build (`blood build jolt.cli.main --opt 3 --lto thin`), **`13,328,981 B` (12.71 MiB)** |

**Protocol:**

1. **Three modes compared:**
   - **Fresh boot:** `JOLT_CORE_IMAGE=0 JOLT_AOT_CACHE=0` (`JOLT_MAPPED_IMAGE` unset).
   - **JIMG v1 warm thaw:** `JOLT_CORE_IMAGE=1 JOLT_AOT_CACHE=0` (`JOLT_MAPPED_IMAGE` unset, pre-warmed `jolt_core_v1.jimg`).
   - **JIMG v2 mapped boot:** `JOLT_CORE_IMAGE=0 JOLT_AOT_CACHE=0 JOLT_MAPPED_IMAGE=<file>` (pre-warmed `jolt_core_v2.jimg`).
2. **Latency isolation:** All timed runs omit `JOLT_PROFILE_BOOT=1`, execute in interleaved round-robin order across all three modes (with `3` warmups for minimal default JIT, `0` dedicated warmups for `JOLT_NO_JIT=1`, and `1` warmup for `partial`), measure complete end-to-end CLI subprocess execution, and report exact `min`, `median`, `mean`, R-7 linear-interpolated `p95`, and `max`.
3. **Telemetry probe:** `MappedThawStats` and `core_img=` statuses were captured in separate untimed `JOLT_PROFILE_BOOT=1` invocations.
4. **Single-process peak memory:** 10 runs per mode under `/usr/bin/time -l` recording both `maximum resident set size` and macOS `peak memory footprint`.
5. **Simultaneous multi-process memory:** 10 concurrent `jolt` processes per mode launched with `-e '(do (println "ready") (flush) (read-line))'`, synchronized on `"ready"`, held live simultaneously, and measured with:
   - `ps -o pid=,rss=,vsz=` (per-process and summed RSS/VSZ in KiB),
   - `footprint` + `footprint -j` (macOS hardware-page-accurate private dirty vs shared clean physical memory across all 10 PIDs simultaneously), and
   - `vmmap --summary` (representative process writable vs read-only regions).

---

## 3. On-Disk Image Size & JIMG v2 Section Breakdown

| Artifact | Size (bytes) | Size (KiB) | Delta vs JIMG v1 |
| --- | ---: | ---: | ---: |
| JIMG v1 (`jolt_core_v1.jimg`) | `183,594` | `179.29` | baseline |
| JIMG v2 (`jolt_core_v2.jimg`) | `189,856` | `185.41` | `+6,262 B (+3.41%)` |

JIMG v2 overhead (`+6,262 B`) comes from the 96 B fixed header, 432 B section descriptor table (`9 × 48 B`), inter-section 8-byte alignment padding, and page-boundary padding aligning `immutable_region_end = 73,728 B` (`18 × 4,096 B`), plus the 32 B/slot string table index.

### Exact JIMG v2 Container Layout (`immutable_region_end = 73,728 B`)

| # | Section | Region | Align | Offset | Length (B) | % of File | Items |
| ---: | --- | --- | ---: | ---: | ---: | ---: | ---: |
| 1 | `SEC_IMM_BYTECODE` | Immutable | 4 | `528` | `27,756` | `14.62%` | `6,939` words |
| 2 | `SEC_IMM_STRING_POOL` | Immutable | 8 | `28,288` | `2,810` | `1.48%` | `60` slots |
| 3 | `SEC_IMM_CONST_DATA` | Immutable | 8 | `31,104` | `17,862` | `9.41%` | `389` objs |
| 4 | `SEC_IMM_PROTO_META` | Immutable | 8 | `48,968` | `23,516` | `12.39%` | `246` protos |
| | **Immutable sections subtotal** | **Immutable** | | | **`71,944`** | **`37.89%`** | *(padded to `73,728 B`)* |
| 5 | `SEC_WR_HOST_FNS` | Writable | 8 | `73,728` | `21,961` | `11.57%` | `761` entries |
| 6 | `SEC_WR_INTERN_TABLES` | Writable | 8 | `95,696` | `1,606` | `0.85%` | `130` entries |
| 7 | `SEC_WR_MUTABLE_OBJS` | Writable | 8 | `97,304` | `578` | `0.30%` | `14` objs |
| 8 | `SEC_WR_PROTOCOLS_TYPES` | Writable | 8 | `97,888` | `2,782` | `1.47%` | `32` entries |
| 9 | `SEC_WR_VARS_NS` | Writable | 8 | `100,672` | `89,179` | `46.97%` | `966` vars/ns |
| | **Writable sections subtotal** | **Writable** | | | **`116,106`** | **`61.15%`** | |
| | Header + Section Table + Padding | Overhead | | | `1,806` | `0.95%` | |
| | **Total File** | | | | **`189,856`** | **`100.00%`** | |

### Exact `MappedThawStats` Breakdown (`JOLT_PROFILE_BOOT=1`, `core_img=mapped_hit`)

| Stat Field | Measured Value | Notes |
| --- | ---: | --- |
| `mapped_total_bytes` | `189,856` B (`185.4 KiB`) | Total `ReadMap` length |
| `zero_copy_inspected_bytes` | `189,856` B (`185.4 KiB`) | Validated directly from `ReadMap.view_of()` |
| `immutable_section_bytes` | `71,944` B (`70.3 KiB`) | `37.9%` of file |
| `writable_section_bytes` | `116,106` B (`113.4 KiB`) | `61.2%` of file (`1.61×` immutable sections) |
| `bytecode_section_bytes` | `27,756` B (`27.1 KiB`) | Raw `u32` words across `246` core `FnProto`s |
| `copied_code_bytes` | `27,756` B (`27.1 KiB`) | `100%` of bytecode copied into owned `Vec<u32>` |
| `string_pool_section_bytes` | `2,810` B (`2.7 KiB`) | 16 B hdr + 60 × 32 B slot table (`1,936 B`) + UTF-8 blob |
| `copied_string_bytes` | `874` B (`0.85 KiB`) | Actual UTF-8 string bytes copied into `StringPool` |
| `copied_object_count` | `422` | `389` immutable + `33` mutable/protocol/mm |
| `copied_proto_count` | `246` | Core runtime `FnProto` count |
| `host_call_protos` | `125` | `50.8%` of protos contain `OP_CALL_HOST` sites |
| `host_rewritten_protos` / `host_rewritten_sites` | `0` / `0` | Exact ID match on same binary build |

---

## 4. End-to-End CLI Subprocess Latency Comparison

| Workload & Mode | Runs (`n`) | Min (ms) | Median (ms) | Mean (ms) | p95 (ms) | Max (ms) | Median vs Fresh | Median vs JIMG v1 |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| **Minimal `-e '(+ 20 22)'` (default JIT)** | | | | | | | | |
| Fresh (`JOLT_CORE_IMAGE=0`) | 25 | `4.402` | **`4.665`** | `4.701` | `5.057` | `5.131` | baseline | `-0.258 ms (-5.2%)` |
| JIMG v1 warm (`JOLT_CORE_IMAGE=1`) | 25 | `4.702` | **`4.923`** | `4.964` | `5.196` | `5.221` | `+0.258 ms (+5.5%)` | baseline |
| JIMG v2 warm (`JOLT_MAPPED_IMAGE`) | 25 | `4.885` | **`5.189`** | `5.220` | `5.437` | `5.498` | `+0.524 ms (+11.2%)` | `+0.266 ms (+5.4%)` |
| **Minimal `-e '(+ 20 22)'` (`JOLT_NO_JIT=1`)** | | | | | | | | |
| Fresh (`JOLT_CORE_IMAGE=0`) | 25 | `4.286` | **`4.557`** | `4.544` | `4.751` | `4.937` | baseline | `-0.259 ms (-5.4%)` |
| JIMG v1 warm (`JOLT_CORE_IMAGE=1`) | 25 | `4.575` | **`4.816`** | `4.782` | `4.960` | `5.107` | `+0.259 ms (+5.7%)` | baseline |
| JIMG v2 warm (`JOLT_MAPPED_IMAGE`) | 25 | `4.774` | **`5.056`** | `5.157` | `5.414` | `6.470` | `+0.499 ms (+11.0%)` | `+0.240 ms (+5.0%)` |
| **`partial` CLI (`-m partial.main basic 42`, `JOLT_AOT_CACHE=0`)** | | | | | | | | |
| Fresh (`JOLT_CORE_IMAGE=0`) | 15 | `5.405` | **`6.486`** | `6.640` | `8.165` | `9.158` | baseline | `-0.462 ms (-6.6%)` |
| JIMG v1 warm (`JOLT_CORE_IMAGE=1`) | 15 | `5.562` | **`6.948`** | `6.952` | `8.216` | `8.466` | `+0.462 ms (+7.1%)` | baseline |
| JIMG v2 warm (`JOLT_MAPPED_IMAGE`) | 15 | `5.778` | **`7.343`** | `7.448` | `9.034` | `9.274` | `+0.857 ms (+13.2%)` | `+0.395 ms (+5.7%)` |

**Why JIMG v2 is `+0.24–0.27 ms` slower than JIMG v1 (and both are slower than fresh boot on M3 Ultra):**

1. **Double full-file FNV-1a verification + eager UTF-8 scan:** `MappedImageHandle.open` verifies all 9 per-section checksums **and** the full-container checksum over `[96..189,856]` (scanning `~378 KiB` with byte-wise FNV-1a), plus eager UTF-8 validation of the string pool, followed by partitioned heap decoding and full `verify_thawed_proto_in_vm` across all 246 protos.
2. **Host metadata setup overhead:** Both JIMG v1 and JIMG v2 construct a scratch `Vm`, run `register_core_host_fns`, sort 761 host names to compute `compute_core_fingerprint`, and build `host_lookup` before opening the image.
3. **Fast native fresh boot:** With `--opt 3 --lto thin`, `install_core_runtime` + `ensure_compiler_runtime` executes natively in `< 1 ms` for the compact core image (246 protos, 422 objects, 966 vars), so deserializing + hashing + verifying 184–190 KiB of disk image does not beat native initialization on this CPU.

---

## 5. Single-Process Peak RSS & Footprint (`/usr/bin/time -l`, `n = 10`)

| Mode | Max RSS Median | Max RSS `[min, p95, max]` | Peak Memory Footprint Median | Peak Footprint `[min, p95]` |
| --- | ---: | --- | ---: | --- |
| Fresh (`JOLT_CORE_IMAGE=0`) | **`7,072.0 KiB` (`6.91 MiB`)** | `[7,056.0, 7,072.0, 7,072.0]` KiB | **`2,657.0 KiB` (`2.59 MiB`)** | `[2,640.9, 2,674.7]` KiB |
| JIMG v1 warm (`JOLT_CORE_IMAGE=1`) | **`6,448.0 KiB` (`6.30 MiB`)** | `[6,448.0, 6,448.0, 6,448.0]` KiB | **`2,721.0 KiB` (`2.66 MiB`)** | `[2,704.9, 2,753.1]` KiB |
| JIMG v2 warm (`JOLT_MAPPED_IMAGE`) | **`6,416.0 KiB` (`6.27 MiB`)** | `[6,400.0, 6,416.0, 6,416.0]` KiB | **`2,544.9 KiB` (`2.49 MiB`)** | `[2,528.9, 2,561.0]` KiB |

- **Why Fresh has `+624–656 KiB` higher Max RSS than JIMG v1/v2:** Fresh boot pages in ~`656 KiB` of additional **clean shared `__TEXT`** pages from the binary (`install_core_runtime` installer code) that neither JIMG v1 nor JIMG v2 executes.
- **Why JIMG v2 has `-176 KiB` (`-6.5%`) lower Peak Memory Footprint than JIMG v1:** One plausible hypothesis is that JIMG v1 reads the `179.29 KiB` (`183,594 B`) file via `std.sys.Fs.read` into a private dirty heap `Vec<u8>`, whereas JIMG v2 validates directly from a read-only `mmap` (`std.ReadMap`) and unmaps it immediately after thaw; codec and allocation-pattern differences between the two paths may also contribute.

---

## 6. Simultaneous Multi-Process Memory (10 Concurrent Waiting Processes)

Measured with 10 simultaneous `jolt` processes per mode blocked in `(do (println "ready") (flush) (read-line))`.

| Metric (10 simultaneous waiting processes) | Fresh (`JOLT_CORE_IMAGE=0`) | JIMG v1 warm (`JOLT_CORE_IMAGE=1`) | JIMG v2 warm (`JOLT_MAPPED_IMAGE`) | JIMG v2 vs v1 | JIMG v2 vs Fresh |
| --- | ---: | ---: | ---: | ---: | ---: |
| **`footprint` aggregate private dirty (`10×` sum)** | `25,801.5 KiB` (`25.20 MiB`) | `26,697.9 KiB` (`26.07 MiB`) | **`24,697.6 KiB` (`24.12 MiB`)** | **`-2,000.3 KiB (-7.5%)`** | **`-1,103.9 KiB (-4.3%)`** |
| `footprint` per-process private dirty median `[min, max]` | `2,576.9 KiB` `[2,560.9, 2,593.0]` | `2,673.0 KiB` `[2,656.9, 2,705.1]` | **`2,464.9 KiB`** `[2,464.9, 2,481.0]` | `-208.1 KiB/proc` | `-112.0 KiB/proc` |
| `footprint` shared dirty (`1×`, excluded from private sum) | `32.0 KiB` (`0.03 MiB`) | `32.0 KiB` (`0.03 MiB`) | `32.0 KiB` (`0.03 MiB`) | `0.0 KiB` | `0.0 KiB` |
| `footprint` shared clean `__TEXT` + `__LINKEDIT` (`1×`) | `4,384.0 KiB` (`4.28 MiB`) | `3,728.0 KiB` (`3.64 MiB`) | `3,856.0 KiB` (`3.77 MiB`) | `+128.0 KiB` | `-528.0 KiB` |
| **Deduplicated 10-process physical RAM (`private dirty + 1× shared dirty + 1× shared clean`)** | `29.51 MiB` | `29.74 MiB` | **`27.92 MiB`** | **`-1.83 MiB (-6.1%)`** | **`-1.59 MiB (-5.4%)`** |
| `footprint` per-process `MALLOC_MEDIUM` dirty median | `496.0 KiB` | `544.0 KiB` | **`352.0 KiB`** | **`-192.0 KiB/proc`** | `-144.0 KiB/proc` |
| `footprint` per-process `MALLOC_SMALL` dirty median | `336.0 KiB` | `416.0 KiB` | `416.0 KiB` | `0.0 KiB` | `+80.0 KiB` |
| `ps -o rss` naive sum (double-counts `__TEXT` 10×) | `71,200 KiB` (`69.53 MiB`) | `65,440 KiB` (`63.91 MiB`) | `64,800 KiB` (`63.28 MiB`) | `-640 KiB (-1.0%)` | `-6,400 KiB (-9.0%)` |
| `ps -o rss` per-process median | `7,120 KiB` | `6,544 KiB` | `6,480 KiB` | `-64 KiB/proc` | `-640 KiB/proc` |
| `ps -o vsz` per-process median | `391.9 GiB` | `391.9 GiB` | `391.9 GiB` | `0` | `0` |
| `vmmap --summary` `Physical footprint` (proc 0) | `2,657 KiB` | `2,721 KiB` | **`2,529 KiB`** | `-192 KiB` | `-128 KiB` |
| `vmmap --summary` `Writable regions` written / resident | `2,017K` / `2,241K` | `2,081K` / `2,305K` | **`1,889K` / `2,113K`** | `-192K` / `-192K` | `-128K` / `-128K` |

**Representative per-process `footprint` dirty breakdown (JIMG v2, `2,464.9 KiB` private dirty + `32 KiB` shared dirty = `2,496.9 KiB` total dirty):**
`MALLOC_SMALL` `416 KB`, `MALLOC_MEDIUM` `352 KB`, `MALLOC metadata` `272 KB`, `page table` `257–273 KB`, `MALLOC_NANO` `256 KB`, `stack` `224 KB`, `untagged (VM_ALLOCATE)` `208 KB` (+ `32 KB` shared), `__DATA` `115 KB`, `MALLOC_TINY` `80 KB`, `__DATA_DIRTY` `78 KB`, `unused dyld shared cache` `78 KB`, `MALLOC_LARGE` `64 KB`, `__TPRO_CONST` `48 KB`, `os_alloc_once` `16 KB`, `__AUTH` `776 B`.

Note that `vmmap` and `footprint` confirm `mapped file` dirty/clean residency is **`0 B`** after boot: `MappedImageHandle.close(move h)` cleanly unmaps the JIMG v2 VMA before user code executes.

---

## 7. Engineering Analysis: Does Copying `FnProto.code` Dominate?

**No — copying `FnProto.code` is negligible compared to both writable VM tables and baseline process dirty memory.**

1. **Image composition is dominated by writable VM tables, not bytecode:**
   - `copied_code_bytes` (`SEC_IMM_BYTECODE`) is **`27,756 B` (`27.1 KiB`, `14.6%` of the image)**.
   - `copied_string_bytes` (actual UTF-8 string payloads) is only **`874 B` (`0.46%` of the image)**.
   - All four immutable sections combined total `71,944 B` (`70.3 KiB`, `37.9%` of the image).
   - Writable VM tables total **`116,106 B` (`113.4 KiB`, `61.2%` of the image)** — `4.18×` larger than `FnProto.code` — dominated by `SEC_WR_VARS_NS` (`89,179 B`, `47.0%` of the entire file) and `SEC_WR_HOST_FNS` (`21,961 B`, `11.6%`).
2. **Against live process physical memory, `FnProto.code` is ~1.1% (`< 2` Apple Silicon pages):**
   - A single idle `jolt` process has **`2,464.9 KiB`** of private dirty physical footprint (`~1,440 KiB` malloc zones + metadata, `~273 KiB` page tables, `~208 KiB` private VM allocations, `~224 KiB` thread stacks, `~336 KiB` `__DATA`/dyld), plus `32 KiB` of shared dirty VM allocations (`2,496.9 KiB` total dirty).
   - `27.1 KiB` of `FnProto.code` represents **`1.10%`** of one process's private dirty footprint and fits in **1.69 hardware pages** on macOS arm64 (`16 KiB` page size).
   - Across 10 concurrent processes, even a hypothetical zero-copy borrowed-code implementation could save at most **`~271 KiB` total (`~1.10%` of `24.12 MiB` private dirty)**, while keeping the `185.41 KiB` file VMA pinned for the lifetime of every process.
3. **Hardware page size mismatch (`4 KiB` vs `16 KiB`):**
   - JIMG v2 aligns `immutable_region_end` to `DEFAULT_PAGE_ALIGNMENT = 4,096 B` (`73,728 B = 4.5 × 16,384 B`). On Apple Silicon macOS (`16 KiB` OS pages), the immutable/writable boundary lands mid-page, meaning true OS-level page protection or sharing on arm64 would also require 16 KiB section alignment (`+12 KiB` padding).
4. **Hypothesis for the `-192 to -208 KiB/proc` (`-7.5%` private dirty) win over JIMG v1:**
   - The `footprint` breakdown shows `MALLOC_MEDIUM` drops from **`544 KiB` (JIMG v1)** to **`352 KiB` (JIMG v2)** — an exact **`-192 KiB`** (`12 × 16 KiB` pages) difference.
   - A leading hypothesis is that this difference stems largely from **avoiding JIMG v1's `179.29 KiB` (`183,594 B`) `std.sys.Fs.read` heap buffer** by decoding directly from a transient `std.ReadMap` (`mmap_ro_fd`) and unmapping it immediately afterwards. Because the two modes also differ in codec and allocation patterns, this attribution has not yet been isolated experimentally.

---

## 8. Recommendation

1. **Do NOT adopt JIMG v2 as the default core image format, and do NOT build a borrowed-code (`FnProto.code`) abstraction for the current core image.**
   - **Borrowed-code cost vs benefit is strongly negative today:** A borrowed-code abstraction would thread linear `ReadMap` lifetime ownership through `Vm`, GC, JIT compilation, shutdown, and multicore `SharedWorld` snapshots, plus copy-on-write fallback for the `125 / 246` core protos containing `OP_CALL_HOST` when host IDs shift — all to chase at most **`27.1 KiB/process` (`1.1%` of dirty RAM)**.
   - **JIMG v2 latency is slightly worse than both JIMG v1 and fresh boot:** `+0.27 ms` (`+5.4%`) slower than JIMG v1 and `+0.52 ms` (`+11.2%`) slower than fresh boot on Apple M3 Ultra, with `+6.3 KiB` (`+3.4%`) larger on-disk image size.
2. **Retain JIMG v1 (`JOLT_CORE_IMAGE`) and fresh-boot fallback as the default, keeping `JOLT_MAPPED_IMAGE=FILE` as a verified opt-in experimental path.**
   - All fallback paths (missing, stale fingerprint, corrupted, truncated, unwritable) are tested and non-fatal, and JIMG v1 / fresh boot behavior is completely unchanged when `JOLT_MAPPED_IMAGE` is unset.
3. **Actionable follow-ups when/if scale changes:**
   - **Potential low-risk experiment for JIMG v1 (future PR):** Test reading `jolt_core_v1.jimg` through a transient `std.sys.Fs.mmap_ro_fd` (`std.ReadMap`) instead of `std.sys.Fs.read` into `Vec<u8>`. If the `MALLOC_MEDIUM` difference above is driven by the `179.29 KiB` read buffer, that change could recover up to **`~192 KiB/process`** with zero file-format change and no double-checksum latency penalty (to be measured directly if attempted).
   - **When to revisit borrowed-code / JIMG v2 mapped execution:** Re-evaluate only if Blood Jolt introduces **multi-megabyte pre-loaded stdlib or application snapshots** (e.g., `5–50 MiB` of frozen namespaces/bytecode/constants shared across many concurrent worker processes), where immutable bytecode and constant pools exceed several megabytes (many OS pages) and host page alignment (`16 KiB` on Apple Silicon, `4 KiB` on x86-64 Linux) is worthwhile.
