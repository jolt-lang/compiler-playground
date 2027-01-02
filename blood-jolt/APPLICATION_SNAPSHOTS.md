# Application Snapshots & PGO Training Workloads

Blood Jolt supports two composable ahead-of-time startup/warmup mechanisms that can be used independently or together:

1. **Application Snapshots (`JAPP` v1, `.japp`)** — freezes clean post-initialization VM heap/namespace/code state (wrapping a checksummed `JIMG` v1 image plus `VmLoadState`, metadata, deterministic restore hooks, and optional native-cache manifest) so subsequent launches skip namespace loading and top-level initialization and execute registered restore hooks to reopen process-local resources.
2. **PGO Training Profiles (`JTR1` v1, `.jtr1`) + Selective Native Precompilation (`JNC1` v3, `.jnc1`)** — records symbolic hot-region execution counters (function calls and natural loop backedges) during a separate representative training run, merges profiles across runs, and precompiles **only** the profile-selected hot regions into the relocatable `JNC1` native cache without leaking training side effects into shipped snapshot state.

---

### Cache and snapshot compatibility

Opcode version 2 records where a deferred map must be built when a
multi-shot continuation captures its frame. This lets every resumption
observe the same object. Namespace caches with opcode version 1 recompile
from source. Regenerate bundles and snapshots built with the older opcode
version.

`JBC1` v22 records which Vars a helper may change. A change to those effects
invalidates dependent bytecode even when the function signature stays
the same. It keeps the inlined vector reductions from v21 and
the guarded keyword lookup hints from v20. Older namespace caches miss
once so Jolt can recompile from source. Rebuild bundles and native caches
that depend on older versions.

An untrained `JAPP` v1 snapshot can carry the same hints in version 2 of
`SEC_LOAD_STATE`. Jolt only emits hints for functions with one fixed arity.
Each hint identifies a function prototype, parameter and keyword in the
embedded VM image. Restore validates all three references.
Generated code still checks the value at runtime. Snapshots without hints
keep the original section encoding. This reader accepts both versions.
Recreate older snapshots to pick up the optimization.

`JNC1` v3 adds `VirtualMap` recovery records. Each record names an allocation
and stores alternating keyword and value operands in source order. The loader
relocates keyword IDs before use. When execution leaves native code, the VM
rebuilds the ordinary array map or hash map once and shares it across aliases
in the frame. The new decoder rejects older native cache versions, so rebuild
native caches when upgrading. The `JTR1` format is unchanged.

## Architecture & Separation of Concerns

```text
  (1) Offline Training Run (isolated OS process; jolt.snapshot/*training-active* = true)
      JOLT_TRAIN_OUT=train.jtr1 jolt run -m myapp.main train
        └─► writes symbolic JTR1 v1 profile (ns/proto/hash/entry_pc/kind/counts; zero heap state)

  (2a) Trained-Code-Only Build (no snapshot)
      jolt compile --compile-only --training train.jtr1 --native-cache ./ncache -m myapp.main
        └─► matches JTR1 hot regions to live protos; writes JNC1 .jnc1 files ONLY for hot regions

  (2b) Clean Application Snapshot Build (optional --training + --native-cache)
      jolt snapshot -o app.japp [--training train.jtr1 --native-cache ./ncache] \
                    [--restore-hook myapp.main/reopen!] -m myapp.main
        ├─► boots fresh VM, executes top-level init effects cleanly (does NOT invoke -main)
        ├─► runs GC + validates saveable state (rejects open streams/sockets/fibers/threads/channels/transients)
        ├─► precompiles ONLY profile-selected hot regions into ./ncache (never runs training workload)
        └─► atomically writes checksummed JAPP v1 snapshot (clean post-init state only)

  (3) Production Launch (4-way composable)
      Plain:              jolt run -m myapp.main [args...]
      Snapshot-only:      JOLT_APP_IMAGE=app.japp jolt run -m myapp.main [args...]
      Trained-code-only:  JOLT_NATIVE_CACHE=./ncache jolt run -m myapp.main [args...]
      Snapshot + trained: JOLT_APP_IMAGE=app.japp JOLT_NATIVE_CACHE=./ncache jolt run -m myapp.main [args...]
```

---

## CLI & Environment Reference

### Create an Application Snapshot (`jolt snapshot`)

```sh
jolt snapshot -o <app.japp> [options] [-m <main-ns> | <script.clj> | --eval <expr>]
```

| Flag | Description |
|---|---|
| `-o, --out FILE` | Required output path for the atomic `JAPP` v1 snapshot file. |
| `-m, --main NS` | Load namespace `NS` and its transitive dependencies, running top-level init forms **without** invoking `-main`. |
| `--include NS` | Preload an additional namespace and its transitive dependencies (repeatable). |
| `--eval, -e EXPR` | Evaluate an initialization expression before freezing. |
| `FILE` | Evaluate an initialization Clojure script file before freezing. |
| `--app-name NAME` | Optional application name recorded in `SEC_META` (defaults to `main-ns` or script path). |
| `--restore-hook NS/VAR` | Register an additional 0-arg restore hook var (repeatable; merged with `jolt.snapshot/*restore-hooks*`). |
| `--training FILE` | Read a `JTR1` v1 training profile (repeatable; merged via `merge_training_profiles`) and precompile selected hot regions into `--native-cache` / `JOLT_NATIVE_CACHE`. |
| `--native-cache DIR` | Target directory for precompiled relocatable `JNC1` native code (falls back to `JOLT_NATIVE_CACHE`). Required when `--training` is passed to `snapshot`. |
| `--max-regions N` | Maximum number of hot regions selected from the merged training profile (default `1024`). |
| `--min-weight N` | Minimum `call_count + backedge_count` weight for training target selection (default `1`). |
| `--stats` | Print snapshot metadata, training summary, and native-cache statistics to `stderr`. |

Standard classpath and bundle options (`--source-paths`, `--deps-file`, `--no-deps`, `-A:alias`, `-Sdeps`, `--bundle`, `--summary`/`--no-summary`) are also supported.

### Launch from an Application Snapshot (`JOLT_APP_IMAGE` / `--app-image`)

```sh
JOLT_APP_IMAGE=app.japp jolt run -m myapp.main [args...]
jolt run --app-image app.japp -m myapp.main [args...]
jolt --app-image app.japp -e '(myapp.main/cold-feature "ok")'
jolt compile --app-image app.japp -m myapp.main [args...]
```

- CLI `--app-image FILE` overrides `JOLT_APP_IMAGE`.
- Thaws the `JAPP` v1 image via `read_app_snapshot_file_io`, validates container checksums/layout **before** version and `build_fingerprint` checks, restores `VmLoadState` (marking pre-snapshot namespaces `.Loaded` so their top-level init forms do **not** re-run), rehydrates `RuntimeHost`, executes all registered restore hooks in canonical `(order, ns_name, var_name)` order with full host I/O access, and executes the requested entrypoint or expression.
- **Cold features** completely absent from any training workload execute normally (and namespaces not frozen in the snapshot can still be loaded on demand).
- **Failure semantics**: missing, truncated, corrupted, tampered, version-mismatched, or stale-fingerprint `.japp` files fail with a clear error message on `stderr` and exit code `1`. Existing files are **never** clobbered, and execution **never** silently falls back to an uninitialized VM.

### Collect a PGO Training Profile (`JOLT_TRAIN_OUT` / `--train-out`)

```sh
JOLT_TRAIN_OUT=train.jtr1 jolt run -m myapp.main train
jolt run --train-out train.jtr1 --train-min-calls 16 --train-min-backedges 64 -m myapp.main train
```

- CLI `--train-out FILE` overrides `JOLT_TRAIN_OUT`.
- Sets `jolt.snapshot/*training-active*` to `true` during the training run as a defense-in-depth guard against freezing a training-tainted VM.
- On exit status `0`, collects hot-region counters (`call_count >= min_calls` or `backedge_count >= min_backedges`, default `16` / `64`) purely from `vm.protos` without mutating VM state, and writes a checksummed `JTR1` v1 profile atomically.

### Trained-Code-Only Build (`jolt compile --training`)

```sh
jolt compile --compile-only --training train.jtr1 --native-cache ./ncache -m myapp.main
JOLT_NATIVE_CACHE=./ncache jolt run -m myapp.main [args...]
```

- Standalone PGO mode without an application snapshot: loads the application, merges all `--training` profiles, matches hot records symbolically (`ns_name`, `proto_bytecode_hash`, `proto_index`, `entry_pc`, `kind`, `arity_idx`) to live protos, and compiles **only** those selected hot regions (plus enclosing fixed arities for natural loops so lazy Tier 2 promotion hits `.jnc1` directly).

---

## Saveable-State Policy & Restore Hooks

### What Can Be Frozen vs. Rejected

`jolt snapshot` runs GC, drains deferred OS fds, and calls `check_snapshot_saveable` before writing any native cache or snapshot bytes:

- **Allowed**: loaded namespaces, compiled bytecode protos, vars, persistent collections (vectors, maps, sets, lists, records, deftypes, strings, numbers, keywords, symbols), atoms, volatiles, realized promises/futures, protocols, multimethods, and closures.
- **Explicitly rejected** (exit code `1`, detailed diagnostics on `stderr`, output file untouched/uncreated):
  - Open I/O handles (`FileInputStream`, `FileOutputStream`, `IoReader`, `IoWriter`, `DirectoryStream`, `ZipFileSystem`, `PipedStream`, `PrintStream`, `Scanner`, deferred OS fds)
  - Active non-terminal fibers, `FiberHandle`s, threads, `ExecutorService`s, active multicore domains
  - Live `core.async` channels, unrealized promises/futures, active timers, held monitors, active STM transactions, pending agent/tap/cleaner/offload queues
  - Live unpersisted transients, continuations, dynamic binding frames, JVM sync primitives, in-progress namespace loads, or truthy `jolt.snapshot/*training-active*`.

### Registering Restore Hooks

Process-local OS resources (log files, output streams, sockets, env-configured handles, process timestamps) should be opened in a 0-arg restore hook rather than at top-level namespace load time:

```clojure
(ns myapp.main)

(def log-stream (atom nil))

(defn reopen-log! []
  (when-let [p (System/getenv "MYAPP_LOG_FILE")]
    (reset! log-stream (java.io.FileOutputStream. p true))))

;; Auto-discovered at `jolt snapshot` freeze time:
(intern (create-ns 'jolt.snapshot) '*restore-hooks*
  [{:ns "myapp.main" :var "reopen-log!" :order 10 :description "reopen log stream"}])
```

`jolt.snapshot/*restore-hooks*` accepts maps (`{:ns ... :var ... :order ... :description ...}` or `{:fn #'ns/var}`), tuple vectors (`[ns var order desc]`), direct vars (`#'ns/var`), or qualified symbols (`'ns/var`). Additional hooks can be passed on the CLI via `--restore-hook NS/VAR`. All hooks are deduplicated and sorted canonically by `(order, ns_name, var_name)` before serialization and execution. If any hook throws during thaw, `read_app_snapshot_file_io` cleans up any fds opened by earlier hooks and fails cleanly with exit code `1`.

---

## 4-Way Benchmark Matrix

### Environment & Methodology

- **Binary**: `./target/blood-jolt/jolt` (`jolt 0.9.0-blood`, built with `make bloodbuild`: `blood build jolt.cli.main --opt 3 --lto thin`).
- **Host**: `Darwin 24.6.0 arm64` (`Apple M3 Ultra (Virtual)`).
- **Process isolation**: Every measurement spawns a **fresh OS process** wrapped with `/usr/bin/time -l` (reporting `maximum resident set size` and `peak memory footprint`).
- **Trials**: 11 interleaved fresh-process trials per cell (medians reported); build steps are medians of 3 clean builds. `JOLT_CACHE_DIR` (core boot image `jolt_core_v1.jimg` + `JBC1` namespace cache) is warmed before timing so Modes 1 & 3 represent the realistic warm-`JBC1` baseline rather than cold source compilation.
- **Workload (`snapbench`)**: 12 Clojure namespaces (`config`, `tables`, `rules`, `hot-math`, `hot-poly`, `hot-array`, `cold-a..e`, `main`) with:
  - **Top-level init**: builds a 2,048-entry keyword config registry, a 16,384-element square table, an 8,192-entry lookup map, an 8,192-entry bucket index, and a verified rule checksum (~15 ms of namespace initialization + ~53.8K transient allocations).
  - **Hot numeric kernels**: 12 numeric functions/loops across `hot-math`, `hot-poly`, and `hot-array` (integer, floating-point polynomial, recursive `fib`, and `double-array` loops).
  - **Cold numeric kernels**: 30 Tier-2-eligible numeric functions across `cold-a..e` completely absent from the training workload.
  - **Restore hook**: `snapbench.main/on-restore!` records process start timestamp and appends to a process-local log file when `SNAPBENCH_LOG` is set.
  - **Training taint guard**: `train` resets `(def training-taint (atom :clean))` to `:tainted-by-training`; every launch mode asserts `@training-taint == :clean` and identical numeric & cold-feature checksums.

### 1. Build Cost & Artifact Sizes

| Build Step | Median Wall (ms) | Opt Compile (ms) | Peak RSS (MiB) | Artifacts Produced | Artifact Size |
|---|---:|---:|---:|---|---:|
| Training run (`JOLT_TRAIN_OUT=train.jtr1`) | 35.97 | 0.00 | 31.53 | `train.jtr1` (11 hot records) | **2,132 B** (2.1 KiB) |
| Mode 2: Snapshot-only (`jolt snapshot -o app.japp`) | 30.16 | 0.00 | 28.69 | `app_only.japp` | **1,129,961 B** (1.08 MiB) |
| Mode 3: Trained-code-only (`jolt compile --compile-only --training`) | 29.27 | **2.25** | 30.59 | **16** `.jnc1` files (17 regions) | **52,812 B** (51.6 KiB) |
| Mode 4: Snapshot + trained (`jolt snapshot --training --native-cache`) | 35.54 | **2.06** | 30.14 | `app_pgo.japp` + **16** `.jnc1` files | **1,129,961 B** + **52,812 B** |
| *Reference: Eager compile-all (`jolt compile --compile-only`, no `--training`)* | *36.10* | *5.67* | *31.84* | *42 `.jnc1` files (44 regions)* | *150,027 B (146.5 KiB)* |

- **Selective PGO vs. eager compile-all**: `--training` avoids compiling all 30 cold numeric kernels, cutting native compiler time by **60–64%** (`5.67 ms -> 2.06–2.25 ms`, `98 -> 44` SSA lifts) and shrinking the `.jnc1` cache by **64.8%** (`146.5 KiB -> 51.6 KiB`, `42 -> 16` files).
- **Training capture counters**: Lazy Tier 2 promotion is disabled during `--train-out` / `JOLT_TRAIN_OUT` runs (`Opt Compile = 0.00 ms`) so Sparkplug Tier 1 updates VM call and backedge counters accurately throughout training. `SEC_NATIVE_MANIFEST` is omitted (`None`) until real artifact manifest metadata is tracked.

### 2. Startup (`noop` — fresh OS process to `-main` exit)

| Mode | Median Wall (ms) | Min Wall (ms) | `init_ns` (ms) | VM Decoded Bodies | Startup Allocs / Live Objs | Peak RSS (MiB) | Peak Footprint (MiB) |
|---|---:|---:|---:|---:|---:|---:|---:|
| **1. Plain (`jolt run`)** | 24.69 | 24.15 | 15.22 | 191 | 53,762 / 54,247 | 30.34 | 16.92 |
| **2. Snapshot-only (`JOLT_APP_IMAGE`)** | **13.02** (-47.3%) | 12.53 | **0.00** | **0** | **10 / 6,491** | **13.75** (-54.7%) | **8.94** (-47.2%) |
| **3. Trained-code-only (`JOLT_NATIVE_CACHE`)** | 24.85 (+0.6%) | 23.94 | 16.03 | 191 | 53,762 / 54,247 | 30.38 (+0.1%) | 16.95 (+0.2%) |
| **4. Snapshot + trained** | **13.01** (-47.3%) | 12.62 | **0.00** | **0** | **10 / 6,491** | **13.75** (-54.7%) | **8.94** (-47.2%) |

### 3. First Use (`first-use` — fresh OS process running first hot request batch)

| Mode | Median Wall (ms) | Min Wall (ms) | Inner Work (ms) | Peak RSS (MiB) | JNC1 Hits / Writes | `ra` / `emit` (us) | SSA Lifts (`ssa` / `opt` us) |
|---|---:|---:|---:|---:|---:|---:|---:|
| **1. Plain** | 34.51 | 33.34 | 9.18 | 31.69 | 0 / 0 | 219.5 / 108.9 | 34 (288.7 / 587.9) |
| **2. Snapshot-only** | **22.61** (-34.5%) | 22.23 | 9.05 | **15.33** (-51.6%) | 0 / 0 | 208.9 / 101.9 | 34 (297.1 / 590.3) |
| **3. Trained-code-only** | 34.49 (-0.1%) | 33.19 | 9.20 | 31.88 (+0.6%) | **14 / 0** | **0.0 / 0.0** | **16** (147.3 / 273.5) |
| **4. Snapshot + trained** | **22.61** (-34.5%) | **19.89** | 9.08 | **15.53** (-51.0%) | **14 / 0** | **0.0 / 0.0** | **16** (144.1 / 275.0) |

### 4. Steady-State Throughput (`steady` — warmed 5-iteration median batch)

| Mode | Total Wall (ms) | Median Iter (ms) | Throughput (iters/s) | Peak RSS (MiB) | Peak Footprint (MiB) |
|---|---:|---:|---:|---:|---:|
| **1. Plain** | 76.91 | 3.983 | 251.08 | 31.73 | 17.08 |
| **2. Snapshot-only** | **65.13** (-15.3%) | 4.018 | 248.87 | **15.66** (-50.6%) | **9.36** (-45.2%) |
| **3. Trained-code-only** | 76.77 (-0.2%) | 3.982 | 251.10 | 32.03 (+0.9%) | 17.24 (+0.9%) |
| **4. Snapshot + trained** | **64.45** (-16.2%) | 3.999 | 250.05 | **15.81** (-50.2%) | **9.36** (-45.2%) |

### 5. Parity & Isolation Verification

Across all 4 modes in fresh OS processes:
- `first-use` checksum matched identically: `10613556645` (and `@training-taint == :clean`).
- `steady` checksum matched identically: `26514045713` (and `@training-taint == :clean`).
- `cold` feature (invoking `cold-kernel-1`, `cold-kernel-7`, `cold-kernel-13`, `cold-kernel-19`, `cold-kernel-25` + `clojure.string/upper-case`, none of which ran during training) produced identical domain output (`:label "VERIFY", :cold 288690, :rules 8135419, :taint :clean, :init 1`), while restore hooks executed exclusively on snapshot restores (`:restores 1` and `RESTORED\n` logged on Modes 2 & 4; `:restores 0` on Modes 1 & 3).

---

## Separating Snapshot Effects vs. Trained Code Selection

1. **What Application Snapshots deliver (Mode 2 & Mode 4 vs. Mode 1 & Mode 3)**:
   - **Startup & first-use latency**: Eliminates 100% of namespace bytecode decoding (`191 -> 0` bodies) and top-level initialization (`15.2 ms -> 0.0 ms`), cutting `noop` startup by **47.3%** (`24.69 ms -> 13.01 ms`, **1.90x**) and `first-use` wall-clock by **34.5%** (`34.51 ms -> 22.61 ms`, **1.53x**).
   - **Peak memory (RSS & heap)**: Freezing after GC discards all transient initialization allocations (`54,247 -> 6,491` live heap objects, `53,762 -> 10` startup allocs), cutting peak RSS by **50–55%** (`30.3–31.7 MiB -> 13.75–15.81 MiB`) and peak memory footprint by **45–47%**.
   - **Steady-state parity**: Observed median steady-state Tier 2 throughput differences (`248.9–251.1 iters/s`, within ~0.9%) are within measurement noise across all 4 modes.

2. **What Trained Code Selection delivers (Mode 3 & Mode 4 vs. Mode 1, Mode 2, and eager compile-all)**:
   - **Negligible startup overhead**: Because `JOLT_NATIVE_CACHE` restores lazily on promotion, observed median startup latency and RSS differences between Mode 3 and Mode 1 (`24.85 vs 24.69 ms`, `+0.6%`; `30.38 vs 30.34 MiB`, `+0.1%`) and between Mode 4 and Mode 2 (`13.01 vs 13.02 ms`; `13.75 vs 13.75 MiB`) are within measurement noise.
   - **Selective build cost & compact cache**: Compared to eager `jolt compile --compile-only` (without `--training`), PGO selection skips all 30 cold numeric functions—cutting build-time native compile work by **64%** (`5.67 ms -> 2.06 ms`) and disk cache size by **65%** (`146.5 KiB -> 51.6 KiB`).
   - **Zero backend codegen on warm first-use**: Every compiled hot region restores directly from `.jnc1` (`14/14` hits, `writes=0`, `ra=0`, `emit=0`), cutting SSA lifts by **53%** (`34 -> 16`) and SSA+opt time in half (`887 us -> 419 us`).
   - **Observed bottleneck for future work**: On this micro-sized Tier 2 workload (~1.5 ms total compile time across 14 small functions), `JNC1` load+validation (`~0.95 ms`) plus re-screening 16 non-compilable regions (e.g., mixed loop/allocation wrappers that cannot be cached as positive `.jnc1` units today) nearly offsets the `~0.75 ms` saved on RA/emit/opt—so warm `first-use` median wall-clock is currently dominated by snapshot init savings (`-11.9 ms`), with trained code delivering its clearest wall-clock wins on larger/heavier optimization functions or when negative rejection tombstones are persisted alongside positive `.jnc1` entries.
