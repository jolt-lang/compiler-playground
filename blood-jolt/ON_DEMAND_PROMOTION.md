# On-Demand Native Entry Materialization During Tier 2 Promotion (Issue #18)

This document summarizes the ABCL-style on-demand native entry materialization state machine implemented for Epic #11 Issue #18, its bounded model check (`verify`), runtime/integration test coverage, and independent performance & memory measurements comparing `--no-tier2`, lazy Tier 2 compile-on-miss, and lazy Tier 2 warm JNC1 cache hit.

---

## 1. Architecture & State Machine

Blood Jolt keeps cold functions and loops on Tier 0 / Tier 1 Sparkplug with zero `OptEngine` allocation (`OptEngine.disabled()`, `pool: .None`) until call or backedge hotness crosses `tier2_threshold` (default `1024`). When a hot region triggers `DRIVER_EVENT_OPT_PROMOTE`, `jolt.opt.promotion.PromotionManager` drives a single-flight, generation-tracked materialization state machine:

```
                   threshold crossed
      ┌────────────────────────────────────────┐
      ▼                                        │
   ┌──────┐   begin_resolve(owner, ep)    ┌────┴───────────────────────────────┐
   │ Cold ├──────────────────────────────►│ Resolving { owner_fiber, gen, ep } │
   └──▲───┘     (gen := prev_gen + 1)     └──┬─────────────┬────────────────┬──┘
      │                                      │             │                │
      │  invalidate_ready_entry /            │ commit      │ epoch drift    │ fail_resolve
      │  sync_epoch_invalidations            │ (ep match)  │ (ep != start)  │ (ep match)
      │                                      ▼             │ rollback Opt   ▼
      │   ┌───────────────────────────────────┐            │ & reset Cold  ┌──────────────────────────┐
      └───┤ Ready { uidx, entry_pc, kind, gen }│           │               │ Failed { reason, epochs } │
          └───────────────────────────────────┘            │               └───────────┬──────────────┘
      ▲                                                    │                           │
      └────────────────────────────────────────────────────┘                           │
                                                                                       │
                     epoch advances (retryable, gen := prev_gen + 1) ──────────────────┘
```

### Key Guarantees

1. **Single-flight ownership & at-most-once publication per generation (`opt/promotion.blood`)**:
   - `begin_resolve` records `owner_fiber = current_fiber_id(vm)`, allocates a strictly monotonic per-region `gen`, and snapshots `EpochStamp { proto_cache_epoch, var_epoch, proto_epoch }`.
   - **Concurrent first use**: when Fiber B hits promotion for a region currently `Resolving` by Fiber A, `begin_resolve` returns `.InFlightOther` (`PROMOTE_RESULT_DEFERRED_RESOLVING`). `jit/runtime.blood` does **not** settle or disable Tier 2 for the region; it records a short step backoff (`tier2_deferred_until_step`) and executes Fiber B safely on Sparkplug/Tier 0 until Fiber A publishes via `vm.opt_sync_entries` (which clears backoff immediately).
   - **Reentrant loading**: when the owning fiber re-enters promotion for its own `Resolving` region, `begin_resolve` detects `cur_owner == owner_fiber` and returns `.ReentrantSameFiber` (`PROMOTE_RESULT_DEFERRED_RESOLVING`), avoiding deadlock and double-publication while falling back cleanly to Sparkplug/Tier 0.
   - `commit_ready` enforces owner, generation, and `published_gen_of(mgr, key) < expected_gen` so each live entry generation is published at most once.
2. **Epoch-drift detection & batch-atomic zero-leak rollback (`opt/runtime.blood`, `opt/promotion.blood`)**:
   - `try_materialize_one_region_with` enables `OptEngine`'s epoch guard (`epoch_guard_active`) and captures an `OptPublishSnapshot` before invoking `compile_region` / `compile_region_cached`.
   - `finalize_emitted_batch` stages constant-pool allocations and relocations for all units in a region/group, re-verifies VM epochs **before** invoking `CodePool.publish_code_batch`, and aborts with `RegionRejectCode.EpochDrift` if any epoch drifted — leaving `CodePool` bytes, `opt.units`, `const_pool`, `gc_roots`, and `pending_cache_records` untouched.
   - If epochs drift after compile/restore and before `commit_ready`, `rollback_opt_publish` retires and truncates the staged units, rolls back `CodePool` allocations/accounting via `CodePoolCheckpoint`, releases any reserved unit IDs / call slots / constant-pool entries / GC roots, and resets the entry to `.Cold` (preserving monotonic `gen`) while returning `PROMOTE_RESULT_STALE_ABORT`.
   - Corrupt or truncated `.jnc1` artifacts are rejected by `try_restore_cached_unit` / `rollback_restore_txn` as cache misses (`ncache_misses += 1`, zero partial exposure or unit/byte leak) and fall back cleanly to ordinary on-demand compilation. If compilation itself is rejected or `CodePool` budget exhaustion triggers `PublishFailed`, `CodePool.publish_code_batch` and `rollback_opt_publish` unwind all staged units, reservations, and `CodePool` chunks/accounting without leaks, and the entry transitions to `.Failed { reason, epochs }` (retryable once any epoch advances).
3. **Var identity, namespace init order, and loop-header handoff (`jit/runtime.blood`, `opt/promotion.blood`)**:
   - Promotion never mutates Clojure Var objects or root bindings (`identical?` holds on both Vars and function values across cold execution, cache miss, cache hit, invalidation, and failure), nor does it reorder namespace initialization.
   - Natural loop-header entries (`OPT_ENTRY_KIND_LOOP`) coexist with Sparkplug: while `Cold`, `Resolving`, or `Failed`, Sparkplug runs with no `opt_loop_headers` for the proto; upon publication, `apply_opt_sync_entries` updates `opt_loop_headers` and invalidates the old Sparkplug stub so Sparkplug recompiles with `BAIL_OPT_HEADER` -> `OptHeaderHandoff` into Tier 2; upon epoch invalidation, retirement clears `opt_loop_headers` and hands control back cleanly to Sparkplug.

---

## 2. Verification & Bounded Model Checking

### Bounded Model Check (`blood-jolt/src/vm/promotion_spec.blood`)

Using the `verify` test package (`verify.Model`, `verify.Named`, `verify.Temporal`, `verify.Sut`, `verify.spec`, `verify.breaks`):

- **State space (`MAX_GEN = 3`, `MAX_EPOCH = 2`)**: **61** distinct reachable states, **336** explored transitions (deadlock-free, exhaustive).
- **Modeled actions**: `TriggerA`, `TriggerB` (concurrent & reentrant triggers across 2 fibers), `CompleteCacheHit`, `CompleteCompileMiss`, `CompleteFailLoad`, `InvalidateEpoch` (in `Cold`, `Resolving`, `Ready`, `Failed`), `RunFiberA`, `RunFiberB`.
- **Safety invariants checked across all 61 states**:
  - `duplicate_publish_per_gen`: `pub_count_cur_gen <= 1`
  - `partial_or_stale_code_exposure`: `visible_entry == (phase == .Ready)`
  - `stuck_or_ownerless_resolving`: `(phase == .Resolving) == (owner != .None)`
  - `invalid_non_ready_exec_tier`: `phase != .Ready ==> last_tier == .Sparkplug`
  - `non_monotonic_generation`: `published_gen <= gen`
  - `ready_gen_publish_mismatch`: `phase == .Ready ==> published_gen == gen && gen >= 1 && pub_count_cur_gen == 1`
  - `var_identity_mutated`: `var_id_intact == true` (verified against a real `Vm` Var root word on every SUT transition)
- **Temporal liveness**: `LeadsTo { trigger: .IsResolving, response: .NotResolving }` verified under weak fairness of `OwnerComplete` (`CompleteCacheHit | CompleteCompileMiss | CompleteFailLoad`).
- **Negative `verify.breaks` checks (5/5 caught)**:
  1. Dropping `OwnerComplete` fairness -> caught as `.Liveness` (stuck-`Resolving` starvation lasso).
  2. `ExposePartialWhileResolving` -> caught as `.ConformDrift`.
  3. `PublishStaleAfterEpochDrift` -> caught as `.ConformDrift`.
  4. `DoublePublishSameGen` -> caught as `.ConformDrift`.
  5. `MutateVarIdentity` -> caught as `.ConformDrift`.

### Runtime & Integration Tests (`blood-jolt/src/opt/promotion_tests.blood`)

12 targeted runtime/integration tests covering disabled zero-allocation, full ABCL state machine + monotonic `gen` (including canonical loop-header claiming without overwriting unrelated `Resolving` entries), core proto exclusion & unsupported host, telemetry formatting, cold-path non-materialization below threshold, JNC1 cache miss vs warm hit (`opt_ssa_lifts == 0`, shifted `proto_id`s), concurrent multi-fiber first use (`jit_run_scheduler_with_opt_ex` with empty pre-publication snapshots proving `vm.opt_sync_entries` drains published entries), reentrant same-fiber resolution, mid-promotion `var_epoch` & `protocol_epoch` invalidation with full `CodePool.stats()` rollback (across fresh pools, live-unit pools, and post-JNC1-restore drift), corrupt `.jnc1` cache-miss fallback & `CodePool` budget exhaustion (`PublishFailed`) with zero unit, reservation (`next_unit_id`, `next_call_slot`, `sig_call_slot`, `proto_call_slot`), or `CodePool` leaks, namespace initialization order + `identical?` Var identity, and Sparkplug fallback + natural loop-header OSR handoff across `Cold -> Resolving -> Ready -> Invalidated -> Re-promoted -> Failed`.

---

## 3. Measurement Environment & Methodology

| Component | Value |
| --- | --- |
| Base commit / Branch | `84402ea55` (`feat/opt-roadmap-epic-11`) -> `feat/on-demand-native-entry` |
| OS / Kernel | macOS 15.7.3 (Build `24G419`), `Darwin 24.6.0 RELEASE_ARM64_VMAPPLE arm64` |
| CPU / RAM / Page Size | Apple M3 Ultra (Virtual), 24 vCPUs, 32 GiB RAM, 16,384 B OS page size |
| Blood compiler | `blood 0.0.26 (#26b18274, store vintage #33f2e756)` |
| Measured binary | `./target/blood-jolt/jolt` (`jolt 0.9.0-blood`, `--opt 3 --lto thin`, `14,089,297 B`) |

**Protocol:**

1. **Modes compared**:
   - `--no-tier2`: Sparkplug Tier 1 baseline (`PromotionManager.disabled()`, zero Tier 2).
   - **Lazy Tier 2 miss (no cache)**: `--tier2` without `--native-cache`.
   - **Lazy Tier 2 miss + JNC1 write**: `--tier2 --native-cache <fresh-empty-dir>` (per-iteration fresh directory).
   - **Lazy Tier 2 warm JNC1 hit**: `--tier2 --native-cache <pre-warmed-dir>`.
2. **Sampling & isolation**: Timed runs omit `--stats` and `JOLT_PROFILE_BOOT=1`, share a pre-warmed `JOLT_CACHE_DIR` (`JOLT_AOT_CACHE=1`), execute in interleaved round-robin order across modes, and verify exact checksum agreement across every run. Telemetry (`--stats`) is collected in dedicated untimed probes.
3. **Peak memory**: Measured with `/usr/bin/time -l` (`n = 10` per mode) recording both `maximum resident set size` (KiB / MiB) and macOS `peak memory footprint` (KiB / MiB).

---

## 4. Measurement Results

### 4.1 Startup Latency (Interleaved Fresh Processes)

| Workload & Mode | Runs (`n`) | Min (ms) | Median (ms) | Mean (ms) | p95 (ms) | Max (ms) | Delta vs `--no-tier2` |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| **Minimal CLI `-e '(+ 20 22)'`** | | | | | | | |
| `--no-tier2` | 20 | `5.315` | **`5.866`** | `5.841` | `6.379` | `6.387` | baseline |
| `--tier2` (lazy miss) | 20 | `5.069` | **`5.697`** | `5.788` | `6.635` | `6.990` | `-0.169 ms (-2.9%)` |
| `--tier2 --native-cache <warm>` | 20 | `5.137` | **`5.804`** | `5.863` | `6.630` | `6.696` | `-0.062 ms (-1.1%)` |
| **Multi-ns `partial` CLI (`-m partial.main basic 42`)** | | | | | | | |
| `--no-tier2` | 15 | `6.988` | **`7.514`** | `7.506` | `8.236` | `8.241` | baseline |
| `--tier2` (lazy miss) | 15 | `7.050` | **`7.576`** | `7.637` | `8.166` | `8.198` | `+0.062 ms (+0.8%)` |
| `--tier2 --native-cache <warm>` | 15 | `7.202` | **`7.780`** | `7.780` | `8.434` | `8.498` | `+0.266 ms (+3.5%)` |

Minimal `--stats` telemetry confirms zero Tier 2 work on cold startup:
`opt_lazy_inited=0 opt_engine_init_ns=0 promote_attempts=0 promote_compiled=0 regions=0 code=0B`.

### 4.2 First Promoted Call & Isolated Materialization Latency

#### A. Isolated Single-Function Promotion (`poly-step 50000` on call #1024 crossing `tier2_threshold = 1024`, `n = 20`, checksum `41669166950000`)

The probe warms `poly-step` with 1,023 calls of `(poly-step 0)` (where `(< 0 0)` is false, executing zero loop backedges so only `call_count` advances to `1023`), then times call #1024 `(poly-step 50000)` as it crosses `call_count == 1024` right at function entry, followed by a repeated call `(poly-step 50000)` (full inline source in Section 5).

| Mode | First Promoted Call Median | First Call `[min, p95, max]` | Repeated Median | Materialize (`promote_compile_ns`) | `opt_ssa_lifts` | `ncache` (`hits/misses/writes`) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `--no-tier2` (Sparkplug) | **`354.9 µs`** | `[333.0, 383.2, 397.9] µs` | **`337.3 µs`** | `0 µs` | `0` | `0 / 0 / 0` |
| Lazy Tier 2 miss (no cache) | **`253.1 µs`** | `[244.8, 267.0, 271.9] µs` | **`52.9 µs`** (`6.38×`) | — | `1` | `0 / 0 / 0` |
| Lazy Tier 2 miss + JNC1 write | **`496.9 µs`** | `[484.9, 526.5, 533.0] µs` | **`52.9 µs`** (`6.38×`) | `373.0 µs` | `1` | `0 / 1 / 1` (`2,760 B`) |
| **Lazy Tier 2 warm JNC1 hit** | **`169.9 µs`** | `[159.0, 199.8, 226.7] µs` | **`52.9 µs`** (`6.38×`) | **`79.7 µs`** (`4.68×` faster) | **`0`** | **`1 / 0 / 0`** (`2,760 B`) |

On the exact promoting call, a warm JNC1 cache hit cuts first-promoted-call latency by **`2.09×` vs `--no-tier2`**, **`1.49×` vs lazy miss without cache**, and **`2.92×` vs lazy miss + JNC1 write**, with **`mod=0 screen=0 decode=0 ssa=0 verify=0 opt=0 lir=0 ra=0 emit=0 ssa_lifts=0`** (`load_ns=15.3 µs`, `validate_ns=58.8 µs`).

#### B. Multi-Kernel Mixed Workload (`probe.clj`: `sum-sq` + `proto-sum` + `gamma-kern`, `n = 15`, checksum `20862385937`)

| Mode | Call #1 Median (incl. Sparkplug OSR warmup) | Repeated Median (`9` iters) | Process Wall Median | `promote_compile_ns` (`6` regions) | Median Region Materialize | `ncache` (`hits/misses/writes`) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `--no-tier2` | `39.044 ms` | `38.731 ms` | `406.556 ms` | `0 µs` | `0 µs` | `0 / 0 / 0` |
| Lazy Tier 2 miss (no cache) | `45.271 ms` | **`1.668 ms`** (`23.2×`) | **`81.786 ms`** (`4.97×`) | — | — | `0 / 0 / 0` |
| Lazy Tier 2 miss + JNC1 write | `46.396 ms` | **`1.684 ms`** (`23.0×`) | **`82.962 ms`** (`4.90×`) | `2,259.8 µs` | `378.4 µs` | `0 / 9 / 6` (`16,535 B`) |
| **Lazy Tier 2 warm JNC1 hit** | `45.148 ms` | **`1.664 ms`** (`23.3×`) | **`80.948 ms`** (`5.02×`) | **`425.0 µs`** (`5.32×` faster) | **`63.7 µs`** (`5.94×` faster) | **`6 / 3 / 0`** (`16,535 B`) |

*(In `probe.clj`, call #1 enters `gamma-kern` at `entry_pc = 0` before promotion triggers and finishes call #1 on Sparkplug while promoting the 6 hot regions, then calls #2–#10 execute in Tier 2 at `1.664 ms` vs `38.731 ms`. The 3 remaining cache misses on warm run are the 3 rejected/uncompilable wrapper regions that are not written to JNC1.)*

### 4.3 Repeated Execution (`benchmarks/opt-spike` 7 Kernels, `n = 5`)

| Workload | `--no-tier2` (ms) | Lazy Tier 2 miss (ms) | Lazy Tier 2 warm JNC1 hit (ms) | Speedup vs `--no-tier2` | Checksum |
| --- | ---: | ---: | ---: | ---: | --- |
| `sum-squares 500k` | `4.042` | `1.793` | **`1.780`** | `2.27×` | `375084213` |
| `fib 32` | `20.707` | `12.296` | **`12.504`** | `1.66×` | `2178309` |
| `tak 24 16 8` | `6.376` | `4.436` | **`4.445`** | `1.43×` | `9` |
| `protocol dispatch 500k` | `5.868` | `0.348` | **`0.348`** | `16.86×` | `125020750000` |
| `record field 500k` | `3.230` | `0.321` | **`0.349`** | `9.26×` | `21000000` |
| `double-array gamma 64k` | `36.202` | `0.953` | **`0.956`** | `37.86×` | `206052459` |
| `float-array rgb-pow 32k` | `55.759` | `1.378` | **`1.346`** | `41.42×` | `70406087` |
| **Full suite wall median** | **`972.173`** | **`314.354`** | **`315.937`** | **`3.08×`** | all 7 matched |

`kernels` `--stats` materialization breakdown (`14` `.jnc1` files = `53,417 B`):
- Lazy Tier 2 miss + JNC1 write: `promote_compile_ns = 4,762.9 µs`, `promote_median_region_ns = 470.8 µs`, `ncache(hits=0 misses=18 writes=14 bytes=53417)`, `ra=305.3 µs`, `emit=186.3 µs`, `ssa_lifts=19`.
- Lazy Tier 2 warm JNC1 hit: `promote_compile_ns = 1,059.9 µs` (**`4.49×` faster**), `promote_median_region_ns = 71.7 µs` (**`6.57×` faster**), `ncache(hits=13 misses=7 writes=0 bytes=47815)`, `ra=0`, `emit=0`, `exits(ok=105, all bailouts=0)`.

### 4.4 Peak RSS & Memory Footprint (`/usr/bin/time -l`, `n = 10` per Mode)

| Workload | Mode | Max RSS Median | Max RSS `[min, p95, max]` | Peak Footprint Median | RSS Delta vs `--no-tier2` |
| --- | --- | ---: | ---: | ---: | ---: |
| **Minimal `-e '(+ 20 22)'`** | `--no-tier2` | `6,560.0 KiB` (`6.41 MiB`) | `[6,560.0, 6,560.0, 6,560.0]` KiB | `2,752.9 KiB` (`2.69 MiB`) | baseline |
| | `--tier2` (lazy miss) | `6,624.0 KiB` (`6.47 MiB`) | `[6,624.0, 6,624.0, 6,624.0]` KiB | `2,752.9 KiB` (`2.69 MiB`) | `+64 KiB (+1.0%)` |
| | `--tier2 --native-cache <warm>` | `6,640.0 KiB` (`6.48 MiB`) | `[6,640.0, 6,640.0, 6,640.0]` KiB | `2,769.0 KiB` (`2.70 MiB`) | `+80 KiB (+1.2%)` |
| **Mixed `probe.clj`** | `--no-tier2` | `10,248.0 KiB` (`10.01 MiB`) | `[10,208.0, 10,328.8, 10,336.0]` KiB | `4,401.0 KiB` (`4.30 MiB`) | baseline |
| | `--tier2` (lazy miss) | `11,328.0 KiB` (`11.06 MiB`) | `[11,328.0, 11,328.0, 11,328.0]` KiB | `4,545.0 KiB` (`4.44 MiB`) | `+1,080 KiB (+10.5%)` |
| | `--tier2 --native-cache <warm>` | `11,504.0 KiB` (`11.23 MiB`) | `[11,504.0, 11,504.0, 11,504.0]` KiB | `4,553.0 KiB` (`4.45 MiB`) | `+1,256 KiB (+12.3%)` |
| **Full `opt-spike` `kernels`** | `--no-tier2` | `38,896.0 KiB` (`37.98 MiB`) | `[38,784.0, 39,188.8, 39,232.0]` KiB | `28,617.1 KiB` (`27.95 MiB`) | baseline |
| | `--tier2` (lazy miss) | **`22,240.0 KiB` (`21.72 MiB`)** | `[22,240.0, 22,484.8, 22,528.0]` KiB | **`13,857.0 KiB` (`13.53 MiB`)** | **`-16,656 KiB (-42.8%)`** |
| | `--tier2 --native-cache <warm>` | **`22,320.0 KiB` (`21.80 MiB`)** | `[22,320.0, 22,648.0, 22,720.0]` KiB | **`13,825.0 KiB` (`13.50 MiB`)** | **`-16,576 KiB (-42.6%)`** |

- **Cold startup**: Peak memory footprint is identical (`2.69 MiB` vs `2.69–2.70 MiB`) because `OptEngine` and its `CodePool` are never materialized.
- **Hot allocation-heavy workloads (`kernels`)**: On-demand Tier 2 cuts peak RSS by **`-42.8%`** (`37.98 MiB -> 21.72 MiB`) and peak physical footprint by **`-51.7%`** (`27.95 MiB -> 13.50 MiB`) because unboxed Tier 2 numeric & vector/closure kernels avoid millions of boxed heap allocations that Sparkplug produces.

---

## 5. Reproduction Commands

```sh
# 1. Lint, model check, unit/integration suites, and release build
set -o pipefail
make bloodlint
(cd blood-jolt && blood test src/vm/promotion_spec.blood src/opt/promotion_tests.blood --release --timeout 180)
(cd blood-jolt && blood test -k opt_ --release --timeout 180)
(cd blood-jolt && blood test -k jolt_jit_ --release --timeout 180)
make bloodbuild

# 2. opt-spike end-to-end verification & comparison
bb benchmarks/opt-spike/bench.bb --blood ./target/blood-jolt/jolt

# 3. Cold startup & telemetry check (zero OptEngine materialization)
./target/blood-jolt/jolt run --stats --tier2 -e '(+ 20 22)'
/usr/bin/time -l ./target/blood-jolt/jolt run --no-tier2 -e '(+ 20 22)'
/usr/bin/time -l ./target/blood-jolt/jolt run --tier2 -e '(+ 20 22)'

# 4. Isolated single-function promotion probe (`poly-step`, Section 4.2 A)
# Warmup runs 1,023 calls of `(poly-step 0)` (zero loop backedges), so call #1024
# `(poly-step 50000)` crosses `call_count == 1024` right at function entry.
PROBE_DIR=$(mktemp -d /tmp/jolt-promo-probes.XXXXXX)
trap 'rm -rf "$PROBE_DIR"' EXIT
cat <<'EOF' > "$PROBE_DIR/poly_step.clj"
(defn poly-step [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (recur (+ i 1) (+ acc (* i i) (* 3 i) 7))
      acc)))

(dotimes [_ 1023] (poly-step 0))
(let [t0 (System/nanoTime)
      r1 (poly-step 50000)
      t1 (System/nanoTime)
      r2 (poly-step 50000)
      t2 (System/nanoTime)]
  (println (str "POLY|" (- t1 t0) "|" (- t2 t1) "|" r1 "|" (= r1 r2))))
EOF
./target/blood-jolt/jolt run --no-tier2 "$PROBE_DIR/poly_step.clj"
./target/blood-jolt/jolt run --tier2 "$PROBE_DIR/poly_step.clj"
mkdir -p "$PROBE_DIR/nc_poly"
./target/blood-jolt/jolt run --stats --tier2 --native-cache "$PROBE_DIR/nc_poly" "$PROBE_DIR/poly_step.clj"
./target/blood-jolt/jolt run --stats --tier2 --native-cache "$PROBE_DIR/nc_poly" "$PROBE_DIR/poly_step.clj"

# 5. Multi-kernel mixed workload probe (`probe.clj`, Section 4.2 B & 4.4)
cat <<'EOF' > "$PROBE_DIR/probe.clj"
(ns probe)

(def MOD 1000000007)

(defn sum-sq [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (recur (+ i 1) (mod (+ acc (* i i)) MOD))
      acc)))

(defprotocol Valued (pval [this dx]))
(defrecord Point [x y]
  Valued
  (pval [this dx] (+ (:x this) (:y this) dx)))

(def pt (->Point 13 29))

(defn proto-sum [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (recur (+ i 1) (+ acc (pval pt i)))
      acc)))

(defn fill-doubles [^doubles a n]
  (loop [i 0]
    (when (< i n)
      (aset a i (+ 0.1 (* 0.0001 (double i))))
      (recur (+ i 1)))))

(defn gamma-kern [^doubles src ^doubles dst n]
  (loop [i 0 acc 0.0]
    (if (< i n)
      (let [x (aget src i)
            y (Math/sqrt (Math/pow (+ x 0.25) 1.8))]
        (aset dst i y)
        (recur (+ i 1) (+ acc y)))
      acc)))

(let [n-arr 65536
      src (double-array n-arr)
      dst (double-array n-arr)
      _ (fill-doubles src n-arr)
      run-once (fn []
                 (+ (sum-sq 200000)
                    (proto-sum 200000)
                    (long (Math/floor (+ (* (gamma-kern src dst n-arr) 1000.0) 0.5)))))
      times (loop [k 0 out [] chk 0]
              (if (< k 10)
                (let [t0 (System/nanoTime)
                      v (run-once)
                      dt (- (System/nanoTime) t0)]
                  (recur (+ k 1) (conj out dt) v))
                [out chk]))]
  (println (str "PROBE|" (first (first times)) "|" (nth (sort (rest (first times))) 4) "|" (second times))))
EOF
mkdir -p "$PROBE_DIR/nc_probe"
/usr/bin/time -l ./target/blood-jolt/jolt run --no-tier2 "$PROBE_DIR/probe.clj"
/usr/bin/time -l ./target/blood-jolt/jolt run --stats --tier2 --native-cache "$PROBE_DIR/nc_probe" "$PROBE_DIR/probe.clj"
/usr/bin/time -l ./target/blood-jolt/jolt run --stats --tier2 --native-cache "$PROBE_DIR/nc_probe" "$PROBE_DIR/probe.clj"

# 6. Lazy Tier 2 miss vs warm JNC1 cache hit & peak RSS on opt-spike kernels
mkdir -p "$PROBE_DIR/nc_kernels"
(cd benchmarks/opt-spike && /usr/bin/time -l ../../target/blood-jolt/jolt run --no-tier2 -m kernels)
(cd benchmarks/opt-spike && /usr/bin/time -l ../../target/blood-jolt/jolt run --stats --tier2 --native-cache "$PROBE_DIR/nc_kernels" -m kernels)
(cd benchmarks/opt-spike && /usr/bin/time -l ../../target/blood-jolt/jolt run --stats --tier2 --native-cache "$PROBE_DIR/nc_kernels" -m kernels)
```
