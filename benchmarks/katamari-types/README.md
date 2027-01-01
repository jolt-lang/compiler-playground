# Katamari Types & JVM Interop Benchmarks

Reproducible differential probes and microbenchmarks for
[jolt-lang/compiler-playground#51](https://github.com/jolt-lang/compiler-playground/issues/51).

## Fixtures

- `jvm_interop_probe.clj` — JVM Clojure 1.12 vs Blood Jolt overload,
  null-safety, UTF-16 length, and `*warn-on-reflection*` probe (with
  `(.append (StringBuilder.) (byte 97))` checked separately for compile-time
  ambiguity).
- `jolt_ir_visitor.cljc` — IR visitor workload modeled on
  `jolt/jolt-core/jolt/analyzer/hints.clj` and validated against
  `jolt/jolt-core/jolt/ir.clj` required keys (extra fields remain valid).
- `jolt_ir_visitor_broken.cljc` — Negative variant renaming `:args` to `:argv`
  to verify paired producer+consumer diagnostics without annotations.
- `contracts_shared.cljc` — Shared `katamari.types` contract fixture running
  identically on Blood Jolt and `light-cljs`.

## Running

```sh
make bloodbuild light-cljs-build
bb benchmarks/katamari-types/bench.bb
```

## Recorded Results (Apple M3 Ultra, macOS, Node 26.12.1)

### 1. JVM Interop Differential Probe

| Metric | JVM Clojure | Blood Jolt |
| --- | --- | --- |
| Stdout parity (`remove-value`, `remove-index`, UTF-16 lengths, `append`, `valueOf`, `nil`, `bytes`) | baseline | Exact match (`true`) |
| Reflection warnings (`*warn-on-reflection* true`) | 3 | 3 |
| Warm JBC1 cache (`--source-paths` `require`, `files=1`, `mtime_unchanged=true`, cold / warm warnings) | n/a | 3 / 3 (`7.6 ms` cold, `12.0 MB` RSS / `3.9 ms` warm median of 5) |
| Ambiguous `(.append (StringBuilder.) (byte 97))` | exit 1, `More than one matching method found: append` | exit 1, `More than one matching method found: append` |
| End-to-end probe time / peak RSS | 408.4 ms | 6.2 ms / 11.2 MB |
| Blood Jolt `explain jolt_ir_visitor_broken.cljc` peak RSS | n/a | 7.3 MB |
| Cold startup (`-e 1`, median of 5) | n/a | 3.4 ms |
| `jvm_signatures.blood` size | n/a | 90,453 bytes |

### 2. Shared Contracts & Jolt IR Visitor

| Workload | Blood Jolt | `light-cljs` |
| --- | --- | --- |
| `contracts_shared.cljc` | `["0.1.0" true false false false :rejected ["A" "B"] "A"]` (exit 0) | `["0.1.0" true false false false :rejected ["A" "B"] "A"]` + trailing `nil` (exit 0) |
| `jolt_ir_visitor.cljc` | `[2 1]` (exit 0) | `[2 1]` + trailing `nil` (exit 0) |
| `explain jolt_ir_visitor_broken.cljc` (`:args`, `make-invoke`, `count-invoke-args`) | `true` / `true` / `true` (exit 0) | `true` / `true` / `true` (exit 0) |

### 3. `light-cljs` Pipeline Comparison Matrix (`debug compile --optimize advanced`, call-site counts via `--pseudo-names`)

| Variant | Compile time | Peak RSS | Emitted JS (minified) | `rt$countSite(` | `rt$bufToVector(` | `rt$bufFiltervInPlace(` | `rt$bufMapv(` | `.length` | Node 32-elem (2000x median) | Alloc / call (`--expose-gc`) |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| No-infer (`--no-katamari-infer`, median of 5) | 10.2 ms | 21.1 MB | 116,528 B | n/a | n/a | n/a | n/a | n/a | n/a (byte-for-byte == stock) | n/a |
| Stock (`--no-katamari-opt`, median of 5) | 11.1 ms (`+0.9 ms` infer) | 22.0 MB | 116,528 B | 1 | 0 | 0 | 0 | 202 | 3.160 ms | ~7,743 B |
| Dispatch-only (`.-length`, `--no-katamari-opt`) | 10.8 ms | n/a | 116,477 B | 0 | 0 | 0 | 0 | 203 | 3.058 ms | ~7,717 B |
| Per-key-union (opt, uncorrelated `:kind`/`:value`) | 11.1 ms | n/a | 116,731 B | 1 | 1 | 1 | 1 | 204 | 2.696 ms | ~6,612 B |
| Katamari opt (median of 5) | 11.1 ms | 22.0 MB | 116,666 B | 0 | 1 | 1 | 1 | 205 | 2.598 ms | ~6,612 B |

Warm `light-cljs release --entry demo.pipe --cache-dir ...`: `cache_entries=9`, cold `13.3 ms`, warm median of 5 `3.6 ms` (exact stdout match).

Helper counts above are call-site invocations matching `(?<!function )\brt\$<name>\(` in `--pseudo-names` output; minified `--optimize advanced` output is used for byte sizes and Node timings. `--no-katamari-infer` skips inference completely on unannotated code and matches `--no-katamari-opt` byte-for-byte, isolating Katamari inference overhead at `+0.9 ms` compile time and `+0.9 MB` peak RSS on this fixture. The uncorrelated per-key-union variant keeps `:kind` in `#{:label :sample}` and `:value` in `string | int` without retaining their correlation, so `rt$countSite` stays `1` (vs `0` for correlated whole-map inference under Katamari opt). The benchmark thunk returns `(label-lengths bench-in)` directly without calling `count`, isolating dispatch (`rt$countSite` drops from `1` in stock and per-key-union to `0` in dispatch-only and Katamari opt) from private-buffer storage reuse (`rt$bufToVector`, `rt$bufFiltervInPlace`, and `rt$bufMapv`). Deterministically, private-buffer reuse eliminates two intermediate `PersistentVector` allocations per call (3 `PersistentVector`s in stock and dispatch-only vs 1 final `PersistentVector` + 1 reused private JS array in Katamari opt and per-key-union). On the 32-element mixed input, Katamari opt reduced median runtime from `3.160 ms` to `2.598 ms` (~17.8% faster vs stock, ~15.0% faster vs dispatch-only, ~3.6% faster vs per-key-union) and reduced the observed `heapUsed` delta per call from `~7,743 B` to `~6,612 B` (~14.6% less vs stock, ~14.3% less vs dispatch-only). The `--expose-gc` `heapUsed` figure is measured after the timing loop as the median of 5 trials of `globalThis.gc()`, `heapUsed`, 200 calls, and `heapUsed` delta divided by 200; treat it as approximate V8 young-gen heap growth subject to intervening GC heuristics rather than exact allocator byte accounting.

### 4. `light-cljs` Jolt IR Visitor Comparison (`debug compile --optimize advanced`)

| Variant | Compile time | Emitted JS (minified) | Node 24-node (2000x median) |
| --- | --- | --- | --- |
| No-infer (`--no-katamari-infer`) | 11.2 ms | 120,912 B | n/a (byte-for-byte == stock) |
| Stock (`--no-katamari-opt`) | 11.6 ms | 120,912 B | 1.675 ms |
| Katamari opt | 11.6 ms | 120,912 B | 1.666 ms |

### 5. Blood Jolt Tier 2 `entry_kw_facts` Probe

| Variant | Output (`2 x 50,000` loop steps inside `::t/sig sum-n` + invalid `{:n "bad"}`) | Tier 2 Stats (`--stats`) | Wall time |
| --- | --- | --- | --- |
| `JOLT_TIER2_THRESHOLD=1` | `[4100000 :rejected]` (exit 0) | `promote_compiled=2`, `entries=2`, `steps=699916`, `katamari_kw_guards=2` | 222.2 ms |
| `--no-tier2` | `[4100000 :rejected]` (exit 0) | n/a | 217.0 ms |

Production `check_live_static_form_with_locals` and `check_and_transform_top_level_form` feed `vm.load_state.katamari_entry_kw_facts` for both wrapper and `__kt_impl_G*` protos (cleared on redefinition), `collect_katamari_entry_kw_facts` in `blood-jolt/src/opt/runtime.blood` populates `gctx.entry_kw_facts`, and `pass_katamari_entry_kw_guards` in `blood-jolt/src/opt/optimize.blood` runs before `pass_speculate_int_params_rule_a` to emit guarded `GuardFixnum` nodes with valid deoptimization snapshots (rewriting downstream uses and preventing duplicate Rule A guards).

### Follow-Up Notes

- Blood Jolt keeps live `::t/sig` calls routed through the validating Var boundary rather than pre-macro AST elision (preserving lexical shadowing, `with-redefs` / `alter-var-root` schema updates, metadata integrity, and macro hygiene).
- Blood Jolt multi-value Coalton unpacked producer+consumer ABI (replacing the removed unwired single-value stub) remains follow-up work.
- Blood Jolt helper-based `in-bounds?` BCE stays disabled in production until SSA operand-tracking helper extraction replaces the removed bytecode opcode scanner.
- Blood Jolt represents scalar integers uniformly as `JVal` `fixnum` (`java.lang.Long`) rather than distinguishing boxed `java.lang.Integer` from `java.lang.Long` at runtime. As a pre-existing VM representation constraint, `(.remove (java.util.ArrayList. [1 8]) (identity (int 1)))` evaluates to `[true [8]]` in Blood Jolt vs `[false [1 8]]` in JVM Clojure.
