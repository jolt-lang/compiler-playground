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
| Warm JBC1 cache (`--source-paths` `require`, `files=1`, `mtime_unchanged=true`, cold / warm warnings) | n/a | 3 / 3 |
| Ambiguous `(.append (StringBuilder.) (byte 97))` | exit 1, `More than one matching method found: append` | exit 1, `More than one matching method found: append` |
| End-to-end probe time | 567.1 ms | 46.1 ms |
| Cold startup (`-e 1`, median of 5) | n/a | 5.5 ms |
| `jvm_signatures.blood` size | n/a | 69,906 bytes |

### 2. Shared Contracts & Jolt IR Visitor

| Workload | Blood Jolt | `light-cljs` |
| --- | --- | --- |
| `contracts_shared.cljc` | `["0.1.0" true false false false :rejected ["A" "B"] "A"]` (exit 0) | `["0.1.0" true false false false :rejected ["A" "B"] "A"]` + trailing `nil` (exit 0) |
| `jolt_ir_visitor.cljc` | `[2 1]` (exit 0) | `[2 1]` + trailing `nil` (exit 0) |
| `explain jolt_ir_visitor_broken.cljc` (`:args`, `make-invoke`, `count-invoke-args`) | `true` / `true` / `true` (exit 0) | `true` / `true` / `true` (exit 0) |

### 3. `light-cljs` Pipeline Comparison Matrix (`debug compile --optimize advanced`, call-site counts via `--pseudo-names`)

| Variant | Compile time | Emitted JS (minified) | `rt$countSite(` | `rt$bufToVector(` | `rt$bufFiltervInPlace(` | `rt$bufMapv(` | `.length` | Node 32-elem (2000x median) | Alloc / call (`--expose-gc`) |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Stock (`--no-katamari-opt`) | 13.9 ms | 116,033 B | 2 | 0 | 0 | 0 | 199 | 3.213 ms | 7,743 B |
| Dispatch-only (`.-length`, `--no-katamari-opt`) | 13.2 ms | 116,037 B | 1 | 0 | 0 | 0 | 200 | 3.082 ms | 7,710 B |
| Katamari opt | 13.6 ms | 116,186 B | 0 | 1 | 1 | 1 | 202 | 2.608 ms | 6,612 B |

Helper counts above are call-site invocations matching `(?<!function )\brt\$<name>\(` in `--pseudo-names` output; minified `--optimize advanced` output is used for byte sizes and Node timings. On the 32-element mixed input, Katamari opt reduced median runtime from `3.213 ms` to `2.608 ms` (~18.8% faster vs stock, ~15.4% faster vs dispatch-only) and reduced per-call allocation from `7,743 B` to `6,612 B` (~14.6% less vs stock, ~14.2% less vs dispatch-only). Per-call allocation is measured after the timing loop as the median of 5 trials of `globalThis.gc()`, `heapUsed`, 200 calls, and `heapUsed` delta divided by 200.

### 4. `light-cljs` Jolt IR Visitor Comparison (`debug compile --optimize advanced`)

| Variant | Compile time | Emitted JS (minified) | Node 24-node (2000x median) |
| --- | --- | --- | --- |
| Stock (`--no-katamari-opt`) | 14.9 ms | 120,912 B | 1.685 ms |
| Katamari opt | 13.7 ms | 120,912 B | 1.657 ms |

### Follow-Up Notes

- Blood Jolt keeps live `::t/sig` calls routed through the validating Var boundary rather than pre-macro AST elision (preserving lexical shadowing, `with-redefs` / `alter-var-root` schema updates, metadata integrity, and macro hygiene).
- Blood Jolt multi-value Coalton unpacked producer+consumer ABI (replacing the removed unwired single-value stub) remains follow-up work.
- Blood Jolt helper-based `in-bounds?` BCE stays disabled in production until SSA operand-tracking helper extraction replaces the removed bytecode opcode scanner.
