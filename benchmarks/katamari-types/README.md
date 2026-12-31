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
| Warm JBC1 cache warnings (cold / warm) | n/a | 3 / 3 |
| Ambiguous `(.append (StringBuilder.) (byte 97))` | exit 1, `More than one matching method found: append` | exit 1, `More than one matching method found: append` |
| End-to-end probe time | 437.9 ms | 5.1 ms |
| Cold startup (`-e 1`, median of 5) | n/a | 3.7 ms |
| `jvm_signatures.blood` size | n/a | 42,520 bytes |

### 2. Shared Contracts & Jolt IR Visitor

| Workload | Blood Jolt | `light-cljs` |
| --- | --- | --- |
| `contracts_shared.cljc` | `["0.1.0" true false false false :rejected ["A" "B"] "A"]` (exit 0) | `["0.1.0" true false false false :rejected ["A" "B"] "A"]` (exit 0) |
| `jolt_ir_visitor.cljc` | `[2 1]` (exit 0) | `[2 1]` (exit 0) |
| `explain jolt_ir_visitor_broken.cljc` mentions `:args` | `false` (intra-expression `let` checked in unit test; cross-fn `filterv` propagation gap noted for follow-up) | `true` (names both `make-invoke` and `count-invoke-args`) |

### 3. `light-cljs` Pipeline Comparison Matrix (`debug compile --optimize advanced`)

| Variant | Compile time | Emitted JS | `countSite` | `bufToVector` | `.length` | Node 200x median |
| --- | --- | --- | --- | --- | --- | --- |
| Stock (`--no-katamari-opt`) | 10.6 ms | 109,313 B | 0 | 0 | 189 | 27.492 ms |
| Katamari opt | 9.9 ms | 109,451 B | 0 | 0 | 192 | 27.828 ms |
