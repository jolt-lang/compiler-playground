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
| Warm JBC1 cache (`--source-paths` `require`, `files=1`, cold / warm warnings) | n/a | 3 / 3 |
| Ambiguous `(.append (StringBuilder.) (byte 97))` | exit 1, `More than one matching method found: append` | exit 1, `More than one matching method found: append` |
| End-to-end probe time | 442.4 ms | 5.1 ms |
| Cold startup (`-e 1`, median of 5) | n/a | 3.9 ms |
| `jvm_signatures.blood` size | n/a | 52,447 bytes |

### 2. Shared Contracts & Jolt IR Visitor

| Workload | Blood Jolt | `light-cljs` |
| --- | --- | --- |
| `contracts_shared.cljc` | `["0.1.0" true false false false :rejected ["A" "B"] "A"]` (exit 0) | `["0.1.0" true false false false :rejected ["A" "B"] "A"]` + trailing `nil` (exit 0) |
| `jolt_ir_visitor.cljc` | `[2 1]` (exit 0) | `[2 1]` + trailing `nil` (exit 0) |
| `explain jolt_ir_visitor_broken.cljc` (`:args`, `make-invoke`, `count-invoke-args`) | `true` / `true` / `true` (exit 0) | `true` / `true` / `true` (exit 0) |

### 3. `light-cljs` Pipeline Comparison Matrix (`debug compile --optimize advanced`, helper counts via `--pseudo-names`)

| Variant | Compile time | Emitted JS (minified) | `rt$countSite` | `rt$bufToVector` | `rt$bufFiltervInPlace` | `rt$bufMapv` | `.length` | Node 32-elem (2000x median) |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Stock (`--no-katamari-opt`) | 11.2 ms | 116,033 B | 3 | 0 | 0 | 0 | 199 | 3.184 ms |
| Katamari opt | 11.0 ms | 116,186 B | 0 | 2 | 2 | 2 | 202 | 2.539 ms |

Helper counts above are total occurrences in `--pseudo-names` output (definitions, exports, and call sites); minified `--optimize advanced` output is used for byte sizes and Node timings. On the 32-element mixed input, Katamari opt reduced median runtime from `3.184 ms` to `2.539 ms` (~20.3% faster).

### Follow-Up Notes

- Blood Jolt multi-value Coalton unpacked producer+consumer ABI (replacing the removed unwired single-value stub) remains follow-up work.
- Blood Jolt helper-based `in-bounds?` BCE stays disabled in production until SSA operand-tracking helper extraction replaces the removed bytecode opcode scanner.
