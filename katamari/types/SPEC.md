# Katamari Type System Specification

- **Package:** `katamari.types`
- **Schema Version:** `0.1.0`
- **Runtime / Host / FFI Dependencies:** none (`caps: []`)

This document specifies the checked subset shared by `blood-jolt` and `light-cljs`.
The library operates purely on `katamari.syntax` trees and abstract value types;
each consumer owns reader features, binding resolution, runtime checks, bytecode or JS emission, and live-binding invalidation.

## 1. Schema Grammar (`0.1.0`)

```ebnf
schema   := ":any"
          | ":nil"
          | ":boolean"
          | ":int"
          | ":number"
          | ":string"
          | ":keyword"
          | ":symbol"
          | ":infer"
          | "[" ":int" int-opts? "]"
          | "[" ":map" map-opts? map-field* "]"
          | "[" ":vector" vec-opts? schema "]"
          | "[" ":set" schema "]"
          | "[" ":sequential" schema "]"
          | "[" ":maybe" schema "]"
          | "[" ":or" schema+ "]"
          | "[" ":enum" atom-lit+ "]"
          | "[" ":=" atom-lit "]"
          | "[" ":ref" name "]"
          | "[" ":->" schema* schema "]"
          | bare-symbol-ref

int-opts  := "{" (":min" integer)? (":max" integer)? "}"
map-opts  := "{" (":closed" boolean)? "}"
map-field := "[" keyword ("{" ":optional" boolean "}")? schema "]"
vec-opts  := "{" (":min" nonneg-int)? (":max" nonneg-int)? "}"
atom-lit  := nil | boolean | integer | keyword | symbol | string
name      := symbol | keyword | string
```

`[:ref Name]` resolves against the consumer's `SchemaRegistry`. Cyclic `:ref` chains are
terminated with a visiting set and separate alias-expansion budget (`MAX_REF_STEPS = 64`),
while structural nesting is bounded by `MAX_SCHEMA_DEPTH = 12` (`MAX_CHECK_DEPTH = 12`),
widening soundly to `:any` (and marking `exact = false` for negative-branch narrowing).

## 2. Abstract Value Domain

`ValType` combines:

1. `TypeBits` — 16 concrete runtime family bits in a `u32` (`NIL`, `BOOL`, `INT`, `FLOAT`,
   `STRING`, `KEYWORD`, `SYMBOL`, `FN`, `VECTOR`, `MAP`, `SET`, `LIST`, `SEQ`, `RECORD`,
   `OBJECT`, `HOST`), with derived `NUMBER = INT | FLOAT`, `NEVER = 0`, and `ANY = 0xFFFF`.
2. `IntRange` — closed `i64` interval (`known: bool, lo: i64, hi: i64`) with overflow-guarded
   `add`/`sub`/`inc`/`dec`, constant-mask `bit_and_const_mask`, widening, and Blood Jolt
   48-bit NaN-boxed fixnum check (`[-2^47, 2^47 - 1]`).
3. `AtomSet` — bounded (`MAX_ATOMS = 16`) per-kind exact literal set (keywords, symbols, strings).
   Per-kind openness preserves keyword tags when unioned with open strings or symbols.
4. `MapDomain` — bounded union of `MapAlt` alternatives (`MAX_MAP_ALTS = 8`, `MAX_MAP_KEYS = 24`,
   `MAX_DEPTH = 12`). Each entry records `KeyState`:
   - `Required(ValId)` — key is definitely present; payload may still contain `nil` or `false`.
   - `Optional(ValId)` — key may be present with payload `ValId` or absent.
   - `Absent` — key is definitely absent (overrides `extra_val` on open maps).
   Absence, `nil`, and `false` remain strictly distinct.
5. `CollDomain` — element `ValId`, `min_len: u64`, and `max_len: Option<u64>`.
6. `SourceSpan` — optional producer origin for paired producer+consumer diagnostics.

## 3. Typing Rules (Core Operations)

- **Join (`a ⊔ b`)**: component-wise over-approximation. Exceeding `MAX_ATOMS`, `MAX_MAP_KEYS`,
  `MAX_MAP_ALTS`, or `MAX_DEPTH` never drops values: overflow atoms open their family,
  overflow map keys merge into `extra_val` with `closed = false`, overflow alternatives merge
  pairwise, and excess depth drops nested refinements.
- **Widen (`∇`)**: enforces ascending chain termination on loops by jumping growing integer
  bounds to `i64::MIN`/`i64::MAX`, opening growing atom sets, collapsing multi-alt maps to one
  alt, and dropping growing collection `max_len`.
- **`(get m k d?)`**: `Required(v) -> v`; `Optional(v) -> v ⊔ d`; `Absent -> d`;
  open missing -> `extra_val ⊔ d` (with `d = nil` when omitted).
- **`(assoc m k v)`**: sets `k` to `Required(v)` across every alternative, preserving unrelated keys.
- **`(dissoc m k)`**: removes `k` from closed alternatives and marks `k` as `Absent` on open ones.
- **`(contains? m k)`**: returns `AlwaysTrue`, `AlwaysFalse`, or `Maybe`.
- **`(= tag (:k m))`**:
  - Positive branch keeps only alternatives where `:k` can contain `tag` and tightens `:k` to
    `Required(exact(tag))`.
  - Negative branch subtracts an alternative **only** when `exact_neg` is true AND `:k` is
    `Required` with singleton exact atom payload equal to `tag`. Optional keys, absent keys,
    unions, open maps, and non-exact predicates (`exact_neg = false`) are never subtracted.
- **`(first xs)`**: `elem` when `min_len >= 1`, otherwise `elem ⊔ nil`.
- **`(count xs)`**: `IntRange[min_len, max_len or i64::MAX]`.
- **`(filterv pred xs)`**: refines element type to predicate `yes` branch, preserves `max_len`,
  and resets `min_len` to `0`.
- **`(bit-and x mask)`**: for `mask == 0`, `exact(0)`; for `mask > 0`, bounded within `[0, mask]`
  (preserving exact or tighter non-negative ranges when sound); for `mask < 0` on non-singleton
  ranges, `IntRange.unknown()`.

## 4. Boundary Semantics

- `t/check` — static compile-time containment check against a registered `Schema`. `:infer`
  always succeeds and emits an open signature for holes. Failures include a concrete minimal
  Clojure EDN counterexample when constructible.
- `t/valid?` — runtime predicate check returning boolean; acts as `PredSummary.SchemaPred`
  at branches.
- `t/validate!` — runtime boundary assertion returning the validated value or throwing with
  path, expected schema, actual value, and producer span when recorded.
- `::t/sig` — metadata attaching a function schema `[:-> Arg... Ret]` at a definition boundary.
  Unchecked callers entering a `::t/sig` boundary remain guarded unless statically proven.
- `t/hole` — stops compilation and reports a typed hole. The query shows
  `"{in} -> ?"` when the result is inferred, or `"{in} -> out"` with candidate
  required field accessors when the result is known.

## 5. Preservation Property

For every supported expression `e`, concrete runtime value `v`, and abstract state `S`:
if `v ∈ γ(S)` and `e` evaluates under `v` to `v'`, then `v' ∈ γ(transfer(e, S))`.

Joins and widenings must also satisfy the upper-bound laws
`a ⊑ (a ⊔ b)`, `b ⊑ (a ⊔ b)`, `a ⊑ (a ∇ b)`, and `b ⊑ (a ∇ b)`.

## 6. Soundness Argument per Supported Operation

- **Map lookup / update / removal / contains?**: `KeyState` separates presence from payload,
  and open maps union missing keys with `extra_val`, so no present or absent outcome is lost.
- **Exact-key refinement**: positive branch only discards alternatives where `key` cannot
  equal the literal tag; negative branch only discards alternatives where `key` is guaranteed
  present with that exact singleton literal, avoiding unsound negation on unions or optionals.
- **Integer arithmetic & masks**: every `add`/`sub`/`inc`/`dec` checks `i64` overflow explicitly
  and widens to `unknown` on overflow; no silent wrapping occurs.
- **Collections**: `filterv` always resets `min_len = 0` so downstream `first` cannot skip nil
  handling unless emptiness is ruled out independently.
- **Difference (`a \ b`)**: subtracts a family only when `b` covers that entire family or a
  contiguous endpoint of `IntRange`, conservatively keeping any ambiguous remainder.
- **Schemas & recursive `:ref`**: cycles and depth overflow widen to `:any`, preserving containment
  while guaranteeing termination.

## 7. Live-Binding Invalidation Contract

Consumers (`blood-jolt` and `light-cljs`) must associate every cached `PredSummary`,
`HelperSummary`, and inferred var type with the defining var's version/fingerprint. On reload,
redefinition, or `alter-var-root`, all dependent summaries and optimized call sites must be
invalidated and fall back to checked dynamic dispatch until re-analyzed.

## 8. JVM Overload Rule

Blood Jolt resolves a member using the static classes, hints and casts of the
original Clojure form. An unhinted argument to `.remove` on a statically known
`ArrayList` selects `remove(Object)`. An explicit `(int x)` selects
`remove(int)`. The first removes a matching element and returns a boolean.
The second removes the element at that index and returns it. These operations
can change different elements before a result is available.

Lowering must preserve the selected descriptor. A more precise value at an
inlined call site may optimize that operation, but cannot choose another
overload or retry a mutation. A definite ambiguity is a source error.
Unresolved calls keep dynamic dispatch. `*warn-on-reflection*` controls JVM
reflection warnings. The signature table covers a subset of the JDK, so
missing entries and unsupported target behavior cannot establish a checked
result. The resolver profile is part of the bytecode cache identity.

## 9. Target boundaries

The public contract uses the target's own integers and collection operations.
String lengths count UTF-16 code units. The light-cljs emitter can use a
string's `.length` when the payload is proven to be a string and core dispatch
is intact. Private buffers require a built-in input and a single live use for
each intermediate vector. The compiler evaluates callbacks in the original
order and finishes one eager stage before starting the next.

Blood Jolt keeps validation at the public Var boundary. Tier 2 may use
validated keyword facts after a guard with a deoptimization snapshot.
Redefinition invalidates the affected facts. A successful validation or
predicate only justifies facts about the value that was checked. A fresh
read of mutable state needs fresh evidence.
