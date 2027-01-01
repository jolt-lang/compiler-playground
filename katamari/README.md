# Katamari

Katamari is the portable compiler code shared by Blood Jolt and light-cljs.
All three packages build without a runtime, host services or FFI. The root
[Blood workspace](../workspace.blood) pins one toolchain and resolves the
libraries by package name. Chez Jolt remains an independent reference.

## Shared boundaries

| Package | Shared code | The caller decides |
| --- | --- | --- |
| [`katamari.syntax`](syntax/src/) | Byte scanner, literal checks, line index, incremental parser, syntax tree and UTF conversions | Reader features, alias resolution, tagged values, diagnostics and runtime representation |
| [`katamari.prims`](prims/src/) | Integer arithmetic, round-trip float formatting, Unicode data and the regex engine | Coercions, equality, Java-pattern translation, JS opcodes, serialized image layout and caches |
| [`katamari.types`](types/src/) | Abstract value domain, schema parser/registry (`0.1.0`), containment checks, counterexamples, typed holes, Malli importer and explain/interop formatters | Reader features, binding resolution, runtime validation, bytecode or JS emission, live-binding invalidation and JVM overload dispatch |

### Reading a source file

The [Jolt](https://github.com/jolt-lang/compiler-playground/blob/main/blood-jolt/src/parser.blood) and
[light-cljs](https://github.com/isaksky/light-cljs/blob/master/src/parser.blood) entry points supply the active
features. Jolt selects `:jolt` and `:clj`. light-cljs selects `:lcljs` and
`:cljs`. Jolt's `read-string` can replace its defaults with a custom set,
including qualified names. The parser and semantic readers use the same
[feature matcher](syntax/src/features.blood). Source order wins, including
`:default`. A nested conditional in an inactive branch cannot reject an
otherwise valid file because of its reserved features.

Keep the source alongside its tree. Spans are UTF-8 byte ranges, and the
tree retains the exact numeric kind and token spelling. Decoding escaped
strings to UTF-16 preserves lone surrogates. Convert to UTF-8 only after
choosing strict or replacement behavior. After a failed incremental read,
the parser rolls back nodes, child IDs, decoded units and retained discards
for that form and stops.
Jolt owns its optional digit-separator retry.

### Using the primitives

The integer type keeps its `bbp.vm.integer` namespace so existing VM values
and Jolt image code can keep referring to it. Its implementation has no VM
dependency. The JS adapter translates opcodes to typed operations.

`katamari.regex.compile` returns a directly executable program. Image
writers can instead call `emit` with their existing operation and UTF-16
unit counts and stream the same operations into a packed representation.
The matcher reports UTF-16 positions. Jolt maps those positions back to
its own string indices. See [source and license details](THIRD_PARTY_NOTICES.md).

### Checking a function

Both compilers infer facts from ordinary code. For example, a predicate
that tests a map's `:kind` can select which payload types survive a
`filterv`. The producer must establish the relationship between the tag
and the payload. A caller can still pass a map with the same tag and a
different payload.

To check a single function, require `katamari.types` and put `::t/sig`
on its definition. Save this example as `orders.cljc`.

```clojure
(ns shop.core (:require [katamari.types :as t]))

(t/def Line [:map [:sku :string]])
(t/def Order [:map [:items [:vector {:min 1} Line]]])

(defn skus {::t/sig [:-> Order :infer]} [order]
  (mapv (fn [line] (:sku line)) (:items order)))

(prn (skus {:items [{:sku "A"}]}))
```

Run `jolt explain orders.cljc` or `light-cljs explain orders.cljc`.
Both infer `vector<string min=1>` for `skus`. Replace `:infer` with
`[:vector :string]` to check the result type as well. With that signature,
replacing the callback with `(t/hole :project)` asks for a projection from
`Line` to a string. A hole stops compilation.

Use `(t/check Order x)` where the compiler must prove that `x` is an order.
Use `(t/valid? Order x)` to branch on a runtime test, or
`(t/validate! Order x)` to get the original value back or throw an
exception. Validation stays active in release builds. Dynamic callers
of `skus` must also pass the input check.

The [checked subset and boundary rules](types/SPEC.md) describe schema
version `0.1.0`. To migrate declarations, require `katamari.types.malli`
separately and pass a data form to `import-schema` or source text to
`import-source`. Review `:emitted-source` and the paths in `:findings`
before using a translation. Neither compiler loads Malli to interpret a
Katamari schema.

## When a map can stay private

Both compilers can avoid allocating a temporary map when they can account
for its uses. For example, this function can keep `x` and `(inc x)` in
separate locals. The two `n` keys have different namespaces.

```clojure
(defn adjacent-sum [x]
  (let [pair {:left/n x :right/n (inc x) :label :sample}]
    (+ (:left/n pair) (get pair :right/n))))
```

The unused label can disappear. Replacing it with a call that can throw or
have a side effect still runs that call in source order. Returning `pair` or
passing it to an unknown function keeps a persistent map.

Blood Jolt can delay building a small map until a branch stores or returns
it. It can also carry fields separately through a loop when the initial
map is constant and every update constructs the same ordered keyword keys.
These bytecode optimizations cover the final binding of a `let` or `loop`.
The loop returns its original map if it never recurs. A multi-shot
continuation shares the captured map across resumptions.

In light-cljs, a private `mapv` pipeline can carry just the fields that its
filters and final projection read. It still evaluates each eager stage in
order. The result is a normal vector. `--no-katamari-opt` keeps the checks
and disables those storage choices. Extending an unrelated protocol no
longer disables every optimization. A change that can affect a lookup or
reduction still rules out the corresponding shortcut.

Blood Jolt can also use a known integer field across a call boundary. An
observed argument suggests a runtime guard. If the guard fails, execution
resumes in the VM. The observation cannot satisfy a type check or remove
a public signature's validation. See the
[benchmark and boundary cases](https://github.com/jolt-lang/compiler-playground/tree/main/benchmarks/katamari-types).

## Reusing light-cljs checks

During inference, the compiler can skip a previously analyzed initializer
or call when the facts it read are unchanged. The final pass still checks
the program and collects diagnostics.

An unchanged release can reuse its entire output, including warnings, even
when functions have signatures. This requires the same compiler, build
options and ordered input artifacts. Changing a signature alone triggers
checking again. A failed check never populates the output cache. Partial
rebuilds of programs with signatures still require full checking.

## Checking changes

Run `blood test katamari/syntax/src/ katamari/prims/src/ katamari/types/src/` from the
light-cljs root. In [compiler-playground](https://github.com/jolt-lang/compiler-playground#blood-workspace),
run `make katamari-test` and `make katamari-smoke` from the playground root
to test the libraries and exercise both native CLIs on the same input.

## Next extraction steps

Preserve source bytes and exact numeric kinds until a dialect chooses a
representation. Source spans use UTF-8 byte offsets. Escaped unpaired
surrogates must survive until the target chooses how to handle them.
Keep numeric equality, string indexing, aliases, tagged literals and
diagnostic policy in the consumers.

The next shared representation needs immutable datums, source origins and
metadata. Start from light-cljs's arena and flat high-level IR, separating
JS-only literals and operations first. Macro evaluation needs a host
interface that works in Wasm and in a Jolt VM. Script and REPL compilation
must be able to skip whole-program analysis. Dialect operations need
conservative effect and escape information before optimizers can move them.

For the [Jolt optimizer roadmap](https://github.com/jolt-lang/compiler-playground/issues/11),
keep shared analysis above the bytecode boundary.

| Future shared information | Consumer responsibilities |
| --- | --- |
| Namespace keys, dependency fingerprints and indexed slices ([#14](https://github.com/jolt-lang/compiler-playground/issues/14)) | Source precedence, reloads, validation and initialization order |
| Independently readable per-arity facts about effects, loops, captures and symbolic callees ([#15](https://github.com/jolt-lang/compiler-playground/issues/15)) | Validate live bindings and fall back when facts are stale or absent |
| Immutable captures and known, nonescaping call sites ([#16](https://github.com/jolt-lang/compiler-playground/issues/16)) | Choose calling conventions and recover closure identity on exits |

Jolt owns JBC1 bytecode, JBL1 bundles, JOS1 sidecars, JIMG, native caches,
Sparkplug, SSA and deoptimization at bytecode boundaries. A valid sealed hit
should still bypass reading source. light-cljs owns JS emission and its VM.
Neither consumer should have to initialize the other to read a file.
