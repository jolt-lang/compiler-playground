# Blood Jolt

Experimental Blood-hosted Jolt compiler, explicit-stack Scheme-style register bytecode VM (Tier 0), Sparkplug-style ARM64/x86-64 baseline JIT (Tier 1), and experimental optimizing SSA IR -> ARM64 compiler spike (`compile`, `src/opt/`).

Build, check, test, and run from this directory with **Blood `0.0.26`**, a C compiler and libffi.
The [workspace](../workspace.blood) resolves the shared reader, numbers,
regex code and [type contracts](../katamari/README.md#checking-a-function)
from Katamari.
On macOS the Command Line Tools SDK supplies libffi. On Ubuntu install `libffi-dev`.
Git dependencies also need `git` for uncached checkouts.

Use `jolt explain FILE` to inspect inferred results, checked boundaries,
selected JVM descriptors and calls that still use reflection. Set
`(set! *warn-on-reflection* true)` in source to enable reflection warnings.
The [interop probe](../benchmarks/katamari-types/README.md) compares
selection, warnings, mutations and exceptions with JVM Clojure.

```sh
blood pkg fetch
blood check --all-errors src/
blood lint src/
blood test src/ --all-reaching --timeout 60
blood test -k jolt_jit_ --release --timeout 60
mkdir -p ../target/blood-jolt
blood build jolt.cli.main --opt 3 --lto thin -o ../target/blood-jolt/jolt
../target/blood-jolt/jolt -e '(+ 1 (* 2 3))'
```

### Running a project

Run `jolt -M:dev:check arg` in the project directory to combine the aliases' source paths and dependencies. The last selected `:main-opts` supplies the entry point. Arguments following `-M:…` go to that entry point. Use `-A:dev` to select an alias alongside an explicit command. An alias with `:replace-deps` replaces the project dependencies before the resolver adds `:extra-deps` from the selected aliases.

The resolver follows `:local/root` and pinned Git dependencies, including their own `deps.edn` files and optional `:deps/root`. Use a full `:git/sha`, or a prefix with `:git/tag`. Supply `:git/url` explicitly or use a host-prefixed library name such as `io.github.owner/repo`. The resolver reuses matching checkouts under `~/.gitlibs/libs` and writes new ones under `~/.jolt/gitlibs`. Set `JOLT_GITLIBS_DIR` to change the latter location.

With the bytecode cache enabled, an ordinary `run` writes JBC1 bytecode and skips optimizer summaries. A later `compile` can generate missing JOS1 summaries from that bytecode without recompiling the namespace. Standard `compile` and `bundle` commands generate summaries by default. Use `--summary` or `JOLT_OPT_SUMMARIES=1` to request them for a run, or `--no-summary` or `JOLT_OPT_SUMMARIES=0` to disable them. Command-line flags take precedence.

### Native calls

Only run projects and dependencies you trust. The CLI opens shared libraries declared in `:jolt/native` before executing project code. Relative paths containing a slash resolve against the declaring manifest. The system loader handles bare library names and macOS paths starting with `@rpath/`, `@loader_path/` or `@executable_path/`. Candidates for the current platform are tried in order. A missing required library stops startup. Use `:optional true` for optional libraries and `:process true` for process symbols.

```clojure
{:jolt/native [{:name "image"
                :darwin ["native/libimage.dylib"]
                :linux  ["native/libimage.so" "libimage.so"]}]}
```

Blood uses the shared `jolt.ffi` Clojure API with libffi for scalar, string and pointer signatures. Pass structs by pointer. Use `with-open` with a confined arena or explicitly release caller-owned buffers with `free`. Raw native addresses and C signatures are unchecked.

```clojure
(require '[jolt.ffi :as ffi])
(ffi/defcfn c-length "strlen" [:string] :size_t)
(c-length "héllo") ; 6 UTF-8 bytes
```

Callbacks run synchronously on the calling VM thread, as with a `qsort` comparator. Release them with `free-callable` once C has finished using them. Calls from foreign threads or after returning from C, automatic arenas, and by-value aggregate signatures are unsupported. A `:blocking` call occupies the calling domain.

From the repository root, run `bb benchmarks/blood-gate.bb quick` to check
performance against pinned Blood and Chez. The [performance gate guide](../benchmarks/blood-gate/README.md)
covers targeted checks, full and stress runs, and baseline review.

See [VERIFICATION.md](VERIFICATION.md) for bounded model checks and property tests, and [THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md) for third-party table licenses.

## Architecture & Inspirations

Blood Jolt combines V8-style tiered compilation and inline caches with register-VM, Scheme, Clojure, and modern fast-compiling SSA ideas.

### Compiler IR and compatibility

Blood Jolt compiles expanded forms directly to [register bytecode](src/comp/compiler.blood).
The optimizing compiler lifts selected bytecode into its own [SSA graph](src/opt/ir.blood).
Use `jolt compile --dump-ir=hir,lir,asm` to inspect those stages.

The portable analyzer's `jolt.ir` map format is outside Blood Jolt's public
compiler API. We will consider an adapter if a specific tool or interoperability
requirement needs it. Benchmarks that traverse tagged Clojure maps measure
collection performance and impose no compiler IR compatibility requirement.

### Baseline VM, Runtime & Sparkplug Tier 1 (Existing Stack)

| Layer | Inspiration | Implementation in `blood-jolt/` |
| --- | --- | --- |
| **Bytecode VM & Inline Caches** | **V8 Ignition**, **Self**, **HotSpot** | Tier 0 register bytecode VM with per-prototype inline caches (`GetVarIC`, `CallDirectIC`, `GetKeywordIC`, `GetFieldIC`, `ProtocolCallIC`, `InvokeMethodIC`, plus displaced protocol caches for alternating receiver types) ([bytecode.blood](src/vm/bytecode.blood), [eval.blood](src/vm/eval.blood)). |
| **Baseline JIT & Loop OSR** | **V8 Sparkplug** | Direct bytecode-to-native ARM64 and x86-64 compilation with no optimizing IR, flat-stack BR-threaded execution, uniform `fn(ctx_ptr) -> i64` entry/OSR/call/tail-call stubs, write-through register frames, exact deoptimization at bytecode boundaries, engine-owned flat mirror tables (`obj_fast`), a hardware-call Tier 2 fast path for pure self-recursive fixnum kernels (`SelfRecInfo`), and lightweight local passes (frame liveness, single-read temp elision, adjacent projection scalar replacement, bounded loop partial evaluation, two-word wide-int chains) ([plan.blood](src/jit/plan.blood), [compiler_arm64.blood](src/jit/compiler_arm64.blood), [compiler_x64.blood](src/jit/compiler_x64.blood), [runtime.blood](src/jit/runtime.blood), [live.blood](src/jit/live.blood), [temps.blood](src/jit/temps.blood), [projection.blood](src/jit/projection.blood), [local_state.blood](src/jit/local_state.blood), [wide_int.blood](src/jit/wide_int.blood)). |
| **Register ISA & NaN-Boxing** | **Lua / LuaJIT** | Fixed-width 32-bit `ABC`/`ABx`/`AsBx`/`Ax` register bytecode with wide-escape encodings and 64-bit NaN-boxed `JVal` words (inline `f64`, 48-bit signed fixnums, immediates, stable 32-bit IDs, and `RawDouble` boxes preserving colliding NaN payloads and identity) ([bytecode.blood](src/vm/bytecode.blood), [value.blood](src/vm/value.blood)). |
| **Continuations & Ownership Passes** | **Chez Scheme** & **Chez Jolt** | Explicit-stack dynamic-extent unwinding, strict proper tail calls, one-shot escape continuations (`call/1cc`), and multi-shot `call/cc` stack snapshots ([stack.blood](src/vm/stack.blood), [cont.blood](src/vm/cont.blood)); static ownership, edit-chain fusion, linear loop-builder, and local-escape passes inspired by Chez Jolt's `jolt.passes.{facts,edit_chains,loop_maps}` ([ownership.blood](src/comp/ownership.blood), [edit_chains.blood](src/comp/edit_chains.blood), [linear.blood](src/comp/linear.blood), [escape.blood](src/comp/escape.blood)); plus checksummed persistent `JBC1` bytecode caches and `JIMG` heap snapshots ([cache.blood](src/comp/cache.blood), [loader.blood](src/comp/loader.blood), [image.blood](src/vm/image.blood)). |
| **Collections, STM, Fibers & Arenas** | **Clojure / JVM**, **Go / Erlang-style green threads**, **region memory** | 32-way persistent vectors and HAMTs, array maps, B-tree sorted collections, and chunked seqs ([heap.blood](src/vm/heap.blood), [chunk.blood](src/vm/chunk.blood), [ops.blood](src/vm/ops.blood)); MVCC STM and canonical shared-world values across worker domains ([shared_world.blood](src/vm/shared_world.blood), [domain_pool.blood](src/rt/domain_pool.blood)); step-budget preemptive fibers and channels ([fiber.blood](src/vm/fiber.blood), [channel.blood](src/vm/channel.blood)); iterative mark-sweep GC over stable-ID pools ([gc.blood](src/vm/gc.blood)); and LIFO opt-in request arenas with write-barrier promotion ([arena.blood](src/vm/arena.blood), [cells.blood](src/jit/cells.blood)). |

### Optimizing IR -> Machine Code Compiler (`compile`, `src/opt/`)

| Layer | Inspiration | Implementation in `blood-jolt/src/opt/` |
| --- | --- | --- |
| **IR Representation** | **V8 Turboshaft**, **V8 Maglev**, **Shopify ZJIT**, **Cranelift (CLIF)** | Flat-array RPO CFG + SSA with block parameters using packed `u32` indices in contiguous `Vec`s ([ir.blood](src/opt/ir.blood)). |
| **SSA Construction** | **Braun et al. (2013)** (adapted to block parameters, Cranelift/ZJIT style) | Single-pass lifting from verified `FnProto` bytecode with on-the-fly trivial-phi elimination for functions and single-entry natural loops ([ssa.blood](src/opt/ssa.blood)). |
| **Dominators & CFG** | **Cooper, Harvey & Kennedy (2001)** | Iterative RPO dominators for natural-loop detection, dominator-scoped GVN, LICM, and SSA/safepoint verification ([decode.blood](src/opt/decode.blood), [verify.blood](src/opt/verify.blood)). |
| **Type Inference & Range Analysis** | **Julia**, **SBCL**, **Chez Scheme** (`cptypes` / `jolt.passes.numeric`) | Worklist abstract interpretation over `(TypeTag, shape_id, IntRange, known_const, non_nil)` with `PiRefine` branch narrowing and bounded loop widening to prove fixnum bounds and feed BCE ([optimize.blood](src/opt/optimize.blood)). |
| **Deferred Representation Selection (Unboxing)** | **V8 Maglev** (`PhiUntagging`), **LuaJIT 2** | Keeps loop-carried block parameters unboxed (`I64`, `F64`, `F32`, `Bool`) after inlining, scalar replacement, and abstract interpretation, pushing boxing to returns and cold exit stubs ([optimize.blood](src/opt/optimize.blood)). |
| **Scalar Replacement & Allocation Sinking** | **Graal Partial Escape Analysis (PEA)**, **LuaJIT 2** | Eliminates private keyword maps, small vectors, records and eligible closures. Deoptimization snapshots preserve their values and reconstruct shared references on exit ([optimize.blood](src/opt/optimize.blood), [runtime.blood](src/opt/runtime.blood)). |
| **Closed-World Devirtualization & Dependencies** | **Chez Jolt** (`--closed-world`), **Self / HotSpot / V8** code dependencies | Monomorphic protocol devirtualization and immutable record-field hoisting backed by revocable `VarDep`/`ProtocolDep`/`BuiltinDep`/`ShapeDep`/`ProtoDep` guards ([module.blood](src/opt/module.blood), [runtime.blood](src/opt/runtime.blood)). |
| **Machine LIR, Register Allocation & Verification** | **Wimmer & Franz (2010)**, **Cranelift** (`regalloc2` checker) | Constrained ARM64 LIR with fixed-register/clobber annotations and compare-branch fusion ([lir.blood](src/opt/lir.blood)), SSA linear scan with live-range splitting and cycle-breaking parallel copies ([regalloc.blood](src/opt/regalloc.blood)), checked by an independent symbolic verifier ([alloc_check.blood](src/opt/alloc_check.blood)). |
| **Direct Emission, Private ABI & Scoped Bridge** | **TPDE**, **Chez Scheme** | Direct single-pass ARM64 emission, private internal calling convention with direct `BL` self-recursion and cold out-of-line exit stubs ([abi.blood](src/opt/abi.blood), [arm64_emit.blood](src/opt/arm64_emit.blood)), statically verified scoped raw-pointer array/field binding (`verify_no_ptr_across_safepoints` in [verify.blood](src/opt/verify.blood)), and a math table matching `std.f64.*` ([math.blood](src/opt/math.blood), [pow.c](native/pow.c)). |

Tier 2 selects a scalar `pow` implementation when initializing the math table.
On ARM64 and x86-64 with FMA it uses the reduction and rounding steps from
Blood 0.0.26 for common positive bases. Inputs outside the fast path and
ambiguous rounding cases go to `std.f64.pow`. When upgrading Blood, compare
`std.pow_pos64_norm` with [pow.c](native/pow.c) and run
`blood test blood-jolt/src/ -k opt_abi_pow_matches_blood_bits --release`.
Regenerate the checked-in tables with `python3 blood-jolt/scripts/gen_pow_tables.py`
using Python 3.11 or newer.

### Deliberately Rejected Alternatives

- **Sea-of-Nodes** (V8 TurboFan, HotSpot C2, Graal): pointer-heavy graph scheduling and cache misses hurt compile latency and maintainability compared to a flat-array CFG (the same reason V8 moved to Turboshaft).
- **Pure trace JIT** (LuaJIT 2): strong on straight-line loops, but brittle on recursive/branching workloads; method + single-entry natural-loop regions cover both loops and recursion cleanly.
- **Heavy multi-pass Nanopass AST / LLVM pipelines**: orders of magnitude slower compile times than flat-array SSA + linear scan.
- **A separate Clojure frontend**: lifting already-verified `FnProto` bytecode avoids semantic drift against the Tier 0 VM.

## Embedded Clojure sources

The release build uses the checked-in generated module. To rebuild it from
the playground root, initialize the submodules and run:

```sh
git submodule update --init --recursive
bb blood-jolt/scripts/gen_embedded_stdlib.bb
git diff -- blood-jolt/src/comp/embedded_stdlib.blood
```

The generator reads the sibling Jolt subtree's standard library, compatibility
sources and vendored CLI, filesystem and process libraries. The 11 files under
`stdlib-overrides/` preserve the GPU and native code from the original Blood
Jolt checkout (`jolt-lang/jolt` at `e3b0ca279`) that differs from Jolt v0.8.37.
They take precedence over the same relative paths in `jolt/stdlib/`. When
updating the subtree, compare these files with the new release and remove
overrides that are now identical before regenerating.
