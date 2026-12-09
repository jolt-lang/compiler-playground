# `core.match` & sentinel-throw experiment

Self-contained correctness and performance harness for `org.clojure/core.match`
(and the optional Chez `call/1cc` `core.match-jolt` library) across Jolt and JVM Clojure.

## What's included

- `src/core_match_exp/workloads.clj` — 7 pattern-matching workloads (`fizzbuzz`,
  `simplify`, worst-case `backtrack`, `events` map router with `:only`/`:as`/`:guard`,
  `classify` with `:<<`, `sum-list` with `:seq`, and `full-demo`).
- `src/core_match_exp/measure.clj` — Follows the `oracle-workloads` stdin/stdout
  protocol (`workload-ready`, `prepare <id>`, `run` → `[checksum nanos]`) so load
  time and steady-state execution are timed separately and every sample's checksum
  is verified.
- `src/core_match_exp/verify.clj` — Equivalence tests, sentinel-throw edge cases,
  nesting-depth emission-size check, and adversarial compiler soundness tests
  (lazy-seq throws, `deftype` `equals`/`toString`/`valAt` throws, IIFEs, and
  non-throwable sentinels), each run 3,000× to cross Jolt's Tier-0 → Tier-1 tier-up.
- `libs/core.match-jolt/` — Optional Jolt-only drop-in (`jolt.core.match`) that
  replaces exception backtracking with Chez `call/1cc` and Jolt-tailored DAG
  optimizations (enabled via `-M:jolt-lib`).

## Commands

From the `compiler-playground` repository root:

```sh
# Run correctness & adversarial tests (JVM + Jolt with forced tier-up & JOLT_TRACE=1)
jolt experiments/core-match/run.clj --verify

# Benchmark Jolt (stock) vs Jolt (core.match-jolt) vs JVM Clojure
jolt experiments/core-match/run.clj --warmup 5 --samples 7 --launches 1

# A/B compare two Jolt builds (e.g., baseline vs a branch with compiler changes)
jolt experiments/core-match/run.clj --jolt jolt --jolt-b ../jolt/bin/jolt --warmup 5 --samples 7

# Record per-launch medians to CSV
jolt experiments/core-match/run.clj --warmup 5 --samples 7 --launches 3 --csv experiments/core-match/samples.csv
```

`run.clj` automatically picks `jolt/bin/jolt` from the local subtree if its
bootstrap seed is present, otherwise falls back to `jolt` on `PATH` (overridable
with `--jolt PATH`).
