# Generated Clojure workload

Seed 42, target 200000 nonblank lines, 400 per worker.
Generated 199135 lines across 448 workers.

The manifest records the enabled categories, each worker's methods and their call-site counts.

From this project directory, compare Jolt, JVM Clojure and Babashka.

```sh
jolt run.clj . 42 3
```

For a warmed benchmark, add `--warmup 3 --samples 7` to the runner command.

Individual implementations and the reference model can also run directly.

```sh
jolt -m workload.main 42 3
clojure -Srepro -M -m workload.main 42 3
bb -cp src -m workload.main 42 3
jolt oracle.clj 42 3
light-cljs --eval --source-root src --main workload.main 42 3
```

The arguments are input and iterations, both defaulting to 1.
