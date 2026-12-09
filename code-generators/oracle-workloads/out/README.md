# Generated oracle workloads

Checked-in outputs produced by [../generate.clj](../generate.clj) from the manifest in [../workloads.json](../workloads.json).

Each subdirectory is a self-contained project with its own `README.md`, `deps.edn`, `src/`, `model.edn`, `manifest.edn` (recording `:generator-options` and `:generator-sha256`), `oracle.clj`, `run.clj`, and `measure.clj`.

## Regenerating

From the repository root:

```sh
# Regenerate all workloads declared in workloads.json
jolt code-generators/oracle-workloads/sync.clj

# Regenerate a single named workload
jolt code-generators/oracle-workloads/sync.clj clj200k

# List configured workloads
jolt code-generators/oracle-workloads/sync.clj --list
```

To add or change a checked-in workload, edit [../workloads.json](../workloads.json) and re-run `sync.clj`.
