# compiler-playground

A playground for experimenting with [Jolt](https://github.com/jolt-lang/jolt),
[light-cljs](https://github.com/isaksky/light-cljs) and their shared compiler code.

## Repository layout

- `jolt/` — Copy of [`jolt-lang/jolt`](https://github.com/jolt-lang/jolt) managed as a `git subtree`.
- [`blood-jolt/`](blood-jolt/README.md) — Blood compiler and VM, imported from the Jolt spike at `e3b0ca279` with its project history.
- [`katamari/`](katamari/README.md) — Portable reader, runtime primitives and [optional type contracts](katamari/README.md#checking-a-function) for both Blood compilers. The [differential probes and benchmarks](benchmarks/katamari-types/README.md) exercise both targets.
- [`light-cljs/`](light-cljs/README.md) — ClojureScript compiler, embedded JavaScript VM and browser compilers, synced with the standalone repository.
- [`code-generators/generated-project/`](code-generators/generated-project/README.md) — Profiled Clojure workloads, independent oracles, reload and watch-stream checks.
- [`benchmarks/`](benchmarks/blood-gate/README.md) — Comparisons against Chez Jolt and a pinned Blood Jolt baseline.
- `code-generators/oracle-workloads/` — Seeded Clojure workload generator with independent reference oracles (runs on `jolt`).
- `experiments/core-match/` — `core.match` & sentinel-throw correctness/adversarial tests and cross-runtime benchmark harness (with optional Chez `call/1cc` `core.match-jolt` comparison).
- `.gitmodules` — Root mirror of `jolt/.gitmodules` with `jolt/` path prefixes so `jolt/vendor/*` submodules initialize cleanly in this repository without modifying `jolt/.gitmodules`.

## Getting started

After cloning, initialize `jolt`'s vendored submodules:

```bash
git submodule update --init --recursive
```

### Blood workspace

Install Blood 0.0.26, Clang 16+ and `jq`. Blood Jolt also needs libffi
(`libffi-dev` on Ubuntu, included with the macOS Command Line Tools).
Run these commands from the playground root. The workspace manifest and
lockfile cover both compilers and their shared packages.

```sh
make bloodlint
make katamari-test
make bloodtest
make light-cljs-test
make katamari-smoke
target/blood-jolt/jolt -e '(+ 1 (* 2 3))'
light-cljs/target/light-cljs -e '(mapv inc [1 2 3])'
```

`make katamari-smoke` builds both CLIs and runs a shared
[`.cljc` fixture](ci/katamari.cljc). To build just one, use `make bloodbuild`
or `make light-cljs-build`. With Babashka, Node 26 and `wasm-ld` installed,
`make light-cljs-wasm` builds and checks Playground and Scripter.

For differential checks, install Babashka and put Chez Jolt on your path.
Run `bb code-generators/generated-project/test.bb --chez jolt --blood target/blood-jolt/jolt`.
See the [performance gate guide](benchmarks/blood-gate/README.md) for the
additional baseline compiler and timing checks.

## Syncing light-cljs

Run [the sync helper](ci/light-cljs-sync.bb) from the playground root
with Babashka and a version of Git that supports `merge-tree --write-tree`.
It reads committed files at HEAD. Imports and exports create local branches
without switching branches, staging changes or pushing. Pick a fresh branch
name for each run.

| Playground | Standalone light-cljs |
| --- | --- |
| `light-cljs/` contents | Repository root |
| `katamari/` | `katamari/` |
| `ci/light-cljs/workspace.blood` and `ci/light-cljs/package.lock` | Root workspace and lockfile |

Both workspaces find Katamari by package name. Keep the standalone
manifests in sync when dependencies change. A plain subtree split would
leave out Katamari and the manifests. A plain subtree pull would put them
under `light-cljs/` here.

[The upstream pin](ci/light-cljs/upstream) records the last imported
commit on light-cljs master. Fetch master before syncing. The whole
compiler tree syncs in both directions, including moves and deletions
under `benchmarks/`.

### Import upstream changes

```sh
git fetch --no-tags https://github.com/isaksky/light-cljs.git master
bb ci/light-cljs-sync.bb import FETCH_HEAD integrate-light-cljs
git diff --stat HEAD integrate-light-cljs
```

Git merges the two standalone trees against their common ancestor.
The helper maps the result back and updates the pin on the new branch.
On conflict it prints the paths and creates no branch. Reconcile the
conflicting edits on an integration branch and retry. Review and test
the result before merging it into the playground. Include both compilers
in testing whenever Katamari changes.

### Export a snapshot for an upstream PR

First integrate any newer upstream work and switch to the resulting
playground commit. Then run the following commands.

```sh
bb ci/light-cljs-sync.bb export light-cljs-pr
git diff --stat "$(cat ci/light-cljs/upstream)" light-cljs-pr
```

The export is one commit based on the pin, or the pin itself if unchanged.
It contains no playground history. After upstream merges the PR, import
master again to record the new baseline. If you kept working during review,
import from the playground commit you exported and then integrate that
branch with your newer work.

To check the standalone build without fetching history or creating a branch,
run the command below.

`git archive -o light-cljs.tar "$(bb ci/light-cljs-sync.bb tree)"`.

## Working with the `jolt` subtree

Configure the `jolt` remote once per clone (skipping upstream tags so they don't mix with this repo's tags):

```bash
git remote add jolt https://github.com/jolt-lang/jolt.git
git config remote.jolt.tagOpt --no-tags
```

### Pull upstream changes from `jolt`

```bash
git fetch jolt main
git subtree pull --prefix=jolt jolt main --squash
git submodule update --init --recursive
```

If upstream adds or renames a submodule in `jolt/.gitmodules`, mirror that entry in the root `.gitmodules` with the `jolt/` prefix.

### Transfer changes back to `jolt`

Keep commits touching `jolt/` self-contained, then push a split branch to `jolt`:

```bash
git fetch jolt main
git subtree push --prefix=jolt jolt <branch-name>
```

Because the mirrored `.gitmodules` lives at the repository root (outside `jolt/`), it is excluded from `git subtree split`/`push`, while `jolt/.gitmodules` and `jolt/vendor/*` gitlinks transfer cleanly.

## License

Licensed under the [Eclipse Public License 2.0](LICENSE). Third-party components under `jolt/` retain their respective licenses (see [jolt/NOTICE](jolt/NOTICE)).
