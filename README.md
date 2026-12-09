# compiler-playground

A playground for experimenting with the [Jolt](https://github.com/jolt-lang/jolt) compiler.

## Repository layout

- `jolt/` — Copy of [`jolt-lang/jolt`](https://github.com/jolt-lang/jolt) managed as a `git subtree`.
- `code-generators/oracle-workloads/` — Seeded Clojure workload generator with independent reference oracles (runs on `jolt`).
- `experiments/core-match/` — `core.match` & sentinel-throw correctness/adversarial tests and cross-runtime benchmark harness (with optional Chez `call/1cc` `core.match-jolt` comparison).
- `.gitmodules` — Root mirror of `jolt/.gitmodules` with `jolt/` path prefixes so `jolt/vendor/*` submodules initialize cleanly in this repository without modifying `jolt/.gitmodules`.

## Getting started

After cloning, initialize `jolt`'s vendored submodules:

```bash
git submodule update --init --recursive
```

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
