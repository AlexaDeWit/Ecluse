# Getting started

How to set up a development environment and run the inner loop. For the contribution *process*
(conventions, sign-off, AI policy), see [`CONTRIBUTING.md`](../CONTRIBUTING.md). For the test tiers
and coverage, see [Testing Strategy](testing.md).

## Local development

**Nix (with flakes) is a hard dependency.** The whole toolchain (GHC 9.10, Cabal, fourmolu, hlint,
Semgrep) comes from the dev shell, pinned by `flake.lock`. There is no supported system-level build.
Enter the shell with `nix develop` (or let `direnv` do it), then run the named `task` targets.
Ordinary targets do not enter Nix for you. From an ambient shell, use
`env -u IN_NIX_SHELL nix develop --command task <target>`.

Run `task --list` for the targets. The underlying commands live in
[`Taskfile.yml`](../Taskfile.yml), which local development and CI both use.

**Before you push,** run the tests for what you touched, then `task lint` and `task format`. CI is the
gate. `task check` is the full local run, and
[Checking a change locally](testing.md#checking-a-change-locally) says what it covers and when it is
worth it.

### Pinned build and checks (Nix)

`task build` / `task test` wrap `cabal` for the incremental inner loop. For a hermetic build from the
exact Nix-store closure (GHC and C libraries from `flake.lock`), use the Nix outputs:

| Task | Command |
|------|---------|
| Build the `ecluse` binary | `task nix-build` (`nix build`) → `./result/bin/ecluse` |
| Evaluate the flake and build its checks | `task nix-check` (`nix flake check`) |

`nix flake check` builds the `docs`, `freeze-sync`, and `amazonka-lockstep`
checks. The first builds library Haddock. The other two verify the dependency
locks described below. Test suites, formatting, and linting run through
separate `task` targets. The authoritative CI tiers and their
external-service requirements are in [Testing Strategy](testing.md#what-gates-and-what-doesnt).

> **Flakes only see git-tracked files.** `git add` new sources before `nix build` /
> `nix flake check`. Otherwise they're invisible, and a build that references them (via the cabal
> file) fails on the missing modules.

### Dependency locking

One version authority, two build paths:

| Path | Resolver | Lock |
|------|----------|------|
| Nix / hermetic build (the shipped artifact) | nixpkgs GHC 9.10 set + the flake overlay | `flake.lock` |
| `cabal` (dev shell + the CI gate) | Hackage, held to the same versions | `cabal.project.freeze`, generated from the Nix set |

`callCabal2nix` does not read `cabal.project` or `.freeze`. Instead `task freeze` generates the
freeze *from* the Nix package set, backed by the flake's `cabal-freeze` output. The cabal path
therefore resolves the exact dependency closure the shipped artifact is built from. The `freeze-sync`
flake check fails CI whenever the committed freeze drifts from the set. The `index-state` in
`cabal.project` caps the Hackage snapshot the solver may see. It only needs to contain every pinned
version, so advance it with `task bump-index-state` only when cabal reports a pinned version as
unknown. One source pin is held in two places. amazonka's are `amazonkaRev` in `flake.nix` and
its `source-repository-package` tag in `cabal.project`, and the `amazonka-lockstep` flake check
keeps them equal. The maintained json-stream fork lives under `json-stream/` and builds as a private Cabal library.
Its README records the upstream origin and licence. Frozen compatibility fixtures record the
historical implementations used to establish the parser contract.

Move the pins deliberately: run `nix flake update` (or merge Renovate's weekly `flake.lock` refresh),
then `task freeze`, and commit both together. When the weekly Renovate PR moves Haskell versions,
`freeze-sync` reds it, and a single `task freeze` commit on that branch completes the refresh.
Renovate widens the *bounds* in `ecluse.cabal`, only the few explicit `>= && <` ranges its manager
can parse. Versions themselves move only through the flake.

### Threat modelling tools

The default and CI shells include the released Saerskriven CLI, `saer`. Its locked
flake input follows Écluse's nixpkgs and flake-utils inputs. Saerskriven owns
the binary version, asset hashes, and Nix package definition.

The threat model is `threat-modelling/ecluse.yaml`, in Saerskriven's YAML format. The site
build renders the register and the data-flow diagram from it, so `task site-stub`
fails on a model Saerskriven cannot read. That render is also the CI check that the
pinned CLI runs.

```bash
nix develop --command saer validate threat-modelling/ecluse.yaml
```

The input pins a Saerskriven commit, not a release tag. A release tag's Nix package still
installs the previous release's binary. Saerskriven's packaging commit after the tag moves it to
the new binary. To take a new release, point the input's URL at that packaging commit, run
`nix flake update saerskriven`, and review `flake.lock` in a PR. Run `task site-stub` to test the
new CLI against the model.
[Saerskriven's Nix guide](https://github.com/AlexaDeWit/Saerskriven/blob/main/docs/nix.md)
records the upstream release update process and platform execution coverage.

### Worktrees

Give each branch you work on at the same time its own git worktree, and each agent when several share
a machine. HLS keys its `hiedb` database by workspace path, so two sessions in one checkout contend on
a single database and stall each other.

| Command | Effect |
|---|---|
| `task new-worktree BRANCH=<branch>` | Creates the worktree and starts a `task build` in the background, so that HLS finds its interface files on disk |
| `task rm-worktree BRANCH=<branch>` | Removes the worktree and its HLS index, and keeps the branch |
| `task worktree-clean` | Removes the indexes that hand-removed worktrees left behind |

Each index is about 1 GB, and cabal keeps it outside the checkout under the hie-bios cache, so a bare
`git worktree remove` leaves it on disk. The new branch starts from `origin/main`. In a clone of your
fork, run `git fetch <remote>` for the remote that names this repository, then pass
`BASE=<remote>/main`. Space out the creations, because parallel cold builds compete for the CPU, and run `task build` again after a rebase. A worktree that needs neither HLS nor a local
build can be a plain `git worktree add`.

### HLS over MCP

[`.mcp.json`](../.mcp.json) starts `agent-lsp`, which gives an agent the Haskell Language Server:
go to definition across re-exports, find references, and the type at a point. These are more precise
than `grep` over this codebase's qualified imports. Call `start_lsp` first, with `root_dir` set to the
worktree root. A worktree's `.git` is a file, so without `root_dir` the bridge drops to single-file
mode and HLS reports "Could not find module ...". Some harnesses defer MCP tools, which then have to be
loaded before the first call.

---

## Codebase layout

[`docs/style.md`](style.md) → "Module organisation" holds the *principles*: types with their
functions, one `Ecluse.<Area>` namespace per area, and when a `.Types` split is justified. This
section records the current layout and one project-specific pattern.

- **Three application libraries behind one `ecluse.cabal`.** `ecluse-core` (`core/src`,
  `Ecluse.Core.*`) owns the capability core. `ecluse-runtime` (`runtime/src`, `Ecluse.Runtime.*`)
  owns runtime adapters such as cloud clients, telemetry, logging, and server hosting.
  `ecluse` (`src`, `Ecluse.*`) owns configuration and composes those capabilities into executable
  roles. `app/Main.hs` is the executable entry point. Tool and test-support libraries are separate
  from these three application libraries. The core unit suite cannot depend on the application
  library. See
  [README, Project structure](../README.md#project-structure).
- **Handles are records of functions, selected at one composition root.** A swappable backend
  (registry protocol, mirror queue, credential provider) is a record whose fields are functions: the
  *Handle pattern*. A per-backend smart constructor builds it, such as
  `newSqsQueue`. Adding a backend means a new constructor behind the
  *existing* record, wired into the single composition root, never provider selection smeared across
  call sites. See
  [Cloud backends](architecture/cloud-backends.md#cloud-backends).

For the module list, read the [published Haddock](https://ecluse-proxy.com/api/) module index and the
root [`Ecluse`](../src/Ecluse.hs) synopsis. Tests mirror this hierarchy (e.g.
`Ecluse.Core.Rules` → `core/test/unit/Ecluse/Core/RulesSpec.hs`).
