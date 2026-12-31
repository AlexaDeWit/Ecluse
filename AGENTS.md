# Agent Instructions

This file is the small, always-loaded constitution for any agent working on Écluse, whoever it works
for. The contribution rules are the same as for people, and they live in
[`CONTRIBUTING.md`](CONTRIBUTING.md). The repository is durable memory: load detailed guidance only
when the task needs it. See
[`.agents/context-management.md`](.agents/context-management.md) for the context-routing procedure.

## Start here

- **Always read [`README.md`](README.md) first**. It describes the current architecture, design
  decisions, and module responsibilities.
- Identify the task type and its authoritative source before reading further. Do not preload the
  whole process and design canon.
- The design documents describe the target. Git, the implementation, and the issue tracker
  describe what has shipped. Reconcile the two. Neither is interchangeable with the other.
- **Ask, don't guess**. Look in the existing documents first. When a requirement is still ambiguous,
  missing, or contradictory, stop and ask the person you work for, or on the issue, instead of
  inventing a way through it. Never make up a config key, path, value, or API behaviour: check it with
  `hoogle`, the source, or the library's documentation.
- **Agree the approach before you build**. A change that is neither small nor already scoped needs its
  approach agreed on the issue first ([CONTRIBUTING, Issues](CONTRIBUTING.md#issues)).

| Work | Read next |
|---|---|
| Implement or change Haskell | Active issue, relevant architecture section, [`docs/style.md`](docs/style.md), then applicable sections of [`docs/haddock.md`](docs/haddock.md) |
| Change architecture or module boundaries | [`docs/architecture.md`](docs/architecture.md) and only the linked concern documents affected |
| Change operator behaviour or configuration | [`web/content/docs/`](web/content/docs/), [`config/default.yaml`](config/default.yaml), and the relevant architecture document |
| Add or change tests | Applicable sections of [`docs/testing.md`](docs/testing.md) |
| Add an ecosystem | [`docs/adding-an-ecosystem.md`](docs/adding-an-ecosystem.md), [`docs/architecture/registry-model.md`, Registry abstraction](docs/architecture/registry-model.md#registry-abstraction), then [`docs/testing.md`, One pattern for every ecosystem](docs/testing.md#one-pattern-for-every-ecosystem) and the onboarding checklist after it |
| Build, debug, or navigate Haskell | Applicable sections of [`docs/getting-started.md`](docs/getting-started.md) |
| Change CI, releases, supply chain, or security tooling | [`CONTRIBUTING.md`](CONTRIBUTING.md) and the relevant testing or release-supply-chain sections |
| Write an issue, commit or open a PR | [`CONTRIBUTING.md`](CONTRIBUTING.md) and the PR template |

## Documentation policy

- Read architecture documents before structural changes, and update documentation in the same PR
  whenever behaviour, architecture, public interfaces, or configuration changes.
- One fact, one home. The operator manual is [`web/content/docs/`](web/content/docs/), which the
  site renders at <https://ecluse-proxy.com/docs/>, and
  [`config/default.yaml`](config/default.yaml) is the configuration reference: every key, its
  default, and its meaning live there as comments. `docs/architecture/` owns the *why*. A section
  there earns its place only by answering an operator or adoption question. Contributors read the
  code and the Haddock, so never re-home cut prose in either.
- Update the Project structure table in `README.md` when a change adds a top-level area or moves a
  responsibility between areas. A module's own purpose belongs in its Haddock header, not in the
  README.
- A change an operator must act on, or would notice after an update, adds its line to the
  next-release section of [`web/content/docs/upgrade.md`](web/content/docs/upgrade.md).

## Project structure and code conventions

- The layout is in [`README.md`, Project structure](README.md#project-structure). A spec module is
  the tested module's full name with `Spec` appended, and its file sits at the tested module's path
  under the suite's source directory: `core/src/Ecluse/Core/Cve/Slot.hs` is tested by
  `core/test/unit/Ecluse/Core/Cve/SlotSpec.hs`, module `Ecluse.Core.Cve.SlotSpec`. A suite outside
  the unit tier puts its tier token before `Spec`: `IntegrationSpec`, `E2ESpec`, `SmokeSpec`,
  `ResidencySpec`.
- Follow [`docs/style.md`](docs/style.md) for Haskell and [`docs/haddock.md`](docs/haddock.md) for
  Haddock. Organise vertically by capability. Keep effects at the application edge.
- Write prose, comments, commits, and PRs in Canadian English (`behaviour`, `colour`, `licence` as a
  noun, `-ise` endings). Do not rewrite a human contributor's spelling. The prose register and its
  structure rules are in [`docs/prose.md`](docs/prose.md).
- State a decision by what holds and why, never by who made it, when, or which option it was
  ([CONTRIBUTING, Recording decisions](CONTRIBUTING.md#recording-decisions)). Nothing from your
  session, a review round, or a chat belongs in the repository unless it stands on its own.
- **Workspace hygiene:** keep temporary scratch files in `scratchpad/`, never loose in the tree.
  Review staged files before committing, rather than running `git add -A`.

## Build and tooling

- Nix with flakes is mandatory in every environment, hosted agents included. There is no Nix-less
  path ([README, Development](README.md#development)). Run work through `task` inside the flake.
  When the ambient shell may be stale, invoke it as:

  ```bash
  env -u IN_NIX_SHELL nix develop --command task <target>
  ```

- `task --list` discovers targets. What `task check` and `task gate` run, what only CI runs, and
  how the container-backed suites are scoped and cleaned up are in
  [`docs/testing.md`](docs/testing.md). Never ignore a failing exit code. CI is the authoritative
  gate.
- Agents that share a machine each work in their own worktree: `task new-worktree BRANCH=<branch>` to
  create, `task rm-worktree BRANCH=<branch>` to retire
  ([Getting started, Worktrees](docs/getting-started.md#worktrees)).
- Automation scripts are Bash in `scripts/`
  ([CONTRIBUTING, Automation scripting](CONTRIBUTING.md#automation-scripting)).
- Use `hoogle`, HLS, `cabal-plan`, and `ghcid` to discover types and behaviour instead of guessing.
  Start the HLS MCP bridge with the worktree root before semantic requests
  ([Getting started, HLS over MCP](docs/getting-started.md#hls-over-mcp)).

## CI, security, and repository gates

- The CI workflow and tier semantics live in [`docs/testing.md`](docs/testing.md). The terminal
  `gate` job is one of the three contexts the ruleset requires
  ([Gating jobs and required contexts](docs/testing.md#gating-jobs-and-required-contexts)).
- The repository rules (SHA-pinned Actions, injection-free workflows, no Semgrep or Stan ignores
  without a maintainer's approval, SPDX headers, Mermaid diagrams) are in
  [CONTRIBUTING, Repository requirements](CONTRIBUTING.md#repository-requirements).
- Keep the threat model in `threat-modelling/ecluse.yaml`. Do not create a competing prose risk
  register.
- The version authority is `ecluse.cabal`'s `version:` field ([`VERSIONING.md`](VERSIONING.md)).
- Every commit is Conventional-Commit formatted, GPG-signed, DCO-signed off by the human author, whose
  certification it is, and discloses non-trivial AI help with `Assisted-by:` (not
  `Co-Authored-By:`). The commands and the recovery for a red DCO check are in
  [CONTRIBUTING, DCO](CONTRIBUTING.md#developer-certificate-of-origin-dco).

## Personal configuration

- Skills, personal instructions and the way someone organises their own agents live outside this
  repository. What is written here is about Écluse, and holds for every contributor.
- `CLAUDE.md` (an `@AGENTS.md` import) exists only to point that harness at this file. Keep shared
  guidance here, never in per-agent files.

## Context discipline

- Keep stable rules in files and volatile decisions in the current task or compaction summary. The
  context layers, the per-phase retrieval table, and the compaction contract are in
  [`.agents/context-management.md`](.agents/context-management.md).
- A cold session orients by retrieval, and one that resumes after compaction starts from its
  checkpoint instead. The startup procedure for both is in
  [`.agents/context-management.md`](.agents/context-management.md). Never run both for one startup.
