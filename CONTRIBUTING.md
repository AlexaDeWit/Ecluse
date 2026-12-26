# Contributing

How we work on Écluse (package `ecluse`): the contribution process and the repository's
requirements. This file is policy. The practical guides live alongside it:

- **Set up and build**: [Getting Started](docs/getting-started.md).
- **Testing and CI**: [Testing Strategy](docs/testing.md) covers the tiers, what gates, and
  coverage.
- **Code style**: [`docs/style.md`](docs/style.md). Documentation:
  [`docs/haddock.md`](docs/haddock.md). Prose: [`docs/prose.md`](docs/prose.md).
- **Design**: [`docs/architecture.md`](docs/architecture.md).
- **A new ecosystem**: [Adding an ecosystem](docs/adding-an-ecosystem.md) gives the full lifecycle,
  shared capabilities, native responsibilities, and completion criteria.
- **Agent instructions**: [`AGENTS.md`](AGENTS.md).

## Working language

Write issues and discussion in **English**, so the next person with the same problem can find
them. Rough English is welcome, and so is your own language run through a translator. If English
is a real barrier, I also read **French** and **Swedish**. Source code, identifiers, comments, and
commit messages stay in English.

## Automation scripting

Task owns the sequence of builds, preparation, execution, audits, and publication.
Keep this sequence visible in [`Taskfile.yml`](Taskfile.yml) and its included files under [`taskfiles/`](taskfiles/).
Workflows allocate runners, set prerequisites, and transport artifacts, then call named Task targets.

Haskell owns typed identities, artifact schemas, digests, qualification rules, and report transactions.
Bash helpers in [`scripts/`](scripts/) handle OS operations such as Docker, cgroups, locks, process cancellation, and HPC conversion.
Do not add a Bash dispatcher for a sequence that Task can express.
Use `#!/usr/bin/env bash` and `set -euo pipefail` for executable helpers.
Scripts must pass `shellcheck` (`task lint-scripts`).
A new build dependency on another language needs a stated reason.

## Releases

Releases are maintainer territory. The step-by-step procedure is the
[release runbook](runbooks/release.md); the design behind it lives in
[Release and supply-chain operations](docs/architecture/release-supply-chain.md). Consumers
verify an image per the [README](README.md#verifying-the-image).

## AI-assisted contributions

AI-assisted work is welcome, but the bar does not change. **You are the author. You must
understand and be able to explain every line. The contribution must be worth more than the time
it takes to review.** We close low-effort, unreviewed AI output ("slop").

- **Disclose non-trivial AI use**. Editor autocomplete needs no disclosure. AI-generated or
  substantially AI-shaped code, prose, or commits do. Add an `Assisted-by:` git trailer that names
  the tool, for example `Assisted-by: <Agent Name> (<Vendor>)`, and mention it in the PR. The
  trailer records a tool that helped. You remain the sole author, so it is **not**
  `Co-authored-by:`.
- **Verify before you file**. Never open an issue that an AI produced and you have not reproduced
  yourself. This matters most for a vulnerability report (see [`SECURITY.md`](SECURITY.md)).

## Developer Certificate of Origin (DCO)

Écluse is, and will remain, free and open-source software. We accept contributions under the
**[Developer Certificate of Origin](DCO)** (DCO, v1.1). It is a lightweight per-commit affirmation
that you have the right to submit your work under the project's [MIT licence](LICENSE). We chose
the DCO over a Contributor Licence Agreement on purpose. It asks you only to certify provenance.
It grants the project no power to relicense or close the code, so Écluse stays permanently FOSS.

**Sign off every commit**. `git commit -s` (or `--signoff`) appends a `Signed-off-by` trailer from
your git identity. It certifies that you wrote the change, or have the right to submit it, and it
becomes a permanent public record:

```
Signed-off-by: Your Name <you@example.com>
```

- **Every commit in a PR** needs a `Signed-off-by` that matches its author.
- It is **separate from the GPG signature**. `-S` proves who committed. `-s` certifies your right
  to contribute. Use both: `git commit -S -s`.
- **We squash-merge, and the squash commit's message is the PR title and description**, so write
  the description for main's history. Sign off every branch commit all the same: the DCO check
  verifies each one, and GitHub adds the merger's `Signed-off-by` to the squash commit. Editing the
  PR description does not sign your commits.
- **Let `-s` write the trailer.** It derives the name and email from your git identity, and the
  DCO check compares the trailer against the commit author. A hand-written line drifts.
- **Forgot one?** `git commit --amend -s --no-edit` fixes the last commit.
  `git rebase --signoff main` signs off a whole branch. Without interactive rebase (agent
  harnesses), re-create each branch commit with `git commit-tree -S`, keeping its tree and
  correcting the trailers, and move the branch ref to the new tip. Confirm `git diff` against the
  old tip is empty, then force-push the feature branch. Never force-push `main`.

## Pull requests

Open as a draft while work or review is moving, and mark it ready when it is not. The template is
[`.github/PULL_REQUEST_TEMPLATE.md`](.github/PULL_REQUEST_TEMPLATE.md): three headings, **What**
(the goal), **Why** (the motivation), and **Consequences** (operator-visible changes, deviations,
trade-offs, one sentence each; the section goes when there are none), plus a one-line
AI-assistance disclosure. Readable in seconds. There is no checklist on purpose: CI enforces
its items, and a body should not restate a gate.

Pipe the body through stdin (`gh pr create --draft --body-file -`, and `gh pr edit --body-file -`
to update it), or use a gitignored scratch file with a branch-scoped name
(`scratchpad/pr-body-<branch>.md`). Never a file at the repository root: concurrent agents and
worktrees collide on it, and it gets staged by accident.

**What** and **Why** are the part worth effort. A reviewer reads them before the diff, so write
them so someone who has not opened the diff understands the change on its own. Two to five
sentences between them: what changed and why, in words a sharp colleague on another team follows.
For a security or behaviour change, say who could do what before and what holds now. Name a
deliberate trade-off in one sentence under **Consequences** if there was one. End with
`Closes #NNN` when the PR completes its issue.

Rules for the body:

- Lead with the point: what a reviewer or operator gains or is protected from. The mechanism comes
  second, and only as far as the diff does not already show it. No play-by-play of files.
- Short paragraphs. A bullet list only when enumerating cases. No headings beyond the template's
  three, and no bold lead-ins.
- The body never carries inventories, counts, tables, or per-round appendices. Audit detail (what
  was trimmed, why an over-cap comment stayed, an error-message change) lives in the commit message
  of the change that did it. A review round rewrites the body only when the goal or a consequence
  changed. It never appends.
- The floor in [`docs/prose.md`](docs/prose.md) applies (plain words, Canadian spelling, no em- or
  en-dashes, no filler adjectives).

### The same change, written twice

The rules above are easier to apply against an example than against a list. Both bodies below
describe one change: the serve path stopped forwarding upstream credential headers to clients.

Verbose. It narrates the diff, so a reviewer learns the file layout before they learn the risk:

> This pull request introduces a comprehensive fix to the serving layer. First, in
> `Ecluse.Server.Serve` we add a new `scrubUpstreamHeaders` helper, which iterates over the
> response header list and carefully removes any header whose name appears in the
> `credentialHeaders` set. We then thread this helper through both `respondPackument` and
> `respondTarball`, each of which previously passed the upstream response headers directly through
> to the client without any filtering. We also add a robust new test module,
> `Ecluse.Server.ServeSpec`, with four test cases that thoroughly verify each of the affected code
> paths behaves correctly under a variety of conditions.

Concise. It leads with the exposure, states what holds now, and trusts the diff for the rest:

> An upstream registry that set `Authorization` or `Set-Cookie` on a response had those headers
> forwarded verbatim to the client, so a client could receive the mirror's own upstream credential.
>
> The serve path now drops credential headers before it responds. The packument and tarball routes
> share one list, so a route added later cannot miss it by accident.
>
> Closes #123

The second is shorter, but that is a side effect. It is better because a reviewer finishes the
first sentence knowing what was wrong, and finishes the second knowing what to check in the diff.
The first tells them which functions changed, which the diff already shows.

## Repository requirements

- **Use [Conventional Commits](https://www.conventionalcommits.org/)**. Subjects are
  `type(scope): summary`. `type` is one of `feat`, `fix`, `docs`, `chore`, `ci`, `refactor`,
  `test`, `build`, `perf`. The scope is optional. Keep the summary short and imperative.
- **Commits are GPG-signed and DCO signed off** (see above). Disclose non-trivial AI assistance
  with an `Assisted-by:` trailer.
- **Every Haskell source file carries an SPDX licence header**. `task spdx-fix` stamps it
  ([docs/style.md](docs/style.md#14-licence-headers)).
- **Pin every GitHub Action to a full commit SHA**, never a tag, with the version in a trailing
  comment. Renovate bumps them. The one exception is `release.yml`'s call to `publish.yml@main`,
  whose branch is what image verification checks.
- **Keep workflows injection-free**. Never interpolate untrusted `${{ github.event.* }}` or
  `${{ github.head_ref }}` into `run:` blocks. Pass them through `env:` or intermediate files.
- **Semgrep and Stan ignores require the repo owner's approval**. Do not add `.semgrepignore`
  entries, `nosemgrep` comments, or Stan `[[ignore]]` entries on your own.
- **Reuse the system diagrams from the threat model.** The site build generates the SVGs.
  Run `task diagrams` in the flake to render them locally. Do not commit generated images.
  Repository Markdown links to the relevant diagram sections on the site.
  Contributor workflow diagrams can use Mermaid. Never use ASCII or box-drawing art.
  [The prose guide](docs/prose.md#diagrams) describes the sources and rendering.
