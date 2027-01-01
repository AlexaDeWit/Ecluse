# Contributing

How we work on Écluse (package `ecluse`): the contribution process and the repository's
requirements. This file is policy, and it is the same for everyone who contributes and for any
agent that works for them. The practical guides live alongside it:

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

## Issues

An issue describes a problem, and a pull request ships the work that remedies it. An issue's state
is the status of its work, a milestone groups issues, and a `Depends on #N` line in the body orders
them.

**Agree the approach before you build.** For anything larger than a small or already-scoped fix,
write the approach on the issue (strategy, files, notable trade-offs) and get a maintainer's
agreement before you write code. That costs less than reworking a finished change.

**Ask, don't guess.** Ask on the issue when a requirement is ambiguous, missing or contradictory, when
it proves infeasible or much costlier than it looked, when a design assumption turns out false, or
when a security or correctness trade-off has no clear right answer. Give the context, two or three
options, and the one you recommend. An open question that blocks the work can be an issue of its own,
which a maintainer labels `needs-decision`.

Work too large for one pull request becomes several issues:

- Each issue covers one coherent capability, sized for a pull request that a reviewer can read in
  one sitting. It carries acceptance criteria that name the architecture sections they rest on, the
  test tiers it owes, its file scope, and its dependencies.
- Build the thinnest end-to-end path first, then layer capabilities onto it.
- Define a [handle](docs/getting-started.md#codebase-layout) before its consumers, so that later
  work builds against an interface.
- Where several changes feed one consumer, specify the types that cross that boundary first.
  Otherwise the consumer has to fit whatever each producer happens to emit. The
  [decision and served surfaces](docs/architecture/registry-model.md#decision-surface-vs-served-surface)
  are such a boundary.

## Recording decisions

State what holds and why, so that nobody needs the conversation behind it. This applies to
documents, code comments, test names, issues and pull requests.

- Give a decision on its own merits: the rule, the reason, and the cost it accepts. Leave out who
  decided, when, and which of several options it was. "Écluse follows this one redirect, because
  CodeArtifact answers a file download with it" can be checked and argued with. "Option B was
  approved in December" cannot.
- Record it where its reader looks: in the document that owns the subject, or in the issue's
  description while the work is open. When a decision changes, edit the description or ask a maintainer
  to, so that it never carries a question already answered. A comment thread is discussion, never the
  record.
- A measurement keeps its date and its source, because both limit what it proves.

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
  verifies each one, and the squash commit carries the sign-offs that its branch commits have.
  Merging adds none, and editing the PR description does not sign your commits.
- **Let `-s` write the trailer.** It derives the name and email from your git identity, and the
  DCO check compares the trailer against the commit author. A hand-written line drifts.
- **Forgot one?** `git commit --amend -S -s --no-edit` fixes the last commit.
  `git rebase --signoff -S main` signs off a whole branch. When every commit on it is yours but a tool
  is recorded as the author, set your own name and email in git and run
  `git rebase --exec 'git commit --amend --reset-author -S -s --no-edit' main`. Without interactive
  rebase (agent harnesses), re-create each branch commit with `git commit-tree -S`, keeping its tree
  and correcting the trailers, and move the branch ref to the new tip. Confirm that only `main`'s own
  changes separate the old tip from the new, then force-push the feature branch. Never force-push
  `main`.

## Pull requests

Every change lands through a pull request, and a maintainer reviews and merges it.

- **Keep it small.** One concern, which a reviewer can read in one sitting. Changes stay within the
  issue's file scope, and touching another file needs a reason in the description. Prefer
  independent pull requests to a stack.
- **Look for overlap first.** Check the open pull requests for one on the same issue before you
  start. When an overlapping change merges, rebase and remove every hunk that both carried.
- **Open as a draft while you are still changing it.** Mark it ready when the
  [definition of done](#definition-of-done) holds on its head commit, and you have read it once
  against [what review checks](#what-review-checks).
- **Put each review fix in its own commit**, so that a reviewer can read it alone.
- **Mind the branch name in this repository.** [`prune-branches.sh`](scripts/prune-branches.sh) deletes
  finished branches weekly once its repository variable is set. An `experiment/`, `probe/` or `check/`
  branch counts as finished after 14 days without a push, unless a pull request says otherwise. The
  prefix `keep/` spares one.

The template is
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
`Closes #NNN` when the PR completes its issue. The keyword is a cross-reference here, because
closing by keyword is off: a maintainer closes the issue after the merge, once its acceptance
criteria are met.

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

### Definition of done

A pull request is ready for review when all of this holds on its head commit:

- Every acceptance criterion of the issue is met, and a deterministic, gating test (unit or
  integration) backs each one. [A smoke test never stands in for one](docs/testing.md#what-gates-and-what-doesnt).
- The `CI gate` check is green ([what it covers](docs/testing.md#gating-jobs-and-required-contexts)).
- Tests cover the branches you can foresee, by intent.
- Nothing is left half done or hidden: no `TODO`, `undefined` or stub, no test weakened or skipped
  to reach green, and every known limitation stated.
- Comments follow [`docs/haddock.md`](docs/haddock.md), its length caps included.
- The documentation is updated in the same pull request, as the
  [documentation policy](AGENTS.md#documentation-policy) asks.
- The [repository requirements](#repository-requirements) are met, and generated files come from
  their tool, never from a hand edit.
- A change to npm serving or fetching (the serve path or the worker's back-fill) comes with the
  [performance evidence](docs/testing.md#performance-evidence-for-a-serving-change), and a change to
  dependencies or the image with a [vulnerability scan](docs/testing.md#jobs-that-do-not-gate). Both
  start with a workflow dispatch, which takes write access. Without it, say in the description that
  they are owed.

### What review checks

A green gate proves that the change builds and passes its tests. It says nothing about whether the
change meets its issue, reads well or is safe, so every pull request is also reviewed for that. The
reviewer works from the issue, the diff and these documents, and goes by evidence, not by the
author's account.

- **Requirements:** each acceptance criterion and its test, nothing dropped from the issue's scope,
  and nothing beyond it without a reason.
- **Code:** idiomatic and total, per [`docs/style.md`](docs/style.md).
- **Security:** input parsing, the deny-by-default invariants, and injection-free workflows. Parsers,
  identifier canonicalisation, the credential path, rule precedence and egress get the closest look,
  because a regression there costs the most.
- **Tests:** the required properties are present, such as deny precedence in the rules engine, and no
  assertion is a tautology.
- **Comments:** the contract and the why, never project or issue narration. Length is counted against
  the caps in [`docs/haddock.md`](docs/haddock.md#3-how-much-to-document-and-what-to-skip).

A critical finding blocks the merge.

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
- **Semgrep and Stan ignores require a maintainer's approval**. Do not add `.semgrepignore`
  entries, `nosemgrep` comments, or Stan `[[ignore]]` entries on your own.
- **Reuse the system diagrams from the threat model.** The site build generates the SVGs.
  Run `task diagrams` in the flake to render them locally. Do not commit generated images.
  Repository Markdown links to the relevant diagram sections on the site.
  Contributor workflow diagrams can use Mermaid. Never use ASCII or box-drawing art.
  [The prose guide](docs/prose.md#diagrams) describes the sources and rendering.
