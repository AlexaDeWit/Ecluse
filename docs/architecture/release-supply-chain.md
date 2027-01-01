# Release and supply-chain operations

> Part of the [Écluse architecture overview](../architecture.md).

How Écluse is built into a container image, published, attested, and scanned. This document is the
operational detail behind [`CONTRIBUTING.md`](../../CONTRIBUTING.md), which holds the
contributor-facing summary and the `task` targets. The consumer-side verify recipe is in the
[README](../../README.md#verifying-the-image). The threat model
[draws this pipeline](https://ecluse-proxy.com/docs/threat-model/#building-and-releasing-ecluse) and
records its threats, their controls and what stays open.

## Releases and container image

Écluse ships as an OCI image that Nix builds (`dockerTools.buildLayeredImage`, see
[`flake.nix`](../../flake.nix)), not a Dockerfile. The image holds the `ecluse` executable, its
runtime closure, and CA certificates: no shell, no package manager, and none of the repository's
development tools. It runs non-root (uid 65532). The flake's lock file pins its inputs. Build it
locally with `task docker-build`, which writes `./result`, a `docker-archive`.

`ecluse` is the only program of its own that the image holds. Library packages in the runtime
closure keep the programs that nixpkgs puts in their own store paths, such as glibc's `getconf`
helpers and the `numactl` tools beside libnuma.

Every image build runs [`image-archive.sh`](../../scripts/image-archive.sh), which refuses a
redundant Écluse program. A program is a file or link under a `bin`, `sbin`, or `libexec`
directory. The image must hold `bin/ecluse` in exactly one `ecluse-<version>` store path. That
store path must hold no other program, and the image's root must hold none but its `/bin/ecluse`
link. The check does not read the store paths of other packages.

Publishing is a separate, tag-triggered workflow
([`release.yml`](../../.github/workflows/release.yml)), never part of the PR `gate`. A `vX.Y.Z` tag
must match `ecluse.cabal`'s `version:` field, or the release fails fast at a verify-version step. On
a match the workflow builds the image natively for `linux/amd64` and `linux/arm64` (see
[Multi-architecture image](#multi-architecture-image)).

Local initiation, workflow validation, and verification accept the same stable and `rc.N` version grammar, with an optional leading `v` and no leading zeroes.
Validation supplies canonical image (`X.Y.Z[-rc.N]`) and Git (`vX.Y.Z[-rc.N]`) tags to publication.

The build is the reusable workflow
[`release-build.yml`](../../.github/workflows/release-build.yml), and CI's release dry-run runs the
same definition. Every commit on `main`, and every pull request that can change the build, builds
both images, assembles the multi-arch index, and starts each image on its own architecture, without
a registry login or a push. A release is therefore never the first build of an architecture.

Before a release can be approved, [`release-install.yml`](../../.github/workflows/release-install.yml)
starts each image on its own architecture and installs one small package from each live registry
through it, with npm, pip, Cargo and Bundler. The E2E suite installs with the same clients, on arm64
and against stand-in registries, which can only answer as their authors expected: v0.3.0 shipped
with a pip install broken because PyPI compresses a file that no stand-in did (#1810). CI runs the
same check on the dry run without gating on it, because a registry outage is not a fault of the
change. In a release an outage does stop the run, and running its failed jobs again is enough. The
clients can reach nothing but Écluse, so an address that leaves it fails the check.

That job runs package clients on what the registries send, and a job can replace an artifact of its
own run. So `release-build.yml` also gives the SHA-256 of each image archive and SPDX SBOM as job outputs,
which no other job can change, and `publish.yml` compares its downloads with them before it logs in
([`release-checksums.sh`](../../scripts/release-checksums.sh)).

The workflow assembles the two into one multi-arch index and pushes it to GitHub Container Registry
under a single immutable tag. It attaches keyless provenance and SBOM attestations. It then
publishes a GitHub Release carrying the image digest, the `gh attestation verify` recipe, the
generated changelog, and every attestation and SBOM as a downloadable asset. A pre-release tag
(`vX.Y.Z-rc.N`) publishes as a prerelease. GHCR is the only registry Écluse publishes to.

**Two builds of one commit.** Every CI run on `main` builds each image a second time, and so do the
nightly run and a manual dispatch. The two builds run on separate runners and share no cache and no
Nix store. The `release-compare` job then compares the SHA-256 of the two archives for each
architecture. A pull request skips the second build, so a difference shows up on `main` after the
merge. A release's own build is a third build, and no job compares it with the other two.

A difference is a warning on the run, whose summary names the files that differ, and it does not
fail the gate. The two builds start from the same pinned inputs, but GHC 9.10 does not promise
deterministic object code. When it compiles modules in parallel, it orders that code differently
from build to build, so the flake compiles the image's `ecluse` binary and each Haskell library it
builds from source one module at a time. Most builds then match, but some still differ in the
`ecluse` binary, and the cause of those is not known. So a rebuild that differs does not mean that a
published image is wrong. What shows where an image came from is its
[attestation](#supply-chain-attestations), which names the commit and the workflow that built it. The
gate still fails when a build fails, or when the comparison cannot read an archive.

The comparison can fail the gate on a difference again once Écluse builds with a GHC that has
[`-fobject-determinism`](https://downloads.haskell.org/ghc/latest/docs/users_guide/using-optimisation.html#ghc-flag-fobject-determinism)
and the builds match. GHC 9.12 added that flag as an experiment that does not cover every kind of
build, and the 9.14 user guide says that it guarantees deterministic objects.

**Immutable tags, no `latest`.** The target repo, `ghcr.io/alexadewit/ecluse`, enforces immutable
tags, so every push is a fresh, never-reused tag. The release publishes `ecluse:X.Y.Z` and nothing
else: one canonical multi-arch tag (an OCI index) that serves amd64 or arm64 automatically. There is
no moving pointer, so pin deployments by digest (`ghcr.io/alexadewit/ecluse@sha256:…`, the index
digest), which is the stronger posture in any case. Each GitHub Release carries its version's digest.

### The release environment

The `publish` job of `publish.yml` runs in the GitHub Environment `release`, which holds it until
its protection rules pass. To reproduce this publishing posture in a fork or a rebuilt repository,
recreate three protection rules on it.

- **A required reviewer, `AlexaDeWit`, with self-review prevented.** A tag push builds and then
  stops. The `publish` job waits for a human approval before it reaches the registry or mints an
  attestation. The environment prevents self-review, so the account that pushed the tag cannot
  approve its own deployment. Repository administrators can bypass the protection rules, which
  keeps a single-maintainer release from deadlocking.
- **A wait timer of 4320 minutes (72 hours).** A publish waits on that timer as well as on the
  approval. A tag pushed with a stolen credential on an unedited workflow sits in a long, visible
  window. The maintainer can notice it and cancel it before the publish reaches the registry.
- **A deployment branch policy** that admits only the `main` branch and the `v*` tag pattern.
  A dispatch from another branch stops at this job.

**What signs comes from `main`.** An environment holds a job only when the workflow names it, and a
tag push runs the workflow files of the tagged commit, so someone who can push a tag can edit the
name out. The `publish` job therefore lives in its own file,
[`publish.yml`](../../.github/workflows/publish.yml), and `release.yml` calls the copy on `main`.
GitHub writes the file and branch of the running job into the signing certificate, and verification
accepts only that file on `main` ([Supply-chain attestations](#supply-chain-attestations)). An
edited copy on a branch or a tag signs under another name and fails.

Before the environment is asked, `publish.yml` checks who called it.
[`publish-guard.sh`](../../scripts/publish-guard.sh), run from `main`, refuses a run unless `main`
has pointed at the tagged commit, the tag matches the image tag, and the run belongs to this
repository. So a tag on a commit that nobody merged never reaches the approval, nor does one on a
commit inside a merged branch, and the workflow files and scripts of any run that does have been
through a pull request. The rules on `main` let nobody push to it directly, and ask for an approval
that an administrator can bypass.

Three limits remain. An administrator's credential passes all of this, and can change every setting
on this page. GitHub prefers a tag to a branch of the same name, so someone who pushes a tag named
`main` can make the call run their own copy, without the check or the environment. If that copy
names the environment, an approval would give it the registry token. That copy's certificate should
name the tag and fail verification, which has not been observed. Write access can still edit the
text of a Release, where operators read the digest to pin, and only an operator who runs the verify
command would notice.

The called job does wait for the environment it names. A
[rehearsal](https://github.com/AlexaDeWit/Ecluse/actions/runs/53020713766)
stopped there on December 31, 2026, and the
[v0.5.0 run](https://github.com/AlexaDeWit/Ecluse/actions/runs/53071524712) on January 1, 2027
(both UTC). A change to the workflow or the environment could undo that, so the
[runbook](../../runbooks/release.md#3-what-fires-and-where-it-stops) says to cancel a `publish` job
that starts without waiting, and to [rehearse](../../runbooks/release.md#9-rehearsal) after such a
change.

The environment holds no variables, and one secret, the registry token below.

### Who can push to the registry

Only an approved release may push the image, and two settings that the maintainer makes on GitHub
see to it. The package must give this repository the **Read** role and must not inherit access from it.
GHCR then refuses a push with the `GITHUB_TOKEN` of any workflow run, whatever permission an
edited workflow asks for. The one credential here that can push is `GHCR_TOKEN`, a secret of the
`release` environment, which GitHub gives to a job only after the approval.

The same two runs showed that refusal before the approval was asked for. They tested a push, not a
deletion, and nothing that happens before the approval tests `GHCR_TOKEN`. The v0.5.0 run then
pushed the image with that token. If the role ever
goes back to Write, any pushed workflow can push the image, and `authorize` stops every release until
it is Read again.

Until December 2026 the job pushed with its own `GITHUB_TOKEN`. That left no secret to leak, but the
package had to accept a push from every workflow here. Anyone with write access could publish an
image under the project's name, unsigned or with a real attestation from another workflow, and could
delete a released one. A check that finds and removes such images afterwards would leave them to be
pulled in the meantime, so the settings prevent the push instead.

`publish.yml` checks both halves with [`registry-access.sh`](../../scripts/registry-access.sh), which
asks GHCR to start an upload and cancels it, so nothing is published:

- `authorize` requires GHCR to refuse the workflow's own token, before the approval is asked for. A
  package setting that drifts back stops the next release.
- `publish` requires GHCR to accept `GHCR_TOKEN` before it pushes or signs anything. A token that is
  missing, expired or revoked stops the job there. There is no fallback to `GITHUB_TOKEN`.

The login writes the token to a file on the runner, so the job logs out after its last push and
before it creates the Release.

The token has a cost. GHCR takes no personal token but the classic kind, and that covers every
package of the account, from anywhere. The maintainer keeps one in the environment, with
`write:packages` alone, and renews it every 90 days. One token per release would leave less time to
misuse it, but it adds a manual step that can go wrong at every release, so the token expires instead.
Until a leaked token expires or is deleted, its holder can push images to the account's packages. An
Écluse image pushed that way still fails the verify command.

So the approval guards a live token at all times. A run from a `v*` tag with an edited workflow can name
the environment too, and receives the token once somebody approves it. An administrator's bypass is
such an approval. The [runbook](../../runbooks/release.md#3-what-fires-and-where-it-stops) says what
to check before approving, and [what to do](../../runbooks/release.md#if-the-token-leaks) when the
token leaks. The token never passes through an agent. A workflow can still create a package under
another name in the account.

The workflow retains both image archives and both SBOMs for seven days from each upload. The
dry-run keeps its copies for one day.
That covers the three-day wait and a nominal four-day approval margin.
Uneven build completion, runner queues, and publish setup consume part of that margin.
Before approval, check the run's artifact expiry times and leave enough time for `publish` to download all four inputs.
Keep retention and the environment wait timer aligned if either changes.

## Multi-architecture image

`ecluse:X.Y.Z` is an OCI index over a `linux/amd64` and a `linux/arm64` image, so a consumer pulls
one tag and the registry serves the right architecture. Each architecture builds natively on its
own runner. [`assemble-multiarch.sh`](../../scripts/assemble-multiarch.sh) assembles the index and
checks that it lists exactly those two platforms, and the publish job pushes it
([`push-multiarch.sh`](../../scripts/push-multiarch.sh)). The release dry-run runs the same assembly
and stops before the push.

The publish job reads the index and platform digests from the image it assembled, before it pushes.
It then requires the pushed tag to resolve to that index, and attests nothing when it does not. A
wrong answer from the registry can therefore stop a release but never get another image signed. The
job enters `.#release`, a shell of the three tools it needs, so nothing is compiled beside the
signing token.

**The release workflow takes no cache.** Its version check, both image builds and the publish job
install Nix cold and restore nothing from the GitHub Actions cache, unlike the rest of CI, which
sets up through [`setup-toolchain`](../../.github/actions/setup-toolchain/action.yml). Left alone,
the installer action would restore its own installer binary from that cache and check nothing, so
these jobs hand it one that [`fetch-nix-installer.sh`](../../scripts/fetch-nix-installer.sh) has
downloaded and checked against a digest in this repository. No bot bumps that pin. The installer
then downloads Nix itself from releases.nixos.org over TLS, with no further check. The Actions cache is
repository-scoped, writable by any run with `main` scope, and carries no signature over its
contents. A Nix store restored from it arrives already realised, which bypasses the substituter
signature check that would otherwise reject a tampered store path, so a poisoned cache entry ships a
poisoned image under an honest-looking provenance attestation. Building cold from
`cache.nixos.org`, whose signatures Nix verifies against the trusted public key, and from the tagged
source is what keeps the attestation worth something. A release pays for that in build minutes,
which is affordable on a path that runs a few times a year.

## Supply-chain attestations

Each release attaches keyless attestations (Sigstore / OIDC, no stored key) to the image by digest.
The public Rekor transparency log records them, and the registry stores them as OCI referrers.
Verification checks the signature, the subject digest, and the signing identity it is told to expect.
Altering an attestation without its signing identity does not produce a valid signature. These checks
do not guarantee that a registry will retain the artifact. GitHub's
[attest-actions](https://github.com/actions/attest-build-provenance) produce them in CI.

The image is multi-arch, so the attestations cover each platform plus the index. The release attests
provenance on the index digest (what `gh attestation verify oci://…:X.Y.Z` resolves to) and on each
platform digest. A consumer who pins one architecture can therefore verify it too. The release
attests the SBOM per platform, because each arch has its own C closure. That binds the SBOM to that
platform's digest rather than the index.

- **Provenance** (`actions/attest-build-provenance`). SLSA provenance from the run context: source
  repo and commit, the release workflow, and the run. The "who built it" guarantee is the keyless
  signing identity, the publishing job's OIDC cert. `gh attestation verify --repo` alone accepts
  that signature from any workflow in the repository, so the README, the runbook and the notes that
  `publish.yml` writes also pass `--cert-identity` with `publish.yml` on `main`. That name is the
  same for every version and for a rehearsal, so they pass `--source-ref` with the version's tag as
  well. Versions up to 0.4.0 were signed by `release.yml` at their own tag, and keep that identity.
- **SBOM** (`actions/attest-sbom`, content from `task sbom`).
  [`sbomnix`](https://github.com/tiiuae/sbomnix) generates it from the Nix closure of the exact
  binary the image ships (`.#ecluse-bin`), never from a scan of the image. Such a scan could not see
  the statically-linked Haskell libraries. It lists the real contents: the `ecluse` binary, whose
  Haskell dependencies link statically over a dynamic glibc, plus the platform runtime libraries.
  It carries no dynamic-build noise to trip CVE scanners, and anyone can derive it again from the
  same commit, because the flake's lock file pins that closure.

**Each attestation has two homes.** It goes to GHCR as an OCI referrer, and onto the GitHub Release
as an asset ([`release-assets.sh`](../../scripts/release-assets.sh) stages them). `gh attestation
verify` reads neither by default: it queries GitHub's attestations API, and takes the referrer only
under `--bundle-from-oci`. The asset is the copy pinned to the release object, fetchable over plain
HTTPS, and `--bundle` verifies it against the same digest. It is also the only copy OpenSSF
Scorecard can see (see [Posture scoring](#posture-scoring-openssf-scorecard)). The release carries
each platform's SPDX document unwrapped as well, because the attested copy only comes out through a
verify tool. Asset names are `ecluse-<version>-provenance.sigstore.json` for the index, then
`ecluse-<version>-<arch>-provenance.sigstore.json`, `ecluse-<version>-<arch>-sbom.sigstore.json`,
and `ecluse-<version>-<arch>-sbom.spdx.json`.

`gh attestation verify` checks one predicate type per run and defaults to SLSA provenance, so the
SBOM needs `--predicate-type https://spdx.dev/Document/v2.3` and a platform digest. The index digest
carries no SBOM attestation.

The release uses the attest-actions rather than cosign, because cosign stores attestations under a
single mutable `.att` tag, which the repo's immutable tags forbid. Each attestation is instead its
own immutable referrer. A separate image signature is unnecessary: the provenance attestation already
binds the digest to the builder identity. Consumers verify by digest with `gh attestation verify`
(see the [README](../../README.md#verifying-the-image)).

**Authentication.** A publish pushes the image and its attestations to GHCR with the token that only
the `release` environment holds ([Who can push to the registry](#who-can-push-to-the-registry)). It
creates the Release with the job's own `GITHUB_TOKEN`. It signs the attestations through GitHub OIDC
(`id-token: write` plus `attestations: write`), with no stored key. The full build-push-attest chain
runs on a `vX.Y.Z` tag or a `workflow_dispatch`, behind
[the release environment](#the-release-environment).

## Vulnerability scanning and dependency updates

Three arms keep the shipped closure honest: C-closure detection, Haskell-closure detection, and
dependency updates.

**Detection, `grype` (the C-closure authority).** `task scan` builds the sbomnix SBOM of the
application closure into `sbom/` and runs `grype` over it (`task scan-sbom`). It writes the
severity-rated findings as `grype.sarif`, with a table in the log. `task scan-vulnix` is a secondary
[vulnix](https://github.com/flyingcircusio/vulnix) cross-check: broader and Nix-patch-aware, but
un-graded, so not the authority. A naive closure scan with distro-advisory matchers reports about a
thousand mostly-irrelevant CVEs. The grype-over-SBOM view is the curated one. Both scanners come from
the single pinned nixpkgs (26.11).

The grype scan and the OSV/HSEC scan below are report-only and never gate a PR, because a
`flake.lock` bump fixes the closure, not an in-PR change. The `grype` job in
[`ci.yml`](../../.github/workflows/ci.yml) runs in the nightly run and on a manual dispatch. It
scans each architecture's CycloneDX SBOM from that run's release dry-run, because each architecture
has its own C closure. The `osv-freeze` job in [`security.yml`](../../.github/workflows/security.yml)
runs daily on `main` and on a PR that changes the dependency plan. The daily runs mean CVEs
disclosed after a release still surface. Both jobs upload SARIF to GitHub code scanning, under the
categories `grype` (arm64), `grype-amd64`, and `osv-hsec`. Triage happens in the Security tab
alongside Semgrep and Scorecard, so the issue tracker holds only human-filed work. An alert closes
itself once a later scan no longer reports it.

**The release asks about findings, and does not block on them.** `task init-release` reads the open
alerts from both scans before it creates a tag, and asks the maintainer to go on when one is high or
critical, or unrated, and has a fix ([`release-findings.sh`](../../scripts/release-findings.sh)). A
scan that is missing, that GitHub could not process, or that is more than two days old also asks. A
hard block would let a false match stop every release: grype matches by version alone, so it still
reports a library that nixpkgs has patched in place. Dismissing such an alert with its reason keeps
it off the list. The release workflow does not repeat the check, so a tag pushed by hand skips it.

**Dependency updates, Renovate.** [`renovate.json5`](../../.github/renovate.json5) runs one bot across the
ecosystems the repo automates: flake inputs, GitHub Actions, and Hackage cabal dependencies.
Renovate's `nix` manager is beta and off by default, so the config enables it explicitly. Without
that opt-in the weekly refresh does not run at all. The Datadog example under `examples/` is out of
scope: operators copy it and nothing here deploys it, so its Terraform provider pin moves by hand. CI
still tests the example.

A version-based update also waits seven days from its publication before Renovate proposes it
(`minimumReleaseAge`). Renovate withholds it outright rather than raise a PR that reports itself as
pending. A release yanked shortly after it ships therefore never reaches a branch here. A fix PR
raised from a vulnerability alert skips that wait, because for a known-vulnerable dependency the
delay is the greater risk. Renovate holds an update for good when it cannot read its release date,
and Hackage and git give it none, so those two skip the wait as well. Renovate therefore proposes the next nixpkgs
release as a PR. A nixpkgs release gets security fixes for only about a month after the next one appears, so
take that PR before the old branch stops moving.

Renovate cannot start a workflow here. An Actions policy on the repository allows only named actors,
so every run it triggers ends in `startup_failure` with "Actor is not allowed to trigger Actions
workflows". Its updates are tested when a maintainer's pull request carries them.

The weekly `flake.lock` refresh moves most dependencies at once. The flake pins the package set that
supplies both the image's C-library closure and every Haskell dependency, and `cabal.project.freeze`
is *generated* from that set (`task freeze`). The `freeze-sync` flake check fails CI whenever the
committed freeze drifts. That refresh sits outside the quarantine. A lock bump carries no publication
dates to age out, so the flake's branch inputs move on the weekly schedule alone. The gate validates
each bump and the scan re-runs on it. Fixing a finding is usually merging the Renovate PR, plus one
`task freeze` commit when Haskell versions moved.

The refresh does not move the Hackage releases that the overlay in `flake.nix` pins ahead of the
set: the TLS and X.509 libraries, warp and its HTTP/2 stack, and the AWS bindings, among others.
Renovate lists their newer releases on its Dependency Dashboard, and keeps a fix within a pinned
series apart from a newer series. Read that list before a release. These upstreams announce some
security fixes only in a changelog, without an HSEC advisory, and then no scan reports them. TLS,
crypton and warp stay on the 2.4, 2.2 and 3.4 series while upstream backports fixes to them.

**Detection, OSV/HSEC (the Haskell-closure authority).** HSEC advisories (the Haskell Security
Response Team database) are exported to [OSV.dev](https://osv.dev). The default GitHub Advisory
Database has no Hackage ecosystem and never sees them. The `osv-freeze` job in
[`security.yml`](../../.github/workflows/security.yml) runs
[osv-scanner](https://google.github.io/osv-scanner/), from the pinned nixpkgs like every other scan
tool, over every exact pin in `cabal.project.freeze` (`task scan-osv` locally). The freeze mirrors
the Nix set, so a match describes exactly the closure the shipped image is built from, statically
linked Haskell libraries included. No scan of the image itself can see those libraries. Findings
upload as SARIF under the `osv-hsec` code-scanning category.

The scans report every finding. The repo hardcodes no ignore list, and acceptance or dismissal
happens in GitHub's security surfaces. Detection is not remediation. The fix for a Haskell advisory
is a flake-side bump (`flake.lock` or an overlay pin), then `task freeze`. Never hand-edit the
generated freeze. Renovate's experimental `osvVulnerabilityAlerts` is off. The constraints it writes
for a fix (`>= X`, or `> X` for a last-affected version) do not parse under the pvp versioning of
Hackage bounds. Renovate's npm semver fallback then rejects any four-part version, so one
HSEC fix to a four-part version would halt every Renovate update. The scheduled scan, whose runs are
observable, is the only Haskell-closure detection arm.

## Posture scoring, OpenSSF Scorecard

[`scorecard.yml`](../../.github/workflows/scorecard.yml) runs OpenSSF Scorecard weekly and on
branch-protection changes. It grades the repository's supply-chain posture: branch protection, pinned
dependencies, signed and attested releases, SAST, token permissions, and dangerous workflow patterns.
It uploads findings to the Security tab and publishes the score that backs the README badge. It is
report-only and never gates a PR. For a supply-chain policy proxy this is dogfooding: the same
hygiene it proxies for, measured on itself.

Its `Signed-Releases` check reads the assets on a GitHub Release. It never looks at a registry, so
attestations that live only as OCI referrers are invisible to it. That is one reason each release
carries its bundles as assets too (see [Supply-chain attestations](#supply-chain-attestations)).
