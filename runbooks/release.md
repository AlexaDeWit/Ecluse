# Release runbook

The step-by-step procedure for cutting an Écluse release. The maintainer runs it; every step
needs repository administrator access. The design behind the pipeline, and why each control
exists, live in
[Release and supply-chain operations](../docs/architecture/release-supply-chain.md). This file
says only what to do and in what order.

The pipeline is `.github/workflows/release.yml`, triggered by a `v*` tag push. Its last step calls
`main`'s copy of `.github/workflows/publish.yml`, which signs and publishes. The maintainer's manual
acts are: the pre-flight checks, the tag, one deployment approval, the package-visibility check, and
the verification.

## 1. Pre-flight

Run before touching a tag.

```bash
# main is green at the commit to tag (merged does not mean gate-green)
gh run list --branch main --limit 4

# that commit's main-branch CI run built, assembled, and started both images
git fetch origin main
run="$(gh run list --workflow ci.yml --branch main --event push --commit "$(git rev-parse origin/main)" \
  --limit 1 --json databaseId --jq '.[0].databaseId')"
gh run view "$run" --json jobs \
  --jq '.jobs[] | select(.name | startswith("Release dry-run")) | "\(.conclusion)  \(.name)"'

# the version the release will assert; the tag must match it
env -u IN_NIX_SHELL nix develop .#ci --command task version

# the tag must not exist anywhere
git ls-remote --tags origin
```

Every `Release dry-run` job must read `success`. Those jobs run the release's own build definition
on both architectures, so a red one predicts a failed release. `task init-release` checks the aggregate
`CI gate` result and refuses unless it succeeds. The dry-run jobs gate that result. So `DRY_RUN=1 task init-release VERSION=vX.Y.Z` rehearses this whole section without
creating anything.

The rehearsal also lists what the vulnerability scans hold open against `main`: findings rated high
or critical, or not rated, that have a fix, and any scan that is missing, that GitHub could not
process, or that is more than two days old. One failed night does not show. To read that list alone:

```bash
env -u IN_NIX_SHELL nix develop --command task release-findings
```

Take the fix first when a `flake.lock` refresh carries it. When a finding does not apply, dismiss
it in the Security tab with the reason, and later releases stop asking about that version. Your `gh` login
needs to read code scanning alerts, and `task init-release` refuses when it cannot.

Scope must be final before the tag: the `Tag Integrity` ruleset blocks tag deletion and update
for everyone, administrators included, so a pushed tag cannot be moved. Decide what merges
first.

## 2. Cut and push the tag

```bash
env -u IN_NIX_SHELL nix develop --command task init-release VERSION=v0.4.0
```

It refuses unless the version matches `ecluse.cabal`, the working tree is clean, `HEAD` is
`origin/main`, the `CI gate` check is green on that commit, and the tag exists neither locally nor
on origin. It also refuses when it cannot read the vulnerability scans, or when origin has a tag
named `main`. It prints that commit and the scan findings. When section 1's list holds anything, it
asks whether to go on before it creates anything. It then cuts the signed tag pinned to it, verifies
the signature, and asks you to type the tag back before it pushes. `DRY_RUN=1` stops after the
checks, creating nothing.

The tag is pinned to the commit the checks cleared, so `HEAD` moving under you cannot retarget
it. The ruleset refuses an unsigned tag, and after the push neither the tag nor its target can
change. That confirmation is the last point where stopping costs nothing.

## 3. What fires, and where it stops

The tag push runs `verify-version` (tag matches `ecluse.cabal`), then the two native `build` jobs
from `release-build.yml` (amd64 and arm64, image plus SBOM each). `publish.yml` then runs
`authorize`, which refuses a tag whose commit is not on `main`. Its `publish` job STOPS at the
`release` environment gate: a 72-hour wait timer with self-review prevented. That pause is a
designed control against stolen-credential tag pushes, not a misconfiguration.

If `publish` ever starts without showing Waiting, cancel the run at once: the environment then does
not hold the called job, and no release should go out until it does.

**Release the gate with the admin bypass on the pending deployment.** Open the run page when
`publish` shows Waiting; an administrator sees the bypass on the pending deployment. Never zero
the wait timer to get past it. If the bypass button does not appear, the fallback is to set the
timer to 0 in the environment settings, run the release, and restore it the same day; the
restore is mandatory, or the architecture document's description of the gate becomes false.

After approval, `publish` runs alone: it assembles and pushes one multi-arch index, attaches
three provenance attestations (index, amd64, arm64) and two SBOM attestations, and creates the
GitHub Release with the digest pinned in the body. The Release also carries the five attestation
bundles and both SPDX documents as assets. The only credential anywhere is the
ephemeral `GITHUB_TOKEN`.

## 4. The package, on a first push to a namespace

A GHCR package created by a workflow push starts private, and a user namespace cannot preset
visibility before the first push. So on the first release (or any release that creates a new
package): once the push step completes, open the package's settings, set visibility to Public,
confirm the package is linked to the repository, and confirm immutable tags is on (the README
and the architecture document both promise one immutable tag per version). Until the flip,
every published install and verify command fails for anonymous readers.

## 5. Verify

```bash
env -u IN_NIX_SHELL nix develop --command task verify-release VERSION=v<version>
```

It reads the digest pin out of the release body, checks the pin belongs to this project and that
the version's own image tag resolves to it, fetches it, checks the index carries both amd64 and
arm64, checks the Release carries all seven assets, and verifies that `publish.yml` on `main` signed
the provenance for that version's tag. Versions up to 0.4.0 are checked against `release.yml` at
their own tag, which signed them.

Authenticated as the owner, a registry read passes even against a private package, which hides
exactly the failure an anonymous reader would hit. So the registry reads run through `skopeo
--no-creds`, which sends no credential. That tests the reader's path without discarding your
stored login, which `docker logout` would. The `gh` calls still run on your token, so the script
checks outright that the Release is not a draft rather than inferring it.

`gh attestation verify` checks one predicate type per run and defaults to SLSA provenance, so
the script never reaches the SBOM attestations. Those are attested per platform, so one needs a
platform digest. Verifying against a downloaded bundle is also manual:

```bash
# Up to 0.4.0: https://github.com/AlexaDeWit/Ecluse/.github/workflows/release.yml@refs/tags/v<version>
signer=https://github.com/AlexaDeWit/Ecluse/.github/workflows/publish.yml@refs/heads/main

gh release download v<version> -p 'ecluse-*-provenance.sigstore.json'
gh attestation verify "oci://ghcr.io/alexadewit/ecluse@sha256:<digest>" \
  --repo AlexaDeWit/Ecluse --cert-identity "$signer" --source-ref refs/tags/v<version> \
  --bundle ecluse-<version>-provenance.sigstore.json

gh attestation verify "oci://ghcr.io/alexadewit/ecluse@sha256:<platform-digest>" \
  --repo AlexaDeWit/Ecluse --cert-identity "$signer" --source-ref refs/tags/v<version> \
  --predicate-type https://spdx.dev/Document/v2.3
```

Announcement wording: the image carries attestations, verified with `gh attestation verify`.
There is no cosign signature, by design, so never write "signed image".

## 6. Release notes

The workflow generates the body from the pull requests merged since the previous tag. Replace it
only when you want different wording:

```bash
gh release edit v<version> --notes-file <handwritten.md>
```

Keep the digest pin and the asset list at the top. `task verify-release` reads the pin out of the
body, so a replacement that drops it fails verification.

## 7. Rollback

The tag is immutable to everyone (the ruleset's bypass list is empty, and rulesets give
administrators no implicit bypass). The GitHub Release object is separately deletable, which is
the usable retraction path.

| Failure | Action |
| --- | --- |
| Build fails before publish | Nothing published. Fix on `main`; cut the next patch version. The tag stays where it is. |
| Wrong commit tagged, not pushed | `git tag -d`, re-tag. This is why step 2 verifies first. |
| Wrong commit tagged and pushed | Ship the next patch version, or deliberately edit the ruleset. |
| `publish` stops because the tag resolves to another index | Nothing was signed, and the image tag is used up. Find out what the registry served under it, then ship the next patch version. |
| `init-release` finds a tag named `main` on origin | The `Tag Integrity` ruleset blocks its deletion. Edit the ruleset, delete the tag, restore the ruleset the same day, and find out who pushed it. |
| `authorize` refuses the commit | Nothing published. `main` never pointed at the tagged commit. Merge it, then cut the next patch version. |
| Published image is broken | The image tag is immutable too. Ship the next patch version; delete or mark the Release. |
| Release body wrong | `gh release edit --notes-file`. Safe and repeatable. |

## 8. Rehearsal

`workflow_dispatch` on `release.yml`, from `main` only, runs the whole pipeline except the Release
creation, which is gated to tag pushes. It exercises the cold builds, the gate, the push, all five
attestations, and the asset staging, without cutting a release. Only the upload itself goes
unexercised:

```bash
gh workflow run release.yml -f tag=<X.Y.Z-rc.N>
```

`X.Y.Z` must be the version in `ecluse.cabal`, or the run stops at `verify-version`.

Use a tag string never pushed before: GHCR's immutable tags refuse reuse. Note that a PUSHED
`v*-rc.*` tag does cut a prerelease Release; only the dispatch path skips it. A rehearsal's
attestation names `main` as its source, so the published verify command rejects it.

**Rehearse once after `publish.yml` or the `release` environment changes, before the next tag.** A
pushed tag cannot be taken back, and only a run shows that the environment holds the called job.
Dispatch it, wait until `publish` shows Waiting, then cancel the run. Nothing is signed or pushed,
and the tag string stays free.
