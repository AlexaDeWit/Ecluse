# Release runbook

The step-by-step procedure for cutting an Écluse release. The maintainer runs it; every step
needs repository administrator access. The design behind the pipeline, and why each control
exists, live in
[Release and supply-chain operations](../docs/architecture/release-supply-chain.md). This file
says only what to do and in what order.

The pipeline is `.github/workflows/release.yml`, triggered by a `v*` tag push. Its last step calls
`main`'s copy of `.github/workflows/publish.yml`, which signs and publishes. The maintainer's manual
acts are: the pre-flight checks, the tag, one deployment approval, the
package-visibility check, and the verification.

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
on both architectures, so a red one predicts a failed release.

`task init-release` checks the aggregate `CI gate` result and refuses unless it succeeds. The dry-run
jobs gate that result, except the two named `Install through the image`, so read those here. A red one
can also mean that a public registry was down, which its log shows.
`DRY_RUN=1 task init-release VERSION=vX.Y.Z` rehearses the rest of this section without creating
anything.

The rehearsal also lists what the vulnerability scans hold open against `main`: findings rated high
or critical, or not rated, that have a fix, and any scan that is missing, that GitHub could not
process, or that is more than two days old. One failed night does not show. To read that list alone:

```bash
env -u IN_NIX_SHELL nix develop --command task release-findings
```

Take the fix first when a `flake.lock` refresh carries it. When a finding does not apply, dismiss
it in the Security tab with the reason, and later releases stop asking about that version. Your `gh` login
needs to read code scanning alerts, and `task init-release` refuses when it cannot.

Read the Hackage entries on Renovate's
[Dependency Dashboard](https://github.com/AlexaDeWit/Ecluse/issues/55) as well. They are newer releases
of libraries that `flake.nix` pins by hand. An upstream security release without an advisory shows only
there, so read the changelog of each release within a pinned series, and take a security fix first.

Give the [upgrade notes](../web/content/docs/upgrade.md) a section for this version: rename "After
X.Y.Z" to the new version, and keep its steps in the order an operator does them. Without a section,
an operator cannot tell a release that needs nothing from one whose notes are missing.

Scope must be final before the tag: the `Tag Integrity` ruleset blocks tag deletion and update
for everyone, administrators included, so a pushed tag cannot be moved. Decide what merges
first.

Check that `GHCR_TOKEN` will outlast the release, the 72-hour wait included: its expiry is on
<https://github.com/settings/tokens>. If it will not, [renew it](#renew-the-token) first.

## 2. Cut and push the tag

```bash
env -u IN_NIX_SHELL nix develop --command task init-release VERSION=v0.5.0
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
from `release-build.yml` (amd64 and arm64, image plus SBOM each). `release-install.yml` then
installs a package from each live registry through both images. When a registry was down, run the
failed jobs again: the tag stays good. When one of the pinned packages is gone for good, fix the
check on `main` and cut the next patch version. `publish.yml` then runs `authorize`, which refuses a
tag whose commit is not on `main`, and refuses to go on while a workflow's own token could push the
image. Its `publish` job STOPS at the `release` environment gate: a 72-hour wait timer with
self-review prevented. That pause is a designed control against stolen-credential tag pushes, not a
misconfiguration.

If `publish` ever starts without showing Waiting, cancel the run at once: the environment then does
not hold the called job, and no release should go out until it does.

**Before you approve, check what you are approving.** The approval hands the job a live `GHCR_TOKEN`,
and so does the admin bypass. The token is there all the time, so these checks are what keeps it from
an edited workflow, which a `v*` tag can carry and which can show any job names it likes.

- You pushed this tag yourself, minutes or days ago, and the run's commit is the one that
  `task init-release` printed.
- `git merge-base --is-ancestor <commit> origin/main` succeeds after a fetch.
- The run called `main`'s copy of `publish.yml`, and no tag of that name:

  ```bash
  gh api repos/AlexaDeWit/Ecluse/actions/runs/<run-id> \
    --jq '.referenced_workflows[] | "\(.ref)  \(.sha)  \(.path)"'
  git ls-remote --tags origin main   # prints nothing
  ```

  The `publish.yml` line reads `refs/heads/main`, with a commit that is on `main`.
- `authorize` and both install jobs are green.

Cancel any run waiting on the `release` environment that you cannot account for, and find out who
pushed its tag. If you approved one by mistake, treat the token as [leaked](#if-the-token-leaks),
whatever the run did.

**Release the gate with the admin bypass on the pending deployment.** Open the run page when
`publish` shows Waiting; an administrator sees **Start all waiting jobs** there. If the button does
not appear, open Settings, Environments, `release`, and allow administrators to bypass the
protection rules again. Setting the wait timer to 0 does not help, because you cannot approve a
deployment that you started.

After approval, `publish` runs alone: it assembles and pushes one multi-arch index, attaches
three provenance attestations (index, amd64, arm64) and two SBOM attestations, and creates the
GitHub Release with the digest pinned in the body. The Release also carries the five attestation
bundles and both SPDX documents as assets.

If `publish` stops at "Log in to GitHub Container Registry", nothing was pushed or signed. The
message says whether `GHCR_TOKEN` is missing, rejected, or not allowed to push. An expired one is
rejected: [renew it](#renew-the-token), then run the failed job again. The environment may ask for its
approval again.

## 4. The package, in a new namespace

No release creates the package: `authorize` needs one that it can read, and GHCR refuses the
workflow's own token a push. In a new namespace the maintainer creates it once, before the first
release, by pushing any small image to it from their own machine. A new package is private, and a user
namespace cannot preset visibility. So open its settings, connect the repository, set visibility to
Public, confirm immutable tags is on (the README and the architecture document both promise one
immutable tag per version), and set the repository's role as [Registry access](#registry-access)
says. Until it is public, every published install and verify command fails for anonymous readers.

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
administrators no implicit bypass).

| Failure | Action |
| --- | --- |
| Build fails before publish | Nothing published. Fix on `main`; cut the next patch version. The tag stays where it is. |
| Wrong commit tagged, not pushed | `git tag -d`, re-tag. This is why step 2 verifies first. |
| Wrong commit tagged and pushed | Ship the next patch version, or deliberately edit the ruleset. |
| `publish` stops because the tag resolves to another index | Nothing was signed, and the image tag is used up. Find out what the registry served under it, then ship the next patch version. |
| `init-release` finds a tag named `main` on origin | The `Tag Integrity` ruleset blocks its deletion. Edit the ruleset, delete the tag, restore the ruleset the same day, and find out who pushed it. |
| `authorize` refuses the commit | Nothing published. `main` never pointed at the tagged commit. Merge it, then cut the next patch version. |
| Published image is broken or unsafe | [Recall it](#8-recall-a-version). |
| `authorize` says a workflow can still push | Nothing published. Set the package's role to Read ([Registry access](#registry-access)), then run the failed job again. |
| `authorize` or `publish` stops at the checksums | Nothing published. When a checksum or a file is missing, choose Re-run all jobs, which builds again. When a file differs from its checksum, read the logs of the install jobs, because no ordinary fault does that. Do not run it again or approve it until you know what replaced the file. |
| `publish` stops at the registry login | Nothing published. Do what the message says: [renew](#renew-the-token) a rejected token, or wait out a GHCR fault. Then run the failed job again. |
| Release body wrong | `gh release edit --notes-file`. Safe and repeatable. |

## 8. Recall a version

Recall a version when operators should stop running it: installs fail, a policy does not hold, or it
exposes a credential. Do these in order. Nothing here needs a new release to exist yet.

1. **Keep the Release and the image.** The Release page is where an operator looks, and a pod that
   restarts still has to pull the image. Delete an image only when this project did not build it.
2. **Put a warning at the top of its notes**, above the digest and the asset list, which stay:

   ```bash
   gh release view v<bad> --json body --jq .body > notes.md
   # First lines: do not run this version, what goes wrong, since which version, and which to use.
   # Give that version's number and no digest: task verify-release reads the first one it finds.
   gh release edit v<bad> --title "v<bad> (recalled)" --notes-file notes.md
   ```

3. **Make a good version the latest**, when the bad one is: `gh release edit v<good> --latest`.
4. **Publish a security advisory** when the fault weakens what Écluse protects: Security, Advisories,
   New draft security advisory. Give the affected versions, the first good version and what to do
   until then. Ask for a CVE there when others need to track it.
5. **Ship the fix** as the next patch version. Start its notes with the version it replaces and why.
   An edited Release notifies nobody, and an advisory may not either. Only a new Release is sure to
   reach the people who watch for one. So when a serious fault has no fix yet, revert its
   cause on `main` and release that instead of waiting.

The warning names a version to use now. That is the newest good one before the fault, unless an
operator cannot go back to it: read
the [upgrade notes](https://ecluse-proxy.com/docs/upgrade/) for the versions in between, and say what has to be undone first.

## 9. Rehearsal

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

**Rehearse once after `publish.yml`, the `release` environment or the package's access changes,
before the next tag.** Renewing the token needs no rehearsal. A pushed tag cannot be taken back. Only
a run shows that the environment holds the called job, and that GHCR refuses the workflow's own token.
Dispatch it, wait until `authorize` is green and `publish` shows Waiting, then cancel the run. Nothing
is signed or pushed, and the tag string stays free. That much does not use `GHCR_TOKEN`. Only a run
that goes on to push, a full rehearsal or a release candidate, proves the token.

## Registry access

These settings let only an approved release push the image. The
[architecture document](../docs/architecture/release-supply-chain.md#who-can-push-to-the-registry)
gives the reasons.

**Only the maintainer handles the token, in their own browser.** It goes from GitHub's token page
straight into the environment secret. Never put it in a chat, an issue or a file, or in a shell or a
browser that an agent controls. An agent must not ask for it, and must decline it.

### Set it up once

On the package's page, open Package settings.

1. Clear "Inherit access from source repository". While it is set, the repository's own permissions
   decide.
2. Under "Manage Actions access", give `AlexaDeWit/Ecluse` the role **Read**. Add it first when the
   list does not have it.
3. Open <https://github.com/settings/tokens/new?scopes=write:packages> and make the token. Put
   the date in its name, such as `ecluse-ghcr-2026-12`, and choose an expiry of 90 days. This address
   leaves out the `repo` scope, which the page adds when you tick `write:packages` by hand. Check that
   `repo` is not ticked.
4. In the repository, open Settings, Environments, `release`. Save the token as the environment
   secret `GHCR_TOKEN`. A repository secret of that name would reach every workflow.
5. Rehearse as section 9 says. `authorize` is green only when GHCR refuses a workflow's own token.

### Renew the token

GitHub cannot extend a token that has expired, and `publish` finds out only after the approval. So
renew it when section 1 says it will not last, or when `publish` rejects it.

1. Make a new token as in step 3 above.
2. Save it over `GHCR_TOKEN` in the `release` environment.
3. Delete the old one on <https://github.com/settings/tokens>.

### If the token leaks

Until it expires or is deleted, whoever has it can push an image to any package of the account from
anywhere, and read the private ones. It cannot delete an image, change code or sign: an Écluse image
pushed with it still fails the verify command. Another package may have no such check.

1. Delete it on <https://github.com/settings/tokens>, before anything else.
2. Look through every package of the account for versions pushed since the token was made. Anything
   older is not the thief's work. For `ecluse`, `task verify-release` must pass for each version tag.
   A rehearsal has no Release, so it fails: compare its tag and time with your `release.yml` runs.
   Untagged versions, and tags that start with `sha256-`, are normally the platform images and
   attestations of a tagged one.
3. Delete an image only when you are sure that you did not build it and that no release of your own
   uses it. A run that you approved by mistake may have made a Release too: delete that one with its
   image. If somebody can have pulled the image, publish a security advisory that names its digest
   ([section 8](#8-recall-a-version), step 4).
4. Find out how it leaked, then renew it.
