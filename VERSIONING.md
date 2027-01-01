# Versioning

Écluse follows [semantic versioning](https://semver.org): `MAJOR.MINOR.PATCH`. It ships as a
container image, not as a Haskell library other packages build against, so it doesn't follow the
Haskell Package Versioning Policy (PVP). The version is a release identity for operators.

## One value, one source of truth

The version lives in one place: the `version:` field of [`ecluse.cabal`](ecluse.cabal). Everything
downstream derives from it, so the image tag, git tag, and GitHub Release can't disagree:

- `task version` prints it (via `cabal info`).
- `task tag` cuts a signed `vX.Y.Z` git tag from it, so nobody can mistype it.
- `task init-release` checks the version you state against the field before it cuts or pushes.
- the release workflow asserts the pushed tag matches before building, and fails on any drift.

The mechanics are in [Release & Supply-Chain Operations](docs/architecture/release-supply-chain.md).

## What the numbers mean

Écluse versions against the **operator-facing contract**, not the Haskell source. That contract is
the configuration interface (the `ECLUSE_*` env vars and the config document), the proxy's request
and serve behaviour, and the container interface. That behaviour is what Écluse admits, denies, and
mirrors. The Haskell modules are internal and carry no API stability promise.

- **MAJOR**: a breaking change to that contract. A removed or renamed environment variable, an
  incompatible configuration document, or the removal of a behaviour an operator relied on. A
  default that changes what Écluse admits or denies also counts.
- **MINOR**: a backward-compatible addition. A new ecosystem adapter, a new configuration option
  that defaults to today's behaviour, an opt-in feature.
- **PATCH**: a backward-compatible fix. A bug fix, a security patch, or performance work that leaves
  the contract unchanged.

## Before 1.0

While the version is `0.y.z` the contract above is unstable: any release may change behaviour or
configuration, including a minor bump. Pin an exact version, preferably
[by digest](README.md#verifying-the-image), and don't assume two `0.y` releases are compatible.
`1.0.0` is the first release that commits to the contract.

## Release candidates

A release candidate carries the tag `vX.Y.Z-rc.N`, for example `v0.1.0-rc.2`. Pushing that tag
ships the same provenance and SBOM attestations as a final release and cuts a GitHub Release
flagged as a prerelease. Only the `workflow_dispatch` rehearsal path skips the Release. The
tag-match guard compares only the base version, so a candidate for `X.Y.Z` carries `ecluse.cabal`
version `X.Y.Z`.

## Cutting a release

1. Bump `version:` in [`ecluse.cabal`](ecluse.cabal) in a pull request, following the rules above.
   In the same pull request, move every image tag in the manual to the new version.
   `task lint-manual` lists each tag that does not name the version in `ecluse.cabal`. Run it
   rather than copying the last bump's list of files, because a page added since then can carry a
   tag too.
2. Once it merges, run `task init-release VERSION=vX.Y.Z`. It refuses unless the version matches
   the cabal field, the working tree is clean, `HEAD` is `origin/main`, the `CI gate` check is
   green on that commit, and the tag is free. It then lists the open vulnerability findings that
   matter to a release, with any scan it cannot rely on, and asks whether to go on when that list
   holds anything. After that it cuts the signed tag, pinned to the commit it checked, and asks
   you to type the tag back before pushing, since cutting a release is deliberate. `DRY_RUN=1`
   rehearses every check without creating anything.
3. The release workflow re-asserts the tag matches the cabal version. It then builds the
   multi-arch image, attaches the provenance and SBOM attestations, and publishes the GitHub
   Release.

For the pipeline and attestation contract, see
[Release & Supply-Chain Operations](docs/architecture/release-supply-chain.md) and the CI notes in
[Testing Strategy](docs/testing.md#what-gates-and-what-doesnt).
