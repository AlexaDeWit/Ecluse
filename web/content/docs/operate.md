+++
title = "Operate and upgrade Écluse"
description = "Monitor package serving and background work separately. Keep configuration and advisory requirements aligned during upgrades."

weight = 35

[extra]
nav_title = "Operate and upgrade"
group = "Operate and troubleshoot"
kind = "Guide"
reference = "/docs/operations/"
+++

## Monitor outcomes {#monitor}

| Area | Watch for |
| --- | --- |
| Package serving | Request failures and policy denials by ecosystem. Distinguish an intentional deny from unavailable evidence. |
| Advisories | Publication age, failed downloads, rejected artifacts, and feed outages. |
| Mirroring | Queue depth, retry activity, retired jobs, and a stalled consume loop. |
| Cleanup | Incomplete per-target results, refused deletions, and a latched deletion-cap halt. |

Logs use JSON by default. OpenTelemetry export is opt-in. Use `/livez` and `/readyz` for orchestration, with separate freshness and progress alerts.

[What to alert on](@/docs/alerting.md) lists each condition with a sample query and what to check first.

## Prepare an upgrade {#upgrade}

1. Read the release notes for configuration, advisory-schema, and queue compatibility changes.
2. Verify the release image and pin its digest. Rebuild your derived configuration image.
3. Run `check-config` with the deployed settings and inspect every role's warnings.
4. Prepare any new advisory artifacts before consumers need them.
5. Roll out compatible readers and workers in the order required by the release.
6. Repeat the [deployment checks](@/docs/verify.md).

## Compatibility changes to check {#compatibility}

Advisory schema 5 uses ecosystem-specific keys such as `npm-osv-schema5.db`. Consumers do not migrate or alias schema 4 files.

Queue schema 2 removes source URLs from jobs. Deploy compatible workers first and stop old workers before new producers enqueue schema 2 jobs.

A PyPI `publicationTarget` now reads from `url` and writes to `uploadUrl`. The [endpoint checks](@/docs/configuration.md#endpoint-collisions) now compare that `url`, so `ecluse dredger` refuses a publication target that names the same registry as its mount's `privateUpstream`.

An npm or RubyGems `mirrorTarget` or `publicationTarget` that sets `uploadUrl` now refuses at load, because those protocols derive the upload address from `url`. Remove the key, and check that `url` names the registry you write to.

A PyPI, Cargo or RubyGems release that your mirror copied is now described by the public registry's rows while that registry can be read, so a later yank shows and a file published after the copy is listed. A half-copied release no longer refuses its project's listing: it lists the held files during a public outage ([Mirror completion and recovery](@/docs/mirror-behaviour.md#partial)).

`mirrorState.url` is no longer read, and Écluse keeps no record beside the mirror repository. A config that still sets it loads, so you can remove the key after the upgrade. No copy needs migrating: every file already in the mirror keeps serving. A copy that was half finished is finished by the next download of a missing file. Update every proxy before any worker. An older proxy hides the missing files of a version that a new worker has copied only in part, until you update that proxy. A proxy with an embedded worker can do this to the older proxies beside it while the roll lasts. To roll back, stop the new workers, then finish or delete every half copy made since the upgrade, because the older version would hide its missing files for good. Then set the key again, because the older version refuses to start without it, and start the older proxies before the older workers. Keep the old bucket until you are sure you will not roll back, then delete it and its grants. During a public outage a listing now shows the private registry's own yank marks and publication times, instead of the ones the public registry had at copy time.

`limits.maxVersionCount` now counts every row of a RubyGems `/info` document, so a pin below a package's row count refuses that package. It no longer bounds served npm or PyPI listings, whose bytes and per-entry memory floor bound them, so a pin below a package's npm version or PyPI file count no longer refuses its listing. It still bounds the Dredger's npm and PyPI store reads, a mirror worker's npm target probe, and the files a PyPI artifact or companion request's version read keeps.

`limits.maxArtifactCount` is removed, and no key replaces it. A config document or an `ECLUSE_LIMITS__MAX_ARTIFACT_COUNT` environment variable that still sets it refuses at load, so remove both ([Upgrade existing limits and admission pins](@/docs/operations.md#upgrade-existing-limits-and-admission-pins)).

The npm mount ships a second admission-only default, `deny-external-dependencies`. A public npm version whose `dependencies`, `optionalDependencies` or `peerDependencies` name a git source, a remote tarball URL or an unsupported scheme such as `jsr:` stops resolving, and npm publication refuses such a release with `400`. Copies your stores already hold keep serving. Pin a package you still need with an `AllowByIdentity` rule at precedence above 300, or disable the default under `mounts.npm.rules` ([Rule policy](@/docs/configuration.md#rule-policy)).

A rollback must account for queued messages and advisory data, as well as the container image.

## Hear about a bad version {#recalls}

A version that should not be run keeps its [Release page](https://github.com/AlexaDeWit/Ecluse/releases), with a warning at the top that names the version to use instead. A fault that weakens what Écluse protects also gets a [security advisory](https://github.com/AlexaDeWit/Ecluse/security/advisories). To be told of each new Release, the one that carries a fix included, open Watch on the repository, choose Custom, and select Releases. Neither an edited Release page nor an advisory is sure to reach you that way, so look at both pages before you upgrade and when something behaves oddly.

Go back to an older version only when the warning names it. An older version can refuse a newer configuration or misread what a newer one left behind, as [the compatibility changes](#compatibility) say. Without a warning that names one, move forward to the fixed version.

## Operational references {#details}

{{ task_link(path="@/docs/operations.md#memory-plan-and-runtime-sizing", title="Memory and runtime sizing", description="Budgets, admission controls, capacity, and detailed arithmetic.") }}

{{ task_link(path="@/docs/operations.md#advisory-publication-guard", title="Advisory publication recovery", description="Publication guards, rebaselining, and restoring artifacts.") }}

{{ task_link(path="@/docs/operations.md#mirror-receipts-and-their-visibility", title="Mirror retries and poison jobs", description="Visibility renewal, redelivery, and retired work.") }}

{{ task_link(path="@/docs/remove.md", title="Remove blocked packages", description="Preview, consent, deletion, and verification.") }}
