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

1. Read the [upgrade notes](@/docs/upgrade.md) for every release between yours and the new one.
2. Verify the release image and pin its digest. Rebuild your derived configuration image.
3. Run `check-config` with the deployed settings and inspect every role's warnings.
4. Prepare any new advisory artifacts before consumers need them.
5. Update the roles in the order that the upgrade notes give.
6. Repeat the [deployment checks](@/docs/verify.md).

## Compatibility changes to check {#compatibility}

[Upgrade from one release to another](@/docs/upgrade.md) lists, for each release, what to do before you roll it out, the order to update the roles in, what changes, and how to go back.

A rollback must account for queued messages and advisory data, as well as the container image.

## Hear about a bad version {#recalls}

A version that should not be run keeps its [Release page](https://github.com/AlexaDeWit/Ecluse/releases), with a warning at the top that names the version to use instead. A fault that weakens what Écluse protects also gets a [security advisory](https://github.com/AlexaDeWit/Ecluse/security/advisories). To be told of each new Release, the one that carries a fix included, open Watch on the repository, choose Custom, and select Releases. Neither an edited Release page nor an advisory is sure to reach you that way, so look at both pages before you upgrade and when something behaves oddly.

Go back to an older version only when the warning names it. An older version can refuse a newer configuration or misread what a newer one left behind, as the [upgrade notes](@/docs/upgrade.md) say. Without a warning that names one, move forward to the fixed version.

## Operational references {#details}

{{ <task_link path="@/docs/upgrade.md" title="Upgrade notes by release" description="Configuration, order, and rollback for each version." /> }}

{{ <task_link path="@/docs/operations.md#memory-plan-and-runtime-sizing" title="Memory and runtime sizing" description="Budgets, admission controls, capacity, and detailed arithmetic." /> }}

{{ <task_link path="@/docs/operations.md#advisory-publication-guard" title="Advisory publication recovery" description="Publication guards, rebaselining, and restoring artifacts." /> }}

{{ <task_link path="@/docs/operations.md#mirror-receipts-and-their-visibility" title="Mirror retries and poison jobs" description="Visibility renewal, redelivery, and retired work." /> }}

{{ <task_link path="@/docs/remove.md" title="Remove blocked packages" description="Preview, consent, deletion, and verification." /> }}
