+++
title = "What to alert on"
description = "The conditions worth an alert, a sample Datadog query for each, and what to check first."

weight = 36

[extra]
nav_title = "What to alert on"
group = "Operate and troubleshoot"
kind = "Guide"
reference = "/docs/operations/"
+++

Use this list when you add Écluse to the monitoring you already run. Each entry names a condition, why it matters, and where to look first. Thresholds, time windows and who gets called depend on your traffic and your team, so the list leaves them to you.

The samples use Datadog's query syntax. Their signal names are checked against the source, but the queries have not run against a live account. The signals behind them are OpenTelemetry metrics and JSON log lines, so any backend can express the same conditions. Each sample needs three changes from you:

- Replace `env:production` and the service names, and add the tags that separate your deployments.
- Check the metric and tag names your collector delivers, because pipelines rename them.
- Expect no data from a counter of failures until the first one. No data there is healthy.

Metrics need [telemetry turned on](@/docs/operations.md#telemetry-opt-in). Log queries need the JSON log format and an index that keeps `warn` and `error`.

## Serving {#serving}

### Any line at `error` {#errors}

Écluse keeps `error` for [failures that need attention](@/docs/operations.md#alerting-on-error), so this one query covers advisory outages, retired mirror jobs, failed cleanup and escaped faults in every role.

```text
env:production service:ecluse* status:error
```

Read the message first. A public registry's `429` or `5xx` on one metadata read also logs at `error`, so see whether the line repeats.

### A rising share of failed responses {#failed-responses}

Builds are failing. The query leaves out `501`, which Écluse answers on purpose for routes it does not implement, such as npm search.

```text
sum:http.server.request.count{env:production AND service:ecluse-proxy AND http.response.status_code:5* AND NOT http.response.status_code:501}.as_count()
/ sum:http.server.request.count{env:production AND service:ecluse-proxy}.as_count()
```

Check your private registry first, because [its outage stops every build on the mount](@/docs/private-reads.md#private-outage). The proxy's `warn` and `error` lines name the registry that failed. The total includes health probes, so a quiet proxy shows a lower share than its clients see.

### A proxy that stops reporting {#silent-proxy}

A dead proxy sends no errors. Every running proxy reports its memory budget at each metric export, with or without traffic, so alert when this series has no data.

```text
max:ecluse.serve.admission.memory.budget_bytes{env:production AND service:ecluse-proxy}
```

Call `GET /livez` first. If it answers, the fault is in the telemetry path, and the logs carry `telemetry export error`. Group by a tag that identifies one instance if you need to catch one silent replica among several.

### Refusals that persist {#refusals}

A few `503` responses with `Retry-After` are normal backpressure. A share that stays up means the pod is too small for its load.

```text
sum:ecluse.serve.admission.memory.shed{env:production AND service:ecluse-proxy}.as_count()
sum:ecluse.serve.admission.overflow.full{env:production AND service:ecluse-proxy}.as_count()
```

The first count means the pod [needs more memory](@/docs/operations.md#memory-admission). The second means every queue place is taken, so look for one client sending most of the traffic before you add replicas or cores.

## Registries and package integrity {#registries}

### A public registry throttling you {#throttled}

Each `429` [pauses that registry](@/docs/upstream-behaviour.md) for the whole process, and requests that need it get `503` meanwhile.

```text
sum:ecluse.upstream.requests{env:production AND status:429} by {server.address}.as_count()
```

Look for a burst you can remove, such as a cold CI cache or a recent rise in replicas. [Public registry traffic](@/docs/operations.md#registry-traffic) explains what each operation costs.

### Private and public copies that disagree {#digest-conflict}

The two registries list different digests for one version. Écluse serves the private copy and does not know which is right.

```text
sum:ecluse.registry.merge.divergence{env:production}.as_count()
```

The warning that starts `cross-upstream integrity divergence` names the package and both digests. If the package is your own and shares a public name, declare it [first-party](@/docs/private-reads.md#names). Otherwise treat it as a possible compromise, and keep both copies until you know why they differ.

### A download that is not a package {#odd-relay}

A public registry answered a download with text or JSON, and Écluse passed it on. The usual cause is an error page or a network device that rewrites traffic.

```text
sum:ecluse.serve.relay.anomalies{env:production AND cause:odd_shape}.as_count()
```

The matching warning says `does not look like the admitted artifact` and names the package. Request the same file from the proxy's network.

## Advisories {#advisories}

### Advisory data going stale {#stale-advisories}

Past the [maximum push age](@/docs/operations.md#advisory-push-age), the advisory denies refuse every public version that reaches them. The shipped maximum is six days with the default quarantine, and Écluse logs its own `error` once at half.

```text
max:ecluse.advisory.source.age.seconds{env:production} by {ecosystem}
```

Look at the object's publication time in the advisory bucket. An old object means Pilot stopped publishing, and [its log says why](@/docs/operations.md#advisory-publication-guard). A recent object means the role cannot read it, and the `cve-sync` lines name the cause. Do not restart a proxy that still holds usable data, because it starts again with none.

The gauge reports nothing before the first database loads. The `cve-sync` lines at `error` cover that case.

## Mirroring {#mirroring}

### Mirror jobs that fail or are given up {#mirror-jobs}

Builds still work, but new versions are not reaching your registry, so a public outage would take them away. A `discarded` job is one that ran out of deliveries with [no dead-letter queue](@/docs/operations.md#poison-mirror-jobs) to catch it. Any of those deserves an alert.

```text
sum:ecluse.mirror.jobs.processed{env:production AND result:discarded}.as_count()

sum:ecluse.mirror.jobs.processed{env:production AND result:failed}.as_count()
/ sum:ecluse.mirror.jobs.processed{env:production}.as_count()
```

Each retry counts as `failed`, so alert on a lasting share rather than on one failure. The worker's warnings end with the reason. If every package fails, suspect a permission, a quota or the network.

### Jobs that never reach the queue {#enqueue}

```text
sum:ecluse.mirror.enqueue.failures{env:production}.as_count()
```

Check `sqs:SendMessage` on the proxy's identity and the path to SQS. You do not need to replay anything, because the next download of each version queues it again.

### Registry tokens that cannot be renewed {#credentials}

Mirroring and cleanup stop when the current token expires. Developers use their own tokens, so installs keep working. Écluse logs no line for the failed request itself, which makes this metric the only direct sign.

```text
sum:ecluse.credential.refresh{env:production AND result:failed} by {provider}.as_count()
```

`ecluse.credential.token.ttl.seconds` shows the time left. Check the [token permissions](@/docs/permissions.md#aws) on the service's identity, and look for the refused `GetAuthorizationToken` call in CloudTrail.

## Cleanup and background work {#background}

### A Dredger that has halted {#dredger-halted}

Denied versions stay in your registry and keep serving. A halted Dredger repeats its line once per `cyclePause`, an hour by default, so use a longer window than that.

```text
env:production service:ecluse-dredger status:error ("mirror sweep cycle halted" OR "the mirror sweep is halted")
```

The line ends with the reason. If it names the [deletion cap](@/docs/dredger.md#the-deletion-cap), do not restart yet. The cap exists to stop an advisory database that denies too much, and a restart grants a fresh allowance.

### A background loop that never recovers {#background-loops}

Each retry is only a warning, so a loop can fail for days without an `error`. Alert on a sustained rate.

```text
env:production service:ecluse* status:warn ("iteration faulted" OR "worker receive failed")
```

The text before `iteration faulted` names the loop. `worker receive failed` means the mirror worker cannot read its queue. Its `/livez` fails after 660 seconds without progress, and a restart does not repair a missing queue or permission.

## What your platform has to tell you {#platform}

Écluse sends no metric for these conditions. Your orchestrator and queue already measure them.

| Condition | Where to find it | Check first |
| --- | --- | --- |
| A role that stays unready or keeps restarting | Kubernetes or ECS | The body of `/readyz`, which names each waiting mount or says `halted`. For a process that ended, its [exit code](@/docs/operations.md#exit-codes). |
| Messages in the mirror's dead-letter queue | CloudWatch `ApproximateNumberOfMessagesVisible` | The worker's warnings for the package in the message. After you fix the cause, redrive the queue. The worker applies current policy to each job again. |
| Mirror jobs waiting too long | CloudWatch `ApproximateAgeOfOldestMessage` | Whether the workers are healthy, then whether there are enough of them. |

## Signals that look like alerts {#misleading}

These series move for ordinary reasons. Chart them, and use the entries above for alerts.

| Signal | Why it misleads |
| --- | --- |
| `ecluse.serve.decision` with `decision:unavailable` | It also counts a request for a name that no registry holds, which gets a `404`. A misspelled package raises it. |
| `ecluse.upstream.fetch.errors` with `cause:upstream_status` | It counts a `404` for an absent package together with a registry's `5xx`. |
| `ecluse.rule.denials` | A denial is the policy working. |
| `ecluse.credential.token.ttl.seconds` at zero | Écluse renews on demand, so an [idle token expires](@/docs/operations.md#credential-expiry) without a fault. |
| `ecluse.rule.breaker.state` and the cache gauges | They keep their last value, so a stale reading can outlast the condition. |

{{ task_link(path="@/docs/operations.md", title="Operations reference", description="Probes, exit codes, log fields, metrics, and memory sizing.") }}

{{ task_link(path="@/docs/install-failed.md", title="Investigate a failed install", description="Start from a developer's report instead of a signal.") }}
