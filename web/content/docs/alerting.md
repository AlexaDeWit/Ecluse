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

The samples use Datadog's query syntax. Their signal names are checked against the source, but the queries have not run against a live account. The signals behind them are OpenTelemetry metrics and JSON log lines, so any backend can express the same conditions. Before you use a sample:

- Replace `env:production` and the service names, and add the tags that separate your deployments.
- Check the metric and tag names your collector delivers, because pipelines rename them.

A counter of failures sends no data until the first failure, so treat missing data there as healthy.

Metrics need [telemetry turned on](@/docs/operations.md#telemetry-opt-in). Log queries need the JSON log format and an index that keeps `warn` and `error`.

## Serving {#serving}

### Any line at `error` {#errors}

Écluse keeps `error` for [failures that need attention](@/docs/operations.md#alerting-on-error), so this one query covers advisory outages, retired mirror jobs, failed cleanup and escaped faults. A process that dies writes its last line to standard error as plain text, so [watch for restarts](#platform) too.

```text
env:production service:ecluse* status:error
```

Read the message first. One failed read from a registry logs at `warn` instead, and [registry failures](#registry-failures) shows whether it lasts.

### A rising share of failed responses {#failed-responses}

Builds may be failing. The query leaves out `501`, which Écluse answers on purpose for routes it does not implement, such as npm search.

```text
sum:http.server.request.count{env:production AND service:ecluse-proxy AND http.response.status_code:5* AND NOT http.response.status_code:501}.as_count()
/ sum:http.server.request.count{env:production AND service:ecluse-proxy}.as_count()
```

Check your private registry first, because [its outage stops every build on the mount](@/docs/private-reads.md#private-outage). The proxy's `warn` lines name the registry that failed. Two other things move this share, and no tag separates them. It counts the backpressure described under [refusals](#refusals), and it counts health probes, including the `503` that `/readyz` gives while a pod starts.

### A proxy that stops reporting {#silent-proxy}

A dead proxy sends no errors. Every running proxy reports its memory budget at each metric export, with or without traffic, so alert when this series has no data.

```text
max:ecluse.serve.admission.memory.budget_bytes{env:production AND service:ecluse-proxy}
```

Call `GET /livez` first. If it answers, the fault is in the telemetry path. A `warn` line containing `telemetry export error` or `telemetry export still failing` gives the cause of a failed export. Without either line, look at the collector and beyond. Group by a tag that identifies one instance if you need to catch one silent replica among several.

### Refusals that persist {#refusals}

A few `503` responses with `Retry-After` are normal backpressure. A share that stays up means the pod is too small for its load.

```text
sum:ecluse.serve.admission.memory.shed{env:production AND service:ecluse-proxy}.as_count()
sum:ecluse.serve.admission.shed{env:production AND service:ecluse-proxy}.as_count()
sum:ecluse.serve.admission.overflow.shed{env:production AND service:ecluse-proxy}.as_count()
sum:ecluse.serve.admission.overflow.full{env:production AND service:ecluse-proxy}.as_count()
```

| Series | What a rise means |
| --- | --- |
| `memory.shed` | The memory gate refused the request. Check the [memory plan](@/docs/operations.md#memory-admission). |
| `admission.shed` | The request found no free CPU slot in time. |
| `overflow.shed` | The request got a place in the queue, but its wait ran out before it was admitted. |
| `overflow.full` | Every queue place was taken. |

Look for one client sending most of the traffic before you add replicas or cores. Every refusal counts once under the gate that refused it, and can count again in `overflow.shed` or `overflow.full`, so do not add the series together. Uploads refused because the publish budget is full have their own counter, `ecluse.publish.body.shed`.

## Registries and package integrity {#registries}

### A registry that keeps failing {#registry-failures}

Installs that need the registry fail, and a private registry that fails stops every install on its mount. A missing package does not count here, because it has its own cause, `not_found`.

```text
sum:ecluse.upstream.fetch.errors{env:production AND service:ecluse-proxy AND cause IN (upstream_status,timeout,connection)} by {upstream,cause}.as_count()
```

`upstream` says whether the private or the public registry failed. The proxy's `warn` lines name the host, and usually the status or fault. A few errors are ordinary, so alert on a rate that lasts.

A registry or an egress proxy that answers `401`, `403`, or a page that is not package metadata uses other causes. Watch those on the public registry only, because on the private one `other` also counts callers whose token expired.

```text
sum:ecluse.upstream.fetch.errors{env:production AND service:ecluse-proxy AND upstream:public AND cause IN (other,decode)} by {cause}.as_count()
```

### A public registry throttling you {#throttled}

Each `429` makes that process [pause its reads from that host](@/docs/upstream-behaviour.md), and requests that need the host get `503` meanwhile.

```text
sum:ecluse.upstream.requests{env:production AND status:429} by {server.address}.as_count()
```

A public `503` with `Retry-After` pauses reads as well. The `warn` line `public upstream entered cooldown` covers both and names the host. Look for a burst you can remove, such as a cold CI cache or a recent rise in replicas. [Public registry traffic](@/docs/operations.md#registry-traffic) explains what each operation costs.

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

Look at the object's publication time in the advisory bucket. An old object means Pilot stopped publishing, and [its log says why](@/docs/operations.md#advisory-publication-guard). A recent object means the role has not loaded it, and the `cve-sync` lines say whether it could not fetch the object or refused it. Do not restart a proxy that still holds usable data, because it starts again with none.

The gauge reports nothing before the first database loads, or when the bucket gives no publication time. The `cve-sync` lines at `error` cover both cases.

## Mirroring {#mirroring}

### Mirror jobs that fail or are given up {#mirror-jobs}

Builds still work, but new versions are not reaching your registry, so a public outage would take them away. A `discarded` job is one that ran out of deliveries with [no dead-letter queue](@/docs/operations.md#poison-mirror-jobs) to catch it. Any of those deserves an alert. If a dead-letter queue is attached, check that the worker may call `sqs:GetQueueAttributes`, then restart it, because it reads the queue's policy only at boot.

```text
sum:ecluse.mirror.jobs.processed{env:production AND result:discarded}.as_count()

sum:ecluse.mirror.jobs.processed{env:production AND result:failed}.as_count()
/ sum:ecluse.mirror.jobs.processed{env:production}.as_count()
```

Each retry counts as `failed`, so alert on a lasting share rather than on one failure. A job that the worker [gives up on at once](@/docs/operations.md#poison-mirror-jobs) also counts as `failed` and never reaches the dead-letter queue, so only its `error` line tells you. The worker's `warn` and `error` lines give the reason. If every package fails, suspect a permission, a quota or the network.

### Jobs that never reach the queue {#enqueue}

The builds succeed, but those versions get no private copy until someone downloads them again.

```text
sum:ecluse.mirror.enqueue.failures{env:production}.as_count()
```

The proxy warns on the first full buffer and the first refused job, then on every hundredth of each, so look back to the process's start to see which it was. For a refusal, check `sqs:SendMessage` on the proxy's identity and the path to SQS. You do not need to replay anything.

### Registry tokens that cannot be renewed {#credentials}

Mirroring stops when the current token expires. Developers use their own tokens, so installs keep working. Each failed renewal logs a `warn` line that starts `could not renew a registry credential` and gives the cause, often before the token expires. After that, mirror jobs count as `failed`. A missing token alone does not halt the Dredger. It logs an `error` when it cannot read a package's metadata and [decides that package on identity alone](@/docs/dredger.md#what-is-deleted-and-what-never-is), so its identity and advisory denies still delete. A failed refresh of the AWS identity itself logs a `warn` line that starts `AWS credential refresh failed`. Écluse keeps the credentials it holds and retries, waiting at most a minute between attempts, so AWS calls fail only once those expire, and recover on the first refresh that succeeds.

```text
sum:ecluse.credential.refresh{env:production AND result:failed} by {provider}.as_count()
```

`ecluse.credential.token.ttl.seconds` shows the time left. Read the cause on the warning, then check the [token permissions](@/docs/permissions.md#aws) on the service's identity and look for the refused `GetAuthorizationToken` call in CloudTrail.

## Cleanup and background work {#background}

### A Dredger that has halted {#dredger-halted}

Denied versions stay in your registry and keep serving. A halted Dredger repeats its line after each `cyclePause`, an hour by default, and a cycle that halts late takes longer. Use a window well over an hour.

```text
env:production service:ecluse-dredger status:error ("mirror sweep cycle halted" OR "the mirror sweep is halted")
```

The line gives the reason. If it names the [deletion cap](@/docs/dredger.md#the-deletion-cap), do not restart yet. The cap exists to stop an advisory database that denies too much, and a restart grants a fresh allowance.

### A jump in deletions {#deletions}

A bad advisory database or a mistaken rule deletes copies you meant to keep, and a deletion can be permanent.

```text
sum:ecluse.dredger.versions{env:production AND result:deleted} by {target}.as_count()
```

Read the Dredger's audit lines, which name each version, the rule and the advisory generation. They log at `info`, so keep that level for this service and in its log index. Stop the Dredger while you decide whether they are right.

### A background loop that never recovers {#background-loops}

Each retry is only a warning, so a loop can fail for days without an `error`. Alert on a sustained rate.

```text
env:production service:ecluse* status:warn ("iteration faulted" OR "worker receive failed")
```

The text before `iteration faulted` names the loop. Pilot tries only once each `advisories.compileInterval`, an hour by default, so give `pilot-export` a window of several hours. `worker receive failed` means the mirror worker cannot read its queue. Its `/livez` fails after 11 to 16 minutes without progress, which restarts the pod, and a restart does not repair a missing queue or permission ([Queue outages](@/docs/operations.md#queue-outages)).

## What your platform has to tell you {#platform}

Écluse sends no metric for these conditions. Your orchestrator and queue already measure them.

| Condition | Where to find it | Check first |
| --- | --- | --- |
| A role that stays unready or keeps restarting | Kubernetes or ECS | The body of `/readyz`, which names each waiting mount or says `halted`. For a process that ended, its [exit code](@/docs/operations.md#exit-codes). |
| Messages in the mirror's dead-letter queue | CloudWatch `ApproximateNumberOfMessagesVisible` | The worker's log lines for the package in the message. After you fix the cause, redrive the queue. The worker applies current policy to each job again. |
| Mirror jobs waiting too long | CloudWatch `ApproximateAgeOfOldestMessage` | Whether the workers are healthy, then whether there are enough of them. |

## Signals that look like alerts {#misleading}

These series move for ordinary reasons. Chart them, and use the entries above for alerts.

| Signal | Why it misleads |
| --- | --- |
| Anything with the value `not_found` | A client asked for a package or version that no registry holds, or a private registry does not hold a public package. A misspelled name raises it. |
| `ecluse.rule.denials` with `reason_class:policy` | A rule or a `firstParty` declaration refused a request as you intended. |
| `ecluse.credential.token.ttl.seconds` at zero | Écluse renews on demand, so an [idle token expires](@/docs/operations.md#credential-expiry) without a fault. |
| `ecluse.rule.breaker.state` and the cache gauges | They keep their last value, so a stale reading can outlast the condition. |

{{ <task_link path="@/docs/operations.md" title="Operations reference" description="Probes, exit codes, log fields, metrics, and memory sizing." /> }}

{{ <task_link path="@/docs/install-failed.md" title="Investigate a failed install" description="Start from a developer's report instead of a signal." /> }}
