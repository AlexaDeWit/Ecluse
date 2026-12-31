+++
title = "Look up a log message"
description = "What the warnings and errors of the proxy, the mirror worker, Pilot and the Dredger mean, and what each one asks you to do."
weight = 38

[extra]
nav_title = "Look up a log message"
group = "Operate and troubleshoot"
kind = "Reference"
reference = "/docs/operations/#logs"
+++

Search this page for a few words of the line. The tables hold the part that never changes, without names and numbers.

A line's `status` is `warn` or `error`, except `ecluse: service exited:`, which is plain text on standard error. A `warn` line usually describes something that Écluse retries by itself, so act on it when it repeats. An `error` line usually needs you.

Two kinds of message are not listed. A process that refuses to start prints the setting and the fix on standard error, and [check the configuration](@/docs/configure.md) finds most of those before you deploy. A refused download explains itself to the client, as [an install failed](@/docs/install-failed.md) shows.

## Mirror worker {#worker}

`ecluse mirror` writes these lines, and so does `ecluse proxy` unless it runs with `--no-worker`. A job is one package version. Search the log for the package name to follow it.

| The line contains | What it means | What to do |
| --- | --- | --- |
| `leaving mirror job un-acked for retry` | One attempt failed. The queue delivers the job again. | Act if the same package repeats. The end of the line gives the reason. |
| `mirror file not copied: ` | One file of a release failed. The other prebuilt files continue, and a source distribution waits for them. | Read the reason at the end. An HTTP `401` or `403` means the write credential or its permissions, `413` a size limit and `429` a quota. |
| `mirror files left for a later delivery of ` | Three files in a row failed, so this attempt stopped early. | Read the `mirror file not copied` lines before it. |
| `the mirror target's credential could not be obtained: ` | Écluse could not get its own token for the mirror. | Check the AWS identity or the configured token. |
| `mirror remains incomplete: ` | The uploads went through, but the mirror does not list the named files yet. | Act if the same files repeat. |
| `worker memory admission refused the mirror job` | The process was short of memory. | Give it more memory, or run the worker as its own `ecluse mirror`. |
| `dropping unrecoverable mirror job: ` | Another attempt cannot change the answer, so the worker deleted the job. | Read the reason. The next four rows explain the ones to act on. The others say that the version is withdrawn, is first-party, or fails your host or integrity settings. |
| `current policy denies ` | Your rules now refuse this version, so it is not copied. | Nothing, if you meant the rule. |
| `the mirror target holds another release of ` | The mirror already has this version with different contents. | Treat it as a possible compromise. Compare the two copies. |
| `mirror target identity conflicts: ` | A file in the mirror has another digest than the public file. | The same as the row above. |
| `artifact integrity mismatch, refusing to publish: ` | The downloaded bytes do not match the published digest. That file was not written, but other files of the release may already be in the mirror. | Look for an egress proxy that rewrites files. If there is none, treat it as a possible compromise. |
| `refusing to mirror without the source version object: ` | The public registry's metadata for this version is missing or inconsistent. The job is deleted. | Compare the reason with the version's page on the public registry. |
| `dead-lettering unmirrorable mirror job` | The file cannot be copied with these settings. It is most often larger than `limits.maxArtifactBytes`. | [Raise the limit](@/docs/operations.md#mirror-file-limit), then redrive the dead-letter queue. |
| `discarding a mirror job after ` | The job used all its deliveries, and no dead-letter queue caught it. | Read the job's earlier lines for the reason. [Attach a dead-letter queue](@/docs/operations.md#poison-mirror-jobs). |

## Mirror queue {#queue}

| The line contains | What it means | What to do |
| --- | --- | --- |
| `worker receive failed, backing off: ` | The worker cannot read the queue. | Check `sqs:ReceiveMessage`, the queue URL and egress. After 11 to 16 minutes `/livez` fails too. |
| `/livez now fails, because the mirror worker has gone ` | The queue has been out of reach for too long, or the worker is stuck. | Fix the cause in the `worker receive failed` lines. [A restart does not repair the queue](@/docs/operations.md#queue-outages). |
| `ack failed; the processed message will redeliver` | The queue refused to delete a finished job, so the job runs again. | If it repeats, check `sqs:DeleteMessage`. |
| `dead-letter realisation failed` | The queue refused a visibility change. | If it repeats, check `sqs:ChangeMessageVisibility`. |
| `dropping a mirror receipt whose visibility could not be renewed: ` | The worker lost its hold on one message, which comes back later. | If it repeats, check `sqs:ChangeMessageVisibility` and the network. |
| `mirror enqueue delivery failed (` | The proxy could not add a job. It logs the first failure and every hundredth. | Check `sqs:SendMessage` and the queue URL. |
| `mirror enqueue buffer full: ` | Jobs arrive faster than the queue accepts them. The next request for the file adds the job again. | Check the queue's latency and errors. |
| `mirror queue at capacity: dropped a mirror job` | The in-memory queue is full. | Raise `queue.maxMemoryDepth`, or use an SQS queue. |
| `the mirror queue has NO DEAD-LETTER TERMINUS` | Nothing keeps a job that can never succeed. | [Attach a dead-letter queue](@/docs/operations.md#poison-mirror-jobs). |
| `could not read the mirror queue's redrive policy` | Écluse cannot tell whether a dead-letter queue is attached. | Grant `sqs:GetQueueAttributes`. |

## Advisory database {#advisories}

The proxy, the worker and the Dredger write these lines. Most of them start with `cve-sync` and the ecosystem's name.

| The line contains | What it means | What to do |
| --- | --- | --- |
| `no advisory artifact has ever been published to ` | Pilot has not published for this ecosystem. | Run `ecluse pilot`, and check that both roles use the same `advisories.url`. |
| `no advisory database could be fetched from ` | The first download has not succeeded. | Check `s3:GetObject`, the bucket name and egress. |
| `sync fetch failed: ` or `sync fetch still failing: ` | A check or a download failed, which can be the first one. A database that is already loaded stays in use. | The same checks. `the object passed its` means `limits.maxAdvisoryDatabaseBytes` is too small. |
| `downloaded artifact refused (keeping last good): ` | The new database failed its checks. | Run the same version of Pilot and the proxy, then let Pilot publish again. |
| `the object store reported no publication time` | The store sends no `Last-Modified`, so the age is unknown. | Use a store that sends it, or fix the gateway in front of the store. |
| `the advisory push age has passed half its maximum` | Pilot has not published for a long time. | Fix Pilot before the age reaches `advisories.maxAgeSeconds`. After that, the advisory rules refuse public versions. |
| `advisory source outage began: ` | A rule has no usable advisory data. | Read `data.cause`, then the `cve-sync` lines. [What each rule does meanwhile](@/docs/operations.md#advisory-outages). |
| `could not sweep stale advisory temp files: ` | Old downloads are left on the volume. | Check that user 65532 can write to `advisories.dataDir`. |

## Pilot {#pilot}

| The line contains | What it means | What to do |
| --- | --- | --- |
| `advisory-source fetch failed transiently on attempt ` | A download from OSV or EPSS failed. Pilot tries again. | Act if it repeats. Check egress to both hosts. |
| `OSV export fetch failed at ` | All attempts failed, so this run published nothing. | The same, and check `advisories.osvExportBaseUrl`. |
| `Aborting OSV compile` | The run published nothing. The line says why: no EPSS scores, too many unreadable records or no records at all. | See [when Pilot stops a compile](@/docs/deployment.md#running-pilot). |
| `has gone quiet` | OSV or EPSS has not changed for longer than usual. Pilot still publishes. | [Check the source itself](@/docs/operations.md#advisory-quiet-time). |
| `Another writer replaced ` | Two Pilots wrote the same object. | Run one Pilot for each store. |
| `Advisory publication stopped: ` | Pilot refused to replace the stored database. | See [the publication guard](@/docs/operations.md#advisory-publication-guard) for each reason. |
| `another writer replaced the object during each of ` | More than one Pilot writes this object. | Run one Pilot for each store. |
| `the rebaseline expects revision ` | The object changed after you read its ETag. | Read the ETag again, check the new object and rerun. |
| `the store does not implement conditional writes` | The store accepts no `If-Match` on a write. | Use Amazon S3, or a compatible store that supports conditional writes. |

## Serving requests {#serving}

The fields named here are under `data`. Most lines carry `data.package`. A refused read or a failed connection also carries the registry's host, in `data.upstream` or `data.origin`. A line about a document over a limit, or one that did not decode, names no registry, so check both the public and the private one.

| The line contains | What it means | What to do |
| --- | --- | --- |
| `the upstream refused metadata access` | A registry answered `401` or `403`. | On the private registry, the caller's token is missing, expired or not allowed. On the public registry, look at your egress proxy. |
| `the upstream refused the metadata read` | A registry answered the code in `data.status`. | Check that registry. |
| `an upstream metadata fetch could not reach the origin` | A connection failed or took too long. | Read `data.transportCause`. Check DNS, TLS and egress. |
| `refused an upstream metadata document: it exceeded the ` | The metadata is larger than a limit allows. | `metadata-body-size` is `limits.maxResponseBytes`, `version-count` is `limits.maxVersionCount` and `nesting-depth` is `limits.maxNestingDepth`. Raise it only if you trust the package. |
| `refused an upstream metadata document: it did not decode` | The registry sent something other than package metadata, often a proxy's HTML page. | Fetch the address yourself and look. |
| `cross-upstream integrity divergence: ` | The private and public copies of a version have different digests. The private copy is served. | Treat it as a possible compromise. Compare the files. |
| `that does not look like the admitted artifact` | The public registry or an egress proxy sent a page in place of a file. | Fetch the address yourself and look. |
| `a file read could not reach the upstream` | A connection failed or took too long. | As for metadata. |
| `redirected a file read to a host that is not its known file store` | The private registry redirects downloads. Écluse follows a redirect only to CodeArtifact's own bucket. | Use a registry that serves the file itself. |
| `public upstream entered cooldown` | A public registry asked Écluse to slow down. New public reads wait. | If it repeats, mirror more or send fewer requests. `data.upstream_host` names the registry. |
| `the request perimeter answered an escaped pre-commit fault` | A fault inside Écluse. The client received a `500`. | [Report it](https://github.com/AlexaDeWit/Ecluse/issues) with `data.perimeterCause` and `data.perimeterDetail`. Remove private names first. |

## Process, credentials and telemetry {#process}

| The line contains | What it means | What to do |
| --- | --- | --- |
| `iteration faulted (retrying in ` | A background loop failed and tries again. The line starts with the loop's name. | Act if it repeats. Pilot tries only once each `advisories.compileInterval`, an hour by default. |
| `permanent fault, failing up: ` | A loop met a fault that a retry cannot fix. The process exits with code `1`. | Fix what the line names. |
| `ecluse: service exited: ` | The process stopped on a fault. | `heap overflow` means that it needs more memory. [All exit codes](@/docs/operations.md#exit-codes). |
| `could not renew a registry credential` | Reads and writes with that credential fail once the current token expires. | Check the AWS identity and `codeartifact:GetAuthorizationToken`. |
| `AWS credential refresh failed (retrying in ` | The pod cannot renew its AWS identity. | Check the role binding, and access to the address that gives the role: STS, the ECS or EKS agent, or the metadata service. |
| `telemetry export error` | The collector refused or did not answer. Serving continues. | Check the endpoint. |
| `no telemetry export endpoint configured` | Telemetry is on, but no address is set. | Set `DD_AGENT_HOST` or `OTEL_EXPORTER_OTLP_ENDPOINT`. |

## Memory and CPU at start {#memory}

| The line contains | What it means | What to do |
| --- | --- | --- |
| `no cgroup CPU quota binds this process` | The container has no CPU limit. | Set `runtime.cores` to the CPU that it requests. |
| `found no cgroup CPU or memory limit` | The container has neither limit. | Set a memory limit, and `runtime.cores`. |
| `mirror artifact byte cap` with ` shed from ` | The worker can copy only files up to the second figure. At `0` it copies none. | Give the pod more memory. |
| `cache aggregate` with ` shed from ` | The metadata cache is smaller than you asked for. | Give the pod more memory, or lower a limit that you set. |
| `still exceeds the heap ceiling by ` | The pod is too small for its settings and may be killed under load. | Raise its memory limit. |
| `an operator GHCRTS may be overriding the configuration` | The `GHCRTS` environment variable conflicts with the `runtime` settings. | Remove `GHCRTS`. |

## Dredger {#dredger}

| The line contains | What it means | What to do |
| --- | --- | --- |
| `mirror sweep cycle halted: ` | The cycle stopped early. | Act on the reason after the colon. |
| `carries no deletion consent marker: ` | You have not allowed deletion on this store. | [Give consent](@/docs/dredger.md#consent-and-what-the-store-is) if you want deletions. |
| `refills itself, so a delete changes nothing: ` | The repository has an external connection or an upstream repository. | Remove the one that the line names. |
| `the mirror sweep is halted and runs no cycle: ` | A cycle reached the deletion cap. | Check what it deleted and why, then restart it. [The deletion cap](@/docs/dredger.md#the-deletion-cap). |
| `no advisory database generation is loaded for the ` | The advisory rules delete nothing in this cycle. | Read the `cve-sync` lines. |
| `the backend refused the delete, ` | The store refused this one version, which is still there. `REASSESSED` means that Écluse withdrew the delete because the evidence changed. | Read the code and the message after it. |
| `deletion outcome is uncertain: ` | The delete call failed, so Écluse cannot tell whether the version is gone. | If the line holds `403`, grant `codeartifact:DeletePackageVersions`. Otherwise a later cycle checks again. |
| `cleanup remains incomplete for versions ` | These versions are still in a store after the deletes. | A later cycle tries again. For a compromised package, [remove them by hand](@/docs/remove.md). |
| `the sweep cannot finish inside the target cycle window of ` | Cycles take longer than you planned. | See [the request budget](@/docs/dredger.md#the-request-budget). |
