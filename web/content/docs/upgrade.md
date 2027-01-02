+++
title = "Upgrade from one release to another"
description = "What each release changes for a running deployment, what to do before you roll it out, and how to go back."

weight = 36

[extra]
nav_title = "Upgrade notes by release"
group = "Operate and troubleshoot"
kind = "Guide"
reference = "/docs/operate/"
+++

Find the version you run, then read every section above it. Do the steps in the order of the releases, oldest first. The versions before 1.0 can change configuration without a deprecation period, and an unknown or removed key refuses the boot.

To check a new version against your settings before you roll it out, run its image with your document and your environment. `check-config` starts nothing and calls no registry:

```bash
docker run --rm --env-file ecluse.env \
  -v "$PWD/config.yaml:/etc/ecluse/config.yaml:ro" \
  ghcr.io/alexadewit/ecluse:0.5.1 check-config
```

Mount your secret files too when you use the `_FILE` settings, and pass the memory and CPU limits of your deployment. It exits with `0` when the settings are valid, and prints a warning for each role that would refuse them. It cannot see cloud permissions, network rules or the state of your registries.

## 0.5.1 {#v0-5-1}

Upgrade soon if any mount sets `publicationTarget`. When an upload's chunked body has a chunk size that Écluse cannot read, 0.5.0 and older keep reading the connection and answer what follows as a new request. An attacker can use that to choose the answer to another client's request (request smuggling). 0.5.1 closes the connection after such a body.

- **Who is affected:** any proxy with a `publicationTarget`. A client needs no credential, because the fault comes before your registry checks who is publishing. On npm it must name a package that your `firstParty` list covers, which is no secret. If you set [`ECLUSE_SERVER__AUTH_TOKEN`](@/docs/deployment.md#edge-authentication-and-client-credentials), the client needs that token.
- **What it takes:** a proxy or load balancer in front of Écluse that passes the malformed body on and shares its connections to Écluse between clients. nginx 1.30.9, HAProxy 3.5.2, Traefik 3.8.3 and Envoy 1.40.2 refused each malformed body tried against them. AWS Application Load Balancer has not been tested, so do not count on it to refuse them.
- **If you cannot upgrade yet:** turn publishing off in the settings of your proxies. Remove `publicationTarget` from every mount there, and every `ECLUSE_MOUNTS__<ECOSYSTEM>__PUBLICATION_TARGET__*` variable. Once they restart, the proxies answer every upload with `405`. A URL left behind keeps uploads on and the fault with them, and any other one left behind can stop the boot. If your roles share one document, give the proxies their own copy. Keep `publicationTarget` in the Dredger's, because the Dredger uses it to refuse a setup where it could delete your own packages.

**Before you roll**

- Check who issued the TLS certificates of your own registries and endpoints. The image follows Mozilla's list of certificate authorities, which dropped five roots: Buypass Class 2 Root CA, Buypass Class 3 Root CA, Certigna Root CA, QuoVadis Root CA 1 G3 and QuoVadis Root CA 3 G3. A store whose certificate comes from one of them needs [your own CA bundle](@/docs/deployment.md#trusted-certificate-authorities).
- Look for a dependency with a URL, such as `helper @ https://example.com/helper.tar.gz`, in the Python packages that you publish through Écluse. An upload that declares one now answers `400`, and so does one with a `requires_dist` value that is not a package name and an optional version requirement. Publish the helper to your registry and depend on its version.
- Make the termination grace period at least 3 seconds longer than `ECLUSE_SERVER__SHUTDOWN_DRAIN_TIMEOUT`, and 8 with telemetry on. A stop that has to cut connections can now take 2 seconds longer than that timeout ([Graceful shutdown](@/docs/operations.md#graceful-shutdown-and-pod-drain)).

**What changes**

- A response over 64 KiB no longer hangs on a new HTTP/2 connection. In 0.5.0 and older, a connection's first requests could stop after 64 KiB and wait until the time limit cut them. About 1 in 100 new connections did so in our tests. HTTP/1.1 was not affected. The fix comes from newer releases of the HTTP server libraries, warp 3.5 and http2 5.5.
- A client that sends its request headers very slowly over HTTP/1.1 is no longer cut off after 30 seconds. Any byte now keeps its connection open, as any frame does over HTTP/2, so let the proxy or load balancer in front of Écluse time out slow clients ([What the edge provides](@/docs/deployment.md#edge-and-listener)).
- The image's C libraries come from NixOS 26.11, because 26.05 gets no more security fixes.
- The library that does the TLS cryptography moves from crypton 2.2.9 to 2.2.11, with the security fixes its authors made in between. None of them is known to affect Écluse.

**To go back to 0.5.0**

Start the older image with the same settings. The request smuggling fault and the HTTP/2 hang come back with it.

## 0.5.0 {#v0-5-0}

**Before you roll**

- Merge any key that your YAML document writes twice. The last one used to win in silence. The boot now refuses the document and names each repeated key.
- Check that no secret is empty or holds a line break. The boot now refuses one, and drops a Windows line ending from a `_FILE` secret.
- Read your `DenyByIdentity` and `AllowByIdentity` rules again. A Python or Cargo name now matches in any spelling, such as `PyYAML` and `pyyaml`, and a Python version does too, such as `1.0.0` and `1`. A deny that never matched starts to match, so new requests are refused and the Dredger deletes the copies it names. Preview that with [`ecluse dredger --dry-run`](@/docs/remove.md). An allow that never matched starts to admit the versions it names at once, without the minimum age and past `DenyIfCve` and `DenyIfEpss` at their default precedence. Remove any allow you no longer want.
- Correct any `identity` or `scope` that no package can carry, such as an empty one or `pyyaml==6.0`. The boot now refuses it.
- Let the proxy reach its region's [CodeArtifact file bucket](@/docs/private-reads.md#file-bucket) when it reads files from CodeArtifact.
- Raise the response timeout of your load balancer. A file download can now run for 300 seconds, up from 60 ([What the edge provides](@/docs/deployment.md#edge-and-listener)).
- Run the new version's [`ecluse dredger --dry-run`](@/docs/remove.md) before you let it delete. It now deletes a denied version that CodeArtifact lists as `Unlisted`, from the mirror and the private cache. 0.4.0 tried to and could not. An npm client whose lockfile already names such a version can still download it, from CodeArtifact or through Écluse. This follows AWS's documentation and has not been run against a real CodeArtifact.
- Raise the termination grace period by 5 seconds when telemetry is on, for the last export ([Graceful shutdown](@/docs/operations.md#graceful-shutdown-and-pod-drain)).
- Look for an EKS Pod Identity association on the service accounts that Écluse runs under. Écluse used to ignore it, and could run as the node's role without a message. It now takes the associated role, so give that role its [grants](@/docs/deployment.md#role-identities-and-least-privilege) and let the pod reach the [Pod Identity agent](@/docs/deployment.md#network-egress) first. Check a service account that also has an IRSA annotation, because EKS then gives the pod the associated role alone.
- Verify the image against its new signer, `publish.yml` on `main`. The [README](https://github.com/AlexaDeWit/Ecluse#verifying-the-image) has the command for each version.

**Order**

Update every proxy before any worker. An older proxy hides the missing files of a version that a new worker has copied only in part, until you update that proxy. A proxy with an embedded worker can do this to the older proxies beside it while the roll lasts.

**What changes**

- Écluse keeps no record beside the mirror repository, and `mirrorState.url` is no longer read. A config that still sets it loads. No copy needs migrating. A half-finished copy is finished by the next download of a missing file.
- A mirrored PyPI, Cargo or RubyGems release is described by the public registry's rows while that registry can be read. A later yank shows, and so does a file published after the copy. During a public outage the listing shows the files, yank marks and publication times that the private registry holds ([Mirror completion and recovery](@/docs/mirror-behaviour.md#partial)).
- A PyPI, Cargo or RubyGems release of your own that shares no file with its public namesake gains none of that release's files. For PyPI and RubyGems, a direct download of one of those public files used to work, and now answers `404`.
- An npm package that no public version is admitted for now keeps the `latest` tag that the private registry gives it. Écluse used to name the highest stable version. Check that tag on your own packages, because a plain `npm install` follows it.
- A failed refresh of AWS credentials no longer ends the process. It logs a `warn` line that starts `AWS credential refresh failed` and tries again within about a minute. The held credentials stay in use until they expire.
- Monitors move. A missing package or version now has the value `not_found`, where it had `unavailable` or `upstream_status`. A metadata read answered `408`, `429` or `5xx` logs at `warn`, not `error`. `ecluse.upstream.fetch.errors` also counts failed file reads, and names a timeout `timeout`, where it had `connection`. [What to alert on](@/docs/alerting.md) has the current queries.
- A RubyGems release keeps its supported files when rubygems.org also lists one that Écluse does not serve, such as a [content-addressed gem](@/docs/protocol-support.md#gem-rows). The whole release used to disappear, so your rules now judge releases that clients could not see before. `DenyIfYanked` can now confirm a yank for these gems.
- The mirror worker now copies gems that RubyGems releases before 3 built, and wheels that carry Core Metadata 2.0. It used to refuse them, so expect new copies of older releases as they are downloaded. `gem install` works for those gems too, where it answered `502`. Publishing through Écluse accepts such gems as well. Whether CodeArtifact takes a gem without checksums, or a wheel with Core Metadata 2.0, is untested.
- Cargo prints the reason alone when Écluse refuses a `cargo publish`, where it printed the response headers and body.
- A role on EKS can use EKS Pod Identity in place of IRSA, with no setting in Écluse. Nobody has tried this on a real EKS cluster yet. When the Pod Identity agent fails or refuses the pod, Écluse now has no AWS identity. Before, it could run as the node's role. The deployment guide says [what each role does then](@/docs/deployment.md#role-identities-and-least-privilege).
- A listing whose every version is refused logs one `info` line for each request.
- A Dredger with a `quotaOverrides` entry that its store never uses now sweeps at the default pace, where it had no limit.
- `/livez` on a process that runs the mirror worker fails after 660 to 960 seconds without progress, where it was 660.
- `ecluse dredger --once` exits with `1` when it is stopped early.
- Clients fetch each npm, PyPI and Cargo listing again once, because every `ETag` changes.

**To go back to 0.4.0**

1. While the new workers still run, let the queue empty, so that they finish the copies they started. Their logs name a version they could not finish in a line that starts `mirror file not copied` or `mirror files left for a later delivery`. Delete each one that is still incomplete from the mirror, because 0.4.0 would hide its missing files for good.
2. Stop the new workers. A proxy with an embedded worker stops with it.
3. Set `mirrorState.url` again if a PyPI, Cargo or RubyGems mount has a `mirrorTarget`. 0.4.0 refuses to boot without it. Keep the old state bucket and its grants until you are sure that you will not go back.
4. Write each identity rule in [the spelling that 0.4.0 matches](@/docs/configuration.md#rule-policy), because it ignores the others without a message.
5. Where a pod uses EKS Pod Identity, bind the role with IRSA and then delete the association, because 0.4.0 ignores Pod Identity and can run as the node's role.
6. Start the older proxies, then the older workers.

## 0.4.0 {#v0-4-0}

**Before you roll**

- Remove `limits.maxArtifactCount` from the document and `ECLUSE_LIMITS__MAX_ARTIFACT_COUNT` from the environment. No key replaces it.
- Give a PyPI `publicationTarget` and `mirrorTarget` both addresses, in every role's settings: `url` is read and `uploadUrl` is written. `ecluse dredger` now refuses a publication target that names the same registry as its mount's `privateUpstream` ([Endpoint collisions](@/docs/configuration.md#endpoint-collisions)).
- Remove `uploadUrl` from every npm target. That protocol derives the upload address from `url`, so check that `url` names the registry you write to.
- State `appliesTo` on every `DenyIfYanked` and `DenyIfDeprecated` rule. `[admission]` refuses new versions and keeps every stored copy. Adding `revocation` lets the Dredger delete a stored copy when its publisher withdraws the version. In 0.3 a rule that stated nothing also deleted a copy whose own stored metadata carried the flag ([Where a rule applies](@/docs/configuration.md#where-a-rule-applies)).
- Look for public npm packages with a git, tarball URL or `jsr:` dependency. The new default rule `deny-external-dependencies` stops them resolving, and copies you already hold keep serving. To keep admitting one, add an `AllowByIdentity` rule at a precedence above 300 ([Rule policy](@/docs/configuration.md#rule-policy)). Publishing such a package of your own through Écluse answers `400`, whatever the rules say.
- Add a `preStop` sleep on Kubernetes. A stopping proxy refuses every new connection at once, and `/readyz` no longer reports that it is draining ([Graceful shutdown](@/docs/operations.md#graceful-shutdown-and-pod-drain)).

**Order**

Update every worker before you enable a Cargo or RubyGems mount, because an older worker cannot run their jobs.

**What changes**

- A failed private read no longer falls back to the public package. It answers `503` when the private registry is unavailable and `502` when its reply is unusable ([Why private reads behave differently](@/docs/private-reads.md)).
- A listing whose every version is refused answers `404`, where it was `403`. A refused download still answers `403`.
- `limits.maxVersionCount` no longer bounds served npm and PyPI listings ([Upgrade existing limits and admission pins](@/docs/operations.md#upgrade-existing-limits-and-admission-pins)).

**To go back to 0.3.3**

Turn off the Cargo and RubyGems mounts on the proxies, and let the new workers finish the jobs in the queue, because 0.3.3 knows neither ecosystem's jobs. Start 0.3.3 with the settings it had. It refuses the keys that 0.4.0 added, such as `dredger.withdrawalCheckInterval` and a PyPI publication `uploadUrl`, whose address goes back into `url`.

## 0.3.1, 0.3.2 and 0.3.3 {#v0-3-patches}

- **0.3.1:** `pip` installs work again through a proxy whose upstream compresses files. Nothing to do.
- **0.3.2:** Successful requests and ordinary policy denials log at `debug`. Set `observability.logLevel: debug` to see them, or count them from the metrics. A public registry that answers `429` gets no further requests until its cooldown ends ([When a public registry throttles requests](@/docs/upstream-behaviour.md)).
- **0.3.3:** The image trusts 118 certificate roots, down from 172. Every default registry still connects. If a registry of yours uses a public certificate, test the connection first ([Certificate trust](@/docs/deployment.md#trusted-certificate-authorities)).

## 0.3.0 {#v0-3-0}

**Before you roll**

- Rewrite each endpoint as a tagged object. `mirrorTarget: https://…` becomes `mirrorTarget: {codeArtifact: {url: https://…}}`, and `privateUpstream`, `publicUpstream` and `publicationTarget` change the same way ([Store tags](@/docs/configuration.md#store-tags)).
- Move the settings beside them under the tag. `mirrorTargetToken` and `publicationTargetToken` become `token`, and `mirrorTokenDuration` becomes `tokenDuration`.
- Rename `publicationAllow` to `firstParty`. These names now read only from the private registry, so a name it lacks answers `404` and never comes from the public one. The boot refuses first-party names on a mount with no `privateUpstream` ([First-party namespaces](@/docs/configuration.md#first-party-namespaces)).
- Remove `divergencePolicy`. `warn` still loads and does nothing, and `fail-closed` refuses.
- Set `advisories.url` when a `DenyIfCve` or `DenyIfEpss` rule is active, or remove the rule. The boot refuses it without a store.
- Look for public npm packages that run install scripts. The new default rule `deny-scripts` refuses them, and copies you already hold keep serving. To keep admitting one, add an `AllowByIdentity` rule at a precedence above 300, or turn the rule off under `mounts.npm.rules`.
- Remove a `publicUpstream` that names the same registry as the mount's `privateUpstream`, and use one tag for a registry that two endpoints share. The boot refuses both.
- State `onUnavailable` and `remainingAdvisories` on an `AllowIfRemediatesCve` rule of your own ([The remediation fast lane](@/docs/configuration.md#the-remediation-fast-lane)).
- Give every role that reads a CodeArtifact `privateUpstream` the grant `codeartifact:DescribeRepository`, on that repository and on each repository upstream of it. The boot refuses a private repository that draws on a public registry.
- Give Pilot the same mounts as the proxy. It now compiles one file for each enabled mount, and refuses to boot when it has a store and no mount.
- Give Pilot `s3:GetObject` and `s3:ListBucket` on its prefix beside `s3:PutObject`. The object store must enforce `If-Match` and `If-None-Match` on writes.

**Order**

1. Run the new Pilot first. It publishes schema 5 under new names, such as `npm-osv-schema5.db`. New consumers never read an older file, and older consumers keep reading theirs.
2. Update every worker, and stop the old ones. A new worker reads both job schemas, and an old one cannot read schema 2.
3. Update the proxies, which write schema 2 jobs. A proxy with an embedded worker does both, so stop every old one before you start a new one on the same queue.

**What changes**

- With an advisory store set, the default rule `deny-known-malicious` starts. `remediation-fast-track` can now admit a version that fixes some of its advisories and not all.
- Both rules refuse while advisory data is unavailable. A mount with a store is not ready until its first advisory file arrives, and refuses public versions once that file is too old ([What happens when advisory data is missing](@/docs/advisory-behaviour.md)).
- `DenyIfEpss` passes an advisory that has no score, where it refused one. Add `DenyIfCve` to cover those.
- Listings are compressed when the client accepts gzip. Turn that off with `server.metadataGzip` if your load balancer already compresses.

**To go back to 0.2.0**

Stop the new proxies, and let the new workers finish the queue or clear it. Older workers cannot read schema 2 jobs. The older advisory files are still in the bucket, but nothing refreshes them until the old Pilot runs again.

## 0.2.0 {#v0-2-0}

The boot refuses a `mirrorTarget` or `publicationTarget` on the host of a public upstream, and a `publicationTarget` that is another mount's endpoint.
