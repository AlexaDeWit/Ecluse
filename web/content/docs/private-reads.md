+++
title = "Private reads and credentials"
description = "A private repository is a trusted source. The caller still needs permission to read it."

weight = 41

[extra]
nav_title = "Private reads and credentials"
group = "Detailed behaviour"
kind = "Reference"
reference = "/docs/how-it-works/#a-request-step-by-step"
+++

## Private copies do not re-enter public admission {#trust}

Écluse reads private packages using the caller's credentials. Private metadata must meet the trusted integrity floor.

A conventional private npm artifact hit bypasses that metadata path and relies on the client's integrity verification.

Cargo reads private crates through `privateUpstream` like every other ecosystem. A crate there is trusted private content.

Changing a public admission rule does not immediately block an existing private copy. See [Admission, revocation, and retained copies](@/docs/revocation.md).

{{ <diagram name="metadata-admission" alt="Version discovery and admission, from the shared threat model." /> }}

## The caller and worker have different authority {#credentials}

The caller's credential authorises private reads and, by default, publication. The mirror worker has its own write credential.

A worker token does not give the caller private access. An explicit private authentication refusal stops the request rather than falling back to a public source.

Cargo keeps its native refusal statuses, which the [private access policy](@/docs/configuration.md#first-party-namespaces) lists.
Cargo's discovery document is answered locally after edge authentication, so it never carries a private registry's answer.

When `server.authToken` is set, the shared edge token also travels to the private registry. That mode cannot preserve a different registry identity for each caller.

## A failing private registry stops the mount {#private-outage}

This matters on every mount that sets `privateUpstream`, because Écluse reads it on each listing and download. The private registry's answer decides what the client receives.

| Private registry answer | What Écluse does |
| --- | --- |
| A document for the requested name | Merges it with the admitted public versions. When the document admits no version, for example because every version fails the trusted integrity floor, and the public registry fails, Écluse answers `503`, or `502` for a public reply it cannot use. When neither registry lists a version, Écluse answers `404`. |
| `404` | Serves admitted public content. When the public registry also answers `404`, no registry holds the name and Écluse answers `404`. A public document that lists no version answers `404` as well. When the private registry holds the version but not the requested file, Écluse reads the file from the public registry under your rules, provided the held files [match that public release](@/docs/mirror-behaviour.md#partial). A private release of the same name and version that does not match answers `404`. When no public version passes your rules, the listing answers `404` with the deciding rules, as on a mount without a private registry. A PyPI body carries only `server.helpMessage`, so on PyPI the rules are only in the proxy's logs, in [one `info` line for each refused listing](@/docs/operations.md#logs). When the public registry fails instead, Écluse answers by the cause: `503` when it is unavailable, forwarding its `Retry-After`, and `502` for a reply Écluse cannot use. A first-party name answers `404`. |
| `401` or `403` | Refuses with the statuses the [private access policy](@/docs/configuration.md#first-party-namespaces) lists. |
| A transport error, a timeout, a `5xx` or a `429` | Refuses with `503` for every name and serves no public content. When the private registry sent `Retry-After`, Écluse forwards it. |
| A redirect Écluse does not follow, any other status, a document for another name, or a document Écluse cannot decode or that exceeds its bound | Refuses with `502` for every name and serves no public content. |

Écluse follows a redirect from the private registry in [one case only](#file-bucket). These statuses apply to listings, metadata and artifacts on every ecosystem, and a first-party name keeps its own wording. RubyGems discovery reads the private `/versions` directory as a whole, and the [protocol reference](@/docs/protocol-support.md#rubygems) describes how a failure there refuses discovery.

A private package whose name you have not declared first-party can share its name with a public package. If Écluse served public content while the private read failed, the public package would replace the private one as soon as its version passed your rules, and builds would switch packages without notice. Declaring every private name cannot close that gap reliably, because most registries give no complete list of first-party names.

So the mount's availability follows the private registry's. A private outage stops every build through the mount, including builds that need only public packages. A public outage with a healthy private registry still serves the private versions. Écluse logs each failed private metadata read with its cause.

## CodeArtifact can hand a download to its S3 bucket {#file-bucket}

AWS documents that CodeArtifact [redirects npm downloads to Amazon S3](https://docs.aws.amazon.com/codeartifact/latest/ug/npm-auth.html), and that every format but Python and Swift [needs the bucket](https://docs.aws.amazon.com/codeartifact/latest/ug/create-s3-gateway-endpoint.html). So on a `privateUpstream` under the `codeArtifact` tag, Écluse follows one redirect of a file download:

- only to the asset bucket AWS lists for the endpoint's own region, over HTTPS on port 443
- as a new request that carries no login, no cookie and nothing else of the caller's but the two cache validators, `If-None-Match` and `If-Modified-Since`
- never a second time, and never for a listing, the public registry, a publication or another store tag

Any other redirect of a file answers `502`. A failure from the bucket, `404` included, is a failed private read, so the public registry never answers for it. The proxy logs a warning with the host and the cause for each one that fails before the client is answered. The address CodeArtifact returns is signed and grants the read by itself, so Écluse never logs it, traces it or passes it to a client.

A `HEAD` for a file is sent to CodeArtifact as a `GET`, because the signed address works for one method, and Écluse leaves the body unread.

There is nothing to configure and no permission to grant. The proxy needs network access to that bucket, by an S3 gateway endpoint or its egress rules.

## First-party names stay private {#names}

A first-party declaration selects the private source exclusively. A missing first-party package stays missing. Écluse does not look for the same name publicly.

The declaration limits package names, not callers. Registry authentication still decides who may read or publish.

## Digest conflicts raise an alarm {#conflicts}

When eligible public and private metadata disagree on digests, Écluse logs the conflict and increments its divergence counter.

The private copy can remain listed and readable because the private repository is trusted. A disagreement proves neither copy correct.

Divergence alone never authorises cleanup.
