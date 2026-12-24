+++
title = "Mirror completion and recovery"
description = "A request can start mirroring before the copy is complete. Écluse lists every file the public registry offers, and what the mirror holds when that registry is out."

weight = 33

[extra]
nav_title = "Mirror completion and recovery"
group = "Detailed behaviour"
kind = "Reference"
reference = "/docs/pypi-setup/#completion-outages-and-recovery"
+++

## A download triggers a version job {#trigger}

An admitted public artifact GET can enqueue mirroring. The job identifies the version. The worker reads current metadata and re-evaluates current policy before copying.

For PyPI, the job covers every supported wheel and source distribution in the admitted version.
For Cargo, it covers the version's `.crate` archive. For RubyGems, it covers every supported platform archive of the admitted raw version.

The worker copies past a file it cannot fetch or publish, logs why, and tries that file again on a later delivery. After three failures in a row that a retry could clear, it leaves the rest, because the registry is then likely out. They are copied by a later delivery, or when each is first downloaded. The file whose download queued the job is tried first, unless it is one a client would build from. Bytes or a mirror copy that contradict the public digest end the job at once, and the next download of a missing file starts a new one.

The file a client would build from, a source distribution or a generic gem, is copied last, and only once every other file is held. A release with a file that can never be mirrored, such as one above the size limit, so never gets its source build.

Every upload needs bytes that match the digest the public registry published. During a public outage a job waits for redelivery instead of copying anything unverified.

## Partial copies stay listed in full {#partial}

The registry can expose physical uploads one file at a time. Through Écluse, a half-copied release lists every file the public registry offers, and the first download of a missing file queues the rest of the copy.

When a file the mirror holds matches the public release by SHA-256 or stronger, and none contradicts it, the public registry's own rows describe that release: its yank marks, publication times and Python requirements. A file that only the private registry holds is added beside them. A private release that shares no file with its public namesake stays as the private registry lists it. Écluse serves none of the namesake's files or metadata for it, and mirrors none into it. The match needs one algorithm that both registries publish, so an index that offers only SHA-512 cannot match a registry that reports only SHA-256. npm keeps the mirrored document, which is the author's own.

Policy decides what the public registry may add. When a rule denies a release after some of its files were copied, Écluse keeps listing and serving the held files, as it does for a complete copy, and refuses the rest. The [Dredger](@/docs/dredger.md) removes copies that a rule now denies.

The mirror repository's own listing is the only proof of a copy, and Écluse keeps no record beside it. A job reads that listing, reads the current public release, and copies what is missing. It then reads the listing again, and the copy is complete when every file the public release offers is there under a matching digest. A duplicate-upload response alone proves nothing. A file whose digest the mirror lists in another algorithm counts only in the job that verified its bytes, so a later job downloads and checks it again.

## What a public outage changes {#outages}

After current private authorisation, Écluse lists and serves the files the mirror holds. Every file of a completed version keeps installing. Metadata companions and RubyGems compact specifications come from the private registry too, so an outage install that needs one works only where that registry serves it. The held files are described by the private registry's own rows, so an upstream yank that it does not carry is not shown until the public registry returns.

A listing built while the public registry could not be read carries `Cache-Control: no-store`, and its `ETag` never matches the complete listing's. A listing carries it too when it omits a release that a rule refuses only until its advisory data arrives. A rule set to `onUnavailable: skip` has decided without that data, so its listing is an ordinary one. No cache between Écluse and the client may keep it, and the complete listing returns with the first public read that succeeds. If the registry asked for a pause, that read waits it out, for [ten minutes at most](@/docs/upstream-behaviour.md).

A timeout, `5xx`, `429`, undecodable or empty answer, or index none of whose entries names a release never counts as absence. A file the mirror lacks answers `503` or `502` until the public registry can be read, and so does a metadata companion the private registry does not serve.

A release copied in part lists only the held files during an outage. A file published after the copy finished, and never downloaded through Écluse, is missing in the same way. If that file is the wheel a client needs and the mirror holds the source distribution, the client can build from source.

A job that needs public metadata waits for the registry, even to confirm a copy that is already whole. npm versions hold one file, so an npm job confirms its copy from the mirror alone. A file that the public registry removes stays in the mirror, and Écluse keeps listing and serving it.

{{ diagram(name="mirror-completion", alt="Mirror writes and completion, from the shared threat model.") }}

## npm metadata has a supported subset {#npm}

The mirror retains supported installation and runtime metadata. It replaces artifact coordinates and verified hashes, and removes source-registry signatures and attestations.

Existing copies are not rewritten automatically after a metadata improvement. Consult the [repair procedure](@/docs/how-it-works.md#npm-mirror-metadata) before deleting and recreating a copy.

## Cargo rows come from the registry that is read {#cargo}

While the public index can be read, its row describes a mirrored crate. During an outage the private registry's own row does, with its publication time and yank state. A registry can reset or omit those fields when it takes an upload, as the [Cargo protocol reference](@/docs/protocol-support.md#cargo) explains.

Current private-upstream authorisation and discovery supply archive addresses. Cargo's discovery document is answered locally, so a new client reaches the index during an outage like an already configured one.

## RubyGems copies every platform {#rubygems}

The worker verifies exact archives and native identities without running Ruby or extracting files to disk. It checks the specification inside each gem against the public `/info` row before it uploads that gem, and uploads the gem alone. The registry builds the compact specification it serves.

The [RubyGems protocol reference](@/docs/protocol-support.md#rubygems) describes which archives the mirror skips.
