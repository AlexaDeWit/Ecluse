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

After current private authorisation, Écluse lists and serves the files the mirror holds. Every file of a completed version keeps installing. Metadata companions come from the private registry too, so an outage install that needs one works only where that registry serves it. Écluse builds a RubyGems compact specification from the held gem when the private registry serves none. The held files are described by the private registry's own rows, so an upstream yank that it does not carry is not shown until the public registry returns.

A listing built while the public registry could not be read carries `Cache-Control: no-store`, and its `ETag` never matches the complete listing's. A listing carries it too when it omits a release that a rule refuses only until its advisory data arrives. A rule set to `onUnavailable: skip` has decided without that data, so its listing is an ordinary one. No cache between Écluse and the client may keep it, and the complete listing returns with the first public read that succeeds. If the registry asked for a pause, that read waits it out, for [ten minutes at most](@/docs/upstream-behaviour.md).

A timeout, `5xx`, `429`, undecodable or empty answer, or index none of whose entries names a release never counts as absence. A file the mirror lacks answers `503` or `502` until the public registry can be read, and so does a metadata companion the private registry does not serve.

A release copied in part lists only the held files during an outage. A file published after the copy finished, and never downloaded through Écluse, is missing in the same way. If that file is the wheel a client needs and the mirror holds the source distribution, the client can build from source.

A job that needs public metadata waits for the registry, even to confirm a copy that is already whole. npm versions hold one file, so an npm job confirms its copy from the mirror alone. A file that the public registry removes stays in the mirror, and Écluse keeps listing and serving it.

{{ <diagram name="mirror-completion" alt="Mirror writes and completion, from the shared threat model." /> }}

## On CodeArtifact, what is tested and what is not {#codeartifact}

Écluse has not been run against a real CodeArtifact. Its tests run the proxy and the mirror worker, for all four package formats, against a model of one built from the AWS user guide and from the checks AWS publishes as recorded on the service. Where neither says what CodeArtifact does, the tests run each plausible answer. Under all of them a fully mirrored package keeps installing with the public registry out, except as this list says:

- **A release copied in parts while clients read it:** when a client downloads one of its files through a read repository that has the mirror as an upstream, CodeArtifact [keeps that repository's copy as it was](https://docs.aws.amazon.com/codeartifact/latest/ug/repo-upstream-behavior.html), without the files that arrive later. AWS documents this. Everything installs while the public registry is up. During an outage only the files in that early copy do. The same holds for a wheel published after the copy. To recover, delete the version from the read repository, not from the mirror. The next read should then find the whole version upstream, though AWS does not say so ([#1990](https://github.com/AlexaDeWit/Ecluse/issues/1990)).
- **More than 5,000 gems:** AWS documents that CodeArtifact's gem directory answers `400` for a repository that holds more. Bundler and `gem install` read that directory first, so Écluse then refuses both, whether the public registry is up or not ([#1991](https://github.com/AlexaDeWit/Ecluse/issues/1991)). Watch the gem count of the repository that `privateUpstream` names. AWS also counts each read of the directory by the gems it returns, so many installs at once can be throttled, and Écluse then answers `503`.
- **Gems for several platforms:** AWS does not say whether one gem version takes more than one platform's file. If it takes one, the first platform copied is the only one that installs during an outage, and every mirror job for the version ends as a failed copy.
- **Gem checksums:** AWS describes its RubyGems index without mentioning any ([#1992](https://github.com/AlexaDeWit/Ecluse/issues/1992)). Without them Écluse can read none of the mirror's gems. They install from the public registry while it is up, and answer `503` while it is out. Declare the gems you publish yourself as [first-party](@/docs/private-reads.md#names), or a public gem of the same name can answer for one.
- **Python digests:** AWS documents SHA-256. One public report shows SHA-512. If yours lists SHA-512 alone, Écluse cannot match a copy to its public release, so a release shows only its held files even while the public registry is up. Its mirror job can still complete a half copy. If that job is lost, or the read repository froze the half copy, or a wheel is published later, nothing adds the missing files. To recover, delete the version from both repositories, and Écluse serves and mirrors the public release again.
- **Python requirements:** one public report shows `requires-python` missing from a listing. If yours lacks it, an unpinned install during an outage can choose a release that does not support its Python version.

Archiving or unlisting a version in CodeArtifact is not a way to block it. For PyPI, Cargo and RubyGems, either one hides the version from the listing Écluse reads. Écluse then judges and serves the public copy as for a version the mirror never held, and the mirror job that download queues fails each time. For npm, an unlisted version still downloads, and an archived one answers `502`. Use a [deny rule](@/docs/policy.md) to block a version.

AWS leaves these open as well. The tests pass whichever way each goes:

- whether large files, crates and gems come from CodeArtifact itself or from its bucket, and with which redirect status
- whether an expired token answers `401`, as a missing one does, or `403`
- whether a listing shows an upload at once
- which optional fields a Cargo index row keeps

To check a deployment, mirror one package of each format, block the public registry in a test environment, and install it with a clean client cache.

```sh
# Free a release that the read repository copied too early.
aws codeartifact delete-package-versions --domain DOMAIN --domain-owner ACCOUNT \
  --repository internal --format pypi --package PACKAGE --versions VERSION
```

## npm metadata has a supported subset {#npm}

The mirror retains supported installation and runtime metadata. It replaces artifact coordinates and verified hashes, and removes source-registry signatures and attestations.

Existing copies are not rewritten automatically after a metadata improvement. Consult the [repair procedure](@/docs/how-it-works.md#npm-mirror-metadata) before deleting and recreating a copy.

## Cargo rows come from the registry that is read {#cargo}

While the public index can be read, its row describes a mirrored crate. During an outage the private registry's own row does, with its publication time and yank state. A registry can reset or omit those fields when it takes an upload, as the [Cargo protocol reference](@/docs/protocol-support.md#cargo) explains.

Current private-upstream authorisation and discovery supply archive addresses. Cargo's discovery document is answered locally, so a new client reaches the index during an outage like an already configured one.

## RubyGems copies every platform {#rubygems}

The worker verifies exact archives and native identities without running Ruby or extracting files to disk. It checks the specification inside each gem against the public `/info` row before it uploads that gem, and uploads the gem alone. The compact specification is served as the [RubyGems protocol reference](@/docs/protocol-support.md#rubygems) describes.

The [RubyGems protocol reference](@/docs/protocol-support.md#rubygems) describes which archives the mirror skips.
