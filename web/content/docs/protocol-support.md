+++
title = "Protocol reference"
description = "Which registry protocols an Écluse server speaks, and what each endpoint answers, per ecosystem."
weight = 6
+++

Use this reference to check supported registry endpoints, retained metadata, and protocol limits.
The route tables render from the same OpenAPI document Écluse publishes as JSON.

## Supported registries

| Registry | Status |
| --- | --- |
| npm | Served, mirrored, and published |
| PyPI | Served, mirrored, and published |
| Cargo | Sparse HTTPS reads, mirroring, and first-party publication, Cargo 1.74+ |
| RubyGems | Named-gem reads, complete platform mirrors, and native first-party publication |

A **served** registry answers reads: the metadata a client resolves against and the artifact
bytes it installs, both gated by the same rules, integrity floors, and egress controls.

[Complete PyPI setup](@/docs/pypi-setup.md) explains how to configure these capabilities together.

A `pypi` mount accepts native multipart publication when `publicationTarget` is configured.
The upload route otherwise answers `405`. Caller Basic credentials retain both username and
password, including an empty username. The first-party guard relays the original bytes and
Content-Type only for an upload with these parts:

| Part | The relay requires |
| --- | --- |
| `:action` | Exactly one, with the value `file_upload`, which every uploader sends. Any other value, such as `remove_pkg` or `doc_upload`, answers `501`. |
| `name` | One or more, which all name the same project. |
| `version` | Exactly one, a PEP 440 version. |
| `content` | Exactly one file part, whose file name parses as a wheel or source distribution of that project at that version. |
| `requires_dist` | Any number, each a name with an optional version requirement and marker. One that names a URL is refused, because a client would fetch it from outside Écluse. |

An upload that breaks any other rule in the table answers `400`. The guard compares versions under
PEP 440 and wheel project names under PEP 503, so `Acme.Widget-1.0-py3-none-any.whl` matches
`acme-widget` at `1.0.0`. It reads the `content` part's file name, never the file data, so
a URL dependency that only the archive's own metadata names still passes. An upload
also answers `400` when its file name:

- holds a character other than an ASCII letter or digit, `-`, `_`, `.`, `!` or `+`
- has a version that does not start with a digit, or that holds a `-`, which no build tool writes
- is not a wheel, and is not the PEP 625 source distribution name `{normalised_name}-{version}.tar.gz`

The normalised name is the PEP 503 name with `_` for each `-`. So `acme.co-widget` at `1.0`
uploads as `acme_co_widget-1.0.tar.gz`. Build tools that predate PEP 625 write other names, such as
`acme.co-widget-1.0.tar.gz` or a `.zip` archive. Their uploads answer `400` with the expected
form. The publisher must build with a tool that writes the PEP 625 name.

Some stores end a multipart part at a boundary delimiter after a bare CR or LF, or after trailing
whitespace on the delimiter line. So a body with such a delimiter inside a part answers `400`,
because the guard and the store would read different parts.

PyPI mirroring requires an explicit upload endpoint. It copies
all admitted supported wheels and source distributions for a version. A different mirrored wheel
then serves from the target without another public admission. Completion requires current
per-file digest proof from the target's own listing. A half-copied version lists every file
the public registry offers, and [only the held ones while it is out](@/docs/mirror-behaviour.md#outages). A registry that cannot provide usable file
identity cannot satisfy this proof.

The age rule measures a PyPI release from its newest file upload. Every offered file must
have a usable upload timestamp. If any timestamp is absent or malformed, the release age
stays unknown and the age rule cannot admit it. An explicit policy exception can still admit
the release, subject to the other rules and integrity floors.

PyPI indexes retain the supported installation fields: filename, URL, hashes, interpreter
constraint, size, upload time, yank status and provenance URL. The proxy also preserves the
project name, API version, serial, tracking declarations, alternate locations and project status.
It derives the served version list from the admitted releases.
An index can name its files relative to its own URL, as CodeArtifact's does. Écluse resolves each against that URL, and holds the result to the same host rules as an absolute one.
A provenance value of an unexpected type never hides its file.

The proxy retains canonical `core-metadata` declarations, including their exact digest names and values.
It omits unknown fields and the legacy `dist-info-metadata` and `data-dist-info-metadata` aliases.
A true declaration or a nonempty digest map enables `GET` and `HEAD` for the distribution's `.metadata` companion.
Absent, false and empty-map declarations enable no companion fetch.
Both wheel and source-distribution companions require the parent's origin-specific host and integrity checks.
The companion path checks edge authentication and private access, but does not evaluate package rules or enqueue a mirror.
The package client, such as pip, verifies advertised companion digests on ordinary upstream reads. For a mirrored version, Écluse asks the private registry first, and falls back to the public companion of the file it copied.
Distribution bytes stay unchanged. The proxy hashes the complete upstream index for response
validators, including fields omitted from the served response.

{{ <generated name="openapi" /> }}

The raw OpenAPI document is published at [/api/openapi.json](/api/openapi.json).

## npm metadata fields

Écluse retains metadata needed for installation, runtime resolution, policy evaluation and mirroring.
Unknown fields are skipped during extraction. Full `npm view` fidelity is not a supported contract.
The source tarball is unchanged. Served and mirrored metadata replace author lists with a short
pointer to the source registry's package document.

The version representation retains these supported fields:

| Use | Fields |
| --- | --- |
| Identity and policy | `name`, `version`, `dist`, `deprecated`, `hasInstallScript`, `scripts` |
| Descriptive | `license`, `_npmUser`, `funding` |
| Dependency resolution | `dependencies`, `dependenciesMeta`, `acceptDependencies`, `devDependencies`, `optionalDependencies`, `peerDependencies`, `peerDependenciesMeta`, `bundleDependencies`, `bundledDependencies` |
| Runtime and type resolution | `main`, `module`, `browser`, `exports`, `imports`, `type`, `types`, `typings`, `typesVersions`, `sideEffects` |
| Installation and platforms | `engines`, `engineStrict`, `os`, `cpu`, `libc`, `bin`, `man`, `directories`, `gypfile`, `preferGlobal`, `_hasShrinkwrap` |
| Package configuration | `files`, `config`, `workspaces`, `packageManager`, `devEngines`, `publishConfig` |

Descriptive fields play no part in policy or installation, so an unexpected type in one never hides the version.
A `license` list serves as an empty list, and a `_npmUser` string is unchanged.
Whether every mirror store accepts a publish with that empty list is untested. If yours refuses it, the mirror job for the version fails, and the version still installs from the public registry.

The top-level document retains `name`, `versions`, `time` and `dist-tags`.
Dependency names, script names, engine names, export conditions, import mappings and type mappings
are protocol data, so their map entries remain available. Fixed schemas do not retain arbitrary keys:
publisher records retain `name`, `email` and `url`. Licence and funding objects retain `type` and `url`.
`dependenciesMeta` and `peerDependenciesMeta` retain each entry's `optional` flag and preserve its key.
Yarn uses [dependency optionality](https://yarnpkg.com/configuration/manifest#dependenciesMeta.optional)
from registry metadata throughout the dependency tree. Other dependency metadata flags are not retained.

`dist` retains `tarball`, `shasum`, `integrity`, `unpackedSize`, `fileCount`, `signatures` and
`attestations`. Signatures retain `keyid` and `sig`. Attestations retain `url` and
`provenance.predicateType`. Mirror publication still replaces artifact coordinates and verified
hashes, and removes signatures that belong to the source registry.

`directories` retains `lib`, `bin`, `man`, `doc`, `example` and `test`. `devEngines` retains
`cpu`, `os`, `libc`, `runtime` and `packageManager`, with `name`, `version` and `onFail` in each entry.
The object form of `workspaces` retains `packages` and `nohoist`.
`publishConfig` retains `registry`, `tag`, `access`, `provenance`, `ignore-scripts`, `directory`,
`linkDirectory`, `executableFiles`, `main`, `module`, `types`, `typings`, `exports`, `imports`,
`bin` and `browser`.

The installation fields follow [npm's package metadata contract](https://docs.npmjs.com/cli/v11/configuring-npm/package-json/).
Adding support for another field requires an explicit compatibility change.

The [registry metadata specification](https://github.com/npm/registry/blob/main/docs/responses/package-metadata.md#abbreviated-version-object)
identifies `acceptDependencies` and `_hasShrinkwrap` as installation inputs. Mirroring preserves the
shrinkwrap marker while removing other source-registry bookkeeping.

## Cargo sparse registries {#cargo}

Cargo uses one registry under `/cargo/`, which replaces crates.io. [Connect Cargo](@/docs/connect.md#cargo) gives the client configuration.

The registry merges caller-authorised `privateUpstream` crates with admitted crates.io crates, as the npm, PyPI and RubyGems mounts merge their sources.
A declared first-party name reads `privateUpstream` only. A private `404` for an undeclared name falls back to admitted crates.io crates.
It serves `config.json`, native sparse index paths, local crate archive routes, and configured publication. Every path under `/cargo/private/` answers `404`.
Every emitted download location points through Écluse.
Git index serving is unsupported. Cargo records every crate in lockfiles under crates.io's registry identity, the historical GitHub URL, private crates included.
That identity does not select Git transport when source replacement uses a sparse HTTPS index.

Écluse answers `config.json` itself after edge authentication. It reads no upstream registry for that response.

| Field | Value |
|---|---|
| `dl` | `https://packages.example.com/cargo/crates/{crate}/{version}/{crate}-{version}.crate` |
| `api` | `https://packages.example.com/cargo`, present only when publication is configured |
| `auth-required` | `true` when the mount has a `privateUpstream` or `server.authToken`, otherwise `false` |

Cargo appends `/api/v1/crates/new` to `api`, producing `PUT /cargo/api/v1/crates/new`.
Do not append another `/api` to the configured client registry.
The proxy supports publication, not registry management operations.
Yank, unyank, owner and search requests under `/api/v1/crates` answer `501`, as npm's dist-tag and search routes do.

Écluse discovers an upstream registry only after the operation obtains its caller or service credential.
Boot performs no registry discovery, and private discovery stays local to the request.
The [private access policy](@/docs/configuration.md#first-party-namespaces) gives Cargo's `401` challenge and `403` refusal.

The index reader retains admitted native records, their order, raw versions, checksums, and additive fields.
It preserves dependencies, renames, features, targets, source identities, schema, Rust-version constraints, yank, and publication time.
Omission and explicit null remain distinct.
It skips blank lines and processes a final record without LF.
It quarantines malformed rows and every occurrence of a duplicate native version identity.
Transport and resource failures fail the whole read.

Published spelling, lowercase lookup identity, and case-insensitive hyphen/underscore ownership matching have separate uses.
Hyphen and underscore aliases do not merge distinct index lookup paths.
Cargo versions use native SemVer identity and ordering. Build metadata does not create a second publishable version identity.
In the merged index, a private version and a public version that differ only in build metadata are one version, and the private row wins. The worker mirrors nothing beside it. A direct download that names the public spelling is still answered by the public registry under your rules.

The age rule uses native `pubtime`. Missing or invalid time stays unknown.
OSV `crates.io` advisories use the existing freshness, malicious-package, and exact-fix rules.
Build scripts and procedural macros remain allowed. Cargo blocks active `DenyInstallTimeExecution`, `DenyIfDeprecated`, and `AllowScope` rules at boot.
The shipped `deny-external-dependencies` rule denies, at admission, a public crate whose index row names a registry other than crates.io for a normal or build dependency.
A null registry, either crates.io spelling and development dependencies pass. Disable it or pin a crate under `mounts.cargo.rules`.

A Cargo mirror publishes each archive after checking it against the admitted index row's checksum.
Native-library `links` declarations must agree. Cargo defines omitted index `links` as null.
Target publication can reset time or yank and omit fields, so an outage listing can differ from the public one in those fields.
Completed copies are read through `privateUpstream`, as in the other ecosystems.
A target row is trusted private content.
While the public index can be read, its row describes a mirrored version, so a later yank shows. During a public outage the target's own row does, with its publication time and yank state. Écluse does not continuously synchronise later yanks into the mirror or mutate the target's yank state. A mount can instead opt into [deletion on a public withdrawal](@/docs/dredger.md#deletion-on-a-public-withdrawal).

Native publication checks length framing, archive root, manifest identity, and version before discovery or writes.
Dependency inventories, aliases, kinds, targets, registry sources, version requirements, and dependency features must agree with the effective archived manifest.
Package feature graphs, native-library `links` declarations, and the optional minimum Rust version must also agree, allowing native normalisation.
Upload dependencies must not carry the `artifact`, `bindep_target`, `lib`, or `public` fields of unstable Cargo features such as nightly `-Z bindeps`.
Écluse refuses such an upload with `400`, as mirroring refuses index rows that carry them.
The archived `Cargo.toml` dependency tables must not carry the same features' `artifact`, `target`, `lib`, or `public` keys either, because the upload cannot state them.
Écluse refuses such an archive with `400` and names the dependency. Mirroring does not apply this manifest check.
Target comparison parses native cfg expressions under the configured nesting limit, including final commas in `all` and `any` lists.
Registry comparison uses native logical identities, preserving source kinds and sparse registry paths.
A null upload dependency registry identifies this `/cargo/` registry. An absent manifest registry identifies crates.io.
Every normal and build dependency must come from crates.io or from Écluse's `/cargo/` index under `server.publicUrl`.
Écluse refuses such a dependency from any other registry with `400` and names it.
A development dependency may come from any registry, as npm publishes `devDependencies`, because no consumer resolves it.
Publish that dependency through Écluse first, then depend on Écluse's copy.
Écluse does not check crates that reach the private upstream by other means.
Descriptive and additive metadata need not match the manifest. Accepted uploads retain their original bytes.
The sparse read root and approved upload API root remain distinct.
Discovery must advertise the exact approved API authority and base path before Écluse attaches the publication credential.
CodeArtifact supplies Cargo inventory and physical deletion through the existing maintenance interface.
A generic Cargo API yank is not physical deletion. Maintenance support depends on the store's capabilities.

## RubyGems and Bundler {#rubygems}

The client baseline is Bundler 2.6.9 and 4.0.23 for registry-based `bundle lock`, `bundle install`, and `bundle update`.
`gem install` reads the same endpoints and a compact specification, which Écluse serves. No test here runs that client itself.
Historical full-index clients and `--full-index` are outside this contract.
Git and local-path dependencies do not acquire registry admission guarantees.

| Route below `/rubygems/` | Behaviour |
|---|---|
| `GET /versions` | Merges public and caller-authorised private discovery. Directory membership does not grant admission. |
| `GET /info/<gem>` | Returns admitted native rows, dependencies, runtime requirements and archive SHA-256 values. |
| `/api/v1/dependencies` | Returns `404`. The checksumless fallback is unsupported. |
| `GET /quick/Marshal.4.8/<coordinate>.gemspec.rz` | Returns the exact admitted coordinate's validated native compact specification. |
| `GET /gems/<coordinate>.gem` | Applies artifact admission and relays the selected archive. |
| `POST /api/v1/gems` | Validates and relays an unchanged first-party `.gem` archive. Returns `405` without configured publication. |
| `DELETE /api/v1/gems/yank`, `POST` and `DELETE /api/v1/gems/<gem>/owners`, `GET` of its `.json` and `.yaml` lists, and `GET /api/v1/search.json` or `.yaml` | Return `501`. Yank, ownership and search belong to the publication target or the public registry. |

Read routes also accept `HEAD` under their response contracts.
Bundler verifies streamed archives against the SHA-256 values from admitted `/info` metadata, including the first installation without a lockfile.
Keep checksum validation enabled. The server verifies archive bytes during mirroring.
Private access refusal does not authorise public substitution.
HEAD authorises and checks availability without reading or hashing an archive body, and never enqueues mirroring.

The public `/versions` directory adds a global transfer and refresh cost before per-gem acquisition.
The public and private directories each accept at most 2,000,000 distinct gem names, and a directory past that ceiling fails its read.
The ceiling is fixed in Écluse and independent of `limits.maxVersionCount`, which bounds per-gem `/info` reads.
A ceiling breach logs under the `version-count` bound with a cap of `2000000`.
Private discovery uses current caller credentials and remains outside public shared retention.
Private directory failure remains a failure rather than a public-only or stale conditional response.
It answers as [a failing private registry](@/docs/private-reads.md#private-outage) does, except that a private `404` on the directory answers `502`.
A malformed private directory row fails the private read.
When the public directory times out, fails, cools down or cannot be decoded, the reply serves the caller-authorised private rows alone.
With no private rows, the request fails: `403` when the public source refuses access, otherwise `502` or `503`.
A public directory past its byte bound or gem-name ceiling refuses the request with `502`, even beside private rows.
A malformed public directory row is dropped and logged, and the rest of the directory serves.
A public directory with no well-formed row cannot be decoded.
Detailed metadata acquisition stays on demand. There is no full specification index, unfiltered fallback, or client yank relay.
Compact specification and archive locations point through Écluse.
A failed read stays a failure rather than an empty successful result.
The Dependencies API does not supply archive checksums to these Bundler clients.
Écluse refuses that fallback after either directory or per-gem metadata failure.

The [Compact Index format](https://guides.rubygems.org/rubygems-org-compact-index-api/) describes an MD5 hint for each info file.
Filtered or merged info bytes differ from upstream bytes, so forwarding an upstream MD5 can preserve stale client metadata.
Écluse emits an explicit blank hint when the transformed MD5 is unknown.
Bundler 2.6.9 and 4.0.23 then revalidate `/info` while retaining archive SHA-256 verification.
This is the tested client contract, not a claim of compatibility with every Compact Index client.
Responses use validators for the selected content coding.
`Repr-Digest` describes the decoded native file. Supported Bundler clients decompress gzip before checking that digest.
Modified directories and info files return complete `200` replacements when clients request byte ranges.
Matching validators return `304` after current caller authorisation, including ranged requests.
Client caches can retain removed names, metadata or installed packages. New archive requests still enforce current authorisation and admission.

[CodeArtifact](https://docs.aws.amazon.com/codeartifact/latest/ug/bundler-compatibility.html) limits `/versions` and `/names` to 5,000 gems.
It weights directory reads by the number of returned gems, so concurrent installs can reach read quotas at low HTTP request rates.
A directory failure does not remove unrelated backend capabilities, such as publication or maintenance.

Names, raw versions, and platform labels retain their native identity.
Dependencies, version constraints, required Ruby and RubyGems versions, checksums, and supported source fields remain available.
Native builds remain allowed. RubyGems blocks active `DenyInstallTimeExecution`, `DenyExternalDependencies`, `DenyIfDeprecated`, and `AllowScope` rules at boot, and `DenyIfYanked` unless it applies at revocation.
Unknown installation metadata does not prove that an archive executes no code.
The age rule uses the newest archive upload time of the raw version. Missing or invalid time stays unknown.
OSV `RubyGems` advisories use the existing freshness, malicious-package, and exact-fix rules.

Private reads preserve the caller's complete Basic credential pair.
A caller's publication keeps its complete native API-key header value and an optional validated `OTP` header.
On a `codeArtifact` store, Écluse's own tokens read with Basic and username `aws` and publish with Bearer.
That covers the mirror worker's minted token and a static `publicationTarget` token. Store the static token as the bare secret.
The backend declaration selects this presentation, not a hostname guess.
Static publication credentials retain the required edge-token guard.

`POST /api/v1/gems` answers `400` when the outer gem tar carries any of the following, because Écluse and the store could read different gem names:

- a PAX (`x`, `g`) or GNU (`L`, `K`) extended header, which RubyGems' own archive reader treats as an ordinary member
- a member name split by a ustar prefix
- a name or prefix field with bytes after its first NUL, which RubyGems' reader keeps and Écluse ignores

Écluse does not upload a public gem whose outer tar carries one to the mirror target either.
Clients still download that version through Écluse, but the mirror holds no copy of it.
Archives that `gem build` writes carry none of them.

Mirroring copies every supported platform artifact of an admitted raw version, after checking the specification inside each archive against its public `/info` row.
Écluse reads the layouts of older RubyGems releases too. A gem built before RubyGems 2.0 holds no checksums of its own, and one from RubyGems 2 holds SHA-1 and SHA-512, which Écluse verifies. Écluse holds every gem it mirrors to the public SHA-256 of the whole archive. A gem you publish yourself has no public SHA-256, so one without checksums is taken as sent. Whether CodeArtifact accepts a gem without checksums is untested.
The worker verifies exact archives and native identities without executing Ruby, constructing YAML objects, or extracting files to disk.
Target publication timestamps do not replace the original public age.
The target's current inventory and verified digests prove completion. A duplicate upload response or version name does not.
A mirrored gem's compact specification comes from the private registry, or from the public one for the same archive when the private one lacks it. When neither supplies it, Écluse builds it from the private gem's own metadata, after checking that gem against its listed SHA-256. So `gem install` works in an outage from a registry that serves no compact specification. Each such request reads the whole gem from the private registry and keeps only its metadata in memory. One that Écluse cannot read within its limit for a metadata request answers `503`.
Registry management is separate: CodeArtifact inventory and physical deletion use existing worker authority, consent, and deletion caps.
A native yank is not physical deletion.

### Rows that Écluse leaves out {#gem-rows}

A malformed row, or two rows for one file, removes its whole version, because Écluse cannot tell which files the version has.
A row for a file that Écluse does not serve is left out alone, and the version keeps its other files:

- **Content-addressed gems:** precompiled gems named by a hash, such as `re2-2.30.0-78be552b.gem`, which need RubyGems 4.1. Older clients skip these rows too, and install the platform gem or build the generic one. RubyGems 4.1 sees no such row through Écluse, so it should do the same. No test here runs that client.
- **Unknown platforms:** a platform outside the families Écluse knows, such as `universal-rubinius-1.2`.

Each read logs these rows as `unsupported-artifact`. A mirror copy of the version holds none of them.
A dependency that a row names twice keeps both requirements, and an empty `ruby:` or `rubygems:` field sets no requirement, as in Bundler.
