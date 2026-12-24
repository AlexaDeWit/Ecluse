+++
title = "Keep copies of public packages"
description = "Mirror admitted public versions into a registry you control, so completed copies remain available if the public source disappears."

weight = 34

[extra]
nav_title = "Keep public package copies"
group = "Set up"
kind = "Guide"
reference = "/docs/pypi-setup/"
+++

## Connect the write and read paths {#repositories}

Set `mirrorTarget` to the repository receiving public copies. Set `privateUpstream` to the private endpoint clients read through Écluse.

Configure that read endpoint to include the mirror repository. Écluse does not create this relationship in your registry.

Cargo reads completed copies through `privateUpstream` like the other ecosystems, so its read endpoint must include the mirror repository too.

**Example: npm with CodeArtifact**

```yaml
mounts:
  npm:
    privateUpstream:
      codeArtifact:
        url: https://DOMAIN-ACCOUNT.d.codeartifact.REGION.amazonaws.com/npm/internal/
    mirrorTarget:
      codeArtifact:
        url: https://DOMAIN-ACCOUNT.d.codeartifact.REGION.amazonaws.com/npm/mirror/
```

Replace the domain, account, and region values with your repository endpoints. Keep the mirror, private read repository, and publication repository distinct if you plan to use cleanup.

An npm or RubyGems mirror target takes `url` alone, because Écluse derives the upload address from it. PyPI and Cargo also need the `uploadUrl` their sections below describe.

## Choose where the worker runs {#worker}

`proxy` includes a mirror worker. For separate services, run `proxy --no-worker` and `mirror` against the same durable SQS queue.

**Durable queue**

```yaml
queue:
  url: https://sqs.REGION.amazonaws.com/ACCOUNT/ecluse-mirror
```

The in-memory queue suits a single-process trial. It cannot connect separate processes and loses queued work on restart.

Give the proxy permission to enqueue. Give the worker permission to consume, renew visibility, acknowledge jobs, and publish to the mirror.

A CodeArtifact worker mints its token from workload identity. Generic registries use the mirror's configured write credential.

## For PyPI, add the upload endpoint {#python}

PyPI needs an explicit native upload endpoint in addition to its registry read URL:

**Example: PyPI mirror additions**

```yaml
mounts:
  pypi:
    privateUpstream:
      codeArtifact:
        url: https://DOMAIN-ACCOUNT.d.codeartifact.REGION.amazonaws.com/pypi/internal/
    mirrorTarget:
      codeArtifact:
        url: https://DOMAIN-ACCOUNT.d.codeartifact.REGION.amazonaws.com/pypi/mirror/
        uploadUrl: https://DOMAIN-ACCOUNT.d.codeartifact.REGION.amazonaws.com/pypi/mirror/
```

The mirror repository is the only store a copy needs. Écluse keeps no record of its own beside it, so a mirror can be moved, restored or rebuilt with the registry's own tools.

## For Cargo, add the upload endpoint {#cargo}

Configure the mirror's sparse index root and approved upload API base using the keys in the configuration reference.

**Example: Cargo mirror additions**

```yaml
mounts:
  cargo:
    privateUpstream:
      codeArtifact:
        url: https://DOMAIN-ACCOUNT.d.codeartifact.REGION.amazonaws.com/cargo/internal/
    mirrorTarget:
      codeArtifact:
        url: https://DOMAIN-ACCOUNT.d.codeartifact.REGION.amazonaws.com/cargo/mirror/
        uploadUrl: https://DOMAIN-ACCOUNT.d.codeartifact.REGION.amazonaws.com/cargo/mirror/
```

Separate public mirrors from first-party publication where possible.
Collapsed storage remains supported subject to existing endpoint checks and role-specific cleanup restrictions.

## For RubyGems, declare the mirror alone {#rubygems}

RubyGems mirroring needs only the mirror's `url`. `gem install` also reads a compact specification (`quick/Marshal.4.8/NAME-VERSION.gemspec.rz`), and Écluse [builds it from the mirrored gem](@/docs/protocol-support.md#rubygems) when the private registry serves none.

**Example: RubyGems mirror additions**

```yaml
mounts:
  rubygems:
    privateUpstream:
      codeArtifact:
        url: https://DOMAIN-ACCOUNT.d.codeartifact.REGION.amazonaws.com/ruby/internal/
    mirrorTarget:
      codeArtifact:
        url: https://DOMAIN-ACCOUNT.d.codeartifact.REGION.amazonaws.com/ruby/mirror/
```

The [configuration reference](@/docs/configuration.md#the-configuration-reference) owns the keys.
The [RubyGems protocol reference](@/docs/protocol-support.md#rubygems) describes which archives the mirror skips.

## Verify a complete copy {#verify}

An admitted artifact download triggers background mirroring. The worker checks current policy before copying. For PyPI, it copies every supported distribution in the admitted version. For Cargo, it copies the `.crate` archive. For RubyGems, it copies every supported platform archive in the admitted version.

Confirm completion before relying on the mirror during an outage. Then verify a private read with fresh client state.

On CodeArtifact, read [what is tested and what is not](@/docs/mirror-behaviour.md#codeartifact) first.

[Read the completion and recovery rules](@/docs/mirror-behaviour.md) for partial uploads, retries, and public outages.
