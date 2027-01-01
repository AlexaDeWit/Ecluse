+++
title = "Connect your package managers"
description = "Give clients the Écluse registry address. When you use a private registry, each caller also supplies their own credential."

weight = 27

[extra]
nav_title = "Connect package managers"
group = "Set up"
kind = "Guide"
reference = "/docs/deployment/#what-a-client-configures"
+++

## npm and compatible clients {#npm}

npm, pnpm, Bun, and Yarn 1 read the address from `.npmrc`. Commit it with the project:

**.npmrc**

```ini
registry=https://packages.example.com/npm/
```

Yarn 1 also needs `always-auth=true` in that file. Without it, Yarn 1 sends the credential for scoped packages only.

Yarn 2 and later read their own file instead:

**.yarnrc.yml**

```yaml
npmRegistryServer: "https://packages.example.com/npm"
```

When a private read repository is configured, each caller also supplies its credential. Keep it in the caller's
own user-level settings, keyed to the proxy's address, and out of the project. The
[login script](@/docs/move-a-team.md#login) writes it there. pnpm 10.34.2 and later ignore a credential that a
project's `.npmrc` takes from an environment variable.

**~/.npmrc**

```ini
//packages.example.com/npm/:_authToken=<the caller's token>
```

**~/.yarnrc.yml, for Yarn 2 and later**

```yaml
npmRegistries: {"//packages.example.com/npm": {npmAlwaysAuth: true, npmAuthToken: "<the caller's token>"}}
```

Check each client's active registry settings, including project and scope overrides.

## Python clients {#python}

Use `https://packages.example.com/pypi/simple/` as the index URL in pip, uv, or Poetry. uv and Poetry read it from
the project's `pyproject.toml`:

**uv**

```toml
[[tool.uv.index]]
name = "ecluse"
url = "https://packages.example.com/pypi/simple/"
default = true
```

Without `default = true`, uv keeps PyPI as a fallback and takes from it any package that Écluse refuses.

**Poetry**

```toml
[[tool.poetry.source]]
name = "ecluse"
url = "https://packages.example.com/pypi/simple/"
priority = "primary"
```

For a CodeArtifact private repository, supply HTTP Basic authentication with username `aws` and the caller's token as the password.

pip, uv, and Poetry all read that pair from `~/.netrc`, which the [login script](@/docs/move-a-team.md#login) keeps
current. Another credential store that your client supports works too. Keep credentials out of committed configuration.

**pip: public-only example**

```bash
python -m pip install \
  --index-url https://packages.example.com/pypi/simple/ \
  your-package
```

Do not configure a public `extra-index-url` as a fallback. It gives the client a route around the policy.

## Cargo clients {#cargo}

Use Cargo 1.74+ and sparse HTTPS. Écluse serves one registry at `/cargo/` that replaces crates.io, so
private crates and crates.io crates come from the same place. Name it in the project's `.cargo/config.toml`
and replace crates.io with it:

```toml
[registries.ecluse]
index = "sparse+https://packages.example.com/cargo/"

[source.crates-io]
replace-with = "ecluse"
```

Developers and pipelines that publish also make it the default registry, so a plain `cargo publish`
goes to Écluse:

```toml
[registry]
default = "ecluse"
```

Every first-party crate restricts publication to Écluse in its `Cargo.toml`:

```toml
[package]
publish = ["ecluse"]
```

Without it, `cargo publish --registry crates-io`, which Cargo's own error message offers as a fix, packages
the crate through Écluse and uploads it to crates.io.

Declare private crates as plain dependencies, such as `acme-core = "1"`, never with
`registry = "ecluse"`. A dependency that names the registry is a second identity for the same crate,
which Cargo builds separately. Declare every private crate name or prefix as first-party
([first-party names](@/docs/private-packages.md#names)), so a crates.io crate of the same name never
merges into it.

Écluse's discovery document sets `auth-required` whenever the mount has a `privateUpstream` or
`server.authToken`. Cargo then needs a token for every request, and it refuses to start without a
credential provider. Choose the provider in each caller's own `~/.cargo/config.toml`, because it differs
between machines:

- **Developers** can have Cargo [fetch a fresh token](@/docs/move-a-team.md#login) whenever it needs one.
- **CI and image builds** can set `CARGO_REGISTRIES_ECLUSE_CREDENTIAL_PROVIDER=cargo:token` and supply a
  token in `CARGO_REGISTRIES_ECLUSE_TOKEN`.

Keep the trailing slash on sparse index URLs, and keep tokens out of committed files. Cargo sends the
token directly in `Authorization`, without a Bearer prefix.
When the private registry allows anonymous reads, give consumers a placeholder token, which Écluse
forwards and the registry ignores.

`Cargo.lock` records every crate, private crates included, under the crates.io source with the
checksum Écluse served. Builds resolve those entries through Écluse only. Verify actual archive
requests with fresh client state, because a lockfile identity alone does not establish the network
path.

## RubyGems clients {#rubygems}

Use Bundler 2.6.9 or 4.0.23 with the native registry source:

```ruby
source "https://packages.example.com/rubygems/"
```

To move an existing project without changing its Gemfile or lockfile, leave `https://rubygems.org` as the source and
commit a mirror setting instead. This command writes it to `.bundle/config`:

**Bundler: mirror setting**

```bash
bundle config set --local mirror.https://rubygems.org https://packages.example.com/rubygems/
```

When Bundler does not find this setting, it downloads from rubygems.org without a warning, so check the proxy's logs
at `debug` level after an install. Two common setups hide it:

- Many Ruby projects list `.bundle` in `.gitignore`. Check that `.bundle/config` holds no credential or personal
  setting, then add it with `git add -f .bundle/config`.
- Container builds often copy only the Gemfile and its lockfile, and the official Ruby images set `BUNDLE_APP_CONFIG`,
  which makes Bundler ignore the project's file. Run the same command inside the image, before `bundle install`.

Configure the caller's Basic credentials through Bundler's credential settings or your approved secret provider. The
[login script](@/docs/move-a-team.md#login) does the first. Keep credentials out of the Gemfile and committed Bundler
configuration.
For a CodeArtifact private repository, use username `aws` and the caller's token as the password, as for Python.
Bundler reads credentials for a source host from an environment variable named after the host, with each dot written as a double underscore:

**Bundler: credential from the environment**

```bash
export BUNDLE_PACKAGES__EXAMPLE__COM="aws:${CODEARTIFACT_AUTH_TOKEN}"
bundle install
```

Omit the credential for a public-only proxy.
Use ordinary `bundle lock`, `bundle install`, and `bundle update`, without `--full-index`.
Bundler reads Compact Index `/versions` discovery and fetches admitted `/info` metadata for each required gem.
Keep Bundler checksum validation enabled.
Publication uses `gem push --host https://packages.example.com/rubygems` with a native API key and optional OTP.
Only declared first-party packages can publish to a configured publication target.

## Where credentials come from {#credentials}

Use the same registry credential the caller would use for the private repository. For CodeArtifact, the caller obtains a short-lived token through their AWS identity.

[Give developers a login](@/docs/move-a-team.md#login) has a script that mints one and hands it to each package manager. [When a token expires](@/docs/move-a-team.md#expired) shows how that looks in each client.

The proxy forwards this credential for private reads. It removes the credential before a public registry request. Worker credentials are separate and do not give callers private access.

A failed private authentication check is not a reason to try the public registry. See [Private reads and credentials](@/docs/private-reads.md).

## Check for routes around Écluse {#bypass}

- Review scope-specific registries, extra indexes, and environment overrides.
- Inspect lockfiles for direct artifact URLs.
- Use fresh client state when verifying, so a cached package does not stand in for a registry request.
- Restrict direct public package downloads from CI at the network layer.

Client configuration selects the proxy. The network policy enforces that choice.

{{ <task_link path="@/docs/move-a-team.md" title="Move a team to Écluse" description="Credentials, lockfiles, refused packages, and a rollout one repository at a time." /> }}

{{ <next path="@/docs/verify.md" title="Verify your deployment" /> }}
