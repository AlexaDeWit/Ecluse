+++
title = "Move a team to Écluse"
description = "Move a team from public registries to Écluse one repository at a time, with credentials that developers renew in one step."

weight = 28

[extra]
nav_title = "Move a team"
group = "Set up"
kind = "Guide"
reference = "/docs/deployment/#edge-authentication-and-client-credentials"
+++

Follow this guide once the proxy runs and you have [a client recipe](@/docs/connect.md) for each package manager. It moves one repository first, so you meet missing credentials, old lockfiles and refused packages before the whole team does.

The credential steps apply when a mount has a private registry. On a public-only mount, skip to [the trial](#trial).

## Check the ground {#before}

- The private read repository has no public registry behind it, directly or through another repository. Écluse trusts what it reads there.
- Your own package names are declared [first-party](@/docs/private-packages.md#names).
- Laptops, CI runners and image builds can reach Écluse over HTTPS.
- `server.authToken` is unset. With a shared edge token, a developer's own registry credential cannot get through.
- Developers and CI can each mint a registry credential and [read the private repository](@/docs/permissions.md).

## Give developers a login {#login}

Most package managers cannot fetch a short-lived credential themselves, and an expired one stops every install. Give developers one script that mints a token and puts it where each tool already looks.

Do not use the registry vendor's own login command. `aws codeartifact login`, for example, points the package manager at CodeArtifact and so around Écluse.

This is the script for AWS CodeArtifact. Your platform team owns its copy: fill in the four values, and delete the blocks for tools you do not use.

**registry-login**

```sh
#!/bin/sh
set -eu
umask 077
cd "$HOME"   # a cloned repository's own settings must not take part
host=packages.example.com
token=$(aws codeartifact get-authorization-token --domain acme \
  --domain-owner 123456789012 --region us-east-1 \
  --query authorizationToken --output text)
has() { command -v "$1" >/dev/null; }

# pip, uv and Poetry
touch .netrc
{ grep -v "^machine $host " .netrc || true
  echo "machine $host login aws password $token"; } > .netrc.new
mv .netrc.new .netrc

# npm, pnpm, Bun and Yarn 1
if has npm; then npm config set --location=user "//$host/npm/:_authToken=$token"; fi

# Bundler. Its output is hidden because it prints the old token.
if has bundle; then
  bundle config set --global "https://$host/rubygems/" "aws:$token" >/dev/null 2>&1
  chmod 600 .bundle/config
fi

# Yarn 4. Yarn 1 would accept this line and do nothing useful with it.
if has yarn; then case $(yarn --version) in
  1.*) echo "Yarn 4 was not set up: this machine's yarn is version 1" >&2 ;;
  *) yarn config set --home "npmRegistries[\"//$host/npm\"]" --json \
       "{\"npmAlwaysAuth\":true,\"npmAuthToken\":\"$token\"}" >/dev/null
     chmod 600 .yarnrc.yml ;;
esac; fi
```

A developer runs it once a day, because a CodeArtifact token lasts 12 hours by default. When AWS reports that their sign-in has ended, they run `aws sso login` first. The script sets credentials and no addresses, so running it moves nobody to Écluse.

Cargo can fetch its own token, so it needs no daily step. Each developer adds this once:

**~/.cargo/config.toml**

```toml
[registries.ecluse]
credential-provider = ["cargo:token-from-stdout", "sh", "-c", '''[ "$CARGO_REGISTRY_INDEX_URL" = "sparse+https://packages.example.com/cargo/" ] || { echo "not our registry: $CARGO_REGISTRY_INDEX_URL" >&2; exit 1; }; exec aws codeartifact get-authorization-token --domain acme --domain-owner 123456789012 --region us-east-1 --query authorizationToken --output text''']
```

Cargo finds a credential by registry name, not by host. The check stops a repository that reuses the name `ecluse` for another address from receiving the token.

### Know what the token can do {#token}

- **It carries the developer's own access.** A CodeArtifact token can do whatever that AWS identity can do in the domain, including reading the private repository directly. Give developers a read-only role, and publish from CI.
- **It stays on disk until it expires.** The script writes files that only their owner can read. If `~/.npmrc` is a link into a dotfiles repository, the token lands in that repository, so move the link first.
- **Other users of the same machine can see it briefly.** The npm, Bundler and Yarn lines pass the token as a command argument.
- **Do not hand it out in an environment variable that a repository's settings read.** A cloned repository can name its own registry beside that variable and receive the token.

## Try one repository {#trial}

Pick a repository with an active build, and work on a branch.

1. Commit the registry address from the [client recipes](@/docs/connect.md), and never the credential. pip has no project settings file, so use an `--index-url` line in `requirements.txt` or set the address in the CI job.
2. Remove the [other routes](@/docs/connect.md#bypass): per-scope registries, extra Python indexes, and settings that an earlier vendor login left in each developer's home directory.
3. Update the lockfile as the table below says.
4. Have the CI job run the same login under its own role before it installs.
5. Install one of your private packages, then the whole project, with empty client caches.

### Lockfiles {#lockfiles}

Some lockfiles hold download addresses, and a client can follow those straight past Écluse. Others start to record Écluse's address, which matters if you [go back](#rollback).

| Tool | A lockfile made against the public registry | After the move |
| --- | --- | --- |
| npm | Works when its addresses are on `registry.npmjs.org`. For any other host, set `replace-registry-host=always` in `.npmrc`, or npm 10 downloads from that host and npm 12 refuses. | Records Écluse's address, unless `.npmrc` sets `omit-lockfile-registry-resolved=true`. |
| pnpm and Yarn 4 | Holds no registry address. | Unchanged. |
| Bun | Works unchanged. | Records Écluse's address. |
| Yarn 1 | Downloads from the public registry. Replace the host in `yarn.lock`. | Records Écluse's address. |
| uv | `uv sync --frozen` downloads from the public registry. Run `uv lock` once. | Records Écluse's address. |
| Poetry | Works once `pyproject.toml` names Écluse as a source. | Records Écluse's address. |
| Cargo | Works unchanged. | Unchanged. |
| Bundler | Works unchanged with a [mirror setting](@/docs/connect.md#rubygems). Otherwise change the source in the Gemfile and run `bundle lock`. | Unchanged with a mirror setting. Otherwise records Écluse's address. |

## Settle the refusals {#refusals}

Écluse may refuse packages that the project installs today. Run the clean install in CI, collect what fails, and decide each case before you merge. Expect these first, because the default policy denies them:

- versions published in the last seven days
- npm packages with install scripts
- npm and Cargo dependencies that come from outside the registry, such as a git address

Usually the answer is an older version or a [reviewed exception](@/docs/exceptions.md). [Public admission and rule order](@/docs/policy.md) explains each default, and [Investigate a failed install](@/docs/install-failed.md) helps to tell a refusal from a credential problem.

## Bring in the rest {#rollout}

- **Developer machines:** set the address at user level too. Commands outside a project, such as `npx`, `uvx` and `gem install`, never read a repository's settings.
- **CI:** run the login in each job. A CodeArtifact token outlives a short role session by default, so pass `--duration-seconds` when a job should hold it for less time.
- **Cargo in CI and image builds:** when the AWS CLI is not available, set `CARGO_REGISTRIES_ECLUSE_CREDENTIAL_PROVIDER=cargo:token` and supply the token in `CARGO_REGISTRIES_ECLUSE_TOKEN`.
- **Image builds:** mount the client settings files as build secrets. A build argument stays in the image history.
- **Dependency update bots:** a bot needs a network path to Écluse and a credential it can renew. Check both before you rely on it.
- **Tools that fetch for themselves:** Corepack, git dependencies and direct download addresses do not follow a registry setting. List the ones you use.

When every repository has moved, [block direct access](@/docs/deployment.md#locking-down-ci-egress) from CI to the public registries. Until you do, Écluse is a convention that any client setting can undo. The same is true of laptops for as long as they can reach those registries.

## When a token expires {#expired}

Écluse answers `403` when the private registry refuses a credential, so an expired token can look like a policy refusal or a missing package. Only Cargo receives a `401`.

| Tool | What the developer sees |
| --- | --- |
| npm | `403 Forbidden`, with "the private upstream refused access", then npm's own advice about a security policy |
| pnpm, Bun and Yarn | `403`, or `Forbidden` |
| pip | `No matching distribution found` |
| uv | A `403 Forbidden` hint to check the credentials |
| Poetry | `Authorization error`, then a failed version solve |
| Bundler | `Could not fetch specs`, after several retries |

Tell developers to run the login and try again before they report a refused package. You can put that in `server.helpMessage`, which npm shows. The message also goes out with real policy refusals, so word it for both.

## Go back {#rollback}

Revert the commit that set the address, and remove any user-level address. Where the [lockfile table](#lockfiles) says that a tool records Écluse's address, regenerate that lockfile against the registry you return to.

{{ next(path="@/docs/verify.md", title="Verify your deployment") }}
