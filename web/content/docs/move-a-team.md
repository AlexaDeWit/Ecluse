+++
title = "Move a team to Écluse"
description = "Move a team from public registries to Écluse one repository at a time, with credentials that developers renew in one step."

weight = 54

[extra]
nav_title = "Move a team"
group = "Set up"
kind = "Guide"
reference = "/docs/deployment/#edge-authentication-and-client-credentials"
+++

Follow this guide once the proxy runs, [its checks](@/docs/verify.md) pass, and you have [a client recipe](@/docs/connect.md) for each package manager. It moves one repository first, so you meet missing credentials, old lockfiles and refused packages before the whole team does.

The credential steps apply when a mount has a private registry. On a public-only mount, skip [the login](#login).

## Check the ground {#before}

Check each of these before you change a repository, because the move depends on all of them:

- The private read repository has no public registry behind it, directly or through another repository. Écluse trusts what it reads there.
- Your own package names are declared [first-party](@/docs/private-packages.md#names).
- Laptops, CI runners and image builds can reach Écluse over HTTPS.
- `server.authToken` is unset. With a shared edge token, a developer's own registry credential cannot get through.
- Developers and CI can each mint a registry credential and [read the private repository](@/docs/permissions.md).

## Give developers a login {#login}

Most package managers cannot fetch a short-lived credential themselves, and an expired one stops every install. Give developers one script that mints a token and puts it where each tool already looks.

Do not use the registry vendor's own login command. `aws codeartifact login`, for example, points the package manager at CodeArtifact and so around Écluse.

This is the script for AWS CodeArtifact. Your platform team owns its copy: fill in your own values, and delete the lines for tools you do not use. It writes the settings files directly, so none of the tools has to be installed first. It needs a POSIX shell and writes to that shell's home directory, so on Windows run both the script and the package managers inside WSL.

**registry-login**

```sh
#!/bin/sh
set -eu
umask 077
cd "$HOME"
host=packages.example.com
token=$(aws codeartifact get-authorization-token --domain acme \
  --domain-owner 123456789012 --region us-east-1 \
  --query authorizationToken --output text)

# put FILE START REST: replace the line that begins with START, keep the others
put() {
  touch "$1"
  { awk -v start="$2" 'index($0, start) != 1' "$1"
    printf '%s\n' "$2$3"; } > "$1.$$"
  mv "$1.$$" "$1"
}

# pip, uv and Poetry
put .netrc "machine $host " "login aws password $token"

# npm, pnpm, Bun and Yarn 1
put .npmrc "//$host/npm/:_authToken=" "$token"

# Yarn 2 and later. The file can hold one npmRegistries entry, so add any other registry here.
put .yarnrc.yml "npmRegistries: {\"//$host/npm\": " \
  "{npmAlwaysAuth: true, npmAuthToken: \"$token\"}}"
if [ "$(grep -c '^npmRegistries:' .yarnrc.yml)" -gt 1 ]; then
  echo "Yarn: delete the older npmRegistries entry from ~/.yarnrc.yml" >&2
fi

# Bundler writes a dot in a host name as __ and a hyphen as ___
mkdir -p .bundle
key=$(echo "$host" | sed 's/\./__/g; s/-/___/g' | tr '[:lower:]' '[:upper:]')
put .bundle/config "BUNDLE_$key: " "\"aws:$token\""
```

A developer runs it once a day, because a CodeArtifact token lasts 12 hours by default. When AWS reports that their sign-in has ended, they sign in again first, with `aws sso login` if you use IAM Identity Center. The script sets credentials and no addresses, so running it moves nobody to Écluse.

Cargo can fetch its own token, so it needs no daily step. Each developer adds this once:

**~/.cargo/config.toml**

```toml
[registries.ecluse]
credential-provider = ["cargo:token-from-stdout", "sh", "-c", '''[ "$CARGO_REGISTRY_INDEX_URL" = "sparse+https://packages.example.com/cargo/" ] || { echo "not our registry: $CARGO_REGISTRY_INDEX_URL" >&2; exit 1; }; exec aws codeartifact get-authorization-token --domain acme --domain-owner 123456789012 --region us-east-1 --query authorizationToken --output text''']
```

Cargo finds a credential by registry name, not by host. The check stops a repository that reuses the name `ecluse` for another address from receiving the token. A project must not set `credential-provider` for `ecluse` as well, because Cargo stops when one file holds a string and the other a list.

### Know what the token can do {#token}

- **It carries the developer's own access.** A CodeArtifact token can do whatever that AWS identity can do in the domain, including reading the private repository directly. Give developers a read-only role, and publish from CI.
- **It stays on disk until it expires.** The script writes files that only their owner can read. Where a settings file is a link into a dotfiles repository, the script replaces the link with a plain file. It does not do that for a linked `~/.bundle` directory, so remove that link first.
- **Do not hand it out in an environment variable that a repository's settings read.** A cloned repository can name its own registry beside that variable and receive the token.

## Try one repository {#trial}

Pick a repository with an active build, and work on a branch.

1. Commit the registry address from the [client recipes](@/docs/connect.md), and never the credential. Remove any `credential-provider` line from the project's Cargo configuration. pip has no project settings file, so use an `--index-url` line in `requirements.txt` or set the address in the CI job.
2. Remove the [other routes](@/docs/connect.md#bypass): per-scope registries, extra Python indexes, other `source` lines in a Gemfile, `registry` keys on Cargo dependencies, and settings that an earlier vendor login left in each developer's home directory.
3. Update the lockfile as the table below says.
4. Have the CI job run the same login under its own role before it installs. If the repository builds an image, make the [image build changes](#rollout) on this branch too.
5. Install one of your private packages, then the whole project, with empty client caches.
6. Before you merge, have every developer of the repository run the login, and add the Cargo lines if they use Cargo. Without a credential, their next install fails.

### Lockfiles {#lockfiles}

Some lockfiles hold download addresses, and a client can follow those straight past Écluse. Others start to record Écluse's address, which matters if you [go back](#rollback).

| Tool | A lockfile made against the public registry | After the move |
| --- | --- | --- |
| npm | Works when its addresses are on `registry.npmjs.org`. For addresses on `registry.yarnpkg.com`, set `replace-registry-host=always` in `.npmrc`. For a registry that serves npm under a path, such as CodeArtifact, replace the whole address prefix with `https://packages.example.com/npm/`. Otherwise npm 10 downloads from the old host and npm 12 refuses. | Records Écluse's address, unless `.npmrc` sets `omit-lockfile-registry-resolved=true`. |
| pnpm and Yarn 4 | Holds no registry address. | Unchanged. |
| Bun | Works unchanged. | Records Écluse's address. |
| Yarn 1 | Downloads from the public registry. In `yarn.lock`, replace `https://registry.yarnpkg.com/` and `https://registry.npmjs.org/` with `https://packages.example.com/npm/`. | Records Écluse's address. |
| uv | `uv sync --frozen` downloads from the public registry. Run `uv lock` once. | Records Écluse's address. |
| Poetry | `poetry install` stops, because the new source changes the lockfile's hash. Run `poetry lock` once. If you replace another named source, first delete its `[package.source]` blocks from `poetry.lock`. | Records Écluse's address. |
| Cargo | Works unchanged. | Unchanged. |
| Bundler | Works unchanged with a [mirror setting](@/docs/connect.md#rubygems) that CI and container images read too. Otherwise change the source in the Gemfile and run `bundle lock`. | Unchanged with a mirror setting. Otherwise records Écluse's address. |

## Settle the refusals {#refusals}

Écluse may refuse packages that the project installs today. Run the clean install in CI, collect what fails, and decide each case before you merge. Expect these first, because the default policy denies them:

- versions published in the last seven days
- npm packages with install scripts
- npm and Cargo dependencies that come from outside the registry, such as a git address

Usually the answer is an older version or a [reviewed exception](@/docs/exceptions.md). [Public admission and rule order](@/docs/policy.md) explains each default, and [Investigate a failed install](@/docs/install-failed.md) helps to tell a refusal from a credential problem.

## Bring in the rest {#rollout}

Once the trial repository has merged, move the others, and then the places that no repository controls:

- **Developer machines:** set the address at user level too. Commands outside a project, such as `npx` and `uvx`, never read a repository's settings.
- **CI:** run the login in each job. A job that sets `NPM_CONFIG_USERCONFIG`, as `actions/setup-node` does when you give it a `registry-url`, reads that file instead of `~/.npmrc`, so leave `registry-url` out. A CodeArtifact token outlives a short role session by default, so pass `--duration-seconds` when a job should hold it for less time.
- **Cargo in CI and image builds:** the login does not cover Cargo, so write the same provider lines into the job's `$CARGO_HOME/config.toml`. That is `~/.cargo/config.toml` by default, and `/usr/local/cargo/config.toml` in the official Rust images. When the AWS CLI is not available, set `CARGO_REGISTRIES_ECLUSE_CREDENTIAL_PROVIDER=cargo:token` and supply the token in `CARGO_REGISTRIES_ECLUSE_TOKEN`.
- **Addresses in image builds:** many Dockerfiles copy only the manifest and the lockfile before they install, such as `COPY package*.json ./`. The client then never sees the project's registry address, and unless the lockfile records Écluse's address, it downloads from the public registry without a warning. Copy `.npmrc`, `.yarnrc.yml` or `.cargo/config.toml` in that step too, and set the [Bundler mirror](@/docs/connect.md#rubygems) inside the image. If you set pip's address in the CI job, set it in the image build as well.
- **Credentials in image builds:** mount the user-level settings files as build secrets. A build argument stays in the image history.
- **Dependency update bots:** a bot needs a network path to Écluse and a credential it can renew. Check both before you rely on it.
- **Audit commands:** Écluse does not serve npm's audit endpoints. `npm audit` fails with `audit endpoint returned an error`, and `npm install` prints no vulnerability summary. Remove `npm audit` from the jobs that you move, or run it where the public registry is reachable, with `npm audit --registry=https://registry.npmjs.org/`. That request tells the public registry the names and versions of your dependencies, your own packages included.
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

Revert the commit that set the address, and remove any user-level address. Where the [lockfile table](#lockfiles) says that a tool records Écluse's address, change that lockfile back too:

- **npm, Bun and Yarn 1:** replace `https://packages.example.com/npm/` in the lockfile with the address each package came from before: the public registry, or your private registry for your own packages. A lockfile made from nothing can move you to newer versions.
- **uv and Bundler:** run `uv lock` or `bundle lock`.
- **Poetry:** delete each `[package.source]` block that names `ecluse` from `poetry.lock`, then run `poetry lock`. Otherwise Poetry stops with `Repository "ecluse" does not exist`.

{{ <next path="@/docs/operate.md" title="Operate and upgrade Écluse" /> }}
