+++
title = "Try a Cargo build"
description = "Run Écluse on your machine and fetch a crate through it. You need Docker and Cargo 1.74 or later."

weight = 51

[extra]
nav_title = "Try a Cargo build"
group = "Set up"
kind = "Guide"
reference = "/docs/quick-start/"
+++

Cargo | Switch to [npm](@/docs/try-npm.md), [Python](@/docs/try-pypi.md) or [RubyGems](@/docs/try-rubygems.md)

## 1. Start the proxy {#start}

**Terminal 1**

```bash
docker run --rm --name ecluse-trial \
  -p 127.0.0.1:8080:8080 \
  -e ECLUSE_MOUNTS__CARGO__ENABLED=true \
  -e ECLUSE_SERVER__PUBLIC_URL=http://127.0.0.1:8080 \
  -e ECLUSE_OBSERVABILITY__LOG_LEVEL=debug \
  ghcr.io/alexadewit/ecluse:0.5.1 proxy
```

Leave this terminal open. At the `debug` level it shows the metadata reads behind each request. The proxy listens only on your machine. It does not write to a package registry.

## 2. Fetch a crate {#install}

In a second terminal, create an empty directory for the trial. Then run:

**Terminal 2**

```bash
export CARGO_HOME="$PWD/.cargo-home"
mkdir -p "$CARGO_HOME"
cat > "$CARGO_HOME/config.toml" <<'TOML'
[registries.ecluse]
index = "sparse+http://127.0.0.1:8080/cargo/"

[source.crates-io]
replace-with = "ecluse"
TOML
cargo new --vcs none trial
cd trial
cargo add itoa@=1.0.15
cargo fetch
```

Cargo should fetch `itoa 1.0.15`. In the first terminal, confirm that lines name `itoa`. The index read and the download write similar lines.

The trial `CARGO_HOME` keeps Cargo's cache and settings inside the trial directory, so a crate cached elsewhere cannot stand in for the request.

If Cargo reports no matching version or a refusal, use [Investigate a failed install](@/docs/install-failed.md).

## 3. Check what is enabled {#policy}

This setup uses a seven-day minimum age. It has no advisory source, so known-malicious advisory checks and early security-fix admission are inactive.

For Cargo, the minimum age starts at the index record's `pubtime`. A version without a valid `pubtime` has an unknown age, so the age rule cannot admit it.
The Cargo default also denies a public crate whose normal or build dependency names a registry other than crates.io.
Build scripts and procedural macros still run on your machine, because the sparse index does not declare them.

For a repeatable policy check, add an exact package deny to the config, restart, and repeat the request with fresh client state. The [verification guide](@/docs/verify.md#policy) shows that check.

## 4. Finish the trial {#finish}

Press <kbd>Ctrl</kbd> + <kbd>C</kbd> in the first terminal to stop and remove the container. Run `unset CARGO_HOME` in the second terminal. The fetched crates remain in your trial directory.

This trial changes no global client setting. A team deployment also needs restricted network access, a stable HTTPS address, and operational checks.

{{ <next path="@/docs/plan-deployment.md" title="Choose your deployment" /> }}
