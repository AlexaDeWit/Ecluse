+++
title = "Try a Bundler install"
description = "Run Écluse on your machine and install a gem through it. You need Docker and Bundler 2.6.9 or 4.0.23."

weight = 51

[extra]
nav_title = "Try a Bundler install"
group = "Set up"
kind = "Guide"
reference = "/docs/quick-start/"
+++

RubyGems | Switch to [npm](@/docs/try-npm.md), [Python](@/docs/try-pypi.md) or [Cargo](@/docs/try-cargo.md)

## 1. Start the proxy {#start}

**Terminal 1**

```bash
docker run --rm --name ecluse-trial \
  -p 127.0.0.1:8080:8080 \
  -e ECLUSE_MOUNTS__RUBYGEMS__ENABLED=true \
  -e ECLUSE_SERVER__PUBLIC_URL=http://127.0.0.1:8080 \
  -e ECLUSE_OBSERVABILITY__LOG_LEVEL=debug \
  ghcr.io/alexadewit/ecluse:0.5.0 proxy
```

Leave this terminal open. At the `debug` level it shows the metadata reads behind each request. The proxy listens only on your machine. It does not write to a package registry.

## 2. Install a gem {#install}

In a second terminal, create an empty directory for the trial. Then run:

**Terminal 2**

```bash
cat > Gemfile <<'RUBY'
source "http://127.0.0.1:8080/rubygems/"
gem "rack", "3.1.8"
RUBY
export BUNDLE_USER_HOME="$PWD/.bundle-home"
bundle config set --local path vendor/bundle
bundle install
```

Bundler should install `rack 3.1.8`. In the first terminal, confirm that lines name `rack`. The `/versions` request writes no line when it succeeds.

The trial `BUNDLE_USER_HOME` and local install path keep Bundler's cache inside the trial directory, so a gem cached elsewhere cannot stand in for the request.

If Bundler reports no matching version or a refusal, use [Investigate a failed install](@/docs/install-failed.md).

## 3. Check what is enabled {#policy}

This setup uses a seven-day minimum age. It has no advisory source, so known-malicious advisory checks and early security-fix admission are inactive.

For RubyGems, the minimum age starts at the newest file upload in the release, so adding a platform gem can restart its waiting period.
Native extensions still build on your machine. RubyGems metadata does not mark them, so no default rule refuses them.

For a repeatable policy check, add an exact package deny to the config, restart, and repeat the request with fresh client state. The [verification guide](@/docs/verify.md#policy) shows that check.

## 4. Finish the trial {#finish}

Press <kbd>Ctrl</kbd> + <kbd>C</kbd> in the first terminal to stop and remove the container. Run `unset BUNDLE_USER_HOME` in the second terminal. The installed gems remain in your trial directory.

This trial changes no global client setting. A team deployment also needs restricted network access, a stable HTTPS address, and operational checks.

{{ <next path="@/docs/plan-deployment.md" title="Choose your deployment" /> }}
