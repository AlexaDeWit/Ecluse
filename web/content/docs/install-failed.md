+++
title = "Investigate a failed install"
description = "Use the package manager's error and proxy logs to investigate an install reported by a developer or CI job."

weight = 32

[extra]
nav_title = "Investigate a failed install"
group = "Operate and troubleshoot"
kind = "Guide"
reference = "/docs/operations/"
+++

## Find the likely cause {#symptoms}

| What you see | Check first |
| --- | --- |
| No matching version | The minimum age, npm install scripts, npm dependencies on a git source, a remote URL or an unsupported scheme, Cargo dependencies from a registry other than crates.io, explicit denies, and file eligibility. Écluse leaves a refused version out of the listing. When the listing still offers other versions, nothing records why, in the response or in the logs. [Ask for the file](#why) to see the reason. |
| Every private install fails, or every package on the mount does | The caller's credential. A short-lived token has usually expired, and pip then reports only that no matching distribution exists. Have the caller [mint a new one](@/docs/move-a-team.md#expired) before you look at policy. |
| 401 | Whether `server.authToken` is set, because every client must then send that token. On Cargo a `401` can also come from the private registry. |
| 403 from an artifact request | The response body, which names the deciding rule or integrity refusal on npm, Cargo and RubyGems. A PyPI body holds only `server.helpMessage`. The proxy logs a refused download only at `debug`, as a `denied` line. A body that says `the private upstream refused access` is a credential problem and not policy. |
| 404 for a package | Whether the package name is spelled as published, then the refusal reason. Écluse answers `404` when no configured registry holds the name, when the registries hold the name but list no version, such as a package unpublished in full or a gem whose every version is yanked, and when no version passes your rules and integrity checks. For the last case, the npm `error` field and the Cargo and RubyGems response body name each deciding rule or integrity refusal. A PyPI body carries only `server.helpMessage`, so on PyPI the reasons are only in the proxy's logs. On every ecosystem the proxy writes one `info` line per refused listing that starts `refused the request: no version was admitted`, with the package name and each reason. At `debug` level, each refused version also gets a `denied` line. That line names the deciding rule and the reason class: `ReasonMissingIntegrity` for a file with no digest, and `ReasonBelowIntegrityFloor` for one whose strongest digest is weaker than the integrity floor. |
| 503 with `server is busy; retry later` | The proxy's own load, and not a registry. A few are normal. [Refusals that persist](@/docs/alerting.md#refusals) means that the pod is too small. |
| An empty 503, or a download that stops part way | The time limits: 60 seconds for a request, and 300 seconds for a file. The proxy logs a `warn` line that starts `a request reached the`. |
| Any other 503 | Whether Écluse can obtain required evidence or upstream data. Check advisory state, and whether the private registry answers. A failed private read refuses every package on the mount. When the mount has no private registry, or the private registry answers `404` or a document that admits no version of the package, check whether the public registry answers. |
| 502 | Whether the private registry answers with a [redirect Écluse does not follow](@/docs/private-reads.md#file-bucket), an unexpected status, or a document Écluse cannot use, such as one for another package or one past its bound. An invalid private reply refuses every package on the mount. When the mount has no private registry, or the private registry answers `404` or a document that admits no version of the package, check the same of the public registry. Écluse reads the public registry anonymously, so a public `401` or `403` answers 502 too, except on the RubyGems `/versions` directory, where it answers 403. A listing whose every version entry from the registries is malformed, such as a Cargo or RubyGems row with no checksum, answers 502 as well. The proxy's warning log names each dropped entry and its reason. |
| 500 with `internal server error` | A fault in Écluse. The proxy's `error` line starts `the request perimeter answered an escaped pre-commit fault`. [Report it](https://github.com/AlexaDeWit/Ecluse/issues/new?template=bug_report.yml) with the fields of that line. |
| A first-party package is missing | The private repository and declared names. First-party requests never fall back to public. |
| The package downloads from a public host | Client overrides, lockfiles, the configured public URL, and the network boundary. |
| The proxy logs no request | Écluse has no access log, so a quiet log does not prove that a client went around it. At `debug` it logs the metadata reads behind a request. Some requests need none and write nothing: an npm file that the private registry holds, which is all that `npm ci` asks for once your packages are mirrored, the RubyGems `/versions` directory, and a repeat download within `cache.ttl`. Look in the access log of the load balancer in front of Écluse. Then check client caches and registry selection, before you change policy. |

## Find the request {#request}

Use the package name, exact version, package manager, and failure time from the report or CI logs to locate the request.

Check the registry address the client used. A CodeArtifact credential does not establish that the request reached Écluse.

## See why one version is refused {#why}

Ask Écluse for the version's file. Use `curl -sS -i`, with the caller's credential when the mount has a private registry, and one of these paths under the public URL:

| Ecosystem | Path |
| --- | --- |
| npm | `/npm/NAME/-/NAME-VERSION.tgz`, or `/npm/@SCOPE/NAME/-/NAME-VERSION.tgz` |
| PyPI | `/pypi/simple/NAME/FILENAME` |
| Cargo | `/cargo/crates/NAME/VERSION/NAME-VERSION.crate` |
| RubyGems | `/rubygems/gems/NAME-VERSION.gem` |

A refused version answers `403`, and the body names the deciding rule. For PyPI, read the `denied` line that the proxy writes at `debug` instead. A version that Écluse serves answers `200` with the file.

## Check why it failed {#decision}

1. Find the refusal reason, in the response or [by asking for the file](#why).
2. Inspect the resolved policy for that mount, including its rule order.
3. Check whether the request uses the public or the private path.
4. If evidence is unavailable, restore the missing dependency before changing policy.

Écluse distinguishes denied requests from requests it cannot evaluate. Keep that distinction when deciding whether a retry can help.

Set `server.helpMessage` to tell callers how to contact your team.

{{ <task_link path="@/docs/log-messages.md" title="Look up a log message" description="What a line in the proxy, worker, Pilot or Dredger log asks you to do." /> }}

{{ <task_link path="@/docs/policy.md" title="Understand the policy decision" description="Defaults, precedence, and integrity checks." /> }}

{{ <task_link path="@/docs/exceptions.md" title="Review a package exception" description="Allow one identity without disabling the policy globally." /> }}

{{ <task_link path="@/docs/advisory-behaviour.md" title="Investigate unavailable advisory evidence" description="Missing generations, stale data, and feed failures." /> }}
