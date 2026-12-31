# Cargo integration

Cargo uses the shared admission, mirror, publication, maintenance, and telemetry paths.
The supported client contract is Cargo 1.74+ with sparse HTTPS indexes. Git index transport is outside
scope, because Écluse cannot proxy it.

Use these sources for the implemented contract:

| Concern | Authoritative source |
|---|---|
| Client setup and credential providers | [Connect Cargo](../web/content/docs/connect.md#cargo) |
| Routes, retained fields, and protocol limits | [Cargo protocol](../web/content/docs/protocol-support.md#cargo) |
| Configuration keys and defaults | [Default configuration](../config/default.yaml) |
| Discovery, source identity, and completion rationale | [Cargo integration](architecture/registry-model.md#cargo-integration) |
| Native fixtures, full contracts, and resource evidence | [Cargo testing](testing.md#cargo-native-provider) |
| Threats, controls, and accepted assumptions | [Canonical threat model](../threat-modelling/ecluse.yaml) |
| Extension process and interface ownership | [Adding an ecosystem](adding-an-ecosystem.md) and the Cargo modules' Haddock |

The runtime adapter requires measured native charge factors.
Ordinary arm64 CI must supply those observations. A missing factor remains an explicit failure.
