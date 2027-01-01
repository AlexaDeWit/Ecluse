# Haskell style guide

The coding-style reference for Écluse (package `ecluse`): formatting, documentation, naming, and
function design. For where code lives (module layout, the `Ecluse.<Area>` namespacing, the `.Types`
split), see [`docs/getting-started.md`](getting-started.md) → "Codebase layout". For why the stack
is what it is (relude, raw WAI, the effect style), see [`docs/architecture.md`](architecture.md).

> This guide outranks the nearest existing module. A neighbour that breaks a rule here is a file to
> fix, not a pattern to copy. Where the guide is silent, `core/src/Ecluse/Core/Package.hs` and
> `core/src/Ecluse/Core/Rules.hs` are the reference implementations. Read one before adding code
> beside it.

## Two principles that outrank taste

**Simple Haskell.** Prefer the boring, readable subset of the language. Favour concrete types and
plain functions over type-level programming: a sum type or a record beats a generic encoding. Keep
the extension set small (§2). Reach for the advanced toolbox (`GADTs`, `TypeFamilies`, `DataKinds`,
deep typeclass hierarchies, `TemplateHaskell`) only when the simple encoding is worse, and justify
it. When a clever solution and a boring one both work, the boring one wins.

**Parse, don't validate.** Écluse ingests untrusted input, so it parses rather than validates. A
parser turns loose input into a precise type that captures what it learned. A validator returns `()`
or `Bool` and discards it. That gives three rules:

- Make illegal states unrepresentable: a `NonEmpty a`, not "a list I checked", and a sum type, not
  a `Bool` plus a convention.
- Parse once at the boundary and carry the refined type inward. Adapters project wire formats into
  `Ecluse.Core.Package` types, so nothing above sees raw wire data (§4.4).
- Make smart constructors the parsers (§6), returning `Either Err T`, never `Bool`.

Same instinct as §10: a precise type removes the case that would otherwise crash.

---

## 1. Formatting

**fourmolu** ([`fourmolu.yaml`](../fourmolu.yaml)) owns layout: indentation, commas, line breaks,
and import alignment. Run `task format` before committing. `task format-check` gates it. **hlint**
([`.hlint.yaml`](../.hlint.yaml)) owns idioms and a large class of correctness issues: run
`task lint` and apply its suggestions. Don't format or argue by hand. The dev shell pins both
binaries. The rest of this guide covers what a tool can't decide.

---

## 2. Language baseline

- **GHC2021** is the language edition (set in `ecluse.cabal`), enabling `ImportQualifiedPost`
  (postpositive `qualified`, §8) among others.
- **Default extensions**, declared once in the cabal `common` stanza: `DerivingStrategies`,
  `LambdaCase`, `OverloadedStrings`, `StrictData`. Use a per-module `{-# LANGUAGE #-}` only for
  something local. Promote a common one to the stanza.
- Mild conveniences (`RecordWildCards`, `TupleSections`, `MultiWayIf`, `DerivingVia`) are fine
  when they simplify. The advanced extensions are opt-in per case, justified in a comment and
  the PR. When two designs work, pick the one needing fewer extensions.
- **`TemplateHaskell` is limited to `embedFile`** for the embedded default config. Any other use
  needs a maintainer's approval, justified in a comment and the PR.
- **`relude` is the prelude**, via cabal mixins. Use `Text`, not `String`: literals are `Text`,
  concatenate with `<>`, print with `putTextLn`. Partial functions are hidden by default, so keep
  them that way (§10). `containers`, `text`, `bytestring`, and `stm` are re-exported.
- **String types by role, strict over lazy.** Strict `Data.Text` is the working and API default.
  Strict `ByteString` holds raw bytes. Reserve lazy `ByteString` for streaming passthrough (the
  relayed tarball), never held state. `ShortText` is for bulk equality-only identifiers (§6.5).
  Fall back to `String` only at a library edge that speaks it, converting to `Text` at once.

---

## 3. Compiler flags

The warning set lives in the `common` stanza of `ecluse.cabal`. **Warnings are errors** (`-Werror`
in [`cabal.project`](../cabal.project)), so a clean build is a hard requirement.

`-Werror` makes *every* warning fatal, not these alone: the full `-Wall` set and relude's own
`WARNING` pragmas count too. So `undefined` and the `trace*` functions fail to compile in committed
code, at build time, before the `.hlint.yaml` ban (§10) runs. A stray `trace` breaks `task build`,
so remove it and use `katip` for logging. `error` is the one relude leaves warning-free (§10).

Three warnings are deliberately off: `-Wunused-packages` (the relude mixin defeats its attribution),
`-Wmissing-import-lists` (open internal imports, §8), and `-Wmissing-local-signatures`
(`where`-helpers may infer). Test suites add `-Wno-missing-export-lists` because `hspec-discover`
generates a `Main` without one. Relax warnings mid-refactor with an untracked `cabal.project.local`,
never with the committed flags.

---

## 4. Module organisation, namespacing, and exports

These structuring rules are durable. The current module list lives in the published Haddock index
and the root `Ecluse` synopsis, and [`docs/getting-started.md`](getting-started.md) → "Codebase
layout" records the project-specific patterns.

**4.1 Organise by concept, favouring small modules.** Group each area's types and the functions over
them into single-purpose modules. If a module does three things (domain types, JSON parsers,
resolution logic), split it. Past about 400 lines, consider a split: healthy modules cluster in
150-400. The deciding test is capability clusters, not line count. Split when a module holds two or
more clusters whose definitions don't reference each other. A module that is one cohesive decision
stays intact whatever its size.

**4.2 One namespace per area, module name = file path.** Each area gets a namespace. The capability
core uses `Ecluse.Core.<Area>` (`Rules`, `Registry`, `Queue`, `Security`), and the application shell
uses `Ecluse.<Area>` (`Config`, `Env`, `Log`). Organise by feature, not by layer. GHC requires the
module name to match the file path (`Ecluse.Core.Rules.Types` ⇄
`core/src/Ecluse/Core/Rules/Types.hs`). Tests mirror it (§12).

**4.3 Extract a `.Types` or `.Helpers` module only when the split pays for itself.** Split out
`Ecluse.<Area>.Types` for one of three gains. It breaks a cyclic import, gives several modules a
stable shared vocabulary, or separates simple data from heavy logic such as Aeson parsers. Don't
spin up a generic bucket first.

**4.4 Keep domain calculations pure and supply effects through interfaces.** Modules such as
`Ecluse.Core.Version` and `Ecluse.Core.Package` contain pure domain values and operations.
`Ecluse.Core.Rules` also coordinates effectful advisory reads, supplied through its dependencies.
The server and worker carry request or worker contexts through `ReaderT` over logging and `IO`.
Registry, queue, and credential backends are records of functions selected at composition time.
See [the backend interfaces](architecture/cloud-backends.md). Pure modules must not import the
effectful composition shell.

**4.5 Put instances with the type or the class, no orphans.** Define an instance in the module that
defines the type or the class. An orphan instance can be silently overlapped, and it makes import
order matter. If you need an instance for a type and class you don't own, wrap the type in a
`newtype`.

**4.6 Internal modules expose innards without widening the public API.** Domain types are
deliberately opaque (`Scope`'s constructor is hidden, §6). When a test or an advanced caller needs
the guts, don't widen the export list. Add an `Ecluse.<Area>.Internal` module that exports
everything, and re-export only the curated surface from the public module. Importing `.Internal`
opts out of the stability promise, as `text` and `bytestring` do.

**4.7 Exports.** Every module has an explicit export list (`-Wmissing-export-lists`): the public
contract. Everything absent is private and free to change. Export a type abstract (constructor
hidden, built with `mkX`) or with its constructors and fields (`PackageDetails (..)`). The choice
encodes whether the type has invariants to protect (§6), and it pairs with the `.Internal` hatch
(§4.6). Group a large export list with Haddock section headers. [`docs/haddock.md`](haddock.md) →
"Organising a module for navigation" owns that convention and the example.

**4.8 Delete superseded code when a replacement lands.** Delete the old implementation in the same
change. A fix applied to a dead copy is a silent no-op. The copy drifts from the live path and
misleads a reader into trusting code that never runs. The more security-relevant it looks, the worse
the damage. Dead code has no caller and no intended future caller. "We might need it later" is not
one. The compiler won't always catch it. An exported unused definition, a dead record field, and a
field bound only to refusing test stubs all compile clean under `-Werror`. Judge reachability from
the live composition root.

**4.9 One definition per job.** Before you write a helper, search for one that does the same job:
grep the domain nouns, and query the type shape in Hoogle or HLS. On a hit, call it, extend it, or
hoist it. Two near-identical definitions drift apart, and a fix then lands in only one of them. A
hoisted helper moves to the module that owns its main type. When no module owns that type, it moves
to the nearest common parent area of its callers. Never add a `Utils` or `Common` module to hold it
(§4.3). Write a second definition only when the existing one does not fit, and say why in the PR.
This matters most for an invariant that several paths enforce, such as how `latest` resolves in the
npm filter and in the packument merge, or lossless `Value` passthrough across filter, merge and serve.
Each path calls the one helper that holds it.

**4.10 Name the boundary for what it is.** "The Handle pattern" is the name for a record of functions
such as `MetadataClient`, `MirrorQueue` or `CredentialProvider`. Where components meet is an
"integration boundary", an "interface contract" or an "abstraction boundary".

---

## 5. Documentation (Haddock) and comments

[`docs/haddock.md`](haddock.md) holds the conventions: what to document, how much, and how lean.
Read it before writing a doc comment.

---

## 6. Naming and domain types

**6.1 Wrap domain values in newtypes, and keep them opaque when they carry an invariant.** A `Scope`
is more than `Text`. Its own type stops a caller confusing it with a package name, and gives one
place to normalise. The opaque type plus its smart constructor is the parser.

**6.2 Give an opaque type the `mk*` / `un*` / `render*` trio:** `mkX :: Raw -> X` is the only
builder, so it enforces the invariant. `unX :: X -> Raw` is the plain accessor.
`renderX :: X -> Text` is the canonical wire or display form, which may differ from the stored form.

```haskell
-- 'Scope' is an equality-only identifier, so it is stored as ShortText and the
-- Text <-> ShortText conversion happens once, here at the boundary (see 6.5).
newtype Scope = Scope ShortText
    deriving stock (Eq, Ord, Show)

-- | Build a 'Scope', tolerating an optional leading @\@@ sigil.
mkScope :: Text -> Scope
mkScope raw = Scope (TS.fromText (fromMaybe raw (T.stripPrefix "@" raw)))

unScope :: Scope -> Text          -- bare value
renderScope :: Scope -> Text      -- wire form, here with the leading '@'
```

Keep the information the domain needs. `Version` preserves the raw text and an optional parsed
`VersionKey`, which `mkVersion` constructs using the ecosystem's grammar. Ordering uses the
parsed key. The raw spelling remains available even when parsing cannot supply an ordering key.

**6.3 Prefix record fields with a short type tag** so selectors are unambiguous across modules:
`pkgName`, `pkgVersion`, `distTarball`, `ctxNow`.

**6.4 Names read as domain language.** Constructors are verbs/phrases of intent (`AllowScope`,
`DenyInstallTimeExecution`). Predicates read as assertions (`isAllow`).

**6.5 Store bulk equality-only identifiers as `ShortText`, converting only at the boundary.** Some
identifiers exist in bulk: every version of a packument, every dependency entry. Store one as
`ShortText` when it is only compared, keyed, or rendered, never sliced, parsed, or rewritten. It is
more compact, with no slice-sharing surprises. Convert once at the boundary: `mkX` does
`Text -> ShortText`, `unX`/`renderX` the reverse. Derive `Eq`/`Ord`/`Hashable` so interior compares
and `Map` keys run native. The discipline: **never convert in a hot loop**. If a value is *ever*
sliced, parsed, or rewritten (a URL rewritten at serve, an SRI digest parsed), keep it `Text`.
`Scope` and `PackageName`'s canonical and display keys are `ShortText`. `Hash.hashValue` and
`Artifact.artUrl` stay `Text`. The typed metadata view keeps the `Text` it shares with its served
document, for the reason in
[Metadata readers and performance](ecosystem-metadata.md#8-keep-only-what-a-reader-uses-in-the-typed-view).

---

## 7. Data types and deriving

**Always name the deriving strategy** (`-Wmissing-deriving-strategies`):
`deriving stock (Eq, Show, Ord)` for ordinary types, and `deriving newtype` when you want the
wrapped type's instance. Model decisions and outcomes as **sum types**, not booleans or stringly
flags. `RuleVerdict = Allow Reason | Deny (Maybe DbEtag) Reason | NoDecision Reason | CannotVet
FailureAlignment Inability` makes the four cases explicit, carries the audit reason with each, and
is total to match. The reason is a sum type of facts too. A total function renders it to text where
a reader needs it, such as a log line or a response body.

**Test a derivation only when its *specific* shape determines the contract.** A derived instance is lawful,
but the behaviour it picks rides on declaration structure. The compiler cannot see that, so a later
"cosmetic" refactor can silently move a contract. Ask: does an external party or a domain rule
depend on the *specific* shape, or only on the existence of *some* instance?

- **Order (`Ord`/`Enum`/`Bounded`)** is lexicographic by field and constructor declaration order.
  When the domain depends on it (severity, priority, version ranges), pin it with a test or route
  ordering through a function. `Version` and `PrecededRule` deliberately don't derive `Ord`.
- **Equality (`Eq`/`Ord`)** folds in every field. To exclude a field, hand-write the instance.
  `PackageName` hand-writes `Eq`/`Ord` over a canonical key so the display form never affects
  identity.
- **Wire contract (`ToJSON`/`FromJSON`)** couples the wire shape to the record structure, so a
  rename is a silent breaking change for clients you can't recompile. For an owned response,
  derive the schema from the *same* codec, or avoid that coupling. The npm reader retains
  supported installation fields in a packed source representation. Serving uses that
  representation rather than reconstructing metadata solely from typed policy facts.

Prefer designing the coupling away to testing a fragile derivation. A derived instance whose shape no
contract depends on needs no test. The patch coverage floor leaves room for those lines.

---

## 8. Imports

- **Qualified imports are postpositive** (`ImportQualifiedPost`): `import Data.Text qualified
  as T`.
- **Use the conventional aliases:** `T` for `Data.Text`, `Map` for `Data.Map.Strict`. Qualify
  anything whose unqualified names would collide or mislead.
- **Open imports are fine for our own internal modules** (`import Ecluse.Core.Package`), because
  we control those names. That is why `-Wmissing-import-lists` is off. For a third-party module,
  prefer a qualified import or an explicit import list.
- Let fourmolu order and align imports. Do not hand-sort.

---

## 9. Function design

**9.1 Functions are small and do one thing.** Compose small, named pieces. Three tripwires demand a
second look, never an automatic split. They are a body past roughly 25 lines, nesting past three
levels, and a `where` block that outweighs its equation. Essential length is fine: an exhaustive
per-constructor dispatch (§9.4), or a flat sequence of steps. Incidental length is the target. A
body that interleaves validating, deciding, rendering, and effects is long because structure is
missing, so name the concerns and split along them. An extraction earns its place only when the new
name lets the reader skip the body. Single-use glue that only makes sense beside its caller stays
inline.

**9.2 Prefer pure and total.** Keep the core logic pure and push `IO` to the edges. Annotate a
purity or totality guarantee **only where a caller needs the guarantee to use the interface**. Two examples: a
boundary parser a reader would expect to throw, and `verdictSource`'s verdicts never crashing the
gate on hostile metadata. Never annotate reflexively. On a signature with no `IO` and a total return
type, `-- Pure and total.` only restates the type. In a module whose header already says it is pure,
it restates the header too ([`docs/haddock.md`](haddock.md)). The effectful parts run in
the request and worker contexts over the logging transformer and `IO`. Composition supplies
the effectful operations through their explicit dependencies.

**9.3 Use `where` helpers, and lift them when they stop earning the nesting.** Name sub-steps with
local `where` helpers. A top-level binding always has a signature. A `where`-helper gets one when it
aids clarity. A helper earns its place by *closing over* the parent's context and staying small: a
few lines, the block smaller than its equation.

Lift a helper to the top level when it captures nothing local: it refers only to its own arguments
and module-level names. Lift a capturing one when it outgrows the block. A top-level function is
independently testable, visible by name in a profile, and readable without scanning the parent. When
you lift a capturing helper, pass what it captured as explicit parameters, roughly four or fewer.
Bundle the inputs in a small record if it needs more. Keep it unexported, and don't change what the
program computes: pass the computed value, never re-inline the expression, and leave effect order
unchanged.

**9.4 Dispatch on a sum type with `LambdaCase`** when the function does nothing with the argument
but match on it:

```haskell
ruleName :: Rule -> Text
ruleName = \case
    AllowScope{} -> "AllowScope"
    AllowIfOlderThan{} -> "AllowIfOlderThan"
    DenyInstallTimeExecution -> "DenyInstallTimeExecution"
```

Match every constructor explicitly, with no wildcard, when you want the compiler to flag you the day
someone adds a constructor.

**9.5 Measure before you trade clarity for speed.** A change that makes the code both simpler and
faster needs no number. A change that makes the code harder to read for speed needs a before and
after result from `task bench`, quoted in the commit body. Without that result, keep the readable
form. The standing hot-path rules (§2 string types, §6.5 conversions) are exempt: they are already
decided.

---

## 10. Totality: no partial functions

A policy proxy must not crash on hostile input, so Écluse **bans partial functions**.
[`.hlint.yaml`](../.hlint.yaml) carries the list and fails the lint on any use, and relude hides
most. Pattern-match the empty or missing case, or use the total alternative. Represent "might not
exist" in the type. `Decision` and `RuleVerdict` carry a reason for every branch, so a
failure is explainable rather than thrown.

**Partial record selectors and updates fall under the same ban.** `-Wpartial-fields`,
`-Wincomplete-record-selectors`, and `-Wincomplete-record-updates` reject them under `-Werror`.
Give each constructor its own nested record, or hoist the shared fields out of the sum.

### `error` and the unreachable-branch escape hatch

The ban on partial functions covers `error` too. "This branch is impossible" is a claim about
*today's* code. A later refactor can make it reachable, turning a dead branch into a live crash. So
first make the case unrepresentable. Use `NonEmpty` so there is no empty case. Return the value from
the function that established the invariant. Restructure the guards so the branch disappears. For
the rare branch that is *genuinely* unreachable and resists every such design, use a per-declaration
HLint ignore with a comment explaining why:

```haskell
-- Exhaustive over Int, but GHC's checker can't prove it, so the final branch
-- is required yet unreachable.
{- HLINT ignore classify "Avoid restricted function" -}
classify :: Int -> Text
classify n
    | n < 0 = "negative"
    | n == 0 = "zero"
    | n > 0 = "positive"
    | otherwise = error "unreachable: an Int is < 0, == 0, or > 0"
```

The annotation **names the single declaration** it sits above. `"Avoid restricted function"` is
HLint's fixed hint name, so use it verbatim. Keep the declaration **small**, because the ignore
unblocks *every* restricted function inside it. The justifying comment is **mandatory**. Reach for
the hatch sparingly, like a Semgrep ignore: a reviewer should agree the branch is genuinely dead.

---

## 11. Errors: values in the core, typed exceptions at the edge

An error's representation is a design decision: what shape it takes, and what monad it lives in.

**11.1 A domain outcome is a value. A fault is a typed exception.** A domain outcome is a result the
caller must *decide on*. Examples: a 404, a rejected publish, a packument that didn't parse, a
denied version. Return it in the type (`Either`, `Maybe`, or a purpose-built sum) so the caller
can't forget it. A fault is a condition no local caller can act on: a misconfigured base URL, a
broken invariant, a vanished resource. Raise it as a typed exception that unwinds to a boundary that
logs it and fails closed (`BootAborted`, the credential breaker's `CredentialError`). Context
decides which side a surface sits on. The mirror write returns an unformable publish URL as a value,
because the worker has a real retry-vs-drop decision. A credential wrapper built without its mint
leaf throws the typed `Unconfigured`, because there is nothing to decide.

**11.2 If you throw, throw a typed `Exception`, never a stringly one.** `.hlint.yaml` bans
`stringException`, `throwString`, and `userError`. They erase the type, so nothing downstream can
catch by category, and a `try` decays into grepping a message. Give the condition a type with an
`Exception` instance: a nullary marker, or a small sum like `CredentialError`, as the codebase does
for `BootAborted`. The rule holds in test code too: a test that simulates a failure throws a nullary
typed exception. There is no allowlist, and a finding is never fixed by adding one.

**11.3 Surface errors as values, and don't thread `ExceptT` through the base monad.** The effectful
shell runs in `ReaderT Env IO` over `unliftio`. `MonadUnliftIO` has no instance for `ExceptT`, nor
for `StateT` or `WriterT`, because unlifting a short-circuiting monad across an async-exception
boundary is unsafe. So a function in `ExceptT e (ReaderT Env IO)` cannot use `bracket`, `finally`,
`mask`, `async`, or `withRunInIO`, the exact machinery the edge is built on. Keep the base monad
`ReaderT Env IO` and report the error as a returned value (`IO (Either DomainError a)`). `ExceptT`
earns its place only in a small, IO-free span where `do`-notation short-circuiting reads better,
collapsed to an `Either` at the boundary. Don't introduce the `either` package's deprecated
`EitherT`.

**11.4 Justify every throw. A throw caught nearby wanted to be a value.** Each `throwIO` carries a
one-line reason why a value wouldn't do. The good reasons are narrow. The throw integrates with an
exception-based boundary you don't own: the credential breaker catches `SomeException` from its mint
leaf to count failures. Or the throw is a wiring fault with no per-request meaning. The tell that a
value was right: the throwing function, or its immediate caller, catches it and turns it back into a
normal result.

**11.5 Catch on the unliftio combinators, never base `Control.Exception`.** Use
`UnliftIO.Exception`. To catch broadly, use `tryAny`/`catchAny`, which catch *synchronous*
exceptions and re-raise asynchronous ones. A base `catch`/`try` at `SomeException` also swallows the
async exceptions the runtime delivers: cancellation from `race`/`concurrently`, a timeout, a
`ThreadKilled`. That defeats the structured-concurrency shutdown the shell depends on (§11.3). To
act on *every* exit including an async one, use `finally`/`withException`/`bracket`, which are
async-aware by construction.

**11.6 Name a new failure mode's disposition before choosing its shape.** Before you add a
throw, a catch, or an error type, name the failure's disposition. The dispositions
are Transient, Permanent, or Cancelled for a loop, Deny or Propagate for a request, and BootAbort,
FailUp, or Graceful for the process. Then pick the matching shape:

- An `Either`, when a caller decides per call.
- A confined typed exception, when one named boundary absorbs it.
- A classification at the adapter edge, when a client library's exception must not travel.

---

## 12. Tests

Test style lives beside the tier strategy: [`docs/testing.md`, Style](testing.md#style).

---

## 13. Character set

Use only ASCII in code and documentation. Two things are exempt: the name Écluse, and the occasional
passage a maintainer writes in Swedish. No em-dashes, en-dashes, or emoji, with one exception: `⚜️`.

---

## 14. Licence headers

Every tracked `.hs` file opens with an SPDX header (`SPDX-FileCopyrightText`,
`SPDX-License-Identifier`) above any pragma, so the licence travels with the file.
`task spdx-fix` stamps missing MIT headers and preserves existing licence identifiers.
The maintained json-stream fork retains BSD-3-Clause headers and upstream attribution.
`task lint-spdx` checks every tracked Haskell source.
