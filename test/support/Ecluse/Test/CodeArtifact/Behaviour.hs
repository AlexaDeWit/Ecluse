-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | How the modelled CodeArtifact answers where AWS documents more than one answer, or none.

Nobody has run Écluse against a real CodeArtifact, so each behaviour names what it rests on:

* /Documented/: the AWS user guide says so. @UG@ below is @https:\/\/docs.aws.amazon.com\/codeartifact\/latest\/ug@.
* /Recorded/: AWS recorded it on the real service in the checks it publishes at
  @https:\/\/github.com\/aws\/aws-emulator-evaluation-suite@, under @behavioral\/codeartifact@.
* /Reported/: a public issue shows it.
* /Assumed/: nothing says so. The other answers are modelled beside it, and Écluse has to be safe under each.
-}
module Ecluse.Test.CodeArtifact.Behaviour (
    Behaviour (..),
    FileDelivery (..),
    PlatformGems (..),
    PyPIDigest (..),
    RetainedOn (..),
    documentedBehaviour,
) where

import Network.HTTP.Types (Status, status307, status401)

import Ecluse.Core.Ecosystem (Ecosystem (PyPI))

-- | Where the bytes of a file come from.
data FileDelivery
    = {- | The repository endpoint answers with the bytes. Recorded for npm tarballs and a wheel of a few kilobytes at most
      (@check_codeartifact_npm_publish_and_install_through_repository_endpoint.py@,
      @check_codeartifact_pypi_simple_index_serves_a_published_wheel.py@).
      -}
      DeliveredDirectly
    | {- | A redirect to a signed address in the region's asset bucket. Documented: \"CodeArtifact repositories are designed to
      always redirect the request to Amazon S3\" (@UG\/npm-auth.html@), and every format but Python and Swift needs the
      bucket (@UG\/create-s3-gateway-endpoint.html@). The status and the refusal of a second credential are reported in
      @https:\/\/github.com\/ansible-collections\/community.general\/issues\/1171@.
      -}
      DeliveredFromBucket
    deriving stock (Eq, Show)

{- | What a gem built for another platform of a held version is to the repository. Assumed both ways. The guide's list of
formats whose versions accept another file is \"generic, PyPI and Maven\" (@UG\/packages-overview.html@), which leaves
Ruby out without saying what happens to it.
-}
data PlatformGems
    = -- | Another asset of the version, listed on a row of its own.
      PlatformsTogether
    | -- | A second publish of the version, refused with 409.
      FirstPlatformOnly
    deriving stock (Eq, Show)

-- | The digests a PyPI listing carries.
data PyPIDigest
    = -- | Documented (@UG\/python-compatibility.html@) and recorded (@check_codeartifact_pypi_simple_index_serves_a_published_wheel.py@).
      DigestSha256
    | -- | SHA-512 is reported once, without saying what else is listed: @https:\/\/github.com\/bazel-contrib\/rules_python\/issues\/3972@.
      DigestBoth
    | -- | The same report, read the other way it can be.
      DigestSha512Only
    deriving stock (Eq, Show)

{- | Which read copies an upstream's version into the read repository. The copy keeps the files the version had then:
\"The retained package version is not affected by [...] adding a new asset to it\" (@UG\/repo-upstream-behavior.html@).
-}
data RetainedOn
    = -- | Assumed. The recording reads the packument and then the tarball, so it can't tell which one counted (@check_codeartifact_upstream_chain_resolves_through_two_hops_and_caches_in_the_front_repository.py@).
      RetainedOnDownload
    | -- | Assumed: the guide speaks of a version being requested, without saying a listing never is such a request.
      RetainedOnListing
    deriving stock (Eq, Show)

-- | One way CodeArtifact may answer.
data Behaviour = Behaviour
    { bDelivery :: FileDelivery
    , bRedirect :: Status
    -- ^ The status of a redirect to the bucket. Reported as 307 for Maven, and named nowhere else.
    , bListingRedirects :: Bool
    -- ^ Whether a listing is redirected too. Nothing suggests it, and Écluse has to refuse it.
    , bRetainedOn :: RetainedOn
    , bExpiredLogin :: Status
    {- ^ The answer to a login that has expired. Recorded as 401 for a missing or unknown one
    (@check_repository_endpoint_unauthenticated_fetch_rejected.py@). The guide names no status for an expired one.
    -}
    , bListingLags :: Bool
    {- ^ Whether the first listing after an upload still lacks it. Assumed: the guide promises no read after a write
    through the native endpoints.
    -}
    , bAbsentIsEmpty :: Bool
    -- ^ Whether an unknown package answers 200 with nothing in it. Recorded as 404 for npm. Assumed otherwise.
    , bPyPIDigest :: PyPIDigest
    , bRequiresPython :: Bool
    {- ^ Whether a PyPI listing keeps @requires-python@. Documented as kept (@UG\/python-compatibility.html@). Reported lost
    once: @https:\/\/github.com\/python-poetry\/poetry\/issues\/9318@.
    -}
    , bRelativeUrls :: Bool
    -- ^ Whether a PyPI listing names its files relative to itself. Documented (@UG\/python-compatibility.html@).
    , bCompanions :: Bool
    {- ^ Whether a PyPI listing offers each file's PEP 658 metadata companion. Assumed: the guide's sample listing has no
    such field (@UG\/python-compatibility.html@).
    -}
    , bPlatformGems :: PlatformGems
    , bGemChecksums :: Bool
    {- ^ Whether @\/info@ rows carry a checksum. Assumed. The guide says the endpoint \"[r]eturns the version, dependency,
    and required-Ruby-version information\" (@UG\/bundler-compatibility.html@) and names no checksum, and its clients
    read a row without one.
    -}
    , bDirectoryGems :: Int
    -- ^ The most gems a repository may hold before @\/versions@ answers 400. Documented as 5,000 (@UG\/bundler-compatibility.html@).
    , bCompactSpecs :: Bool
    {- ^ Whether @quick\/Marshal.4.8@ answers. The guide lists @gem install@ as supported
    (@UG\/ruby-command-support.html@) and never names this file, which that command reads. Reported absent:
    @https:\/\/github.com\/ruby\/rubygems\/issues\/8244@.
    -}
    , bWholeCargoRows :: Bool
    {- ^ Whether an index row keeps more than the fields Cargo requires of any registry
    (@https:\/\/doc.rust-lang.org\/cargo\/reference\/registry-index.html@). Assumed: the guide documents the sparse
    index (@UG\/configure-use-cargo.html@) and none of its fields, nor yanking.
    -}
    }
    deriving stock (Eq, Show)

{- | Each documented or recorded answer, and where neither settles it the answer that asks the most of Écluse
without leaving it a listing it can't use.
-}
documentedBehaviour :: Ecosystem -> Behaviour
documentedBehaviour eco =
    Behaviour
        { bDelivery = if eco == PyPI then DeliveredDirectly else DeliveredFromBucket
        , bRedirect = status307
        , bListingRedirects = False
        , bRetainedOn = RetainedOnDownload
        , bExpiredLogin = status401
        , bListingLags = False
        , bAbsentIsEmpty = False
        , bPyPIDigest = DigestSha256
        , bRequiresPython = True
        , bRelativeUrls = True
        , bCompanions = False
        , bPlatformGems = PlatformsTogether
        , bGemChecksums = True
        , bDirectoryGems = 5000
        , bCompactSpecs = False
        , bWholeCargoRows = False
        }
