-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

module Ecluse.Runtime.Maintenance.CodeArtifact.DecideSpec (spec) where

import Data.HashMap.Strict qualified as HM
import Data.Text qualified as T
import Lens.Micro ((.~), (?~), (^.))
import Network.HTTP.Client (
    HttpException (HttpExceptionRequest, InvalidUrlException),
    HttpExceptionContent (ConnectionTimeout),
    defaultRequest,
 )
import Network.HTTP.Types (status403, status404, status429, status503)
import Network.HTTP.Types.Header (hRetryAfter)
import Test.Hspec

import Amazonka qualified as AWS
import Amazonka.CodeArtifact qualified as CA
import Amazonka.CodeArtifact.Lens qualified as CAL

import Ecluse.Core.Ecosystem (Ecosystem (Cargo, Npm, PyPI, RubyGems))
import Ecluse.Core.Fault (RetryAfter (RetryAfter), TransportCause (TransportProtocol, TransportTimeout), renderTransportCause, tfCause)
import Ecluse.Core.Package (mkPackageName, renderPackageName)
import Ecluse.Core.Registry.Maintenance (
    ConsentVerdict (ConsentGranted, ConsentWithheld),
    DeleteCeiling (AtMost),
    RetryAdvice (RetryDelayed, RetryFutile, RetryWorthwhile),
    StoreClass (StoreDestroyable, StorePreserved),
    StoreFault (..),
    VersionOutcome (VersionRefused, VersionRemoved),
    VersionPresence (VersionServed, VersionWithdrawn),
    refusalCode,
    refusalDetail,
 )
import Ecluse.Core.Registry.Maintenance.NameSpace (
    mkNameAlphabet,
    renderNamePrefix,
 )
import Ecluse.Core.Registry.Maintenance.Upstream (
    ExternalConnection (ExternalConnection),
    PermissionName (permissionNameText),
    RepositoryLinks (rlConnections, rlUpstreams),
    RepositoryName (RepositoryName),
    UndecidabilityReason (NetworkFailure),
    UnsafeReason (InsufficientPermissions),
    UpstreamSafety (Undecidable, Unsafe),
 )
import Ecluse.Core.Registry.Sweep.Outcome (renderStoreFault)
import Ecluse.Core.Version (mkVersion, renderVersion)
import Ecluse.Runtime.Maintenance.CodeArtifact.Decide.Internal (
    CodeArtifactStore (..),
    arnOfDescription,
    classifyRepository,
    classifyStoreFault,
    codeArtifactFormat,
    consentOfTags,
    consentTagKey,
    consentTagValue,
    cursorOfTags,
    cursorTagKey,
    cursorTagRequest,
    cursorUntagRequest,
    deleteCeiling,
    deleteRequest,
    describeRepositoryGrant,
    describeRepositoryRequest,
    describeUpstreamRefusal,
    describeUpstreamRequest,
    foldDeleteResponse,
    formatEcosystem,
    formatToken,
    listPackagesRequest,
    listTagsRequest,
    listVersionsRequest,
    listVersionsResult,
    packageCoordinates,
    packageNameFrom,
    packagesOfPage,
    presenceOf,
    repositoryOfResponse,
    repositoryOfStore,
    upstreamLinksOf,
 )
import Ecluse.Runtime.Maintenance.CodeArtifact.Support (
    connectedTo,
    describing,
    detailOf,
    npmStore,
    routedTo,
    serviceError,
    withCargoStore,
    withNpmStore,
    withPyPIStore,
    withRubyStore,
 )
import Ecluse.Runtime.Test.Aws (canonicalRequestMessage, plantedRefusal)
import Ecluse.Test.Maintenance (withBucket)
import Ecluse.Test.Package (babelCore, lodashName, npmVersion, unscopedPyPI)

spec :: Spec
spec = do
    formatSpec
    codecSpec
    presenceSpec
    requestSpec
    pypiRequestSpec
    cargoRequestSpec
    rubyRequestSpec
    ceilingSpec
    deleteFoldSpec
    faultSpec
    verdictSpec
    upstreamSpec
    cursorSpec

formatSpec :: Spec
formatSpec = describe "codeArtifactFormat" $ do
    it "names supported ecosystems by CodeArtifact's own format tokens" $ do
        fmap formatToken (codeArtifactFormat Npm) `shouldBe` Just "npm"
        fmap formatToken (codeArtifactFormat PyPI) `shouldBe` Just "pypi"
        fmap formatToken (codeArtifactFormat Cargo) `shouldBe` Just "cargo"
        fmap formatToken (codeArtifactFormat RubyGems) `shouldBe` Just "ruby"

    it "keeps the ecosystem a format was built from" $
        fmap formatEcosystem (codeArtifactFormat PyPI) `shouldBe` Just PyPI

    it "binds the native ruby format to RubyGems" $
        fmap formatEcosystem (codeArtifactFormat RubyGems) `shouldBe` Just RubyGems

codecSpec :: Spec
codecSpec = describe "the npm codec" $ do
    it "splits a scoped name into CodeArtifact's namespace and package" $
        packageCoordinates babelCore `shouldBe` (Just "babel", "core")

    it "gives an unscoped name no namespace" $
        packageCoordinates lodashName `shouldBe` (Nothing, "lodash")

    it "rebuilds the name a listing returned" $ do
        fmap renderPackageName (packageNameFrom Npm (Just "babel") "core") `shouldBe` Right "@babel/core"
        fmap renderPackageName (packageNameFrom Npm Nothing "lodash") `shouldBe` Right "lodash"

    it "reads a blank namespace as no namespace, never as an empty scope" $
        packageNameFrom Npm (Just "") "lodash" `shouldBe` Right lodashName

    it "drops a listing entry CodeArtifact returned with no package name" $ do
        let named = CA.newPackageSummary & CAL.packageSummary_package ?~ "lodash"
        packagesOfPage Npm [named, CA.newPackageSummary] `shouldBe` Right [lodashName]

    it "reads a blank listing package name as absent, dropping the entry" $
        packagesOfPage Npm [CA.newPackageSummary & CAL.packageSummary_package ?~ ""] `shouldBe` Right []

    it "reads a scoped listing entry back into a scoped name" $ do
        let scoped =
                CA.newPackageSummary
                    & CAL.packageSummary_package
                    ?~ "core"
                        & CAL.packageSummary_namespace
                    ?~ "babel"
        packagesOfPage Npm [scoped] `shouldBe` Right [babelCore]

    it "refuses an npm listing name outside the npm grammar" $ do
        packageNameFrom Npm (Just "babel") "p@g" `shouldSatisfy` isLeft
        packageNameFrom Npm Nothing "bad name" `shouldSatisfy` isLeft
        packagesOfPage Npm [CA.newPackageSummary & CAL.packageSummary_package ?~ "bad name"] `shouldSatisfy` isLeft

    it "reads PyPI listing names through the project grammar and refuses namespaces" $ do
        packageNameFrom PyPI Nothing "zope.interface" `shouldBe` Right (mkPackageName PyPI Nothing "zope.interface")
        packageNameFrom PyPI (Just "") "zope.interface" `shouldBe` Right (mkPackageName PyPI Nothing "zope.interface")
        for_ [Just "scope", Just " "] $ \namespace ->
            packageNameFrom PyPI namespace "valid-name" `shouldSatisfy` isLeft
        for_ ["", "bad/name", "bad name", "-leading"] $ \raw ->
            packageNameFrom PyPI Nothing raw `shouldSatisfy` isLeft

    it "retains Cargo's published case and separators without a namespace" $ do
        fmap renderPackageName (packageNameFrom Cargo Nothing "Published_Name") `shouldBe` Right "Published_Name"
        fmap renderPackageName (packageNameFrom Cargo (Just "") "Published_Name") `shouldBe` Right "Published_Name"

    it "refuses Cargo namespaces and invalid native names returned by the API" $ do
        for_ [Just "scope", Just " "] $ \namespace ->
            packageNameFrom Cargo namespace "valid-name" `shouldSatisfy` isLeft
        for_ ["", "1crate", "bad/name", "bad.name", "bad name"] $ \raw ->
            packageNameFrom Cargo Nothing raw `shouldSatisfy` isLeft

    it "refuses a whole Cargo page containing malformed or missing native coordinates" $ do
        let named = CA.newPackageSummary & CAL.packageSummary_package ?~ "Published_Name"
        fmap (map renderPackageName) (packagesOfPage Cargo [named]) `shouldBe` Right ["Published_Name"]
        for_ [CA.newPackageSummary, named & CAL.packageSummary_namespace ?~ "scope", named & CAL.packageSummary_package ?~ "bad/name"] $ \invalid ->
            packagesOfPage Cargo [named, invalid] `shouldSatisfy` isLeft

    it "retains RubyGems native spelling and rejects namespaces or malformed package names" $ do
        fmap renderPackageName (packageNameFrom RubyGems Nothing "Published.Name_1") `shouldBe` Right "Published.Name_1"
        for_ [Just "scope", Just " "] $ \namespace ->
            packageNameFrom RubyGems namespace "valid-name" `shouldSatisfy` isLeft
        for_ ["", "bad/name", "bad name"] $ \raw ->
            packageNameFrom RubyGems Nothing raw `shouldSatisfy` isLeft
        let named = CA.newPackageSummary & CAL.packageSummary_package ?~ "Published.Name_1"
        for_ [CA.newPackageSummary, named & CAL.packageSummary_namespace ?~ "scope", named & CAL.packageSummary_package ?~ ""] $ \invalid ->
            packagesOfPage RubyGems [named, invalid] `shouldSatisfy` isLeft

presenceSpec :: Spec
presenceSpec = describe "presenceOf" $ do
    it "serves a published or unlisted version" $
        map
            presenceOf
            [CA.PackageVersionStatus_Published, CA.PackageVersionStatus_Unlisted]
            `shouldBe` [VersionServed, VersionServed]

    it "withdraws every other status CodeArtifact names" $
        map
            presenceOf
            [ CA.PackageVersionStatus_Archived
            , CA.PackageVersionStatus_Deleted
            , CA.PackageVersionStatus_Disposed
            , CA.PackageVersionStatus_Unfinished
            ]
            `shouldBe` replicate 4 VersionWithdrawn

    it "withdraws a status this build does not know, rather than serve an unread one" $
        presenceOf (CA.PackageVersionStatus' "SOME_LATER_STATUS") `shouldBe` VersionWithdrawn

requestSpec :: Spec
requestSpec = describe "the requests the leaf builds" $ withNpmStore requestCases

requestCases :: CodeArtifactStore -> Spec
requestCases store = do
    it "addresses a package listing by domain, owner, repository, and format" $
        withBucket "" $ \everything -> do
            let request = listPackagesRequest store everything Nothing
            request ^. CAL.listPackages_domain `shouldBe` "acme"
            request ^. CAL.listPackages_repository `shouldBe` "mirror"
            request ^. CAL.listPackages_domainOwner `shouldBe` Just "111122223333"
            request ^. CAL.listPackages_format `shouldBe` Just CA.PackageFormat_Npm
            request ^. CAL.listPackages_nextToken `shouldBe` Nothing

    it "carries the page token onto the next listing call" $
        withBucket "" $ \everything ->
            listPackagesRequest store everything (Just "page-2") ^. CAL.listPackages_nextToken
                `shouldBe` Just "page-2"

    it "filters the listing by the bucket, on the package component the prefix matches" $
        withBucket "c" $ \prefix ->
            listPackagesRequest store prefix Nothing ^. CAL.listPackages_packagePrefix `shouldBe` Just "c"

    it "sends no prefix for the bucket that covers the whole repository" $
        withBucket "" $ \everything ->
            listPackagesRequest store everything Nothing ^. CAL.listPackages_packagePrefix `shouldBe` Nothing

    it "addresses a version listing by the package's namespace and base name" $ do
        let request = listVersionsRequest store babelCore (Just "page-2")
        request ^. CAL.listPackageVersions_package `shouldBe` "core"
        request ^. CAL.listPackageVersions_namespace `shouldBe` Just "babel"
        request ^. CAL.listPackageVersions_format `shouldBe` CA.PackageFormat_Npm
        request ^. CAL.listPackageVersions_domainOwner `shouldBe` Just "111122223333"
        request ^. CAL.listPackageVersions_nextToken `shouldBe` Just "page-2"

    it "sends an unscoped package with no namespace" $
        listVersionsRequest store lodashName Nothing ^. CAL.listPackageVersions_namespace `shouldBe` Nothing

    it "asks for listing pages of the 1000 names AWS allows, and sets nothing else" $
        withBucket "c" $ \prefix -> do
            let request = listPackagesRequest store prefix (Just "page-2")
            request ^. CAL.listPackages_maxResults `shouldBe` Just 1000
            (request & CAL.listPackages_maxResults .~ Nothing)
                `shouldBe` ( CA.newListPackages "acme" "mirror"
                                & (CAL.listPackages_domainOwner ?~ "111122223333")
                                & (CAL.listPackages_format ?~ CA.PackageFormat_Npm)
                                & (CAL.listPackages_packagePrefix ?~ "c")
                                & (CAL.listPackages_nextToken ?~ "page-2")
                           )

    it "asks for version pages of the 1000 versions AWS allows, and sets nothing else" $ do
        let request = listVersionsRequest store babelCore (Just "page-2")
        request ^. CAL.listPackageVersions_maxResults `shouldBe` Just 1000
        (request & CAL.listPackageVersions_maxResults .~ Nothing)
            `shouldBe` ( CA.newListPackageVersions "acme" "mirror" CA.PackageFormat_Npm "core"
                            & (CAL.listPackageVersions_domainOwner ?~ "111122223333")
                            & (CAL.listPackageVersions_namespace ?~ "babel")
                            & (CAL.listPackageVersions_nextToken ?~ "page-2")
                       )

    it "sends the versions to delete in their published spelling" $ do
        let request = deleteRequest store babelCore Nothing [npmVersion "7.0.0", npmVersion "7.1.0"]
        request ^. CAL.deletePackageVersions_versions `shouldBe` ["7.0.0", "7.1.0"]
        request ^. CAL.deletePackageVersions_package `shouldBe` "core"
        request ^. CAL.deletePackageVersions_namespace `shouldBe` Just "babel"
        request ^. CAL.deletePackageVersions_expectedStatus `shouldBe` Just CA.PackageVersionStatus_Published
        request ^. CAL.deletePackageVersions_repository `shouldBe` casRepository store
        request ^. CAL.deletePackageVersions_domainOwner `shouldBe` Just (casDomainOwner store)

    it "conditions a delete on the status the listing gave" $
        for_ [CA.PackageVersionStatus_Published, CA.PackageVersionStatus_Unlisted] $ \status ->
            deleteRequest store babelCore (Just (CA.fromPackageVersionStatus status)) [npmVersion "7.0.0"]
                ^. CAL.deletePackageVersions_expectedStatus
                `shouldBe` Just status

    it "describes and tags the repository the coordinates name" $ do
        describeRepositoryRequest store ^. CAL.describeRepository_repository `shouldBe` "mirror"
        describeRepositoryRequest store ^. CAL.describeRepository_domainOwner `shouldBe` Just "111122223333"
        listTagsRequest "arn:aws:codeartifact:eu-west-1:111122223333:repository/acme/mirror"
            ^. CAL.listTagsForResource_resourceArn
            `shouldBe` "arn:aws:codeartifact:eu-west-1:111122223333:repository/acme/mirror"

pypiRequestSpec :: Spec
pypiRequestSpec = describe "the requests the leaf builds for PyPI" $ withPyPIStore pypiRequestCases

pypiRequestCases :: CodeArtifactStore -> Spec
pypiRequestCases store = do
    it "asks for listing pages of the 1000 names AWS allows, and sets nothing else" $
        withBucket "r" $ \prefix -> do
            let request = listPackagesRequest store prefix Nothing
            request ^. CAL.listPackages_maxResults `shouldBe` Just 1000
            (request & CAL.listPackages_maxResults .~ Nothing)
                `shouldBe` ( CA.newListPackages "acme" "mirror"
                                & (CAL.listPackages_domainOwner ?~ "111122223333")
                                & (CAL.listPackages_format ?~ CA.PackageFormat_Pypi)
                                & (CAL.listPackages_packagePrefix ?~ "r")
                           )

    it "asks for version pages of the 1000 versions AWS allows, and sets nothing else" $ do
        let request = listVersionsRequest store (unscopedPyPI "requests") (Just "page-2")
        request ^. CAL.listPackageVersions_maxResults `shouldBe` Just 1000
        (request & CAL.listPackageVersions_maxResults .~ Nothing)
            `shouldBe` ( CA.newListPackageVersions "acme" "mirror" CA.PackageFormat_Pypi "requests"
                            & (CAL.listPackageVersions_domainOwner ?~ "111122223333")
                            & (CAL.listPackageVersions_nextToken ?~ "page-2")
                       )

cargoRequestSpec :: Spec
cargoRequestSpec = describe "native Cargo control-plane requests" $ withCargoStore $ nativeRequestCases Cargo "cargo" "1.0.0-rc.1+build"

rubyRequestSpec :: Spec
rubyRequestSpec = describe "native RubyGems control-plane requests" $ withRubyStore $ nativeRequestCases RubyGems "ruby" "1.0.0.pre.1"

nativeRequestCases :: Ecosystem -> Text -> Text -> CodeArtifactStore -> Spec
nativeRequestCases ecosystem format version store = do
    let name = mkPackageName ecosystem Nothing "Published_Name"
        nativeFormat = CA.PackageFormat' format
    it "lists native packages and preserves the pagination token" $
        withBucket "p" $ \prefix -> do
            let request = listPackagesRequest store prefix (Just "page-2")
            request ^. CAL.listPackages_format `shouldBe` Just nativeFormat
            request ^. CAL.listPackages_namespace `shouldBe` Nothing
            request ^. CAL.listPackages_nextToken `shouldBe` Just "page-2"
    it "preserves the published package identifier when listing versions" $ do
        let request = listVersionsRequest store name (Just "versions-2")
        request ^. CAL.listPackageVersions_format `shouldBe` nativeFormat
        request ^. CAL.listPackageVersions_package `shouldBe` "Published_Name"
        request ^. CAL.listPackageVersions_namespace `shouldBe` Nothing
        request ^. CAL.listPackageVersions_nextToken `shouldBe` Just "versions-2"
    it "physically deletes exact raw versions under the native format" $ do
        let request = deleteRequest store name (Just "Published") [mkVersion ecosystem version]
        request ^. CAL.deletePackageVersions_format `shouldBe` nativeFormat
        request ^. CAL.deletePackageVersions_package `shouldBe` "Published_Name"
        request ^. CAL.deletePackageVersions_namespace `shouldBe` Nothing
        request ^. CAL.deletePackageVersions_versions `shouldBe` [version]
        request ^. CAL.deletePackageVersions_expectedStatus `shouldBe` Just CA.PackageVersionStatus_Published

ceilingSpec :: Spec
ceilingSpec =
    describe "deleteCeiling" $
        it "accepts 100 versions per destructive CodeArtifact call" $
            deleteCeiling `shouldBe` AtMost 100

deleteFoldSpec :: Spec
deleteFoldSpec = describe "foldDeleteResponse" $ do
    it "reports one outcome for every version submitted" $ do
        let outcomes = foldDeleteResponse submitted (deleteResponse ["1.0.0"] [("1.1.0", "NOT_FOUND", "no such version")])
        map (renderVersion . fst) outcomes `shouldBe` ["1.0.0", "1.1.0", "1.2.0"]

    it "reads a reported success as removed" $
        outcomeFor "1.0.0" (deleteResponse ["1.0.0"] []) `shouldBe` Just VersionRemoved

    it "carries the backend's own code and message on a refusal" $ do
        let refusal = outcomeFor "1.1.0" (deleteResponse [] [("1.1.0", "NOT_ALLOWED", "origin control")])
        fmap describeOutcome refusal `shouldBe` Just (Just ("NOT_ALLOWED", "origin control"))

    it "refuses a version the response reported neither way, never counts it removed" $ do
        let unreported = outcomeFor "1.2.0" (deleteResponse ["1.0.0"] [])
        fmap describeOutcome unreported `shouldBe` Just (Just ("UNREPORTED", "the store answered with no outcome for this version"))

    it "names an unspecified error code rather than guessing one" $ do
        let response =
                CA.newDeletePackageVersionsResponse 200
                    & CAL.deletePackageVersionsResponse_failedVersions
                    ?~ HM.singleton "1.0.0" CA.newPackageVersionError
        fmap describeOutcome (outcomeFor "1.0.0" response) `shouldBe` Just (Just ("UNKNOWN", ""))
  where
    outcomeFor raw response =
        snd <$> find ((== raw) . fst) [(renderVersion v, outcome) | (v, outcome) <- foldDeleteResponse submitted response]

    describeOutcome = \case
        VersionRefused refusal -> Just (refusalCode refusal, refusalDetail refusal)
        _ -> Nothing

    submitted = [npmVersion "1.0.0", npmVersion "1.1.0", npmVersion "1.2.0"]

faultSpec :: Spec
faultSpec = describe "classifyStoreFault" $ do
    it "reads a missing package as an empty local inventory and preserves access failures" $ do
        fmap (^. CAL.listPackageVersionsResponse_versions) (listVersionsResult (Left (serviceError status404 "ResourceNotFoundException" []))) `shouldBe` Right Nothing
        -- A preserved failure keeps the classified fault, so the sweep reads its own advice
        -- rather than an empty inventory it would take for a cleared package.
        preservedAdvice (serviceError status403 "AccessDeniedException" []) `shouldBe` Just RetryFutile
        preservedAdvice (serviceError status404 "OtherException" []) `shouldBe` Just RetryFutile

    it "reads a throttle as worth another attempt" $
        adviceFor (serviceError status429 "ThrottlingException" []) `shouldBe` RetryWorthwhile

    it "reads a throttling code at any status the same way" $
        adviceFor (serviceError status403 "TooManyRequestsException" []) `shouldBe` RetryWorthwhile

    it "reads a server-side failure as worth another attempt" $
        adviceFor (serviceError status503 "ServiceUnavailable" []) `shouldBe` RetryWorthwhile

    it "honours a server-supplied retry-after in seconds" $
        adviceFor (serviceError status429 "ThrottlingException" [(hRetryAfter, "30")])
            `shouldBe` RetryDelayed (RetryAfter 30)

    it "ignores an http-date retry-after rather than guess a delay" $
        adviceFor (serviceError status429 "ThrottlingException" [(hRetryAfter, "Wed, 21 Oct 2026 07:28:00 GMT")])
            `shouldBe` RetryWorthwhile

    it "reads a refused permission as futile, because the next call is refused too" $
        adviceFor (serviceError status403 "AccessDeniedException" []) `shouldBe` RetryFutile

    it "reads a timeout as worth another attempt and keeps the transport cause" $ do
        let err = AWS.TransportError (HttpExceptionRequest defaultRequest ConnectionTimeout)
        adviceFor err `shouldBe` RetryWorthwhile
        tfCause (faultTransport (classifyStoreFault err)) `shouldBe` TransportTimeout

    it "reads an unusable URL as futile" $
        adviceFor (AWS.TransportError (InvalidUrlException "u" "unusable")) `shouldBe` RetryFutile

    it "renders a signature refusal on the store line by its code, status and request id, never the canonical request or a response header" $
        renderStoreFault (classifyStoreFault (plantedRefusal "CodeArtifact" "InvalidSignatureException" canonicalRequestMessage))
            `shouldBe` "CodeArtifact: HTTP 403 InvalidSignature (request req-1) (" <> renderTransportCause TransportProtocol <> ")"
  where
    adviceFor = faultRetry . classifyStoreFault

    -- The retry advice a preserved listing failure carries, 'Nothing' when it was not preserved.
    preservedAdvice = either (Just . faultRetry) (const Nothing) . listVersionsResult . Left

verdictSpec :: Spec
verdictSpec = describe "the verdicts a sweep reads before it deletes" $ do
    it "refuses a repository with an external connection, which refills itself" $
        classifyRepository (connectedTo "public:npmjs") `shouldSatisfy` preservedFor "public:npmjs"

    it "refuses a repository fed by an upstream" $
        classifyRepository (routedTo ["shared"]) `shouldSatisfy` preservedFor "shared"

    it "accepts a repository that holds only what was published to it" $
        classifyRepository CA.newRepositoryDescription `shouldBe` StoreDestroyable

    it "grants consent on the marker tag" $
        consentOfTags [CA.newTag consentTagKey consentTagValue] `shouldBe` ConsentGranted

    it "withholds consent when the marker carries another value" $
        consentOfTags [CA.newTag consentTagKey "false"] `shouldSatisfy` withheld

    it "withholds consent on an untagged repository, and says how to attach the marker" $
        consentOfTags [] `shouldSatisfy` describesAttachment

    it "reads the described repository, and faults when the store described none" $ do
        repositoryOfResponse (describing CA.newRepositoryDescription)
            `shouldBe` Right CA.newRepositoryDescription
        first detailOf (repositoryOfResponse (CA.newDescribeRepositoryResponse 200))
            `shouldBe` Left "the store described no repository"

    it "reads the ARN a tag call needs, and faults when the description carries none" $ do
        let arned = CA.newRepositoryDescription & CAL.repositoryDescription_arn ?~ "arn:aws:codeartifact:::repository/acme/mirror"
        arnOfDescription arned `shouldBe` Right "arn:aws:codeartifact:::repository/acme/mirror"
        first detailOf (arnOfDescription CA.newRepositoryDescription)
            `shouldBe` Left "the store described the repository without an ARN"

    it "reads a blank ARN as absent, so no tag call is addressed to it" $
        arnOfDescription (CA.newRepositoryDescription & CAL.repositoryDescription_arn ?~ "")
            `shouldBe` arnOfDescription CA.newRepositoryDescription
  where
    preservedFor named = \case
        StorePreserved reason -> named `T.isInfixOf` reason
        StoreDestroyable -> False

    withheld = \case
        ConsentWithheld _ -> True
        ConsentGranted -> False

    describesAttachment = \case
        ConsentWithheld descriptor ->
            consentTagKey `T.isInfixOf` descriptor && consentTagValue `T.isInfixOf` descriptor
        ConsentGranted -> False

{- What one @DescribeRepository@ answer says about the content a repository admits, and how the
probe reads a refusal of the call itself. -}
upstreamSpec :: Spec
upstreamSpec = describe "the private upstream's aggregation" $ do
    it "reads the external connections and the upstream repositories a description carries" $ do
        let described =
                connectedTo "public:npmjs"
                    & CAL.repositoryDescription_upstreams
                    ?~ [CA.newUpstreamRepositoryInfo & CAL.upstreamRepositoryInfo_repositoryName ?~ "shared"]
        rlConnections (upstreamLinksOf described) `shouldBe` [ExternalConnection "public:npmjs"]
        rlUpstreams (upstreamLinksOf described) `shouldBe` [RepositoryName "shared"]

    it "reads a repository that aggregates nothing as carrying no links at all" $ do
        rlConnections (upstreamLinksOf CA.newRepositoryDescription) `shouldBe` []
        rlUpstreams (upstreamLinksOf CA.newRepositoryDescription) `shouldBe` []

    it "drops an entry the store named neither a connection nor a repository in" $ do
        let unnamed =
                CA.newRepositoryDescription
                    & CAL.repositoryDescription_externalConnections
                    ?~ [CA.newRepositoryExternalConnectionInfo]
                        & CAL.repositoryDescription_upstreams
                    ?~ [CA.newUpstreamRepositoryInfo]
        rlConnections (upstreamLinksOf unnamed) `shouldBe` []
        rlUpstreams (upstreamLinksOf unnamed) `shouldBe` []

    it "starts a walk at the repository the store's own coordinates name" $
        fmap repositoryOfStore npmStore `shouldBe` Just (RepositoryName "mirror")

    it "addresses a hop by name, inside the domain the store was declared in" $ do
        let request = describeUpstreamRequest <$> npmStore <*> Just (RepositoryName "shared")
        fmap (^. CAL.describeRepository_repository) request `shouldBe` Just "shared"
        fmap (^. CAL.describeRepository_domain) request `shouldBe` Just "acme"
        fmap (^. CAL.describeRepository_domainOwner) request `shouldBe` Just (Just "111122223333")

    it "reads a refused identity as an unsafe answer, because it cannot clear the repository" $ do
        describeUpstreamRefusal (serviceError status403 "AccessDeniedException" [])
            `shouldBe` Unsafe (InsufficientPermissions describeRepositoryGrant)
        permissionNameText describeRepositoryGrant `shouldBe` "codeartifact:DescribeRepository"

    it "leaves every other refusal undecided, so a throttle or a fault decides nothing" $ do
        describeUpstreamRefusal (serviceError status429 "ThrottlingException" []) `shouldBe` Undecidable NetworkFailure
        describeUpstreamRefusal (serviceError status503 "ServiceUnavailable" []) `shouldBe` Undecidable NetworkFailure
        describeUpstreamRefusal (serviceError status404 "ResourceNotFoundException" []) `shouldBe` Undecidable NetworkFailure
        describeUpstreamRefusal (AWS.TransportError (HttpExceptionRequest defaultRequest ConnectionTimeout))
            `shouldBe` Undecidable NetworkFailure

-- A delete response reporting the named successes and failures, the way CodeArtifact does.
deleteResponse :: [Text] -> [(Text, Text, Text)] -> CA.DeletePackageVersionsResponse
deleteResponse successes failures =
    CA.newDeletePackageVersionsResponse 200
        & CAL.deletePackageVersionsResponse_successfulVersions
        ?~ HM.fromList [(raw, CA.newSuccessfulPackageVersionInfo) | raw <- successes]
            & CAL.deletePackageVersionsResponse_failedVersions
        ?~ HM.fromList
            [ (raw, CA.newPackageVersionError & CAL.packageVersionError_errorCode ?~ CA.PackageVersionErrorCode' code & CAL.packageVersionError_errorMessage ?~ message)
            | (raw, code, message) <- failures
            ]

-- The cursor's key and value are decided from the ecosystem alone, so no coordinates reach here.
cursorSpec :: Spec
cursorSpec = describe "the walk cursor's tag" $ do
    it "keys the cursor per ecosystem, so two mounts on one repository keep their own walk" $ do
        cursorTagKey Npm `shouldBe` "ecluse-dredger-cursor-npm"
        cursorTagKey PyPI `shouldNotBe` cursorTagKey Npm

    it "keeps the cursor key out of the consent key, so one grant cannot reach the other" $
        cursorTagKey Npm `shouldNotBe` consentTagKey

    it "writes the completed bucket under that one key alone" $
        withBucket "c" $ \completed -> do
            let request = cursorTagRequest Npm repositoryArn completed
            request ^. CAL.tagResource_resourceArn `shouldBe` repositoryArn
            map (^. CAL.tag_key) (request ^. CAL.tagResource_tags) `shouldBe` [cursorTagKey Npm]
            map (^. CAL.tag_value) (request ^. CAL.tagResource_tags) `shouldBe` ["c"]

    it "clears the walk by removing that one key alone" $ do
        let request = cursorUntagRequest Npm repositoryArn
        request ^. CAL.untagResource_resourceArn `shouldBe` repositoryArn
        request ^. CAL.untagResource_tagKeys `shouldBe` [cursorTagKey Npm]

    it "reads the recorded bucket back past the consent tag beside it" $
        fmap renderNamePrefix (cursorOfTags alphabet Npm [consentTag, cursorTag "c"])
            `shouldBe` Just "c"

    it "reads no cursor from a repository that records none" $
        cursorOfTags alphabet Npm [consentTag] `shouldBe` Nothing

    it "reads no cursor from another ecosystem's key" $
        cursorOfTags alphabet PyPI [cursorTag "c"] `shouldBe` Nothing

    it "reads no cursor from a value this alphabet cannot spell, so the walk starts over" $
        cursorOfTags alphabet Npm [cursorTag "z"] `shouldBe` Nothing

    it "reads no cursor from a blank value, which names no bucket" $
        cursorOfTags alphabet Npm [cursorTag ""] `shouldBe` Nothing
  where
    alphabet = mkNameAlphabet "abc"
    consentTag = CA.newTag consentTagKey consentTagValue
    cursorTag = CA.newTag (cursorTagKey Npm)

repositoryArn :: Text
repositoryArn = "arn:aws:codeartifact:eu-west-1:111122223333:repository/acme/mirror"
