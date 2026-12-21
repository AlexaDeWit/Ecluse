-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

module Ecluse.Composition.BootErrorSpec (spec) where

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types.Status (status503)
import Test.Hspec
import UnliftIO.Exception (throwIO)

import Ecluse.Composition.BootError (
    Advisory (DredgerQuotaOverrideUnmatched, MirrorTargetOnOwnPublicationTarget, MirrorTargetOnPrivateUpstream, PrivateUpstreamUndecided, RemediationSkipsWithoutStore),
    BootError (..),
    StoreMaintenanceReason (ClientBuildFailed, NoControlPlane),
    refuseOnThrow,
    renderAdvisory,
    renderBootError,
    renderBootErrors,
 )
import Ecluse.Config (
    PolicyError (UnknownRuleType),
    StoreTag (TagRegistry, TagVerdaccio),
 )
import Ecluse.Core.Credential (mkSecret)
import Ecluse.Core.Ecosystem (Ecosystem (..))
import Ecluse.Core.Registry.Maintenance.Upstream (
    ExternalConnection (ExternalConnection),
    PermissionName (PermissionName),
    RepositoryName (RepositoryName),
    UndecidabilityReason (ChainBoundExceeded, NetworkFailure, NoMechanism),
    UnsafeReason (ConfigurationEvidence, InsufficientPermissions),
 )
import Ecluse.Core.Rules.Types (RuleType (AllowScopeType, DenyIfDeprecatedType, DenyIfYankedType, DenyInstallTimeExecutionType))
import Ecluse.Runtime.Aws.Fault (AwsFault (AwsUndecodable), AwsParty (AwsServiceNamed), AwsRequestFailed (AwsRequestFailed))
import Ecluse.Runtime.Test.Aws (deliverRefreshFailure, holdsNoPlantedSecret, refreshFailures)
import Ecluse.Test.Package (unsafeRegistryUrl)
import Ecluse.Test.Stub (redirectedStatusException)

spec :: Spec
spec = do
    ruleBlockRenderSpec
    renderBootErrorSpec
    renderBootErrorsSpec
    renderAdvisorySpec
    refuseOnThrowSpec
    forM_ [(Npm, "NPM"), (PyPI, "PYPI")] $ \(eco, envName) ->
        it ("names the first-party dependency and fix for " <> show eco) $
            TE.encodeUtf8 (renderBootError (FirstPartyWithoutPrivateUpstream eco))
                `shouldBe` "ECLUSE_MOUNTS__"
                    <> envName
                    <> "__FIRST_PARTY is set but ECLUSE_MOUNTS__"
                    <> envName
                    <> "__PRIVATE_UPSTREAM is not: first-party names resolve from the private upstream alone. Configure privateUpstream for these names, or remove firstParty."
    it "names both upstream keys and their repository in the private/public refusal" $
        renderBootError (PrivateUpstreamOnPublicUpstream Npm "https://registry.example.test/npm/public/")
            `shouldBe` "ECLUSE_MOUNTS__NPM__PRIVATE_UPSTREAM and ECLUSE_MOUNTS__NPM__PUBLIC_UPSTREAM resolve to the same registry (https://registry.example.test/npm/public/): the private leg forwards caller credentials and admits versions without the public rules. Configure distinct repositories."

ruleBlockRenderSpec :: Spec
ruleBlockRenderSpec = describe "blocked-rule remedies" $ do
    for_ [(Npm, "npm", "NPM", DenyIfDeprecatedType, "DenyIfDeprecated"), (PyPI, "pypi", "PYPI", DenyIfYankedType, "DenyIfYanked"), (Cargo, "cargo", "CARGO", DenyIfYankedType, "DenyIfYanked")] $ \(eco, mount, envName, ty, name) ->
        it ("asks for a stated reach and names both choices on " <> toString mount) $
            renderBootError (RuleReachUnstated eco ty)
                `shouldBe` "mount \""
                    <> mount
                    <> "\" carries the rule "
                    <> name
                    <> " with no appliesTo. Its revocation is an opt-in, so state which you want under mounts."
                    <> mount
                    <> ".rules (ECLUSE_MOUNTS__"
                    <> envName
                    <> "__RULES): appliesTo: [admission] refuses new installs and leaves stored copies alone, and appliesTo: [admission, revocation] also has the Dredger delete a stored copy the public registry has since withdrawn, reading the public registry for every stored package."
    let entries =
            [ (DenyInstallTimeExecutionType, "DenyInstallTimeExecution", "Most PyPI releases offer a source distribution, which runs its own build on install, so this rule would deny nearly every release.")
            , (AllowScopeType, "AllowScope", "A PyPI project name has no scope, so this rule can never match one.")
            ]
        expected name reason =
            "mount \"pypi\" carries the rule "
                <> name
                <> ", which the pypi ecosystem blocks: "
                <> reason
                <> " A rule in shared rules reaches every mount. Move this type from shared rules into mounts.npm.rules, or disable its configured entry with enabled: false under mounts.pypi.rules (ECLUSE_MOUNTS__PYPI__RULES)."
    for_ entries $ \(ty, name, reason) ->
        it ("renders the complete remedy for " <> toString name) $
            renderBootError (RuleBlockedOnMount PyPI ty reason) `shouldBe` expected name reason
    it "retains both block lines beside an independent refusal" $
        renderBootErrors ([RuleBlockedOnMount PyPI ty reason | (ty, _, reason) <- entries] <> [MissingAdapter RubyGems])
            `shouldBe` T.unlines ([expected name reason | (_, name, reason) <- entries] <> ["mount rubygems has no adapter wired in this build"])
    for_ [(Npm, "npm", "NPM"), (RubyGems, "rubygems", "RUBYGEMS")] $ \(eco, name, envName) ->
        it ("moves a shared yank deny on " <> toString name <> " only into the mounts that support it") $
            renderBootError (RuleBlockedOnMount eco DenyIfYankedType "No yank flag.")
                `shouldBe` "mount \""
                    <> name
                    <> "\" carries the rule DenyIfYanked, which the "
                    <> name
                    <> " ecosystem blocks: No yank flag. A rule in shared rules reaches every mount. Move this type from shared rules into mounts.pypi.rules or mounts.cargo.rules, or disable its configured entry with enabled: false under mounts."
                    <> name
                    <> ".rules (ECLUSE_MOUNTS__"
                    <> envName
                    <> "__RULES)."

refuseOnThrowSpec :: Spec
refuseOnThrowSpec =
    describe "refuseOnThrow" $ do
        it "refuses an HTTP fault by its status at the dialled host:port, never the request or the response" $ do
            (authority, err) <- redirectedStatusException status503
            refuseOnThrow (PrivateUpstreamProbeFailed Npm) (throwIO err :: IO ())
                `shouldReturn` Left [PrivateUpstreamProbeFailed Npm (authority <> ": HTTP 503")]

        it "refuses a raised AWS fault by its own text, with no exception context after it" $
            refuseOnThrow (PrivateUpstreamProbeFailed Npm) (throwIO (AwsRequestFailed (AwsServiceNamed "STS") (AwsUndecodable 200)) :: IO ())
                `shouldReturn` Left [PrivateUpstreamProbeFailed Npm "AWS request failed at STS: HTTP 200, an answer that could not be decoded"]

        it "refuses a credential refresh failure handed to its thread by the typed cause, never the request" $ do
            failures <- refreshFailures
            for_ failures $ \failure ->
                refuseOnThrow (PrivateUpstreamProbeFailed Npm) (deliverRefreshFailure failure) >>= \case
                    Left [PrivateUpstreamProbeFailed Npm detail] -> do
                        detail `shouldSatisfy` T.isPrefixOf "AWS request failed at "
                        detail `shouldSatisfy` holdsNoPlantedSecret
                        detail `shouldNotSatisfy` T.isInfixOf "\n"
                    other -> expectationFailure ("expected one probe refusal, got " <> show other)

renderBootErrorsSpec :: Spec
renderBootErrorsSpec =
    describe "renderBootErrors" $
        it "reports every aggregated refusal, one line each, in the order it received them" $
            renderBootErrors [MissingAdapter PyPI, MirrorRoleWithoutMirroring]
                `shouldBe` renderBootError (MissingAdapter PyPI)
                    <> "\n"
                    <> renderBootError MirrorRoleWithoutMirroring
                    <> "\n"

renderBootErrorSpec :: Spec
renderBootErrorSpec = describe "renderBootError" $
    it "renders each boot-error kind as a distinct operator-facing line" $ do
        renderBootError (PolicyBootError (UnknownRuleType "x" "Y")) `shouldSatisfy` infixed "unknown type"
        renderBootError (MissingAdapter PyPI) `shouldSatisfy` infixed "no adapter"
        renderBootError (UnresolvedCredential Npm)
            `shouldSatisfy` infixed "mirror-write credential"
        renderBootError (QueueProviderUnavailable "pubsub") `shouldSatisfy` infixed "not available"
        renderBootError QueueRegionMissing `shouldSatisfy` infixed "AWS_REGION"
        renderBootError QueueRegionMissing `shouldSatisfy` infixed "AWS_ENDPOINT_URL_SQS"
        renderBootError (QueueUrlUnrecognised "https://queue.example.test/q")
            `shouldSatisfy` infixed "https://queue.example.test/q"
        renderBootError (QueueUrlUnrecognised "x") `shouldSatisfy` infixed "projects/{project}/topics/{topic}"
        renderBootError (QueueEndpointMalformed (mkSecret "http://u:tok@h"))
            `shouldSatisfy` infixed "AWS_ENDPOINT_URL_SQS"
        renderBootError (QueueEndpointMalformed (mkSecret "http://u:tok@h"))
            `shouldNotSatisfy` infixed "tok"
        renderBootError (AwsEndpointMalformed (mkSecret "http://u:tok@h"))
            `shouldSatisfy` infixed "AWS_ENDPOINT_URL"
        renderBootError (AwsEndpointMalformed (mkSecret "http://u:tok@h"))
            `shouldNotSatisfy` infixed "tok"
        renderBootError (AwsEndpointMalformed (mkSecret "http://u:tok@h"))
            `shouldNotSatisfy` infixed "AWS_ENDPOINT_URL_SQS"
        renderBootError (CodeArtifactMintFailed ("ECLUSE_MOUNTS__NPM__MIRROR_TARGET" :| []) "AccessDenied") `shouldSatisfy` infixed "transient"
        renderBootError (FirstPartyMissing Npm) `shouldSatisfy` infixed "ECLUSE_MOUNTS__NPM__FIRST_PARTY"
        for_ [(Npm, "at least one scope "), (PyPI, "at least one distribution or prefix "), (Cargo, "at least one crate or prefix "), (RubyGems, "at least one gem or prefix ")] $ \(eco, shape) -> do
            renderBootError (FirstPartyMissing eco) `shouldSatisfy` infixed shape
            renderBootError (FirstPartyMissing eco) `shouldNotSatisfy` infixed (if eco == Npm then "PyPI" else "npm")
        renderBootError (MirrorCompanionMismatch RubyGems) `shouldSatisfy` infixed "ECLUSE_MOUNTS__RUBYGEMS__MIRROR_TARGET"
        renderBootError (MirrorCompanionMismatch RubyGems) `shouldSatisfy` infixed "native metadata companions"
        renderBootError (PublishStaticCredentialNeedsEdge Npm TagVerdaccio) `shouldSatisfy` infixed "ECLUSE_MOUNTS__NPM__PUBLICATION_TARGET__VERDACCIO__TOKEN"
        renderBootError (PublicationTargetOnPublicUpstream Npm PyPI "https://store.example.test")
            `shouldSatisfy` infixed "ECLUSE_MOUNTS__NPM__PUBLICATION_TARGET (https://store.example.test) shares a host with ECLUSE_MOUNTS__PYPI__PUBLIC_UPSTREAM"
        renderBootError (PublicationTargetOnPublicUpstream Npm PyPI "https://store.example.test")
            `shouldSatisfy` infixed "publisher's own credential"
        -- Both host-rule refusals name the change that satisfies the rule, as the store-rule
        -- refusals do, so a warned operator never learns more than a refused one.
        renderBootError (PublicationTargetOnPublicUpstream Npm PyPI "https://store.example.test")
            `shouldSatisfy` infixed "point it at a registry that shares a host with no public upstream"
        renderBootError (PublicationTargetOnMountEndpoint Npm PyPI "privateUpstream" "https://store.example.test")
            `shouldSatisfy` infixed "ECLUSE_MOUNTS__NPM__PUBLICATION_TARGET is also ECLUSE_MOUNTS__PYPI__PRIVATE_UPSTREAM (https://store.example.test)"
        renderBootError (PublicationTargetOnMountEndpoint Npm PyPI "privateUpstream" "https://store.example.test")
            `shouldSatisfy` infixed "point it at a registry that holds no other role"
        renderBootError (MirrorTargetOnPublicUpstream Npm Npm "https://store.example.test")
            `shouldSatisfy` infixed "ECLUSE_MOUNTS__NPM__MIRROR_TARGET (https://store.example.test) shares a host with ECLUSE_MOUNTS__NPM__PUBLIC_UPSTREAM"
        renderBootError (MirrorTargetOnPublicUpstream Npm Npm "https://store.example.test")
            `shouldSatisfy` infixed "point it at a registry that shares a host with no public upstream"
        -- The mirror-store refusal adds the shared registry, which the operator needs to see
        -- because two keys can name one store under different spellings.
        renderBootError (MirrorTargetOnMountEndpoint Npm PyPI "privateUpstream" "https://store.example.test")
            `shouldSatisfy` infixed "ECLUSE_MOUNTS__NPM__MIRROR_TARGET is also ECLUSE_MOUNTS__PYPI__PRIVATE_UPSTREAM (https://store.example.test)"
        renderBootError (MirrorTargetOnMountEndpoint Npm PyPI "privateUpstream" "https://store.example.test")
            `shouldSatisfy` infixed "the Dredger permanently deletes from the mirror target"
        renderBootError (SplitRoleNeedsDurableQueue "ecluse proxy --no-worker")
            `shouldSatisfy` infixed "ecluse proxy --no-worker"
        renderBootError (SplitRoleNeedsDurableQueue "ecluse mirror") `shouldSatisfy` infixed "ECLUSE_QUEUE__URL"
        renderBootError MirrorRoleWithoutMirroring `shouldSatisfy` infixed "ECLUSE_MOUNTS__<ECOSYSTEM>__MIRROR_TARGET__<TAG>__URL"
        -- The queue backend refuses at the boot's own gate, so its render tells a transient
        -- fault from a permanent one exactly as the credential mint's does.
        renderBootError (MirrorQueueUnavailable "CredentialChainExhausted")
            `shouldSatisfy` infixed "ECLUSE_QUEUE__URL"
        renderBootError (MirrorQueueUnavailable "CredentialChainExhausted")
            `shouldSatisfy` infixed "transient"
        renderBootError (AdvisorySyncUnavailable "CredentialChainExhausted")
            `shouldSatisfy` infixed "ECLUSE_ADVISORIES__URL"
        renderBootError (AdvisorySyncUnavailable "CredentialChainExhausted")
            `shouldSatisfy` infixed "ECLUSE_ADVISORIES__DATA_DIR"
        renderBootError (AdvisorySyncUnavailable "CredentialChainExhausted")
            `shouldSatisfy` infixed "transient"
        renderBootError (StoreMaintenanceUnavailable Npm (NoControlPlane TagRegistry))
            `shouldSatisfy` infixed "ECLUSE_MOUNTS__NPM__MIRROR_TARGET has no usable store maintenance backend: its target is a registry store, which carries no store maintenance backend this build can sweep"
        renderBootError (StoreMaintenanceUnavailable Npm (NoControlPlane TagRegistry))
            `shouldSatisfy` infixed "deletes from every mount's mirror target"
        renderBootError (StoreMaintenanceUnavailable Npm (ClientBuildFailed "CredentialChainExhausted"))
            `shouldSatisfy` infixed "building its client failed: CredentialChainExhausted"
        renderBootError (StoreTagConflict Npm "mirrorTarget.codeArtifact" Npm "privateUpstream.verdaccio" "https://one.example.test")
            `shouldSatisfy` infixed "ECLUSE_MOUNTS__NPM__MIRROR_TARGET__CODE_ARTIFACT and ECLUSE_MOUNTS__NPM__PRIVATE_UPSTREAM__VERDACCIO"
        renderBootError (StoreTagConflict Npm "mirrorTarget.codeArtifact" Npm "privateUpstream.verdaccio" "https://one.example.test")
            `shouldSatisfy` infixed "one store has one backend, so declare both endpoints under the same tag"
        renderBootError (DredgerChunkPauseBeneathFloor 1 2)
            `shouldSatisfy` infixed "ECLUSE_DREDGER__CHUNK_PAUSE (dredger.chunkPause) is 1s, beneath the floor of 2s"
        renderBootError (DredgerChunkPauseBeneathFloor 1 2)
            `shouldSatisfy` infixed "may be raised and never lowered"
        renderBootError (ProgressWindowNotPositive 0)
            `shouldSatisfy` infixed "ECLUSE_LIMITS__PROGRESS_WINDOW (limits.progressWindow) is 0: the window"
        renderBootError (ProgressWindowNotBelowServeCap 50 50)
            `shouldSatisfy` infixed "ECLUSE_LIMITS__PROGRESS_WINDOW (limits.progressWindow) is 50, not below the 50-second cap"
        renderBootError (ProgressWindowNotBelowServeCap 50 50)
            `shouldSatisfy` infixed "so set it below 50"
        renderBootError (MinProgressBytesNotPositive 0)
            `shouldSatisfy` infixed "ECLUSE_LIMITS__MIN_PROGRESS_BYTES (limits.minProgressBytes) is 0: the bytes"
        renderBootError (DredgerQuotaScopeConflict "shared" "https://one.example.test/" "https://two.example.test/")
            `shouldSatisfy` infixed "one.example.test:443 and two.example.test:443 both define the capacity pool \"shared\""
        renderBootError (DredgerQuotaScopeConflict "shared" "https://one.example.test/" "https://two.example.test/")
            `shouldSatisfy` infixed "give the two entries the same quotas and weights or separate scopes"
        renderBootError PilotWithoutEcosystem
            `shouldSatisfy` infixed "ECLUSE_ADVISORIES__URL is set but no mount is declared"
        renderBootError PilotWithoutEcosystem
            `shouldSatisfy` infixed "ECLUSE_MOUNTS__<ECOSYSTEM>__"
        renderBootError (AdvisoryDenyWithoutStore Npm ("DenyIfCve" :| ["DenyIfEpss"]))
            `shouldSatisfy` infixed "mount \"npm\" enables rules that refuse without advisory evidence (DenyIfCve, DenyIfEpss)"
        renderBootError (AdvisoryDenyWithoutStore PyPI ("DenyIfKnownMalicious" :| ["AllowIfRemediatesCve"]))
            `shouldSatisfy` infixed "mount \"pypi\" enables rules that refuse without advisory evidence (DenyIfKnownMalicious, AllowIfRemediatesCve)"
        renderBootError (AdvisoryDenyWithoutStore Npm ("DenyIfCve" :| []))
            `shouldSatisfy` infixed "ECLUSE_ADVISORIES__URL (advisories.url) is unset"
        renderBootError (AdvisoryDenyWithoutStore Npm ("DenyIfCve" :| []))
            `shouldSatisfy` infixed "run ecluse pilot to publish an artifact"
        -- The refusal names the mount, the repository the evidence came from, and the connection,
        -- because the operator fixes it in that repository rather than in this configuration.
        renderBootError (PrivateUpstreamUnsafe Npm (ConfigurationEvidence (RepositoryName "shared") (ExternalConnection "public:npmjs")))
            `shouldSatisfy` infixed "ECLUSE_MOUNTS__NPM__PRIVATE_UPSTREAM admits public content: repository shared carries the external connection public:npmjs"
        renderBootError (PrivateUpstreamUnsafe Npm (ConfigurationEvidence (RepositoryName "shared") (ExternalConnection "public:npmjs")))
            `shouldSatisfy` infixed "point privateUpstream at a repository that has none"
        -- One constructor carries both a refused grant and an identity that never resolved, so
        -- the line names each, and the remedy the second operator needs.
        renderBootError (PrivateUpstreamUnsafe Npm (InsufficientPermissions (PermissionName "codeartifact:DescribeRepository")))
            `shouldSatisfy` infixed "refused codeartifact:DescribeRepository"
        renderBootError (PrivateUpstreamUnsafe Npm (InsufficientPermissions (PermissionName "codeartifact:DescribeRepository")))
            `shouldSatisfy` infixed "Or this role resolved no identity at all."
        renderBootError (PrivateUpstreamUnsafe Npm (InsufficientPermissions (PermissionName "codeartifact:DescribeRepository")))
            `shouldSatisfy` infixed "give this role an AWS identity carrying that grant"
        renderBootError (PrivateUpstreamUnsafe Npm (InsufficientPermissions (PermissionName "codeartifact:DescribeRepository")))
            `shouldSatisfy` infixed "An identity that cannot ask cannot clear the repository"
        -- A probe that threw settled nothing, and it is the proxy's failure as much as a store
        -- role's, so it says what was being checked rather than borrowing a store's vocabulary.
        renderBootError (PrivateUpstreamProbeFailed Npm "NoCredentials")
            `shouldSatisfy` infixed "the check for a connection to a public registry on ECLUSE_MOUNTS__NPM__PRIVATE_UPSTREAM threw: NoCredentials"
  where
    infixed :: Text -> Text -> Bool
    infixed needle hay = needle `T.isInfixOf` hay

-- | Every advisory constructor's rendered bytes: the line is all an operator gets, so a reword changes the contract.
renderAdvisorySpec :: Spec
renderAdvisorySpec = describe "renderAdvisory" $ do
    it "names the pair and the registry a mount's own private upstream collapsed onto" $
        advisoryBytes (MirrorTargetOnPrivateUpstream Npm Npm (unsafeRegistryUrl "https://store.example.test"))
            `shouldBe` "mount \"npm\": mirrorTarget and privateUpstream resolve to the same registry (https://store.example.test); the Dredger refuses this configuration, so pruning this mirror stays manual"

    it "names the neighbouring mount whose private upstream the mirror target collapsed onto" $
        advisoryBytes (MirrorTargetOnPrivateUpstream Npm PyPI (unsafeRegistryUrl "https://store.example.test"))
            `shouldBe` "mount \"npm\": mirrorTarget and mount \"pypi\" privateUpstream resolve to the same registry (https://store.example.test); the Dredger refuses this configuration, so pruning this mirror stays manual"

    it "names why an unchecked private upstream stayed the operator's to verify" $ do
        advisoryBytes (PrivateUpstreamUndecided Npm NoMechanism)
            `shouldBe` "ECLUSE_MOUNTS__NPM__PRIVATE_UPSTREAM was not checked for a connection to a public registry: its backend does not report the repositories and registries it aggregates. A repository that aggregates a public registry serves public packages as trusted private content, so confirming that this one does not stays yours"
        renderAdvisory (PrivateUpstreamUndecided Npm NetworkFailure) `shouldSatisfy` T.isInfixOf "its backend did not answer"
        renderAdvisory (PrivateUpstreamUndecided Npm ChainBoundExceeded) `shouldSatisfy` T.isInfixOf "crossed this walk's bounds"

    it "quotes the mirror target as configured, trailing slash included" $
        advisoryBytes (MirrorTargetOnOwnPublicationTarget Npm (unsafeRegistryUrl "https://store.example.test/npm/mirror/"))
            `shouldBe` "mount \"npm\": mirrorTarget and publicationTarget resolve to the same registry (https://store.example.test/npm/mirror/); the Dredger refuses this configuration, so pruning this mirror stays manual"

    it "reduces a declared capacity that names no store to its dialled authority, and says it paces nothing" $
        advisoryBytes (DredgerQuotaOverrideUnmatched "https://deploy:hunter2@gone.example.test/npm/")
            `shouldBe` "dredger.quotaOverrides: gone.example.test:443 names no store this deployment declares, so it paces nothing"

    it "names the mount whose remediation rule skips without a store, and what that costs" $
        advisoryBytes (RemediationSkipsWithoutStore PyPI)
            `shouldBe` "mount \"pypi\" enables AllowIfRemediatesCve with onUnavailable: skip, but ECLUSE_ADVISORIES__URL (advisories.url) is unset: the rule admits no fix, and every admitted artifact logs a skipped remediation check. Set the advisory store, or disable the rule"
  where
    advisoryBytes = TE.encodeUtf8 . renderAdvisory
