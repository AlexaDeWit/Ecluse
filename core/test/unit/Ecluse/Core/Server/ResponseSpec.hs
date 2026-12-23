-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

module Ecluse.Core.Server.ResponseSpec (spec) where

import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, nominalDay)
import Hedgehog (Gen, annotateShow, assert, cover, evalIO, failure, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Network.HTTP.Types (Status, statusCode, statusMessage)
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

import Ecluse.Core.Ecosystem (Ecosystem (Npm, PyPI))
import Ecluse.Core.Package (
    CodeExecSignal (NoCodeOnInstall, RunsCodeOnInstall),
    PackageDetails (..),
    mkPackageName,
    mkScope,
    renderPackageName,
 )
import Ecluse.Core.Rules (prepare)
import Ecluse.Core.Rules.Render (renderDecision)
import Ecluse.Core.Rules.Types (
    Decision (Admitted, Blocked, BlockedByDefault, Undecidable),
    EvalContext (EvalContext),
    Inability (EvaluationFailed),
    PrecededRule,
    Reason (RuleUnable, RunsOnInstall),
    Rule (AllowScope, DenyInstallTimeExecution),
    RuleEvidence,
    completeEvidence,
    identityEvidence,
 )
import Ecluse.Core.Server.Response (
    ArtifactStatus (..),
    PackumentStatus (..),
    RejectReason (..),
    Rejection (..),
    RetryAfter (..),
    RuleName (..),
    ServeDecision (..),
    Transience (..),
    appendHelp,
    artifactHttpStatus,
    artifactStatus,
    longestRetry,
    mkHelpMessage,
    packumentStatus,
    rejectAbsent,
    rejectUnavailable,
    serveDecisionOf,
 )
import Ecluse.Core.Version (mkVersion, renderVersion)
import Ecluse.Test.Package (sampleDetails, v1_0_0)
import Ecluse.Test.Rules (atDefaultPrecedence, blockedBy, evalRules, inertRuleDeps, isBlockedByDefault, remediation, revocation)

-- | A fixed "now" so age-based fixtures are deterministic.
now :: UTCTime
now = UTCTime (fromGregorian 2026 6 20) 0

-- | Decide a built-in policy through the one engine ('prepare' then 'evalRules') at 'now'.
decideAt :: [PrecededRule] -> RuleEvidence -> IO Decision
decideAt prs evidence = prepare inertRuleDeps prs >>= \prepared -> evalRules (EvalContext now Nothing) prepared evidence

-- | A scoped package version published @ageDays@ before 'now', with the install-code signal a deny rule reads.
pkg :: Text -> Integer -> CodeExecSignal -> RuleEvidence
pkg scope ageDays code =
    completeEvidence
        (sampleDetails (mkPackageName Npm (Just (mkScope scope)) "pkg") v1_0_0)
            { pkgPublishedAt = Just (addUTCTime (negate (fromInteger ageDays * nominalDay)) now)
            , pkgInstallCode = code
            }

-- | A status as its code and reason phrase, since 'Status' equality compares the code alone.
codeAndReason :: Status -> (Int, ByteString)
codeAndReason s = (statusCode s, statusMessage s)

spec :: Spec
spec = do
    describe "artifactStatus -- outcome to status (concrete artifact)" $ do
        -- The architecture table (web-layer.md#error-model), as a code-level
        -- truth table. Each serve outcome maps to exactly one artifact status.
        it "Admit streams a 200" $
            artifactStatus Admit `shouldBe` Ok
        it "a policy rejection is a 403" $
            artifactStatus (Reject (Rejection (ByPolicy (RuleName "DenyInstallTimeExecution") []) "no"))
                `shouldBe` Forbidden
        it "a will-resolve rejection (no Retry-After) is a 503 with no delay" $
            artifactStatus (Reject (Rejection (Unavailable (WillResolve Nothing)) "down"))
                `shouldBe` Unavailable' Nothing
        it "a will-resolve rejection carries its Retry-After delay" $
            artifactStatus (Reject (Rejection (Unavailable (WillResolve (Just (RetryAfter 30)))) "down"))
                `shouldBe` Unavailable' (Just (RetryAfter 30))
        it "a wont-resolve rejection is a 500, never a 503" $
            artifactStatus (Reject (Rejection (Unavailable WontResolve) "broken"))
                `shouldBe` ServerError
        it "a missing-integrity refusal is a 403 (an admission-policy denial)" $
            artifactStatus (Reject (Rejection MissingIntegrity "no integrity"))
                `shouldBe` Forbidden
        it "a below-floor refusal is a 403 (an admission-policy denial)" $
            artifactStatus (Reject (Rejection BelowIntegrityFloor "too weak"))
                `shouldBe` Forbidden
        it "an invalid upstream reply renders as 502 Bad Gateway" $
            codeAndReason (artifactHttpStatus (artifactStatus (Reject (Rejection UpstreamInvalid "redirected"))))
                `shouldBe` (502, "Bad Gateway")

        it "an artifact no upstream holds -> NotFound" $
            artifactStatus (rejectAbsent "no such version") `shouldBe` NotFound

    describe "artifactHttpStatus -- code and reason phrase" $ do
        it "Ok is 200 OK" $ codeAndReason (artifactHttpStatus Ok) `shouldBe` (200, "OK")
        it "Forbidden is 403 Forbidden" $ codeAndReason (artifactHttpStatus Forbidden) `shouldBe` (403, "Forbidden")
        it "an Unavailable' is 503 regardless of the Retry-After delay" $ do
            codeAndReason (artifactHttpStatus (Unavailable' Nothing)) `shouldBe` (503, "Service Unavailable")
            codeAndReason (artifactHttpStatus (Unavailable' (Just (RetryAfter 30)))) `shouldBe` (503, "Service Unavailable")
        it "ServerError is 500 Internal Server Error" $
            codeAndReason (artifactHttpStatus ServerError) `shouldBe` (500, "Internal Server Error")
        it "NotFound is 404 Not Found" $ codeAndReason (artifactHttpStatus NotFound) `shouldBe` (404, "Not Found")

    describe "rejectUnavailable -- the one refusal for a verdict nothing could decide" $ do
        -- Its transience comes from the projection the mirror worker also reads
        -- ('Ecluse.Core.Package.Admission.admissionTransience'). This is the status half of it.
        it "renders a clearing inability as a 503 carrying the suggested delay" $
            artifactStatus (rejectUnavailable (WillResolve (Just (RetryAfter 20))) "advisory source down")
                `shouldBe` Unavailable' (Just (RetryAfter 20))

        it "renders an inability no retry can clear as a 500, the status the worker's drop pairs with" $
            artifactStatus (rejectUnavailable WontResolve "an internal fault") `shouldBe` ServerError

    describe "packumentStatus -- status over the merged survivor set" $ do
        let denied = Reject (Rejection (ByPolicy (RuleName "DenyInstallTimeExecution") []) "no")
            transient d = Reject (Rejection (Unavailable (WillResolve d)) "down")
            broken = Reject (Rejection (Unavailable WontResolve) "broken")
            invalid = Reject (Rejection UpstreamInvalid "wrong package")
        it "serves (200) when any version survives, whatever else was excluded" $ do
            packumentStatus [Admit] `shouldBe` PackumentOk
            packumentStatus [denied, Admit, broken] `shouldBe` PackumentOk
        it "is denied when no survivor and every exclusion is by policy" $
            packumentStatus [denied, denied] `shouldBe` PackumentDenied
        it "is 403 for an empty decision set, which names no cause" $
            packumentStatus [] `shouldBe` PackumentForbidden
        it "is 503 when any exclusion may self-heal -- a retry may yield survivors" $
            packumentStatus [denied, transient Nothing] `shouldBe` PackumentUnavailable Nothing
        it "prefers 503 over 500: a will-resolve cause outranks a wont-resolve one" $
            packumentStatus [broken, transient Nothing] `shouldBe` PackumentUnavailable Nothing
        it "suggests the longest Retry-After among the transient causes" $
            packumentStatus [transient (Just (RetryAfter 5)), transient (Just (RetryAfter 30))]
                `shouldBe` PackumentUnavailable (Just (RetryAfter 30))
        it "carries a delay even when only some transient causes suggested one" $
            packumentStatus [transient Nothing, transient (Just (RetryAfter 10))]
                `shouldBe` PackumentUnavailable (Just (RetryAfter 10))
        it "is 500 when an exclusion is a permanent inability and none is retryable" $
            packumentStatus [denied, broken] `shouldBe` PackumentServerError
        it "is denied when no survivor and the only exclusion is a missing-integrity refusal" $
            packumentStatus [Reject (Rejection MissingIntegrity "no integrity")]
                `shouldBe` PackumentDenied
        it "is denied when no survivor and the only exclusion is a below-floor refusal" $
            packumentStatus [Reject (Rejection BelowIntegrityFloor "too weak")]
                `shouldBe` PackumentDenied
        it "is 502 when a responding upstream returned a packument for a different package" $
            packumentStatus [invalid] `shouldBe` PackumentBadGateway
        it "is 502 when both responding origins reported the wrong package" $
            packumentStatus [invalid, invalid] `shouldBe` PackumentBadGateway
        it "prefers 503 over 502: a retryable outage may yet yield a valid document" $
            packumentStatus [invalid, transient Nothing] `shouldBe` PackumentUnavailable Nothing
        it "prefers 502 over 500: a concrete gateway fault outranks a generic permanent inability" $
            packumentStatus [invalid, broken] `shouldBe` PackumentBadGateway
        it "prefers 502 over 403: a misreporting upstream outranks a deny-by-default" $
            packumentStatus [invalid, denied] `shouldBe` PackumentBadGateway
        -- Pin the whole precedence ladder at once, with every reason present, so a reordering or a
        -- miscategorised signal in the fold cannot slip past the pairwise cases.
        it "weighs every signal in one pass: a survivor outranks all exclusions" $
            packumentStatus [denied, transient (Just (RetryAfter 5)), invalid, broken, Admit]
                `shouldBe` PackumentOk
        it "with no survivor, the longest transient delay outranks 502, 500, and 403 together" $
            packumentStatus
                [denied, broken, invalid, transient (Just (RetryAfter 5)), transient (Just (RetryAfter 30))]
                `shouldBe` PackumentUnavailable (Just (RetryAfter 30))

    describe "longestRetry -- the longest suggested delay, or none" $ do
        it "is Nothing for an empty list" $
            longestRetry [] `shouldBe` Nothing
        it "is Nothing when no cause suggested a delay" $
            longestRetry [Nothing, Nothing] `shouldBe` Nothing
        it "is the maximum delay among those that suggested one" $
            longestRetry [Just (RetryAfter 5), Nothing, Just (RetryAfter 30), Just (RetryAfter 12)]
                `shouldBe` Just (RetryAfter 30)

    describe "HelpMessage -- trimmed at construction" $ do
        it "appends the message trimmed of surrounding whitespace, one separating space" $
            appendHelp (Just (mkHelpMessage "  Contact support.  ")) "denied"
                `shouldBe` "denied Contact support."
        it "an all-whitespace message collapses to blank and appends nothing" $
            appendHelp (Just (mkHelpMessage " \t ")) "denied" `shouldBe` "denied"

    describe "serveDecisionOf -- a rules Decision becomes a serve outcome" $ do
        it "a deny-rule decision rejects ByPolicy, naming the rule and its reason, with the rendered why" $ do
            let pd = pkg "public" 30 (RunsCodeOnInstall "preinstall hook")
            decision <- decideAt [atDefaultPrecedence DenyInstallTimeExecution] pd
            case serveDecisionOf pd decision of
                Reject rej -> do
                    rejectionReason rej `shouldBe` ByPolicy (RuleName "DenyInstallTimeExecution") [RunsOnInstall "preinstall hook"]
                    rejectionMessage rej `shouldSatisfy` T.isInfixOf "DenyInstallTimeExecution"
                    rejectionMessage rej `shouldSatisfy` T.isInfixOf "preinstall hook"
                Admit -> expectationFailure "a deny decision must reject, not admit"
        it "a deny-by-default decision rejects ByPolicy (no rule allowed it)" $ do
            let pd = pkg "public" 30 NoCodeOnInstall
            decision <- decideAt [] pd
            case serveDecisionOf pd decision of
                Reject rej -> do
                    rejectionReason rej `shouldBe` ByPolicy (RuleName "BlockedByDefault") []
                    rejectionMessage rej `shouldSatisfy` T.isInfixOf "denied"
                Admit -> expectationFailure "deny-by-default must reject, not admit"
        it "an approved decision admits -- only denials reject" $ do
            let pd = pkg "internal" 30 NoCodeOnInstall
            decision <- decideAt [atDefaultPrecedence (AllowScope (mkScope "internal"))] pd
            serveDecisionOf pd decision `shouldBe` Admit

        it "an effectful approval admits, like a pure approval" $ do
            let pd = pkg "public" 30 NoCodeOnInstall
            serveDecisionOf pd (Admitted "AllowAdvisory" remediation []) `shouldBe` Admit

        it "an effectful denial rejects ByPolicy, naming the effectful rule" $ do
            let pd = pkg "public" 30 NoCodeOnInstall
            case serveDecisionOf pd (Blocked "DenyAdvisory" Nothing revocation) of
                Reject rej -> do
                    rejectionReason rej `shouldBe` ByPolicy (RuleName "DenyAdvisory") [revocation]
                    rejectionMessage rej `shouldSatisfy` T.isInfixOf "DenyAdvisory"
                Admit -> expectationFailure "an effectful denial must reject, not admit"

        it "an undecidable decision rejects as Unavailable, carrying its transience" $ do
            -- Fail-closed: a needed effectful rule that could not be consulted
            -- rejects as Unavailable, the transience flowing through to the status.
            let pd = pkg "public" 30 NoCodeOnInstall
            case serveDecisionOf pd (Undecidable (WillResolve (Just (RetryAfter 20))) (RuleUnable "DenyAdvisory" EvaluationFailed)) of
                Reject rej -> rejectionReason rej `shouldBe` Unavailable (WillResolve (Just (RetryAfter 20)))
                Admit -> expectationFailure "an undecidable decision must reject, not admit"

    describe "serveDecisionOf for a typed version (the refusal both serve paths render)" $
        modifyMaxSuccess (const 500) $
            it "names the version, and takes its reason and every other word from the decision" $
                hedgehog $ do
                    version <- forAll genTypedVersion
                    other <- forAll genTypedVersion
                    policy <- forAll Gen.enumBounded
                    decision <- evalIO (decideUnder policy version)
                    cover 2 "admitted" (isNothing (refusalReason decision))
                    cover 5 "denied by a rule" (blockedBy decision == Just "DenyInstallTimeExecution")
                    cover 20 "denied by default" (isBlockedByDefault decision)
                    cover 10 "undecidable" (refusalReason decision == Just (Unavailable (WillResolve Nothing)))
                    cover 20 "an npm version" (pkgName version `elem` map pkgName npmVersions)
                    cover 20 "a PyPI version" (pkgName version `elem` map pkgName pypiVersions)
                    cover 40 "rendered for another version too" (subject other /= subject version)
                    case (refusalOf version decision, refusalOf other decision) of
                        (Admit, Admit) -> refusalReason decision === Nothing
                        (Reject mine, Reject theirs) -> do
                            Just (rejectionReason mine) === refusalReason decision
                            rejectionReason theirs === rejectionReason mine
                            rejectionMessage mine === renderDecision (completeEvidence version) decision
                            rejectionMessage theirs === renderDecision (completeEvidence other) decision
                            T.stripPrefix (subject version) (rejectionMessage mine) === T.stripPrefix (subject other) (rejectionMessage theirs)
                            assert (subject version `T.isPrefixOf` rejectionMessage mine)
                        outcomes -> annotateShow outcomes >> failure

-- The serve outcome of a decision for a typed version.
refusalOf :: PackageDetails -> Decision -> ServeDecision
refusalOf pd = serveDecisionOf (completeEvidence pd)

-- The reason a decision refuses with, its typed reasons included, or none for an admission.
refusalReason :: Decision -> Maybe RejectReason
refusalReason = \case
    Admitted{} -> Nothing
    Blocked name _ reason -> Just (ByPolicy (RuleName name) [reason])
    BlockedByDefault reasons -> Just (ByPolicy (RuleName "BlockedByDefault") reasons)
    Undecidable transience _ -> Just (Unavailable transience)

-- How a refusal names a version.
subject :: PackageDetails -> Text
subject pd = renderPackageName (pkgName pd) <> "@" <> renderVersion (pkgVersion pd)

-- A rule set, and whether the engine reads the whole version or its identity alone.
data Policy
    = NoRule
    | AllowsInternalScope
    | DeniesInstallCode
    | InstallSignalUnread
    deriving stock (Bounded, Enum, Show)

decideUnder :: Policy -> PackageDetails -> IO Decision
decideUnder policy pd = case policy of
    NoRule -> decideAt [] (completeEvidence pd)
    AllowsInternalScope -> decideAt [atDefaultPrecedence (AllowScope (mkScope "internal"))] (completeEvidence pd)
    DeniesInstallCode -> decideAt installRule (completeEvidence pd)
    InstallSignalUnread -> decideAt installRule (identityEvidence (pkgName pd) (pkgVersion pd))
  where
    installRule = [atDefaultPrecedence DenyInstallTimeExecution]

-- A version of either ecosystem, with or without code that runs on install.
genTypedVersion :: Gen PackageDetails
genTypedVersion = do
    version <- Gen.element (npmVersions <> pypiVersions)
    code <- Gen.element [NoCodeOnInstall, RunsCodeOnInstall "preinstall hook"]
    pure version{pkgInstallCode = code}

npmVersions, pypiVersions :: [PackageDetails]
npmVersions =
    [ sampleDetails (mkPackageName Npm (Just (mkScope "internal")) "pkg") v1_0_0
    , sampleDetails (mkPackageName Npm (Just (mkScope "internal")) "tool") (mkVersion Npm "3.0.0")
    , sampleDetails (mkPackageName Npm (Just (mkScope "public")) "pkg") (mkVersion Npm "2.1.3-beta.1")
    , sampleDetails (mkPackageName Npm Nothing "is-odd") (mkVersion Npm "0.0.1")
    ]
pypiVersions =
    [ sampleDetails (mkPackageName PyPI Nothing "requests") (mkVersion PyPI "2.34.2")
    , sampleDetails (mkPackageName PyPI Nothing "azure-storage-blob") (mkVersion PyPI "12.0.0")
    ]
