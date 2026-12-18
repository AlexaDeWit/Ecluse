-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

module Ecluse.Runtime.Queue.SqsSpec (spec) where

import Data.Text qualified as T
import Katip (closeScribes)
import Network.HTTP.Types (hContentType, status403)
import Network.Wai (Application, responseLBS)
import Network.Wai.Handler.Warp (testWithApplication)
import Test.Hspec

import Ecluse.Core.Ecosystem (Ecosystem (Cargo, Npm, PyPI, RubyGems))
import Ecluse.Core.Fault (TransportFault (tfDetail))
import Ecluse.Core.Package (mkPackageName, mkScope)
import Ecluse.Core.Queue (
    DeadLetterTerminus (TerminusAbsent, TerminusAttached),
    DeliveryBudget (DeliveryBudget),
    MirrorJob (..),
    QueueMessage (..),
    RemoteSpanContext (..),
    Seconds (..),
    decodeJob,
    defaultDeliveryBudget,
    encodeJob,
    mkReceiptHandle,
 )
import Ecluse.Core.Queue.Lease (MonoTime (MonoTime), ReceiptLease, receiptLease)
import Ecluse.Core.Security.Egress (mkRegistryUrl)
import Ecluse.Core.Version (mkVersion)
import Ecluse.Core.Worker.Lease (LeaseOps (loRenew), queueLeaseOps)
import Ecluse.Runtime.Queue.Sqs.Internal (
    ReceivedMessage (..),
    SqsConfig (..),
    deadLetterTerminusOf,
    defaultSqsConfig,
    liftReceivedMessages,
    mirrorJobPackage,
    sqsQueueOver,
 )
import Ecluse.Runtime.Test.Aws (canonicalRequestMessage, loopbackAwsEnv, plantedHeader)
import Ecluse.Test.Log (captureStdout, jsonLogEnv, newTestLogEnv)
import Ecluse.Test.Package (unsafeFilename)
import Ecluse.Test.Registry.Npm qualified as NpmFixture

-- | An unscoped npm job fixture.
npmJob :: MirrorJob
npmJob =
    MirrorJob
        { jobPackage = mkPackageName Npm Nothing "lodash"
        , jobVersion = mkVersion Npm "4.17.21"
        , jobTriggerFilename = Just (unsafeFilename "lodash-4.17.21.tgz")
        , -- A populated trace-context carrier, so the round-trip proves the W3C
          -- traceparent/tracestate survive the wire mapping.
          jobTraceContext =
            Just
                RemoteSpanContext
                    { rscTraceparent = "00-0af7651916cd43dd8448eb211c80319c-b7ad6b7169203331-01"
                    , rscTracestate = "ecluse=1"
                    }
        }

-- | A scoped npm job fixture, to exercise the namespace arm of the wire mapping.
scopedJob :: MirrorJob
scopedJob =
    MirrorJob
        { jobPackage = mkPackageName Npm (Just (mkScope "babel")) "core"
        , jobVersion = mkVersion Npm "7.24.0"
        , jobTriggerFilename = Just (unsafeFilename "core-7.24.0.tgz")
        , -- The absent-carrier case (tracing off at enqueue), so both arms round-trip.
          jobTraceContext = Nothing
        }

-- | A PyPI job fixture: a different ecosystem, no scope.
pypiJob :: MirrorJob
pypiJob =
    MirrorJob
        { jobPackage = mkPackageName PyPI Nothing "Flask"
        , jobVersion = mkVersion PyPI "3.0.2"
        , jobTriggerFilename = Just (unsafeFilename "flask-3.0.2.tar.gz")
        , jobTraceContext = Nothing
        }

cargoJob :: MirrorJob
cargoJob =
    MirrorJob
        { jobPackage = mkPackageName Cargo Nothing "Published_Name"
        , jobVersion = mkVersion Cargo "1.0.0-rc.1+build"
        , jobTriggerFilename = Just (unsafeFilename "Published_Name-1.0.0-rc.1+build.crate")
        , jobTraceContext = Nothing
        }

-- A namespaced PyPI job, which the queue boundary refuses.
namespacedPypiJob :: MirrorJob
namespacedPypiJob =
    pypiJob{jobPackage = mkPackageName PyPI (Just (mkScope "acme")) "Flask"}

-- A producer with tracing disabled omits the traceContext key.
noTraceContextBody :: Text
noTraceContextBody =
    "{\"ecosystem\":\"npm\",\"name\":\"left-pad\",\
    \\"version\":\"1.3.0\",\"artifactUrl\":\"https://registry.npmjs.org/left-pad/-/left-pad-1.3.0.tgz\",\
    \\"filename\":\"left-pad-1.3.0.tgz\"}"

spec :: Spec
spec = do
    describe "encodeJob / decodeJob round-trip" $ do
        for_ roundTripJobs $ \(label, job) ->
            it (toString label) $
                decodeJob mirrorJobPackage mkRegistryUrl (encodeJob job) `shouldBe` Right job

        it "decodes a job body with no traceContext key to a Nothing carrier" $
            -- A job enqueued with tracing off carries no "traceContext" key, not even a null. It
            -- must decode to a job with no carrier through the '.:?'-absent path, rather than fail.
            case decodeJob mirrorJobPackage mkRegistryUrl noTraceContextBody of
                Left err -> expectationFailure (toString err)
                Right job -> do
                    jobTraceContext job `shouldBe` Nothing
                    jobPackage job `shouldBe` mkPackageName Npm Nothing "left-pad"
                    jobVersion job `shouldBe` mkVersion Npm "1.3.0"

    describe "decodeJob -- the one npm name grammar at the queue trust boundary" $ do
        -- The payload is untrusted, so its namespace and name are re-joined and read through the
        -- same splitter the front door uses ('mirrorJobPackage'). The verdicts are the shared table's.
        for_ NpmFixture.npmNameVerdicts $ \(raw, valid) ->
            it (NpmFixture.nameVerdictLabel raw valid) $
                isRight (decodeJob mirrorJobPackage mkRegistryUrl (jobBodyFor "npm" raw)) `shouldBe` valid

        it "rebuilds a scoped name from the payload's separate namespace and name fields" $
            case decodeJob mirrorJobPackage mkRegistryUrl (jobBodyFor "npm" "@babel/core") of
                Left err -> expectationFailure (toString err)
                Right job -> jobPackage job `shouldBe` mkPackageName Npm (Just (mkScope "babel")) "core"

        it "names the unusable component when it refuses an npm name" $
            case decodeJob mirrorJobPackage mkRegistryUrl (jobBodyFor "npm" "@scope/p@g") of
                Left err -> err `shouldSatisfy` ("unusable npm name component" `T.isInfixOf`)
                Right job -> expectationFailure ("expected a decode error, got " <> show job)

    describe "PyPI identity at the queue boundary" $ do
        it "keeps a published project name with dots, dashes and underscores" $
            fmap jobPackage (decodeJob mirrorJobPackage mkRegistryUrl (jobBodyFor "pypi" "Zope.Interface_2-x"))
                `shouldBe` Right (mkPackageName PyPI Nothing "Zope.Interface_2-x")
        it "refuses PyPI namespaces and names outside the project grammar" $
            for_ ["scope/project", "a b", "bad!name", "-leading"] $ \raw ->
                decodeJob mirrorJobPackage mkRegistryUrl (jobBodyFor "pypi" raw) `shouldSatisfy` isLeft
        it "refuses whitespace namespaces instead of discarding them" $
            mirrorJobPackage PyPI (Just " ") "project" `shouldSatisfy` isLeft
        it "refuses an encoded namespaced job, because a PyPI name carries no namespace" $
            decodeJob mirrorJobPackage mkRegistryUrl (encodeJob namespacedPypiJob) `shouldSatisfy` isLeft

    describe "Cargo identity at the queue boundary" $ do
        it "keeps published case, separators and raw prerelease versions" $
            decodeJob mirrorJobPackage mkRegistryUrl (encodeJob cargoJob) `shouldBe` Right cargoJob
        it "refuses Cargo namespaces and malformed native names" $
            for_ ["scope/crate", "1crate", "bad.name", "bad name"] $ \raw ->
                decodeJob mirrorJobPackage mkRegistryUrl (jobBodyFor "cargo" raw) `shouldSatisfy` isLeft
        it "refuses whitespace namespaces instead of discarding them" $
            mirrorJobPackage Cargo (Just " ") "crate" `shouldSatisfy` isLeft

    describe "RubyGems identity at the queue boundary" $ do
        it "keeps a published name with dots, dashes and underscores" $
            fmap jobPackage (decodeJob mirrorJobPackage mkRegistryUrl (jobBodyFor "rubygems" "Published.Name_1-x"))
                `shouldBe` Right (mkPackageName RubyGems Nothing "Published.Name_1-x")
        it "refuses RubyGems namespaces and malformed native names" $
            for_ ["scope/gem", "a b", "bad!name", "caf\233"] $ \raw ->
                decodeJob mirrorJobPackage mkRegistryUrl (jobBodyFor "rubygems" raw) `shouldSatisfy` isLeft
        it "refuses whitespace namespaces instead of discarding them" $
            mirrorJobPackage RubyGems (Just " ") "gem" `shouldSatisfy` isLeft

    describe "defaultSqsConfig" $
        it "carries the queue URL and region through, and ships every other knob defaulted" $ do
            -- The floor an unconfigured backend runs on. A configured deployment overrides
            -- the receive count with the operator's ECLUSE_QUEUE__MAX_RECEIVE_COUNT.
            let cfg = defaultSqsConfig "https://sqs.example/q" "us-east-1"
            sqsQueueUrl cfg `shouldBe` "https://sqs.example/q"
            sqsRegion cfg `shouldBe` "us-east-1"
            sqsEndpoint cfg `shouldBe` Nothing
            sqsBatchSize cfg `shouldBe` 10
            sqsWaitSeconds cfg `shouldBe` 20
            sqsVisibilityTimeout cfg `shouldBe` Seconds 30
            sqsMaxReceiveCount cfg `shouldBe` defaultDeliveryBudget

    describe "deadLetterTerminusOf -- reading the queue's redrive policy" $
        for_ redrivePolicies $ \(label, policy, expected) ->
            it (toString label) $
                deadLetterTerminusOf policy `shouldBe` expected

    describe "liftReceivedMessages -- delivering a batch and logging poison drops" $ do
        it "delivers the well-formed sibling and drops each poison message in the batch" $ do
            logEnv <- newTestLogEnv
            delivered <- liftReceivedMessages logEnv mkRegistryUrl testLease poisonBatch
            -- Only the well-formed message is delivered. The three poison ones are dropped and
            -- left un-acked for redelivery or dead-lettering.
            map msgJob delivered `shouldBe` [npmJob]

        it "logs each drop at Debug with its reason and message id, never the body" $ do
            logEnv <- jsonLogEnv
            logged <- captureStdout $ do
                _ <- liftReceivedMessages logEnv mkRegistryUrl testLease poisonBatch
                void (closeScribes logEnv)
            -- One Debug drop line per poison message, tagged with this module.
            T.count "\"sev\":\"Debug\"" logged `shouldBe` 3
            logged `shouldSatisfy` T.isInfixOf "\"module\":\"Ecluse.Runtime.Queue.Sqs\""
            logged `shouldSatisfy` T.isInfixOf "missing body"
            logged `shouldSatisfy` T.isInfixOf "missing receipt"
            logged `shouldSatisfy` T.isInfixOf "undecodable body"
            logged `shouldSatisfy` T.isInfixOf "\"messageId\":\"m-no-body\""
            logged `shouldSatisfy` T.isInfixOf "\"messageId\":\"m-no-receipt\""
            logged `shouldSatisfy` T.isInfixOf "\"messageId\":\"m-bad-body\""
            -- The untrusted body of the undecodable message never reaches the log.
            logged `shouldNotSatisfy` T.isInfixOf "not-a-valid-body"

        it "carries the ApproximateReceiveCount through as the delivery count" $ do
            logEnv <- newTestLogEnv
            delivered <- liftReceivedMessages logEnv mkRegistryUrl testLease (map deliveredWithCount [Just "1", Just "3", Just "17"])
            map msgReceiveCount delivered `shouldBe` [1, 3, 17]

        it "carries the poll's lease on every delivered message, so the worker can renew it" $ do
            -- Without it the worker has no deadline to renew against, and every job races the
            -- visibility window it was received under.
            logEnv <- newTestLogEnv
            delivered <- liftReceivedMessages logEnv mkRegistryUrl testLease (map deliveredWithCount [Just "1", Just "2"])
            map msgLease delivered `shouldBe` [Just testLease, Just testLease]

        it "reads a missing or unusable count as a first delivery" $ do
            -- Only evidence may put a message past its budget. SQS omits the attribute unless a
            -- request asks for it, and an unusable value says nothing, so neither retires a job.
            logEnv <- newTestLogEnv
            delivered <- liftReceivedMessages logEnv mkRegistryUrl testLease (map deliveredWithCount [Nothing, Just "", Just "not-a-number", Just "0", Just "-4"])
            map msgReceiveCount delivered `shouldBe` [1, 1, 1, 1, 1]

    describe "the lease line, through the handle's renewal" $
        it "renders a signature refusal by its code, status and request id, never the canonical request or a response header" $
            testWithApplication (pure signatureRefusal) $ \port -> do
                env <- loopbackAwsEnv port
                logEnv <- newTestLogEnv
                queue <- sqsQueueOver logEnv mkRegistryUrl env (defaultSqsConfig "http://127.0.0.1/000000000000/mirror" "us-east-1")
                renewal <- loRenew (queueLeaseOps queue) (mkReceiptHandle "receipt") (Seconds 30)
                case renewal of
                    Left fault -> do
                        tfDetail fault `shouldSatisfy` T.isSuffixOf ": HTTP 403 SignatureDoesNotMatch (request req-1)"
                        for_ ["Canonical", "token-secret", decodeUtf8 (snd plantedHeader)] $ \secret -> tfDetail fault `shouldNotSatisfy` T.isInfixOf secret
                    Right () -> expectationFailure "the refused renewal reported success"

-- An SQS signature refusal whose message quotes the canonical request, beside a planted response header.
signatureRefusal :: Application
signatureRefusal _req respond =
    respond (responseLBS status403 [(hContentType, "text/xml"), plantedHeader] (encodeUtf8 refusalDocument))
  where
    refusalDocument =
        "<ErrorResponse><Error><Type>Sender</Type><Code>SignatureDoesNotMatch</Code><Message>"
            <> canonicalRequestMessage
            <> "</Message></Error><RequestId>req-1</RequestId></ErrorResponse>"

-- Each ecosystem's job survives the shared wire mapping.
roundTripJobs :: [(Text, MirrorJob)]
roundTripJobs =
    [ ("round-trips an unscoped npm job", npmJob)
    , ("round-trips a scoped npm job (namespace and bare name both recovered)", scopedJob)
    , ("round-trips a PyPI job (ecosystem carried through)", pypiJob)
    , ("round-trips a Cargo job with its native package and raw version", cargoJob)
    ]

-- An unreadable policy still reports an attached terminus.
redrivePolicies :: [(Text, Maybe Text, DeadLetterTerminus)]
redrivePolicies =
    [ ("reports no terminus when the queue carries no redrive policy", Nothing, TerminusAbsent)
    , ("reports no terminus for a blank policy value", Just "   ", TerminusAbsent)
    , ("reads the capture count from a policy that states it as a string", policyWith "\"10\"", TerminusAttached (Just (DeliveryBudget 10)))
    , ("reads the capture count from a policy that states it as a number", policyWith "4", TerminusAttached (Just (DeliveryBudget 4)))
    , ("refuses a hex capture count rather than read a number nobody wrote", policyWith "\"0x10\"", TerminusAttached Nothing)
    , ("refuses a padded capture count rather than read a number nobody wrote", policyWith "\" 10\"", TerminusAttached Nothing)
    , ("still reports a terminus when the policy states no count", Just ("{" <> targetArn <> "}"), TerminusAttached Nothing)
    , ("still reports a terminus when the policy is not JSON at all", Just "not json at all", TerminusAttached Nothing)
    ]

-- A redrive policy naming a dead-letter queue and stating the capture count verbatim.
policyWith :: Text -> Maybe Text
policyWith count = Just ("{" <> targetArn <> ",\"maxReceiveCount\":" <> count <> "}")

targetArn :: Text
targetArn = "\"deadLetterTargetArn\":\"arn:aws:sqs:us-east-1:123456789012:dlq\""

-- SQS limits each receipt to twelve hours.
testLease :: ReceiptLease
testLease = receiptLease (MonoTime 1000) (Seconds 30) (Seconds 43_200)

-- Keep every field except the package name valid.
jobBodyFor :: Text -> Text -> Text
jobBodyFor ecosystem wireName =
    "{\"ecosystem\":"
        <> quoted ecosystem
        <> ",\"namespace\":"
        <> namespaceField
        <> ",\"name\":"
        <> quoted bare
        <> ",\"version\":\"1.0.0\""
        <> ",\"artifactUrl\":\"https://registry.npmjs.org/x/-/x-1.0.0.tgz\""
        <> ",\"filename\":\"x-1.0.0.tgz\"}"
  where
    (namespaceField, bare) = case T.breakOn "/" wireName of
        (namespacePart, rest)
            | Just basePart <- T.stripPrefix "/" rest ->
                (quoted (fromMaybe namespacePart (T.stripPrefix "@" namespacePart)), basePart)
        _ -> ("null", wireName)
    quoted t = "\"" <> t <> "\""

-- Distinct message IDs identify each poison drop in the log.
poisonBatch :: [ReceivedMessage]
poisonBatch =
    [ ReceivedMessage{rmBody = Just (encodeJob npmJob), rmReceipt = Just "receipt-good", rmMessageId = Just "m-good", rmReceiveCount = Nothing}
    , ReceivedMessage{rmBody = Nothing, rmReceipt = Just "receipt-1", rmMessageId = Just "m-no-body", rmReceiveCount = Nothing}
    , ReceivedMessage{rmBody = Just (encodeJob scopedJob), rmReceipt = Nothing, rmMessageId = Just "m-no-receipt", rmReceiveCount = Nothing}
    , ReceivedMessage{rmBody = Just "not-a-valid-body", rmReceipt = Just "receipt-3", rmMessageId = Just "m-bad-body", rmReceiveCount = Nothing}
    ]

-- A well-formed received message carrying the given raw @ApproximateReceiveCount@,
-- so a test drives the delivery-count lift without the AWS types.
deliveredWithCount :: Maybe Text -> ReceivedMessage
deliveredWithCount raw =
    ReceivedMessage
        { rmBody = Just (encodeJob npmJob)
        , rmReceipt = Just "receipt-good"
        , rmMessageId = Just "m-good"
        , rmReceiveCount = raw
        }
