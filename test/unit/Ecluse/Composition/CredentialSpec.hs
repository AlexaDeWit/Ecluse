-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

module Ecluse.Composition.CredentialSpec (spec) where

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Test.Hspec

import Ecluse.Composition.BootError (BootError (CodeArtifactMintFailed), refuseOnThrow, renderBootError)
import Ecluse.Composition.Credential (
    CredentialTarget (..),
    codeArtifactIdentityGroups,
    codeArtifactMintFailure,
    initTargetCredentialProviders,
    initializedEcosystems,
    lookupProvider,
    lookupTargetProvider,
    mirrorBackends,
    providerLabel,
 )
import Ecluse.Composition.Support (
    codeArtifactEnvVars,
    expectConfig,
    expectProviders,
    staticEnvVars,
 )
import Ecluse.Config (Config (configMounts), StoreBackend (BackendRegistry), StoreTag (TagCodeArtifact, TagRegistry, TagVerdaccio), sbTag)
import Ecluse.Core.Credential (authSecret, currentToken, mkSecret, unSecret)
import Ecluse.Core.Credential.Refresh (noCredentialReporters)
import Ecluse.Core.Ecosystem (Ecosystem (..))
import Ecluse.Core.Fault (TransportCause (TransportUnreachable), renderTransportCause)
import Ecluse.Core.Telemetry.Metrics (Label (LProvider), renderLabel)
import Ecluse.Runtime.Credential.CodeArtifact (CodeArtifactConfig (..))
import Ecluse.Runtime.Test.CodeArtifact (refusedMint)
import Ecluse.Test.Env (withUnreachableAws)
import Ecluse.Test.Stub (closedAuthority, requestSecrets)

spec :: Spec
spec = do
    credentialProvidersSpec
    providerLabelSpec
    identityGroupsSpec
    mintFailureSpec

credentialProvidersSpec :: Spec
credentialProvidersSpec = describe "initCredentialProviders" $ do
    it "yields the configured static token through the initialized provider" $ do
        config <- expectConfig staticEnvVars Nothing
        providers <- expectProviders config
        initializedEcosystems providers `shouldBe` fromList [Npm]
        case lookupProvider Npm providers of
            Nothing -> expectationFailure "expected an initialized static provider"
            Just provider -> do
                tok <- currentToken provider
                unSecret (authSecret tok) `shouldBe` "mirror-write-token"

    it "keeps the mirror and private target credentials distinct within one ecosystem" $ do
        result <-
            initTargetCredentialProviders
                (const pass)
                (const (const noCredentialReporters))
                [ ((Npm, MirrorCredential), BackendRegistry (mkSecret "mirror-fixture"))
                , ((Npm, PrivateCacheCredential), BackendRegistry (mkSecret "cache-fixture"))
                ]
        case result of
            Left errors -> expectationFailure (show errors)
            Right providers -> for_ [(MirrorCredential, "mirror-fixture"), (PrivateCacheCredential, "cache-fixture")] $ \(target, expected) ->
                case lookupTargetProvider target Npm providers of
                    Nothing -> expectationFailure "expected the target's provider"
                    Just provider -> (unSecret . authSecret <$> currentToken provider) `shouldReturn` expected

mintFailureSpec :: Spec
mintFailureSpec = describe "CodeArtifact mint failure attribution" $ do
    for_ [(MirrorCredential, "MIRROR_TARGET"), (PrivateCacheCredential, "PRIVATE_UPSTREAM")] $ \(target, key) ->
        it ("names the configured " <> show target <> " when its mint fails") $ do
            let targetKey = "ECLUSE_MOUNTS__NPM__" <> key
                failure = codeArtifactMintFailure ((Npm, target) :| []) "AccessDenied"
            failure `shouldBe` CodeArtifactMintFailed (targetKey :| []) "AccessDenied"
            renderBootError failure `shouldSatisfy` T.isPrefixOf ("credential provider codeartifact for " <> targetKey <> " failed")
            renderBootError failure `shouldNotSatisfy` T.isInfixOf "mirror-target credential"

    it "names every private and mirror consumer of a failed shared mint" $ do
        let shared = caConfig "shared-domain" Nothing
            consumers = [(Npm, MirrorCredential), (Npm, PrivateCacheCredential), (PyPI, PrivateCacheCredential)]
            groups = codeArtifactIdentityGroups [(key, TagCodeArtifact, shared) | key <- consumers]
        case groups of
            [(_, (_, targets))] -> do
                let rendered = renderBootError (codeArtifactMintFailure targets "AccessDenied")
                for_ ["ECLUSE_MOUNTS__NPM__MIRROR_TARGET", "ECLUSE_MOUNTS__NPM__PRIVATE_UPSTREAM", "ECLUSE_MOUNTS__PYPI__PRIVATE_UPSTREAM", "AccessDenied"] $ \expected ->
                    rendered `shouldSatisfy` T.isInfixOf expected
                rendered `shouldNotSatisfy` T.isInfixOf "mirror-target credential"
            _ -> expectationFailure "expected one shared mint group"

    for_ [Npm, PyPI] $ \eco ->
        it ("refuses a mint for " <> show eco <> " by its cause at the dialled host:port, never the signed request") $ do
            refused <- refuseOnThrow (codeArtifactMintFailure ((eco, MirrorCredential) :| [])) refusedMint
            case refused of
                Left [failure] -> do
                    renderBootError failure `shouldSatisfy` T.isInfixOf ("at boot: AWS request failed at " <> closedAuthority <> ": ConnectionFailure")
                    renderBootError failure `shouldSatisfy` T.isInfixOf ("(" <> renderTransportCause TransportUnreachable <> ")")
                    for_ requestSecrets $ \secret -> renderBootError failure `shouldNotSatisfy` T.isInfixOf secret
                _ -> expectationFailure "expected the one mint refusal"

    it "refuses once, naming every mount on the shared identity, when AWS cannot be reached for the first mint" $ withUnreachableAws $ do
        config <- expectConfig codeArtifactEnvVars Nothing
        let backends = [((eco, MirrorCredential), backend) | (_, backend) <- mirrorBackends (Map.elems (configMounts config)), eco <- [Npm, PyPI]]
        initTargetCredentialProviders (const pass) (const (const noCredentialReporters)) backends >>= \case
            Left [refusal@(CodeArtifactMintFailed _ reason)] -> do
                for_ ["ECLUSE_MOUNTS__NPM__MIRROR_TARGET", "ECLUSE_MOUNTS__PYPI__MIRROR_TARGET"] $ \mount -> renderBootError refusal `shouldSatisfy` T.isInfixOf mount
                reason `shouldSatisfy` T.isInfixOf (renderTransportCause TransportUnreachable)
            Left errors -> expectationFailure ("expected one shared refusal, got: " <> show errors)
            Right _ -> expectationFailure "expected the unreachable mint to refuse the boot"

-- The label every credential signal carries derives from the mount's own tag, so a second minting store cannot report under the first one's name.
providerLabelSpec :: Spec
providerLabelSpec = describe "providerLabel (the label a store's credential records under)" $ do
    it "spells every store tag as the configuration spells it" $
        map (renderLabel . LProvider . providerLabel) [TagRegistry, TagCodeArtifact, TagVerdaccio]
            `shouldBe` [("provider", "registry"), ("provider", "codeArtifact"), ("provider", "verdaccio")]

    it "labels two mounts declaring different stores under their own tags" $ do
        config <- expectConfig twoStoreEnvVars Nothing
        sortOn fst (map labelledBackend (mirrorBackends (Map.elems (configMounts config))))
            `shouldBe` [(Npm, "registry"), (PyPI, "verdaccio")]
  where
    labelledBackend (eco, backend) = (eco, snd (renderLabel (LProvider (providerLabel (sbTag backend)))))

-- CodeArtifact mints per domain, so coinciding identities share a group, and a differing domain or duration keeps its own.
identityGroupsSpec :: Spec
identityGroupsSpec = describe "codeArtifactIdentityGroups (per-domain provider sharing)" $ do
    it "groups ecosystems whose resolved CodeArtifact identities coincide" $ do
        let shared = caConfig "shared-domain" Nothing
        map (fmap (second sortNE)) (codeArtifactIdentityGroups [(Npm, TagCodeArtifact, shared), (PyPI, TagCodeArtifact, shared)])
            `shouldBe` [(shared, (TagCodeArtifact, Npm :| [PyPI]))]

    it "shares a domain across target roles but keeps another cache domain distinct" $ do
        let shared = caConfig "shared-domain" Nothing
            other = caConfig "cache-domain" Nothing
            plans = [((Npm, MirrorCredential), TagCodeArtifact, shared), ((Npm, PrivateCacheCredential), TagCodeArtifact, shared)]
        length (codeArtifactIdentityGroups plans) `shouldBe` 1
        length (codeArtifactIdentityGroups (plans <> [((PyPI, PrivateCacheCredential), TagCodeArtifact, other)])) `shouldBe` 2

    it "keeps distinct domains on distinct providers" $ do
        let a = caConfig "domain-a" Nothing
            b = caConfig "domain-b" Nothing
        sortOn fst (map (fmap (second sortNE)) (codeArtifactIdentityGroups [(Npm, TagCodeArtifact, a), (PyPI, TagCodeArtifact, b)]))
            `shouldBe` sortOn fst [(a, (TagCodeArtifact, Npm :| [])), (b, (TagCodeArtifact, PyPI :| []))]

    it "keeps a differing requested token duration on its own provider" $ do
        -- Same domain, different requested credential: the duration is a mint
        -- parameter, so the identities do not coincide.
        let short = caConfig "shared-domain" (Just 900)
            long = caConfig "shared-domain" (Just 3600)
        length (codeArtifactIdentityGroups [(Npm, TagCodeArtifact, short), (PyPI, TagCodeArtifact, long)]) `shouldBe` 2

-- 'staticEnvVars' with a pypi mount mirroring to Verdaccio, so one load carries mounts under two tags.
twoStoreEnvVars :: [(String, String)]
twoStoreEnvVars =
    [ ("ECLUSE_MOUNTS__PYPI__PRIVATE_UPSTREAM__REGISTRY__URL", "https://pypi-private.example.test")
    , ("ECLUSE_MOUNTS__PYPI__MIRROR_TARGET__VERDACCIO__URL", "https://pypi-mirror.example.test")
    , ("ECLUSE_MOUNTS__PYPI__MIRROR_TARGET__VERDACCIO__UPLOAD_URL", "https://pypi-mirror.example.test/legacy/")
    , ("ECLUSE_MOUNTS__PYPI__MIRROR_TARGET__VERDACCIO__TOKEN", "pypi-write-token")
    ]
        <> staticEnvVars

sortNE :: NonEmpty Ecosystem -> NonEmpty Ecosystem
sortNE = NE.sort

caConfig :: Text -> Maybe Natural -> CodeArtifactConfig
caConfig domain duration =
    CodeArtifactConfig
        { caRegion = "us-east-1"
        , caDomain = domain
        , caDomainOwner = Just "111122223333"
        , caDurationSeconds = duration
        }
