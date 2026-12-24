-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Écluse's proxy and mirror worker against a CodeArtifact modelled from AWS's documentation.

Nobody has run these against the real service. "Ecluse.Test.CodeArtifact.Behaviour" gives the source of each
modelled answer, and every answer AWS leaves open is run each way it plausibly goes.
-}
module Ecluse.CodeArtifactModelIntegrationSpec (spec) where

import Data.Aeson (Value (Array, Bool, Object, String), decode, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime (UTCTime), fromGregorian)
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.HTTP.Types (Status, hAuthorization, hCookie, methodGet, methodHead, status200, status401, status403, status404, status500, status502, status503)
import Network.Wai (Application, Request (requestHeaders))
import Network.Wai.Handler.Warp (testWithApplication)
import Network.Wai.Test (SResponse (simpleBody, simpleStatus), defaultRequest)
import Test.Hspec

import Ecluse.Composition (PublishTarget (..))
import Ecluse.Composition.Worker (workerPolicies)
import Ecluse.Config.Target (storePresentation)
import Ecluse.Config.Types (StoreTag (TagCodeArtifact))
import Ecluse.Core.Credential (AuthToken (AuthToken), mkSecret, staticProvider)
import Ecluse.Core.Ecosystem (Ecosystem (Cargo, Npm, PyPI, RubyGems), ecosystemName)
import Ecluse.Core.Queue (MirrorQueue (receive))
import Ecluse.Core.Rules (prepare)
import Ecluse.Core.Rules.Types (Rule (AllowByIdentity))
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Server.Context (PackumentDeps (..))
import Ecluse.Core.Server.Upstream (MirrorServePlan (MirrorOnAdmit), withPrivateFileStore)
import Ecluse.Runtime.Server (application, mkServerConfig)
import Ecluse.Server.Pipeline.TestSupport (getPathWith, newTestEnvWithQueue, requestAt)
import Ecluse.Service (mountBindingFor, runWorker)
import Ecluse.Test.CodeArtifact
import Ecluse.Test.CodeArtifact.Behaviour
import Ecluse.Test.CodeArtifact.Format (StoredFile (..))
import Ecluse.Test.Contract.Catalogue (caseLabel)
import Ecluse.Test.Contract.PackageStore (PackageStoreArtifact (..), PackageStoreRelease (..))
import Ecluse.Test.Contract.PackageStore.Cargo.Fixtures qualified as CargoStore
import Ecluse.Test.Contract.PackageStore.PyPI.Fixtures qualified as PyPIStore
import Ecluse.Test.Deadline (withSweeper)
import Ecluse.Test.Package (hexSha256Of, sriSha512Of)
import Ecluse.Test.Poll (runUntil)
import Ecluse.Test.Queue (newTestMemoryQueue)
import Ecluse.Test.Registry.Cargo.Fixtures (CargoCrate (..), CargoRelease (releaseCrate), cargoIndexRecord, cargoShard)
import Ecluse.Test.Registry.Cargo.Fixtures qualified as Cargo
import Ecluse.Test.Registry.RubyGems.Fixtures (RubyRelease (..), loadRubyReleasesFrom)
import Ecluse.Test.Rules (atDefaultPrecedence, inertRuleDeps)
import Ecluse.Test.Server.Mount (requiredAdapter, serveDepsFor)
import Ecluse.Test.Wai (localhost)

spec :: Spec
spec = describe "a CodeArtifact modelled from its documentation" $ do
    for_ ecosystems $ \eco -> do
        let named = ecosystemName eco
            identified group' variant = caseLabel ("integration/codeartifact-model/" <> group' <> "/" <> ecosystemName eco <> maybe "" ("/" <>) variant)

        for_ (deliveries eco) $ \(variant, behaviour) ->
            it (identified "whole" (Just variant) ("installs a fully mirrored " <> named <> " package with the public registry off, sending the bucket no login")) $
                withModel eco behaviour $ \model -> do
                    let files = fxFiles (mdFixture model)
                    online <- mdProxy model
                    install model online `shouldReturn` allOf files
                    mdWork model
                    map sfName <$> heldFiles (mdService model) mirrorRepository >>= (`shouldMatchList` map sfName files)
                    writeIORef (mdPublicUp model) False
                    offline <- mdProxy model
                    install model offline `shouldReturn` allOf files
                    -- Uv asks for a wheel's size with HEAD before it reads the part it needs.
                    for_ files $ \file -> do
                        headed <- requestAt methodHead (filePath eco file) (withLogin eco) offline
                        (simpleStatus headed, simpleBody headed) `shouldBe` (status200, "")
                    requests <- storeRequests (mdService model)
                    null requests `shouldBe` (bDelivery behaviour == DeliveredDirectly)
                    map srMethod requests `shouldSatisfy` all (== methodGet)
                    [name | request <- requests, (name, _) <- srHeaders request, name `elem` [hAuthorization, hCookie]] `shouldBe` []

        for_ (openQuestions eco) $ \(variant, behaviour) ->
            it (identified "unsettled" (Just variant) ("mirrors and installs a " <> named <> " package when the service answers another way its documentation allows")) $
                withModel eco behaviour $ \model -> do
                    let files = fxFiles (mdFixture model)
                    online <- mdProxy model
                    install model online `shouldReturn` allOf files
                    mdWork model
                    again <- mdProxy model
                    install model again `shouldReturn` allOf files
                    mdWork model
                    writeIORef (mdPublicUp model) False
                    offline <- mdProxy model
                    install model offline `shouldReturn` allOf files

        it (identified "half" Nothing ("lists what a half-mirrored " <> named <> " package holds while the public registry is off, and never calls the rest absent")) $
            withModel eco (documentedBehaviour eco) $ \model -> do
                let files = fxFiles (mdFixture model)
                    held = take 1 files
                seedMirror (mdService model) held
                writeIORef (mdPublicUp model) False
                offline <- mdProxy model
                install model offline `shouldReturn` allOf held
                for_ (drop 1 files) $ \file -> do
                    missing <- getPathWith [clientLogin eco] (filePath eco file) offline
                    simpleStatus missing `shouldSatisfy` (`elem` [status502, status503])
                writeIORef (mdPublicUp model) True
                online <- mdProxy model
                install model online `shouldReturn` allOf files
                mdWork model
                map sfName <$> heldFiles (mdService model) mirrorRepository >>= (`shouldMatchList` map sfName files)

        for_ [("401", status401), ("403", status403)] $ \(answer, refusal) ->
            it (identified "expired-login" (Just answer) ("refuses a " <> named <> " client whose login expired, and never reads the public registry in its place")) $
                withModel eco (documentedBehaviour eco){bExpiredLogin = refusal} $ \model -> do
                    let files = fxFiles (mdFixture model)
                        -- Cargo alone asks its user to log in again on a 401, so it alone is passed one.
                        passedOn = if eco == Cargo then refusal else status403
                    seedMirror (mdService model) files
                    expireLogins (mdService model)
                    app <- mdProxy model
                    install model app `shouldReturn` Left passedOn
                    for_ files $ \file -> simpleStatus <$> getPathWith [clientLogin eco] (filePath eco file) app `shouldReturn` passedOn

        for_ [("refused", status403, status502), ("absent", status404, status502), ("failing", status500, status503), ("throttled", status503, status503)] $ \(failure, answer, expected) ->
            it (identified "bucket" (Just failure) ("fails a " <> named <> " download the bucket answers badly, and recovers with the bucket")) $
                withModel eco (documentedBehaviour eco){bDelivery = DeliveredFromBucket} $ \model -> do
                    let files = fxFiles (mdFixture model)
                    seedMirror (mdService model) files
                    failStore (mdService model) (Just answer)
                    app <- mdProxy model
                    for_ files $ \file -> simpleStatus <$> getPathWith [clientLogin eco] (filePath eco file) app `shouldReturn` expected
                    failStore (mdService model) Nothing
                    install model app `shouldReturn` allOf files

        it (identified "archived" Nothing ("fails the download of an archived " <> named <> " version, and never serves the public copy in its place")) $
            withModel eco (documentedBehaviour eco) $ \model -> do
                let files = fxFiles (mdFixture model)
                    archived = take 1 files
                seedMirror (mdService model) files
                for_ archived $ \file -> setVersionStatus (mdService model) (sfPackage file) (sfVersion file) Archived
                app <- mdProxy model
                for_ archived $ \file -> simpleStatus <$> getPathWith [clientLogin eco] (filePath eco file) app `shouldReturn` status502

        -- npm's file address needs no listing. The other formats find a file through its row, which an administrator has hidden.
        it (identified "unlisted" Nothing ("never calls an unlisted " <> named <> " version a lock file names absent, with the public registry off")) $
            withModel eco (documentedBehaviour eco) $ \model -> do
                let files = fxFiles (mdFixture model)
                    unlisted = take 1 files
                seedMirror (mdService model) files
                for_ unlisted $ \file -> setVersionStatus (mdService model) (sfPackage file) (sfVersion file) Unlisted
                writeIORef (mdPublicUp model) False
                app <- mdProxy model
                for_ unlisted $ \file -> simpleStatus <$> getPathWith [clientLogin eco] (filePath eco file) app `shouldReturn` (if eco == Npm then status200 else status503)

    it (caseLabel "integration/codeartifact-model/companion" "reads a private file's metadata companion from the bucket, sending it no login, with the public registry off") $
        withModel PyPI (documentedBehaviour PyPI){bDelivery = DeliveredFromBucket, bCompanions = True} $ \model -> do
            let files = fxFiles (mdFixture model)
            seedMirror (mdService model) files
            writeIORef (mdPublicUp model) False
            app <- mdProxy model
            for_ files $ \file -> do
                companion <- getPathWith [clientLogin PyPI] (filePath PyPI file <> ".metadata") app
                (simpleStatus companion, simpleBody companion) `shouldBe` (status200, toLazy (companionBytes file))
            requests <- storeRequests (mdService model)
            (length requests, [name | request <- requests, (name, _) <- srHeaders request, name `elem` [hAuthorization, hCookie]]) `shouldBe` (length files, [])
            failStore (mdService model) (Just status404)
            for_ files $ \file -> simpleStatus <$> getPathWith [clientLogin PyPI] (filePath PyPI file <> ".metadata") app `shouldReturn` status502

    -- "The retained package version is not affected by [...] adding a new asset to it" (UG/repo-upstream-behavior.html).
    for_ [(PyPI, "download", RetainedOnDownload), (PyPI, "listing", RetainedOnListing), (RubyGems, "download", RetainedOnDownload), (RubyGems, "listing", RetainedOnListing)] $ \(eco, name, retained) ->
        it (caseLabel ("integration/codeartifact-model/retained/" <> ecosystemName eco <> "/" <> name) "serves a release the read repository froze part way through its copy: whole with the public registry up, and what was frozen with it off") $
            withModel eco (documentedBehaviour eco){bRetainedOn = retained} $ \model -> do
                let files = fxFiles (mdFixture model)
                    early = take 1 files
                seedMirror (mdService model) early
                during <- mdProxy model
                install model during `shouldReturn` allOf files
                mdWork model
                map sfName <$> heldFiles (mdService model) mirrorRepository >>= (`shouldMatchList` map sfName files)
                heldFiles (mdService model) readRepository `shouldReturn` early
                afterwards <- mdProxy model
                install model afterwards `shouldReturn` allOf files
                writeIORef (mdPublicUp model) False
                offline <- mdProxy model
                install model offline `shouldReturn` allOf early
                -- An operator deletes the frozen copy, and the read repository finds the whole one upstream.
                for_ early $ \file -> dropFromReadRepository (mdService model) (sfPackage file) (sfVersion file)
                recovered <- mdProxy model
                install model recovered `shouldReturn` allOf files

    it (caseLabel "integration/codeartifact-model/platform-gems-refused" "keeps the platform a gem's version already holds when the repository takes no other, and serves the rest while the public registry is up") $
        withModel RubyGems (documentedBehaviour RubyGems){bPlatformGems = FirstPlatformOnly} $ \model -> do
            let files = fxFiles (mdFixture model)
            online <- mdProxy model
            install model online `shouldReturn` allOf files
            mdWork model
            held <- heldFiles (mdService model) mirrorRepository
            length held `shouldBe` 1
            again <- mdProxy model
            install model again `shouldReturn` allOf files
            mdWork model
            heldFiles (mdService model) mirrorRepository `shouldReturn` held
            writeIORef (mdPublicUp model) False
            offline <- mdProxy model
            install model offline `shouldReturn` allOf held

    -- No row can be checked, so the private registry offers nothing. A gem only the public registry vouches for still installs.
    it (caseLabel "integration/codeartifact-model/gem-checksums-missing" "reads nothing from a private index without checksums, installing from the public registry while it is up and refusing while it is off") $
        withModel RubyGems (documentedBehaviour RubyGems){bGemChecksums = False} $ \model -> do
            seedMirror (mdService model) (fxFiles (mdFixture model))
            for_ [(True, allOf (fxFiles (mdFixture model))), (False, Left status503)] $ \(up, expected) -> do
                writeIORef (mdPublicUp model) up
                app <- mdProxy model
                install model app `shouldReturn` expected

    it (caseLabel "integration/codeartifact-model/yanked-crate" "installs a mirrored crate its author yanked, with the public registry up and off") $
        withModel Cargo (documentedBehaviour Cargo) $ \model -> do
            let files = fxFiles (mdFixture model)
            online <- mdProxy model
            install model online `shouldReturn` allOf files
            mdWork model
            modifyIORef' (mdPublicFiles model) (map yanked)
            for_ [(True, True), (False, False)] $ \(up, marked) -> do
                writeIORef (mdPublicUp model) up
                app <- mdProxy model
                install model app `shouldReturn` allOf files
                index <- getPathWith [clientLogin Cargo] (listingPath Cargo (fxPackage (mdFixture model))) app
                T.count "\"yanked\":true" (decodeUtf8 (simpleBody index)) `shouldBe` (if marked then length files else 0)
  where
    yanked file = case sfRow file of
        Object row -> file{sfRow = Object (KeyMap.insert "yanked" (Bool True) row)}
        _ -> file

ecosystems :: [Ecosystem]
ecosystems = [Npm, PyPI, Cargo, RubyGems]

-- Both places a file can come from.
deliveries :: Ecosystem -> [(Text, Behaviour)]
deliveries eco =
    [ ("direct", (documentedBehaviour eco){bDelivery = DeliveredDirectly})
    , ("bucket", (documentedBehaviour eco){bDelivery = DeliveredFromBucket})
    ]

-- One change from the documented answers at a time, then every change at once.
openQuestions :: Ecosystem -> [(Text, Behaviour)]
openQuestions eco = [(name, change (documentedBehaviour eco)) | (name, change) <- changes] <> [("together", foldl' (\behaviour (_, change) -> change behaviour) (documentedBehaviour eco) changes)]
  where
    changes =
        [ ("listing-lags", \behaviour -> behaviour{bListingLags = True})
        , ("absent-is-empty", \behaviour -> behaviour{bAbsentIsEmpty = True})
        ]
            <> case eco of
                Npm -> []
                PyPI ->
                    [ ("sha512-only", \behaviour -> behaviour{bPyPIDigest = DigestSha512Only})
                    , ("requires-python-lost", \behaviour -> behaviour{bRequiresPython = False})
                    , ("companions", \behaviour -> behaviour{bCompanions = True})
                    , ("absolute-urls", \behaviour -> behaviour{bRelativeUrls = False})
                    ]
                Cargo -> [("whole-rows", \behaviour -> behaviour{bWholeCargoRows = True})]
                RubyGems -> [("compact-specs", \behaviour -> behaviour{bCompactSpecs = True})]

-- A published package, its files in public listing order, and its gems' compact specifications.
data Fixture = Fixture
    { fxPackage :: Text
    , fxFiles :: [StoredFile]
    , fxCompactSpecs :: Map Text ByteString
    }

fixtureFor :: Ecosystem -> IO Fixture
fixtureFor = \case
    Npm -> pure (Fixture "demo" [StoredFile "demo" version ("demo-" <> version <> ".tgz") ("tarball of " <> encodeUtf8 version) (object ["name" .= ("demo" :: Text), "version" .= version]) | version <- ["1.0.0", "2.0.0"]] Map.empty)
    PyPI -> pure (Fixture "contract-package" (map pypiFile (toList (psrArtifacts release))) Map.empty)
    Cargo -> pure (Fixture CargoStore.packageText (map crateFile [CargoStore.primaryNative, CargoStore.siblingNative]) Map.empty)
    RubyGems -> do
        gems <- filter ((== "ecluse-fixture-platform") . releaseName) <$> loadRubyReleasesFrom "test/fixtures/rubygems"
        pure (Fixture "ecluse-fixture-platform" (map gemFile gems) (Map.fromList [(releaseFilename gem, releaseCompact gem) | gem <- gems]))
  where
    release = PyPIStore.primaryRelease
    pypiFile artifact =
        StoredFile "contract-package" (psrVersion release) (psaFilename artifact) (psaBytes artifact) $
            object ["requires-python" .= Map.findWithDefault "" (psaFilename artifact) (psrMetadata release), "yanked" .= False]
    crateFile crate =
        let named = releaseCrate crate
         in StoredFile (crateName named) (crateVersion named) (crateName named <> "-" <> crateVersion named <> ".crate") (Cargo.releaseArchive crate) (cargoIndexRecord crate)
    gemFile gem = StoredFile (releaseName gem) (releaseVersion gem) (releaseFilename gem) (releaseArchive gem) (String (releaseInfoRow gem))

-- The modelled service, the public registry beside it, and the proxies and workers started over both.
data Model = Model
    { mdEcosystem :: Ecosystem
    , mdFixture :: Fixture
    , mdService :: CodeArtifact
    , mdPublicUp :: IORef Bool
    , mdPublicFiles :: IORef [StoredFile]
    , mdProxy :: IO Application
    -- ^ A proxy that remembers no listing of an earlier one, over the queue they all share.
    , mdWork :: IO ()
    -- ^ Run the mirror worker until it has taken every queued job.
    }

withModel :: Ecosystem -> Behaviour -> (Model -> IO a) -> IO a
withModel eco behaviour action = do
    fixture <- fixtureFor eco
    adapter <- requiredAdapter eco
    rules <- prepare inertRuleDeps [atDefaultPrecedence (AllowByIdentity (fxPackage fixture))]
    up <- newIORef True
    published <- newIORef (fxFiles fixture)
    queue <- newTestMemoryQueue
    testWithApplication (pure (publicRegistry eco up published (fxCompactSpecs fixture))) $ \publicPort ->
        withCodeArtifact eco behaviour (fxFiles fixture) (fxCompactSpecs fixture) $ \service -> withSweeper $ \deadlines -> do
            manager <- newManager defaultManagerSettings
            let mirrorUrl = loopbackRegistryUrl (repositoryUrl service mirrorRepository)
                original = serveDepsFor adapter (Just (loopbackRegistryUrl (repositoryUrl service readRepository))) (loopbackRegistryUrl (localhost publicPort)) (MirrorOnAdmit mirrorUrl) rules (pure (UTCTime (fromGregorian 2026 10 11) 0))
                deps =
                    original
                        { pdMountBaseUrl = mountBase eco
                        , pdEgressUrl = Right . loopbackRegistryUrl
                        , pdUpstreams = withPrivateFileStore ["http://" <> caStoreHost service] (pdUpstreams original)
                        }
                bindings = maybeToList (mountBindingFor eco deps Nothing)
                target =
                    PublishTarget
                        { ptEcosystem = eco
                        , ptMirrorUrl = mirrorUrl
                        , ptUploadUrl = mirrorUrl
                        , ptPresentation = storePresentation TagCodeArtifact eco
                        , ptUsername = Nothing
                        , ptCredentials = staticProvider (AuthToken (mkSecret workerToken) Nothing)
                        }
                work = do
                    idle <- newIORef False
                    let observed = queue{receive = receive queue >>= \taken -> taken <$ when (either (const False) null taken) (writeIORef idle True)}
                    env <- newTestEnvWithQueue deadlines observed manager
                    runUntil 30_000_000 5_000 (runWorker (workerPolicies env bindings [target] 1_048_576) env) (readIORef idle)
            action (Model eco fixture service up published (application (mkServerConfig bindings) <$> newTestEnvWithQueue deadlines queue manager) work)

mountBase :: Ecosystem -> Text
mountBase eco = "http://ecluse.test/" <> ecosystemName eco

-- What a client gets: each file its listing names, and the status its download ended with. A served file is checked
-- against the digest the listing gave for it.
type Installed = Either Status (Map Text Status)

allOf :: [StoredFile] -> Installed
allOf files = Right (Map.fromList [(sfName file, status200) | file <- files])

install :: Model -> Application -> IO Installed
install model app = do
    listing <- fetch (listingPath (mdEcosystem model) (fxPackage (mdFixture model)))
    if simpleStatus listing /= status200
        then pure (Left (simpleStatus listing))
        else do
            listed <- maybe (fail ("unreadable listing: " <> show (simpleBody listing))) pure (listedFiles (mdEcosystem model) (toStrict (simpleBody listing)))
            Right . Map.fromList <$> forM listed download
  where
    fetch path = getPathWith [clientLogin (mdEcosystem model)] path app
    download listed = do
        response <- fetch (lfPath listed)
        when (simpleStatus response == status200) $ lfVerifies listed (toStrict (simpleBody response)) `shouldBe` True
        -- @gem install@ reads the specification before the gem.
        specification <- maybe (pure status200) (fmap simpleStatus . fetch) (lfSpecification listed)
        pure (lfName listed, if specification == status200 then simpleStatus response else specification)

withLogin :: Ecosystem -> Request
withLogin eco = defaultRequest{requestHeaders = [clientLogin eco]}

data ListedFile = ListedFile
    { lfName :: Text
    , lfPath :: ByteString
    , lfVerifies :: ByteString -> Bool
    , lfSpecification :: Maybe ByteString
    }

-- Clients read the listing's own addresses, which all have to lead back to the proxy.
listedFiles :: Ecosystem -> ByteString -> Maybe [ListedFile]
listedFiles eco bytes = case eco of
    Npm -> do
        versions <- objectAt "versions" =<< document
        forM (KeyMap.elems versions) $ \manifest -> do
            dist <- objectAt "dist" =<< fieldsOf manifest
            address <- textAt "tarball" dist
            integrity <- textAt "integrity" dist
            fileAt address ((== integrity) . sriSha512Of)
    PyPI -> do
        Array files <- KeyMap.lookup "files" =<< document
        forM (toList files) $ \file -> do
            fields <- fieldsOf file
            address <- textAt "url" fields
            hashes <- objectAt "hashes" fields
            let absolute = if "http" `T.isPrefixOf` address then address else mountBase PyPI <> "/simple/contract-package/" <> address
            fileAt absolute (\content -> and [digest == String (hexSha256Of content) | Just digest <- [KeyMap.lookup "sha256" hashes]])
    Cargo ->
        forM (filter (not . T.null) (T.lines (decodeUtf8 bytes))) $ \line -> do
            row <- decode (encodeUtf8 line)
            name <- textAt "name" row
            version <- textAt "vers" row
            checksum <- textAt "cksum" row
            fileAt (mountBase Cargo <> "/crates/" <> name <> "/" <> version <> "/" <> name <> "-" <> version <> ".crate") ((== checksum) . hexSha256Of)
    RubyGems ->
        forM (filter (not . T.null) (drop 1 (T.lines (decodeUtf8 bytes)))) $ \line -> do
            let (release, fields) = T.breakOn " " line
                stem = "ecluse-fixture-platform-" <> release
            checksum <- listToMaybe (mapMaybe (T.stripPrefix "checksum:") (T.splitOn "," (T.drop 1 (T.dropWhile (/= '|') fields))))
            file <- fileAt (mountBase RubyGems <> "/gems/" <> stem <> ".gem") ((== checksum) . hexSha256Of)
            pure file{lfSpecification = Just ("/rubygems/quick/Marshal.4.8/" <> encodeUtf8 stem <> ".gemspec.rz")}
  where
    document = decode (toLazy bytes)
    fileAt address verifies = do
        path <- T.stripPrefix "http://ecluse.test" address
        pure (ListedFile (snd (T.breakOnEnd "/" path)) (encodeUtf8 path) verifies Nothing)
    fieldsOf = \case
        Object fields -> Just fields
        _ -> Nothing
    objectAt key fields = fieldsOf =<< KeyMap.lookup key fields
    textAt :: Key.Key -> KeyMap.KeyMap Value -> Maybe Text
    textAt key fields = case KeyMap.lookup key fields of
        Just (String found) -> Just found
        _ -> Nothing

listingPath :: Ecosystem -> Text -> ByteString
listingPath eco package = encodeUtf8 $ case eco of
    Npm -> "/npm/" <> package
    PyPI -> "/pypi/simple/" <> package <> "/"
    Cargo -> "/cargo/" <> cargoShard package
    RubyGems -> "/rubygems/info/" <> package

-- The address a lock file keeps for a file, whether or not a listing names it now.
filePath :: Ecosystem -> StoredFile -> ByteString
filePath eco file = encodeUtf8 $ case eco of
    Npm -> "/npm/" <> sfPackage file <> "/-/" <> sfName file
    PyPI -> "/pypi/simple/" <> sfPackage file <> "/" <> sfName file
    Cargo -> "/cargo/crates/" <> sfPackage file <> "/" <> sfVersion file <> "/" <> sfName file
    RubyGems -> "/rubygems/gems/" <> sfName file
