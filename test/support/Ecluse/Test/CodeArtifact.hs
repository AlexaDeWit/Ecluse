-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | A CodeArtifact built from AWS's documentation: a mirror repository Écluse's worker publishes to, a read
repository with the mirror as its upstream, and the S3 bucket their files may come from.

It holds one package format per instance, at the native endpoints alone. "Ecluse.Test.CodeArtifact.Behaviour" says
what each answer rests on, and lists the answers AWS leaves open. It proves nothing about the real service beyond that.
-}
module Ecluse.Test.CodeArtifact (
    -- * The service
    CodeArtifact (..),
    VersionStatus (..),
    withCodeArtifact,

    -- * Repositories
    mirrorRepository,
    readRepository,
    repositoryUrl,

    -- * Observations
    StoreRequest (..),
    heldFiles,
    companionBytes,
    storeRequests,

    -- * Changes
    seedMirror,
    setVersionStatus,
    expireLogins,
    failStore,
    dropFromReadRepository,

    -- * Credentials
    clientLogin,
    workerToken,

    -- * The public registry beside it
    publicRegistry,
) where

import Data.Aeson (encode, object, (.=))
import Data.ByteArray.Encoding (Base (Base64), convertToBase)
import Data.ByteString qualified as BS
import Data.List (lookup)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Network.HTTP.Types (Header, Method, Status, hAccept, hAuthorization, hContentType, hLocation, methodGet, methodHead, parseSimpleQuery, status200, status201, status400, status401, status403, status404, status406, status409, status503, statusIsRedirection)
import Network.Wai (Application, Request, Response, pathInfo, rawPathInfo, rawQueryString, requestHeaders, requestMethod, responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (testWithApplication)

import Ecluse.Core.Ecosystem (Ecosystem (Cargo, Npm, PyPI, RubyGems))
import Ecluse.Test.CodeArtifact.Behaviour
import Ecluse.Test.CodeArtifact.Format
import Ecluse.Test.Package (hexSha256Of)
import Ecluse.Test.Wai (localhost, lookupAuth, selfBaseUrl)

{- | What an administrator has made of a version. Neither of the last two \"will [...] be included in the list of versions
returned to package managers\", and nobody can publish an archived version again (@UG\/packages-overview.html@). Recorded
for npm: an archived tarball answers 400 and an unlisted one still downloads
(@check_codeartifact_archived_version_tarball_download_rejected_while_published_sibling_serves.py@,
@check_codeartifact_unlisted_version_is_hidden_from_the_packument_but_still_downloadable.py@).
-}
data VersionStatus = Published | Unlisted | Archived
    deriving stock (Eq, Show)

-- | A running service and what it holds.
data CodeArtifact = CodeArtifact
    { caFormat :: Ecosystem
    , caPort :: Int
    , caStoreHost :: Text
    -- ^ The @host:port@ of the bucket.
    , caState :: IORef Holdings
    , caStore :: IORef Store
    }

data Holdings = Holdings
    { stFiles :: Map Text [StoredFile]
    -- ^ Each repository's own files, in the order they arrived.
    , stStatuses :: Map (Text, Text) VersionStatus
    , stStale :: Maybe [StoredFile]
    -- ^ The mirror as the next listing still sees it, while listings lag.
    , stExpired :: Bool
    }

data Store = Store
    { soObjects :: Map Text ByteString
    , soRequests :: [StoreRequest]
    , soFailure :: Maybe Status
    }

-- | One request that reached the bucket.
data StoreRequest = StoreRequest
    { srMethod :: Method
    , srHeaders :: [Header]
    }
    deriving stock (Eq, Show)

-- | The repository the worker publishes to.
mirrorRepository :: Text
mirrorRepository = "mirror"

-- | The repository Écluse reads for its clients, whose upstream is the mirror.
readRepository :: Text
readRepository = "read"

-- | A repository's native endpoint, @\/{format}\/{repository}@ beneath the domain (@UG\/endpoints.html@).
repositoryUrl :: CodeArtifact -> Text -> Text
repositoryUrl service repository = localhost (caPort service) <> "/" <> formatPath (caFormat service) <> "/" <> repository

formatPath :: Ecosystem -> Text
formatPath = \case
    Npm -> "npm"
    PyPI -> "pypi"
    Cargo -> "cargo"
    RubyGems -> "ruby"

-- | The files a repository holds itself, leaving out those it would find upstream.
heldFiles :: CodeArtifact -> Text -> IO [StoredFile]
heldFiles service repository = Map.findWithDefault [] repository . stFiles <$> readIORef (caState service)

-- | Every request the bucket saw, oldest first.
storeRequests :: CodeArtifact -> IO [StoreRequest]
storeRequests service = reverse . soRequests <$> readIORef (caStore service)

-- | Put files in the mirror as an earlier worker would have.
seedMirror :: CodeArtifact -> [StoredFile] -> IO ()
seedMirror service files = modifyIORef' (caState service) (\holdings -> holdings{stFiles = Map.insertWith (flip (<>)) mirrorRepository files (stFiles holdings)})

setVersionStatus :: CodeArtifact -> Text -> Text -> VersionStatus -> IO ()
setVersionStatus service package version status = modifyIORef' (caState service) (\holdings -> holdings{stStatuses = Map.insert (package, version) status (stStatuses holdings)})

-- | Every login issued so far stops working. Tokens last 12 hours at most (@UG\/tokens-authentication.html@).
expireLogins :: CodeArtifact -> IO ()
expireLogins service = modifyIORef' (caState service) (\holdings -> holdings{stExpired = True})

-- | The bucket answers this status until told otherwise.
failStore :: CodeArtifact -> Maybe Status -> IO ()
failStore service failure = modifyIORef' (caStore service) (\store -> store{soFailure = failure})

{- | Delete a version from the read repository. That it then finds the version upstream again is assumed: the guide says
a deleted version is no longer in the repository, and nothing of its upstream (@UG\/packages-overview.html@).
-}
dropFromReadRepository :: CodeArtifact -> Text -> Text -> IO ()
dropFromReadRepository service package version =
    modifyIORef' (caState service) (\holdings -> holdings{stFiles = Map.adjust (filter (not . isRelease package version)) readRepository (stFiles holdings)})

isRelease :: Text -> Text -> StoredFile -> Bool
isRelease package version file = sfPackage file == package && sfVersion file == version

token :: ByteString
token = "model-token"

-- | The token the worker is given to publish and read the mirror with.
workerToken :: Text
workerToken = decodeUtf8 token

-- | The login each format's client is documented to send (@UG\/npm-auth.html@, @UG\/python-configure-pip.html@, @UG\/configure-use-cargo.html@, @UG\/configure-ruby-gem.html@).
clientLogin :: Ecosystem -> Header
clientLogin eco = (hAuthorization, case eco of Npm -> bearer; PyPI -> basic; Cargo -> token; RubyGems -> basic)

bearer, basic :: ByteString
bearer = "Bearer " <> token
basic = "Basic " <> convertToBase Base64 ("aws:" <> token)

{- | Run the service for one format. A gem's index row comes from its archive, so the gems it may be sent are named
up front, with their compact specifications by gem filename.
-}
withCodeArtifact :: Ecosystem -> Behaviour -> [StoredFile] -> Map Text ByteString -> (CodeArtifact -> IO a) -> IO a
withCodeArtifact eco behaviour gems compactSpecs action = do
    holdings <- newIORef (Holdings Map.empty Map.empty Nothing False)
    store <- newIORef (Store Map.empty [] Nothing)
    testWithApplication (pure (bucket store)) $ \storePort ->
        testWithApplication (pure (endpoint eco behaviour (Map.fromList [(sha256Hex gem, gem) | gem <- gems]) compactSpecs (localhost storePort) holdings store)) $ \port ->
            action (CodeArtifact eco port ("localhost:" <> show storePort) holdings store)

endpoint :: Ecosystem -> Behaviour -> Map Text StoredFile -> Map Text ByteString -> Text -> IORef Holdings -> IORef Store -> Application
endpoint eco behaviour gems compactSpecs storeUrl stateRef storeRef request respond = do
    holdings <- readIORef stateRef
    body <- toStrict <$> strictRequestBody request
    respond =<< case pathInfo request of
        _ | lookupAuth (requestHeaders request) `notElem` map Just [bearer, basic, token] -> pure (loginRefused status401)
        _ | stExpired holdings -> pure (loginRefused (bExpiredLogin behaviour))
        format : repository : segments
            | format == formatPath eco && repository `elem` [mirrorRepository, readRepository] ->
                if requestMethod request `elem` [methodGet, methodHead]
                    then answerRead repository segments
                    else if repository == mirrorRepository then accept body else pure (refused status403 "the read repository takes no publication")
        _ -> pure (refused status404 "not found")
  where
    base repository = selfBaseUrl request <> "/" <> formatPath eco <> "/" <> repository
    refused status reason = responseLBS status [(hContentType, "application/json")] (encode (object ["success" .= False, "error" .= (reason :: Text)]))
    -- Recorded bodies: check_repository_endpoint_unauthenticated_fetch_rejected.py for npm,
    -- check_ruby_repository_endpoint_follows_the_format_path_and_serves_its_gem_index.py for Ruby.
    loginRefused status = case eco of
        RubyGems -> responseLBS status [(hContentType, "application/json")] "{\"errors\":[{\"detail\":\"Unauthenticated\"}]}"
        _ -> refused status "Unauthenticated: request did not include a valid authorization token."

    answerRead repository segments = do
        holdings <- readIORef stateRef
        let files = visible repository holdings
        case wanted eco files segments of
            WantsDiscovery -> pure (responseLBS status200 [(hContentType, "application/json")] (toLazy (discovery (base repository) True)))
            WantsListing _ | eco == PyPI && not (acceptsJson request) -> pure (refused status406 "HTML is not modelled")
            WantsListing package -> do
                seen <- atomicModifyIORef' stateRef (\held -> (held{stStale = Nothing}, maybe files (\stale -> visible repository held{stFiles = Map.insert mirrorRepository stale (stFiles held)}) (stStale held)))
                let listed = [file | file <- seen, sfPackage file == package, statusOf holdings file == Published]
                when (bRetainedOn behaviour == RetainedOnListing) (for_ listed (retain repository))
                case renderListing eco rendering (base repository) package listed of
                    _ | null listed && not (bAbsentIsEmpty behaviour) -> pure (refused status404 "not found")
                    (contentType, listing)
                        | bListingRedirects behaviour -> redirectTo (toStrict listing)
                        | otherwise -> pure (responseLBS status200 [(hContentType, contentType)] listing)
            WantsDirectory
                | length (ordNub (map sfPackage files)) > bDirectoryGems behaviour -> pure (refused status400 "the repository holds too many gems")
                | otherwise -> pure (responseLBS status200 [(hContentType, "text/plain; charset=utf-8")] (gemDirectory [file | file <- files, statusOf holdings file == Published]))
            WantsFile name | Just file <- find ((== name) . sfName) files -> do
                when (bRetainedOn behaviour == RetainedOnDownload) (retain repository file)
                if statusOf holdings file == Archived then pure (refused status400 "the package version status is Archived") else deliver file
            WantsCompanion name | bCompanions behaviour, Just file <- find ((== name) . sfName) files -> deliver file{sfBytes = companionBytes file}
            WantsCompactSpec name | bCompactSpecs behaviour, any ((== name) . sfName) files, Just bytes <- Map.lookup name compactSpecs -> pure (responseLBS status200 [] (toLazy bytes))
            _ -> pure (refused status404 "not found")

    statusOf holdings file = Map.findWithDefault Published (sfPackage file, sfVersion file) (stStatuses holdings)

    -- The version's first repository in the chain answers for the whole version.
    visible repository holdings =
        let own = Map.findWithDefault [] repository (stFiles holdings)
            upstream = if repository == readRepository then Map.findWithDefault [] mirrorRepository (stFiles holdings) else []
         in own <> [file | file <- upstream, not (any (isRelease (sfPackage file) (sfVersion file)) own)]

    -- The copy is of the whole version, as the upstream holds it now.
    retain repository file = when (repository == readRepository) . modifyIORef' stateRef $ \holdings ->
        let own = Map.findWithDefault [] readRepository (stFiles holdings)
            release = isRelease (sfPackage file) (sfVersion file)
            copied = filter release (Map.findWithDefault [] mirrorRepository (stFiles holdings))
         in if any release own then holdings else holdings{stFiles = Map.insert readRepository (own <> copied) (stFiles holdings)}

    deliver file = case bDelivery behaviour of
        DeliveredDirectly -> pure (responseLBS status200 [(hContentType, "application/octet-stream")] (toLazy (sfBytes file)))
        DeliveredFromBucket -> redirectTo (sfBytes file)
    redirectTo bytes = do
        let key = hexSha256Of bytes
        modifyIORef' storeRef (\store -> store{soObjects = Map.insert key bytes (soObjects store)})
        pure (responseLBS (bRedirect behaviour) [(hLocation, encodeUtf8 (storeUrl <> "/" <> key <> "?X-Amz-Expires=600&X-Amz-Signature=" <> signature key))] "")

    rendering = Rendering (bPyPIDigest behaviour) (bRequiresPython behaviour) (bRelativeUrls behaviour) (bCompanions behaviour) (bGemChecksums behaviour) (bWholeCargoRows behaviour)

    accept body =
        decodePublication eco gems request body >>= \case
            Left reason -> pure (refused status400 reason)
            Right file -> atomicModifyIORef' stateRef (publish file)

    publish file holdings
        | statusOf holdings file == Archived = (holdings, refused status409 "the package version is archived")
        | any (\held -> sfName held == sfName file && sfBytes held == sfBytes file) own && eco /= Npm = (holdings, accepted)
        | any conflicts own = (holdings, refused status409 "the package version already exists")
        | otherwise = (holdings{stFiles = Map.insert mirrorRepository (own <> [file]) (stFiles holdings), stStale = own <$ guard (bListingLags behaviour)}, accepted)
      where
        own = Map.findWithDefault [] mirrorRepository (stFiles holdings)
        -- UG/packages-overview.html: the same name with other content is a 409, the same content succeeds, and an npm
        -- version takes one file ever. A PyPI version takes more files, and an archived one takes none.
        conflicts held = sfPackage held == sfPackage file && (sfName held == sfName file || (oneFileEach && sfVersion held == sfVersion file))
        oneFileEach = eco /= PyPI && not (eco == RubyGems && bPlatformGems behaviour == PlatformsTogether)
    -- The PyPI upload is recorded as 201 and npm's as 200. The others are assumed.
    accepted = responseLBS (if eco == PyPI then status201 else status200) [(hContentType, "application/json")] "{}"

-- | What the repository answers for a file's metadata companion, unlike anything the public registry holds.
companionBytes :: StoredFile -> ByteString
companionBytes file = "metadata of " <> encodeUtf8 (sfName file)

-- The guide's JSON listing is for a client that asks for it. Any other is answered with HTML (@UG\/python-compatibility.html@).
acceptsJson :: Request -> Bool
acceptsJson request = any (\(name, value) -> name == hAccept && "application/vnd.pypi.simple.v1+json" `BS.isInfixOf` value) (requestHeaders request)

signature :: Text -> Text
signature key = T.take 32 (hexSha256Of (encodeUtf8 ("signing-key" <> key)))

{- | The region's asset bucket. The address alone grants the read, for the one method it was signed for. S3 refuses a
request that carries a second login with 400, which is how the reported Maven failure ended
(@https:\/\/github.com\/ansible-collections\/community.general\/issues\/1171@).
-}
bucket :: IORef Store -> Application
bucket storeRef request respond = do
    store <- atomicModifyIORef' storeRef (\store -> (store{soRequests = StoreRequest (requestMethod request) (requestHeaders request) : soRequests store}, store))
    let key = T.drop 1 (decodeUtf8 (rawPathInfo request))
        signed = lookup "X-Amz-Signature" (parseSimpleQuery (rawQueryString request)) == Just (encodeUtf8 (signature key))
    respond (answer store key signed)
  where
    answer store key signed
        | Just failure <- soFailure store = xml failure "InternalError"
        | isJust (lookupAuth (requestHeaders request)) = xml status400 "InvalidArgument"
        | not signed || requestMethod request /= methodGet = xml status403 "SignatureDoesNotMatch"
        | Just bytes <- Map.lookup key (soObjects store) =
            responseLBS status200 [(hContentType, "application/octet-stream"), ("Content-Length", show (BS.length bytes)), ("ETag", "\"" <> encodeUtf8 (T.take 32 key) <> "\""), ("x-amz-request-id", "model"), ("x-amz-server-side-encryption-aws-kms-key-id", "model-key")] (toLazy bytes)
        | otherwise = xml status404 "NoSuchKey"
    selfAddress = encodeUtf8 (selfBaseUrl request) <> rawPathInfo request <> rawQueryString request
    xml :: Status -> LByteString -> Response
    xml status code = responseLBS status ((hContentType, "application/xml") : [(hLocation, selfAddress) | statusIsRedirection status]) ("<Error><Code>" <> code <> "</Code></Error>")

{- | The public registry for one format, anonymous and complete, whose files change under the test and which answers
503 to everything while switched off. Its gems' compact specifications are read by gem filename.
-}
publicRegistry :: Ecosystem -> IORef Bool -> IORef [StoredFile] -> Map Text ByteString -> Application
publicRegistry eco up filesRef compactSpecs request respond = do
    reachable <- readIORef up
    files <- readIORef filesRef
    let base = selfBaseUrl request
        missing = responseLBS status404 [] "not found"
        found contentType = responseLBS status200 [(hContentType, contentType)]
    respond $
        if not reachable
            then responseLBS status503 [] "unavailable"
            else case wanted eco files (pathInfo request) of
                WantsDiscovery -> found "application/json" (toLazy (discovery base False))
                WantsListing package | listed@(_ : _) <- filter ((== package) . sfPackage) files -> uncurry found (renderListing eco faithful base package listed)
                WantsFile name | Just file <- find ((== name) . sfName) files -> found "application/octet-stream" (toLazy (sfBytes file))
                WantsDirectory -> found "text/plain; charset=utf-8" (gemDirectory files)
                WantsCompactSpec name | Just bytes <- Map.lookup name compactSpecs -> found "application/octet-stream" (toLazy bytes)
                _ -> missing
