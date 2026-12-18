module Main (main) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as ByteString8
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Oci.Distribution (BlobDownloadError (..), DistributionApi, RepositoryName (..), fetchVerifiedBlob, renderBlobDownloadError, renderManifestDigestError, validateManifestDigest)
import Oci.Image
import Servant.API
import Servant.Client
import qualified Servant.Client.Streaming as Streaming
import Servant.Multipart (MultipartData, MultipartOptions (..), Tmp, TmpBackendOptions (..), defaultMultipartOptions, defaultTmpBackendOptions, fdPayload, lookupFile, lookupInput)
import Servant.Server (Context ((:.), EmptyContext), Handler (..), ServerError (..), serveWithContext)
import System.Random (randomRIO)
import Network.Wai
import Network.Wai.Middleware.RequestLogger (logStdoutDev)
import Network.Wai.Middleware.RequestSizeLimit (defaultRequestSizeLimitSettings, requestSizeLimitMiddleware, setMaxLengthForRequest)
import Network.Wai.Parse (defaultParseRequestBodyOptions, setMaxRequestFilesSize)
import Network.Wai.Handler.Warp (run)
import Network.HTTP.Types
import qualified Types.Api as Api
import qualified Types.Index.Version1 as IndexVersion1
import Data.Aeson (eitherDecodeStrict, encode, eitherDecodeFileStrict)
import Types.RegistryUrl (renderRegistryUrl)
import Control.Concurrent (MVar, QSem, forkIO, newMVar, newQSem, threadDelay, withMVar)
import Control.Concurrent.STM (TBQueue, atomically, newTBQueueIO, readTBQueue, writeTBQueue)
import Data.IORef (IORef, atomicWriteIORef, newIORef, readIORef)
import Types.Index (DependentVersion (..), DistinctPaths (..), Index(..), IndexFormatVersion (..), Package (..), PackagePath (..), PackageVersion (..), PublishedSource (..), indexClosure, indexEntries, refreshIndex, renderClosureErrors, renderUnacceptedCategories, unacceptedCategories, OciRegistry (..))
import Data.Time (getCurrentTime)
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import System.IO.Temp (withSystemTempDirectory)
import System.IO (stderr)
import System.Directory (copyFile, removePathForcibly, renameFile)
import System.FilePath ((</>))
import DAR.Inspect (DarInspection (..), DarPackage (..), InspectError (..), inspectDar)
import DAR.LfVersion (mainDalfLfVersion)
import qualified DAR.Manifest as Manifest
import ExternalProcess (OutputMode (..), ProcessError (..), runProgram)
import IdentityRepository (GittufCheck (..), RepositoryWithFailures (..), canonicalRepositoryUrl, readIdentityRepository, renderRepositoryError, syncClone)
import System.Process.Typed (proc)
import DAR.Artifact (DarArtifact (..), DarArtifactContents (..), SignedFile (..), darArtifact, darRepositoryName)
import qualified Codec.Archive.Zip as Zip
import Data.Bifunctor (first)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (nonEmpty)
import System.Exit (ExitCode (..), exitWith)
import Data.Int (Int64)
import Data.Word (Word64)
import Numeric.Natural (Natural)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Types.Audit (IdentityRepository (..), RepositoryAudit)
import Types.Identity (Identity)
import Types.Shared (ArmoredSignature (..), CommitHash, DarDigest (..), IdentityName, SourceDigest (..), parseVersionNumber, renderIdentityName, renderPackageName, renderSha256, renderVersionNumber)
import Data.List (find, sortOn)
import Control.Monad (filterM, forM_, forever, unless, void, when)
import Control.Exception (Exception (..), catch, displayException, finally, mask_, onException, throwIO, try)
import UnliftIO.Exception (catchAny, handleAny)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE, withExceptT)
import Files (readFileIfExists)
import UnliftIO.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import UnliftIO.IO.File (writeBinaryFileDurableAtomic)
import DarPackages (PermittedDarPackages (..), renderDarPackageErrors, validateDarPackages)
import IndexEntry (InspectedDar (..), UploadedPackage (..), packageVersionFromUpload)
import PublisherSignature (renderPublisherSignatureError, verifyCurrentPublisherSignature)
import UpgradeCheck (UpgradeCheckResult (..), upgradeCheckResult)
import qualified Config
import UploadAuthorization (DecodedUploadAuthorization (..), authorizationHeaderName, authorizationSignatureHeaderName, decodeOptionalUploadAuthorization, parseArmoredSignature, validateUploadAuthorizationTime)
import qualified Data.Vault.Lazy as Vault
import UploadResources (isUploadRequest, limitUploadParsing)
import System.Environment (getArgs)
import qualified Network.HTTP.Client as Http
import Network.HTTP.Client.TLS (newTlsManager)

data IndexState = IndexState
  { index :: Index
  , repositoryAudits :: Map DarDigest [RepositoryAudit]
    -- ^ The audit reports of the identity repository at the index's
    -- 'identityRepositoryCommit'. 'packageVersionFromUpload' adds the
    -- reports of an uploaded DAR to its index entry.
  }

data ServerState = ServerState
  { indexState :: IORef IndexState
  , indexLock :: MVar ()
    -- ^ 'modifyIndexState' holds this lock, so that one change of
    -- 'indexState' can't overwrite another. A read doesn't need it.
  , uploadQueue :: TBQueue QueuedUpload
  , uploadParsingSemaphore :: QSem
  , verifiedAuthorizationKey :: Vault.Key Api.UploadAuthorization
    -- ^ 'authorizeUpload' puts the claims of the authorization that it
    -- verified into the request vault under this key.
  , ociServerEnvironment :: ClientEnv
  , config :: Config.Config
  }

data SignedUploadFile = SignedUploadFile
  { contentPath :: FilePath
  , signature :: ArmoredSignature
  }

readSignedUploadFile :: SignedUploadFile -> IO SignedFile
readSignedUploadFile signedFile = do
  content <- ByteString.readFile signedFile.contentPath
  pure SignedFile {content, signature = signedFile.signature}

data UploadFiles
  = DarFiles {dar :: SignedUploadFile, packageFiles :: Api.PackageFiles FilePath}
  | SourceFiles {dar :: SignedUploadFile, source :: SignedUploadFile, sourceDigest :: SourceDigest}

uploadSource :: UploadFiles -> Maybe SignedUploadFile
uploadSource = \case
  DarFiles {} -> Nothing
  SourceFiles {source} -> Just source

data UploadContents = UploadContents
  { dar :: SignedFile
  , source :: Maybe SignedFile
  }

readUploadContents :: UploadFiles -> IO UploadContents
readUploadContents uploadFiles = do
  dar <- readSignedUploadFile uploadFiles.dar
  source <- traverse readSignedUploadFile (uploadSource uploadFiles)
  pure UploadContents {dar, source}

checkContentDigests :: Api.UploadMetadata -> UploadContents -> Either UploadFailure ()
checkContentDigests uploadMetadata contents = do
  when (DarDigest (sha256Of contents.dar.content) /= uploadMetadata.darDigest) $
    Left (UploadFailure status400 "the SHA-256 of the DAR differs from the dar-digest in the metadata")
  case (uploadMetadata.content, contents.source) of
    (Api.SourceUpload {sourceDigest}, Just source)
      | SourceDigest (sha256Of source.content) /= sourceDigest ->
          Left (UploadFailure status400 "the SHA-256 of the source archive differs from the source-digest in the metadata")
    _ -> Right ()

data ReceivedUpload = ReceivedUpload
  { uploadMetadata :: Api.UploadMetadata
  , signedMetadata :: SignedFile
  , uploadFiles :: UploadFiles
  }

data QueuedUpload = QueuedUpload
  { uploadId :: UUID
  , receivedUpload :: ReceivedUpload
  , inspectedDar :: InspectedDar
  }

queuedUploadPath :: QueuedUpload -> PackagePath
queuedUploadPath queuedUpload =
  PackagePath
    { provider = queuedUpload.receivedUpload.uploadMetadata.provider
    , packageName = queuedUpload.inspectedDar.darInspection.mainPackage.name
    }

data UploadFailure = UploadFailure {status :: Status, message :: Text}

data UploadStatus = UploadQueued | UploadRunning | UploadPublished | UploadFailed UploadFailure

uploadBlob :: RepositoryName -> Digest -> ByteString -> Streaming.ClientM NoContent
putManifest :: RepositoryName -> Text -> Manifest -> Streaming.ClientM (Headers '[Servant.API.Header "Docker-Content-Digest" Digest] NoContent)
uploadBlob :<|> putManifest :<|> _ = Streaming.client (Proxy @DistributionApi)

manifestDigest :: Headers '[Servant.API.Header "Docker-Content-Digest" Digest] a -> Maybe Digest
manifestDigest response =
  case lookupResponseHeader @"Docker-Content-Digest" response of
    Header digest -> Just digest
    _ -> Nothing

-- | The server reads the index from this file at startup, and writes the
-- index to it after each change.
indexFilePath :: FilePath
indexFilePath = "index.json"

writeIndexFile :: Index -> IO ()
writeIndexFile index = writeBinaryFileDurableAtomic indexFilePath (LazyByteString.toStrict (encode index))

-- | The clone of the identity repository. The server fetches into it at
-- startup and at each periodic sync, so a fetch downloads only the commits
-- that earlier fetches did not.
--
-- gittuf verify-ref does not check the first policy of the clone, which the
-- first sync fetched, so a deployment has to keep this directory.
identityRepositoryPath :: FilePath
identityRepositoryPath = "identity-repository"

uploadsDirectoryPath :: FilePath
uploadsDirectoryPath = "uploads"

incomingUploadsDirectoryPath :: FilePath
incomingUploadsDirectoryPath = "upload-incoming"

uploadDirectoryPath :: UUID -> FilePath
uploadDirectoryPath uploadId = uploadsDirectoryPath </> UUID.toString uploadId

uploadPayloadDirectoryPath :: UUID -> FilePath
uploadPayloadDirectoryPath uploadId = uploadDirectoryPath uploadId </> "payload"

uploadStatusPath :: UUID -> FilePath
uploadStatusPath uploadId = uploadDirectoryPath uploadId </> "status"

uploadParsingConcurrency :: Int
uploadParsingConcurrency = 2

uploadQueueCapacity :: Natural
uploadQueueCapacity = 4

persistUploadFiles :: UUID -> UploadFiles -> IO UploadFiles
persistUploadFiles uploadId uploadFiles = do
  createDirectoryIfMissing True (uploadPayloadDirectoryPath uploadId)
  let persist fileName sourcePath = do
        let destinationPath = uploadPayloadDirectoryPath uploadId </> Text.unpack fileName
        renameFile sourcePath destinationPath
        pure destinationPath
      persistSignedFile fileName signedFile = do
        destinationPath <- persist fileName signedFile.contentPath
        pure signedFile {contentPath = destinationPath}
      persistPackageFiles packageFiles = do
        license <- persist Api.licenseFileName packageFiles.license
        readme <- traverse (persist Api.readmeFileName) packageFiles.readme
        changelog <- traverse (persist Api.changelogFileName) packageFiles.changelog
        pure Api.PackageFiles {Api.license = license, Api.readme = readme, Api.changelog = changelog}
  case uploadFiles of
    DarFiles {dar, packageFiles} -> do
      persistedDar <- persistSignedFile "dar" dar
      persistedPackageFiles <- persistPackageFiles packageFiles
      pure DarFiles {dar = persistedDar, packageFiles = persistedPackageFiles}
    SourceFiles {dar, source, sourceDigest} -> do
      persistedDar <- persistSignedFile "dar" dar
      persistedSource <- persistSignedFile "source" source
      pure SourceFiles {dar = persistedDar, source = persistedSource, sourceDigest}

cleanUploadPayload :: UUID -> IO ()
cleanUploadPayload uploadId =
  removePathForcibly (uploadPayloadDirectoryPath uploadId) `catchAny` \exception ->
    Text.hPutStrLn stderr ("cannot delete the payload of upload " <> Text.pack (UUID.toString uploadId) <> ": " <> Text.pack (displayException exception))

renderUploadStatus :: UploadStatus -> Text
renderUploadStatus = \case
  UploadQueued -> "queued"
  UploadRunning -> "running"
  UploadPublished -> "published"
  UploadFailed failure ->
    "failed: " <> Text.pack (show (statusCode failure.status)) <> " " <> decodeUtf8Lenient (statusMessage failure.status) <> "\n\n" <> failure.message

writeUploadStatus :: UUID -> UploadStatus -> IO ()
writeUploadStatus uploadId = writeBinaryFileDurableAtomic (uploadStatusPath uploadId) . encodeUtf8 . renderUploadStatus

readUploadStatus :: UUID -> IO (Maybe Text)
readUploadStatus uploadId =
  fmap decodeUtf8Lenient <$> readFileIfExists (uploadStatusPath uploadId)

newtype IdentitySyncError = IdentitySyncError Text

instance Show IdentitySyncError where
  show = displayException

instance Exception IdentitySyncError where
  displayException (IdentitySyncError message) = Text.unpack message

-- | Fetches the identity repository into its clone, checks it against its
-- gittuf policy and reads it, and checks that every publisher of the config
-- has an identity directory. Logs the identities and reports that the read
-- skipped. Throws an 'IdentitySyncError' for a repository that the server
-- can't use.
syncIdentityRepository :: Config.Config -> IO (CommitHash, IdentityRepository)
syncIdentityRepository config = do
  identityRepositoryHead <- syncClone VerifyGittuf identityRepositoryPath config.identityRepositoryFetchUrl
  -- The plugin reads the repository with the same function, so the server
  -- and the plugin accept the same repositories.
  RepositoryWithFailures {repository = identityRepository, failures} <-
    readIdentityRepository identityRepositoryPath >>=
      either (throwIO . IdentitySyncError . ("cannot read the identities & audits repository: " <>) . renderRepositoryError) pure
  for_ failures $ \failure ->
    Text.hPutStrLn stderr ("skipped in the identities & audits repository: " <> renderRepositoryError failure)
  missingPublishers <-
    filterM
      (\publisher -> not <$> doesDirectoryExist (identityRepositoryPath </> "identities" </> Text.unpack (renderIdentityName publisher)))
      (Set.toList config.publishers)
  unless (null missingPublishers) . throwIO . IdentitySyncError $
    "the identities & audits repository does not have an identity for these publishers of the config: "
      <> Text.intercalate ", " (map renderIdentityName missingPublishers)
  pure (identityRepositoryHead, identityRepository)

refreshIndexState :: Config.Config -> (CommitHash, IdentityRepository) -> IndexState -> IO IndexState
refreshIndexState config (commit, identityRepository) state = do
  currentTime <- getCurrentTime
  index <- case refreshIndex currentTime config.ociRegistry config.sdkCatalog config.categories config.identityRepositoryPublicUrl commit identityRepository state.index of
    Nothing -> pure state.index
    Just changedIndex -> changedIndex <$ writeIndexFile changedIndex
  pure IndexState {index, repositoryAudits = identityRepository.audits}

-- | Syncs the identity repository every @intervalSeconds@, multiplied by a
-- random factor between 0.8 and 1.2, so that several servers with the same
-- interval do not fetch at the same time.
periodicIdentitySync :: Int -> ServerState -> IO ()
periodicIdentitySync intervalSeconds state = forever $ do
  jitter <- randomRIO (0.8, 1.2 :: Double)
  threadDelay (round (fromIntegral intervalSeconds * jitter * 1000000))
  -- Log a failure and keep the index, because an exception would end this
  -- thread.
  let refresh repositorySync = modifyIndexState state (liftIO . refreshIndexState state.config repositorySync)
  (syncIdentityRepository state.config >>= runExceptT . refresh)
    `catchAny` \failure ->
      Right () <$ Text.hPutStrLn stderr ("the periodic sync of the identities & audits repository failed, and the index did not change: " <> Text.pack (displayException failure))

-- | Runs @change@ with 'indexLock' held, and writes the state that it returns
-- to 'indexState'. When @change@ throws, or returns a 'Left' in 'ExceptT',
-- 'indexState' does not change and the lock is released.
modifyIndexState :: ServerState -> (IndexState -> ExceptT UploadFailure IO IndexState) -> ExceptT UploadFailure IO ()
modifyIndexState state change = ExceptT $
  withMVar state.indexLock $ \() ->
    traverse (atomicWriteIORef state.indexState) =<< runExceptT . change =<< readIORef state.indexState

throwHidingDetails :: Status -> Text -> String -> ExceptT UploadFailure IO a
throwHidingDetails status message details = do
  liftIO (Text.hPutStrLn stderr (message <> ":\n" <> Text.pack details))
  throwE (UploadFailure status message)

throwOciRegistryFailure :: Text -> ClientError -> ExceptT UploadFailure IO a
throwOciRegistryFailure message clientError =
  case clientError of
    FailureResponse _ response
      | statusCode (responseStatusCode response) `elem` [401, 403] ->
          throwHidingDetails status502 "the registry server cannot authenticate to the OCI registry" (show clientError)
    _ -> throwHidingDetails status502 message (show clientError)

throwBlobDownloadFailure :: BlobDownloadError -> ExceptT UploadFailure IO a
throwBlobDownloadFailure failure =
  case failure of
    BlobDownloadFailed clientError -> throwOciRegistryFailure "the download of the latest version from the OCI registry failed" clientError
    _ -> throwHidingDetails status502 "the download of the latest version from the OCI registry failed" (Text.unpack (renderBlobDownloadError failure))

maxRequestSize :: Word64
maxRequestSize = 100 * 1024 * 1024

maxDarDownloadSize :: Int64
maxDarDownloadSize = fromIntegral maxRequestSize

maxUnpackedSize :: Int64
maxUnpackedSize = 512 * 1024 * 1024

-- | An upgrade check takes a few seconds. A check that hangs would block the
-- upload worker, so the server stops it after this time.
upgradeCheckTimeoutMinutes :: Int
upgradeCheckTimeoutMinutes = 5

checkUnpackedSize :: Text -> Zip.Archive -> Either UploadFailure ()
checkUnpackedSize archiveDescription archive =
  when (LazyByteString.length (LazyByteString.take (maxUnpackedSize + 1) (foldMap Zip.fromEntry (Zip.zEntries archive))) > maxUnpackedSize) . Left . UploadFailure status413 $
    archiveDescription <> " unpacks to more than " <> Text.pack (show (maxUnpackedSize `div` (1024 * 1024))) <> " MiB"

zipArchive :: Text -> ByteString -> ExceptT UploadFailure IO Zip.Archive
zipArchive archiveDescription content = do
  archive <-
    except . first (UploadFailure status400 . ((archiveDescription <> " is not a zip archive: ") <>) . Text.pack) $
      Zip.toArchiveOrFail (LazyByteString.fromStrict content)
  except (checkUnpackedSize archiveDescription archive)
  pure archive

newtype StartupError = StartupError Text

instance Show StartupError where
  show = displayException

instance Exception StartupError where
  displayException = Text.unpack . \(StartupError message) -> message

startupFailure :: Text -> IO a
startupFailure = throwIO . StartupError

main :: IO ()
main = runServer `catch` \(StartupError message) -> do
  Text.hPutStrLn stderr message
  exitWith (ExitFailure 1)

runServer :: IO ()
runServer = do
  arguments <- getArgs
  decodedConfig <-
    case arguments of
      [configPath] ->
        eitherDecodeFileStrict @Config.Config configPath >>=
          either (startupFailure . Text.pack . (("cannot decode the config file at " <> configPath <> ": ") <>)) pure
      _ -> startupFailure "the registry server takes one argument: the path of the config file"
  -- Local repository paths are absolute in the clone remote and the public index.
  canonicalIdentityRepositoryFetchUrl <- canonicalRepositoryUrl decodedConfig.identityRepositoryFetchUrl
  canonicalIdentityRepositoryPublicUrl <- canonicalRepositoryUrl decodedConfig.identityRepositoryPublicUrl
  let config =
        decodedConfig
          { Config.identityRepositoryFetchUrl = canonicalIdentityRepositoryFetchUrl
          , Config.identityRepositoryPublicUrl = canonicalIdentityRepositoryPublicUrl
          }
  manager <- newTlsManager
  addCredentials <- case config.ociRegistryAuthentication of
    Nothing -> pure id
    Just Config.Basic {username, passwordFile} -> do
      passwordFileContent <- ByteString.readFile passwordFile
      -- The line feed at the end of a password file is not part of the
      -- password.
      let password = ByteString8.dropWhileEnd (`elem` ['\r', '\n']) passwordFileContent
      when (ByteString.null password) (startupFailure (Text.pack ("the password file " <> passwordFile <> " is empty")))
      -- A registry can redirect a blob download to another host, for example
      -- to a storage service, which must not get the credentials.
      pure $ \request ->
        (Http.applyBasicAuth (encodeUtf8 username) password request)
          { Http.shouldStripHeaderOnRedirect = (== hAuthorization)
          , Http.shouldStripHeaderOnRedirectIfOnDifferentHostOnly = True
          }
  repositorySync@(identityRepositoryHead, identityRepository) <-
    syncIdentityRepository config `catch` \(IdentitySyncError message) -> startupFailure message
  -- Without an index file, start with an empty index.
  storedIndex <-
    readFileIfExists indexFilePath >>= traverse (either (startupFailure . Text.pack . (("cannot decode the index file " <> indexFilePath <> ": ") <>)) pure . eitherDecodeStrict)
  currentTime <- getCurrentTime
  let emptyIndex =
        Index
          { formatVersion = IndexFormatVersion1
          , generatedAt = currentTime
          , ociRegistry = config.ociRegistry
          , sdkCatalog = config.sdkCatalog
          , categories = config.categories
          , identityRepositoryUrl = config.identityRepositoryPublicUrl
          , identityRepositoryCommit = identityRepositoryHead
          , identities = identityRepository.identities
          , packages = []
          }
  initialIndexState <-
    newIORef =<< refreshIndexState config repositorySync IndexState {index = fromMaybe emptyIndex storedIndex, repositoryAudits = Map.empty}
  indexLock <- newMVar ()
  -- Fail the uploads that were queued or running when the server stopped,
  -- because the queue was in memory.
  createDirectoryIfMissing True uploadsDirectoryPath
  removePathForcibly incomingUploadsDirectoryPath
  createDirectoryIfMissing True incomingUploadsDirectoryPath
  uploadIds <- mapMaybe UUID.fromString <$> listDirectory uploadsDirectoryPath
  forM_ uploadIds $ \uploadId -> do
    uploadStatus <- readUploadStatus uploadId
    when (uploadStatus `elem` map (Just . renderUploadStatus) [UploadQueued, UploadRunning]) $
      writeUploadStatus uploadId (UploadFailed (UploadFailure status503 "the registry server restarted before it finished this upload; publish the package again"))
    cleanUploadPayload uploadId
  uploadQueue <- newTBQueueIO uploadQueueCapacity
  uploadParsingSemaphore <- newQSem uploadParsingConcurrency
  verifiedAuthorizationKey <- Vault.newKey
  let serverState =
        ServerState
        { indexState = initialIndexState
        , indexLock
        , uploadQueue
        , uploadParsingSemaphore
        , verifiedAuthorizationKey
        , ociServerEnvironment =
            (mkClientEnv manager
              (BaseUrl
               config.ociRegistry.scheme
               (Text.unpack config.ociRegistry.host)
               (fromIntegral config.ociRegistry.port)
               ""))
              { makeClientRequest = \registryUrl request -> addCredentials <$> defaultMakeClientRequest registryUrl request }
        , config = config
        }
  forM_ config.identitySyncIntervalSeconds $ \intervalSeconds ->
    forkIO (periodicIdentitySync intervalSeconds serverState)
  _ <- forkIO (uploadWorker serverState)
  run (maybe 8080 fromIntegral config.port) $
    logStdoutDev . requestSizeLimitMiddleware (setMaxLengthForRequest (\_ -> pure (Just maxRequestSize)) defaultRequestSizeLimitSettings) . limitUploadParsing uploadParsingSemaphore . authorizeUpload serverState $
      application serverState

publisherIdentity :: ServerState -> IdentityName -> Index -> ExceptT UploadFailure IO Identity
publisherIdentity state provider index = do
  let providerText = renderIdentityName provider
      publishers = Map.restrictKeys index.identities state.config.publishers
  maybe (throwE (UploadFailure status403 ("the provider " <> providerText <> " is not a publisher of this registry"))) pure $
    Map.lookup provider publishers

checkPublisherSignature :: IdentityName -> Identity -> Text -> ArmoredSignature -> ByteString -> ExceptT UploadFailure IO ()
checkPublisherSignature provider identity part signature signedData = do
  let keyDescription = "a key of the identity " <> renderIdentityName provider
  verifyResult <- liftIO (try (verifyCurrentPublisherSignature identity signature signedData))
  case verifyResult of
    Left (failure :: ProcessError) ->
      throwHidingDetails status500 ("gpg cannot read " <> keyDescription) (displayException failure)
    Right (Left signatureError) ->
      throwE (UploadFailure status403 (part <> ": " <> renderPublisherSignatureError provider signatureError))
    Right (Right _) -> pure ()

authorizeUpload :: ServerState -> Middleware
authorizeUpload state next request respond
  | isUploadRequest request = do
      result <- runExceptT $ do
        decodedAuthorization <-
          except . first (UploadFailure status400) $
            decodeOptionalUploadAuthorization
              (lookup authorizationHeaderName request.requestHeaders)
              (lookup authorizationSignatureHeaderName request.requestHeaders)
        currentTime <- liftIO getCurrentTime
        except (first (UploadFailure status403) (validateUploadAuthorizationTime currentTime decodedAuthorization.claims))
        index <- (.index) <$> liftIO (readIORef state.indexState)
        identity <- publisherIdentity state decodedAuthorization.claims.provider index
        checkPublisherSignature decodedAuthorization.claims.provider identity "authorization-signature" decodedAuthorization.signature decodedAuthorization.signedBytes
        pure decodedAuthorization.claims
      case result of
        Left failure -> respond (uploadFailureResponse failure)
        Right authorization -> next request {vault = Vault.insert state.verifiedAuthorizationKey authorization request.vault} respond
  | otherwise = next request respond

checkSignaturesAndCategories :: ServerState -> ReceivedUpload -> UploadContents -> Index -> ExceptT UploadFailure IO ()
checkSignaturesAndCategories state ReceivedUpload {uploadMetadata, signedMetadata} contents index = do
  identity <- publisherIdentity state uploadMetadata.provider index
  let checkSignature part signedFile = checkPublisherSignature uploadMetadata.provider identity part signedFile.signature signedFile.content
  checkSignature "metadata-signature" signedMetadata
  checkSignature "dar-signature" contents.dar
  forM_ contents.source (checkSignature "source-signature")
  forM_ (unacceptedCategories state.config.categories uploadMetadata.categories) $
    throwE . UploadFailure status422 . renderUnacceptedCategories

-- | Checks the version and the dependencies of the upload, and returns the
-- latest published version of the package.
checkVersionAndDependencies :: QueuedUpload -> Index -> Either UploadFailure (Maybe PackageVersion)
checkVersionAndDependencies queuedUpload index = do
  let uploadPath = queuedUploadPath queuedUpload
      version = queuedUpload.inspectedDar.version
      uploadMetadata = queuedUpload.receivedUpload.uploadMetadata
      entriesByPath = indexEntries index
      publishedVersions = Map.findWithDefault Map.empty uploadPath entriesByPath
      latestPublished = snd <$> Map.lookupMax publishedVersions
      -- Another package with the OCI repository of the upload. Its
      -- name differs from the uploaded name only in letter case.
      repositoryOwner =
        find
          (\packagePath -> packagePath /= uploadPath && darRepositoryName packagePath == darRepositoryName uploadPath)
          (Map.keys entriesByPath)
  when (Map.member version publishedVersions) . Left . UploadFailure status409 $
    "the index already contains version " <> renderVersionNumber version <> " of this package"
  forM_ repositoryOwner $ \ownerPath -> do
    let ownerName = renderPackageName ownerPath.packageName
    Left . UploadFailure status409 $
      "the index already contains the package "
        <> ownerName
        <> " of this provider, which has the same OCI repository: package names that differ only in letter case have the same repository"
  forM_ latestPublished $ \latest ->
    when (latest.version > version) . Left . UploadFailure status409 $
      "the index already contains version "
        <> renderVersionNumber latest.version
        <> " of this package, and a new version must be greater than the latest version"
  closure <-
    first (UploadFailure status422 . renderClosureErrors) $
      indexClosure
        [DependentVersion {path = uploadPath, version, dependencies = uploadMetadata.registryDependencies.elements}]
        entriesByPath
  let publishedMainPackageIds = Set.fromList [entry.mainPackageId | entry <- Map.elems publishedVersions]
  forM_ (nonEmpty (validateDarPackages PermittedDarPackages {sdkCatalog = index.sdkCatalog, manifestSdkVersion = queuedUpload.inspectedDar.manifestSdkVersion, lfVersion = queuedUpload.inspectedDar.lfVersion, declaredClosure = closure, previousMainPackageIds = publishedMainPackageIds} queuedUpload.inspectedDar.darInspection)) $
    Left . UploadFailure status422 . renderDarPackageErrors
  pure latestPublished

checkUpload :: ServerState -> QueuedUpload -> UploadContents -> Index -> ExceptT UploadFailure IO (Maybe PackageVersion)
checkUpload state queuedUpload contents index = do
  checkSignaturesAndCategories state queuedUpload.receivedUpload contents index
  except (checkVersionAndDependencies queuedUpload index)

uploadWorker :: ServerState -> IO ()
uploadWorker state =
  forever $ do
    queuedUpload <- atomically (readTBQueue state.uploadQueue)
    processQueuedUpload state queuedUpload `finally` cleanUploadPayload queuedUpload.uploadId

processQueuedUpload :: ServerState -> QueuedUpload -> IO ()
processQueuedUpload state queuedUpload@QueuedUpload {uploadId, receivedUpload = ReceivedUpload {uploadMetadata, signedMetadata, uploadFiles}, inspectedDar} = do
    let writeStatus uploadStatus =
          writeUploadStatus uploadId uploadStatus `catchAny` \exception ->
            Text.hPutStrLn stderr ("cannot write the status of upload " <> Text.pack (UUID.toString uploadId) <> ": " <> Text.pack (displayException exception))
        logInternalError exception =
          runExceptT (throwHidingDetails status500 "internal error of the registry server" (displayException exception))
    writeStatus UploadRunning
    uploadResult <- handleAny logInternalError . runExceptT $ do
      let uploadPath = queuedUploadPath queuedUpload
      -- Check the upload against a snapshot of the index.
      contents <- liftIO (readUploadContents uploadFiles)
      indexStateBeforeCommit <- liftIO (readIORef state.indexState)
      latestPublished <- checkUpload state queuedUpload contents indexStateBeforeCommit.index
      (uploadedPackage, packageFiles) <- withSystemTempDirectory "upload" $ \directory -> do
        let darPathOf version = directory </> Text.unpack (renderVersionNumber version) <> ".dar"
            darPath = darPathOf inspectedDar.version
        liftIO (copyFile uploadFiles.dar.contentPath darPath)
        packageFiles <- case uploadFiles of
          DarFiles {packageFiles} -> liftIO (traverse ByteString.readFile packageFiles)
          SourceFiles {source} -> do
            sourceContent <- liftIO (ByteString.readFile source.contentPath)
            archive <- zipArchive "the source archive" sourceContent
            let archiveFile path = LazyByteString.toStrict . Zip.fromEntry <$> Zip.findEntryByPath (Text.unpack path) archive
            maybe (throwE (UploadFailure status422 ("the source archive does not have " <> Api.licenseFileName))) pure $
              Api.packageFilesFrom archiveFile
        let uploadedPackage =
              UploadedPackage
                { metadata = uploadMetadata
                , inspectedDar
                , darSignature = uploadFiles.dar.signature
                , source = case uploadFiles of
                    SourceFiles {source, sourceDigest} -> Just PublishedSource {digest = sourceDigest, signature = source.signature}
                    DarFiles {} -> Nothing
                }
        forM_ latestPublished $ \latest -> do
          let DarDigest latestDigest = latest.darDigest
          fetchResult <-
            liftIO $ fetchVerifiedBlob state.ociServerEnvironment (darRepositoryName uploadPath) latestDigest maxDarDownloadSize
          latestDar <- either throwBlobDownloadFailure pure fetchResult
          liftIO (ByteString.writeFile (darPathOf latest.version) latestDar)
          -- coreutils timeout stops the process group, so it also stops the
          -- java process that dpm starts. It exits with 124 when it stopped
          -- dpm, and with 137 when it had to kill it.
          (exitCode, standardOutput, standardError) <-
            liftIO $
              runProgram "timeout" "timeout" "stop an upgrade check that runs too long" CaptureOutput (const True) . proc "timeout" $
              ["--kill-after=10s", show upgradeCheckTimeoutMinutes <> "m", "dpm", "upgrade-check", "--participant", darPathOf latest.version, darPath]
          when (exitCode `elem` [ExitFailure 124, ExitFailure 137]) $
            throwHidingDetails
              status503
              ("the upgrade check did not finish within " <> Text.pack (show upgradeCheckTimeoutMinutes) <> " minutes; publish the package again")
              (Text.unpack (decodeUtf8Lenient (standardOutput <> standardError)))
          case upgradeCheckResult exitCode (decodeUtf8Lenient standardOutput) of
            UpgradeCheckPassed -> pure ()
            UpgradeCheckRefused {reasons} -> throwE (UploadFailure status422 (Text.unlines (toList reasons)))
            -- If upgrade-check changes the form of its reasons, we answer
            -- 500 instead of 422 but still refuse the upload.
            UpgradeCheckDidNotRun ->
              throwHidingDetails status500 "dpm upgrade-check failed" (Text.unpack (decodeUtf8Lenient (standardOutput <> standardError)))
        pure (uploadedPackage, packageFiles)
      -- The identity sync can change the publishers' keys during these
      -- checks, so check the upload again before pushing it and adding it to
      -- the index. Only this worker adds versions, so the latest version
      -- can't change.
      modifyIndexState state $ \indexState -> do
        void (checkUpload state queuedUpload contents indexState.index)
        let indexEntryOf = packageVersionFromUpload uploadedPackage indexState.repositoryAudits
        let index = indexState.index
            packagesByPath = Map.fromList [(package.path, package) | package <- index.packages]
        currentTime <- liftIO getCurrentTime
        let artifact =
              darArtifact
                DarArtifactContents
                  { packagePath = uploadPath
                  , version = inspectedDar.version
                  , mainPackageId = inspectedDar.darInspection.mainPackageId
                  , created = currentTime
                  , dar = contents.dar
                  , packageFiles
                  , source = contents.source
                  , packageMetadata = signedMetadata
                  }
        putResult <-
          liftIO $
            Streaming.withClientM
              ( do
                  forM_ artifact.blobs $ \(blobDigest, blobContent) ->
                    uploadBlob artifact.repository blobDigest blobContent
                  putManifest artifact.repository artifact.tag artifact.manifest
              )
              state.ociServerEnvironment
              pure
        pushedManifestDigest <-
          either (throwOciRegistryFailure "the push of the DAR to the OCI registry failed") (pure . manifestDigest) putResult
        expectedManifestDigest <-
          either (throwE . UploadFailure status502 . renderManifestDigestError) pure (validateManifestDigest artifact.manifest pushedManifestDigest)
        let RepositoryName repositoryName = artifact.repository
            newEntry = indexEntryOf (repositoryName <> ":" <> artifact.tag <> "@" <> renderSha256 expectedManifestDigest) currentTime
            newPackage = Package {path = uploadPath, versions = [newEntry]}
            addVersion _ existingPackage =
              existingPackage { versions = sortOn (.version) (newEntry : existingPackage.versions) }
            newIndex =
              index
                { generatedAt = currentTime
                , packages = Map.elems (Map.insertWith addVersion uploadPath newPackage packagesByPath)
                }
        liftIO (writeIndexFile newIndex)
        pure indexState {index = newIndex}
    writeStatus $ case uploadResult of
      Right () -> UploadPublished
      Left failure -> UploadFailed failure

uploadFailureResponse :: UploadFailure -> Network.Wai.Response
uploadFailureResponse failure =
  responseLBS failure.status [(hContentType, "text/plain; charset=utf-8")] (LazyByteString.fromStrict (encodeUtf8 failure.message))

uploadFailureServerError :: UploadFailure -> ServerError
uploadFailureServerError failure =
  ServerError
    { errHTTPCode = (failure.status).statusCode
    , errReasonPhrase = ""
    , errBody = LazyByteString.fromStrict (encodeUtf8 failure.message)
    , errHeaders = [(hContentType, "text/plain; charset=utf-8")]
    }

application :: ServerState -> Application
application state =
  serveWithContext (Proxy @(Api.RegistryApi Tmp)) (uploadMultipartOptions :. EmptyContext) $
    uploadPackageHandler state :<|> uploadStatusHandler :<|> indexHandler state :<|> indexVersion1Handler state

uploadMultipartOptions :: MultipartOptions Tmp
uploadMultipartOptions =
  (defaultMultipartOptions (Proxy @Tmp))
    { generalOptions = setMaxRequestFilesSize (fromIntegral maxRequestSize) defaultParseRequestBodyOptions
    , backendOptions = defaultTmpBackendOptions {getTmpDir = pure incomingUploadsDirectoryPath}
    }

receiveUpload :: Api.UploadAuthorization -> MultipartData Tmp -> ExceptT UploadFailure IO ReceivedUpload
receiveUpload authorization multipart = do
  metadataBytes <-
    maybe (throwE (UploadFailure status400 "expected a 'metadata' field and a 'metadata-signature' field")) pure $
      inputBytes "metadata"
  uploadMetadata <-
    except $ first (UploadFailure status400 . Text.pack) (eitherDecodeStrict @Api.UploadMetadata metadataBytes)
  when (authorization.metadataDigest /= sha256Of metadataBytes) $
    throwE (UploadFailure status400 "the metadata differs from the metadata digest in the upload authorization")
  when (authorization.provider /= uploadMetadata.provider) $
    throwE (UploadFailure status400 "the provider in the metadata differs from the provider in the upload authorization")
  let armoredSignature part = except . first (UploadFailure status400) . parseArmoredSignature part
      signedFilePart part = do
        (contentPath, signatureBytes) <-
          maybe (throwE (UploadFailure status400 ("expected a '" <> part <> "' file and a '" <> part <> "-signature' file"))) pure $
            (,) <$> filePath part <*> inputBytes (part <> "-signature")
        signature <- armoredSignature (part <> "-signature") signatureBytes
        pure SignedUploadFile {contentPath, signature}
  metadataSignature <- armoredSignature "metadata-signature" =<< maybe (throwE (UploadFailure status400 "expected a 'metadata' field and a 'metadata-signature' field")) pure (inputBytes "metadata-signature")
  let signedMetadata = SignedFile {content = metadataBytes, signature = metadataSignature}
  dar <- signedFilePart "dar"
  uploadFiles <- case uploadMetadata.content of
    Api.DarUpload {fileDigests} -> do
      packageFiles <-
        maybe (throwE (UploadFailure status400 ("expected a '" <> Api.licenseFileName <> "' file"))) pure $
          Api.packageFilesFrom filePath
      -- LICENSE, README.md and CHANGELOG.md aren't signed, so check them
      -- against their digests in the signed metadata.
      packageFileContents <- liftIO (traverse ByteString.readFile packageFiles)
      when (fmap sha256Of packageFileContents /= fileDigests) $
        throwE (UploadFailure status400 "the LICENSE, README.md and CHANGELOG.md files of the upload differ from the files in the metadata")
      pure DarFiles {dar, packageFiles}
    Api.SourceUpload {sourceDigest} -> do
      source <- signedFilePart "source"
      pure SourceFiles {dar, source, sourceDigest}
  pure ReceivedUpload {uploadMetadata, signedMetadata, uploadFiles}
  where
    inputBytes name = either (const Nothing) (Just . encodeUtf8) (lookupInput name multipart)
    filePath part = either (const Nothing) (Just . fdPayload) (lookupFile part multipart)

inspectUpload :: FilePath -> ByteString -> ExceptT UploadFailure IO InspectedDar
inspectUpload darPath darContent = do
  darArchive <- zipArchive "the DAR" darContent
  manifestSdkVersion <- except (first (UploadFailure status400) (Manifest.manifestSdkVersion darArchive))
  inspectDarResult <- liftIO (inspectDar "dpm" darPath)
  darInspection <-
    case inspectDarResult of
      Right darInspection -> pure darInspection
      Left (DamlcFailed failure@ProgramNotFound {}) ->
        throwHidingDetails status500 "dpm is not available" (displayException failure)
      Left failure@(DamlcFailed ProcessFailed {}) ->
        throwHidingDetails status400 "dpm damlc inspect-dar cannot read the DAR" (displayException failure)
      Left failure@(UnexpectedOutput _) ->
        throwHidingDetails status500 "the output of dpm damlc inspect-dar does not decode" (displayException failure)
  version <-
    either (throwE . UploadFailure status422 . ("the main package of the DAR: " <>)) pure $
      parseVersionNumber darInspection.mainPackage.version
  lfVersion <-
    maybe (throwE (UploadFailure status400 ("cannot read the LF version of " <> Text.pack darInspection.mainPackage.path))) pure $
      mainDalfLfVersion darArchive darInspection
  pure InspectedDar {darInspection, version, manifestSdkVersion, lfVersion}

enqueueUpload :: ServerState -> Index -> ReceivedUpload -> InspectedDar -> ExceptT UploadFailure IO Text
enqueueUpload state index receivedUpload inspectedDar = do
  uploadId <- liftIO UUID.nextRandom
  let queuedUpload = QueuedUpload {uploadId, receivedUpload, inspectedDar}
  void (except (checkVersionAndDependencies queuedUpload index))
  -- Write the status before queueing the upload, so that it can't
  -- overwrite the worker's UploadRunning. The worker deletes the payload of
  -- a queued upload, so delete an upload that doesn't reach the queue here.
  liftIO $ mask_ $
    ( do
        persistedUploadFiles <- persistUploadFiles uploadId receivedUpload.uploadFiles
        let persistedReceivedUpload = receivedUpload {uploadFiles = persistedUploadFiles}
            persistedQueuedUpload = queuedUpload {receivedUpload = persistedReceivedUpload}
        writeUploadStatus uploadId UploadQueued
        atomically (writeTBQueue state.uploadQueue persistedQueuedUpload)
    )
      `onException` ( removePathForcibly (uploadDirectoryPath uploadId) `catchAny` \exception ->
                        Text.hPutStrLn stderr ("cannot delete upload " <> Text.pack (UUID.toString uploadId) <> ": " <> Text.pack (displayException exception))
                    )
  pure (renderRegistryUrl state.config.publicUrl <> "/v1/uploads/" <> UUID.toText uploadId)

-- | The authorization headers are in the API type for the client. The
-- handler takes the authorization that 'authorizeUpload' verified from the
-- request vault instead, so an upload that bypassed the middleware fails.
uploadPackageHandler :: ServerState -> Vault -> Text -> Text -> MultipartData Tmp -> Handler (Headers '[Servant.API.Header "Location" Text] Text)
uploadPackageHandler state requestVault _ _ multipart = Handler . withExceptT uploadFailureServerError $ do
  authorization <-
    maybe (throwHidingDetails status500 "internal error of the registry server" "authorizeUpload did not verify the upload authorization of this request") pure $
      Vault.lookup state.verifiedAuthorizationKey requestVault
  receivedUpload <- receiveUpload authorization multipart
  contents <- liftIO (readUploadContents receivedUpload.uploadFiles)
  except (checkContentDigests receivedUpload.uploadMetadata contents)
  index <- (.index) <$> liftIO (readIORef state.indexState)
  -- Check the signatures first, so that dpm damlc inspect-dar only runs on
  -- a DAR that a publisher signed.
  checkSignaturesAndCategories state receivedUpload contents index
  inspectedDar <- inspectUpload receivedUpload.uploadFiles.dar.contentPath contents.dar.content
  statusUrl <- enqueueUpload state index receivedUpload inspectedDar
  pure (addHeader statusUrl statusUrl)

uploadStatusHandler :: Text -> Handler Text
uploadStatusHandler uploadIdText = do
  -- The ID becomes a path only after it parses as a UUID, so a request can't
  -- name a file outside of the uploads directory.
  uploadStatus <- liftIO (maybe (pure Nothing) readUploadStatus (UUID.fromText uploadIdText))
  case uploadStatus of
    Just statusText -> pure statusText
    Nothing -> throwError (uploadFailureServerError (UploadFailure status404 "the registry server does not have this upload"))

indexHandler :: ServerState -> Maybe Text -> Handler (Headers '[Servant.API.Header "ETag" Text, Servant.API.Header "Cache-Control" Text] Api.IndexDocument)
indexHandler state ifNoneMatch = do
  index <- (.index) <$> liftIO (readIORef state.indexState)
  let bytes = encode index
  indexResponse ifNoneMatch bytes Api.IndexDocument {bytes, index}

indexVersion1Handler :: ServerState -> Maybe Text -> Handler (Headers '[Servant.API.Header "ETag" Text, Servant.API.Header "Cache-Control" Text] LazyByteString.ByteString)
indexVersion1Handler state ifNoneMatch = do
  index <- (.index) <$> liftIO (readIORef state.indexState)
  let bytes = encode (IndexVersion1.fromIndex index)
  indexResponse ifNoneMatch bytes bytes

-- | Answers 304 Not Modified when If-None-Match has the entity tag of the
-- encoded index.
indexResponse :: Maybe Text -> LazyByteString.ByteString -> document -> Handler (Headers '[Servant.API.Header "ETag" Text, Servant.API.Header "Cache-Control" Text] document)
indexResponse ifNoneMatch bytes document = do
  let entityTag = indexEntityTag (LazyByteString.toStrict bytes)
      -- "no-cache" does not prevent caching. It tells a cache to revalidate a
      -- stored copy with If-None-Match before it uses the copy.
      cachingHeaders = [(hETag, entityTag), (hCacheControl, "no-cache")]
      -- If-None-Match is "*" or a list of entity tags separated by commas
      -- (RFC 9110, section 13.1.2). The comparison is weak: a "W/" prefix is
      -- not significant.
      requestTags =
        [ fromMaybe requestTag (ByteString.stripPrefix "W/" requestTag)
        | requestTag <- maybe [] (map ByteString8.strip . ByteString8.split ',' . encodeUtf8) ifNoneMatch
        ]
  if "*" `elem` requestTags || entityTag `elem` requestTags
    then throwError ServerError {errHTTPCode = 304, errReasonPhrase = "", errBody = "", errHeaders = cachingHeaders}
    else pure (addHeader (decodeUtf8Lenient entityTag) (addHeader "no-cache" document))
