-- | The index of a registry server, and the copy of it in the cache.
module RegistryIndex
  ( IndexError (..)
  , ServerError (..)
  , renderClientError
  , newRegistryManager
  , runRegistryRequest
  , uploadPackageRequest
  , IndexSync (..)
  , indexPath
  , syncRegistryIndex
  , readRegistryIndex
  , versionsByOciReference
  , indexSyncHint
  ) where

import Control.Exception (Exception (..), fromException, throwIO)
import Control.Monad.Except (catchError, throwError)
import Data.Aeson (eitherDecodeStrict)
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Proxy (Proxy (..))
import Servant.API (Header, Headers, (:<|>) (..))
import Servant.API.ResponseHeaders (getResponse)
import Servant.Client (ClientError (..), ClientM, client, mkClientEnv, parseBaseUrl, runClientM)
import Servant.Client.Core.Response (responseBody, responseStatusCode)
import Servant.Multipart (Mem, MultipartData)
import Servant.Multipart.Client ()
import Types.Api (IndexDocument (..), RegistryApi)
import Types.RegistryUrl (RegistryUrl, registryHostName, renderRegistryUrl)
import Environment (Environment, cacheDirectory, hashedName)
import GHC.IO.Exception (ioe_description)
import Network.HTTP.Client
  ( HttpException (..)
  , HttpExceptionContent (ConnectionFailure, ConnectionTimeout, InternalException, ResponseTimeout)
  , Manager
  , managerResponseTimeout
  , responseTimeoutMicro
  )
import Network.HTTP.Client.TLS (newTlsManagerWith, tlsManagerSettings)
import Network.HTTP.Types (Status (..))
import Oci.Image (indexEntityTag)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import Files (readFileIfExists)
import Types.Index (Index (..), OciReference, Package (..), PackagePath, PackageVersion (..))
import UnliftIO.IO.File (writeBinaryFileDurableAtomic)

data IndexError
  = NoCachedIndex RegistryUrl
  | InvalidCachedIndex {cachedIndexPath :: FilePath, decodeError :: Text}

instance Show IndexError where
  show = displayException

instance Exception IndexError where
  displayException = Text.unpack . \case
    NoCachedIndex url -> "there is no registry index for " <> renderRegistryUrl url <> "\n  to download it, run `dpm registry sync`"
    InvalidCachedIndex {cachedIndexPath, decodeError} -> Text.pack cachedIndexPath <> ": " <> decodeError

indexSyncHint :: Text
indexSyncHint = "\n  to update the index, run `dpm registry sync`"

-- | A request to the registry server that failed.
data ServerError
  = UnexpectedStatus
      { methodAndUrl :: Text
      , statusCode :: Int
      , reasonPhrase :: Text
      , body :: Text
        -- ^ The registry server writes its error message to the body.
      }
  | RequestFailed {registryUrl :: RegistryUrl, methodAndUrl :: Text, clientError :: ClientError}

instance Show ServerError where
  show = displayException

instance Exception ServerError where
  displayException = Text.unpack . \case
    UnexpectedStatus {methodAndUrl, statusCode, reasonPhrase, body} ->
      methodAndUrl <> ": " <> Text.pack (show statusCode) <> " " <> reasonPhrase <> if Text.null body then "" else ": " <> body
    RequestFailed {registryUrl, methodAndUrl, clientError} ->
      renderClientError ("the registry server at " <> renderRegistryUrl registryUrl) methodAndUrl clientError

-- | Renders a failed request to the server of @serverDescription@, such as
-- "the OCI registry at http://localhost:5000". A failure response isn't
-- rendered with ClientError's show, since that contains the whole request and
-- response.
renderClientError :: Text -> Text -> ClientError -> Text
renderClientError serverDescription methodAndUrl = \case
  FailureResponse _ response ->
    methodAndUrl
      <> ": "
      <> Text.pack (show (responseStatusCode response).statusCode)
      <> " "
      <> decodeUtf8Lenient (responseStatusCode response).statusMessage
      <> case Text.strip (decodeUtf8Lenient (LazyByteString.toStrict (responseBody response))) of
        "" -> ""
        body -> ": " <> body
  ConnectionError exception ->
    case fromException exception of
      Just httpException -> displayHttpException serverDescription methodAndUrl httpException
      Nothing -> methodAndUrl <> ": " <> Text.pack (displayException exception)
  DecodeFailure decodeError _ -> methodAndUrl <> ": " <> decodeError
  other -> methodAndUrl <> ": " <> Text.pack (show other)

-- HttpException doesn't define displayException, and its show contains the
-- whole request.
displayHttpException :: Text -> Text -> HttpException -> Text
displayHttpException serverDescription methodAndUrl httpException =
  let unreachable reason = "cannot reach " <> serverDescription <> " (" <> reason <> ")"
   in case httpException of
        HttpExceptionRequest _ (ConnectionFailure cause) ->
          unreachable (maybe (Text.pack (displayException cause)) (Text.pack . ioe_description) (fromException cause))
        HttpExceptionRequest _ ConnectionTimeout -> unreachable "the connection timed out"
        HttpExceptionRequest _ ResponseTimeout ->
          serverDescription
            <> " did not respond within "
            <> Text.pack (show registryResponseTimeoutSeconds)
            <> " seconds"
        HttpExceptionRequest _ (InternalException cause) -> methodAndUrl <> ": " <> Text.pack (displayException cause)
        HttpExceptionRequest _ content -> methodAndUrl <> ": " <> Text.pack (show content)
        InvalidUrlException url reason -> "the URL " <> Text.pack url <> " is not valid: " <> Text.pack reason

registryResponseTimeoutSeconds :: Int
registryResponseTimeoutSeconds = 30

newRegistryManager :: IO Manager
newRegistryManager = newTlsManagerWith tlsManagerSettings {managerResponseTimeout = responseTimeoutMicro (registryResponseTimeoutSeconds * 1000000)}

-- | Throws a 'ServerError' when the request fails.
runRegistryRequest :: Manager -> RegistryUrl -> Text -> ClientM a -> IO a
runRegistryRequest manager registryUrl methodAndUrl action = do
  clientEnv <- mkClientEnv manager <$> parseBaseUrl (Text.unpack (renderRegistryUrl registryUrl))
  result <- runClientM action clientEnv
  case result of
    Left (FailureResponse _ response) ->
      throwIO
        UnexpectedStatus
          { methodAndUrl
          , statusCode = (responseStatusCode response).statusCode
          , reasonPhrase = decodeUtf8Lenient (responseStatusCode response).statusMessage
          , body = Text.strip (decodeUtf8Lenient (LazyByteString.toStrict (responseBody response)))
          }
    Left clientError -> throwIO RequestFailed {registryUrl, methodAndUrl, clientError}
    Right answer -> pure answer

uploadPackageRequest :: Text -> Text -> (LazyByteString.ByteString, MultipartData Mem) -> ClientM (Headers '[Header "Location" Text] Text)
indexRequest :: Maybe Text -> ClientM (Headers '[Header "ETag" Text, Header "Cache-Control" Text] IndexDocument)
uploadPackageRequest :<|> _ :<|> indexRequest :<|> _ = client (Proxy @(RegistryApi Mem))

-- | The path of the cached index of the registry server at a URL. Each
-- registry server has its own cache directory, whose name has the host name
-- and the hash of the URL, so that two servers on one host get two
-- directories.
indexPath :: Environment -> RegistryUrl -> FilePath
indexPath environment url =
  cacheDirectory environment </> (Text.unpack (registryHostName url) <> "-" <> hashedName (renderRegistryUrl url)) </> "index.json"

data IndexSync = IndexUpToDate | IndexDownloaded
  deriving stock (Eq, Show)

-- | Stores the index of the registry server in the cache, unless the stored
-- index is up to date. Throws a 'ServerError'.
syncRegistryIndex :: Environment -> RegistryUrl -> IO IndexSync
syncRegistryIndex environment url = do
  let path = indexPath environment url
  storedIndex <- readFileIfExists path
  manager <- newRegistryManager
  -- When the entity tag of the stored index matches, the server responds with
  -- 304 Not Modified and without a body.
  let entityTag = decodeUtf8Lenient . indexEntityTag <$> storedIndex
      methodAndUrl = "GET " <> renderRegistryUrl url <> "/v2/index"
      changedIndexRequest =
        (Just <$> indexRequest entityTag) `catchError` \case
          FailureResponse _ response | (responseStatusCode response).statusCode == 304 -> pure Nothing
          clientError -> throwError clientError
  changedIndex <- runRegistryRequest manager url methodAndUrl changedIndexRequest
  case changedIndex of
    Nothing -> pure IndexUpToDate
    Just document -> do
      createDirectoryIfMissing True (takeDirectory path)
      writeBinaryFileDurableAtomic path (LazyByteString.toStrict document.getResponse.bytes)
      pure IndexDownloaded

-- | Reads the index that 'syncRegistryIndex' stored. Throws an 'IndexError'.
readRegistryIndex :: Environment -> RegistryUrl -> IO Index
readRegistryIndex environment url = do
  let path = indexPath environment url
  content <- readFileIfExists path
  case content of
    Nothing -> throwIO (NoCachedIndex url)
    Just bytes -> either (throwIO . InvalidCachedIndex path . Text.pack) pure (eitherDecodeStrict bytes)

versionsByOciReference :: Index -> Map OciReference (PackagePath, PackageVersion)
versionsByOciReference index =
  Map.fromList
    [ (version.ociReference, (package.path, version))
    | package <- index.packages
    , version <- package.versions
    ]
