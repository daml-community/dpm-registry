{-# LANGUAGE DerivingVia #-}

module Types.Api
  ( UploadMetadataFields (..)
  , UploadMetadata (..)
  , UploadAuthorization (..)
  , UploadContent (..)
  , UploadPayload (..)
  , PackageFiles (..)
  , licenseFileName
  , readmeFileName
  , changelogFileName
  , packageFilesFrom
  , namedPackageFiles
  , RegistryApi
  , AuthorizationHeader
  , AuthorizationSignatureHeader
  , IndexJson
  , IndexJsonVersion1
  , IndexDocument (..)
  ) where

import Data.Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Set (Set)
import Data.Text (Text)
import Data.Time (UTCTime)
import GHC.Generics (Generic)
import Servant.API
import Servant.Multipart.API
import Types.Shared
import Types.Index (DistinctPaths, Index, RegistryDependencies, RegistryDependency (..))

-- | The metadata that a publisher supplies before the DAR and payload digests
-- are added.
data UploadMetadataFields = UploadMetadataFields
  { provider :: IdentityName
  , description :: Text
  , sourceRepository :: Maybe Text
  , homepage :: Maybe Text
  , categories :: Set Category
  , registryDependencies :: RegistryDependencies
  , statedBuildVersions :: StatedBuildVersions
  }
  deriving stock (Generic, Show)

-- | The part of an upload that the DAR does not contain. Its signature covers
-- the files of the upload through their digests.
data UploadMetadata = UploadMetadata
  { provider :: IdentityName
  , description :: Text
  , sourceRepository :: Maybe Text
  , homepage :: Maybe Text
  , categories :: Set Category
  , registryDependencies :: DistinctPaths RegistryDependency
  , darDigest :: DarDigest
  , statedBuildVersions :: StatedBuildVersions
  , content :: UploadContent
  }
  deriving stock (Generic, Show)
  deriving (FromJSON, ToJSON) via WithJsonOptions UploadMetadata

-- | A publisher's authorization to upload the metadata with this digest.
-- The JSON bytes are signed with the publisher's active key. Their @kind@
-- field keeps the signature from being valid as another signed document.
data UploadAuthorization = UploadAuthorization
  { provider :: IdentityName
  , expiresAt :: UTCTime
  , metadataDigest :: Sha256
  }
  deriving stock (Generic, Eq, Show)

uploadAuthorizationOptions :: Options
uploadAuthorizationOptions = (taggedSumOptions "kind") {constructorTagModifier = const "dpm-registry-upload-authorization"}

instance ToJSON UploadAuthorization where
  toJSON = genericToJSON uploadAuthorizationOptions
  toEncoding = genericToEncoding uploadAuthorizationOptions

instance FromJSON UploadAuthorization where
  parseJSON = genericParseJSON uploadAuthorizationOptions

data UploadContent
  = SourceUpload {sourceDigest :: SourceDigest}
  | DarUpload {fileDigests :: PackageFiles Sha256}
  deriving stock (Generic, Eq, Show)

data UploadPayload
  = SourcePayload ByteString
  | DarPayload (PackageFiles ByteString)
  deriving stock (Generic, Eq, Show)

instance ToJSON UploadContent where
  toJSON = genericToJSON (taggedSumOptions "kind")
  toEncoding = genericToEncoding (taggedSumOptions "kind")

instance FromJSON UploadContent where
  parseJSON = genericParseJSON (taggedSumOptions "kind")

data PackageFiles a = PackageFiles
  { license :: a
  , readme :: Maybe a
  , changelog :: Maybe a
  }
  deriving stock (Generic, Eq, Show, Functor, Foldable, Traversable)

deriving via WithJsonOptions (PackageFiles a) instance (FromJSON a) => FromJSON (PackageFiles a)
deriving via WithJsonOptions (PackageFiles a) instance (ToJSON a) => ToJSON (PackageFiles a)

licenseFileName, readmeFileName, changelogFileName :: Text
licenseFileName = "LICENSE"
readmeFileName = "README.md"
changelogFileName = "CHANGELOG.md"

-- | The package files with these names, or 'Nothing' when LICENSE is
-- missing.
packageFilesFrom :: (Text -> Maybe a) -> Maybe (PackageFiles a)
packageFilesFrom file = do
  license <- file licenseFileName
  pure PackageFiles {license, readme = file readmeFileName, changelog = file changelogFileName}

namedPackageFiles :: PackageFiles a -> [(Text, a)]
namedPackageFiles files =
  (licenseFileName, files.license)
    : [(name, content) | (name, Just content) <- [(readmeFileName, files.readme), (changelogFileName, files.changelog)]]

-- | The registry server's upload, upload-status and index routes. The server
-- keeps uploaded files in temporary files, and the client sends them from
-- memory. The server's upload handler reads the verified authorization from
-- the request vault, and the client ignores the vault.
type RegistryApi multipartBackend =
  "v1" :> "packages"
    :> Vault
    :> Header' '[Required] AuthorizationHeader Text
    :> Header' '[Required] AuthorizationSignatureHeader Text
    :> MultipartForm multipartBackend (MultipartData multipartBackend)
    :> PostAccepted '[PlainText] (Headers '[Header "Location" Text] Text)
    :<|> "v1" :> "uploads" :> Capture "upload-id" Text :> Get '[PlainText] Text
    :<|> "v2" :> "index" :> Header "If-None-Match" Text :> Get '[IndexJson] (Headers '[Header "ETag" Text, Header "Cache-Control" Text] IndexDocument)
    -- The 'Types.Index.Version1.Index' for plugins built before /v2/index.
    :<|> "v1" :> "index" :> Header "If-None-Match" Text :> Get '[IndexJsonVersion1] (Headers '[Header "ETag" Text, Header "Cache-Control" Text] LazyByteString.ByteString)

type AuthorizationHeader = "X-DPM-Upload-Authorization"

type AuthorizationSignatureHeader = "X-DPM-Upload-Authorization-Signature"

data IndexJson

instance Accept IndexJson where
  contentType _ = "application/vnd.daml.registry.index.v2+json"

data IndexJsonVersion1

instance Accept IndexJsonVersion1 where
  contentType _ = "application/vnd.daml.registry.index.v0+json"

instance MimeRender IndexJsonVersion1 LazyByteString.ByteString where
  mimeRender _ = id

instance MimeUnrender IndexJsonVersion1 LazyByteString.ByteString where
  mimeUnrender _ = Right

-- | An index and the exact JSON bytes that represent it. Keeping the bytes
-- lets a client use the same entity tag as the server on its next request.
data IndexDocument = IndexDocument
  { bytes :: LazyByteString.ByteString
  , index :: Index
  }

instance MimeRender IndexJson IndexDocument where
  mimeRender _ = (.bytes)

instance MimeUnrender IndexJson IndexDocument where
  mimeUnrender _ bytes = IndexDocument bytes <$> eitherDecode bytes
