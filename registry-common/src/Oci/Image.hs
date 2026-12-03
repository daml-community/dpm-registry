-- | SHA-256 digests, and the types of the OCI Image Format Specification v1.1
-- (https://github.com/opencontainers/image-spec) that an artifact push uses.
module Oci.Image
  ( Digest
  , sha256Hexadecimal
  , sha256Of
  , indexEntityTag
  , MediaType (..)
  , emptyMediaType
  , manifestMediaType
  , OciContentDescriptor (..)
  , descriptorFor
  , Manifest (..)
  ) where

import Crypto.Hash (SHA256, hash)
import qualified Crypto.Hash as Hash
import Data.Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.String (IsString)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import GHC.Generics (Generic)
import Types.Shared (Sha256 (..), renderSha256)

-- | A content digest in the form @<algorithm>:<encoded>@.
type Digest = Sha256

sha256Hexadecimal :: ByteString -> Text
sha256Hexadecimal bytes = Text.pack (show (hash bytes :: Hash.Digest SHA256))

sha256Of :: ByteString -> Sha256
sha256Of bytes = Sha256 ("sha256:" <> sha256Hexadecimal bytes)

-- | The tag is the body's digest, so it stays the same across server restarts
-- and a client can compute it for its stored copy.
indexEntityTag :: ByteString -> ByteString
indexEntityTag body = "\"" <> encodeUtf8 (renderSha256 (sha256Of body)) <> "\""

-- | An IANA media type, for example @application/octet-stream@.
newtype MediaType = MediaType Text
  deriving stock (Eq, Ord, Show)
  deriving newtype (IsString, ToJSON, FromJSON)

-- | Media type of the empty descriptor. Its content is the two bytes @{}@.
-- An artifact without a configuration uses it as its config.
emptyMediaType :: MediaType
emptyMediaType = "application/vnd.oci.empty.v1+json"

manifestMediaType :: MediaType
manifestMediaType = "application/vnd.oci.image.manifest.v1+json"

-- | A reference to a blob or manifest by media type, digest and size.
data OciContentDescriptor = OciContentDescriptor
  { mediaType :: MediaType
  , digest :: Digest
  , size :: Int64
  , annotations :: Maybe (Map Text Text)
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON OciContentDescriptor where
  toJSON = genericToJSON defaultOptions { omitNothingFields = True }
  toEncoding = genericToEncoding defaultOptions { omitNothingFields = True }

-- | Fields of the specification that 'OciContentDescriptor' does not have,
-- for example @data@ or @platform@, are ignored.
instance FromJSON OciContentDescriptor where
  parseJSON = genericParseJSON defaultOptions

descriptorFor :: MediaType -> Maybe (Map Text Text) -> ByteString -> OciContentDescriptor
descriptorFor contentMediaType annotations content =
  OciContentDescriptor
    { mediaType = contentMediaType
    , digest = sha256Of content
    , size = fromIntegral (ByteString.length content)
    , annotations
    }

data Manifest = Manifest
  { artifactType :: Maybe MediaType
  , config :: OciContentDescriptor
  , layers :: NonEmpty OciContentDescriptor
  , annotations :: Maybe (Map Text Text)
  }
  deriving stock (Eq, Show)

instance ToJSON Manifest where
  toJSON manifest =
    Object $ mconcat
      [ "schemaVersion" .= (2 :: Int)
      , "mediaType" .= manifestMediaType
      , "artifactType" .?= manifest.artifactType
      , "config" .= manifest.config
      , "layers" .= manifest.layers
      , "annotations" .?= manifest.annotations
      ]

instance FromJSON Manifest where
  parseJSON = withObject "Manifest" $ \manifestObject ->
    Manifest
      <$> manifestObject .:? "artifactType"
      <*> manifestObject .: "config"
      <*> manifestObject .: "layers"
      <*> manifestObject .:? "annotations"
