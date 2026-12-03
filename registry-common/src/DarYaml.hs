-- | dar.yaml, the file in a DAR's OCI artifact that dpm reads after a pull to
-- find the DAR in the artifact's directory.
module DarYaml
  ( DarYaml (..)
  , encodeDarYaml
  , decodeDarYaml
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Yaml as Yaml
import Types.Shared (PackageId)

data DarYaml = DarYaml
  { darPath :: FilePath
    -- ^ Relative to the artifact's directory.
  , mainPackageId :: PackageId
  }
  deriving stock (Eq, Show)

instance ToJSON DarYaml where
  toJSON darYaml =
    object
      [ "apiVersion" .= ("digitalasset.com/v1" :: Text)
      , "kind" .= ("Dar" :: Text)
      , "spec" .= object ["dars" .= [object ["path" .= darYaml.darPath, "main-package-id" .= darYaml.mainPackageId]]]
      ]

instance FromJSON DarYaml where
  parseJSON = withObject "dar.yaml" $ \fields -> do
    spec <- fields .: "spec"
    dars <- spec .: "dars"
    case dars of
      dar : _ -> DarYaml <$> dar .: "path" <*> dar .: "main-package-id"
      [] -> fail "spec.dars is empty"

encodeDarYaml :: DarYaml -> ByteString
encodeDarYaml = Yaml.encode

decodeDarYaml :: ByteString -> Either Text DarYaml
decodeDarYaml = first (Text.pack . Yaml.prettyPrintParseException) . Yaml.decodeEither'
