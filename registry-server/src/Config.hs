module Config
  ( Config (..)
  , OciRegistryAuthentication (..)
  ) where

import Control.Monad (when)
import Data.Aeson (FromJSON (parseJSON), Options (rejectUnknownFields), genericParseJSON)
import Data.Foldable (for_)
import Data.Set (Set)
import Data.Text (Text)
import Data.Word (Word16)
import GHC.Generics (Generic)
import SdkCatalog (SdkCatalog)
import Types.Index (OciRegistry)
import Types.RegistryUrl (RegistryUrl)
import Types.Shared (Category, IdentityName, strictJsonOptions, taggedSumOptions)

data Config = Config
  { ociRegistry :: OciRegistry
  , sdkCatalog :: SdkCatalog
  , ociRegistryAuthentication :: Maybe OciRegistryAuthentication
    -- ^ With 'Nothing', the requests to the OCI registry do not have
    -- credentials.
  , identityRepositoryFetchUrl :: Text
  , identityRepositoryPublicUrl :: Text
    -- ^ The credential-free clone URL published in the index.
  , publishers :: Set IdentityName
    -- ^ Each publisher must have an identity in the identity repository.
  , categories :: Set Category
  , identitySyncIntervalSeconds :: Maybe Int
    -- ^ How often, in seconds, the server syncs the identity repository after
    -- startup. With 'Nothing', the server syncs it only at startup.
  , port :: Maybe Word16
    -- ^ With 'Nothing', the server listens on port 8080.
  , publicUrl :: RegistryUrl
  }
  deriving stock (Generic, Show)

instance FromJSON Config where
  parseJSON value = do
    config <- genericParseJSON strictJsonOptions value
    for_ config.identitySyncIntervalSeconds $ \seconds ->
      when (seconds <= 0) $
        fail ("identity-sync-interval-seconds must be a positive number of seconds, got " <> show seconds)
    pure config

data OciRegistryAuthentication
  = Basic {username :: Text, passwordFile :: FilePath}
    -- ^ The server reads the password from @passwordFile@ at startup, so the
    -- config file does not contain the password.
  deriving stock (Generic, Eq, Show)

instance FromJSON OciRegistryAuthentication where
  parseJSON = genericParseJSON (taggedSumOptions "method") {rejectUnknownFields = True}
