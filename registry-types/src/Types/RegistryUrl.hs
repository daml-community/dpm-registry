{-# LANGUAGE DerivingVia #-}

module Types.RegistryUrl
  ( RegistryUrl
  , renderRegistryUrl
  , registryHostName
  , parseRegistryUrl
  , defaultRegistryUrl
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..))
import Data.Char (toLower)
import Data.List (dropWhileEnd)
import Data.Text (Text)
import qualified Data.Text as Text
import Network.URI (URI (..), URIAuth (..), parseAbsoluteURI)
import Types.Shared (AsJsonString (..), JsonString (..))

-- | An http or https URL of a registry server. The host is in lowercase and the
-- path does not end with @/@, so that the URLs of one server give one cache
-- directory.
data RegistryUrl = RegistryUrl
  { scheme :: Text
  , authority :: Text
    -- ^ The user information, the host and the port.
  , hostName :: Text
  , path :: Text
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via AsJsonString RegistryUrl

instance JsonString RegistryUrl where
  renderJsonString = renderRegistryUrl
  parseJsonString = parseRegistryUrl

renderRegistryUrl :: RegistryUrl -> Text
renderRegistryUrl url = url.scheme <> "://" <> url.authority <> url.path

registryHostName :: RegistryUrl -> Text
registryHostName url = url.hostName

defaultRegistryUrl :: RegistryUrl
defaultRegistryUrl = RegistryUrl {scheme = "https", authority = "registry.canton.obsidian.systems", hostName = "registry.canton.obsidian.systems", path = ""}

parseRegistryUrl :: Text -> Either Text RegistryUrl
parseRegistryUrl text =
  case parseAbsoluteURI (Text.unpack text) of
    Nothing -> invalid "the URL must be an absolute URL"
    Just uri
      | map toLower (uriScheme uri) `notElem` ["http:", "https:"] -> invalid "the scheme must be http or https"
      | not (null (uriQuery uri) && null (uriFragment uri)) -> invalid "the URL must not have a query or a fragment"
      | Just authority <- uriAuthority uri, not (null (uriRegName authority)) ->
          let hostName = Text.toLower (Text.pack (uriRegName authority))
           in Right
                RegistryUrl
                  { scheme = Text.pack (map toLower (init (uriScheme uri)))
                  , authority = Text.pack (uriUserInfo authority) <> hostName <> Text.pack (uriPort authority)
                  , hostName
                  , path = Text.pack (dropWhileEnd (== '/') (uriPath uri))
                  }
      | otherwise -> invalid "the URL must have a host"
  where
    invalid requirement = Left ("invalid registry URL " <> text <> ": " <> requirement)
