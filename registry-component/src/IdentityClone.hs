-- | The clone of the identity repository in the cache of the component.
module IdentityClone
  ( defaultIdentityRepository
  , projectIdentityRepositoryUrl
  , CloneError (..)
  , syncIdentityRepository
  ) where

import Control.Exception (Exception (..), handle, throwIO)
import Data.Text (Text)
import qualified Data.Text as Text
import Environment (Environment, cacheDirectory, hashedName)
import IdentityRepository (GittufCheck, SyncError, canonicalRepositoryUrl, isRemoteRepositoryUrl, syncClone)
import System.FilePath (isAbsolute, (</>))
import Types.Shared (CommitHash)

defaultIdentityRepository :: Text
defaultIdentityRepository = "https://github.com/daml-community/dpm-identity.git"

-- | The URL of the identity repository: registry.identity-repository of
-- daml.yaml, or 'defaultIdentityRepository'. A relative local path in
-- daml.yaml is relative to the directory of the project.
projectIdentityRepositoryUrl :: FilePath -> Maybe Text -> Text
projectIdentityRepositoryUrl projectDirectory = \case
  Nothing -> defaultIdentityRepository
  Just url
    | isRemoteRepositoryUrl url || isAbsolute (Text.unpack url) -> url
    | otherwise -> Text.pack (projectDirectory </> Text.unpack url)

data CloneError = SyncFailed {repositoryUrl :: Text, syncError :: SyncError}

instance Show CloneError where
  show = displayException

instance Exception CloneError where
  displayException = Text.unpack . \(SyncFailed url failure) ->
    "updating the clone of " <> url <> ": " <> Text.pack (displayException failure)

-- | Updates the clone of the identity repository at a URL in the cache, and
-- returns the path of the clone and its commit. Throws a 'CloneError'.
--
-- All projects with the same URL share one clone. Unlike the directory of the
-- registry index, the name of the clone does not have a host name, because a
-- URL can be an scp-like address or a local path.
syncIdentityRepository :: Environment -> GittufCheck -> Text -> IO (FilePath, CommitHash)
syncIdentityRepository environment gittufCheck configuredUrl = do
  -- Projects that spell the path of one local repository differently get the
  -- same URL.
  url <- canonicalRepositoryUrl configuredUrl
  let clonePath = cacheDirectory environment </> ("identity-repository-" <> hashedName url)
  commit <- handle (throwIO . SyncFailed url) (syncClone gittufCheck clonePath url)
  pure (clonePath, commit)
