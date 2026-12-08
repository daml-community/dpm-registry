-- | The clone of the identity repository in the cache of the component.
module IdentityClone
  ( defaultIdentityRepository
  , projectIdentityRepositoryUrl
  , CloneError (..)
  , syncIdentityRepository
  , readIdentityRepositoryClone
  ) where

import Control.Exception (Exception (..), handle, throwIO)
import Control.Monad (unless)
import Data.Text (Text)
import qualified Data.Text as Text
import Environment (Environment, cacheDirectory, hashedName)
import ExternalProcess (ProcessError)
import IdentityRepository (GittufCheck, RepositoryError, SyncError, canonicalRepositoryUrl, gitOutput, isRemoteRepositoryUrl, readIdentityRepository, renderRepositoryError, syncClone)
import System.Directory (doesDirectoryExist)
import System.FilePath (isAbsolute, (</>))
import Types.Audit (IdentityRepository)
import Types.Shared (CommitHash (..))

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

data CloneError
  = SyncFailed {repositoryUrl :: Text, syncError :: SyncError}
  | CloneMissing {repositoryUrl :: Text}
  | CloneUnreadable {repositoryUrl :: Text, commit :: CommitHash, repositoryError :: RepositoryError}

instance Show CloneError where
  show = displayException

instance Exception CloneError where
  displayException = Text.unpack . \case
    SyncFailed url failure -> "updating the clone of " <> url <> ": " <> Text.pack (displayException failure)
    CloneMissing url ->
      "the cache does not have a clone of the identities & audits repository " <> url <> "\n  to clone it, run `dpm registry sync`"
    CloneUnreadable {repositoryUrl, commit = CommitHash commitText, repositoryError} ->
      "the identities & audits repository " <> repositoryUrl <> " at commit " <> commitText <> ": " <> renderRepositoryError repositoryError

-- | The canonical URL, and the path of its clone in the cache.
--
-- All projects with the same URL share one clone. Unlike the directory of the
-- registry index, the name of the clone does not have a host name, because a
-- URL can be an scp-like address or a local path.
cloneOf :: Environment -> Text -> IO (Text, FilePath)
cloneOf environment configuredUrl = do
  -- Projects that spell the path of one local repository differently get the
  -- same URL.
  url <- canonicalRepositoryUrl configuredUrl
  pure (url, cacheDirectory environment </> ("identity-repository-" <> hashedName url))

-- | Updates the clone of the identity repository at a URL in the cache, and
-- returns the path of the clone and its commit. Throws a 'CloneError'.
syncIdentityRepository :: Environment -> GittufCheck -> Text -> IO (FilePath, CommitHash)
syncIdentityRepository environment gittufCheck configuredUrl = do
  (url, clonePath) <- cloneOf environment configuredUrl
  commit <- handle (throwIO . SyncFailed url) (syncClone gittufCheck clonePath url)
  pure (clonePath, commit)

-- | Reads the clone that 'syncIdentityRepository' stored, without fetching.
-- Throws a 'CloneError'.
readIdentityRepositoryClone :: Environment -> Text -> IO (CommitHash, IdentityRepository)
readIdentityRepositoryClone environment configuredUrl = do
  (url, clonePath) <- cloneOf environment configuredUrl
  cloneExists <- doesDirectoryExist clonePath
  unless cloneExists (throwIO (CloneMissing url))
  -- A first sync that failed leaves a repository without a commit.
  commit <- handle (\(_ :: ProcessError) -> throwIO (CloneMissing url)) (CommitHash <$> gitOutput clonePath ["rev-parse", "HEAD"])
  repository <- either (throwIO . CloneUnreadable url commit) pure =<< readIdentityRepository clonePath
  pure (commit, repository)
