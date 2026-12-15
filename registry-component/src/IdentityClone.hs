-- | The clone of the identity repository in the cache of the component.
module IdentityClone
  ( defaultIdentityRepository
  , projectIdentityRepositoryUrl
  , CloneError (..)
  , syncIdentityRepository
  , readIdentityRepositoryClone
  , readIdentityRepositoryRevision
  ) where

import Control.Exception (Exception (..), finally, handle, throwIO)
import Control.Monad (unless, void, when)
import Data.Foldable (for_)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Environment (Environment, cacheDirectory, hashedName)
import ExternalProcess (OutputMode (..), ProcessError, runProgram)
import IdentityRepository (GittufCheck (..), RepositoryError, RepositoryWithFailures (..), SyncError, canonicalRepositoryUrl, gitOutput, isRemoteRepositoryUrl, readIdentityRepository, renderRepositoryError, syncClone)
import System.Directory (doesDirectoryExist)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, (</>))
import System.IO (stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed (proc, setWorkingDir)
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
  | RevisionUnknown {repositoryUrl :: Text, revision :: Text}
  | RevisionNotVerified {repositoryUrl :: Text, revision :: Text}

instance Show CloneError where
  show = displayException

instance Exception CloneError where
  displayException = Text.unpack . \case
    SyncFailed url failure -> "updating the clone of " <> url <> ": " <> Text.pack (displayException failure)
    CloneMissing url ->
      "the cache does not have a clone of the identities & audits repository " <> url <> "\n  to clone it, run `dpm registry sync`"
    CloneUnreadable {repositoryUrl, commit = CommitHash commitText, repositoryError} ->
      "the identities & audits repository " <> repositoryUrl <> " at commit " <> commitText <> ": " <> renderRepositoryError repositoryError
    RevisionUnknown {repositoryUrl, revision} ->
      "the identities & audits repository " <> repositoryUrl <> " does not have the commit " <> revision
    RevisionNotVerified {repositoryUrl, revision} ->
      "the commit "
        <> revision
        <> " is not in the history of the default branch of "
        <> repositoryUrl
        <> ", so the gittuf check does not cover it"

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
  repository <- repositoryAfterWarnings url =<< either (throwIO . CloneUnreadable url commit) pure =<< readIdentityRepository clonePath
  pure (commit, repository)

-- | Reads the identities & audits repository at a revision of the clone that
-- 'syncIdentityRepository' stored. Throws a 'CloneError'.
--
-- With 'VerifyGittuf', the revision has to be an ancestor of the tip that the
-- sync checked: gittuf verify-ref checks every entry of the reference state
-- log, so every commit in the tip's history was pushed under the policy.
--
-- The revision is read in a temporary worktree, because the other commands
-- read the clone's checkout and have to keep getting the tip.
readIdentityRepositoryRevision :: Environment -> GittufCheck -> Text -> Text -> IO (CommitHash, IdentityRepository)
readIdentityRepositoryRevision environment gittufCheck configuredUrl revision = do
  (url, clonePath) <- cloneOf environment configuredUrl
  let git arguments = gitOutput clonePath arguments
  commitText <-
    handle (\(_ :: ProcessError) -> throwIO (RevisionUnknown url revision)) $
      git ["rev-parse", "--verify", "--end-of-options", Text.unpack revision <> "^{commit}"]
  when (gittufCheck == VerifyGittuf) $ do
    (isAncestor, _, _) <-
      runProgram "git" "git merge-base --is-ancestor" "check the revision of the identities & audits repository" CaptureOutput (`elem` [ExitSuccess, ExitFailure 1]) $
        setWorkingDir clonePath (proc "git" ["merge-base", "--is-ancestor", Text.unpack commitText, "HEAD"])
    when (isAncestor /= ExitSuccess) (throwIO (RevisionNotVerified url revision))
  let commit = CommitHash commitText
  withSystemTempDirectory "identity-repository-revision" $ \directory -> do
    let worktree = directory </> "worktree"
    -- A worktree of an earlier run that didn't finish stays registered.
    void (git ["worktree", "prune"])
    void (git ["worktree", "add", "--quiet", "--detach", worktree, Text.unpack commitText])
    repository <- readIdentityRepository worktree `finally` git ["worktree", "remove", "--force", worktree]
    (commit,) <$> (repositoryAfterWarnings url =<< either (throwIO . CloneUnreadable url commit) pure repository)

-- | Prints the identities and reports that the read skipped, and returns the
-- repository.
repositoryAfterWarnings :: Text -> RepositoryWithFailures -> IO IdentityRepository
repositoryAfterWarnings url RepositoryWithFailures {repository, failures} = do
  for_ failures $ \failure ->
    Text.hPutStrLn stderr ("Warning: skipped in the identities & audits repository " <> url <> ": " <> renderRepositoryError failure)
  pure repository
