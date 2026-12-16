-- | Updating and reading a clone of the identity repository.
module IdentityRepository
  ( RepositoryError (..)
  , RepositoryWithFailures (..)
  , renderRepositoryError
  , GittufCheck (..)
  , SyncError (..)
  , canonicalRepositoryUrl
  , isRemoteRepositoryUrl
  , syncClone
  , gitOutput
  , readIdentityRepository
  ) where

import Control.Exception (Exception (..), IOException, handle, throwIO, try)
import Control.Monad (unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Bifunctor (first)
import Data.Aeson (FromJSON, eitherDecodeStrict)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import Data.Either (partitionEithers)
import Data.Foldable (for_)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import qualified Data.Text.Read as Text.Read
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Traversable (for)
import ExternalProcess (OutputMode (..), ProcessError (..), runProgram)
import Network.URI (isURI)
import Signature (SignatureError, primaryKeyFingerprints, renderSignatureError, verifySignature)
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process.Typed (proc, setWorkingDir)
import Types.Audit
import Types.Identity
import Types.Shared (ArmoredSignature (..), CommitHash (..), DarDigest, IdentityName, parseIdentityName, parsePublicKey, renderIdentityName)

data RepositoryError
  = NotADirectory {path :: FilePath}
  | UnexpectedDirectory {path :: FilePath}
  | CannotRead {path :: FilePath, message :: Text}
  | InvalidDocument {path :: FilePath, message :: Text}
  | InvalidDirectoryName {path :: FilePath, message :: Text}
  | NotOneKey {path :: FilePath, count :: Int}
    -- ^ A @key.asc@ that does not hold exactly one primary key.
  | OtherKeyInKeyFile {path :: FilePath, fingerprint :: Text}
    -- ^ A @key.asc@ whose key has another fingerprint than the name of its
    -- directory.
  | MoreThanOneActiveKey {path :: FilePath, fingerprints :: [Fingerprint]}
  | MissingSignature {path :: FilePath}
  | UnknownAuditor {path :: FilePath, auditor :: IdentityName}
  | UnknownAuditorKey {path :: FilePath, auditor :: IdentityName, keyFingerprint :: Fingerprint}
  | SignatureRejected {path :: FilePath, signatureError :: SignatureError}
  | RevocationNotCommitted {path :: FilePath}
  | AuditIdMismatch
      { revocationPath :: FilePath
      , revocationAuditId :: AuditId
      , reportPath :: FilePath
      , reportAuditId :: AuditId
      }
  | UnexpectedFile {path :: FilePath}
  | CommandFailed {processError :: ProcessError}
    -- ^ git or gpg failed.

instance Show RepositoryError where
  show = displayException

instance Exception RepositoryError where
  displayException = Text.unpack . renderRepositoryError

renderRepositoryError :: RepositoryError -> Text
renderRepositoryError = \case
  NotADirectory path -> Text.pack path <> " is not a directory"
  UnexpectedDirectory path -> Text.pack path <> " is a directory"
  CannotRead path message -> Text.pack path <> ": " <> message
  InvalidDocument path message -> Text.pack path <> ": " <> message
  InvalidDirectoryName path message -> Text.pack path <> ": " <> message
  NotOneKey path count -> Text.pack path <> " has " <> Text.pack (show count) <> " keys and must have one"
  OtherKeyInKeyFile path fingerprint ->
    "the key in " <> Text.pack path <> " is " <> fingerprint <> ", which is not the name of its directory"
  MoreThanOneActiveKey path fingerprints ->
    Text.pack path
      <> " has more than one key without a revoke.json: "
      <> Text.intercalate ", " [text | Fingerprint text <- fingerprints]
  MissingSignature path -> Text.pack path <> " does not have the signature " <> Text.pack path <> ".sig"
  UnknownAuditor path auditor -> Text.pack path <> ": the auditor " <> renderIdentityName auditor <> " is not an identity"
  UnknownAuditorKey path auditor (Fingerprint fingerprint) ->
    Text.pack path <> ": the identity " <> renderIdentityName auditor <> " does not have the key " <> fingerprint
  SignatureRejected path signatureError -> Text.pack path <> ": " <> renderSignatureError "the auditor's key" signatureError
  RevocationNotCommitted path -> Text.pack path <> " is not committed"
  AuditIdMismatch revocationPath (AuditId revocationId) reportPath (AuditId reportId) ->
    Text.pack revocationPath
      <> ": the audit-id "
      <> revocationId
      <> " does not match the audit-id "
      <> reportId
      <> " of "
      <> Text.pack reportPath
  UnexpectedFile path -> Text.pack path <> " is not an audit report, an audit revocation or the signature of one"
  CommandFailed failure -> Text.pack (displayException failure)

auditsRoot :: FilePath
auditsRoot = "audits/dars"

newtype Clone = Clone FilePath

type Reading = ExceptT RepositoryError IO

onDisk :: Clone -> FilePath -> FilePath
onDisk (Clone clonePath) path = clonePath </> path

-- | Whether 'syncClone' checks the default branch against the gittuf policy of
-- the repository.
data GittufCheck = VerifyGittuf | SkipGittuf
  deriving stock (Eq, Show)

data SyncError
  = GitFailed ProcessError
  | GittufRefRewritten { clonePath :: FilePath, cloneGittufRef :: Text }
  | GittufNotFound ProcessError
  | GittufRejected ProcessError
    -- ^ gittuf verify-ref failed.

instance Show SyncError where
  show = displayException

instance Exception SyncError where
  displayException = Text.unpack . \case
    GitFailed failure -> Text.pack (displayException failure)
    GittufRefRewritten clonePath ref ->
      ref
        <> " of the remote does not contain "
        <> ref
        <> " of the clone at "
        <> Text.pack clonePath
        <> ", so the remote's gittuf history was rewritten or deleted. Delete the clone if that is expected."
    GittufNotFound failure -> Text.pack (displayException failure)
    GittufRejected failure -> "the default branch does not satisfy the gittuf policy of the repository: " <> Text.pack (displayException failure)

-- | The refs under which 'syncClone' fetches the refs/gittuf/ refs of the
-- remote, before it checks them.
remoteGittufRefs :: Text
remoteGittufRefs = "refs/remotes/origin-gittuf/"

-- | Git accepts absolute URIs and SCP-like addresses, which have a colon
-- before the first slash. Other repository locations are filesystem paths.
isRemoteRepositoryUrl :: Text -> Bool
isRemoteRepositoryUrl url =
  isURI (Text.unpack url) || ":" `Text.isInfixOf` Text.takeWhile (/= '/') url

-- | Makes the path of a local repository absolute and resolves its symlinks.
-- Remote URLs stay as they are.
canonicalRepositoryUrl :: Text -> IO Text
canonicalRepositoryUrl url
  | isRemoteRepositoryUrl url = pure url
  | otherwise = do
      let path = Text.unpack url
      isLocalDirectory <- doesDirectoryExist path
      if isLocalDirectory then Text.pack <$> canonicalizePath path else pure url

-- | Updates the clone at a path to the tip of the default branch of the
-- repository at a URL, and returns the commit. Creates the clone when the path
-- does not exist. Throws a 'SyncError'.
--
-- Each sync sets the URL of the remote, so that the clone fetches from the URL
-- also when an earlier sync used another URL.
--
-- gittuf verify-ref checks each policy in the reference state log against the
-- root keys of the previous policy, but it does not check the first policy.
-- So that the first policy of the clone cannot change after the first sync,
-- the sync updates the refs under refs/gittuf/ of the clone only by
-- fast-forward: when the remote rewrote or deleted one of them, the sync fails
-- and the clone keeps its refs.
syncClone :: GittufCheck -> FilePath -> Text -> IO CommitHash
syncClone gittufCheck clonePath url = do
  (defaultBranch, commit) <- handle (throwIO . GitFailed) $ do
    -- Set the remote, and fetch its branches and its gittuf refs together,
    -- so that the reference state log is from the same state of the remote
    -- as the branches.
    --
    -- git init does not change an existing repository. git remote set-head
    -- reads the default branch of the remote again, so that the clone checks
    -- out the new branch after a rename of the default branch.
    _ <- runProgram "git" "git init" "update the identities & audits repository" CaptureOutput (== ExitSuccess) (proc "git" ["init", "--quiet", clonePath])
    for_
      [ ["config", "remote.origin.url", Text.unpack url]
      , ["config", "--replace-all", "remote.origin.fetch", "+refs/heads/*:refs/remotes/origin/*"]
      , ["config", "--add", "remote.origin.fetch", "+refs/gittuf/*:" <> Text.unpack remoteGittufRefs <> "*"]
      , ["fetch", "--quiet", "--prune", "origin"]
      , ["remote", "set-head", "origin", "--auto"]
      ]
      runGit
    -- Update the gittuf refs of the clone to the remote's gittuf refs, when
    -- each ref of the remote contains the commits of the clone's ref.
    cloneRefs <- gittufRefs "refs/gittuf/"
    remoteRefs <- gittufRefs remoteGittufRefs
    for_ (Map.toList cloneRefs) $ \(name, cloneCommit) -> do
      let rewritten = throwIO (GittufRefRewritten clonePath ("refs/gittuf/" <> name))
      case Map.lookup name remoteRefs of
        Nothing -> rewritten
        Just remoteCommit -> do
          missingCommitCount <- gitOutput clonePath ["rev-list", "--count", Text.unpack (remoteCommit <> ".." <> cloneCommit)]
          when (missingCommitCount /= "0") rewritten
    runGit ["fetch", "--quiet", ".", "+" <> Text.unpack remoteGittufRefs <> "*:refs/gittuf/*"]
    -- Check out the tip of the default branch, and remove the files that are
    -- not in the commit, because readIdentityRepository reads the working
    -- tree.
    remoteHead <- gitOutput clonePath ["symbolic-ref", "--short", "refs/remotes/origin/HEAD"]
    let defaultBranch = Text.unpack (fromMaybe remoteHead (Text.stripPrefix "origin/" remoteHead))
    for_
      [ ["checkout", "--quiet", "--force", "-B", defaultBranch, "refs/remotes/origin/" <> defaultBranch]
      , ["clean", "--quiet", "-d", "-x", "--force"]
      ]
      runGit
    commit <- gitOutput clonePath ["rev-parse", "HEAD"]
    pure (defaultBranch, CommitHash commit)
  case gittufCheck of
    SkipGittuf -> pure ()
    -- gittuf reads the repository of its working directory. verify-ref
    -- checks every entry of the reference state log, and that the branch is
    -- at the commit of its latest entry.
    VerifyGittuf ->
      handle
        ( \case
            failure@ProcessFailed {} -> throwIO (GittufRejected failure)
            failure@ProgramNotFound {} -> throwIO (GittufNotFound failure)
        )
        $ void (runProgram "gittuf" ("gittuf verify-ref " <> Text.pack defaultBranch) "check the repository against its gittuf policy" CaptureOutput (== ExitSuccess) (setWorkingDir clonePath (proc "gittuf" ["verify-ref", defaultBranch])))
  pure commit
  where
    runGit arguments = void (gitOutput clonePath arguments)
    -- The refs under a prefix, by their names without the prefix, with their
    -- commits.
    gittufRefs prefix = do
      output <- gitOutput clonePath ["for-each-ref", "--format=%(refname) %(objectname)", Text.unpack prefix]
      pure $
        Map.fromList
          [ (name, refCommit)
          | line <- Text.lines output
          , let (ref, refCommit) = Text.drop 1 <$> Text.breakOn " " line
          , Just name <- [Text.stripPrefix prefix ref]
          ]

gitOutput :: FilePath -> [String] -> IO Text
gitOutput directory arguments = do
  (_, output, _) <- runProgram "git" ("git " <> Text.pack (unwords arguments)) "update the identities & audits repository" CaptureOutput (== ExitSuccess) (setWorkingDir directory (proc "git" arguments))
  pure (Text.strip (decodeUtf8Lenient output))

-- | The identities and reports that were read, and the errors of those that
-- were skipped.
data RepositoryWithFailures = RepositoryWithFailures
  { repository :: IdentityRepository
  , failures :: [RepositoryError]
  }

readIdentityRepository :: FilePath -> IO (Either RepositoryError RepositoryWithFailures)
readIdentityRepository clonePath = runExceptT $ do
  let clone = Clone clonePath
  keyAdditions <- liftIO (readKeyAdditions clone)
  (identities, identityFailures) <- readIdentities clone keyAdditions
  (audits, auditFailures) <- readAudits clone identities
  pure RepositoryWithFailures {repository = IdentityRepository {identities, audits}, failures = identityFailures <> auditFailures}

-- | For each key under `identities/`, it will get the git
-- commit that added it.
readKeyAdditions :: Clone -> IO (Map FilePath KeyAddition)
readKeyAdditions (Clone clonePath) =
  handle (\(_ :: IOException) -> pure Map.empty) . handle (\(_ :: ProcessError) -> pure Map.empty) $ do
    output <-
      gitOutput
        clonePath
        ["log", "--no-show-signature", "--no-renames", "--relative", "--diff-filter=A", "--reverse", "--format=%x00%H %ct", "--name-only", "--", "identities/*/*/key.asc"]
    pure (Map.fromListWith (\_ older -> older) (concatMap commitAdditions (Text.splitOn "\0" output)))
  where
    commitAdditions part = case Text.lines part of
      header : paths
        | [hash, seconds] <- Text.words header
        , Right (posixSeconds, "") <- Text.Read.decimal @Integer seconds ->
            let addition = KeyAddition {commit = CommitHash hash, committedAt = posixSecondsToUTCTime (fromInteger posixSeconds)}
             in [(Text.unpack path, addition) | path <- paths, not (Text.null path)]
      _ -> []

tryUnlessCommandFailed :: Reading a -> Reading (Either RepositoryError a)
tryUnlessCommandFailed reading =
  liftIO (runExceptT reading) >>= \case
    Left failure@CommandFailed {} -> throwE failure
    result -> pure result

catchIOException :: (Text -> RepositoryError) -> IO a -> Reading a
catchIOException toError action =
  ExceptT (first (toError . Text.pack . displayException) <$> try @IOException action)

catchCommandFailure :: IO a -> Reading a
catchCommandFailure action = ExceptT (first CommandFailed <$> try action)

readRepositoryFile :: Clone -> FilePath -> Reading ByteString
readRepositoryFile clone path = catchIOException (CannotRead path) (ByteString.readFile (onDisk clone path))

decodeDocument :: (FromJSON document) => FilePath -> ByteString -> Either RepositoryError document
decodeDocument path = first (InvalidDocument path . Text.pack) . eitherDecodeStrict

readDocument :: (FromJSON document) => Clone -> FilePath -> Reading document
readDocument clone path = except . decodeDocument path =<< readRepositoryFile clone path

listRepositoryDirectory :: Clone -> FilePath -> Reading [FilePath]
listRepositoryDirectory clone path = sort <$> catchIOException (CannotRead path) (listDirectory (onDisk clone path))

isRepositoryDirectory :: Clone -> FilePath -> Reading Bool
isRepositoryDirectory clone path = liftIO (doesDirectoryExist (onDisk clone path))

requireDirectory :: Clone -> FilePath -> Reading ()
requireDirectory clone path = do
  isDirectory <- isRepositoryDirectory clone path
  unless isDirectory (throwE (NotADirectory path))

git :: Clone -> [String] -> Reading Text
git (Clone clonePath) arguments = catchCommandFailure (gitOutput clonePath arguments)

-- | Skips an identity when any file of its directory is bad. (We couldn't skip
-- just the bad files, think e.g. about a malformed revoke.json.)
readIdentities :: Clone -> Map FilePath KeyAddition -> Reading (Map IdentityName Identity, [RepositoryError])
readIdentities clone keyAdditions = do
  names <- listRepositoryDirectory clone "identities"
  results <- for names $ \name -> tryUnlessCommandFailed $ do
    let directory = "identities/" <> name
    requireDirectory clone directory
    provider <- except (first (InvalidDirectoryName directory) (parseIdentityName (Text.pack name)))
    meta <- readDocument clone (directory <> "/meta.json")
    keyNames <- filter (/= "meta.json") <$> listRepositoryDirectory clone directory
    keys <- for keyNames $ \keyName -> readIdentityKey clone keyAdditions (directory <> "/" <> keyName) keyName
    identity <- except (identityWithKeys directory provider meta keys)
    pure (provider, identity)
  let (failures, identities) = partitionEithers results
  pure (Map.fromList identities, failures)

identityWithKeys :: FilePath -> IdentityName -> IdentityMeta -> [(IdentityKey, Maybe KeyRevocation)] -> Either RepositoryError Identity
identityWithKeys directory provider meta keys =
  case activeKeys of
    _ : _ : _ -> Left (MoreThanOneActiveKey directory (map (.fingerprint) activeKeys))
    _ -> Right Identity {provider, meta, activeKey = listToMaybe activeKeys, revokedKeys}
  where
    (activeKeys, revokedKeys) =
      partitionEithers [maybe (Left key) (Right . RevokedKey key) revocation | (key, revocation) <- keys]

-- | A report names its key by the name of the key directory, and the signature
-- check reads key.asc, so the two have to be the same key.
readIdentityKey :: Clone -> Map FilePath KeyAddition -> FilePath -> FilePath -> Reading (IdentityKey, Maybe KeyRevocation)
readIdentityKey clone keyAdditions directory name = do
  fingerprint <- except (first (InvalidDirectoryName directory) (parseFingerprint (Text.pack name)))
  requireDirectory clone directory
  let keyPath = directory <> "/key.asc"
  key <- except . first (InvalidDocument keyPath) . parsePublicKey . decodeUtf8Lenient =<< readRepositoryFile clone keyPath
  keyFingerprints <- catchCommandFailure (primaryKeyFingerprints key)
  case keyFingerprints of
    [keyFingerprint]
      | Fingerprint keyFingerprint == fingerprint -> pure ()
      | otherwise -> throwE (OtherKeyInKeyFile keyPath keyFingerprint)
    _ -> throwE (NotOneKey keyPath (length keyFingerprints))
  let revocationPath = directory <> "/revoke.json"
  hasRevocation <- liftIO (doesFileExist (onDisk clone revocationPath))
  revocation <- if hasRevocation then Just <$> readDocument clone revocationPath else pure Nothing
  pure (IdentityKey {fingerprint, key, added = Map.lookup keyPath keyAdditions}, revocation)

-- | Reads the reports of every subdirectory of audits/dars/, by the digest of
-- the DAR that they are about. A repository without audits/dars/ does not have
-- reports yet.
readAudits :: Clone -> Map IdentityName Identity -> Reading (Map DarDigest [RepositoryAudit], [RepositoryError])
readAudits clone identities = do
  hasAudits <- isRepositoryDirectory clone auditsRoot
  directoryNames <- if hasAudits then listRepositoryDirectory clone auditsRoot else pure []
  (failures, audits) <- partitionEithers . concat <$> for directoryNames (readDarAudits clone identities . ((auditsRoot <> "/") <>))
  pure (Map.fromListWith (flip (<>)) [(audit.report.darHash, [audit]) | audit <- audits], failures)

-- | The files of a report: the report @<stem>.json@ and its signature, and the
-- audit revocation @<stem>.revoke.json@ and its signature.
data ReportFiles = ReportFiles
  { stem :: FilePath
  , hasSignature :: Bool
  , hasRevocation :: Maybe Bool
    -- ^ Whether there is a revocation, and whether it has its signature.
  }

-- | Returns any other file as an error, because it can be a misnamed report
-- or revocation that we'd skip otherwise.
reportFilesOf :: [FilePath] -> Either FilePath [ReportFiles]
reportFilesOf fileNames =
  case filter (`notElem` concatMap filesOfReport reports) fileNames of
    unexpectedFile : _ -> Left unexpectedFile
    [] -> Right reports
  where
    isPresent = (`elem` fileNames)
    reports =
      [ ReportFiles
          { stem
          , hasSignature = isPresent (stem <> ".json.sig")
          , hasRevocation =
              if isPresent (stem <> ".revoke.json") then Just (isPresent (stem <> ".revoke.json.sig")) else Nothing
          }
      | Just stem <- map (fmap Text.unpack . Text.stripSuffix ".json" . Text.pack) fileNames
      , not (".revoke" `Text.isSuffixOf` Text.pack stem)
      ]
    filesOfReport report =
      [report.stem <> ".json", report.stem <> ".json.sig"]
        <> maybe [] (const [report.stem <> ".revoke.json", report.stem <> ".revoke.json.sig"]) report.hasRevocation

-- | Skips every report of the directory when its layout is bad, because an
-- unexpected file can be a misnamed revocation of one of them.
readDarAudits :: Clone -> Map IdentityName Identity -> FilePath -> Reading [Either RepositoryError RepositoryAudit]
readDarAudits clone identities directory = do
  directoryReports <- tryUnlessCommandFailed $ do
    requireDirectory clone directory
    fileNames <- listRepositoryDirectory clone directory
    for_ fileNames $ \fileName -> do
      isDirectory <- isRepositoryDirectory clone (directory <> "/" <> fileName)
      when isDirectory (throwE (UnexpectedDirectory (directory <> "/" <> fileName)))
    except (first (UnexpectedFile . ((directory <> "/") <>)) (reportFilesOf fileNames))
  case directoryReports of
    Left failure -> pure [Left failure]
    Right reports -> for reports (tryUnlessCommandFailed . readAudit clone identities directory)

readSigned :: Clone -> FilePath -> Bool -> Reading (ByteString, ByteString)
readSigned clone path hasSignature = do
  unless hasSignature (throwE (MissingSignature path))
  content <- readRepositoryFile clone path
  signature <- readRepositoryFile clone (path <> ".sig")
  pure (content, signature)

verifySignedBy :: IdentityKey -> FilePath -> ByteString -> ByteString -> Reading ()
verifySignedBy key path content signature = do
  verification <- catchCommandFailure (verifySignature key.key (ArmoredSignature (decodeUtf8Lenient signature)) content)
  except (first (SignatureRejected (path <> ".sig")) verification)

-- | Reads one report, checks its signature, and reads the revocations that
-- invalidate it.
--
-- The fields of a report other than the auditor and the fingerprint are not
-- used before the signature verifies against the key that the report names.
readAudit :: Clone -> Map IdentityName Identity -> FilePath -> ReportFiles -> Reading RepositoryAudit
readAudit clone identities directory files = do
  let path = directory <> "/" <> files.stem <> ".json"
  (content, signature) <- readSigned clone path files.hasSignature
  report <- except (decodeDocument path content)
  (identity, key, keyRevocationOfKey) <- except (findAuditor identities path report)
  verifySignedBy key path content signature
  keyRevocation <- case keyRevocationOfKey of
    Nothing -> pure Nothing
    Just keyRevocation -> do
      invalidated <- keyRevocationInvalidates clone identity key keyRevocation path
      pure (if invalidated then Just keyRevocation else Nothing)
  revocation <- for files.hasRevocation $ \hasRevocationSignature -> do
    let revocationPath = directory <> "/" <> files.stem <> ".revoke.json"
    (revocationContent, revocationSignature) <- readSigned clone revocationPath hasRevocationSignature
    revocation <- except (decodeDocument revocationPath revocationContent >>= checkRevocationAuditId revocationPath path report)
    verifySignedBy key revocationPath revocationContent revocationSignature
    pure revocation
  pure RepositoryAudit {report, path = Text.pack path, revocation, keyRevocation}

-- | Without this check, an auditor's revocation of one report could be copied
-- next to another report of the same auditor.
checkRevocationAuditId :: FilePath -> FilePath -> Audit -> AuditRevocation -> Either RepositoryError AuditRevocation
checkRevocationAuditId revocationPath reportPath report revocation
  | revocation.auditId /= report.auditId = Left (AuditIdMismatch revocationPath revocation.auditId reportPath report.auditId)
  | otherwise = Right revocation

-- | Also finds revoked keys, because 'keyRevocationInvalidates' checks
-- whether a key's revocation invalidates the report.
findAuditor :: Map IdentityName Identity -> FilePath -> Audit -> Either RepositoryError (Identity, IdentityKey, Maybe KeyRevocation)
findAuditor identities path report = do
  identity <- maybe (Left (UnknownAuditor path report.auditor)) Right (Map.lookup report.auditor identities)
  let activeKey = [(key, Nothing) | Just key <- [identity.activeKey], key.fingerprint == report.auditorFingerprint]
      revokedKeys =
        [ (revokedKey.revokedKey, Just revokedKey.revocation)
        | revokedKey <- identity.revokedKeys
        , revokedKey.revokedKey.fingerprint == report.auditorFingerprint
        ]
  case activeKey <> revokedKeys of
    (key, keyRevocation) : _ -> Right (identity, key, keyRevocation)
    [] -> Left (UnknownAuditorKey path report.auditor report.auditorFingerprint)

-- | A key revoked for any reason but rotation invalidates every report that it
-- signed. A key revoked as rotated invalidates the reports that were added or
-- changed after its revoke.json: a report is valid when the commit that added
-- the revoke.json has the report with the same content. The order comes from
-- the commit history and not from a date in a document, because the holder of
-- the key chooses the dates.
keyRevocationInvalidates :: Clone -> Identity -> IdentityKey -> KeyRevocation -> FilePath -> Reading Bool
keyRevocationInvalidates clone identity key keyRevocation auditPath
  | revokesEveryAudit keyRevocation.reason = pure True
  | otherwise = do
      let provider = renderIdentityName identity.provider
          Fingerprint fingerprint = key.fingerprint
          revocationPath = "identities/" <> Text.unpack provider <> "/" <> Text.unpack fingerprint <> "/revoke.json"
      -- The first commit that added the revoke.json, and not the last.
      --
      -- When a revocation is removed and added again, the last commit that
      -- added it is a later commit, and its tree has the reports that were
      -- committed in between. A report that the rotated key signed in that
      -- time would then be valid, also a report that the rotation already
      -- invalidated. gittuf cannot require a file to stay, so the repository
      -- can contain such a removal.
      --
      -- --reverse does not combine with -1: the limit applies before the
      -- reversal. --no-show-signature overrides a log.showSignature in the
      -- git configuration of the user, which adds lines before the commit.
      revocationCommits <-
        git clone ["log", "--no-show-signature", "--diff-filter=A", "--format=%H", "--reverse", "--", revocationPath]
      case Text.lines revocationCommits of
        [] -> throwE (RevocationNotCommitted revocationPath)
        revocationCommit : _ -> do
          reportAtRevocation <- git clone ["ls-tree", "--object-only", Text.unpack revocationCommit, "--", auditPath]
          reportInWorkingTree <- git clone ["hash-object", "--", auditPath]
          pure (reportAtRevocation /= reportInWorkingTree)
