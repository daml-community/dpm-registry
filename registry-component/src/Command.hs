-- | The commands of @dpm registry@.
module Command
  ( CommandError (..)
  , runCommandLine
  , catchFailures
  , activeKeyFingerprint
  , readIndexWithIdentityRepository
  , PreparedUpload
  , prepareUpload
  , uploadMetadataForPayload
  , uploadPackage
  ) where

import Audit
import Types.Audit (Audit (..))
import Control.Exception (Exception (..), Handler (..), IOException, catches, onException, throwIO)
import Control.Monad (unless, void, when)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Aeson (encode)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64.URL as Base64Url
import Data.List (partition)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Data.Traversable (for)
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Time (NominalDiffTime, addUTCTime, getCurrentTime)
import Dar (DarFile (..), DarContentError, readDarContent, readDarFile)
import DarUpload (DarUploadError)
import ExternalProcess (OutputMode (..), ProcessError, nestedDpmEnvironment, runProgram)
import Constraint
import DamlYaml
import DamlYaml.Edit
import DAR.Inspect (DarInspection (..), InspectError)
import Describe (DescribeError, dependencyTree, describePackage, resolveVersion, searchPackages)
import Environment (Environment (..), EnvironmentError, cacheDirectory, requireDpmBinary, requireProjectDirectory)
import IdentityClone (CloneError, defaultIdentityRepository, projectIdentityRepositoryUrl, readIdentityRepositoryClone, readIdentityRepositoryRevision, syncIdentityRepository)
import IdentityRepository (GittufCheck (..), canonicalRepositoryUrl)
import InstalledDar (InstalledDarVerificationError, verifyInstalledDars)
import Oci.Image (sha256Of)
import Output (Style (..), green, red, writeLines, writeStyledLines)
import qualified Codec.Archive.Zip as Zip
import qualified Data.ByteString.Lazy as LazyByteString
import RecordedDamlc (CompilerError, damlcVersionOfDar)
import Network.HTTP.Client (Manager)
import OciBlob (BlobError, fetchDar)
import RegistryDar (DarClosure (..), closureExitCode, darClosureMembers, renderUnregisteredDalf)
import SourceArchive (SourceArchiveError, sourceArchive)
import Servant.API.ResponseHeaders (getResponse)
import Servant.Multipart (FileData (..), Input (..), MultipartData (..))
import Servant.Multipart.Client (genBoundary)
import CommandLine
import RegistryIndex
import Resolve
import System.Console.ANSI (hSupportsANSI)
import System.Exit (ExitCode (..))
import System.Directory (createDirectoryIfMissing, makeAbsolute)
import System.FilePath (takeBaseName, takeDirectory, (</>))
import System.IO (stderr, stdout)
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed (byteStringInput, proc, setEnv, setStdin, setWorkingDir)
import Types.Api (UploadAuthorization (..), UploadContent (..), UploadMetadata (..), UploadMetadataFields (..), UploadPayload (..), namedPackageFiles)
import Types.Identity (Fingerprint (..), Identity (..), IdentityKey (..))
import Types.Index (AuditPolicy, AuditState (..), DistinctPaths (..), Index (..), OciRegistry, PackagePath (..), PackageVersion (..), packageVersionAuditState, packageVersionPrincipalAudit, renderPackagePath, renderUnacceptedCategories, unacceptedCategories, withIdentityRepository)
import Types.RegistryUrl (RegistryUrl, renderRegistryUrl)
import Types.Shared (ArmoredSignature (..), CommitHash (..), DarDigest (..), IdentityName, PackageName, SdkVersion, SourceDigest (..), StatedBuildVersions (..), VersionNumber, renderArmoredSignature, renderIdentityName, renderPackageId, renderPackageName, renderSdkVersion, renderVersionNumber)

data CommandError
  = InvalidConstraintArgument {message :: Text}
  | NotListed {path :: PackagePath}
  | UnacceptedDependencies {entries :: NonEmpty Text}
  | UnknownIdentity {provider :: IdentityName}
  | IdentityWithoutActiveKey {provider :: IdentityName}

instance Show CommandError where
  show = displayException

instance Exception CommandError where
  displayException = Text.unpack . \case
    InvalidConstraintArgument message -> message
    NotListed path -> "the project does not depend on " <> renderPackagePath path
    UnacceptedDependencies {entries} -> Text.intercalate "; " (map renderUnacceptedDependency (toList entries))
    UnknownIdentity provider -> "the identities & audits repository does not have the identity " <> renderIdentityName provider
    IdentityWithoutActiveKey provider -> "the identity " <> renderIdentityName provider <> " does not have an active key"

-- | Catches the exceptions that have a message for the user.
catchFailures :: IO a -> IO (Either Text a)
catchFailures action =
  (Right <$> action)
    `catches` [ Handler (report @EnvironmentError)
              , Handler (report @DamlYamlError)
              , Handler (report @IndexError)
              , Handler (report @ServerError)
              , Handler (report @ResolveError)
              , Handler (report @CloneError)
              , Handler (report @InspectError)
              , Handler (report @DarContentError)
              , Handler (report @InstalledDarVerificationError)
              , Handler (report @DarUploadError)
              , Handler (report @SourceArchiveError)
              , Handler (report @DescribeError)
              , Handler (report @BlobError)
              , Handler (report @CompilerError)
              , Handler (report @CommandError)
              , Handler (report @ProcessError)
              , Handler (report @IOException)
              ]
  where
    report :: forall failure a. (Exception failure) => failure -> IO (Either Text a)
    report = pure . Left . Text.pack . displayException

-- | Runs a dpm command that has to succeed. A failure shows @command@ but not
-- @options@, to keep temporary paths out of the message.
runDpm :: OutputMode -> FilePath -> FilePath -> [String] -> [String] -> IO ()
runDpm outputMode dpmBinary projectDirectory command options =
  void (runDpmProcess outputMode (== ExitSuccess) dpmBinary projectDirectory command options)

-- | Runs a dpm command whose exit code is a result, such as damlc verify, and
-- returns the exit code and, with 'CaptureOutput', its stdout and stderr.
dpmExitCodeAndOutput :: OutputMode -> FilePath -> FilePath -> [String] -> [String] -> IO (ExitCode, Text)
dpmExitCodeAndOutput outputMode dpmBinary projectDirectory command options = do
  (exitCode, standardOutput, standardError) <- runDpmProcess outputMode (const True) dpmBinary projectDirectory command options
  pure (exitCode, decodeUtf8Lenient standardOutput <> decodeUtf8Lenient standardError)

runDpmProcess :: OutputMode -> (ExitCode -> Bool) -> FilePath -> FilePath -> [String] -> [String] -> IO (ExitCode, ByteString.ByteString, ByteString.ByteString)
runDpmProcess outputMode acceptsExitCode dpmBinary projectDirectory command options = do
  nestedEnvironment <- nestedDpmEnvironment
  runProgram "dpm" ("dpm " <> Text.pack (unwords command)) "build and install the project" outputMode acceptsExitCode $
    setWorkingDir projectDirectory (setEnv nestedEnvironment (proc dpmBinary (command <> options)))

verifyProjectInstalledDars :: Environment -> Index -> DamlYaml -> IO ()
verifyProjectInstalledDars environment index damlYaml =
  unless (null damlYaml.registryDependencies) $ do
    dpmBinary <- requireDpmBinary environment
    either throwIO pure =<< verifyInstalledDars environment dpmBinary index damlYaml

-- | Runs a command, and returns 'ExitSuccess', or for @audit@ the result of
-- 'auditExitCode'. A failure is an exception that 'catchFailures' catches.
runCommandLine :: Environment -> CommandLine -> IO ExitCode
runCommandLine environment = \case
  -- Add the registry sections to daml.yaml, and pin damlc and daml-script.
  Init {registryUrl, author, description} -> do
    projectDirectory <- requireProjectDirectory environment
    let path = damlYamlPath projectDirectory
    (content, document) <- readDamlYamlDocument path
    if not (null (registryKeys document))
      then Text.putStrLn "daml.yaml is already initialized"
      else do
        dpmBinary <- requireDpmBinary environment
        syncIndex environment registryUrl
        index <- readRegistryIndex environment registryUrl
        syncIdentityClone environment SkipGittuf (projectIdentityRepositoryUrl projectDirectory (Just index.identityRepositoryUrl))
        writeDamlYaml path
          =<< editDamlYaml
            content
            Initialize
              { registryUrl
              , identityRepository = index.identityRepositoryUrl
              , author
              , description
              , ociRegistry = index.ociRegistry
              , componentRegistry = environment.componentRegistry
              }
        runDpm InheritOutput dpmBinary projectDirectory ["install", "package"] []
    pure ExitSuccess
  Sync {gittufCheck} -> do
    file <- readProjectDamlYaml environment
    syncIndex environment file.damlYaml.registry.url
    index <- readRegistryIndex environment file.damlYaml.registry.url
    let projectRepositoryUrl = projectIdentityRepositoryUrl (takeDirectory file.path) file.damlYaml.registry.identityRepository
    -- The project keeps its own identity repository, so that a registry
    -- server can't change the repository that the project trusts.
    canonicalProjectRepositoryUrl <- canonicalRepositoryUrl projectRepositoryUrl
    when (canonicalProjectRepositoryUrl /= index.identityRepositoryUrl) $
      Text.hPutStrLn stderr $
        "Warning: the project's identities & audits repository is "
          <> projectRepositoryUrl
          <> ", but the registry server uses "
          <> index.identityRepositoryUrl
    syncIdentityClone environment gittufCheck projectRepositoryUrl
    (_, identityRepository) <- readIdentityRepositoryClone environment projectRepositoryUrl
    let projectIndex = withIdentityRepository identityRepository index
    verifyProjectInstalledDars environment projectIndex file.damlYaml
    mapM_ (Text.hPutStrLn stderr) =<< either throwIO pure (failedAuditPinWarnings projectIndex file.damlYaml)
    pure ExitSuccess
  Update {allowAuditDowngrade, allowFailedAudits, damlYamlWrite} -> do
    (file, index) <- readProjectAndIndex environment
    ExitSuccess <$ updateRegistryEntries environment file file.damlYaml index Nothing allowAuditDowngrade allowFailedAudits damlYamlWrite
  Add {packagePath, constraintWords, auditPolicy, allowAuditDowngrade, allowFailedAudits, damlYamlWrite} -> do
    requestedConstraint <- case constraintWords of
      [] -> pure Nothing
      _ -> do
        let text = Text.unwords constraintWords
        either (throwIO . InvalidConstraintArgument) (pure . Just) (parseConstraint text)
    (file, index) <- readProjectAndIndex environment
    -- Like cargo add, a new package without a constraint gets the caret
    -- constraint of its solved version.
    let isListed = any ((== packagePath) . (.path)) file.damlYaml.registryDependencies
    constraint <- case requestedConstraint of
      Nothing
        | not isListed -> do
            let (withAnyVersion, _) = addEntry packagePath (Just anyVersion) auditPolicy file.damlYaml
            solution <- either throwIO pure (solve index withAnyVersion allowFailedAudits)
            pure (caretConstraint . (.version) <$> Map.lookup packagePath solution.selectedVersions)
      _ -> pure requestedConstraint
    let (changed, entryChange) = addEntry packagePath constraint auditPolicy file.damlYaml
    ExitSuccess <$ updateRegistryEntries environment file changed index (Just entryChange) allowAuditDowngrade allowFailedAudits damlYamlWrite
  Remove {packagePath, allowAuditDowngrade, allowFailedAudits, damlYamlWrite} -> do
    file <- readProjectDamlYaml environment
    (changed, entryChange) <- maybe (throwIO (NotListed packagePath)) pure (removeEntry packagePath file.damlYaml)
    index <- readProjectIndex environment file
    ExitSuccess <$ updateRegistryEntries environment file changed index (Just entryChange) allowAuditDowngrade allowFailedAudits damlYamlWrite
  -- Build the DAR and the source archive, sign them and the upload metadata,
  -- and upload them to the registry server.
  Publish {sdkVersion} -> do
    file <- readProjectDamlYaml environment
    let damlYaml = file.damlYaml
        required field = maybe (throwIO (MissingField field)) pure
        unsupportedInSourceArchive option = "the source archive alone has to build the package, so publish does not accept " <> option
    provider <- required "registry.author" damlYaml.registry.author
    description <- required "registry.description" damlYaml.registry.description
    -- Refuse options that make damlc read or write files outside the project.
    for_ damlYaml.upgrades $ \_ ->
      throwIO (InvalidField "upgrades" (unsupportedInSourceArchive "upgrades"))
    for_ damlYaml.buildOptions $ \option ->
      when (any (\name -> option == name || (name <> "=") `Text.isPrefixOf` option) ["--include", "--output", "--upgrades"]) $
        throwIO (InvalidField "build-options" (unsupportedInSourceArchive option))
    index <- readProjectIndex environment file
    signingKey <- either throwIO pure (activeKeyFingerprint index provider)
    for_ (unacceptedCategories index.categories damlYaml.registry.categories) $
      throwIO . InvalidField "registry.categories" . renderUnacceptedCategories
    for_ (nonEmpty (unacceptedDependencies index.ociRegistry damlYaml)) $ \entries ->
      throwIO UnacceptedDependencies {entries}
    registryDependencies <- either throwIO pure (readPinnedDependencies index damlYaml)
    projectDirectory <- requireProjectDirectory environment
    archive <- LazyByteString.toStrict . Zip.fromArchive <$> sourceArchive projectDirectory damlYaml.source
    dpmBinary <- requireDpmBinary environment
    void $ withSystemTempDirectory "publish" $ \directory -> do
      let darPath = directory </> "package.dar"
      runDpm InheritOutput dpmBinary projectDirectory ["install", "package"] []
      verifyProjectInstalledDars environment index damlYaml
      runDpm InheritOutput dpmBinary projectDirectory ["build"] ["--output", darPath]
      darContent <- ByteString.readFile darPath
      uploadPackage damlYaml.registry.url signingKey signingKey $
        prepareUpload
          UploadMetadataFields
            { provider
            , description
            , sourceRepository = damlYaml.registry.sourceRepository
            , homepage = damlYaml.registry.homepage
            , categories = damlYaml.registry.categories
            , registryDependencies
            , statedBuildVersions = StatedBuildVersions {sdkVersion, damlcVersion = damlYaml.damlcVersion}
            }
          (damlYaml.name, renderVersionNumber damlYaml.version)
          darContent
          (SourcePayload archive)
    pure ExitSuccess
  -- Show which audit reports of the identity repository apply to a DAR.
  AuditDar options -> do
    dpmBinary <- requireDpmBinary environment
    darFile <- readDarFile dpmBinary options.darPath
    -- dpm doesn't set DAML_PACKAGE outside a project.
    url <- case options.identityRepository of
      Just url -> pure url
      Nothing -> case environment.projectDirectory of
        Just projectDirectory ->
          projectIdentityRepositoryUrl projectDirectory
            <$> (either throwIO pure . identityRepositoryOf . snd =<< readDamlYamlDocument (damlYamlPath projectDirectory))
        Nothing -> pure defaultIdentityRepository
    _ <- syncIdentityRepository environment options.gittufCheck url
    (commit, repository) <-
      maybe (readIdentityRepositoryClone environment url) (readIdentityRepositoryRevision environment options.gittufCheck url) options.revision
    style <- outputStyle environment
    let auditResult = AuditResult {commit, mainPackage = darFile.darInspection.mainPackage, reports = checkReports repository darFile.darDigest}
    writeStyledLines (renderAuditResult style auditResult)
    pure (auditExitCode auditResult)
  Info {packagePath, version} -> do
    (_, index) <- readProjectAndIndex environment
    ExitSuccess <$ (writeLines =<< either throwIO pure (describePackage index packagePath version))
  Search {term} -> do
    (_, index) <- readProjectAndIndex environment
    ExitSuccess <$ writeLines (searchPackages index term)
  DamlcUnpack {packagePath, version, outputDirectory, allowSnapshotDamlc} ->
    withRegistryDar environment allowSnapshotDamlc packagePath version $ \_entry dpmBinary compilerDirectory darPath -> do
      unpackDirectory <- makeAbsolute (fromMaybe (takeBaseName darPath) outputDirectory)
      runDpm InheritOutput dpmBinary compilerDirectory ["damlc", "unpack-dar"] $
        [darPath, unpackDirectory] <> ["--allow-snapshot-damlc" | allowSnapshotDamlc]
      pure ExitSuccess
  DamlcVerify {packagePath, version, workDirectory, allowSnapshotDamlc, closure} ->
    verifyRegistryPackage environment allowSnapshotDamlc closure packagePath version workDirectory
  Tree -> do
    file <- readProjectDamlYaml environment
    if null file.damlYaml.registryDependencies
      then Text.putStrLn "The project does not have any registry dependencies"
      else do
        index <- readProjectIndex environment file
        pinnedDependencies <- either throwIO pure (readPinnedDependencies index file.damlYaml)
        writeLines =<< either throwIO pure (dependencyTree index pinnedDependencies)
    pure ExitSuccess

-- | Whether the output of a command gets ANSI colours.
outputStyle :: Environment -> IO Style
outputStyle environment = do
  outputSupportsColour <- hSupportsANSI stdout
  pure (Style (not environment.noColor && outputSupportsColour))

-- | The arguments of a @damlc verify@.
verifyOptions :: FilePath -> Maybe FilePath -> Bool -> [String]
verifyOptions darPath workDirectory allowSnapshotDamlc =
  darPath
    : concatMap (\directory -> ["--work-directory", directory]) workDirectory
    <> ["--allow-snapshot-damlc" | allowSnapshotDamlc]

{- | Verifies a package with damlc verify and prints the result. With
@includeDependencies@ it also verifies the package of each DALF in the
package's DAR, and returns the exit code of the first failure.
-}
verifyRegistryPackage
  :: Environment -> Bool -> Bool -> PackagePath -> Maybe VersionNumber -> Maybe FilePath -> IO ExitCode
verifyRegistryPackage environment allowSnapshotDamlc includeDependencies packagePath version workDirectory = do
  (_, index) <- readProjectAndIndex environment
  dpmBinary <- requireDpmBinary environment
  manager <- newRegistryManager
  entry <- either throwIO pure (resolveVersion index packagePath version)
  closure <-
    if includeDependencies
      then do
        rootDar <- either throwIO pure =<< fetchDar manager index.ociRegistry packagePath entry
        rootDarFile <- readDarContent dpmBinary rootDar
        pure (darClosureMembers index packagePath entry rootDarFile.darInspection)
      else pure DarClosure {members = [(packagePath, entry)], unregisteredDalfs = []}
  let root = renderPackagePath packagePath <> " " <> renderVersionNumber entry.version
      memberWorkDirectory directory memberPath memberEntry
        | includeDependencies = directory </> registryDarWorkSubdirectory memberPath memberEntry.version
        | otherwise = directory
  style <- outputStyle environment
  workDirectoryPath <- traverse makeAbsolute workDirectory
  unregisteredExitCodes <- for closure.unregisteredDalfs $ \dalf -> do
    Text.hPutStrLn stderr (root <> ": " <> renderUnregisteredDalf dalf)
    pure notVerifiable
  memberExitCodes <- for closure.members $ \(memberPath, memberEntry) -> do
    let member = renderPackagePath memberPath <> " " <> renderVersionNumber memberEntry.version
    Text.putStrLn ("Verifying " <> member <> auditNote memberEntry <> "...")
    memberExitCode <- reportVerifyFailure (member <> ": ") $
      withDamlcOfEntry environment allowSnapshotDamlc dpmBinary manager index.ociRegistry memberPath memberEntry $
        \compilerDirectory darPath -> do
          (exitCode, output) <-
            dpmExitCodeAndOutput
              CaptureOutput
              dpmBinary
              compilerDirectory
              ["damlc", "verify"]
              ( verifyOptions
                  darPath
                  (fmap (\directory -> memberWorkDirectory directory memberPath memberEntry) workDirectoryPath)
                  allowSnapshotDamlc
              )
          if exitCode == ExitSuccess
            then Text.putStrLn (green style ("  \x2713 verified: package id " <> Text.take 12 (renderPackageId memberEntry.mainPackageId)))
            else do
              Text.putStrLn (red style "  \x2717 did not verify")
              Text.putStr (indented output)
          pure exitCode
    pure (member, memberExitCode)
  let exitCode = closureExitCode (map snd memberExitCodes <> unregisteredExitCodes)
  when includeDependencies $ do
    let verifiedCount = length (filter ((== ExitSuccess) . snd) memberExitCodes)
        memberCount = length closure.members
    Text.putStrLn $
      if exitCode == ExitSuccess
        then green style ("\x2713 All " <> Text.pack (show memberCount) <> " members of the closure verified against source")
        else
          red style
            ( "\x2717 "
                <> Text.pack (show verifiedCount)
                <> " of "
                <> Text.pack (show memberCount)
                <> " members of the closure verified against source"
            )
    for_ [member | (member, memberExitCode) <- memberExitCodes, memberExitCode /= ExitSuccess] $ \member ->
      Text.putStrLn (red style ("  " <> member <> " did not verify"))
  pure exitCode

-- | The non-blank lines of a command's output, each indented by two spaces.
indented :: Text -> Text
indented output = Text.unlines ["  " <> line | line <- Text.lines output, not (Text.null (Text.strip line))]

-- | The audit state of a version and the auditor of its principal audit, in
-- parentheses.
auditNote :: PackageVersion -> Text
auditNote entry = case (packageVersionAuditState entry, packageVersionPrincipalAudit entry) of
  (Unaudited, _) -> " (no audit)"
  (state, Nothing) -> " (" <> renderAuditState state <> ")"
  (state, Just audit) -> " (" <> renderAuditState state <> " by " <> renderIdentityName audit.auditor <> ")"

{- | The exit code of damlc verify for a DAR it can't verify at all: the DAR
doesn't record a damlc to rebuild it with, or the registry doesn't have the
DAR of a DALF that the walk over a closure reached.
-}
notVerifiable :: ExitCode
notVerifiable = ExitFailure 3

-- | The exit code when the download of the DAR or dpm failed, so we don't
-- know whether the DAR verifies.
couldNotRun :: ExitCode
couldNotRun = ExitFailure 4

-- | Runs a verify, and turns an exception into a message on stderr and the
-- exit code 'notVerifiable' or 'couldNotRun'.
reportVerifyFailure :: Text -> IO ExitCode -> IO ExitCode
reportVerifyFailure messagePrefix action =
  action
    `catches` [ Handler (reportAs @CompilerError notVerifiable)
              , Handler (reportAs @BlobError couldNotRun)
              , Handler (reportAs @ProcessError couldNotRun)
              ]
  where
    reportAs :: forall failure. (Exception failure) => ExitCode -> failure -> IO ExitCode
    reportAs exitCode failure = do
      Text.hPutStrLn stderr (messagePrefix <> Text.pack (displayException failure))
      pure exitCode

{- | Installs the damlc that the DAR records, and returns the directory of a
project that pins it, to run dpm in.

We run dpm install on every command: once dpm has the component, a second
install doesn't download it, and the plugin can't tell whether an earlier
plugin version left the project complete.
-}
installCompilerFromDar :: Environment -> Bool -> FilePath -> ByteString.ByteString -> IO FilePath
installCompilerFromDar environment allowSnapshotDamlc dpmBinary dar = do
  damlcVersion <- either throwIO pure (damlcVersionOfDar allowSnapshotDamlc dar)
  let directory = damlcProjectDirectory environment damlcVersion
  -- The daml.yaml has source: daml, and dpm reads the project before it
  -- installs, so the directory has to exist.
  createDirectoryIfMissing True (directory </> "daml")
  writeDamlYaml (damlYamlPath directory) (damlcProjectDamlYaml damlcVersion)
  runDpm CaptureOutput dpmBinary directory ["install", "package"] []
  pure directory

-- | The directory of a project that pins one damlc version, so dpm runs that
-- damlc instead of the one the operator's project pins. It's in the cache
-- directory, so every DAR built with that damlc version reuses it.
damlcProjectDirectory :: Environment -> SdkVersion -> FilePath
damlcProjectDirectory environment version =
  cacheDirectory environment </> "compilers" </> Text.unpack (renderSdkVersion version)

damlcProjectDamlYaml :: SdkVersion -> Text
damlcProjectDamlYaml version =
  Text.unlines
    [ "# Written by dpm registry to run the damlc that a DAR records."
    , "name: dpm-registry-compiler"
    , "version: 0.0.1"
    , "source: daml"
    , "components:"
    , "  - damlc:" <> renderSdkVersion version
    ]

-- | Fetches the DAR of a package version and installs the damlc that it
-- records, for an @action@ that runs that damlc on the DAR.
withRegistryDar :: Environment -> Bool -> PackagePath -> Maybe VersionNumber -> (PackageVersion -> FilePath -> FilePath -> FilePath -> IO a) -> IO a
withRegistryDar environment allowSnapshotDamlc packagePath version action = do
  (_, index) <- readProjectAndIndex environment
  dpmBinary <- requireDpmBinary environment
  entry <- either throwIO pure (resolveVersion index packagePath version)
  manager <- newRegistryManager
  withDamlcOfEntry environment allowSnapshotDamlc dpmBinary manager index.ociRegistry packagePath entry (action entry dpmBinary)

{- | Installs the damlc that the DAR of an index entry records, writes that DAR
into a temporary directory, and calls @action@ with the directory to run dpm in
and the path of the DAR.
-}
withDamlcOfEntry :: Environment -> Bool -> FilePath -> Manager -> OciRegistry -> PackagePath -> PackageVersion -> (FilePath -> FilePath -> IO a) -> IO a
withDamlcOfEntry environment allowSnapshotDamlc dpmBinary manager ociRegistry packagePath entry action = do
  dar <- either throwIO pure =<< fetchDar manager ociRegistry packagePath entry
  compilerDirectory <- installCompilerFromDar environment allowSnapshotDamlc dpmBinary dar
  withSystemTempDirectory "dpm-registry-dar" $ \temporaryDirectory -> do
    let darPath = temporaryDirectory </> registryDarFileName packagePath entry.version
    ByteString.writeFile darPath dar
    action compilerDirectory darPath

-- | The directory of a closure member under the work directory of a verify.
registryDarWorkSubdirectory :: PackagePath -> VersionNumber -> FilePath
registryDarWorkSubdirectory path version =
  Text.unpack (renderIdentityName path.provider)
    </> Text.unpack (renderPackageName path.packageName)
    </> Text.unpack (renderVersionNumber version)

-- | The file name of the DAR of a package version.
registryDarFileName :: PackagePath -> VersionNumber -> FilePath
registryDarFileName path version =
  Text.unpack (Text.replace "/" "-" (renderPackagePath path) <> "-" <> renderVersionNumber version) <> ".dar"

readProjectDamlYaml :: Environment -> IO DamlYamlFile
readProjectDamlYaml environment = readDamlYaml . damlYamlPath =<< requireProjectDirectory environment

readProjectAndIndex :: Environment -> IO (DamlYamlFile, Index)
readProjectAndIndex environment = do
  file <- readProjectDamlYaml environment
  index <- readProjectIndex environment file
  pure (file, index)

readProjectIndex :: Environment -> DamlYamlFile -> IO Index
readProjectIndex environment file =
  readIndexWithIdentityRepository
    environment
    file.damlYaml.registry.url
    (projectIdentityRepositoryUrl (takeDirectory file.path) file.damlYaml.registry.identityRepository)

-- | Reads the cached index of the registry server, and replaces its identities
-- and audits with the cached clone's.
readIndexWithIdentityRepository :: Environment -> RegistryUrl -> Text -> IO Index
readIndexWithIdentityRepository environment registryUrl identityRepositoryUrl = do
  index <- readRegistryIndex environment registryUrl
  (_, identityRepository) <- readIdentityRepositoryClone environment identityRepositoryUrl
  pure (withIdentityRepository identityRepository index)

syncIdentityClone :: Environment -> GittufCheck -> Text -> IO ()
syncIdentityClone environment gittufCheck url = do
  (_, CommitHash commitText) <- syncIdentityRepository environment gittufCheck url
  Text.putStrLn ("Identities & audits repository is at commit " <> commitText)

writeDamlYaml :: FilePath -> Text -> IO ()
writeDamlYaml path = ByteString.writeFile path . encodeUtf8

syncIndex :: Environment -> RegistryUrl -> IO ()
syncIndex environment url =
  syncRegistryIndex environment url >>= \case
    IndexUpToDate -> Text.putStrLn "Registry index is up to date"
    IndexDownloaded -> Text.putStrLn "Downloaded the registry index"

-- | A DAR, its metadata and its accompanying payload. 'prepareUpload' computes
-- the digests that tie these values together.
data PreparedUpload = PreparedUpload
  { metadata :: UploadMetadata
  , packageName :: PackageName
  , version :: Text
  , darContent :: ByteString.ByteString
  , payload :: UploadPayload
  }

prepareUpload :: UploadMetadataFields -> (PackageName, Text) -> ByteString.ByteString -> UploadPayload -> PreparedUpload
prepareUpload metadataFields (packageName, version) darContent payload =
  PreparedUpload
    { metadata = uploadMetadataForPayload metadataFields darContent payload
    , packageName
    , version
    , darContent
    , payload
    }

uploadMetadataForPayload :: UploadMetadataFields -> ByteString.ByteString -> UploadPayload -> UploadMetadata
uploadMetadataForPayload metadataFields darContent payload =
  UploadMetadata
    { provider = metadataFields.provider
    , description = metadataFields.description
    , sourceRepository = metadataFields.sourceRepository
    , homepage = metadataFields.homepage
    , categories = metadataFields.categories
    , registryDependencies = DistinctPaths metadataFields.registryDependencies
    , darDigest = DarDigest (sha256Of darContent)
    , statedBuildVersions = metadataFields.statedBuildVersions
    , content = case payload of
        SourcePayload archive -> SourceUpload {sourceDigest = SourceDigest (sha256Of archive)}
        DarPayload files -> DarUpload {fileDigests = fmap sha256Of files}
    }

uploadAuthorizationLifetime :: NominalDiffTime
uploadAuthorizationLifetime = 10 * 60

-- | The values of the X-DPM-Upload-Authorization headers.
data AuthorizationHeaders = AuthorizationHeaders
  { authorization :: Text
  , signature :: Text
  }

signUploadAuthorization :: Fingerprint -> UploadMetadata -> ByteString.ByteString -> IO AuthorizationHeaders
signUploadAuthorization signingKey uploadMetadata metadata = do
  currentTime <- getCurrentTime
  let authorization =
        UploadAuthorization
          { provider = uploadMetadata.provider
          , expiresAt = addUTCTime uploadAuthorizationLifetime currentTime
          , metadataDigest = sha256Of metadata
          }
      authorizationBytes = LazyByteString.toStrict (encode authorization)
  authorizationSignature <- detachedSignature signingKey authorizationBytes
  let encodeHeader = decodeUtf8Lenient . Base64Url.encodeUnpadded
  pure
    AuthorizationHeaders
      { authorization = encodeHeader authorizationBytes
      , signature = encodeHeader (encodeUtf8 (renderArmoredSignature authorizationSignature))
      }

-- | Signs and uploads a prepared DAR, and returns the status URL of the upload.
uploadPackage :: RegistryUrl -> Fingerprint -> Fingerprint -> PreparedUpload -> IO Text
uploadPackage url darSigningKey metadataSigningKey PreparedUpload {metadata = uploadMetadata, packageName, version, darContent, payload} = do
  let name = renderPackageName packageName
      filePart part fileName content =
        FileData {fdInputName = part, fdFileName = fileName, fdFileCType = "application/octet-stream", fdPayload = LazyByteString.fromStrict content}
  darSignature <- detachedSignature darSigningKey darContent
  payloadParts <- case payload of
    SourcePayload archive -> do
      sourceSignature <- detachedSignature metadataSigningKey archive
      pure MultipartData {inputs = [Input "source-signature" (renderArmoredSignature sourceSignature)], files = [filePart "source" "source.zip" archive]}
    DarPayload files ->
      pure MultipartData {inputs = [], files = [filePart fileName fileName content | (fileName, content) <- namedPackageFiles files]}
  let metadata = LazyByteString.toStrict (encode uploadMetadata)
  metadataSignature <- detachedSignature metadataSigningKey metadata
  authorizationHeaders <- signUploadAuthorization metadataSigningKey uploadMetadata metadata
  boundary <- genBoundary
  let multipart =
        MultipartData
          { inputs =
              [ Input "metadata" (decodeUtf8Lenient metadata)
              , Input "metadata-signature" (renderArmoredSignature metadataSignature)
              , Input "dar-signature" (renderArmoredSignature darSignature)
              ]
                <> payloadParts.inputs
          , files = payloadParts.files <> [filePart "dar" (name <> ".dar") darContent]
          }
  manager <- newRegistryManager
  let methodAndUrl = "POST " <> renderRegistryUrl url <> "/v1/packages"
  response <-
    runRegistryRequest manager url methodAndUrl (uploadPackageRequest authorizationHeaders.authorization authorizationHeaders.signature (boundary, multipart))
  let statusUrl = response.getResponse
  Text.putStrLn ("Uploaded " <> name <> " " <> version <> ", its status is at " <> statusUrl)
  pure statusUrl

activeKeyFingerprint :: Index -> IdentityName -> Either CommandError Fingerprint
activeKeyFingerprint index provider = do
  identity <- maybe (Left (UnknownIdentity provider)) Right (Map.lookup provider index.identities)
  maybe (Left (IdentityWithoutActiveKey provider)) (Right . (.fingerprint)) identity.activeKey

detachedSignature :: Fingerprint -> ByteString.ByteString -> IO ArmoredSignature
detachedSignature (Fingerprint keyFingerprint) content = do
  (_, signature, _) <-
    runProgram "gpg" "gpg --detach-sign" "sign the upload" CaptureOutput (== ExitSuccess) . setStdin (byteStringInput (LazyByteString.fromStrict content)) . proc "gpg" $
      ["--detach-sign", "--armor", "--local-user", Text.unpack keyFingerprint]
  pure (ArmoredSignature (decodeUtf8Lenient signature))

-- | Solves the registry dependencies and writes their pins, and with an entry
-- change also registry-dependencies. daml.yaml is written only after the
-- solve succeeds.
updateRegistryEntries :: Environment -> DamlYamlFile -> DamlYaml -> Index -> Maybe RegistryEntryChange -> Bool -> Bool -> DamlYamlWrite -> IO ()
updateRegistryEntries environment file damlYaml index entryChange allowAuditDowngrade allowFailedAudits damlYamlWrite = do
  -- Find dpm before daml.yaml is written.
  installNewDars <- case damlYamlWrite of
    WriteAndInstall -> do
      dpmBinary <- requireDpmBinary environment
      pure $ do
        runDpm InheritOutput dpmBinary (takeDirectory file.path) ["install", "package"] []
        updatedFile <- readDamlYaml file.path
        verifyProjectInstalledDars environment index updatedFile.damlYaml
    DryRun -> pure (pure ())
  solution <- either throwIO pure (solve index damlYaml allowFailedAudits)
  -- add and remove change only registry-dependencies, so the pins of
  -- damlYaml are still the versions that the project uses.
  auditPreferenceLines <- either throwIO pure (auditPreferenceNotices index damlYaml solution allowAuditDowngrade)
  plan <- either throwIO pure (planUpdate index damlYaml solution.selectedVersions (isJust entryChange))
  newContent <- editDamlYaml file.content (ReplaceLists plan.replacements)
  let (pinLine, otherPinChanges) = case entryChange of
        Nothing -> (Nothing, plan.changes)
        Just change -> pinChangeLine solution change.entry.path plan.changes
  writeLines
    ( map renderRegistryEntryChange (toList entryChange)
        <> map ("  " <>) (toList pinLine)
        <> map renderPinChange otherPinChanges
    )
  mapM_ (Text.hPutStrLn stderr) auditPreferenceLines
  writeLines (auditHints index damlYaml allowFailedAudits solution)
  if newContent == file.content
    then Text.putStrLn "Registry dependencies are up to date"
    else case damlYamlWrite of
      DryRun -> Text.putStrLn "Dry run: daml.yaml was not written"
      WriteAndInstall ->
        ( do
            writeDamlYaml file.path newContent
            when (addsNewDars plan.changes) installNewDars
            Text.putStrLn "Updated daml.yaml"
        )
          `onException` writeDamlYaml file.path file.content

-- | A change that add or remove makes to the registry entry of a package.
data RegistryEntryChange
  = EntryAdded {entry :: RegistryEntry}
  | EntryReplaced {entry :: RegistryEntry, replacement :: RegistryEntry}
  | EntryKept {entry :: RegistryEntry}
  | EntryRemoved {entry :: RegistryEntry}

renderRegistryEntryChange :: RegistryEntryChange -> Text
renderRegistryEntryChange = \case
  EntryAdded {entry} -> "Adding " <> renderRegistryEntry entry <> " to the project's dependencies"
  EntryReplaced {entry, replacement} ->
    "Replacing " <> renderRegistryEntry entry <> " with " <> renderRegistryEntry replacement <> " in the project's dependencies"
  EntryKept {entry} -> "Keeping " <> renderRegistryEntry entry <> " in the project's dependencies"
  EntryRemoved {entry} -> "Removing " <> renderRegistryEntry entry <> " from the project's dependencies"

-- | Without a constraint, an existing entry keeps its own, but it always gets
-- the given audit policy.
addEntry :: PackagePath -> Maybe Constraint -> Maybe AuditPolicy -> DamlYaml -> (DamlYaml, RegistryEntryChange)
addEntry path constraint auditPolicy damlYaml =
  case break ((== path) . (.path)) damlYaml.registryDependencies of
    (before, existing : after) ->
      let replacement = RegistryEntry {path, constraint = fromMaybe existing.constraint constraint, auditPolicy}
       in ( withRegistryDependencies (before <> [replacement] <> after) damlYaml
          , if replacement == existing then EntryKept {entry = existing} else EntryReplaced {entry = existing, replacement}
          )
    (_, []) ->
      let added = RegistryEntry {path, constraint = fromMaybe anyVersion constraint, auditPolicy}
       in (withRegistryDependencies (damlYaml.registryDependencies <> [added]) damlYaml, EntryAdded {entry = added})

removeEntry :: PackagePath -> DamlYaml -> Maybe (DamlYaml, RegistryEntryChange)
removeEntry path damlYaml =
  case partition ((== path) . (.path)) damlYaml.registryDependencies of
    (removed : _, remaining) -> Just (withRegistryDependencies remaining damlYaml, EntryRemoved {entry = removed})
    ([], _) -> Nothing
