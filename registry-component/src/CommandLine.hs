-- | The command line of @dpm registry@.
module CommandLine
  ( CommandLine (..)
  , AuditOptions (..)
  , DamlYamlWrite (..)
  , parseCommandLine
  , textArgument
  ) where

import Data.Bifunctor (first)
import Data.Text (Text)
import qualified Data.Text as Text
import IdentityClone (defaultIdentityRepository)
import IdentityRepository (GittufCheck (..))
import Options.Applicative
import System.Exit (ExitCode (..))
import Types.Index (AuditPolicy (..), PackagePath, parsePackagePath, renderAuditPolicy)
import Types.RegistryUrl (RegistryUrl, defaultRegistryUrl, parseRegistryUrl, renderRegistryUrl)
import Types.Shared (IdentityName, SdkVersion, VersionNumber, parseIdentityName, parseSdkVersion, parseVersionNumber)

data AuditOptions = AuditOptions
  { darPath :: FilePath
  , identityRepository :: Maybe Text
  , gittufCheck :: GittufCheck
  , revision :: Maybe Text
  }
  deriving stock (Eq, Show)

data DamlYamlWrite = DryRun | WriteAndInstall
  deriving stock (Eq, Show)

data CommandLine
  = Init {registryUrl :: RegistryUrl, author :: Maybe IdentityName, description :: Maybe Text}
  | Sync {gittufCheck :: GittufCheck}
  | Update {allowAuditDowngrade :: Bool, allowFailedAudits :: Bool, damlYamlWrite :: DamlYamlWrite}
  | Add
      { packagePath :: PackagePath
      , constraintWords :: [Text]
      , auditPolicy :: Maybe AuditPolicy
      , allowAuditDowngrade :: Bool
      , allowFailedAudits :: Bool
      , damlYamlWrite :: DamlYamlWrite
      }
  | Remove {packagePath :: PackagePath, allowAuditDowngrade :: Bool, allowFailedAudits :: Bool, damlYamlWrite :: DamlYamlWrite}
  | Publish {sdkVersion :: Maybe SdkVersion}
  | AuditDar AuditOptions
  | Info {packagePath :: PackagePath, version :: Maybe VersionNumber}
  | Search {term :: Text}
  | Tree
  | DamlcUnpack
      { packagePath :: PackagePath
      , version :: Maybe VersionNumber
      , outputDirectory :: Maybe FilePath
      , allowSnapshotDamlc :: Bool
      }
  | DamlcVerify
      { packagePath :: PackagePath
      , version :: Maybe VersionNumber
      , workDirectory :: Maybe FilePath
      , allowSnapshotDamlc :: Bool
      , closure :: Bool
      }
  deriving stock (Eq, Show)

-- | Parses the arguments of @dpm registry@, or returns the help text or the
-- usage error and its exit code.
parseCommandLine :: [String] -> Either (Text, ExitCode) CommandLine
parseCommandLine arguments =
  case execParserPure defaultPrefs (info (commandLineParser <**> helper) (progDesc "Daml package registry")) arguments of
    Success commandLine -> Right commandLine
    Failure failure -> let (text, exitCode) = renderFailure failure "dpm registry" in Left (Text.pack text, exitCode)
    -- execParserPure returns CompletionInvoked for shell-completion options.
    CompletionInvoked _ -> Left ("dpm registry does not support shell completion", ExitFailure 1)

textArgument :: (Text -> Either Text a) -> ReadM a
textArgument parse = eitherReader (first Text.unpack . parse . Text.pack)

commandLineParser :: Parser CommandLine
commandLineParser =
  hsubparser $
    commandOf "init" "Prepare daml.yaml for the registry plugin" initParser
      <> commandOf "sync" "Fetch the latest registry data" (Sync <$> verifyGittufSwitch)
      <> commandOf "update" "Pin the dependencies to the newest versions matching the constraints" (Update <$> allowAuditDowngradeSwitch <*> allowFailedAuditsSwitch <*> damlYamlWriteOptions)
      <> command
        "add"
        ( info
            addParser
            ( progDesc "Add a registry dependency and update the pins"
            )
        )
      <> commandOf
        "remove"
        "Remove a registry dependency and update the pins"
        (Remove <$> argument packagePathReader (metavar "PACKAGE-PATH") <*> allowAuditDowngradeSwitch <*> allowFailedAuditsSwitch <*> damlYamlWriteOptions)
      <> commandOf
        "publish"
        "Build the package and upload it to the registry"
        ( Publish
            <$> optional
              ( option
                  (textArgument parseSdkVersion)
                  ( long "sdk-version"
                      <> metavar "VERSION"
                      <> help "The SDK version that the package was built with"
                  )
              )
        )
      <> commandOf "audit" "Audit status of a DAR" auditParser
      <> commandOf
        "info"
        "Show information about a package or package version"
        ( Info
            <$> argument packagePathReader (metavar "PACKAGE-PATH")
            <*> optional (argument versionNumberReader (metavar "VERSION"))
        )
      <> commandOf
        "search"
        "Search by package name, description or package id"
        (Search <$> strArgument (metavar "TERM"))
      <> commandOf "tree" "Show the project's dependency tree" (pure Tree)
      <> commandOf "damlc" "Run a damlc command on a package of the registry" damlcParser
  where
    commandOf name description parser = command name (info parser (progDesc description))
    packagePathReader = textArgument parsePackagePath
    versionNumberReader = textArgument parseVersionNumber
    damlcParser =
      hsubparser $
        commandOf
          "unpack"
          "Unpack the DAR of a package into a directory that damlc build can rebuild (needs damlc >=3.8)"
          ( DamlcUnpack
              <$> argument packagePathReader (metavar "PACKAGE-PATH")
              <*> optional (argument versionNumberReader (metavar "VERSION"))
              <*> optional
                ( strOption
                    ( long "output"
                        <> metavar "DIR"
                        <> help "the directory to unpack into, must be empty/absent"
                    )
                )
              <*> allowSnapshotDamlcSwitch
          )
          <> commandOf
            "verify"
            "Rebuild the DAR from its embedded daml.yaml and compare the package id (needs damlc >=3.8)"
            ( DamlcVerify
                <$> argument packagePathReader (metavar "PACKAGE-PATH")
                <*> optional (argument versionNumberReader (metavar "VERSION"))
                <*> optional
                  ( strOption
                      ( long "work-directory"
                          <> metavar "DIR"
                          <> help "the directory to unpack and rebuild in"
                      )
                  )
                <*> allowSnapshotDamlcSwitch
                <*> switch
                  ( long "closure"
                      <> help "verify the package and all its transitive dependencies"
                  )
            )
    damlYamlWriteOptions = flag WriteAndInstall DryRun (long "dry-run" <> help "Show the changes without making them")
    allowSnapshotDamlcSwitch =
      switch
        ( long "allow-snapshot-damlc"
            <> help "accept a DAR that records an unreleased damlc version"
        )
    allowAuditDowngradeSwitch =
      switch
        ( long "allow-audit-downgrade"
            <> help "Allow replacing audited versions with unaudited ones"
        )
    allowFailedAuditsSwitch =
      switch
        ( long "allow-failed-audits"
            <> help "Allow dependencies with a failed audit, including transitive ones"
        )
    verifyGittufSwitch =
      flag
        SkipGittuf
        VerifyGittuf
        (long "verify-gittuf" <> help "Check the identities & audits repository against its gittuf policy. This needs gittuf on the PATH")
    initParser =
      Init
        <$> option
          (textArgument parseRegistryUrl)
          ( long "url"
              <> metavar "URL"
              <> value defaultRegistryUrl
              <> showDefaultWith (Text.unpack . renderRegistryUrl)
              <> help "The URL of the registry server"
          )
        <*> optional
          ( option
              (textArgument parseIdentityName)
              ( long "author"
                  <> metavar "IDENTITY"
                  <> help "The package publisher's identifier"
              )
          )
        <*> optional
          ( strOption
              ( long "description"
                  <> metavar "TEXT"
                  <> help "The description of the package in the registry"
              )
          )
    addParser =
      Add
        <$> argument packagePathReader (metavar "PACKAGE-PATH")
        <*> many
          ( strArgument
              ( metavar "CONSTRAINT..."
                  <> help "The version constraints"
              )
          )
        <*> optional
          ( auditPolicyFlag RequireAudits "Use only audited versions of the package"
              <|> auditPolicyFlag PreferAudits "Use audited versions of the package if the constraints allow it"
              <|> auditPolicyFlag IgnoreAudits "Use the newest version of the package according to the constraints, ignoring audited status"
          )
        <*> allowAuditDowngradeSwitch
        <*> allowFailedAuditsSwitch
        <*> damlYamlWriteOptions
    auditPolicyFlag policy description = flag' policy (long (Text.unpack (renderAuditPolicy policy)) <> help description)
    auditParser =
      AuditDar
        <$> ( AuditOptions
                <$> strArgument (metavar "DAR")
                <*> optional
                  ( strOption
                      ( long "identity-repository"
                          <> metavar "URL"
                          <> help
                            ( "Git URL of the identities & audits repository (default: registry.identity-repository of daml.yaml, or "
                                <> Text.unpack defaultIdentityRepository
                                <> ")"
                            )
                      )
                  )
                <*> verifyGittufSwitch
                <*> optional
                  ( strOption
                      ( long "revision"
                          <> metavar "COMMIT"
                          <> help "Check against this commit of the identities & audits repository instead of the newest one. With --verify-gittuf, the commit has to be in the gittuf-checked history"
                      )
                  )
            )
