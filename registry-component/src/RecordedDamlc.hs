{- | The damlc that a DAR was built with.

The daml.yaml in a DAR records its compiler as a components entry.
@damlc verify@ rebuilds the DAR with the damlc of that entry, which it
installs through dpm. A command that passes a DAR to damlc has to run the
damlc the DAR records, and not the one the project or the active SDK pins.
-}
module RecordedDamlc
  ( CompilerError (..)
  , damlcVersionOfDar
  ) where

import Codec.Archive.Zip (findEntryByPath, fromEntry, toArchiveOrFail)
import Control.Exception (Exception (..))
import Control.Monad (unless)
import Data.Aeson (Value (..))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LazyByteString
import Data.List (find)
import Data.Maybe (isNothing)
import Data.Text (Text)
import DAR.Manifest (manifestAttribute)
import qualified Data.Text as Text
import qualified Data.Yaml as Yaml
import DamlYaml (ComponentReference (..), componentReferences)
import System.FilePath (takeDirectory, (</>))
import Types.Shared (SdkVersion, isReleaseSdkVersion, parseSdkVersion, renderSdkVersion)

-- | Why we can't tell which damlc built a DAR.
data CompilerError
  = ArchiveUnreadable Text
  | MainDalfUnknown
    -- ^ The DAR doesn't have a META-INF/MANIFEST.MF with a Main-Dalf entry, so
    -- we don't know which directory holds the package.
  | DamlYamlAbsent
  | DamlYamlUnparseable Text
  | DamlcEntryAbsent
  | DamlcEntryNotPlain Text
    -- ^ The version of a damlc entry that has a repository or a digest, rather
    -- than the form @damlc:\<version\>@.
  | DamlcVersionMalformed Text
  | DamlcVersionNotRelease Text
    -- ^ The snapshot damlc version that the DAR records.
  deriving stock (Eq)

instance Show CompilerError where
  show = displayException

instance Exception CompilerError where
  displayException = Text.unpack . \case
    ArchiveUnreadable problem -> "the DAR isn't a zip archive: " <> problem
    MainDalfUnknown -> "the DAR doesn't have a META-INF/MANIFEST.MF with a Main-Dalf entry"
    DamlYamlAbsent -> "the DAR doesn't contain a daml.yaml, so it doesn't record which damlc built it"
    DamlYamlUnparseable problem -> "the DAR's daml.yaml doesn't parse: " <> problem
    DamlcEntryAbsent -> "the DAR's daml.yaml doesn't have a damlc entry in components"
    DamlcEntryNotPlain version ->
      "the DAR's daml.yaml records damlc with a repository or digest instead of as damlc:" <> version
    DamlcVersionMalformed versionText ->
      "the DAR's daml.yaml records the damlc version \"" <> versionText <> "\", which isn't a version number"
    DamlcVersionNotRelease versionText ->
      "the DAR was built with the snapshot damlc "
        <> versionText
        <> "\n  pass --allow-snapshot-damlc to accept it"

-- | The damlc version that the daml.yaml of the DAR records. A snapshot
-- version is an error unless @allowSnapshotDamlc@ is set.
damlcVersionOfDar :: Bool -> ByteString -> Either CompilerError SdkVersion
damlcVersionOfDar allowSnapshotDamlc darBytes = do
  archive <-
    first (ArchiveUnreadable . Text.pack) $
      toArchiveOrFail (LazyByteString.fromStrict darBytes)
  mainDalfPath <- first (const MainDalfUnknown) (manifestAttribute "Main-Dalf" archive)
  entry <-
    maybe (Left DamlYamlAbsent) Right $
      findEntryByPath (takeDirectory (Text.unpack mainDalfPath) </> "daml.yaml") archive
  document <-
    first (DamlYamlUnparseable . Text.pack . Yaml.prettyPrintParseException) $
      Yaml.decodeEither' @Value (LazyByteString.toStrict (fromEntry entry))
  versionText <- case find ((== "damlc") . (.name)) (componentReferences document) of
    Nothing -> Left DamlcEntryAbsent
    Just reference
      | isNothing reference.repository, isNothing reference.digest -> Right reference.version
      | otherwise -> Left (DamlcEntryNotPlain reference.version)
  damlcVersion <- first (const (DamlcVersionMalformed versionText)) (parseSdkVersion versionText)
  unless (allowSnapshotDamlc || isReleaseSdkVersion damlcVersion) $
    Left (DamlcVersionNotRelease (renderSdkVersion damlcVersion))
  pure damlcVersion
