-- | Reading a DAR file.
module Dar
  ( DarFile (..)
  , DarContentError (..)
  , readDarFile
  , readDarContent
  ) where

import qualified Codec.Archive.Zip as Zip
import Control.Exception (Exception (..), throwIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Text (Text)
import qualified Data.Text as Text
import DAR.Inspect (DarInspection (..), DarPackage (..), inspectDar)
import DAR.LfVersion (mainDalfLfVersion)
import qualified DAR.Manifest as Manifest
import Oci.Image (sha256Of)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Types.Shared (DarDigest (..), LfVersion, SdkVersion)

data DarFile = DarFile
  { darContent :: ByteString
  , darDigest :: DarDigest
  , darInspection :: DarInspection
  , manifestSdkVersion :: SdkVersion
  , lfVersion :: LfVersion
  }
  deriving stock (Eq, Show)

newtype DarContentError = DarContentError Text

instance Show DarContentError where
  show = displayException

instance Exception DarContentError where
  displayException (DarContentError problem) = Text.unpack problem

-- | Inspects a copy of the bytes it read, so the inspection matches
-- 'darContent' also when the file changes. Throws a 'DarContentError' or a
-- 'DAR.Inspect.InspectError'.
readDarFile :: FilePath -> FilePath -> IO DarFile
readDarFile dpmBinary darPath = readDarContent dpmBinary =<< ByteString.readFile darPath

-- | Reads a DAR from its bytes. 'inspectDar' takes a path, so this writes the
-- bytes to a temporary file. Throws a 'DarContentError' or a
-- 'DAR.Inspect.InspectError'.
readDarContent :: FilePath -> ByteString -> IO DarFile
readDarContent dpmBinary darContent = do
  archive <-
    either (throwIO . DarContentError . ("the DAR is not a zip archive: " <>) . Text.pack) pure $
      Zip.toArchiveOrFail (LazyByteString.fromStrict darContent)
  manifestSdkVersion <- either (throwIO . DarContentError) pure (Manifest.manifestSdkVersion archive)
  darInspection <- withSystemTempDirectory "read-dar" $ \directory -> do
    let inspectionPath = directory </> "package.dar"
    ByteString.writeFile inspectionPath darContent
    either throwIO pure =<< inspectDar dpmBinary inspectionPath
  lfVersion <-
    maybe (throwIO (DarContentError ("cannot read the LF version of " <> Text.pack darInspection.mainPackage.path))) pure $
      mainDalfLfVersion archive darInspection
  pure DarFile {darContent, darDigest = DarDigest (sha256Of darContent), darInspection, manifestSdkVersion, lfVersion}
