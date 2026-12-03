-- | Reading a DAR file.
module Dar
  ( DarFile (..)
  , DarManifestError (..)
  , readDarFile
  ) where

import Control.Exception (Exception (..), throwIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import Data.Text (Text)
import qualified Data.Text as Text
import DAR.Inspect (DarInspection, inspectDar)
import DAR.Manifest (readManifestSdkVersion)
import Oci.Image (sha256Of)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Types.Shared (DarDigest (..), SdkVersion)

data DarFile = DarFile
  { darContent :: ByteString
  , darDigest :: DarDigest
  , darInspection :: DarInspection
  , manifestSdkVersion :: SdkVersion
  }
  deriving stock (Eq, Show)

newtype DarManifestError = DarManifestError Text

instance Show DarManifestError where
  show = displayException

instance Exception DarManifestError where
  displayException (DarManifestError problem) = Text.unpack problem

-- | Inspects a copy of the bytes it read, so the inspection matches
-- 'darContent' also when the file changes. Throws a 'DarManifestError' or a
-- 'DAR.Inspect.InspectError'.
readDarFile :: FilePath -> FilePath -> IO DarFile
readDarFile dpmBinary darPath = do
  darContent <- ByteString.readFile darPath
  manifestSdkVersion <- either (throwIO . DarManifestError) pure (readManifestSdkVersion darContent)
  darInspection <- withSystemTempDirectory "read-dar" $ \directory -> do
    let inspectionPath = directory </> "package.dar"
    ByteString.writeFile inspectionPath darContent
    either throwIO pure =<< inspectDar dpmBinary inspectionPath
  pure DarFile {darContent, darDigest = DarDigest (sha256Of darContent), darInspection, manifestSdkVersion}
