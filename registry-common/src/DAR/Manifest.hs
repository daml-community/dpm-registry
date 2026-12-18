-- | Attributes of a DAR's META-INF/MANIFEST.MF.
module DAR.Manifest
  ( manifestAttribute
  , manifestSdkVersion
  ) where

import qualified Codec.Archive.Zip as Zip
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Types.Shared (SdkVersion, parseSdkVersion)

manifestSdkVersion :: Zip.Archive -> Either Text SdkVersion
manifestSdkVersion archive = do
  sdkVersionText <- manifestAttribute "Sdk-Version" archive
  first ("the Sdk-Version of the DAR manifest: " <>) (parseSdkVersion sdkVersionText)

-- | The value of the first attribute with this name in the DAR's manifest.
manifestAttribute :: Text -> Zip.Archive -> Either Text Text
manifestAttribute name archive = do
  manifest <-
    maybe (Left "the DAR does not have a META-INF/MANIFEST.MF") (Right . Zip.fromEntry) $
      Zip.findEntryByPath "META-INF/MANIFEST.MF" archive
  maybe (Left ("the DAR manifest does not have a " <> name <> " attribute")) Right . listToMaybe $
    [ Text.strip value
    | line <- unfoldedManifestLines (decodeUtf8Lenient (LazyByteString.toStrict manifest))
    , Just value <- [Text.stripPrefix (name <> ":") line]
    ]

-- | The lines of a manifest, with each continuation line joined to the line it
-- continues. The JAR format wraps lines at 72 bytes and starts each
-- continuation with a space.
unfoldedManifestLines :: Text -> [Text]
unfoldedManifestLines = go . map (Text.dropWhileEnd (== '\r')) . Text.lines
  where
    go [] = []
    go (header : rest) =
      let (continuations, remaining) = span (Text.isPrefixOf " ") rest
       in Text.concat (header : map (Text.drop 1) continuations) : go remaining
