-- | The SDK version declared by a DAR manifest.
module DAR.Manifest (manifestSdkVersion) where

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
  manifest <-
    maybe (Left "the DAR does not have a META-INF/MANIFEST.MF") (Right . Zip.fromEntry) $
      Zip.findEntryByPath "META-INF/MANIFEST.MF" archive
  sdkVersionText <-
    maybe (Left "the DAR manifest does not have an Sdk-Version attribute") Right . listToMaybe $
      [ Text.strip value
      | line <- Text.lines (decodeUtf8Lenient (LazyByteString.toStrict manifest))
      , Just value <- [Text.stripPrefix "Sdk-Version:" line]
      ]
  first ("the Sdk-Version of the DAR manifest: " <>) (parseSdkVersion sdkVersionText)
