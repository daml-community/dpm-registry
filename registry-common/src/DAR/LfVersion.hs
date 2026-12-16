-- | @dpm damlc inspect-dar@ does not print the LF version of a package, so we
-- read it from the DALF. We only need two fields of the payload, so we read
-- them from the protobuf wire format and do not decode the package.
--
-- The @Archive@ message has the @ArchivePayload@ in field 3. The payload has
-- the minor version as text in field 3, and the LF 2 package in field 4.
module DAR.LfVersion
  ( dalfLfVersion
  , mainDalfLfVersion
  ) where

import qualified Codec.Archive.Zip as Zip
import Control.Monad (guard)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LazyByteString
import DAR.Inspect (DarInspection (..), DarPackage (..))
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Word (Word64)
import Types.Shared (LfVersion (..), parseLfMinorVersion)

mainDalfLfVersion :: Zip.Archive -> DarInspection -> Maybe LfVersion
mainDalfLfVersion archive dar =
  dalfLfVersion . LazyByteString.toStrict . Zip.fromEntry =<< Zip.findEntryByPath dar.mainPackage.path archive

dalfLfVersion :: ByteString -> Maybe LfVersion
dalfLfVersion dalf = do
  payload <- lastField 3 =<< lengthDelimitedFields dalf
  payloadFields <- lengthDelimitedFields payload
  guard (4 `elem` map fst payloadFields)
  minor <- parseLfMinorVersion . decodeUtf8Lenient =<< lastField 3 payloadFields
  pure LfVersion {major = 2, minor}
  where
    -- Like damlc, take the last value of a field that occurs more than once.
    lastField number = lookup number . reverse

lengthDelimitedFields :: ByteString -> Maybe [(Word64, ByteString)]
lengthDelimitedFields bytes
  | ByteString.null bytes = Just []
  | otherwise = do
      (key, afterKey) <- varint bytes
      case key .&. 7 of
        0 -> lengthDelimitedFields . snd =<< varint afterKey
        1 -> lengthDelimitedFields =<< skip 8 afterKey
        2 -> do
          (size, afterSize) <- varint afterKey
          guard (size <= fromIntegral (ByteString.length afterSize))
          let (content, rest) = ByteString.splitAt (fromIntegral size) afterSize
          ((key `shiftR` 3, content) :) <$> lengthDelimitedFields rest
        5 -> lengthDelimitedFields =<< skip 4 afterKey
        -- The LF messages do not use the deprecated group wire types 3 and 4,
        -- so we do not support them.
        _ -> Nothing
  where
    skip size afterKey = ByteString.drop size afterKey <$ guard (ByteString.length afterKey >= size)

varint :: ByteString -> Maybe (Word64, ByteString)
varint = readGroups 0 0
  where
    readGroups shift value bytes = do
      (byte, rest) <- ByteString.uncons bytes
      guard (shift < 64)
      let accumulated = value .|. (fromIntegral (byte .&. 0x7f) `shiftL` shift)
      if byte .&. 0x80 == 0 then Just (accumulated, rest) else readGroups (shift + 7) accumulated rest
