-- | OpenPGP keys and detached signatures, through gpg and gpgv.
--
-- gpgv reads keys only from binary keyrings, so gpg --dearmor converts the
-- armored key first. Both programs get a new temporary directory as their
-- home directory, so they don't use the user's keys or configuration.
module Signature
  ( SignatureError (..)
  , renderSignatureError
  , Verification (..)
  , verifySignature
  , primaryKeyFingerprints
  ) where

import Control.Exception (Exception (..))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as ByteString8
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import ExternalProcess (OutputMode (..), runProgram)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed (proc)
import Types.Shared (ArmoredSignature, KeyExpiry (..), PublicKey (..), renderArmoredSignature)

data SignatureError
  = NoSignature
  | MoreThanOneSignature
  | OtherKey
    -- ^ The signature is by a key that is not the given key or one of its
    -- subkeys.
  | BadSignature
    -- ^ The signature is by the given key, but over other data.
  | SignatureNotAccepted Text
    -- ^ gpgv does not report a good signature for another reason, for example
    -- because the key has an OpenPGP revocation. The text is the status
    -- output of gpgv.
  deriving stock (Eq)

instance Show SignatureError where
  show = displayException

instance Exception SignatureError where
  displayException = Text.unpack . renderSignatureError "the expected key"

renderSignatureError :: Text -> SignatureError -> Text
renderSignatureError keyDescription = \case
  NoSignature -> "the signature does not hold an OpenPGP signature"
  MoreThanOneSignature -> "the signature holds more than one OpenPGP signature"
  OtherKey -> "the signature is not made by " <> keyDescription
  BadSignature -> "the signature by " <> keyDescription <> " is not over the signed data"
  SignatureNotAccepted statusOutput -> "gpgv does not accept the signature:\n" <> statusOutput

-- | A signature by the given key over the signed data.
data Verification
  = GoodSignature
    -- ^ The key has not expired, or the signature was made before it
    -- expired.
  | SignedAfterKeyExpiry KeyExpiry
    -- ^ The signature was made when the key had already expired.
  deriving stock (Eq, Show)

withArmoredKey :: PublicKey -> (FilePath -> FilePath -> IO a) -> IO a
withArmoredKey (PublicKey keyText) action =
  withSystemTempDirectory "gpg" $ \homeDirectory -> do
    let armoredKeyPath = homeDirectory </> "key.asc"
    ByteString.writeFile armoredKeyPath (encodeUtf8 keyText)
    action homeDirectory armoredKeyPath

-- | Checks that the signature is one OpenPGP signature over the signed data,
-- made by the key or one of its subkeys, and whether it was made before the
-- key expired. Throws a 'ProcessError' when gpg cannot read the key.
verifySignature
  :: PublicKey
  -> ArmoredSignature
  -- ^ The detached signature.
  -> ByteString
  -- ^ The signed data.
  -> IO (Either SignatureError Verification)
verifySignature key signature signedData =
  withArmoredKey key $ \homeDirectory armoredKeyPath -> do
    let keyringPath = homeDirectory </> "key.gpg"
        signaturePath = homeDirectory </> "signature"
        signedDataPath = homeDirectory </> "signed-data"
    ByteString.writeFile signaturePath (encodeUtf8 (renderArmoredSignature signature))
    ByteString.writeFile signedDataPath signedData
    _ <- runProgram "gpg" "gpg --dearmor" "read the key" CaptureOutput (== ExitSuccess) (proc "gpg" ["--homedir", homeDirectory, "--batch", "--quiet", "--dearmor", "--output", keyringPath, armoredKeyPath])
    -- Check the status lines, because gpgv also exits with 0 for a signature
    -- by an expired key.
    --
    -- The status output is read as bytes, because a user ID in it can have
    -- characters that are not UTF-8.
    (_, statusOutput, _) <-
      runProgram "gpgv" "gpgv" "verify the signature" CaptureOutput (const True) (proc "gpgv" ["--homedir", homeDirectory, "--quiet", "--status-fd", "1", "--keyring", keyringPath, signaturePath, signedDataPath])
    let statusLines = [statusLine | Just statusLine <- map (ByteString.stripPrefix "[GNUPG:] ") (ByteString8.lines statusOutput)]
        statusKeywords = [keyword | keyword : _ <- map ByteString8.words statusLines]
        hasStatus keyword = keyword `elem` statusKeywords
        argumentsOf keyword = [arguments | statusKeyword : arguments <- map ByteString8.words statusLines, statusKeyword == keyword]
        notAccepted = SignatureNotAccepted (Text.unlines (map decodeUtf8Lenient statusLines))
    pure $ case length (filter (== "NEWSIG") statusKeywords) of
      0 -> Left NoSignature
      1
        | hasStatus "GOODSIG" -> Right GoodSignature
        | hasStatus "BADSIG" -> Left BadSignature
        | hasStatus "EXPKEYSIG" -> maybe (Left notAccepted) Right (expiryVerification (argumentsOf "VALIDSIG") (argumentsOf "KEYEXPIRED"))
        | hasStatus "NO_PUBKEY" -> Left OtherKey
        | otherwise -> Left notAccepted
      _ -> Left MoreThanOneSignature

-- | Whether a good signature by a key that has expired was made before the
-- key expired. gpgv reports such a signature with EXPKEYSIG, whenever the
-- signature was made, so the times decide:
--
-- * VALIDSIG has the time of the signature in its third argument.
-- * KEYEXPIRED has the time when a key expired. gpgv reports it for each
--   expired key it considers, which can be the primary key and the subkey that
--   made the signature, so the earliest time is used.
--
-- The times are seconds since the epoch. 'Nothing' when gpgv does not report
-- them in that form.
expiryVerification :: [[ByteString]] -> [[ByteString]] -> Maybe Verification
expiryVerification validSignatures keyExpiries = do
  [_ : _ : signatureTime : _] <- Just validSignatures
  signedAt <- parseTimestamp signatureTime
  expiryTimes@(_ : _) <- traverse (\arguments -> parseTimestamp =<< firstOf arguments) keyExpiries
  let keyExpiredAt = minimum expiryTimes
  pure (if signedAt < keyExpiredAt then GoodSignature else SignedAfterKeyExpiry KeyExpiry {signedAt, keyExpiredAt})
  where
    firstOf = \case
      argument : _ -> Just argument
      [] -> Nothing

parseTimestamp :: ByteString -> Maybe UTCTime
parseTimestamp text = case ByteString8.readInteger text of
  Just (seconds, rest) | ByteString.null rest -> Just (posixSecondsToUTCTime (fromInteger seconds))
  _ -> Nothing

-- | The fingerprints of the primary keys in an armored key block, as gpg
-- writes them: uppercase hexadecimal without separators. Throws a
-- 'ProcessError' when gpg cannot read the key block.
primaryKeyFingerprints :: PublicKey -> IO [Text]
primaryKeyFingerprints key =
  withArmoredKey key $ \homeDirectory armoredKeyPath -> do
    (_, listing, _) <- runProgram "gpg" "gpg --show-keys" "read the key block" CaptureOutput (== ExitSuccess) (proc "gpg" ["--homedir", homeDirectory, "--batch", "--with-colons", "--show-keys", armoredKeyPath])
    -- A "pub" record starts a primary key, and the "fpr" record after it has
    -- the fingerprint of the primary key in field 10. A "sub" record starts a
    -- subkey, and the "fpr" record after it has the fingerprint of the subkey.
    let fingerprintsOfPrimaryKeys = \case
          ("pub" : _) : ("fpr" : fields) : otherRecords ->
            take 1 (drop 8 fields) <> fingerprintsOfPrimaryKeys otherRecords
          _ : otherRecords -> fingerprintsOfPrimaryKeys otherRecords
          [] -> []
    pure (fingerprintsOfPrimaryKeys (map (Text.splitOn ":" . decodeUtf8Lenient) (ByteString8.lines listing)))
