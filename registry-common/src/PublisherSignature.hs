-- | Publisher signature verification with the identity repository's key
-- revocation policy.
module PublisherSignature
  ( PublisherSignatureError (..)
  , verifyPublisherSignature
  , renderPublisherSignatureError
  ) where

import Data.ByteString (ByteString)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Signature (SignatureError (..), Verification (..), renderSignatureError, verifySignature)
import Types.Identity
import Types.Shared (ArmoredSignature, IdentityName, KeyExpiry (..), renderIdentityName)

data PublisherSignatureError
  = PublisherKeyUnknown
  | PublisherSignatureRejected SignatureError
  | PublisherKeyNotAllowed {revokedKey :: IdentityKey, revocation :: KeyRevocation}
  | PublisherKeyExpired {expiredKey :: IdentityKey, keyExpiry :: KeyExpiry}
    -- ^ The signature was made after the key expired.
  deriving stock (Eq, Show)

-- | Verifies a signature of the publisher. Only the publisher's active key is
-- accepted: a revoked key is revoked as compromised or malicious, which
-- invalidates every signature, including signatures made before the
-- revocation. A signature made before its key expired stays good.
verifyPublisherSignature
  :: Identity
  -> ArmoredSignature
  -> ByteString
  -> IO (Either PublisherSignatureError IdentityKey)
verifyPublisherSignature identity signature signedData = do
  results <- traverse verifyWithKey (identityKeys identity)
  pure $ case firstVerified results of
    Just (key, _, Just revocation) -> Left PublisherKeyNotAllowed {revokedKey = key, revocation}
    Just (key, SignedAfterKeyExpiry keyExpiry, Nothing) -> Left PublisherKeyExpired {expiredKey = key, keyExpiry}
    Just (key, GoodSignature, Nothing) -> Right key
    Nothing -> Left (signatureFailure results)
  where
    verifyWithKey (key, revocation) = do
      result <- verifySignature key.key signature signedData
      pure (key, revocation, result)

    identityKeys publisherIdentity =
      [(key, Nothing) | Just key <- [publisherIdentity.activeKey]]
        <> [(revokedKey.revokedKey, Just revokedKey.revocation) | revokedKey <- publisherIdentity.revokedKeys]

    firstVerified results = listToMaybe [(key, verification, revocation) | (key, revocation, Right verification) <- results]

    signatureFailure results =
      maybe PublisherKeyUnknown PublisherSignatureRejected $
        listToMaybe [signatureError | (_, _, Left signatureError) <- results, signatureError /= OtherKey]

renderPublisherSignatureError :: IdentityName -> PublisherSignatureError -> Text
renderPublisherSignatureError provider = \case
  PublisherKeyUnknown -> "the signature is not made by a key of the identity " <> providerText
  PublisherSignatureRejected signatureError -> renderSignatureError ("a key of the identity " <> providerText) signatureError
  PublisherKeyNotAllowed {revokedKey, revocation} ->
    "the key "
      <> fingerprintText revokedKey.fingerprint
      <> " of the identity "
      <> providerText
      <> " is revoked as "
      <> renderRevocationReason revocation.reason
      <> ", so its signature is not accepted"
      <> if Text.null revocation.note then "" else ": " <> revocation.note
  PublisherKeyExpired {expiredKey, keyExpiry} ->
    "the signature was made on "
      <> renderDay keyExpiry.signedAt
      <> ", after the key "
      <> fingerprintText expiredKey.fingerprint
      <> " of the identity "
      <> providerText
      <> " expired on "
      <> renderDay keyExpiry.keyExpiredAt
  where
    providerText = renderIdentityName provider
    fingerprintText (Fingerprint fingerprint) = fingerprint

renderDay :: UTCTime -> Text
renderDay = Text.pack . formatTime defaultTimeLocale "%Y-%m-%d"
