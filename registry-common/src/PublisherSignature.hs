-- | Publisher signature verification with the identity repository's key
-- revocation policy.
module PublisherSignature
  ( PublisherSignatureError (..)
  , verifyCurrentPublisherSignature
  , verifyHistoricalPublisherSignature
  , renderPublisherSignatureError
  ) where

import Data.ByteString (ByteString)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Signature (SignatureError (..), renderSignatureError, verifySignature)
import Types.Identity
import Types.Shared (ArmoredSignature, IdentityName, renderIdentityName)

data PublisherSignatureError
  = PublisherKeyUnknown
  | PublisherSignatureRejected SignatureError
  | PublisherKeyNotAllowed {revokedKey :: IdentityKey, revocation :: KeyRevocation}
  deriving stock (Eq, Show)

-- | Verifies a signature that authorizes a new action. Only the publisher's
-- active key is accepted.
verifyCurrentPublisherSignature
  :: Identity
  -> ArmoredSignature
  -> ByteString
  -> IO (Either PublisherSignatureError IdentityKey)
verifyCurrentPublisherSignature = verifyPublisherSignature CurrentSignature

-- | Verifies the signature of an existing artifact. The active key and keys
-- revoked as rotated are accepted. Compromise and malicious use invalidate
-- every signature, including signatures made before the revocation.
verifyHistoricalPublisherSignature
  :: Identity
  -> ArmoredSignature
  -> ByteString
  -> IO (Either PublisherSignatureError IdentityKey)
verifyHistoricalPublisherSignature = verifyPublisherSignature HistoricalSignature

data SignaturePolicy = CurrentSignature | HistoricalSignature

verifyPublisherSignature
  :: SignaturePolicy
  -> Identity
  -> ArmoredSignature
  -> ByteString
  -> IO (Either PublisherSignatureError IdentityKey)
verifyPublisherSignature policy identity signature signedData = do
  results <- traverse verifyWithKey (identityKeys identity)
  pure $ case firstVerified results of
    Just (key, Nothing) -> Right key
    Just (key, Just revocation) ->
      case policy of
        HistoricalSignature | not (revokesEveryAudit revocation.reason) -> Right key
        _ -> Left PublisherKeyNotAllowed {revokedKey = key, revocation}
    Nothing -> Left (signatureFailure results)
  where
    verifyWithKey (key, revocation) = do
      result <- verifySignature key.key signature signedData
      pure (key, revocation, result)

    identityKeys publisherIdentity =
      [(key, Nothing) | Just key <- [publisherIdentity.activeKey]]
        <> [(revokedKey.revokedKey, Just revokedKey.revocation) | revokedKey <- publisherIdentity.revokedKeys]

    firstVerified results = listToMaybe [(key, revocation) | (key, revocation, Right ()) <- results]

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
  where
    providerText = renderIdentityName provider
    fingerprintText (Fingerprint fingerprint) = fingerprint
