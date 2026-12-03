{-# LANGUAGE DerivingVia #-}

-- | The identities of the identity repository, in this file layout:
--
-- > identities/
-- >     <id>/
-- >         meta.json                  {"name": ..., "url": ...}
-- >         <FINGERPRINT>/
-- >             key.asc                gpg --export --armor
-- >             revoke.json            present only when the key is revoked
-- >             evidence/
--
-- A key is active when its directory does not contain a @revoke.json@. The
-- repository does not record dates of validity, so the active keys depend on
-- the commit of the repository and not on a date.
--
-- A @revoke.json@ revokes the whole identity, not only its key: every audit
-- report of the identity is invalid, whichever of its keys signed it and
-- whenever. Replacing a key that is still trusted is a rotation, which is not
-- a revocation: the M7 governance records it in a @rotation.json@, which the
-- code does not read yet.
--
-- Only 'IdentityMeta' and 'KeyRevocation' are decoded from repository files.
-- The other aeson instances are for the identities in 'Types.Index.Index'.
module Types.Identity
  ( Fingerprint (..)
  , parseFingerprint
  , Identity (..)
  , IdentityMeta (..)
  , IdentityKey (..)
  , RevokedKey (..)
  , KeyRevocation (..)
  , RevocationReason (..)
  , renderRevocationReason
  ) where

import Data.Aeson
import Data.Text (Text)
import Data.Time (UTCTime)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Types.Shared (AsJsonString (..), IdentityName, JsonString (..), PublicKey, WithJsonOptions (..))
import Data.Char (isAsciiUpper, isDigit)

-- | An OpenPGP primary key fingerprint, uppercase hexadecimal and without
-- separators, as the key directory is named, for example
-- @2F30549D4EEAA896C684EA18A44F55903795D721@.
newtype Fingerprint = Fingerprint Text
  deriving stock (Eq, Ord, Show)
  deriving (FromJSON, ToJSON) via AsJsonString Fingerprint

instance JsonString Fingerprint where
  renderJsonString (Fingerprint fingerprint) = fingerprint
  parseJsonString = parseFingerprint

parseFingerprint :: Text -> Either Text Fingerprint
parseFingerprint text
  | Text.length text == 40 && Text.all (\character -> isDigit character || (isAsciiUpper character && character <= 'F')) text =
      Right (Fingerprint text)
  | otherwise = Left ("invalid fingerprint " <> text <> ": the fingerprint must be 40 uppercase hexadecimal digits")

data Identity = Identity
  { provider :: IdentityName
  , meta :: IdentityMeta
  , activeKey :: Maybe IdentityKey
  , revokedKeys :: [RevokedKey]
  }
  deriving stock (Generic, Eq, Show)
  deriving (FromJSON, ToJSON) via WithJsonOptions Identity

-- | The @meta.json@ of an identity.
data IdentityMeta = IdentityMeta
  { name :: Text
  , url :: Text
  }
  deriving stock (Generic, Eq, Show)
  deriving (FromJSON, ToJSON) via WithJsonOptions IdentityMeta

-- | The key of a @\<FINGERPRINT\>\/@ directory of an identity. The
-- @evidence\/@ directory holds the evidence for the review of the identity,
-- and the code does not read it.
data IdentityKey = IdentityKey
  { fingerprint :: Fingerprint
  , key :: PublicKey
  }
  deriving stock (Generic, Eq, Show)
  deriving (FromJSON, ToJSON) via WithJsonOptions IdentityKey

-- | A key directory with a @revoke.json@.
data RevokedKey = RevokedKey
  { revokedKey :: IdentityKey
  , revocation :: KeyRevocation
  }
  deriving stock (Generic, Eq, Show)
  deriving (FromJSON, ToJSON) via WithJsonOptions RevokedKey

-- | The content of @identities\/\<id\>\/\<FINGERPRINT\>\/revoke.json@. It does
-- not have a version field, so it cannot have optional fields, for the reason
-- in 'Types.Audit.Audit'.
data KeyRevocation = KeyRevocation
  { reason :: RevocationReason
  , -- | When control of the key was believed lost, for people to read. The
    -- code does not use it: the revocation invalidates every audit report of
    -- the identity, whenever the report was signed.
    revokedAt :: UTCTime
  , -- | Free text, which can be empty.
    note :: Text
  }
  deriving stock (Generic, Eq, Show)
  deriving (FromJSON, ToJSON) via WithJsonOptions KeyRevocation

-- | Why a key was revoked: @compromised@ or @malicious@. Either way, every
-- audit report of the identity is invalid, and no signature of the key is
-- accepted. A @revoke.json@ with another reason, for example @rotated@, does
-- not decode, so reading the repository fails: a rotation is not a
-- revocation.
data RevocationReason
  = -- | Control of the key was lost. The holder of the key reports it.
    Compromised
  | -- | The committee decided that the holder of the key acts in bad faith.
    Malicious
  deriving stock (Eq, Ord, Show)
  deriving (FromJSON, ToJSON) via AsJsonString RevocationReason

instance JsonString RevocationReason where
  renderJsonString = renderRevocationReason
  parseJsonString = \case
    "compromised" -> Right Compromised
    "malicious" -> Right Malicious
    other -> Left ("expected \"compromised\" or \"malicious\", got: " <> Text.pack (show other))

renderRevocationReason :: RevocationReason -> Text
renderRevocationReason = \case
  Compromised -> "compromised"
  Malicious -> "malicious"
