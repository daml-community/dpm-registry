module UploadAuthorization
  ( DecodedUploadAuthorization (..)
  , authorizationHeaderName
  , authorizationSignatureHeaderName
  , decodeOptionalUploadAuthorization
  , decodeUploadAuthorization
  , parseArmoredSignature
  , validateUploadAuthorizationTime
  ) where

import Data.Aeson (eitherDecodeStrict)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Base64.URL as Base64Url
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8')
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import Data.Proxy (Proxy (..))
import Data.String (IsString (..))
import GHC.TypeLits (symbolVal)
import Types.Api (AuthorizationHeader, AuthorizationSignatureHeader, UploadAuthorization (..))
import Types.Shared (ArmoredSignature (..))

data DecodedUploadAuthorization = DecodedUploadAuthorization
  { claims :: UploadAuthorization
  , signature :: ArmoredSignature
  , signedBytes :: ByteString
  }

authorizationHeaderName :: (IsString name) => name
authorizationHeaderName = fromString (symbolVal (Proxy @AuthorizationHeader))

authorizationSignatureHeaderName :: (IsString name) => name
authorizationSignatureHeaderName = fromString (symbolVal (Proxy @AuthorizationSignatureHeader))

decodeOptionalUploadAuthorization :: Maybe ByteString -> Maybe ByteString -> Either Text DecodedUploadAuthorization
decodeOptionalUploadAuthorization authorizationHeader signatureHeader =
  maybe (Left "the upload authorization headers are missing") (uncurry decodeUploadAuthorization) $
    (,) <$> authorizationHeader <*> signatureHeader

decodeUploadAuthorization :: ByteString -> ByteString -> Either Text DecodedUploadAuthorization
decodeUploadAuthorization encodedAuthorization encodedSignature = do
  signedBytes <- decodeHeader authorizationHeaderName encodedAuthorization
  signatureBytes <- decodeHeader authorizationSignatureHeaderName encodedSignature
  claims <- first Text.pack (eitherDecodeStrict signedBytes)
  signature <- parseArmoredSignature "authorization-signature" signatureBytes
  pure DecodedUploadAuthorization {claims, signature, signedBytes}
  where
    decodeHeader headerName encoded =
      first (\problem -> headerName <> " is not base64url: " <> Text.pack problem) (Base64Url.decodeUnpadded encoded)

parseArmoredSignature :: Text -> ByteString -> Either Text ArmoredSignature
parseArmoredSignature part signatureBytes =
  case decodeUtf8' signatureBytes of
    Right signatureText | "-----BEGIN PGP SIGNATURE-----" `Text.isPrefixOf` signatureText -> Right (ArmoredSignature signatureText)
    _ -> Left ("the " <> part <> " part is not an ASCII-armored OpenPGP signature")

maximumUploadAuthorizationLifetime :: NominalDiffTime
maximumUploadAuthorizationLifetime = 15 * 60

validateUploadAuthorizationTime :: UTCTime -> UploadAuthorization -> Either Text ()
validateUploadAuthorizationTime currentTime authorization
  | authorization.expiresAt <= currentTime = Left "the upload authorization has expired"
  | diffUTCTime authorization.expiresAt currentTime > maximumUploadAuthorizationLifetime = Left "the upload authorization expires too far in the future"
  | otherwise = Right ()
