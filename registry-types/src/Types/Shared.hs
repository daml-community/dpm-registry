{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE UndecidableInstances #-}

module Types.Shared
  ( JsonString (..)
  , AsJsonString (..)
  , VersionNumber (..)
  , parseVersionNumber
  , renderVersionNumber
  , SdkVersion (..)
  , parseSdkVersion
  , renderSdkVersion
  , makeSdkVersion
  , isReleaseSdkVersion
  , StatedBuildVersions (..)
  , LfVersion (..)
  , LfMinorVersion (..)
  , parseLfMinorVersion
  , renderLfVersion
  , PackageName (..)
  , renderPackageName
  , parsePackageName
  , IdentityName (..)
  , renderIdentityName
  , parseIdentityName
  , Category (..)
  , PackageId (..)
  , SubPackage (..)
  , renderPackageId
  , jsonOptions
  , strictJsonOptions
  , taggedSumOptions
  , WithJsonOptions (..)
  , WithStrictJsonOptions (..)
  , toJSONWithComputedField
  , parseJSONWithComputedField
  , PublicKey (..)
  , parsePublicKey
  , ArmoredSignature (..)
  , renderArmoredSignature
  , Sha256 (..)
  , renderSha256
  , parseSha256
  , isLowercaseHexadecimal
  , DarDigest (..)
  , SourceDigest (..)
  , CommitHash (..)
  ) where

import Data.Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser, toJSONKeyText)
import Data.Typeable (Proxy (..), Typeable, typeRep)
import GHC.Generics (Generic, Rep)
import Data.String (IsString)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word64)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Functor.Const (Const (..))
import qualified Salve
import Web.HttpApiData (FromHttpApiData (..), ToHttpApiData)

-- | A type whose JSON form is a string. @deriving (FromJSON, ToJSON) via
-- AsJsonString T@ gives it the aeson instances.
class JsonString a where
  renderJsonString :: a -> Text
  parseJsonString :: Text -> Either Text a

newtype AsJsonString a = AsJsonString a

instance (JsonString a) => ToJSON (AsJsonString a) where
  toJSON (AsJsonString value) = toJSON (renderJsonString value)
  toEncoding (AsJsonString value) = toEncoding (renderJsonString value)

instance (JsonString a, Typeable a) => FromJSON (AsJsonString a) where
  parseJSON = withText (show (typeRep (Proxy @a))) (either (fail . Text.unpack) (pure . AsJsonString) . parseJsonString)

instance (JsonString a) => ToJSONKey (AsJsonString a) where
  toJSONKey = toJSONKeyText (\(AsJsonString value) -> renderJsonString value)

instance (JsonString a, Typeable a) => FromJSONKey (AsJsonString a) where
  fromJSONKey = FromJSONKeyTextParser (either (fail . Text.unpack) (pure . AsJsonString) . parseJsonString)

-- Word64 like the components of a 'Salve.Version', since constraints are matched with salve.
data VersionNumber = VersionNumber
  { major :: Word64
  , minor :: Word64
  , patch :: Word64
  }
  deriving stock (Eq, Ord, Show)
  deriving (FromJSON, ToJSON) via AsJsonString VersionNumber

instance JsonString VersionNumber where
  renderJsonString = renderVersionNumber
  parseJsonString = parseVersionNumber

parseVersionNumber :: Text -> Either Text VersionNumber
parseVersionNumber text =
  case traverse parseDecimal (Text.splitOn "." text) of
    Just [major, minor, patch] -> Right (VersionNumber major minor patch)
    _ -> Left ("invalid version " <> text <> ": the version must have the form x.y.z")

parseDecimal :: Text -> Maybe Word64
parseDecimal digits
  | Text.null digits || not (Text.all isDigit digits) = Nothing
  | Text.length digits > 1 && "0" `Text.isPrefixOf` digits = Nothing
  | otherwise =
      let number = read (Text.unpack digits) :: Integer
       in if number <= toInteger (maxBound :: Word64) then Just (fromInteger number) else Nothing

renderVersionNumber :: VersionNumber -> Text
renderVersionNumber (VersionNumber major minor patch) =
  Text.intercalate "." (map (Text.pack . show) [major, minor, patch])

-- | The version of an SDK or of damlc. Unlike a package version, it can be a
-- snapshot, for example @3.3.0-snapshot.20250502.13767.0.v2fc6c7e2@.
newtype SdkVersion = SdkVersion Salve.Version
  deriving stock (Eq, Ord, Show)
  deriving (FromJSON, ToJSON, FromJSONKey, ToJSONKey) via AsJsonString SdkVersion

instance JsonString SdkVersion where
  renderJsonString = renderSdkVersion
  parseJsonString = parseSdkVersion

parseSdkVersion :: Text -> Either Text SdkVersion
parseSdkVersion text =
  maybe
    (Left ("invalid SDK version " <> text <> ": the SDK version must be like 3.5.2 or 3.3.0-snapshot.20250502.13767.0.v2fc6c7e2"))
    (Right . SdkVersion)
    (Salve.parseVersion (Text.unpack text))

renderSdkVersion :: SdkVersion -> Text
renderSdkVersion (SdkVersion version) = Text.pack (Salve.renderVersion version)

-- | A version that is not a snapshot.
makeSdkVersion :: Word64 -> Word64 -> Word64 -> SdkVersion
makeSdkVersion major minor patch = SdkVersion (Salve.makeVersion major minor patch [] [])

-- | Whether a version is a release: major, minor and patch numbers without a
-- prerelease or build part.
isReleaseSdkVersion :: SdkVersion -> Bool
isReleaseSdkVersion (SdkVersion version) =
  null (getConst (Salve.preReleasesLens Const version))
    && null (getConst (Salve.buildsLens Const version))

-- | The manifest's Sdk-Version can be wrong, so the registry also records the
-- versions the publisher gives.
data StatedBuildVersions = StatedBuildVersions
  { sdkVersion :: Maybe SdkVersion
  , damlcVersion :: Maybe SdkVersion
  }
  deriving stock (Generic, Eq, Show)
  deriving (FromJSON, ToJSON) via WithJsonOptions StatedBuildVersions

data LfVersion = LfVersion
  { major :: Word64
  , minor :: LfMinorVersion
  }
  deriving stock (Eq, Ord, Show)
  deriving (FromJSON, ToJSON, FromJSONKey, ToJSONKey) via AsJsonString LfVersion

instance JsonString LfVersion where
  renderJsonString = renderLfVersion
  parseJsonString = parseLfVersion

-- | The order puts 'DevMinor' after every stable minor version.
data LfMinorVersion = StableMinor Word64 | DevMinor
  deriving stock (Eq, Ord, Show)

parseLfMinorVersion :: Text -> Maybe LfMinorVersion
parseLfMinorVersion = \case
  "dev" -> Just DevMinor
  text -> StableMinor <$> parseDecimal text

renderLfVersion :: LfVersion -> Text
renderLfVersion version =
  Text.pack (show version.major) <> "." <> case version.minor of
    StableMinor number -> Text.pack (show number)
    DevMinor -> "dev"

parseLfVersion :: Text -> Either Text LfVersion
parseLfVersion text =
  maybe (Left ("invalid LF version " <> text <> ": the LF version must be like 2.1 or 2.dev")) Right $
    case Text.splitOn "." text of
      [majorText, minorText] -> LfVersion <$> parseDecimal majorText <*> parseLfMinorVersion minorText
      _ -> Nothing

-- | A package name in the format that damlc accepts in @daml.yaml@: one or
-- more segments separated by @-@. Each segment is an ASCII letter followed by
-- zero or more ASCII letters and digits. The Daml-LF limit of 255 characters
-- applies to the full name.
newtype PackageName = PackageName Text
  deriving stock (Eq, Ord, Show)
  deriving (FromJSON, ToJSON) via AsJsonString PackageName

instance JsonString PackageName where
  renderJsonString = renderPackageName
  parseJsonString = parsePackageName

renderPackageName :: PackageName -> Text
renderPackageName (PackageName name) = name

parsePackageName :: Text -> Either Text PackageName
parsePackageName text =
  let isAsciiLetter character = isAsciiUpper character || isAsciiLower character
      isValidSegment segment = case Text.uncons segment of
        Just (firstCharacter, otherCharacters) ->
          isAsciiLetter firstCharacter
            && Text.all (\character -> isAsciiLetter character || isDigit character) otherCharacters
        Nothing -> False
  in if Text.length text <= 255 && all isValidSegment (Text.splitOn "-" text)
     then Right (PackageName text)
     else
       Left
         ( "invalid package name "
             <> text
             <> ": the package name must be words of letters and digits that start with a letter, separated by \"-\", and at most 255 characters long"
         )

-- | The name of an identity of the identity repository. Publishers and auditors
-- are both identities, and the provider of a package is its publisher.
newtype IdentityName = IdentityName Text
  deriving stock (Eq, Ord, Show)
  deriving (FromJSON, ToJSON, FromJSONKey, ToJSONKey) via AsJsonString IdentityName

instance JsonString IdentityName where
  renderJsonString = renderIdentityName
  parseJsonString = parseIdentityName

renderIdentityName :: IdentityName -> Text
renderIdentityName (IdentityName name) = name

-- | An 'IdentityName' if the text is a path component of an OCI repository
-- name, in the grammar of the OCI distribution specification:
-- @[a-z0-9]+((\.|_|__|-+)[a-z0-9]+)*@. The provider is a component of the OCI
-- repository name of each of its DARs.
parseIdentityName :: Text -> Either Text IdentityName
parseIdentityName text
  | isRepositoryNameComponent = Right (IdentityName text)
  | otherwise =
      Left
        ( "invalid identity name "
            <> text
            <> ": the identity name must be lowercase letters and digits, separated by \".\", \"_\", \"__\" or \"-\""
        )
  where
    isLowerAlphanumeric character = isAsciiLower character || isDigit character
    runs = Text.groupBy (\left right -> isLowerAlphanumeric left == isLowerAlphanumeric right) text
    isAlphanumericRun = Text.all isLowerAlphanumeric
    isSeparatorRun characterRun = characterRun `elem` [".", "_", "__"] || Text.all (== '-') characterRun
    isRepositoryNameComponent = case (runs, reverse runs) of
      (firstRun : _, lastRun : _) ->
        isAlphanumericRun firstRun
          && isAlphanumericRun lastRun
          && all (\characterRun -> isAlphanumericRun characterRun || isSeparatorRun characterRun) runs
      _ -> False

newtype Category = Category Text
  deriving stock (Eq, Ord, Show)
  deriving newtype (FromJSON, ToJSON)

-- | A Daml-LF package id: the SHA-256 of the DALF's @ArchivePayload@ bytes, in
-- lowercase hexadecimal.
newtype PackageId = PackageId Text
  deriving stock (Eq, Ord, Show)
  deriving newtype (FromJSON, ToJSON, FromJSONKey, ToJSONKey)

renderPackageId :: PackageId -> Text
renderPackageId (PackageId text) = text

data SubPackage = SubPackage
  { packageId :: PackageId
  , packageName :: PackageName
  , packageVersion :: Text -- ^ The package version in the DALF metadata.
  }
  deriving stock (Generic, Eq, Show)
  deriving (FromJSON, ToJSON) via WithJsonOptions SubPackage

-- | Ignores unknown fields, so that a reader keeps working when a newer
-- writer adds fields.
jsonOptions :: Options
jsonOptions =
  defaultOptions
    { fieldLabelModifier = camelTo2 '-'
    , omitNothingFields = True
    }

-- | For files that people write, where an unknown field is usually a typo.
strictJsonOptions :: Options
strictJsonOptions = jsonOptions {rejectUnknownFields = True}

-- | The options of a sum type whose JSON form is an object with the
-- constructor's name in the field @tagField@ and the constructor's fields.
taggedSumOptions :: String -> Options
taggedSumOptions tagField =
  jsonOptions
    { sumEncoding = TaggedObject tagField "contents"
    , tagSingleConstructors = True
    , constructorTagModifier = camelTo2 '-'
    }

-- | The generic aeson instances with 'jsonOptions', for
-- @deriving (FromJSON, ToJSON) via WithJsonOptions T@.
newtype WithJsonOptions a = WithJsonOptions a

instance (Generic a, GFromJSON Zero (Rep a)) => FromJSON (WithJsonOptions a) where
  parseJSON = fmap WithJsonOptions . genericParseJSON jsonOptions

instance (Generic a, GToJSON Zero (Rep a), GToEncoding Zero (Rep a)) => ToJSON (WithJsonOptions a) where
  toJSON (WithJsonOptions value) = genericToJSON jsonOptions value
  toEncoding (WithJsonOptions value) = genericToEncoding jsonOptions value

newtype WithStrictJsonOptions a = WithStrictJsonOptions a

instance (Generic a, GFromJSON Zero (Rep a)) => FromJSON (WithStrictJsonOptions a) where
  parseJSON = fmap WithStrictJsonOptions . genericParseJSON strictJsonOptions

instance (Generic a, GToJSON Zero (Rep a), GToEncoding Zero (Rep a)) => ToJSON (WithStrictJsonOptions a) where
  toJSON (WithStrictJsonOptions value) = genericToJSON strictJsonOptions value
  toEncoding (WithStrictJsonOptions value) = genericToEncoding strictJsonOptions value

-- | The generic JSON form with a Bool field that is computed from the value,
-- so that a reader of the JSON doesn't have to compute it.
toJSONWithComputedField :: (Generic a, GToJSON Zero (Rep a)) => Key -> (a -> Bool) -> a -> Value
toJSONWithComputedField key compute value = case genericToJSON jsonOptions value of
  Object fields -> Object (KeyMap.insert key (toJSON (compute value)) fields)
  other -> other

-- | Decodes the form of 'toJSONWithComputedField', and refuses a document
-- whose computed field differs from the value that the decoder computes.
parseJSONWithComputedField :: (Generic a, GFromJSON Zero (Rep a)) => Key -> (a -> Bool) -> Value -> Parser a
parseJSONWithComputedField key compute = withObject "object" $ \fields -> do
  stated <- fields .: key
  value <- genericParseJSON jsonOptions (Object (KeyMap.delete key fields))
  if stated == compute value
    then pure value
    else fail (Key.toString key <> " does not match the value that the other fields give")

-- | An ASCII-armored OpenPGP public key block, as @gpg --export --armor@
-- writes it and as @identities\/\<id\>\/\<FINGERPRINT\>\/key.asc@ holds it in
-- the identity repository.
--
-- The value is the armored text, not a parsed key: gpg parses the key when it
-- verifies a signature.
newtype PublicKey = PublicKey Text
  deriving stock (Eq, Ord, Show)
  deriving (FromJSON, ToJSON) via AsJsonString PublicKey

instance JsonString PublicKey where
  renderJsonString (PublicKey key) = key
  parseJsonString = parsePublicKey

-- | The message does not contain the text, because a key block is long.
parsePublicKey :: Text -> Either Text PublicKey
parsePublicKey text
  | armoredPublicKeyHeader `Text.isPrefixOf` Text.stripStart text = Right (PublicKey text)
  | otherwise = Left "invalid public key: the key must be an ASCII-armored OpenPGP public key block"

-- | The first line of the block that @gpg --export --armor@ writes.
armoredPublicKeyHeader :: Text
armoredPublicKeyHeader = "-----BEGIN PGP PUBLIC KEY BLOCK-----"

-- | An ASCII-armored detached OpenPGP signature.
newtype ArmoredSignature = ArmoredSignature Text
  deriving stock (Eq, Ord, Show)
  deriving newtype (IsString, FromJSON, ToJSON)

renderArmoredSignature :: ArmoredSignature -> Text
renderArmoredSignature (ArmoredSignature signature) = signature

-- | A SHA-256 digest in the OCI spelling: @sha256:@ and 64 lowercase
-- hexadecimal characters. @Oci.Image.sha256Of@ returns this spelling, and
-- an @oci-reference@ contains it after its @\@@.
--
-- Uppercase is rejected and not converted to lowercase, because 'Eq' and
-- 'Ord' compare the text. A digest in uppercase would not be equal to the
-- digest that the server computes for the same DAR, for example when
-- 'Types.Index.withAudits' looks up the audit reports of a DAR.
newtype Sha256 = Sha256 Text
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToHttpApiData)
  deriving (FromJSON, ToJSON) via AsJsonString Sha256

instance FromHttpApiData Sha256 where
  parseUrlPiece = parseSha256

instance JsonString Sha256 where
  renderJsonString = renderSha256
  parseJsonString = parseSha256

renderSha256 :: Sha256 -> Text
renderSha256 (Sha256 digest) = digest

parseSha256 :: Text -> Either Text Sha256
parseSha256 text = case Text.stripPrefix "sha256:" text of
  Just hexadecimal
    | Text.length hexadecimal == 64 && isLowercaseHexadecimal hexadecimal -> Right (Sha256 text)
  _ -> Left ("invalid SHA-256 digest " <> text <> ": the digest must be \"sha256:\" and 64 lowercase hexadecimal digits")

isLowercaseHexadecimal :: Text -> Bool
isLowercaseHexadecimal = Text.all (\character -> isDigit character || (isAsciiLower character && character <= 'f'))

newtype DarDigest = DarDigest Sha256
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

newtype SourceDigest = SourceDigest Sha256
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | A git commit hash, as @git rev-parse@ prints it. Its format is not
-- checked, because the code only shows it and compares it for equality.
newtype CommitHash = CommitHash Text
  deriving stock (Eq, Ord, Show)
  deriving newtype (FromJSON, ToJSON)
