{-# LANGUAGE DerivingVia #-}

-- | The compiler versions and SDK packages that the registry server accepts.

module SdkCatalog
  ( SdkCatalog (..)
  , SdkCatalogEntry (..)
  , manifestCatalogEntry
  , allSdkPackageIds
  , validateSdkCatalog
  ) where

import Control.Monad (forM_, unless)
import Data.Aeson (FromJSON (..), ToJSON)
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Types.Shared (LfVersion, PackageId, SdkVersion, SubPackage (..), WithJsonOptions (..), renderLfVersion, renderSdkVersion)

newtype SdkCatalog = SdkCatalog
  { byDamlcVersion :: Map SdkVersion SdkCatalogEntry
  }
  deriving stock (Eq, Show)
  deriving newtype (ToJSON)

instance FromJSON SdkCatalog where
  parseJSON value = do
    catalog <- SdkCatalog <$> parseJSON value
    catalog <$ either (fail . Text.unpack) pure (validateSdkCatalog catalog)

data SdkCatalogEntry = SdkCatalogEntry
  { manifestSdkVersions :: Set SdkVersion
    -- ^ A DAR manifest's SDK version can differ from the damlc version that
    -- built the DAR.
  , components :: Map Text SdkVersion
  , packagesByLfVersion :: Map LfVersion [SubPackage]
  }
  deriving stock (Generic, Eq, Show)
  deriving (FromJSON, ToJSON) via WithJsonOptions SdkCatalogEntry

-- | The entry whose manifest-sdk-versions has the SDK version of a DAR's
-- manifest. The decoder refuses a catalog with an SDK version in two entries.
manifestCatalogEntry :: SdkCatalog -> SdkVersion -> Maybe SdkCatalogEntry
manifestCatalogEntry catalog manifestSdkVersion =
  find ((manifestSdkVersion `Set.member`) . (.manifestSdkVersions)) (Map.elems catalog.byDamlcVersion)

-- | The package IDs of the SDK packages of every damlc version and LF version
-- in the catalog.
allSdkPackageIds :: SdkCatalog -> Set PackageId
allSdkPackageIds catalog =
  Set.fromList
    [ subPackage.packageId
    | entry <- Map.elems catalog.byDamlcVersion
    , subPackages <- Map.elems entry.packagesByLfVersion
    , subPackage <- subPackages
    ]

validateSdkCatalog :: SdkCatalog -> Either Text ()
validateSdkCatalog catalog = do
  forM_ (Map.toList catalog.byDamlcVersion) $ \(canonicalVersion, entry) -> do
    unless (canonicalVersion `Set.member` entry.manifestSdkVersions) $
      Left (entryError canonicalVersion "does not include its damlc version in manifest-sdk-versions")
    case Map.lookup "damlc" entry.components of
      Just damlcVersion | damlcVersion == canonicalVersion -> pure ()
      _ -> Left (entryError canonicalVersion "must have components.damlc equal to its key")
    forM_ (Map.toList entry.packagesByLfVersion) $ \(lfVersion, packages) -> do
      let packageIds = map (.packageId) packages
      unless (length packageIds == Set.size (Set.fromList packageIds)) $
        Left (entryError canonicalVersion ("contains a package ID twice for LF " <> renderLfVersion lfVersion))
  let manifestVersions = concatMap (Set.toList . (.manifestSdkVersions) . snd) (Map.toList catalog.byDamlcVersion)
  unless (length manifestVersions == Set.size (Set.fromList manifestVersions)) $
    Left "the SDK catalog has a manifest SDK version in multiple entries"
  where
    entryError version problem = "SDK catalog entry " <> renderSdkVersion version <> " " <> problem
