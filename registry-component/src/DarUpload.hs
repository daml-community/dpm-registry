{-# LANGUAGE DerivingVia #-}

-- | Upload of a DAR that @dpm registry publish@ didn't build.
module DarUpload
  ( DarUploadMetadata (..)
  , DarUploadError (..)
  , uploadMetadataForDar
  ) where

import Control.Exception (Exception (..))
import DAR.Inspect (DarInspection (..), DarPackage (..))
import Dar (DarFile (..))
import Data.Aeson (FromJSON (..))
import Data.Bifunctor (first)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import DamlYaml (RegistryEntry (..))
import GHC.Generics (Generic)
import DarPackages (DarPackageError, PermittedDarPackages (..), renderDarPackageErrors, validateDarPackages)
import Types.Api (UploadMetadataFields (..))
import Types.Index
  ( AuditPolicy (..)
  , ClosureError
  , Index (..)
  , PackagePath (..)
  , PackageVersion (..)
  , DistinctPaths (..)
  , DependentVersion (..)
  , indexClosure
  , indexEntries
  , indexEntryList
  , PinnedVersionOutsideConstraint
  , PinnedDependencyError (..)
  , pinnedDependencyFromVersions
  , renderIncompatibleDependencies
  , renderPackageNotInIndex
  , renderPackagePath
  , renderPinnedVersionOutsideConstraint
  , renderUnacceptedCategories
  , UnacceptedCategories
  , unacceptedCategories
  )
import Types.Shared (Category, PackageName, IdentityName, StatedBuildVersions, VersionNumber, WithStrictJsonOptions (..), parseVersionNumber, renderPackageName, renderVersionNumber)

-- | The upload metadata that the DAR doesn't contain.
data DarUploadMetadata = DarUploadMetadata
  { provider :: IdentityName
  , description :: Text
  , sourceRepository :: Maybe Text
  , homepage :: Maybe Text
  , categories :: Set Category
  , auditPolicy :: Maybe AuditPolicy
  , registryDependencies :: DistinctPaths RegistryEntry
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON) via WithStrictJsonOptions DarUploadMetadata

data DarUploadError
  = InvalidMetadataFile {metadataPath :: FilePath, problem :: Text}
  | InvalidDarVersion {packageName :: PackageName, message :: Text}
  | PackageNotInIndex {path :: PackagePath}
  | DependencyNotInDar {path :: PackagePath}
  | DependencyVersionsInDar {path :: PackagePath, versions :: [VersionNumber]}
    -- ^ A registry dependency with more than one version in the DAR.
  | DependencyOutsideConstraint {outsideConstraint :: PinnedVersionOutsideConstraint}
  | DependencyProblems {closureErrors :: NonEmpty ClosureError}
  | CategoriesNotAccepted {categories :: UnacceptedCategories}
  | InvalidDarPackages {packageErrors :: NonEmpty DarPackageError}

instance Show DarUploadError where
  show = displayException

instance Exception DarUploadError where
  displayException = Text.unpack . \case
    InvalidMetadataFile path problem -> Text.pack path <> ": " <> problem
    InvalidDarVersion name message -> "the main package " <> renderPackageName name <> " of the DAR: " <> message
    PackageNotInIndex path -> renderPackageNotInIndex path
    DependencyNotInDar path -> "the DAR does not contain a version of " <> renderPackagePath path <> " that is in the registry index"
    DependencyVersionsInDar path versions ->
      "the DAR contains the versions "
        <> Text.intercalate ", " (map renderVersionNumber versions)
        <> " of "
        <> renderPackagePath path
        <> ", but a registry dependency has one version"
    DependencyOutsideConstraint outside -> renderPinnedVersionOutsideConstraint "the DAR contains" outside
    DependencyProblems problems -> renderIncompatibleDependencies problems
    CategoriesNotAccepted categories -> renderUnacceptedCategories categories
    InvalidDarPackages packageErrors -> renderDarPackageErrors packageErrors

-- | The upload metadata of a DAR. The DAR was built against the versions of
-- its registry dependencies whose main packages it contains, so these are the
-- pinned versions.
uploadMetadataForDar
  :: DarUploadMetadata
  -> StatedBuildVersions
  -> Index
  -> DarFile
  -> Either DarUploadError UploadMetadataFields
uploadMetadataForDar metadata statedBuildVersions index darFile = do
  for_ (unacceptedCategories index.categories metadata.categories) (Left . CategoriesNotAccepted)
  let inspection = darFile.darInspection
      manifestSdkVersion = darFile.manifestSdkVersion
      mainPackage = inspection.mainPackage
  version <- first (InvalidDarVersion mainPackage.name) (parseVersionNumber mainPackage.version)
  let path = PackagePath {provider = metadata.provider, packageName = mainPackage.name}
      entries = indexEntries index
      -- The index has the uploaded DAR too when it was uploaded before, and
      -- that version is not a dependency.
      versionsInDar =
        [ (entryPath, entry.version)
        | (entryPath, entry) <- indexEntryList entries
        , entry.mainPackageId /= inspection.mainPackageId
        , Map.member entry.mainPackageId inspection.packages
        ]
      projectAuditPolicy = fromMaybe PreferAudits metadata.auditPolicy
      pinned entry
        | not (Map.member entry.path entries) = Left (PackageNotInIndex entry.path)
        | otherwise =
            first pinningError $
              pinnedDependencyFromVersions entry.path entry.constraint versions (fromMaybe projectAuditPolicy entry.auditPolicy)
          where
            versions = [versionInDar | (versionPath, versionInDar) <- versionsInDar, versionPath == entry.path]
            pinningError = \case
              MissingPinnedVersion -> DependencyNotInDar entry.path
              MultiplePinnedVersions multipleVersions -> DependencyVersionsInDar entry.path multipleVersions
              PinnedDependencyOutsideConstraint outside -> DependencyOutsideConstraint outside
  registryDependencies <- traverse pinned metadata.registryDependencies.elements
  closure <- first DependencyProblems (indexClosure [DependentVersion {path, version, dependencies = registryDependencies}] entries)
  let publishedMainPackageIds =
        Set.fromList
          [ entry.mainPackageId
          | entry <- Map.elems (Map.findWithDefault Map.empty path entries)
          ]
  for_ (nonEmpty (validateDarPackages PermittedDarPackages {sdkCatalog = index.sdkCatalog, manifestSdkVersion, lfVersion = darFile.lfVersion, declaredClosure = closure, previousMainPackageIds = publishedMainPackageIds} inspection)) (Left . InvalidDarPackages)
  pure
    UploadMetadataFields
      { provider = metadata.provider
      , description = metadata.description
      , sourceRepository = metadata.sourceRepository
      , homepage = metadata.homepage
      , categories = metadata.categories
      , registryDependencies
      , statedBuildVersions
      }
