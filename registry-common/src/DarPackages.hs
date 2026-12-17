-- | Validation of the DALFs in an uploaded DAR.
module DarPackages
  ( DarPackageError (..)
  , PermittedDarPackages (..)
  , darSubPackages
  , renderDarPackageErrors
  , renderSubPackage
  , validateDarPackages
  ) where

import DAR.Inspect (DarInspection (..), DarPackage (..))
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import SdkCatalog (SdkCatalog (..), SdkCatalogEntry (..), manifestCatalogEntry)
import Types.Index (IndexEntries, PackagePath (..), PackageVersion (..), SubPackage (..), indexEntryList)
import Types.Shared (LfVersion, PackageId, SdkVersion, renderLfVersion, renderPackageId, renderPackageName, renderSdkVersion, renderVersionNumber)

-- | The DALFs of a DAR other than its main DALF, in package ID order.
darSubPackages :: DarInspection -> [SubPackage]
darSubPackages dar =
  [ darPackageAsSubPackage packageId darPackage
  | (packageId, darPackage) <- Map.toList (Map.delete dar.mainPackageId dar.packages)
  ]

darPackageAsSubPackage :: PackageId -> DarPackage -> SubPackage
darPackageAsSubPackage packageId DarPackage {name, version} =
  SubPackage {packageId, packageName = name, packageVersion = version}

data DarPackageError
  = MissingDarPackage {subPackage :: SubPackage}
  | UnexpectedDarPackage {subPackage :: SubPackage}
  | UnsupportedSdkVersion {manifestSdkVersion :: SdkVersion, supportedSdkVersions :: Set SdkVersion}
  | UnsupportedLfVersion {manifestSdkVersion :: SdkVersion, lfVersion :: LfVersion, supportedLfVersions :: Set LfVersion}
  deriving stock (Eq, Show)

data PermittedDarPackages = PermittedDarPackages
  { sdkCatalog :: SdkCatalog
  , manifestSdkVersion :: SdkVersion
  , lfVersion :: LfVersion
  , declaredClosure :: IndexEntries
  , previousMainPackageIds :: Set PackageId
  }

-- | The main DALF and declared dependency closure are required. The SDK DALFs
-- of the DAR's SDK and main DALF's LF version in the catalog, and main DALFs
-- of previous versions of the uploaded package, are permitted.
-- Other registered packages do not become dependencies by occurring in a DAR.
-- A DAR of an SDK or LF version without catalog packages only gets an error
-- for that, because listing each of its SDK DALFs would hide the cause.
validateDarPackages :: PermittedDarPackages -> DarInspection -> [DarPackageError]
validateDarPackages PermittedDarPackages {sdkCatalog = catalog, manifestSdkVersion, lfVersion, declaredClosure, previousMainPackageIds} dar =
  case manifestCatalogEntry catalog manifestSdkVersion of
    Nothing ->
      [UnsupportedSdkVersion {manifestSdkVersion, supportedSdkVersions = foldMap (.manifestSdkVersions) catalog.byDamlcVersion}]
    Just entry -> case Map.lookup lfVersion entry.packagesByLfVersion of
      Nothing ->
        [UnsupportedLfVersion {manifestSdkVersion, lfVersion, supportedLfVersions = Map.keysSet entry.packagesByLfVersion}]
      Just sdkPackages ->
        let sdkPackageIds = Set.fromList (map (.packageId) sdkPackages)
         in map MissingDarPackage missingPackages
              <> [ UnexpectedDarPackage (darPackageAsSubPackage packageId darPackage)
                 | (packageId, darPackage) <- Map.toList (Map.restrictKeys dar.packages sdkCandidateIds)
                 , packageId `Set.notMember` sdkPackageIds
                 ]
  where
    requiredPackages =
      Map.insert
        dar.mainPackageId
        (darPackageAsSubPackage dar.mainPackageId dar.mainPackage)
        closurePackages
    closurePackages =
      Map.fromList
        [ (subPackage.packageId, subPackage)
        | (dependencyPath, dependencyEntry) <- indexEntryList declaredClosure
        , let mainSubPackage =
                SubPackage
                  { packageId = dependencyEntry.mainPackageId
                  , packageName = dependencyPath.packageName
                  , packageVersion = renderVersionNumber dependencyEntry.version
                  }
        , subPackage <- mainSubPackage : dependencyEntry.subPackages
        ]
    missingPackages = Map.elems (Map.difference requiredPackages dar.packages)
    allowedPackageIds = Map.keysSet requiredPackages <> previousMainPackageIds
    sdkCandidateIds = Set.difference (Map.keysSet dar.packages) allowedPackageIds

renderSubPackage :: SubPackage -> Text
renderSubPackage SubPackage {packageId, packageName, packageVersion} =
  renderPackageName packageName <> " " <> packageVersion <> " with the package ID " <> renderPackageId packageId

renderDarPackageError :: DarPackageError -> Text
renderDarPackageError = \case
  MissingDarPackage subPackage ->
    "the DAR does not contain the required package " <> renderSubPackage subPackage
  UnexpectedDarPackage subPackage ->
    "the DAR contains the package "
      <> renderSubPackage subPackage
      <> ", which is not in the declared dependency closure, the authenticated SDK packages, or the upgrade history of the uploaded package."
  UnsupportedSdkVersion {manifestSdkVersion, supportedSdkVersions} ->
    "the DAR was built with SDK "
      <> renderSdkVersion manifestSdkVersion
      <> ", which the registry does not accept; it accepts SDK versions "
      <> Text.intercalate ", " (map renderSdkVersion (Set.toList supportedSdkVersions))
  UnsupportedLfVersion {manifestSdkVersion, lfVersion, supportedLfVersions} ->
    "the DAR was built with SDK "
      <> renderSdkVersion manifestSdkVersion
      <> " for LF "
      <> renderLfVersion lfVersion
      <> ", and the registry accepts DARs of that SDK only for LF "
      <> Text.intercalate ", " (map renderLfVersion (Set.toList supportedLfVersions))

renderDarPackageErrors :: NonEmpty DarPackageError -> Text
renderDarPackageErrors errors = Text.intercalate "; " (map renderDarPackageError (toList errors))
