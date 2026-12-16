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
import SdkCatalog (SdkCatalog, SdkCatalogEntry (..), manifestCatalogEntry)
import Types.Index (IndexEntries, PackagePath (..), PackageVersion (..), SubPackage (..), indexEntryList)
import Types.Shared (LfVersion, PackageId, SdkVersion, renderPackageId, renderPackageName, renderVersionNumber)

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
validateDarPackages :: PermittedDarPackages -> DarInspection -> [DarPackageError]
validateDarPackages PermittedDarPackages {sdkCatalog = catalog, manifestSdkVersion, lfVersion, declaredClosure, previousMainPackageIds} dar =
  map MissingDarPackage missingPackages <> unexpectedErrors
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
    unexpectedErrors =
      [ UnexpectedDarPackage (darPackageAsSubPackage packageId darPackage)
      | (packageId, darPackage) <- Map.toList (Map.restrictKeys dar.packages sdkCandidateIds)
      , packageId `Set.notMember` sdkPackageIds
      ]
    sdkPackageIds =
      Set.fromList
        [ sdkPackage.packageId
        | entry <- toList (manifestCatalogEntry catalog manifestSdkVersion)
        , sdkPackage <- Map.findWithDefault [] lfVersion entry.packagesByLfVersion
        ]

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
      <> ", which is not in the declared dependency closure, the authenticated SDK packages, or the upgrade history of the uploaded package"

renderDarPackageErrors :: NonEmpty DarPackageError -> Text
renderDarPackageErrors errors = Text.intercalate "; " (map renderDarPackageError (toList errors))
