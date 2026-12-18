-- | The package versions that @verify@ checks for a registry package: the
-- package itself and the package of each DALF its DAR holds.
module RegistryDar
  ( DarClosure (..)
  , UnregisteredDalf (..)
  , darClosureMembers
  , renderUnregisteredDalf
  , closureExitCode
  ) where

import DAR.Inspect (DarInspection (..), DarPackage (..))
import Data.Containers.ListUtils (nubOrdOn)
import Data.Either (partitionEithers)
import Data.List (find, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import SdkCatalog (allSdkPackageIds)
import System.Exit (ExitCode (..))
import Types.Index (Index (..), PackagePath, PackageVersion (..), indexByPackageId, indexEntries)
import Types.Shared (PackageId, renderPackageId, renderPackageName)

-- | The package versions to verify for a root DAR: the root and the package of each DALF it holds.
data DarClosure = DarClosure
  { members :: [(PackagePath, PackageVersion)]
    -- ^ The root first, then the other members sorted by path and version,
    -- each once.
  , unregisteredDalfs :: [UnregisteredDalf]
  }
  deriving stock (Eq, Show)

{- | A DALF of a root DAR that a walk over the closure cannot verify: it is
not an SDK package of the catalog, and no version in the registry index has
its package id, so the registry doesn't have a DAR to rebuild it from.
-}
data UnregisteredDalf = UnregisteredDalf
  { packageId :: PackageId
  , darPackage :: DarPackage
    -- ^ The name and version in the DALF's metadata.
  }
  deriving stock (Eq, Show)

renderUnregisteredDalf :: UnregisteredDalf -> Text
renderUnregisteredDalf dalf =
  "the DAR holds the DALF of "
    <> renderPackageName dalf.darPackage.name
    <> " "
    <> dalf.darPackage.version
    <> " with the package id "
    <> renderPackageId dalf.packageId
    <> ", and the registry index does not have that package id, so the registry doesn't have a DAR of it to verify"

{- | The members of the dependency closure of a DAR, from the DALFs that the
DAR holds. SDK packages of the catalog are left out.
-}
darClosureMembers
  :: Index
  -> PackagePath
  -> PackageVersion
  -- ^ The index entry of the root DAR.
  -> DarInspection
  -> DarClosure
darClosureMembers index rootPath rootEntry inspection =
  DarClosure
    { members = root : sortOn entryKey (nubOrdOn entryKey dependencyMembers)
    , unregisteredDalfs
    }
  where
    root = (rootPath, rootEntry)
    entriesByPackageId = indexByPackageId (indexEntries index)
    sdkPackageIds = allSdkPackageIds index.sdkCatalog
    dependencyDalfs =
      Map.toList (Map.withoutKeys inspection.packages (Set.insert inspection.mainPackageId sdkPackageIds))
    (unregisteredDalfs, resolvedMembers) =
      partitionEithers
        [ maybe (Left UnregisteredDalf {packageId, darPackage}) Right (Map.lookup packageId entriesByPackageId)
        | (packageId, darPackage) <- dependencyDalfs
        ]
    dependencyMembers = filter ((/= entryKey root) . entryKey) resolvedMembers
    entryKey (path, entry) = (path, entry.version)

-- | The exit code of the walk over a dependency closure: that of the first
-- member that failed.
closureExitCode :: [ExitCode] -> ExitCode
closureExitCode = fromMaybe ExitSuccess . find (/= ExitSuccess)
