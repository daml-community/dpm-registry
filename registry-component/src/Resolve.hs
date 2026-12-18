-- | Version selection for a project's registry dependencies, and their pins
-- in data-dependencies.
module Resolve
  ( ResolveError (..)
  , Solution (..)
  , solve
  , auditPreferenceNotices
  , failedAuditPinWarnings
  , UpdatePlan (..)
  , planUpdate
  , PinnedVersion (..)
  , PinChange (..)
  , pinnedVersionChanges
  , renderPinChange
  , pinChangeLine
  , addsNewDars
  , auditHints
  , dependenciesFromPins
  , readPinnedDependencies
  ) where

import Audit (renderAuditState)
import Control.Exception (Exception (..))
import Control.Monad (foldM)
import Data.Aeson (ToJSON (..), Value (..))
import Data.Bifunctor (first)
import Data.Either (partitionEithers, rights)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Set (Set)
import Data.Map.Strict (Map)
import qualified Data.Map.Merge.Strict as Merge
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Traversable (for)
import DamlYaml (ArtifactLocation, DamlYaml (..), DependencyEntry (..), DependencySource (..), renderDependencySource, Registry (..), RegistryEntry (..), artifactLocationMatchesRegistry, entryAuditPolicy, renderArtifactLocation, renderRegistryEntry, withRegistryDependencies)
import Constraint (Constraint, constraintText, matches)
import DamlYaml.Edit (ListReplacement (..))
import RegistryIndex (indexSyncHint, versionsByOciReference)
import Solve (DeclaredBound (..), Entry (..), EntryVersion (..), ForbiddenReason (..), SolveFailure (..), joinVersions, joinWithAnd, solveEntries)
import Types.Index
  ( AuditPolicy (..)
  , renderAuditPolicy
  , ClosureError
  , Index (..)
  , IndexEntries
  , OciReference
  , PackagePath
  , PackageVersion (..)
  , packageVersionAudited
  , packageVersionInsecure
  , packageVersionAuditState
  , packageVersionPrincipalAudit
  , AuditState
  , PinnedVersionOutsideConstraint
  , PinnedDependencyError (..)
  , RegistryDependency (..)
  , DependentVersion (..)
  , indexClosure
  , indexEntries
  , indexEntryList
  , pinnedDependencyFromVersions
  , indentedClosureErrorLines
  , renderIncompatibleDependencies
  , renderPackageNotInIndex
  , renderPackagePath
  , renderPackageVersion
  , renderPinnedVersionOutsideConstraint
  , versionClosure
  )
import Types.Audit (Audit (auditId), AuditId (..))
import Types.Shared (VersionNumber, renderVersionNumber)

data ResolveError
  = PackageNotInIndex {path :: PackagePath}
  | MissingArtifactLocation
  | MissingArtifactLocationMapping {artifactLocation :: ArtifactLocation}
  | ArtifactLocationMismatch {artifactLocation :: ArtifactLocation}
  | ClosureProblems
      { path :: PackagePath
      , version :: VersionNumber
      , closureErrors :: NonEmpty ClosureError
      }
    -- ^ The version's closure in the registry index is inconsistent.
  | ProjectClosureProblems {closureErrors :: NonEmpty ClosureError}
  | Conflict {message :: Text}
  | SolverFailed {problem :: Text}
  | UnknownPin {pin :: Text}
  | MissingPin {path :: PackagePath}
  | DuplicatePins {path :: PackagePath, versions :: [VersionNumber]}
  | PinOutsideConstraint {outsideConstraint :: PinnedVersionOutsideConstraint}
  | AuditDowngrade {refusedDowngrades :: NonEmpty RefusedAuditDowngrade}

instance Show ResolveError where
  show = displayException

instance Exception ResolveError where
  displayException = Text.unpack . \case
    PackageNotInIndex path ->
      renderPackageNotInIndex path <> indexSyncHint
    MissingArtifactLocation ->
      "daml.yaml doesn't have registry.artifact-location\n  set it to the name of the registry's entry in artifact-locations"
    MissingArtifactLocationMapping {artifactLocation} ->
      "daml.yaml: registry.artifact-location is "
        <> renderArtifactLocation artifactLocation
        <> ", but artifact-locations doesn't define it"
    ArtifactLocationMismatch {artifactLocation} ->
      "daml.yaml: " <> renderArtifactLocation artifactLocation <> " does not match the OCI registry of the registry index"
    ClosureProblems path version problems ->
      Text.intercalate "\n" $
        ("the dependencies of " <> renderPackageVersion path version <> " in the registry index have problems")
          : indentedClosureErrorLines problems
    ProjectClosureProblems problems -> renderIncompatibleDependencies problems
    Conflict description -> description
    SolverFailed problem -> "internal error of the solver: " <> problem
    UnknownPin {pin} ->
      "daml.yaml: the registry index doesn't have " <> pin <> " from data-dependencies" <> indexSyncHint
    MissingPin {path} ->
      "daml.yaml: data-dependencies doesn't have an entry for "
        <> renderPackagePath path
        <> " from registry-dependencies\n  to add it, run `dpm registry update`"
    DuplicatePins {path, versions} ->
      "daml.yaml: data-dependencies has multiple entries for "
        <> renderPackagePath path
        <> ": "
        <> Text.intercalate ", " (map renderVersionNumber versions)
        <> "\n  to update data-dependencies, run `dpm registry update`"
    PinOutsideConstraint outside ->
      "daml.yaml: "
        <> renderPinnedVersionOutsideConstraint "data-dependencies has" outside
        <> "\n  to update data-dependencies, run `dpm registry update`"
    AuditDowngrade {refusedDowngrades} ->
      Text.intercalate "\n" $
        concat
          [ (packageText <> " has the audit policy \"" <> renderAuditPolicy PreferAudits <> "\", and this command would give it unaudited versions")
              : map
                ("  " <>)
                ( ["the project has only audited versions of " <> packageText <> " now: " <> joinWithAnd (map renderVersionNumber refused.auditedVersionsNow)]
                    <> unmetAuditPreferenceReasons refused.unmetPreference
                    <> [ "to use "
                           <> joinVersions refused.unmetPreference.packagePath refused.unmetPreference.unauditedVersions
                           <> " (unaudited), run the command again with `--allow-audit-downgrade`"
                       ]
                )
          | refused <- toList refusedDowngrades
          , let packageText = renderPackagePath refused.unmetPreference.packagePath
          ]

pinLocation :: Index -> DamlYaml -> Either ResolveError ArtifactLocation
pinLocation index damlYaml = do
  artifactLocation <- maybe (Left MissingArtifactLocation) Right damlYaml.registry.artifactLocation
  definition <-
    maybe (Left MissingArtifactLocationMapping {artifactLocation}) Right $
      Map.lookup artifactLocation damlYaml.artifactLocations
  if artifactLocationMatchesRegistry index.ociRegistry definition
    then Right artifactLocation
    else Left ArtifactLocationMismatch {artifactLocation}

data Solution = Solution
  { selectedVersions :: Map PackagePath PackageVersion
  , selectedClosure :: IndexEntries
  , packagesWithUnmetAuditPreference :: [PackagePath]
  }

-- | Selects a compatible version of each registry dependency. Without
-- @allowFailedAudits@, it skips the versions that have a failed audit or have
-- a transitive dependency with one.
--
-- Entries with 'PreferAudits' get audited versions where a solution allows it.
-- We require audits for all of them at once, and if that fails, for one at a
-- time, dependencies first, so a package's preference can't lose to a
-- package that contains it.
solve :: Index -> DamlYaml -> Bool -> Either ResolveError Solution
solve index damlYaml allowFailedAudits =
  case solveRequiringAudits (pathsRequiringAudits <> Set.fromList pathsPreferringAudits) of
    Left failure | dependsOnSelection failure -> do
      requiringAuditsWherePossible <-
        foldM
          ( \requiring path -> case solveRequiringAudits (Set.insert path requiring) of
              Right _ -> Right (Set.insert path requiring)
              Left pathFailure
                | dependsOnSelection pathFailure -> Right requiring
                | otherwise -> Left pathFailure
          )
          pathsRequiringAudits
          pathsPreferringAudits
      solution <- solveRequiringAudits requiringAuditsWherePossible
      pure solution {packagesWithUnmetAuditPreference = filter (`Set.notMember` requiringAuditsWherePossible) pathsPreferringAudits}
    result -> result
  where
    -- A conflict, or a selection whose versions together have closure
    -- problems. The other failures come from the index or from a bug.
    dependsOnSelection = \case
      Conflict {} -> True
      ProjectClosureProblems {} -> True
      _ -> False
    registryEntries = damlYaml.registryDependencies
    pathsRequiringAudits = Set.fromList [entry.path | entry <- registryEntries, entryAuditPolicy damlYaml entry == RequireAudits]
    pathsPreferringAudits =
      map (.path) (dependenciesFirst [entry | entry <- registryEntries, entryAuditPolicy damlYaml entry == PreferAudits])
    solveRequiringAudits = solveWithAuditRequirements index damlYaml allowFailedAudits
    entries = indexEntries index
    pathsInClosuresOf entry =
      Set.fromList
        [ closurePath
        | version <- maybe [] Map.elems (Map.lookup entry.path entries)
        , matches entry.constraint version.version
        , Right closure <- [versionClosure entry.path version entries]
        , (closurePath, _) <- indexEntryList closure
        ]
    -- Across versions, two packages can contain each other. Then the order of
    -- daml.yaml decides.
    dependenciesFirst = \case
      [] -> []
      remaining@(firstEntry : _) ->
        let containsAnotherRemaining entry =
              any (\other -> other.path /= entry.path && other.path `Set.member` pathsInClosuresOf entry) remaining
            next = fromMaybe firstEntry (find (not . containsAnotherRemaining) remaining)
         in next : dependenciesFirst (filter ((/= next.path) . (.path)) remaining)

-- | The solve works on package paths, so it fails when the selected versions
-- contain one package name under two paths, even if other versions avoid that.
solveWithAuditRequirements :: Index -> DamlYaml -> Bool -> Set PackagePath -> Either ResolveError Solution
solveWithAuditRequirements index damlYaml allowFailedAudits pathsRequiringAudits = do
  let entries = indexEntries index
  entriesToSolve <- for damlYaml.registryDependencies $ \entry -> do
    versions <- maybe (Left (PackageNotInIndex entry.path)) Right (Map.lookup entry.path entries)
    let requiresAudits = entry.path `Set.member` pathsRequiringAudits
    entryVersions <- for (Map.elems versions) $ \version -> do
      closure <- first (ClosureProblems entry.path version.version) (versionClosure entry.path version entries)
      let closureVersions = indexEntryList closure
          auditReasons
            | requiresAudits =
                [NotAudited | not (packageVersionAudited version)]
                  <> [ ClosureNotAudited entry.path closureVersion.version
                     | (path, closureVersion) <- closureVersions
                     , path == entry.path
                     , not (packageVersionAudited closureVersion)
                     ]
            | otherwise = []
          failedAuditReasons
            | allowFailedAudits = []
            | otherwise =
                [ ContainsFailedAudit path containedVersion.version
                | (path, containedVersion) <- (entry.path, version) : closureVersions
                , packageVersionInsecure containedVersion
                ]
      pure
        EntryVersion
          { indexVersion = version
          , closure = Map.fromListWith (flip (<>)) [(path, [closureVersion.version]) | (path, closureVersion) <- closureVersions]
          , bounds =
              Map.fromListWith
                (flip (<>))
                [ (dependency.path, [DeclaredBound {constraint = dependency.versionSpec, declaredBy = (declaringPath, declaringVersion.version)}])
                | (declaringPath, declaringVersion) <- (entry.path, version) : closureVersions
                , dependency <- declaringVersion.dependencies
                ]
          , forbiddenReasons = failedAuditReasons <> auditReasons
          , unauditedInClosure =
              Map.fromListWith (flip (<>)) [(path, [closureVersion.version]) | (path, closureVersion) <- closureVersions, not (packageVersionAudited closureVersion)]
          }
    pure Entry {path = entry.path, constraint = entry.constraint, requiresAudits, versions = entryVersions}
  selectedVersions <-
    first
      ( \case
          NoCompatibleVersions {description} -> Conflict description
          SolverBug {problem} -> SolverFailed problem
      )
      (solveEntries entriesToSolve)
  selectedClosure <-
    first ProjectClosureProblems $
      indexClosure [DependentVersion {path, version = version.version, dependencies = version.dependencies} | (path, version) <- Map.toList selectedVersions] entries
  pure Solution {selectedVersions, selectedClosure, packagesWithUnmetAuditPreference = []}

-- | What @update@ writes to daml.yaml and what it prints.
data UpdatePlan = UpdatePlan
  { replacements :: [ListReplacement]
  , changes :: [PinChange]
  }

-- | Replaces the pins in data-dependencies with one pin per registry entry,
-- after the other entries. damlc reads every DALF in a pinned DAR, so the
-- versions in its closure don't need pins.
planUpdate :: Index -> DamlYaml -> Map PackagePath PackageVersion -> Bool -> Either ResolveError UpdatePlan
planUpdate index damlYaml solvedVersions registryDependenciesChanged = do
  location <- pinLocation index damlYaml
  let versions = [version | entry <- damlYaml.registryDependencies, Just version <- [Map.lookup entry.path solvedVersions]]
      isPin entry = case entry.source of
        InArtifactLocation {artifactLocation} -> artifactLocation == location
        DirectSource _ -> False
      newDataDependencies =
        filter (not . isPin) damlYaml.dataDependencies
          <> [ DependencyEntry {source = InArtifactLocation {artifactLocation = location, reference = version.ociReference}, mainPackageId = Nothing}
             | version <- versions
             ]
  pure
    UpdatePlan
      { replacements =
          ListReplacement {key = "data-dependencies", entries = map toJSON newDataDependencies}
            : [ ListReplacement {key = "registry-dependencies", entries = [String (renderRegistryEntry entry) | entry <- damlYaml.registryDependencies]}
              | registryDependenciesChanged
              ]
      , changes = pinChanges index location damlYaml.dataDependencies newDataDependencies
      }

-- | The changes of the pins in data-dependencies. The OCI
-- reference of an entry that @update@ wrote identifies its version.
pinChanges :: Index -> ArtifactLocation -> [DependencyEntry] -> [DependencyEntry] -> [PinChange]
pinChanges index location oldEntries newEntries =
  pinnedVersionChanges (map pinnedVersion oldVersions) (map pinnedVersion newVersions) pinsNotInIndex
  where
    (pinsNotInIndex, oldVersions) = partitionEithers (pinnedVersionsOfEntries (versionsByOciReference index) location oldEntries)
    newVersions = rights (pinnedVersionsOfEntries (versionsByOciReference index) location newEntries)
    pinnedVersion (path, version) = PinnedVersion {path, version = version.version, auditState = packageVersionAuditState version}

-- | A version of a registry package in data-dependencies.
data PinnedVersion = PinnedVersion
  { path :: PackagePath
  , version :: VersionNumber
  , auditState :: AuditState
  }

data PinChange
  = VersionAdded {added :: PinnedVersion}
  | VersionRemoved {removed :: PinnedVersion}
  | VersionReplaced {removed :: PinnedVersion, added :: PinnedVersion}
  | PinNotInIndexRemoved {pinNotInIndex :: Text}

-- | A package can have several old pins when daml.yaml was edited by hand, so
-- every old pin that the new pins don't keep is reported.
pinnedVersionChanges :: [PinnedVersion] -> [PinnedVersion] -> [Text] -> [PinChange]
pinnedVersionChanges oldVersions newVersions pinsNotInIndex =
  concat
    ( Map.elems
        ( Merge.merge
            (Merge.mapMissing (\_ removed -> map (\removedVersion -> VersionRemoved {removed = removedVersion}) removed))
            (Merge.mapMissing (\_ added -> map (\addedVersion -> VersionAdded {added = addedVersion}) added))
            (Merge.zipWithMatched (\_ removed added -> changesOfPackage removed added))
            (byPath oldVersions)
            (byPath newVersions)
        )
    )
    <> [PinNotInIndexRemoved {pinNotInIndex} | pinNotInIndex <- pinsNotInIndex]
  where
    byPath versions = Map.fromListWith (flip (<>)) [(pinned.path, [pinned]) | pinned <- versions]
    changesOfPackage oldPins newPins =
      let hasVersionOf pins pinned = any ((== pinned.version) . (.version)) pins
          removedPins = filter (not . hasVersionOf newPins) oldPins
          addedPins = filter (not . hasVersionOf oldPins) newPins
       in case (removedPins, addedPins) of
            (removed : otherRemovedPins, [added]) ->
              VersionReplaced {removed, added} : map (\removedPin -> VersionRemoved {removed = removedPin}) otherRemovedPins
            _ ->
              map (\removedPin -> VersionRemoved {removed = removedPin}) removedPins
                <> map (\addedPin -> VersionAdded {added = addedPin}) addedPins

renderPinChange :: PinChange -> Text
renderPinChange = \case
  VersionAdded {added} -> "Adding " <> renderPackageVersion added.path added.version <> " (" <> renderAuditState added.auditState <> ")"
  VersionRemoved {removed} -> "Removing " <> renderPackageVersion removed.path removed.version
  VersionReplaced {removed, added} ->
    (if added.version < removed.version then "Downgrading " else "Updating ")
      <> renderPackagePath added.path
      <> " "
      <> renderVersionNumber removed.version
      <> " -> "
      <> renderVersionNumber added.version
      <> " ("
      <> ( if removed.auditState == added.auditState
             then renderAuditState added.auditState
             else renderAuditState removed.auditState <> " -> " <> renderAuditState added.auditState
         )
      <> ")"
  PinNotInIndexRemoved {pinNotInIndex} -> "Removing " <> pinNotInIndex <> " (not in the registry index)"

-- | Splits off the change of the package's pin, as the line under its
-- registry entry. An unchanged pin gets a line too.
pinChangeLine :: Solution -> PackagePath -> [PinChange] -> (Maybe Text, [PinChange])
pinChangeLine solution path changes =
  case break (isJust . lineOfChange) changes of
    (before, change : after) -> (lineOfChange change, before <> after)
    (_, []) -> (unchangedPinLine, changes)
  where
    packageText = renderPackagePath path
    versionWithAuditState version auditState = renderVersionNumber version <> " (" <> renderAuditState auditState <> ")"
    lineOfChange = \case
      VersionAdded {added}
        | added.path == path -> Just ("Pinning " <> packageText <> " " <> versionWithAuditState added.version added.auditState)
      VersionRemoved {removed}
        | removed.path == path -> Just ("Unpinning " <> renderPackageVersion path removed.version)
      VersionReplaced {removed, added}
        | added.path == path ->
            Just
              ( "Pinning "
                  <> packageText
                  <> " "
                  <> versionWithAuditState added.version added.auditState
                  <> " instead of "
                  <> versionWithAuditState removed.version removed.auditState
              )
      _ -> Nothing
    unchangedPinLine = do
      version <- Map.lookup path solution.selectedVersions
      pure ("Pinning " <> packageText <> " " <> versionWithAuditState version.version (packageVersionAuditState version))

addsNewDars :: [PinChange] -> Bool
addsNewDars = any $ \case
  VersionAdded {} -> True
  VersionReplaced {} -> True
  _ -> False

-- | Hints to add @--audited@. An entry gets one when it doesn't have an audit
-- policy, the project's is 'IgnoreAudits', the solution has unaudited
-- versions of its package, and a solve with audits on the entry succeeds.
auditHints :: Index -> DamlYaml -> Bool -> Solution -> [Text]
auditHints index damlYaml allowFailedAudits solution =
  concat
    [ [ "Hint: "
          <> joinVersions entry.path unauditedVersions
          <> (if length unauditedVersions == 1 then " is" else " are")
          <> " unaudited"
      , "  to use only audited versions of "
          <> renderPackagePath entry.path
          <> ", run `dpm registry add "
          <> renderPackagePath entry.path
          <> " --audited`"
      ]
    | entry <- damlYaml.registryDependencies
    , isNothing entry.auditPolicy
    , damlYaml.registry.auditPolicy == IgnoreAudits
    , Just versionsOfEntry <- [Map.lookup entry.path entries]
    , let unauditedVersions = unauditedSelectedVersions solution entry.path
    , not (null unauditedVersions)
    , -- Most entries do not have an audited version, and for them the solve
      -- with audited fails, so skip it.
      any (\otherVersion -> packageVersionAudited otherVersion && matches entry.constraint otherVersion.version) (Map.elems versionsOfEntry)
    , Right _ <- [solve index (withAudited entry) allowFailedAudits]
    ]
  where
    entries = indexEntries index
    withAudited entry = withRegistryDependencies (map (markAudited entry) damlYaml.registryDependencies) damlYaml
    markAudited entry other
      | other.path == entry.path = RegistryEntry {path = other.path, constraint = other.constraint, auditPolicy = Just RequireAudits}
      | otherwise = other

withClosures :: IndexEntries -> [(PackagePath, PackageVersion)] -> Either ResolveError [(PackagePath, PackageVersion)]
withClosures entries versions =
  fmap concat . for versions $ \(path, version) ->
    ((path, version) :) . indexEntryList <$> first (ClosureProblems path version.version) (versionClosure path version entries)

-- | The versions of a package that are not audited, in the selected versions
-- and their closures.
unauditedSelectedVersions :: Solution -> PackagePath -> [VersionNumber]
unauditedSelectedVersions solution path =
  Set.toAscList $
    Set.fromList
      [ version.version
      | (versionPath, version) <- Map.toList solution.selectedVersions <> indexEntryList solution.selectedClosure
      , versionPath == path
      , not (packageVersionAudited version)
      ]

data UnmetAuditPreference = UnmetAuditPreference
  { packagePath :: PackagePath
  , unauditedVersions :: [VersionNumber]
  , cause :: UnmetAuditPreferenceCause
  }

data UnmetAuditPreferenceCause
  = NoAuditedVersion
  | NoAuditedVersionMatches Constraint
  | ContainedInOtherDependencies {containedVersions :: [ContainedVersion]}
  | AuditedVersionsContainPackagesWithAuditPolicies
      { containedVersions :: [ContainedVersion]
      , otherPolicies :: [(PackagePath, AuditPolicy)]
      }
  | NoAuditedVersionWorks

data ContainedVersion = ContainedVersion
  { containingPath :: PackagePath
  , containingVersion :: VersionNumber
  , containedPath :: PackagePath
  , containedVersion :: VersionNumber
  }

data RefusedAuditDowngrade = RefusedAuditDowngrade
  { auditedVersionsNow :: [VersionNumber]
  , unmetPreference :: UnmetAuditPreference
  }

-- | The cause is the first reason found, not every reason why no selection
-- with audited versions works.
unmetAuditPreference :: Index -> DamlYaml -> Solution -> RegistryEntry -> UnmetAuditPreference
unmetAuditPreference index damlYaml solution entry =
  UnmetAuditPreference
    { packagePath = entry.path
    , unauditedVersions = unauditedSelectedVersions solution entry.path
    , cause
    }
  where
    entries = indexEntries index
    registryEntries = damlYaml.registryDependencies
    unauditedVersionsInClosure containingPath containing =
      [ ContainedVersion {containingPath, containingVersion = containing.version, containedPath, containedVersion = contained.version}
      | Right closure <- [versionClosure containingPath containing entries]
      , (containedPath, contained) <- indexEntryList closure
      , not (packageVersionAudited contained)
      ]
    containedInOtherDependencies =
      [ contained
      | (containingPath, containing) <- Map.toList solution.selectedVersions
      , containingPath /= entry.path
      , contained <- unauditedVersionsInClosure containingPath containing
      , contained.containedPath == entry.path
      ]
    metAuditPoliciesOfOtherEntries =
      Map.fromList
        [ (other.path, policy)
        | other <- registryEntries
        , other.path /= entry.path
        , let policy = entryAuditPolicy damlYaml other
        , policy == RequireAudits || (policy == PreferAudits && other.path `notElem` solution.packagesWithUnmetAuditPreference)
        ]
    auditedVersions = filter packageVersionAudited (maybe [] Map.elems (Map.lookup entry.path entries))
    matchingAuditedVersions = filter (matches entry.constraint . (.version)) auditedVersions
    containedInMatchingAuditedVersions =
      [ contained
      | version <- matchingAuditedVersions
      , contained <- unauditedVersionsInClosure entry.path version
      , contained.containedPath `Map.member` metAuditPoliciesOfOtherEntries
      ]
    cause
      | null auditedVersions = NoAuditedVersion
      | null matchingAuditedVersions = NoAuditedVersionMatches entry.constraint
      | not (null containedInOtherDependencies) = ContainedInOtherDependencies {containedVersions = containedInOtherDependencies}
      | not (null containedInMatchingAuditedVersions) =
          AuditedVersionsContainPackagesWithAuditPolicies
            { containedVersions = containedInMatchingAuditedVersions
            , otherPolicies =
                [ (path, policy)
                | path <- nubOrd (map (.containedPath) containedInMatchingAuditedVersions)
                , Just policy <- [Map.lookup path metAuditPoliciesOfOtherEntries]
                ]
            }
      | otherwise = NoAuditedVersionWorks

unmetAuditPreferenceReasons :: UnmetAuditPreference -> [Text]
unmetAuditPreferenceReasons unmet = case unmet.cause of
  NoAuditedVersion -> [packageText <> " doesn't have any audited version"]
  NoAuditedVersionMatches constraint ->
    ["no audited version of " <> packageText <> " matches the constraint " <> constraintText constraint]
  ContainedInOtherDependencies {containedVersions} ->
    [ renderPackageVersion contained.containingPath contained.containingVersion
        <> " contains "
        <> packageText
        <> " "
        <> renderVersionNumber contained.containedVersion
        <> " (unaudited)"
    | contained <- containedVersions
    ]
      <> ["so the policy doesn't apply, and " <> packageText <> " gets its newest matching version"]
  AuditedVersionsContainPackagesWithAuditPolicies {containedVersions, otherPolicies} ->
    [ packageText
        <> " "
        <> renderVersionNumber contained.containingVersion
        <> " (audited) contains "
        <> renderPackageVersion contained.containedPath contained.containedVersion
        <> " (unaudited)"
    | contained <- containedVersions
    ]
      <> [ renderPackagePath path
             <> " (contained by "
             <> packageText
             <> ") has the audit policy "
             <> "\""
             <> renderAuditPolicy policy
             <> (if policy == PreferAudits then "\" too" else "\"")
             <> ", so "
             <> renderPackagePath path
             <> " goes first"
         | (path, policy) <- otherPolicies
         ]
  NoAuditedVersionWorks -> ["no audited version of " <> packageText <> " works with the other dependencies"]
  where
    packageText = renderPackagePath unmet.packagePath

-- | Warnings for the packages whose audit preference the solution doesn't
-- meet. Without @allowAuditDowngrade@, fails with 'AuditDowngrade' instead
-- when the pins have only audited versions of such a package.
auditPreferenceNotices :: Index -> DamlYaml -> Solution -> Bool -> Either ResolveError [Text]
auditPreferenceNotices index damlYaml solution allowAuditDowngrade = do
  pinnedVersions <- pinnedVersionsWithClosures index damlYaml
  let refusedDowngrades =
        [ RefusedAuditDowngrade {auditedVersionsNow = Set.toAscList (Set.fromList (map (.version) versionsOfPackage)), unmetPreference}
        | unmetPreference <- unmetPreferences
        , let versionsOfPackage = [version | (path, version) <- pinnedVersions, path == unmetPreference.packagePath]
        , not (null versionsOfPackage)
        , all packageVersionAudited versionsOfPackage
        ]
  case nonEmpty refusedDowngrades of
    Just downgrades | not allowAuditDowngrade -> Left AuditDowngrade {refusedDowngrades = downgrades}
    _ ->
      Right
        [ line
        | unmet <- unmetPreferences
        , let packageText = renderPackagePath unmet.packagePath
        , line <-
            ( "Warning: "
                <> packageText
                <> " has the audit policy \""
                <> renderAuditPolicy PreferAudits
                <> "\", but the project uses "
                <> joinVersions unmet.packagePath unmet.unauditedVersions
                <> " (unaudited)"
            )
              : map ("  " <>) (unmetAuditPreferenceReasons unmet)
        ]
  where
    registryEntries = damlYaml.registryDependencies
    unmetPreferences =
      [ unmetAuditPreference index damlYaml solution entry
      | path <- solution.packagesWithUnmetAuditPreference
      , Just entry <- [find ((== path) . (.path)) registryEntries]
      ]

-- | One warning for each version with a failed audit among the pins and
-- their closures.
failedAuditPinWarnings :: Index -> DamlYaml -> Either ResolveError [Text]
failedAuditPinWarnings index damlYaml
  | null damlYaml.registryDependencies = Right []
  | otherwise = do
      pinnedVersions <- pinnedVersionsWithClosures index damlYaml
      let versionsWithFailedAudits = Map.fromList [((path, version.version), version) | (path, version) <- pinnedVersions, packageVersionInsecure version]
      pure
        [ line
        | ((path, versionNumber), version) <- Map.toList versionsWithFailedAudits
        , line <-
            [ "Warning: "
                <> renderPackageVersion path versionNumber
                <> maybe
                  " has a failed audit"
                  (\audit -> case audit.auditId of AuditId auditId -> " has the failed audit " <> auditId)
                  (packageVersionPrincipalAudit version)
            , "  to replace it, run `dpm registry update`"
            ]
        ]

pinnedVersionsWithClosures :: Index -> DamlYaml -> Either ResolveError [(PackagePath, PackageVersion)]
pinnedVersionsWithClosures index damlYaml = do
  location <- pinLocation index damlYaml
  withClosures (indexEntries index) (rights (pinnedVersionsOfEntries (versionsByOciReference index) location damlYaml.dataDependencies))

dependenciesFromPins :: Map OciReference (PackagePath, PackageVersion) -> ArtifactLocation -> DamlYaml -> Either ResolveError [RegistryDependency]
dependenciesFromPins byReference location damlYaml = do
  pinned <-
    for (pinnedVersionsOfEntries byReference location damlYaml.dataDependencies) $ \case
      Left entry -> Left UnknownPin {pin = entry}
      Right (path, version) -> Right (path, version.version)
  for damlYaml.registryDependencies $ \entry ->
    first (pinningError entry) $
      pinnedDependencyFromVersions
        entry.path
        entry.constraint
        [version | (path, version) <- pinned, path == entry.path]
        (entryAuditPolicy damlYaml entry)
  where
    pinningError entry = \case
      MissingPinnedVersion -> MissingPin {path = entry.path}
      MultiplePinnedVersions {versions} -> DuplicatePins {path = entry.path, versions}
      PinnedDependencyOutsideConstraint outside -> PinOutsideConstraint outside

-- | The version of each pin, or the pin when the registry index
-- doesn't have its OCI reference.
pinnedVersionsOfEntries :: Map OciReference (PackagePath, PackageVersion) -> ArtifactLocation -> [DependencyEntry] -> [Either Text (PackagePath, PackageVersion)]
pinnedVersionsOfEntries byReference location listEntries =
  [ maybe (Left (renderDependencySource entry.source)) Right (Map.lookup reference byReference)
  | entry@DependencyEntry {source = InArtifactLocation {artifactLocation, reference}} <- listEntries
  , artifactLocation == location
  ]

-- | The registry dependencies with the versions of their pins.
readPinnedDependencies :: Index -> DamlYaml -> Either ResolveError [RegistryDependency]
readPinnedDependencies index damlYaml = do
  location <- pinLocation index damlYaml
  dependenciesFromPins (versionsByOciReference index) location damlYaml
