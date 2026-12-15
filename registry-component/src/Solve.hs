{-# LANGUAGE TypeFamilies #-}

-- | Selects a version of each registry dependency of daml.yaml with pubgrub.
--
-- The solver's variables are the entries only, because a version fixes the
-- versions in its closure.
module Solve
  ( Entry (..)
  , EntryVersion (..)
  , DeclaredBound (..)
  , ForbiddenReason (..)
  , SolveFailure (..)
  , solveEntries
  , joinVersions
  , joinWithAnd
  ) where

import Data.Containers.ListUtils (nubOrd)
import Data.Function (on)
import Data.Functor.Identity (Identity (..))
import Data.List (nub, sort, sortOn)
import Data.Ord (comparing)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Constraint (Constraint, constraintText, matches, matchesEveryVersion)
import PubGrub
  ( Cause (..)
  , Domain (..)
  , Incompatibility (..)
  , Provider (..)
  , SolveError (..)
  , Term (..)
  , externals
  , fact
  , seed
  , solve
  )
import Types.Index (PackagePath, PackageVersion (..), renderPackagePath, renderPackageVersion)
import Types.Shared (VersionNumber, renderVersionNumber)

data EntryVersion = EntryVersion
  { indexVersion :: PackageVersion
  , closure :: Map PackagePath [VersionNumber]
  , bounds :: Map PackagePath [DeclaredBound]
    -- ^ The version-specs that the version and its closure declare.
  , forbiddenReasons :: [ForbiddenReason]
    -- ^ Why the version can't be in any solution.
  , unauditedInClosure :: Map PackagePath [VersionNumber]
    -- ^ The versions in the closure that do not have an audit that passed.
  }

-- | The version-spec of a registry dependency, and the version that declares
-- it.
data DeclaredBound = DeclaredBound
  { constraint :: Constraint
  , declaredBy :: (PackagePath, VersionNumber)
  }

data ForbiddenReason
  = -- | A version in the closure doesn't match its package's constraint in
    -- daml.yaml.
    ClosureOutsideConstraint PackagePath VersionNumber Constraint
  | -- | The version does not have an audit that passed.
    NotAudited
  | -- | A version of the entry's own package in the closure that does not
    -- have an audit that passed.
    ClosureNotAudited PackagePath VersionNumber
  | -- | The version, or a version in its closure, has a failed audit.
    ContainsFailedAudit PackagePath VersionNumber
  deriving stock (Eq, Ord)

-- | The text after the entry's version, for example "is unaudited, ...".
renderForbiddenReason :: (PackagePath, VersionNumber) -> ForbiddenReason -> Text
renderForbiddenReason (entryPath, entryVersion) = \case
  ClosureOutsideConstraint path version constraint ->
    "contains "
      <> renderPackageVersion path version
      <> ", but the project requires "
      <> renderPackagePath path
      <> " "
      <> constraintText constraint
  NotAudited -> "is unaudited, " <> renderAuditRequirement entryPath
  ClosureNotAudited path version ->
    "contains "
      <> renderPackageVersion path version
      <> " (unaudited), "
      <> renderAuditRequirement path
  ContainsFailedAudit path version
    | (path, version) == (entryPath, entryVersion) -> "has a failed audit" <> allowFailedAuditsHint
    | otherwise -> "contains " <> renderPackageVersion path version <> " (failed audit)" <> allowFailedAuditsHint
  where
    allowFailedAuditsHint = ", run the command again with `--allow-failed-audits` to use it"

renderAuditRequirement :: PackagePath -> Text
renderAuditRequirement path = "but the project allows only audited versions of " <> renderPackagePath path

-- | A registry dependency of daml.yaml, as a variable of the solve. Entries
-- are equal when their package paths are.
data Entry = Entry
  { path :: PackagePath
  , constraint :: Constraint
  , requiresAudits :: Bool
    -- ^ The closures of the other entries' versions must contain only audited
    -- versions of the entry's package.
  , versions :: [EntryVersion]
  }

instance Eq Entry where
  (==) = (==) `on` (.path)

instance Ord Entry where
  compare = comparing (.path)

instance Show Entry where
  show entry = show entry.path

-- | The fact of an incompatibility that 'solveEntries' gives the solver. The
-- solver does not read it. The description of a conflict reads the facts at
-- the leaves of the derivation.
data EntryFact
  = -- | The entry has a version that matches its constraint in daml.yaml.
    Requested Entry
  | -- | The entry does not have one of these versions, because they have
    -- forbidden reasons.
    Forbidden Entry (Set VersionNumber)
  | -- | The versions in the first set are compatible only with the second
    -- set of the other entry. The incompatibility has a positive term for the
    -- other entry's incompatible versions, so that a conflict's derivation
    -- contains the other entry's request.
    Compatible Entry (Set VersionNumber) Entry (Set VersionNumber)
  deriving stock (Eq, Show)

instance Domain Entry where
  type ValueOf Entry = VersionNumber
  type SetOf Entry = Set VersionNumber
  type FactOf Entry = EntryFact
  singleton _ = Set.singleton

data SolveFailure
  = NoCompatibleVersions {description :: Text}
  | -- | pubgrub refused our input or broke an invariant. Either is a bug.
    SolverBug {problem :: Text}

-- | Selects a version of each entry, or describes why there is no such
-- selection.
solveEntries :: [Entry] -> Either SolveFailure (Map PackagePath PackageVersion)
solveEntries requestedEntries
  | not (null withoutVersions) = Left NoCompatibleVersions {description = conflictMessage withoutVersions}
  | otherwise =
      case runIdentity (solve mempty (Provider expand) seeds) of
        Right solution ->
          Right
            ( Map.fromList
                [ (entry.path, entryVersion.indexVersion)
                | (entry, version) <- Map.toList solution
                , entryVersion <- entry.versions
                , entryVersion.indexVersion.version == version
                ]
            )
        Left (NoSolution proof) -> Left NoCompatibleVersions {description = describeConflict proof}
        Left failure -> Left SolverBug {problem = Text.pack (show failure)}
  where
    constraints = Map.fromList [(entry.path, entry.constraint) | entry <- requestedEntries]

    -- The versions of each entry in ascending order, with the forbidden
    -- reasons of their closures.
    entries :: [Entry]
    entries =
      sortOn (.path) [entry {versions = sortOn (.indexVersion.version) (map withClosureReasons entry.versions)} | entry <- requestedEntries]

    withClosureReasons entryVersion =
      entryVersion
        { forbiddenReasons =
            entryVersion.forbiddenReasons
              <> [ ClosureOutsideConstraint path version constraint
                 | (path, versions) <- Map.toList entryVersion.closure
                 , Just constraint <- [Map.lookup path constraints]
                 , version <- versions
                 , not (matches constraint version)
                 ]
        }

    -- A solution contains only versions that match the constraints in daml.yaml.
    allowedVersions :: Entry -> (VersionNumber -> Bool) -> [EntryVersion]
    allowedVersions entry inSet =
      [entryVersion | entryVersion <- entry.versions, inSet entryVersion.indexVersion.version, matches entry.constraint entryVersion.indexVersion.version]

    matchingVersions :: Entry -> [EntryVersion]
    matchingVersions entry = allowedVersions entry (const True)

    -- The solve reports only one conflict, so we describe every entry
    -- without a selectable version before it.
    withoutVersions =
      sort [describeRequirement entry matching | (entry, matching) <- unselectable]
        <> sort [describeReason entry.path entryVersion reason | (entry, matching) <- unselectable, entryVersion <- matching, reason <- entryVersion.forbiddenReasons]
      where
        unselectable =
          [ (entry, matching)
          | entry <- entries
          , let matching = matchingVersions entry
          , all (not . null . (.forbiddenReasons)) matching
          ]

    seeds =
      [ seed (Requested entry) entry (Negative (Set.fromList [entryVersion.indexVersion.version | entryVersion <- matchingVersions entry]))
      | entry <- entries
      ]
        <> [ seed (Forbidden entry versions) entry (Positive versions)
           | entry <- entries
           , versions <-
               Map.elems
                 ( Map.fromListWith
                     Set.union
                     [ (entryVersion.forbiddenReasons, Set.singleton entryVersion.indexVersion.version)
                     | entryVersion <- entry.versions
                     , not (null entryVersion.forbiddenReasons)
                     ]
                 )
           ]

    -- The newest version in the offered set that does not have a forbidden
    -- reason, and its compatibility with the other entries.
    expand entry offered =
      pure $ case [entryVersion | entryVersion <- entry.versions, entryVersion.indexVersion.version `Set.member` offered, null entryVersion.forbiddenReasons] of
        [] -> (Nothing, [])
        candidates ->
          let chosen = last candidates
           in ( Just chosen.indexVersion.version
              , [ fact (Compatible entry dependents otherEntry compatible) [(entry, Positive dependents), (otherEntry, Positive incompatible)]
                | otherEntry <- entries
                , otherEntry /= entry
                , let compatible = compatibleVersions entry chosen otherEntry
                      incompatible = Set.fromList [otherVersion.indexVersion.version | otherVersion <- otherEntry.versions] `Set.difference` compatible
                -- Without a fact for a version that is compatible with
                -- every version of the other entry, conflict descriptions
                -- are shorter.
                , not (Set.null incompatible)
                , let dependents =
                        Set.fromList
                          [ entryVersion.indexVersion.version
                          | entryVersion <- entry.versions
                          , compatibleVersions entry entryVersion otherEntry == compatible
                          ]
                ]
              )

    compatibleVersions :: Entry -> EntryVersion -> Entry -> Set VersionNumber
    compatibleVersions entry entryVersion otherEntry =
      Set.fromList
        [ otherVersion.indexVersion.version
        | otherVersion <- otherEntry.versions
        , matchesBounds (versionsByPath entry.path entryVersion) otherVersion.bounds
        , matchesBounds (versionsByPath otherEntry.path otherVersion) entryVersion.bounds
        , null (missingAudits entry otherVersion)
        , null (missingAudits otherEntry entryVersion)
        ]

    missingAudits :: Entry -> EntryVersion -> [VersionNumber]
    missingAudits requiring containing
      | requiring.requiresAudits = Map.findWithDefault [] requiring.path containing.unauditedInClosure
      | otherwise = []

    matchesBounds versionsOfPaths boundsOfPaths =
      and
        [ matches bound.constraint version
        | (path, pathBounds) <- Map.toList boundsOfPaths
        , version <- Map.findWithDefault [] path versionsOfPaths
        , bound <- pathBounds
        ]

    versionsByPath :: PackagePath -> EntryVersion -> Map PackagePath [VersionNumber]
    versionsByPath path entryVersion = Map.insertWith (<>) path [entryVersion.indexVersion.version] entryVersion.closure

    -- Describes the facts at the leaves of the derivation, and leaves out the
    -- incompatibilities that the solver derived from them.
    describeConflict proof =
      conflictMessage (sort requirementDescriptions <> nubOrd (sort (reasonDescriptions <> describeBrokenBounds brokenBounds <> missingAuditDescriptions)))
      where
        leafFacts = nub [leafFact | leaf <- externals proof, Just leafFact <- [factOf leaf.incompCause]]
        factOf = \case
          Seed leafFact -> Just leafFact
          Fact leafFact -> Just leafFact
          -- A NoValues leaf, for an entry without a version in a set that
          -- can be selected, does not get a line: the lines of the requests
          -- list the versions that match each constraint in daml.yaml.
          NoValues _ _ -> Nothing
          Derived _ _ -> Nothing
        requirementDescriptions = [describeRequirement entry (matchingVersions entry) | Requested entry <- leafFacts]
        -- A forbidden reason applies to a set of index versions, but only the
        -- versions that match the constraints in daml.yaml can be in the
        -- solution, so the descriptions list only these versions.
        reasonDescriptions =
          [ describeReason entry.path entryVersion reason
          | Forbidden entry versions <- leafFacts
          , entryVersion <- allowedVersions entry (`Set.member` versions)
          , reason <- entryVersion.forbiddenReasons
          ]
        incompatiblePairs =
          [ ((entry, entryVersion), (otherEntry, otherVersion))
          | Compatible entry dependents otherEntry compatible <- leafFacts
          , entryVersion <- allowedVersions entry (`Set.member` dependents)
          , otherVersion <- allowedVersions otherEntry (`Set.notMember` compatible)
          ]
        brokenBounds =
          concat
            [ collectBrokenBounds entry entryVersion otherEntry otherVersion <> collectBrokenBounds otherEntry otherVersion entry entryVersion
            | ((entry, entryVersion), (otherEntry, otherVersion)) <- incompatiblePairs
            ]
        missingAuditDescriptions =
          concat
            [ describeMissingAudits entry otherEntry.path otherVersion <> describeMissingAudits otherEntry entry.path entryVersion
            | ((entry, entryVersion), (otherEntry, otherVersion)) <- incompatiblePairs
            ]

    describeMissingAudits :: Entry -> PackagePath -> EntryVersion -> [Text]
    describeMissingAudits requiring containingPath containing =
      [ renderPackageVersion containingPath containing.indexVersion.version
          <> " "
          <> renderForbiddenReason (containingPath, containing.indexVersion.version) (ClosureNotAudited requiring.path unauditedVersion)
      | unauditedVersion <- missingAudits requiring containing
      ]

    -- Bounds of @declaring@ and its closure that @containing@ or its closure
    -- doesn't match.
    collectBrokenBounds :: Entry -> EntryVersion -> Entry -> EntryVersion -> [BrokenBound]
    collectBrokenBounds containingEntry containing declaringEntry declaring =
      [ BrokenBound
          { line =
              BoundLine
                { containingEntry
                , containedPath
                , containedVersionIfOther =
                    if containedPath == containingEntry.path && containedVersion == containing.indexVersion.version then Nothing else Just containedVersion
                , boundText = constraintText bound.constraint
                , declaredBy =
                    if bound.declaredBy == (declaringEntry.path, declaring.indexVersion.version)
                      then Nothing
                      else Just (uncurry renderPackageVersion bound.declaredBy)
                , declaringEntry
                }
          , containingVersion = containing.indexVersion.version
          , declaringVersion = declaring.indexVersion.version
          }
      | (containedPath, pathBounds) <- Map.toList declaring.bounds
      , containedVersion <- Map.findWithDefault [] containedPath (versionsByPath containingEntry.path containing)
      , bound <- pathBounds
      , not (matches bound.constraint containedVersion)
      ]

    -- One bound can break for every pair of versions of two entries, so merge
    -- those lines into lines that hold for every pair of their versions.
    describeBrokenBounds :: [BrokenBound] -> [Text]
    describeBrokenBounds brokenBounds =
      [ describeLine line declaringVersions containingVersions
      | ((line, declaringVersions), containingVersions) <- Map.toList containingVersionsByDeclaringVersions
      ]
      where
        declaringVersionsByContainingVersion =
          Map.fromListWith Set.union [((broken.line, broken.containingVersion), Set.singleton broken.declaringVersion) | broken <- brokenBounds]
        containingVersionsByDeclaringVersions =
          Map.fromListWith
            Set.union
            [ ((line, declaringVersions), Set.singleton containingVersion)
            | ((line, containingVersion), declaringVersions) <- Map.toList declaringVersionsByContainingVersion
            ]
        describeLine line declaringVersions containingVersions =
          let (declaringVersionsText, declaringPlural) = describeVersions line.declaringEntry declaringVersions
              declaringRequires = case line.declaredBy of
                Just version -> version <> " (in " <> declaringVersionsText <> ") requires "
                Nothing -> declaringVersionsText <> (if declaringPlural then " require " else " requires ")
              (containing, plural) = describeVersions line.containingEntry containingVersions
              contained = renderPackagePath line.containedPath
              boundText = line.boundText
           in case line.containedVersionIfOther of
                Nothing ->
                  declaringRequires <> contained <> " " <> boundText <> ", but " <> containing <> (if plural then " don't" else " doesn't") <> " match it"
                Just containedVersion ->
                  containing
                    <> (if plural then " contain " else " contains ")
                    <> renderPackageVersion line.containedPath containedVersion
                    <> ", but "
                    <> declaringRequires
                    <> contained
                    <> " "
                    <> boundText

    -- Returns the text and whether it's plural. When the versions are all the
    -- matching versions, the text shows the constraint instead of the list.
    describeVersions :: Entry -> Set VersionNumber -> (Text, Bool)
    describeVersions entry versions
      | Set.size versions > 1 && Set.size versions == length (matchingVersions entry) =
          ( "every version of "
              <> renderPackagePath entry.path
              <> if matchesEveryVersion entry.constraint then "" else " that matches " <> constraintText entry.constraint
          , False
          )
      | otherwise = (joinVersions entry.path (Set.toAscList versions), Set.size versions > 1)

    describeRequirement entry matching
      | null matching =
          "the project requires "
            <> renderPackagePath entry.path
            <> " "
            <> constraintText entry.constraint
            <> ", but the registry index doesn't have a matching version"
      | otherwise =
          "the project requires "
            <> renderPackagePath entry.path
            <> (if matchesEveryVersion entry.constraint then "" else " " <> constraintText entry.constraint)
            <> " ("
            <> (if length matching == 1 then "version " else "versions ")
            <> joinWithAnd (map (renderVersionNumber . (.indexVersion.version)) matching)
            <> ")"

    describeReason path entryVersion reason =
      renderPackageVersion path entryVersion.indexVersion.version <> " " <> renderForbiddenReason (path, entryVersion.indexVersion.version) reason

-- | The containing version's closure has a version that doesn't match a bound
-- in the declaring version's closure. Each closure includes the version itself.
data BrokenBound = BrokenBound
  { line :: BoundLine
  , containingVersion :: VersionNumber
  , declaringVersion :: VersionNumber
  }

-- | The broken bounds that differ only in the containing and the declaring
-- version share a line of the conflict description.
data BoundLine = BoundLine
  { containingEntry :: Entry
  , containedPath :: PackagePath
  , containedVersionIfOther :: Maybe VersionNumber
    -- ^ 'Nothing' when it's the containing version, so that the line holds
    -- for several containing versions.
  , boundText :: Text
  , declaredBy :: Maybe Text
    -- ^ 'Nothing' when the declaring version declares the bound itself.
  , declaringEntry :: Entry
  }
  deriving stock (Eq, Ord)

-- | Versions of a package, for example "acme/lib 1.0.0, 1.1.0 and 2.0.0".
joinVersions :: PackagePath -> [VersionNumber] -> Text
joinVersions path versions = renderPackagePath path <> " " <> joinWithAnd (map renderVersionNumber versions)

conflictMessage :: [Text] -> Text
conflictMessage descriptions = Text.intercalate "\n  " ("can't choose versions of the registry dependencies" : descriptions)

-- | Joins texts in the form "a, b and c".
joinWithAnd :: [Text] -> Text
joinWithAnd = \case
  [] -> ""
  [text] -> text
  texts -> Text.intercalate ", " (init texts) <> " and " <> last texts
