-- | The output of @info@, @search@ and @tree@, which show what the registry
-- index has.
module Describe
  ( DescribeError (..)
  , describePackage
  , searchPackages
  , dependencyTree
  ) where

import Audit (ReportStatus (Valid), renderAuditDate, renderAuditState, renderReportStatus, reportStatus)
import Constraint (constraintText)
import Control.Exception (Exception (..))
import Control.Monad (unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, execStateT, get, modify')
import Data.Foldable (for_)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Output (alignColumns)
import RegistryIndex (indexSyncHint)
import Types.Audit (Assessment (..), Audit (..), RepositoryAudit (..), renderDecision)
import Types.Identity (Identity (..), IdentityMeta (..))
import Types.Index
import Types.Shared (DarDigest (..), VersionNumber, renderIdentityName, renderLfVersion, renderPackageId, renderSha256, renderVersionNumber)

data DescribeError
  = PackageMissing PackagePath
  | VersionMissing PackagePath VersionNumber [VersionNumber]
    -- ^ The version and the versions that the index has, the newest first.
  | PinnedVersionMissing PackagePath VersionNumber

instance Show DescribeError where
  show = displayException

instance Exception DescribeError where
  displayException = Text.unpack . \case
    PackageMissing path ->
      renderPackageNotInIndex path <> indexSyncHint
    VersionMissing path version versions ->
      renderMissingVersion path version
        <> "\n  it has the versions "
        <> Text.intercalate ", " (map renderVersionNumber versions)
    PinnedVersionMissing path version ->
      renderMissingVersion path version <> indexSyncHint

renderMissingVersion :: PackagePath -> VersionNumber -> Text
renderMissingVersion path version =
  "the registry index doesn't have version "
    <> renderVersionNumber version
    <> " of "
    <> renderPackagePath path

alignPlainColumns :: [[Text]] -> [Text]
alignPlainColumns = alignColumns . map (map (\cell -> (cell, cell)))

-- | The output of @info@.
describePackage :: Index -> PackagePath -> Maybe VersionNumber -> Either DescribeError [Text]
describePackage index path requestedVersion = do
  package <- maybe (Left (PackageMissing path)) Right (find ((== path) . (.path)) index.packages)
  let versions = newestFirst package.versions
      renderedPath = renderPackagePath path
  case requestedVersion of
    Nothing ->
      Right $
        ( case versions of
            newest : _ -> renderedPath <> ": " <> newest.description
            [] -> renderedPath <> " does not have any versions"
        )
          : alignPlainColumns
            [ [renderVersionNumber version.version, "LF " <> renderLfVersion version.lfVersion, renderAuditState (packageVersionAudited version)]
            | version <- versions
            ]
    Just versionNumber -> do
      version <-
        maybe (Left (VersionMissing path versionNumber (map (.version) versions))) Right $
          find ((== versionNumber) . (.version)) versions
      let field label values = case values of
            [] -> [[label, "none"]]
            firstValue : otherValues -> [label, firstValue] : [["", value] | value <- otherValues]
          dependencyLines dependencies =
            [ renderPackagePath dependency.path <> " " <> constraintText dependency.versionSpec <> " (" <> renderVersionNumber dependency.pinnedVersion <> ")"
            | dependency <- dependencies
            ]
          auditLine audit =
            Text.intercalate ", " $
              [ auditorName audit.report.auditor
              , renderDecision audit.report.assessment.decision
              , renderAuditDate audit.report.assessment.date
              ]
                <> case reportStatus audit of
                  Valid -> []
                  status -> [renderReportStatus status]
          packageId = renderPackageId version.mainPackageId
          DarDigest darDigest = version.darDigest
      Right $
        (renderPackageVersion path version.version <> ": " <> version.description)
          : alignPlainColumns
            ( concat
                [ field "LF version:" [renderLfVersion version.lfVersion]
                , field "main package id:" [packageId]
                , field "DAR digest:" [renderSha256 darDigest]
                , field "OCI reference:" [version.ociReference]
                , field "dependencies:" (dependencyLines version.dependencies)
                , field "audits:" (map auditLine version.audits)
                ]
            )
  where
    auditorName auditor =
      maybe (renderIdentityName auditor) (.meta.name) (Map.lookup auditor index.identities)

-- | The output of @search@. When only a main package id matches, the package
-- shows the newest version with that id.
searchPackages :: Index -> Text -> [Text]
searchPackages index term =
  case alignPlainColumns (concatMap matchOf index.packages) of
    [] -> ["The registry index does not have a package that matches " <> term]
    matches -> matches
  where
    lowercaseTerm = Text.toLower term
    contains text = lowercaseTerm `Text.isInfixOf` Text.toLower text
    matchOf package = case newestFirst package.versions of
      [] -> []
      versions@(newest : _)
        | contains (renderPackagePath package.path) || contains newest.description ->
            [row package newest ""]
        | Just version <- find (contains . renderPackageId . (.mainPackageId)) versions ->
            [row package version " (package id)"]
        | otherwise -> []
    row package version suffix =
      [renderPackagePath package.path, renderVersionNumber version.version <> suffix, renderAuditState (packageVersionAudited version), version.description]

-- | What 'dependencyTree' has printed.
data TreeState = TreeState
  { printed :: Set (PackagePath, VersionNumber)
  , notAudited :: [Text]
    -- ^ The versions without an audit that passed, in the order of the tree,
    -- the last one first.
  , treeLines :: [Text]
    -- ^ The lines, the last one first.
  }

-- | The output of @tree@. A version shown a second time gets "(*)" instead of
-- its dependencies. An audit covers one DAR, not its closure, so the last line
-- counts every unaudited version in the tree.
dependencyTree :: Index -> [RegistryDependency] -> Either DescribeError [Text]
dependencyTree index roots = do
  finalState <- execStateT (for_ roots printRoot) TreeState {printed = Set.empty, notAudited = [], treeLines = []}
  let notAudited = reverse finalState.notAudited
      count = Text.pack . show
  pure $
    reverse finalState.treeLines
      <> [ ""
         , case notAudited of
            [] -> "Every dependency is audited"
            [name] -> "1 of " <> count (Set.size finalState.printed) <> " dependencies is unaudited: " <> name
            _ ->
              count (length notAudited)
                <> " of "
                <> count (Set.size finalState.printed)
                <> " dependencies are unaudited: "
                <> Text.intercalate ", " notAudited
         ]
  where
    entries = indexEntries index

    printRoot dependency = printVersion dependency (" (" <> constraintText dependency.versionSpec <> ")") "" ""

    printVersion :: RegistryDependency -> Text -> Text -> Text -> StateT TreeState (Either DescribeError) ()
    printVersion dependency label linePrefix childPrefix = do
      version <-
        lift . maybe (Left (PinnedVersionMissing dependency.path dependency.pinnedVersion)) Right $
          lookupIndexVersion dependency.path dependency.pinnedVersion entries
      state <- get
      let key = (dependency.path, dependency.pinnedVersion)
          name = renderPackageVersion dependency.path dependency.pinnedVersion
          children = version.dependencies
          isPrinted = key `Set.member` state.printed
          addLine line = modify' (\current -> current {treeLines = line : current.treeLines})
      if isPrinted && not (null children)
        then addLine (linePrefix <> name <> label <> " (*)")
        else do
          addLine (linePrefix <> name <> label <> "  " <> renderAuditState (packageVersionAudited version))
          unless (isPrinted || packageVersionAudited version) $
            modify' (\current -> current {notAudited = name : current.notAudited})
          modify' (\current -> current {printed = Set.insert key current.printed})
          for_ (zip [1 :: Int ..] children) $ \(position, child) -> do
            let isLast = position == length children
            printVersion
              child
              ""
              (childPrefix <> if isLast then "└── " else "├── ")
              (childPrefix <> if isLast then "    " else "│   ")
