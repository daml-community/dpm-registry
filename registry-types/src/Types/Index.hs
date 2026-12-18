{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}
module Types.Index
  ( OciRegistry (..)
  , OciReference
  , IndexFormatVersion (..)
  , Index (..)
  , Package (..)
  , PackageVersion (..)
  , packageVersionAudited
  , packageVersionInsecure
  , packageVersionPrincipalAudit
  , AuditState (..)
  , packageVersionAuditState
  , PublishedSource (..)
  , newestFirst
  , RegistryDependencies
  , SubPackage (..)
  , RegistryDependency (..)
  , PinnedVersionOutsideConstraint (..)
  , pinnedDependency
  , PinnedDependencyError (..)
  , pinnedDependencyFromVersions
  , renderPinnedVersionOutsideConstraint
  , renderPackageNotInIndex
  , renderIncompatibleDependencies
  , AuditPolicy (..)
  , renderAuditPolicy
  , parseAuditPolicy
  , auditPolicyChoices
  , PackagePath (..)
  , renderPackagePath
  , renderPackageVersion
  , parsePackagePath
  , DistinctPaths (..)
  , UnacceptedCategories (..)
  , unacceptedCategories
  , renderUnacceptedCategories
  , refreshIndex
  , withIdentityRepository
  , withAudits
  , IndexEntries
  , indexEntries
  , indexEntryList
  , lookupIndexVersion
  , indexByPackageId
  , versionClosure
  , ClosureError (..)
  , renderClosureErrors
  , indentedClosureErrorLines
  , DependentVersion (..)
  , indexClosure
  , versionsOfPackage
  , versionWithNumber
  ) where

import Constraint (Constraint, constraintText, matches)
import Control.Exception (Exception (..))
import Data.Bifunctor (first)
import SdkCatalog (SdkCatalog)
import Types.Shared
import Types.Audit (Audit (..), IdentityRepository (..), RepositoryAudit (..), repositoryAuditFailed, repositoryAuditPassed)
import Types.Identity (Identity)
import Control.Monad (guard)
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import Data.Time (UTCTime)
import GHC.Generics (Generic)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson (JSONPathElement (Index))
import GHC.Records (HasField)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.List (find, sortOn)
import Data.Ord (Down (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Servant.Client.Core.BaseUrl (Scheme (..))
import Data.Word (Word16)
import qualified Data.Text as Text

-- | The OCI registry that holds the DARs. The server pushes the DARs to it, and
-- clients read its address from the index. There is no path, because the OCI
-- distribution API is at @/v2/@ on the host.
data OciRegistry = OciRegistry
  { scheme :: Scheme
  , host :: Text
  , port :: Word16
  }
  deriving stock (Generic, Eq, Show)
  deriving (FromJSON, ToJSON) via WithJsonOptions OciRegistry

deriving via AsJsonString Scheme instance FromJSON Scheme

deriving via AsJsonString Scheme instance ToJSON Scheme

instance JsonString Scheme where
  renderJsonString = renderScheme
  parseJsonString = parseScheme

renderScheme :: Scheme -> Text
renderScheme = \case
  Http -> "http"
  Https -> "https"

parseScheme :: Text -> Either Text Scheme
parseScheme text =
  maybe (Left ("invalid scheme " <> text <> ": the scheme must be \"http\" or \"https\"")) Right $
    lookup text [(renderScheme scheme, scheme) | scheme <- [Http, Https]]

-- | A DAR artifact in the OCI registry of the index, as
-- @<repository>:<tag>\@<manifest digest>@.
type OciReference = Text

-- | Readers ignore unknown fields, so adding an optional field keeps the
-- version. Any change that existing readers can't parse or would misread
-- needs a new one.
data IndexFormatVersion = IndexFormatVersion1
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via AsJsonString IndexFormatVersion

instance JsonString IndexFormatVersion where
  renderJsonString IndexFormatVersion1 = "1"
  parseJsonString = \case
    "1" -> Right IndexFormatVersion1
    other -> Left ("unsupported index format version " <> other <> ": the supported version is 1")

data Index = Index
  { formatVersion :: IndexFormatVersion
  , generatedAt :: UTCTime
  , ociRegistry :: OciRegistry
  , sdkCatalog :: SdkCatalog
  , categories :: Set Category
    -- ^ The categories that uploads can have, from the config.
  , identityRepositoryUrl :: Text
    -- ^ A local path is absolute.
  , identityRepositoryCommit :: CommitHash
  , identities :: Map IdentityName Identity
    -- ^ Every identity of the identity repository, so that clients can show
    -- the providers and auditors without a clone of the repository.
  , packages :: [Package]
  }
  deriving stock (Generic, Eq, Show)
  deriving (ToJSON) via WithJsonOptions Index

instance FromJSON Index where
  parseJSON = withObject "Index" $ \fields -> do
    -- An index from before the format version has version 1. Check the
    -- version first, so that an index of another format fails on the version
    -- and not on the first field that differs.
    formatVersion :: IndexFormatVersion <- fields .:? "format-version" .!= IndexFormatVersion1
    genericParseJSON jsonOptions (Object (KeyMap.insert "format-version" (toJSON formatVersion) fields))

data Package = Package
  { path :: PackagePath
  , versions :: [PackageVersion]
  }
  deriving stock (Generic, Eq, Show)
  deriving (FromJSON, ToJSON) via WithJsonOptions Package

data PackageVersion = PackageVersion
  { subPackages :: [SubPackage]
    -- ^ Every DALF of the DAR other than the main one.
  , dependencies :: RegistryDependencies
  , version :: VersionNumber
  , mainPackageId :: PackageId
  , description :: Text
  , sourceRepository :: Maybe Text
  , homepage :: Maybe Text
  , categories :: Set Category
  , manifestSdkVersion :: SdkVersion
  , statedBuildVersions :: StatedBuildVersions
  , lfVersion :: LfVersion
  , source :: Maybe PublishedSource
    -- ^ The source archive that the DAR was built from, if the registry has
    -- it.
  , ociReference :: OciReference
  , darDigest :: DarDigest
    -- ^ The SHA-256 of the DAR. It is also the digest of the DAR layer of the
    -- OCI artifact.
  , darSignature :: ArmoredSignature
    -- ^ The publisher's armored detached signature over the DAR.
  , publishedAt :: UTCTime
  , audits :: [RepositoryAudit]
  }
  deriving stock (Generic, Eq, Show)

-- | Whether one of the 'audits' passed and none failed.
packageVersionAudited :: PackageVersion -> Bool
packageVersionAudited version = any repositoryAuditPassed version.audits && not (packageVersionInsecure version)

-- | Whether a valid audit of the version failed.
packageVersionInsecure :: PackageVersion -> Bool
packageVersionInsecure version = any repositoryAuditFailed version.audits

data AuditState = FailedAudit | Audited | Unaudited
  deriving stock (Eq, Show)

packageVersionAuditState :: PackageVersion -> AuditState
packageVersionAuditState version
  | packageVersionInsecure version = FailedAudit
  | packageVersionAudited version = Audited
  | otherwise = Unaudited

-- | The audit that decides the version's audit state: the first valid failed
-- audit, or else the first valid passed one.
packageVersionPrincipalAudit :: PackageVersion -> Maybe Audit
packageVersionPrincipalAudit version =
  (.report) <$> listToMaybe (filter repositoryAuditFailed version.audits <> filter repositoryAuditPassed version.audits)

instance ToJSON PackageVersion where
  toJSON version = case toJSONWithComputedField "audited" packageVersionAudited version of
    Object fields ->
      Object
        ( KeyMap.insert "insecure" (toJSON (packageVersionInsecure version))
            (KeyMap.insert "principal-audit" (toJSON ((.auditId) <$> packageVersionPrincipalAudit version)) fields)
        )
    other -> other

instance FromJSON PackageVersion where
  parseJSON value = do
    version <- parseJSONWithComputedField "audited" packageVersionAudited value
    if any (\audit -> audit.report.darHash /= version.darDigest) version.audits
      then fail "an audit report's dar-hash differs from the package version's dar-digest"
      else pure version

data PublishedSource = PublishedSource
  { digest :: SourceDigest
    -- ^ The SHA-256 of the source archive. It is also the digest of the
    -- source.zip layer of the OCI artifact.
  , signature :: ArmoredSignature
    -- ^ The publisher's armored detached signature over the source archive.
  }
  deriving stock (Generic, Eq, Show)
  deriving (FromJSON, ToJSON) via WithJsonOptions PublishedSource

-- | The versions of a package, the newest first. The registry server writes
-- them in ascending order, but the index format does not require an order.
newestFirst :: [PackageVersion] -> [PackageVersion]
newestFirst = sortOn (Down . (.version))

-- | The versions of a package, the newest first, or 'Nothing' when the index
-- doesn't have the package.
versionsOfPackage :: Index -> PackagePath -> Maybe [PackageVersion]
versionsOfPackage index path = newestFirst . (.versions) <$> find ((== path) . (.path)) index.packages

-- | The version with this number in a package's list of versions.
versionWithNumber :: VersionNumber -> [PackageVersion] -> Maybe PackageVersion
versionWithNumber number = find ((== number) . (.version))

type RegistryDependencies = [RegistryDependency]

data RegistryDependency = RegistryDependency
  { path :: PackagePath
  , pinnedVersion :: VersionNumber
  , versionSpec :: Constraint
  , auditPolicy :: AuditPolicy
  }
  deriving stock (Generic, Eq, Show)
  deriving (ToJSON) via WithJsonOptions RegistryDependency

instance FromJSON RegistryDependency where
  parseJSON value = do
    dependency :: RegistryDependency <- genericParseJSON jsonOptions value
    either (fail . Text.unpack . renderPinnedVersionOutsideConstraint "a registry dependency pins") pure $
      pinnedDependency dependency.path dependency.versionSpec dependency.pinnedVersion dependency.auditPolicy

data PinnedVersionOutsideConstraint = PinnedVersionOutsideConstraint
  { path :: PackagePath
  , pinnedVersion :: VersionNumber
  , constraint :: Constraint
  }

instance Show PinnedVersionOutsideConstraint where
  show = displayException

instance Exception PinnedVersionOutsideConstraint where
  displayException = Text.unpack . renderPinnedVersionOutsideConstraint "a registry dependency has"

pinnedDependency :: PackagePath -> Constraint -> VersionNumber -> AuditPolicy -> Either PinnedVersionOutsideConstraint RegistryDependency
pinnedDependency path versionSpec pinnedVersion auditPolicy
  | matches versionSpec pinnedVersion = Right RegistryDependency {path, pinnedVersion, versionSpec, auditPolicy}
  | otherwise = Left PinnedVersionOutsideConstraint {path, pinnedVersion, constraint = versionSpec}

data PinnedDependencyError
  = MissingPinnedVersion
  | MultiplePinnedVersions {versions :: [VersionNumber]}
  | PinnedDependencyOutsideConstraint {outsideConstraint :: PinnedVersionOutsideConstraint}

pinnedDependencyFromVersions :: PackagePath -> Constraint -> [VersionNumber] -> AuditPolicy -> Either PinnedDependencyError RegistryDependency
pinnedDependencyFromVersions path versionSpec candidateVersions auditPolicy =
  case candidateVersions of
    [] -> Left MissingPinnedVersion
    [pinnedVersion] -> first PinnedDependencyOutsideConstraint (pinnedDependency path versionSpec pinnedVersion auditPolicy)
    versions -> Left MultiplePinnedVersions {versions}

-- | @pinnedBy@ says where the version is pinned, for example "the DAR contains".
renderPinnedVersionOutsideConstraint :: Text -> PinnedVersionOutsideConstraint -> Text
renderPinnedVersionOutsideConstraint pinnedBy outside =
  pinnedBy
    <> " "
    <> renderPackageVersion outside.path outside.pinnedVersion
    <> ", but registry-dependencies requires "
    <> renderPackagePath outside.path
    <> " "
    <> constraintText outside.constraint

renderPackageNotInIndex :: PackagePath -> Text
renderPackageNotInIndex path = "the registry index doesn't have the package " <> renderPackagePath path

renderIncompatibleDependencies :: NonEmpty ClosureError -> Text
renderIncompatibleDependencies problems =
  Text.intercalate "\n" ("the registry dependencies can't be used together" : indentedClosureErrorLines problems)

-- | Whether a project accepts versions of a registry dependency that are not
-- audited. 'PreferAudits' accepts them only when no solution uses only audited
-- versions, and 'IgnoreAudits' picks the newest versions whether they are
-- audited or not.
data AuditPolicy = RequireAudits | PreferAudits | IgnoreAudits
  deriving stock (Eq, Show, Enum, Bounded)
  deriving (FromJSON, ToJSON) via AsJsonString AuditPolicy

instance JsonString AuditPolicy where
  renderJsonString = renderAuditPolicy
  parseJsonString = parseAuditPolicy

-- | The same word sets the policy in registry.audit-policy, after the
-- constraint of a registry dependency, and as a flag of @add@.
renderAuditPolicy :: AuditPolicy -> Text
renderAuditPolicy = \case
  RequireAudits -> "audited"
  PreferAudits -> "prefer-audited"
  IgnoreAudits -> "ignore-audits"

parseAuditPolicy :: Text -> Either Text AuditPolicy
parseAuditPolicy text =
  maybe (Left ("invalid audit policy " <> text <> ": the audit policy must be " <> auditPolicyChoices)) Right $
    lookup text [(renderAuditPolicy policy, policy) | policy <- [minBound ..]]

auditPolicyChoices :: Text
auditPolicyChoices = quoted RequireAudits <> ", " <> quoted PreferAudits <> " or " <> quoted IgnoreAudits
  where
    quoted policy = "\"" <> renderAuditPolicy policy <> "\""

data PackagePath = PackagePath
  { provider :: IdentityName
  , packageName :: PackageName
  }
  deriving stock (Generic, Show, Eq, Ord)
  deriving (FromJSON, ToJSON) via WithJsonOptions PackagePath

-- | The package path in the form of daml.yaml and of the output of the plugin:
-- @\<provider\>\/\<package name\>@.
renderPackagePath :: PackagePath -> Text
renderPackagePath packagePath = renderIdentityName packagePath.provider <> "/" <> renderPackageName packagePath.packageName

renderPackageVersion :: PackagePath -> VersionNumber -> Text
renderPackageVersion path version = renderPackagePath path <> " " <> renderVersionNumber version

-- | Parses the form of 'renderPackagePath'.
parsePackagePath :: Text -> Either Text PackagePath
parsePackagePath text =
  case Text.splitOn "/" text of
    [providerText, nameText] -> do
      provider <- parseIdentityName providerText
      packageName <- parsePackageName nameText
      pure PackagePath {provider, packageName}
    _ -> Left ("invalid package path " <> text <> ": the package path must be a provider, \"/\" and a package name")

-- | Registry dependencies with distinct package paths. The decoder refuses a
-- list with a package path twice.
newtype DistinctPaths a = DistinctPaths {elements :: [a]}
  deriving stock (Eq, Show)
  deriving newtype (ToJSON)

instance (FromJSON a, HasField "path" a PackagePath) => FromJSON (DistinctPaths a) where
  parseJSON = withArray "registry dependencies" $ \values -> do
    elements <- traverse (\(index, value) -> parseJSON value <?> Aeson.Index index) (zip [0 ..] (toList values))
    case Map.keys (Map.filter (> 1) (Map.fromListWith (+) [(element.path, 1 :: Int) | element <- elements])) of
      [] -> pure DistinctPaths {elements}
      path : _ -> fail (Text.unpack (renderPackagePath path) <> " is twice in the list")

data UnacceptedCategories = UnacceptedCategories
  { unaccepted :: Set Category
  , indexCategories :: Set Category
  }
  deriving stock (Eq)

instance Show UnacceptedCategories where
  show = displayException

instance Exception UnacceptedCategories where
  displayException = Text.unpack . renderUnacceptedCategories

unacceptedCategories :: Set Category -> Set Category -> Maybe UnacceptedCategories
unacceptedCategories indexCategories versionCategories =
  UnacceptedCategories unaccepted indexCategories <$ guard (not (Set.null unaccepted))
  where
    unaccepted = Set.difference versionCategories indexCategories

renderUnacceptedCategories :: UnacceptedCategories -> Text
renderUnacceptedCategories (UnacceptedCategories unaccepted indexCategories)
  | Set.null indexCategories = "the registry doesn't accept categories"
  | otherwise =
      "the registry doesn't accept these categories: "
        <> renderCategories unaccepted
        <> "\n  it accepts: "
        <> renderCategories indexCategories
  where
    renderCategories categories = Text.intercalate ", " [category | Category category <- Set.toList categories]

-- | Replaces the parts of the index that come from the config and the
-- identity repository. A version keeps its categories, also when the config
-- drops them. Returns 'Nothing' when nothing changes, so the index keeps its
-- entity tag.
refreshIndex :: UTCTime -> OciRegistry -> SdkCatalog -> Set Category -> Text -> CommitHash -> IdentityRepository -> Index -> Maybe Index
refreshIndex currentTime ociRegistry sdkCatalog categories identityRepositoryUrl commit identityRepository index =
  refreshedIndex {generatedAt = currentTime} <$ guard (refreshedIndex /= index)
  where
    refreshedIndex =
      withIdentityRepository
        identityRepository
        index
          { ociRegistry
          , sdkCatalog
          , categories
          , identityRepositoryUrl
          , identityRepositoryCommit = commit
          }

-- | Replaces the index's identities and its versions' audits with an identity
-- repository's.
withIdentityRepository :: IdentityRepository -> Index -> Index
withIdentityRepository IdentityRepository {identities, audits} index =
  index
    { identities
    , packages = [package {versions = map (withAudits audits) package.versions} | package <- index.packages]
    }

withAudits :: Map DarDigest [RepositoryAudit] -> PackageVersion -> PackageVersion
withAudits repositoryAudits PackageVersion {..} =
  PackageVersion {audits = Map.findWithDefault [] darDigest repositoryAudits, ..}

type IndexEntries = Map PackagePath (Map VersionNumber PackageVersion)

indexEntries :: Index -> IndexEntries
indexEntries index =
  Map.fromList
    [ (package.path, Map.fromList [(entry.version, entry) | entry <- package.versions])
    | package <- index.packages
    ]

indexEntryList :: IndexEntries -> [(PackagePath, PackageVersion)]
indexEntryList entries = [(path, entry) | (path, entriesByVersion) <- Map.toList entries, entry <- Map.elems entriesByVersion]

lookupIndexVersion :: PackagePath -> VersionNumber -> IndexEntries -> Maybe PackageVersion
lookupIndexVersion path version entries = Map.lookup path entries >>= Map.lookup version

{- | The index entries by their 'mainPackageId'. When entries share a package
id, it keeps the one with the lowest path and version.
-}
indexByPackageId :: IndexEntries -> Map PackageId (PackagePath, PackageVersion)
indexByPackageId entries =
  Map.fromListWith lowerEntry [(entry.mainPackageId, (path, entry)) | (path, entry) <- indexEntryList entries]
  where
    lowerEntry left right = if entryKey left <= entryKey right then left else right
    entryKey (path, entry) = (path, entry.version)

versionClosure :: PackagePath -> PackageVersion -> IndexEntries -> Either (NonEmpty ClosureError) IndexEntries
versionClosure path version = indexClosure [DependentVersion {path, version = version.version, dependencies = version.dependencies}]

-- | A problem in the closure of a list of registry dependencies.
data ClosureError
  = MissingIndexEntry PackagePath VersionNumber
    -- ^ The pinned version of a dependency is not in the index.
  | DuplicatePackageName PackageName (Set PackagePath)
    -- ^ A DALF doesn't contain the package path, so damlc and Canton treat
    -- packages with the same name as versions of one package.
  | VersionOutsideConstraint (PackagePath, VersionNumber) RegistryDependency VersionNumber
    -- ^ The declaring version, its dependency, and the version that doesn't
    -- match the dependency's version-spec.
  deriving stock (Eq)

instance Show ClosureError where
  show = displayException

instance Exception ClosureError where
  displayException = Text.unpack . renderClosureError

renderClosureError :: ClosureError -> Text
renderClosureError = \case
  MissingIndexEntry path version ->
    "a registry dependency needs "
      <> renderPackageVersion path version
      <> ", but the registry index doesn't have it"
  DuplicatePackageName _ paths ->
    Text.intercalate " and " (map renderPackagePath (Set.toList paths))
      <> " have the same package name (not supported yet)"
  VersionOutsideConstraint (declaringPath, declaringVersion) dependency version ->
    renderPackageVersion declaringPath declaringVersion
      <> " requires "
      <> renderPackagePath dependency.path
      <> " "
      <> constraintText dependency.versionSpec
      <> ", but "
      <> renderPackageVersion dependency.path version
      <> " doesn't match it"

renderClosureErrors :: NonEmpty ClosureError -> Text
renderClosureErrors errors = Text.intercalate "; " (map renderClosureError (toList errors))

indentedClosureErrorLines :: NonEmpty ClosureError -> [Text]
indentedClosureErrorLines errors = map (("  " <>) . renderClosureError) (toList errors)

-- | A package version whose registry dependencies 'indexClosure' follows.
data DependentVersion = DependentVersion
  { path :: PackagePath
  , version :: VersionNumber
  , dependencies :: RegistryDependencies
  }


-- | The index entries that the dependents' registry dependencies pin,
-- transitively.
--
-- The package name check includes the dependents' paths, because their DARs
-- contain the closure's DALFs too. With smart contract upgrades a ledger can
-- run any version of a package on contracts of the pinned version, so each
-- version-spec has to match every version of its package name in the closure
-- and the dependents.
indexClosure :: [DependentVersion] -> IndexEntries -> Either (NonEmpty ClosureError) IndexEntries
indexClosure dependents entriesByPath =
  maybe (Right closure) Left . nonEmpty $
    [ MissingIndexEntry missingPath missingVersion
    | (missingPath, missingVersion) <- Set.toList missingEntries
    ]
    <> [ DuplicatePackageName duplicateName duplicatePaths
       | (duplicateName, duplicatePaths) <- Map.toList pathsByName
       , Set.size duplicatePaths > 1
       , not (any (hasEveryVersionOf duplicateName) duplicatePaths)
       ]
    <> [ VersionOutsideConstraint declaringVersion dependency version
       | (declaringVersion, dependencies) <- Map.toList dependenciesByVersion
       , dependency <- dependencies
       , version <- maybe [] Set.toList (Map.lookup dependency.path.packageName versionsByName)
       , not (matches dependency.versionSpec version)
       ]
  where
    (closure, missingEntries) =
      foldl' addDependency (Map.empty, Set.empty) (concatMap (.dependencies) dependents)

    addDependency (closureSoFar, missingSoFar) dependency
      | Map.member dependency.pinnedVersion (Map.findWithDefault Map.empty dependency.path closureSoFar)
          || Set.member pathAndVersion missingSoFar
      = (closureSoFar, missingSoFar)
      | otherwise =
          case lookupIndexVersion dependency.path dependency.pinnedVersion entriesByPath of
            Nothing -> (closureSoFar, Set.insert pathAndVersion missingSoFar)
            Just entry ->
              foldl' addDependency
                ( Map.insertWith Map.union dependency.path (Map.singleton dependency.pinnedVersion entry) closureSoFar
                , missingSoFar
                )
                entry.dependencies
      where
        pathAndVersion = (dependency.path, dependency.pinnedVersion)

    -- A dependent that isn't in the index, such as an upload, doesn't have a
    -- package ID here.
    dependentAndClosureVersions :: [(PackagePath, VersionNumber, Maybe PackageId)]
    dependentAndClosureVersions =
      [ (dependent.path, dependent.version, indexPackageId dependent.path dependent.version)
      | dependent <- dependents
      ]
        <> [(path, entry.version, Just entry.mainPackageId) | (path, entry) <- indexEntryList closure]

    indexPackageId path version = (.mainPackageId) <$> lookupIndexVersion path version entriesByPath

    pathsByName :: Map PackageName (Set PackagePath)
    pathsByName =
      Map.fromListWith Set.union
        [(path.packageName, Set.singleton path) | (path, _, _) <- dependentAndClosureVersions]

    -- A name with such a path passes the duplicate check, because its
    -- versions are versions of that path's package, which the registry
    -- checked as upgrades of each other.
    hasEveryVersionOf packageName candidatePath =
      and
        [ isJust packageId && indexPackageId candidatePath version == packageId
        | (path, version, packageId) <- dependentAndClosureVersions
        , path.packageName == packageName
        ]

    -- A package of the list can also be in the closure of another package of
    -- the list. The map has one key for it, so that its errors occur once.
    dependenciesByVersion :: Map (PackagePath, VersionNumber) RegistryDependencies
    dependenciesByVersion =
      Map.fromList $
        [((dependent.path, dependent.version), dependent.dependencies) | dependent <- dependents]
          <> [((path, entry.version), entry.dependencies) | (path, entry) <- indexEntryList closure]

    versionsByName :: Map PackageName (Set VersionNumber)
    versionsByName =
      Map.fromListWith Set.union
        [(path.packageName, Set.singleton version) | (path, version, _) <- dependentAndClosureVersions]
