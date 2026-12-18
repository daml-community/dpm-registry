{-# LANGUAGE DerivingVia #-}

-- | The parts of daml.yaml of a project that the plugin manages or reads.
module DamlYaml
  ( DamlYaml (..)
  , Registry (..)
  , RegistryEntry (..)
  , DependencyEntry (..)
  , ComponentReference (..)
  , parseComponentReference
  , componentReferences
  , renderComponentReference
  , DependencySource (..)
  , parseDependencySource
  , renderDependencySource
  , entryAuditPolicy
  , renderRegistryEntry
  , ArtifactLocation
  , ArtifactLocationDefinition (..)
  , renderArtifactLocation
  , parseArtifactLocation
  , initArtifactLocation
  , artifactLocationUrl
  , artifactLocationMatchesRegistry
  , unacceptedDependencies
  , renderUnacceptedDependency
  , DamlYamlError (..)
  , decodeDamlYaml
  , parseDamlYaml
  , withRegistryDependencies
  , identityRepositoryOf
  , registryKeys
  , DamlYamlFile (..)
  , damlYamlPath
  , readDamlYamlDocument
  , readDamlYaml
  ) where

import Control.Exception (Exception (..), IOException, throwIO, try)
import Data.Bifunctor (bimap, first)
import Control.Monad (forM_, when)
import Data.Aeson (FromJSON (..), FromJSONKey, Object, ToJSON (..), Value (..), object, withObject, withText, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Key (Key, toText)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (IResult (..), JSONPath, JSONPathElement (..), Parser, explicitParseField, explicitParseFieldMaybe, iparse, (<?>))
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Foldable (toList)
import Data.Maybe (fromMaybe, isNothing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.ByteString as ByteString
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import qualified Data.Yaml as Yaml
import Constraint (Constraint, constraintText, parseConstraint)
import Servant.Client.Core.BaseUrl (Scheme (..))
import Types.RegistryUrl (RegistryUrl)
import System.FilePath ((</>))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Types.Index (AuditPolicy (..), DistinctPaths (..), OciRegistry (..), PackagePath, auditPolicyChoices, parseAuditPolicy, parsePackagePath, renderAuditPolicy, renderPackagePath)
import GHC.Generics (Generic)
import Types.Shared (AsJsonString (..), Category, IdentityName, JsonString (..), PackageName, SdkVersion, VersionNumber, WithJsonOptions (..), parseSdkVersion)

data DamlYaml = DamlYaml
  { damlcVersion :: Maybe SdkVersion
  , name :: PackageName
  , version :: VersionNumber
  , source :: FilePath
  , registry :: Registry
  , registryDependencies :: [RegistryEntry]
  , dependencies :: [DependencyEntry]
  , dataDependencies :: [DependencyEntry]
  , artifactLocations :: Map ArtifactLocation ArtifactLocationDefinition
  , buildOptions :: [Text]
  , upgrades :: Maybe FilePath
  }

-- | An entry of dependencies or data-dependencies, in one of the two forms
-- that dpm accepts: a text, or a mapping with the text and the main package
-- ID of the DAR.
data DependencyEntry = DependencyEntry
  { source :: DependencySource
  , mainPackageId :: Maybe Text
  }
  deriving stock (Eq, Show)

data DependencySource
  = -- | @\@name/reference@, which dpm resolves through artifact-locations.
    InArtifactLocation {artifactLocation :: ArtifactLocation, reference :: Text}
  | -- | An SDK package name, or the path or the URL of a DAR.
    DirectSource Text
  deriving stock (Eq, Show)

parseDependencySource :: Text -> Either Text DependencySource
parseDependencySource text
  | "@" `Text.isPrefixOf` text = case Text.breakOn "/" text of
      (name, slashAndReference)
        | Just reference <- Text.stripPrefix "/" slashAndReference -> do
            artifactLocation <- parseArtifactLocation name
            Right InArtifactLocation {artifactLocation, reference}
      _ -> Left ("the dependency " <> text <> " starts with @, but isn't of the form @<artifact location>/<reference>")
  | otherwise = Right (DirectSource text)

renderDependencySource :: DependencySource -> Text
renderDependencySource = \case
  InArtifactLocation {artifactLocation, reference} -> renderArtifactLocation artifactLocation <> "/" <> reference
  DirectSource text -> text

instance FromJSON DependencySource where
  parseJSON = withText "dependency" (either (fail . Text.unpack) pure . parseDependencySource)

instance FromJSON DependencyEntry where
  parseJSON = \case
    entry@(String _) -> (\source -> DependencyEntry {source, mainPackageId = Nothing}) <$> parseJSON entry
    entry ->
      withObject
        "dependency"
        (\fields -> DependencyEntry <$> fields .: "value" <*> (Just <$> fields .: "main-package-id"))
        entry

instance ToJSON DependencyEntry where
  toJSON entry = case entry.mainPackageId of
    Nothing -> String (renderDependencySource entry.source)
    Just mainPackageId -> object ["value" .= renderDependencySource entry.source, "main-package-id" .= mainPackageId]

-- | An entry of components: @damlc:3.5.2@, or after init
-- @oci://<registry>/components/damlc:3.5.2@sha256:<digest>@.
data ComponentReference = ComponentReference
  { repository :: Maybe Text
  , name :: Text
  , version :: Text
  , digest :: Maybe Text
  }

-- | The entries of a daml.yaml's components list. Entries that don't parse
-- are left out.
componentReferences :: Value -> [ComponentReference]
componentReferences = \case
  Object fields
    | Just (Array entries) <- KeyMap.lookup "components" fields ->
        [reference | String entry <- toList entries, Just reference <- [parseComponentReference entry]]
  _ -> []

parseComponentReference :: Text -> Maybe ComponentReference
parseComponentReference entry = do
  let (repository, reference) = case Text.stripPrefix "oci://" entry of
        Just location -> let (repositorySlash, lastPart) = Text.breakOnEnd "/" location in (Just (Text.dropEnd 1 repositorySlash), lastPart)
        Nothing -> (Nothing, entry)
      (nameAndVersion, atDigest) = Text.breakOn "@" reference
      (name, colonVersion) = Text.breakOn ":" nameAndVersion
  version <- Text.stripPrefix ":" colonVersion
  pure ComponentReference {repository, name, version, digest = Text.stripPrefix "@" atDigest}

renderComponentReference :: ComponentReference -> Text
renderComponentReference reference =
  maybe "" (\repository -> "oci://" <> repository <> "/") reference.repository
    <> reference.name
    <> ":"
    <> reference.version
    <> maybe "" ("@" <>) reference.digest

-- | One entry of artifact-locations. dpm uses plain HTTP when insecure is
-- true.
data ArtifactLocationDefinition = ArtifactLocationDefinition
  { url :: Text
  , insecure :: Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON) via WithJsonOptions ArtifactLocationDefinition

instance FromJSON ArtifactLocationDefinition where
  parseJSON = withObject "artifact location" $ \location ->
    ArtifactLocationDefinition <$> location .: "url" <*> location .:? "insecure" .!= False

-- | The @registry@ section of daml.yaml.
data Registry = Registry
  { url :: RegistryUrl
  , identityRepository :: Maybe Text
  , author :: Maybe IdentityName
  , description :: Maybe Text
  , sourceRepository :: Maybe Text
  , homepage :: Maybe Text
  , categories :: Set Category
  , artifactLocation :: Maybe ArtifactLocation
    -- ^ The artifact-locations entry of the registry's OCI registry.
  , auditPolicy :: AuditPolicy
  }

data RegistryEntry = RegistryEntry
  { path :: PackagePath
  , constraint :: Constraint
  , auditPolicy :: Maybe AuditPolicy
  -- ^ Overrides the project-wide AuditPolicy
  }
  deriving stock (Eq, Show)

entryAuditPolicy :: DamlYaml -> RegistryEntry -> AuditPolicy
entryAuditPolicy damlYaml entry = fromMaybe damlYaml.registry.auditPolicy entry.auditPolicy

-- | For example @acme/lib ^1.0.0@, @acme/lib >=1.0.0 <2.0.0 audited@ or
-- @acme/lib ^1.0.0 prefer-audited@.
instance FromJSON RegistryEntry where
  parseJSON = \case
    String text -> case Text.breakOn " " text of
      (pathText, afterPath)
        | Text.null constraintSource -> fail (entryError "the version constraint is missing")
        | otherwise -> do
            path <- orFailInEntry (parsePackagePath pathText)
            constraint <- orFailInEntry (parseConstraint constraintSource)
            pure RegistryEntry {path, constraint, auditPolicy}
        where
          entryError :: Text -> String
          entryError problem = "registry dependency " <> show text <> ": " <> Text.unpack problem
          orFailInEntry :: Either Text parsed -> Parser parsed
          orFailInEntry = either (fail . entryError) pure
          -- The last word is the audit policy marker, if present.
          (constraintSource, auditPolicy) = case Text.breakOnEnd " " (Text.strip afterPath) of
            (beforeKeyword, keyword)
              | Right policy <- parseAuditPolicy keyword ->
                  (Text.strip beforeKeyword, Just policy)
            _ -> (Text.strip afterPath, Nothing)
    _ -> fail ("a registry dependency must be a package path and a version constraint, optionally followed by " <> Text.unpack auditPolicyChoices)

renderRegistryEntry :: RegistryEntry -> Text
renderRegistryEntry entry =
  Text.unwords $
    [renderPackagePath entry.path, constraintText entry.constraint]
      <> maybe [] (pure . renderAuditPolicy) entry.auditPolicy

-- | The name of an entry of artifact-locations, in the form that dpm accepts:
-- @\@@ and then letters, digits, @_@ and @-@.
newtype ArtifactLocation = ArtifactLocation Text
  deriving stock (Eq, Ord, Show)
  deriving (FromJSON, FromJSONKey) via AsJsonString ArtifactLocation

instance JsonString ArtifactLocation where
  renderJsonString = renderArtifactLocation
  parseJsonString = parseArtifactLocation

renderArtifactLocation :: ArtifactLocation -> Text
renderArtifactLocation (ArtifactLocation name) = name

initArtifactLocation :: ArtifactLocation
initArtifactLocation = ArtifactLocation "@dpm-registry"

-- | The url of the artifact-locations entry of an OCI registry.
artifactLocationUrl :: OciRegistry -> Text
artifactLocationUrl ociRegistry = "oci://" <> host <> ":" <> Text.pack (show ociRegistry.port)
  where
    -- An IPv6 address has brackets in a URL.
    host = if ":" `Text.isInfixOf` ociRegistry.host then "[" <> ociRegistry.host <> "]" else ociRegistry.host

-- | Whether an artifact-locations entry points to this OCI registry with the
-- same transport security.
artifactLocationMatchesRegistry :: OciRegistry -> ArtifactLocationDefinition -> Bool
artifactLocationMatchesRegistry ociRegistry location =
  location.url == artifactLocationUrl ociRegistry
    && location.insecure == (ociRegistry.scheme == Http)

unacceptedDependencies :: OciRegistry -> DamlYaml -> [Text]
unacceptedDependencies ociRegistry damlYaml =
  [renderDependencySource entry.source | entry <- damlYaml.dependencies <> damlYaml.dataDependencies, not (accepted entry.source)]
  where
    accepted = \case
      DirectSource name -> name `elem` ["daml-prim", "daml-stdlib", "daml-script"]
      InArtifactLocation {artifactLocation} ->
        maybe False (artifactLocationMatchesRegistry ociRegistry) (Map.lookup artifactLocation damlYaml.artifactLocations)

renderUnacceptedDependency :: Text -> Text
renderUnacceptedDependency entry =
  "daml.yaml has the dependency " <> entry <> ", but the registry accepts only daml-prim, daml-stdlib, daml-script and packages of this registry"

parseArtifactLocation :: Text -> Either Text ArtifactLocation
parseArtifactLocation text =
  case Text.stripPrefix "@" text of
    Just name
      | not (Text.null name)
      , Text.all (\character -> isAsciiLower character || isAsciiUpper character || isDigit character || character `elem` ['_', '-']) name ->
          Right (ArtifactLocation text)
    _ ->
      Left ("invalid artifact location name " <> text <> ": the name must be \"@\" and then letters, digits, \"_\" and \"-\"")

data DamlYamlError
  = CannotReadDamlYaml FilePath Text
  | InvalidYaml Text
  | InvalidField Text Text
    -- ^ The location of the field and the problem.
  | MissingField Text
    -- ^ The location of a field that a command needs.
  | MissingRegistryUrl
  | CannotEdit Text
    -- ^ The reason why 'DamlYaml.Edit.editDamlYaml' cannot edit daml.yaml.

instance Show DamlYamlError where
  show = displayException

instance Exception DamlYamlError where
  displayException = Text.unpack . \case
    CannotReadDamlYaml path message -> Text.pack path <> ": " <> message
    InvalidYaml message -> "daml.yaml: " <> message
    InvalidField location problem -> "daml.yaml: " <> location <> ": " <> problem
    MissingField location -> "daml.yaml does not have a " <> location
    MissingRegistryUrl -> "daml.yaml doesn't have registry.url\n  to add it, run `dpm registry init`"
    CannotEdit problem -> "daml.yaml: " <> problem

decodeDamlYaml :: Text -> Either DamlYamlError Value
decodeDamlYaml = first (InvalidYaml . Text.pack . Yaml.prettyPrintParseException) . Yaml.decodeEither' . encodeUtf8

parseDamlYaml :: Value -> Either DamlYamlError DamlYaml
parseDamlYaml document = do
  when (isNothing (registryField "url" document)) (Left MissingRegistryUrl)
  forM_ ["name", "version", "source"] $ \key -> case document of
    Object fields | Just value <- KeyMap.lookup key fields, value /= Null -> Right ()
    _ -> Left (MissingField (toText key))
  damlcVersion <- case [reference.version | reference <- componentReferences document, reference.name == "damlc"] of
    versionText : _ -> bimap (InvalidField "components") Just (parseSdkVersion versionText)
    [] -> Right Nothing
  case iparse (damlYamlParser damlcVersion) document of
    ISuccess damlYaml -> Right damlYaml
    IError location problem -> Left (InvalidField (renderLocation location) (Text.pack problem))
  where
    damlYamlParser damlcVersion = withObject "daml.yaml" $ \fields -> do
      registry <- explicitParseField (withObject "registry" (\registryFields -> do
        url <- registryFields .: "url"
        identityRepository <- explicitParseFieldMaybe parseIdentityRepository registryFields "identity-repository"
        author <- registryFields .:? "author"
        description <- registryFields .:? "description"
        sourceRepository <- registryFields .:? "source-repository"
        homepage <- registryFields .:? "homepage"
        categories <- registryFields .:? "categories" .!= Set.empty
        artifactLocation <- registryFields .:? "artifact-location"
        auditPolicy <- registryFields .:? "audit-policy" .!= PreferAudits
        pure Registry {url, identityRepository, author, description, sourceRepository, homepage, categories, artifactLocation, auditPolicy})) fields "registry"
      name <- fields .: "name"
      version <- fields .: "version"
      source <- fields .: "source"
      registryDependencies <- maybe [] (.elements) <$> explicitParseFieldMaybe (parseJSON @(DistinctPaths RegistryEntry)) fields "registry-dependencies"
      dependencies <- dependencyList fields "dependencies"
      dataDependencies <- dependencyList fields "data-dependencies"
      artifactLocations <- fields .:? "artifact-locations" .!= Map.empty
      buildOptions <- fields .:? "build-options" .!= []
      upgrades <- fields .:? "upgrades"
      pure
        DamlYaml
          { damlcVersion
          , name
          , version
          , source
          , registry
          , registryDependencies
          , dependencies
          , dataDependencies
          , artifactLocations
          , buildOptions
          , upgrades
          }

    -- A key that is not in the mapping, or that has the value null, gives an
    -- empty list.
    listOf :: String -> (Value -> Parser a) -> Object -> Key -> Parser [a]
    listOf problem parseElement fields key =
      fromMaybe [] <$> explicitParseFieldMaybe (\case
        Array values -> traverse (\(index, value) -> parseElement value <?> Index index) (zip [0 ..] (toList values))
        _ -> fail problem) fields key

    dependencyList = listOf "not a list" parseJSON

-- | A field of the registry section that is not null.
registryField :: Key -> Value -> Maybe Value
registryField key = \case
  Object fields
    | Just (Object registryFields) <- KeyMap.lookup "registry" fields
    , Just value <- KeyMap.lookup key registryFields
    , value /= Null ->
        Just value
  _ -> Nothing

-- | The location of a field, for example @registry-dependencies[1]@.
renderLocation :: JSONPath -> Text
renderLocation location =
  case Text.concat (map element location) of
    "" -> "the document"
    rendered -> Text.dropWhile (== '.') rendered
  where
    element = \case
      Key key -> "." <> toText key
      Index index -> "[" <> Text.pack (show index) <> "]"

withRegistryDependencies :: [RegistryEntry] -> DamlYaml -> DamlYaml
withRegistryDependencies registryDependencies damlYaml = damlYaml {registryDependencies}

-- | Works on a daml.yaml without registry.url.
identityRepositoryOf :: Value -> Either DamlYamlError (Maybe Text)
identityRepositoryOf document = case registryField "identity-repository" document of
  Nothing -> Right Nothing
  Just value -> case iparse parseIdentityRepository value of
    ISuccess url -> Right (Just url)
    IError _ problem -> Left (InvalidField "registry.identity-repository" (Text.pack problem))

parseIdentityRepository :: Value -> Parser Text
parseIdentityRepository = withText "identity-repository" $ \url ->
  if Text.null url then fail "the URL is empty" else pure url

-- | The keys of the registry sections in a daml.yaml. @init@ adds these
-- sections.
registryKeys :: Value -> [Text]
registryKeys = \case
  Object fields ->
    [ key
    | key <- ["registry", "registry-dependencies"]
    , KeyMap.member (Key.fromText key) fields
    ]
  _ -> []

-- | A daml.yaml file. 'DamlYaml.Edit.editDamlYaml' edits its 'content', so
-- that the text outside the sections that it replaces does not change.
data DamlYamlFile = DamlYamlFile
  { path :: FilePath
  , content :: Text
  , damlYaml :: DamlYaml
  }

damlYamlPath :: FilePath -> FilePath
damlYamlPath projectDirectory = projectDirectory </> "daml.yaml"

-- | The content of a daml.yaml and the value of its YAML document. Throws a
-- 'DamlYamlError'.
readDamlYamlDocument :: FilePath -> IO (Text, Value)
readDamlYamlDocument path = do
  content <-
    either (throwIO . CannotReadDamlYaml path . Text.pack . displayException) (pure . decodeUtf8Lenient)
      =<< try @IOException (ByteString.readFile path)
  document <- either throwIO pure (decodeDamlYaml content)
  pure (content, document)

-- | Throws a 'DamlYamlError'.
readDamlYaml :: FilePath -> IO DamlYamlFile
readDamlYaml path = do
  (content, document) <- readDamlYamlDocument path
  damlYaml <- either throwIO pure (parseDamlYaml document)
  pure DamlYamlFile {path, content, damlYaml}
