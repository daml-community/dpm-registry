-- | Edits of daml.yaml that replace whole sections of the root mapping, and
-- keep the text of the rest of the file.
--
-- The section of a root key is the line of the key and the lines of its
-- value. Blank lines and comment lines at column 0 at the end of a section are
-- the comment of the next key, and are not part of the section.
module DamlYaml.Edit
  ( DamlYamlEdit (..)
  , ListReplacement (..)
  , editDamlYaml
  ) where

import Control.Exception (throwIO)
import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import Data.Aeson.KeyMap (KeyMap)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (emptyArray)
import Data.Conduit (runConduitRes, (.|))
import qualified Data.Conduit.List as Conduit
import Data.List (dropWhileEnd, elemIndex, sortOn)
import qualified Data.Map.Strict as Map
import Control.Monad (guard)
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import qualified Data.Yaml.Pretty as Pretty
import DamlYaml (ArtifactLocationDefinition (..), ComponentReference (..), DamlYamlError (..), artifactLocationUrl, decodeDamlYaml, initArtifactLocation, parseComponentReference, renderArtifactLocation, renderComponentReference)
import Types.RegistryUrl (RegistryUrl, renderRegistryUrl)
import Servant.Client.Core.BaseUrl (Scheme (..))
import Text.Libyaml (Event (..), MappingStyle (..), MarkedEvent (..), SequenceStyle (..), YamlMark (..), decodeMarked)
import Types.Index (AuditPolicy (..), OciRegistry (..), renderAuditPolicy)
import Types.Shared (IdentityName)

data ListReplacement = ListReplacement
  { key :: Text
  , entries :: [Value]
  }
  deriving stock (Eq, Show)

data DamlYamlEdit
  = Initialize
      { registryUrl :: RegistryUrl
      , identityRepository :: Text
      , author :: Maybe IdentityName
      , description :: Maybe Text
      , ociRegistry :: OciRegistry
      , componentRegistry :: Text
      }
  | ReplaceLists {lists :: [ListReplacement]}
  deriving stock (Eq, Show)

data RootEntry = RootEntry
  { key :: Text
  , keyStart :: YamlMark
  , valueEvents :: [MarkedEvent]
  }

-- | The lines of a root key: the line of the key and the lines of its value,
-- up to the line before endLine.
data Section = Section
  { entry :: RootEntry
  , startLine :: Int
  , endLine :: Int
  }

-- | Replaces the lines from startLine up to the line before endLine.
-- @newLines@ set the root keys in @newValues@ to their values.
data LineChange = LineChange
  { startLine :: Int
  , endLine :: Int
  , newLines :: [Text]
  , newValues :: KeyMap Value
  }

data ColumnRewrite = ColumnRewrite
  { startColumn :: Int
  , endColumn :: Int
  , replacement :: Text
  }

-- | Applies the edit to the content of daml.yaml. Throws a 'DamlYamlError'.
editDamlYaml :: Text -> DamlYamlEdit -> IO Text
editDamlYaml content edit = do
  document <- either throwIO pure (decodeDamlYaml content)
  events <- runConduitRes (decodeMarked (encodeUtf8 content) .| Conduit.consume)
  either throwIO pure $ do
    entries <- case map (.yamlEvent) events of
      [EventStreamStart, EventStreamEnd] -> Right []
      EventStreamStart : EventDocumentStart : EventMappingStart _ BlockMapping _ : _ -> rootEntries (drop 3 events)
      _ -> Left (CannotEdit "the document is not a block mapping")
    case [key | (key, count) <- Map.toList (Map.fromListWith (+) [(entry.key, 1 :: Int) | entry <- entries]), count > 1] of
      key : _ -> Left (CannotEdit (key <> " is twice in the document"))
      [] -> Right ()
    -- A file with CRLF line endings keeps them in the lines that the edit
    -- writes.
    let lineEnding = if "\r\n" `Text.isInfixOf` content then "\r\n" else "\n"
        fileLines = [fromMaybe line (Text.stripSuffix "\r" line) | line <- Text.lines content]
        rootMapping = case document of
          Object mapping -> mapping
          _ -> KeyMap.empty
        section key = case break ((== key) . (.key)) entries of
          (_, entry : next) ->
            let startLine = entry.keyStart.yamlLine
                nextKeyLine = maybe (length fileLines) (.keyStart.yamlLine) (listToMaybe next)
                isNextKeyComment line = Text.null (Text.strip line) || "#" `Text.isPrefixOf` line
             in Just
                  Section
                    { entry
                    , startLine
                    , endLine = startLine + length (dropWhileEnd isNextKeyComment (take (nextKeyLine - startLine) (drop startLine fileLines)))
                    }
          (_, []) -> Nothing
        setSection key value =
          let existingSection = section key
              listEntryColumn = case existingSection of
                Just Section {entry}
                  | MarkedEvent {yamlEvent = EventSequenceStart _ BlockSequence _, yamlStartMark} : _ <- entry.valueEvents ->
                      yamlStartMark.yamlColumn
                _ -> 2
           in LineChange
                { startLine = maybe (length fileLines) (.startLine) existingSection
                , endLine = maybe (length fileLines) (.endLine) existingSection
                , newLines = case (value, renderMappingEntry key value) of
                    (Array _, keyLine : listEntryLines) -> keyLine : map (Text.replicate listEntryColumn " " <>) listEntryLines
                    (_, entryLines) -> entryLines
                , newValues = KeyMap.singleton (Key.fromText key) value
                }
    changes <- case edit of
      ReplaceLists lists -> Right [setSection list.key (toJSON list.entries) | list <- lists]
      Initialize {registryUrl, identityRepository, author, description, ociRegistry, componentRegistry} -> do
        -- Add the artifact-locations entry. dpm replaces the name at the start
        -- of a dependency entry with url, and uses plain HTTP when insecure is
        -- true.
        let locationName = renderArtifactLocation initArtifactLocation
            location = toJSON ArtifactLocationDefinition {url = artifactLocationUrl ociRegistry, insecure = ociRegistry.scheme == Http}
        existingLocations <- case KeyMap.lookup "artifact-locations" rootMapping of
          Nothing -> Right KeyMap.empty
          Just Null -> Right KeyMap.empty
          Just (Object locations)
            | KeyMap.member (Key.fromText locationName) locations ->
                Left (CannotEdit ("artifact-locations already has an entry " <> locationName))
            | otherwise -> Right locations
          Just _ -> Left (CannotEdit "artifact-locations is not a mapping")
        let locations = Object (KeyMap.insert (Key.fromText locationName) location existingLocations)
            locationsChange = case section "artifact-locations" of
              -- Add the entry after the entries of a block mapping, with the
              -- indentation of their keys.
              Just Section {entry, endLine}
                | MarkedEvent {yamlEvent = EventMappingStart _ BlockMapping _} : firstKey : _ <- entry.valueEvents ->
                    LineChange
                      { startLine = endLine
                      , endLine
                      , newLines = map (Text.replicate firstKey.yamlStartMark.yamlColumn " " <>) (renderMappingEntry locationName location)
                      , newValues = KeyMap.singleton "artifact-locations" locations
                      }
              _ -> setSection "artifact-locations" locations
        -- A comment explains the audit policies next to audit-policy, where
        -- users change it.
        let registryFields =
              [ "url" .= renderRegistryUrl registryUrl
              , "identity-repository" .= identityRepository
              , "author" .= author
              , "description" .= description
              , "source-repository" .= Null
              , "homepage" .= Null
              , "categories" .= emptyArray
              , "artifact-location" .= locationName
              ]
            auditPolicyComment =
              [ "# Which versions of the registry dependencies to use. A dependency can"
              , "# override it with the same word after its constraint."
              ]
                <> [ "#   " <> Text.justifyLeft 16 ' ' (renderAuditPolicy policy) <> description
                   | (policy, description) <-
                       [ (RequireAudits, "only audited versions")
                       , (PreferAudits, "audited versions where the constraints allow it")
                       , (IgnoreAudits, "the newest versions, audited or not")
                       ]
                   ]
            auditPolicyLines = map ("  " <>) (auditPolicyComment <> renderMappingEntry "audit-policy" (toJSON PreferAudits))
            registryChange =
              (setSection "registry" (object (registryFields <> ["audit-policy" .= PreferAudits])))
                { newLines = renderMappingEntry "registry" (object registryFields) <> auditPolicyLines
                }
        -- dpm pins an oci:// component to its digest at the next
        -- `dpm install package`, but it doesn't pin damlc:3.5.2. Rewrite only
        -- the entries, so that the comments in the list stay.
        let ociComponentEntry entry = do
              reference <- parseComponentReference entry
              guard (isNothing reference.repository && reference.name `elem` ["damlc", "daml-script"])
              pure (renderComponentReference reference {repository = Just (componentRegistry <> "/components")})
            componentRewrites =
              [ (yamlStartMark.yamlLine, [ColumnRewrite {startColumn = yamlStartMark.yamlColumn, endColumn = yamlEndMark.yamlColumn, replacement = ociEntry}])
              | Just Section {entry} <- [section "components"]
              , MarkedEvent {yamlEvent = EventScalar value _ _ _, yamlStartMark, yamlEndMark} <- entry.valueEvents
              , yamlStartMark.yamlLine == yamlEndMark.yamlLine
              , Just ociEntry <- [ociComponentEntry (decodeUtf8Lenient value)]
              ]
            rewrittenComponents = case KeyMap.lookup "components" rootMapping of
              Just (Array components) ->
                KeyMap.singleton "components" (Array (fmap (\case String entry -> String (fromMaybe entry (ociComponentEntry entry)); other -> other) components))
              _ -> KeyMap.empty
            applyRewrite rewrite line = Text.take rewrite.startColumn line <> rewrite.replacement <> Text.drop rewrite.endColumn line
            componentsChanges =
              [ LineChange
                  { startLine = line
                  , endLine = line + 1
                  , newLines = [foldr applyRewrite (fileLines !! line) (sortOn (.startColumn) rewrites)]
                  , newValues = rewrittenComponents
                  }
              | (line, rewrites) <- Map.toList (Map.fromListWith (<>) componentRewrites)
              ]
        -- sortOn is stable, so changes with the same range of lines keep the
        -- order of this list: when artifact-locations is a block mapping at
        -- the end of the file, its new entry comes before the sections that
        -- init adds.
        Right $
          [ locationsChange
          , registryChange
          , setSection "registry-dependencies" emptyArray
          ]
            <> componentsChanges
    let splice position = \case
          change : laterChanges -> take (change.startLine - position) (drop position fileLines) <> change.newLines <> splice change.endLine laterChanges
          [] -> drop position fileLines
        newContent = Text.concat [line <> lineEnding | line <- splice 0 (sortOn (\change -> (change.startLine, change.endLine)) changes)]
        expected = Object (foldr (KeyMap.union . (.newValues)) rootMapping changes)
    if either (const False) (== expected) (decodeDamlYaml newContent)
      then Right newContent
      else Left (CannotEdit "replacing the sections of `dpm registry` would change other values of the file")
  where
    rootEntries = \case
      MarkedEvent {yamlEvent = EventScalar key _ _ _, yamlStartMark} : rest -> do
        -- The value is one event, or the events from a start event to its end
        -- event.
        let depthChange = \case
              EventSequenceStart {} -> 1
              EventMappingStart {} -> 1
              EventSequenceEnd -> -1
              EventMappingEnd -> -1
              _ -> 0 :: Int
            depths = drop 1 (scanl (+) 0 (map (depthChange . (.yamlEvent)) rest))
            (valueEvents, next) = splitAt (1 + length (takeWhile (/= 0) depths)) rest
        (RootEntry {key = decodeUtf8Lenient key, keyStart = yamlStartMark, valueEvents} :) <$> rootEntries next
      [MarkedEvent {yamlEvent = EventMappingEnd}, MarkedEvent {yamlEvent = EventDocumentEnd}, MarkedEvent {yamlEvent = EventStreamEnd}] -> Right []
      _ -> Left (CannotEdit "the file has more than one document, or a key that is not a string")

-- | Renders a null value as a key without a value, so that a key that
-- @init@ writes for the user to fill in is left blank.
renderMappingEntry :: Text -> Value -> [Text]
renderMappingEntry key value =
  map withoutNull (Text.lines (decodeUtf8Lenient (Pretty.encodePretty config (object [Key.fromText key .= value]))))
  where
    withoutNull line = maybe line (<> ":") (Text.stripSuffix ": null" line)
    config =
      Pretty.setConfCompare
        (comparing (`elemIndex` ["url", "identity-repository", "author", "description", "source-repository", "homepage", "categories", "artifact-location", "insecure"]))
        Pretty.defConfig
