-- | The OCI artifact of a DAR, in the layout that @dpm publish dar@ pushes and
-- that @dpm install package@ pulls.
module DAR.Artifact
  ( DarArtifact (..)
  , SignedFile (..)
  , DarArtifactContents (..)
  , darArtifact
  , darRepositoryName
  ) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import DarYaml (DarYaml (..), encodeDarYaml)
import Oci.Distribution (RepositoryName (..))
import Oci.Image
import Types.Api (PackageFiles, namedPackageFiles)
import Types.Index (PackagePath (..))
import Types.Shared (ArmoredSignature, PackageId, VersionNumber, renderArmoredSignature, renderIdentityName, renderPackageId, renderPackageName, renderVersionNumber)

titleAnnotation :: Text
titleAnnotation = "org.opencontainers.image.title"

data SignedFile = SignedFile
  { content :: ByteString
  , signature :: ArmoredSignature
    -- ^ An armored detached signature over 'content'.
  }
  deriving stock (Eq, Show)

data DarArtifactContents = DarArtifactContents
  { packagePath :: PackagePath
  , version :: VersionNumber
  , mainPackageId :: PackageId
  , created :: UTCTime
    -- ^ The value of the created annotation.
  , dar :: SignedFile
  , packageFiles :: PackageFiles ByteString
  , source :: Maybe SignedFile
    -- ^ The source archive that the DAR was built from.
  , packageMetadata :: SignedFile
    -- ^ The upload metadata JSON file.
  }

data DarArtifact = DarArtifact
  { repository :: RepositoryName
  , tag :: Text
  , blobs :: [(Digest, ByteString)]
    -- ^ The content of the config and of each layer of 'manifest', by digest.
  , manifest :: Manifest
  }
  deriving stock (Eq, Show)

darRepositoryName :: PackagePath -> RepositoryName
darRepositoryName packagePath =
  RepositoryName (Text.intercalate "/" ["dars", provider, Text.toLower packageName])
  where
    provider = renderIdentityName packagePath.provider
    packageName = renderPackageName packagePath.packageName

darArtifact :: DarArtifactContents -> DarArtifact
darArtifact DarArtifactContents {packagePath, version, mainPackageId, created, dar, packageFiles, source, packageMetadata} =
  DarArtifact
    { repository = darRepositoryName packagePath
    , tag = renderVersionNumber version
    , blobs =
        [ (layer.digest, content)
        | (layer, content) <- [(configLayer, configContent), (darLayer, dar.content), (darManifestLayer, darManifestContent)] <> fileLayers
        ]
    , manifest =
        Manifest
          { artifactType = Just "application/vnd.dar.artifact"
          , config = configLayer
          , layers = darLayer :| (darManifestLayer : map fst fileLayers)
          , annotations =
              Just
                ( Map.fromList
                    [ ("org.opencontainers.image.version", renderVersionNumber version)
                    , ("org.opencontainers.image.created", Text.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" created))
                    ]
                )
          }
    }
  where
    provider = renderIdentityName packagePath.provider
    mainPackageIdText = renderPackageId mainPackageId
    packageName = renderPackageName packagePath.packageName

    darFileName = provider <> "+" <> packageName <> "-" <> renderVersionNumber version <> ".dar"

    configContent = "{}"
    configLayer = descriptorFor emptyMediaType Nothing configContent

    darLayer = fileLayer darFileName dar.content [("network.canton.dpm.main-package-id", mainPackageIdText)]

    darManifestContent = encodeDarYaml DarYaml {darPath = Text.unpack darFileName, mainPackageId}
    darManifestLayer = fileLayer "dar.yaml" darManifestContent []

    signedFilesBesidesDar = [("source.zip", sourceFile) | Just sourceFile <- [source]] <> [("package-metadata.json", packageMetadata)]
    fileLayers =
      [ (fileLayer name content [], content)
      | (name, content) <- namedPackageFiles packageFiles <> [(name, signedFile.content) | (name, signedFile) <- signedFilesBesidesDar]
      ]
        <> [ (signatureLayer (name <> ".asc") signatureBytes, signatureBytes)
           | (name, signedFile) <- (darFileName, dar) : signedFilesBesidesDar
           , let signatureBytes = encodeUtf8 (renderArmoredSignature signedFile.signature)
           ]

    fileLayer fileName content extraAnnotations =
      descriptorFor "application/vnd.dar.file" (Just (Map.fromList ((titleAnnotation, fileName) : extraAnnotations))) content

    signatureLayer fileName = descriptorFor "application/pgp-signature" (Just (Map.singleton titleAnnotation fileName))
