-- | Conversion of the DAR of an upload to an entry in the registry index.
module IndexEntry
  ( InspectedDar (..)
  , UploadedPackage (..)
  , packageVersionFromUpload
  ) where

import DAR.Inspect (DarInspection (..))
import Data.Map.Strict (Map)
import Data.Time (UTCTime)
import DarPackages (darSubPackages)
import Types.Api (UploadMetadata (..))
import Types.Audit (RepositoryAudit)
import Types.Index (DistinctPaths (..), OciReference, PackageVersion (..), PublishedSource, withAudits)
import Types.Shared (ArmoredSignature, DarDigest, LfVersion, SdkVersion, VersionNumber)

-- | What the server reads from the DAR of an upload.
data InspectedDar = InspectedDar
  { darInspection :: DarInspection
  , version :: VersionNumber
    -- ^ The version of the main DALF.
  , manifestSdkVersion :: SdkVersion
  , lfVersion :: LfVersion
    -- ^ The LF version of the main DALF.
  }

data UploadedPackage = UploadedPackage
  { metadata :: UploadMetadata
  , inspectedDar :: InspectedDar
  , darSignature :: ArmoredSignature
  , source :: Maybe PublishedSource
  }

packageVersionFromUpload
  :: UploadedPackage
  -> Map DarDigest [RepositoryAudit]
  -> OciReference
  -> UTCTime
  -> PackageVersion
packageVersionFromUpload
  UploadedPackage
    { metadata = uploadMetadata
    , inspectedDar = InspectedDar {darInspection = dar, version, manifestSdkVersion, lfVersion}
    , darSignature
    , source
    }
  repositoryAudits
  ociReference
  publishedAt =
    withAudits repositoryAudits PackageVersion
      { subPackages = darSubPackages dar
      , dependencies = uploadMetadata.registryDependencies.elements
      , version
      , mainPackageId = dar.mainPackageId
      , description = uploadMetadata.description
      , sourceRepository = uploadMetadata.sourceRepository
      , homepage = uploadMetadata.homepage
      , categories = uploadMetadata.categories
      , manifestSdkVersion
      , statedBuildVersions = uploadMetadata.statedBuildVersions
      , lfVersion
      , source
      , ociReference
      , darDigest = uploadMetadata.darDigest
      , darSignature
      , publishedAt
      , audits = []
      }
