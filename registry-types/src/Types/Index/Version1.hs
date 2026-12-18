{-# LANGUAGE DerivingVia #-}

-- | The index format of @\/v1\/index@, for plugins built before
-- @\/v2\/index@. Their decoder refuses unknown fields, so this module copies
-- every type whose JSON form differs from the current one, and the server
-- encodes the current 'Current.Index' through 'fromIndex'.
module Types.Index.Version1
  ( Index
  , fromIndex
  ) where

import Data.Aeson (ToJSON (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import Data.Text (Text)
import Data.Time (UTCTime)
import GHC.Generics (Generic)
import qualified SdkCatalog as Current
import Types.Audit (RepositoryAudit, repositoryAuditPassed)
import Types.Identity (Fingerprint, IdentityMeta, KeyRevocation)
import qualified Types.Identity as Current
import Types.Index (OciReference, OciRegistry, PackagePath, PublishedSource, RegistryDependencies)
import qualified Types.Index as Current
import Types.Shared

data Index = Index
  { generatedAt :: UTCTime
  , ociRegistry :: OciRegistry
  , sdkCatalog :: Map SdkVersion SdkCatalogEntry
  , categories :: Set Category
  , identityRepositoryUrl :: Text
  , identityRepositoryCommit :: CommitHash
  , identities :: Map IdentityName Identity
  , packages :: [Package]
  }
  deriving stock (Generic)
  deriving (ToJSON) via WithJsonOptions Index

data SdkCatalogEntry = SdkCatalogEntry
  { manifestSdkVersions :: Set SdkVersion
  , components :: Map Text SdkVersion
  , lfVersion :: LfVersion
  , packages :: [SubPackage]
  }
  deriving stock (Generic)
  deriving (ToJSON) via WithJsonOptions SdkCatalogEntry

data Package = Package
  { path :: PackagePath
  , versions :: [PackageVersion]
  }
  deriving stock (Generic)
  deriving (ToJSON) via WithJsonOptions Package

data PackageVersion = PackageVersion
  { subPackages :: [SubPackage]
  , dependencies :: RegistryDependencies
  , version :: VersionNumber
  , mainPackageId :: PackageId
  , description :: Text
  , categories :: Set Category
  , manifestSdkVersion :: SdkVersion
  , statedBuildVersions :: StatedBuildVersions
  , lfVersion :: LfVersion
  , source :: Maybe PublishedSource
  , ociReference :: OciReference
  , darDigest :: DarDigest
  , darSignature :: ArmoredSignature
  , publishedAt :: UTCTime
  , audits :: [RepositoryAudit]
  }
  deriving stock (Generic)

-- | The decoder of these plugins refuses a version whose @audited@ differs
-- from its own computation, which ignores failed audits.
instance ToJSON PackageVersion where
  toJSON = toJSONWithComputedField "audited" (any repositoryAuditPassed . (.audits))

data Identity = Identity
  { provider :: IdentityName
  , meta :: IdentityMeta
  , activeKey :: Maybe IdentityKey
  , revokedKeys :: [RevokedKey]
  }
  deriving stock (Generic)
  deriving (ToJSON) via WithJsonOptions Identity

data IdentityKey = IdentityKey
  { fingerprint :: Fingerprint
  , key :: PublicKey
  }
  deriving stock (Generic)
  deriving (ToJSON) via WithJsonOptions IdentityKey

data RevokedKey = RevokedKey
  { revokedKey :: IdentityKey
  , revocation :: KeyRevocation
  }
  deriving stock (Generic)
  deriving (ToJSON) via WithJsonOptions RevokedKey

fromIndex :: Current.Index -> Index
fromIndex index =
  Index
    { generatedAt = index.generatedAt
    , ociRegistry = index.ociRegistry
    , -- List the packages of every LF version, so the plugin's upload check
      -- accepts a DAR for any of them. The server still checks the DAR
      -- against its own LF version.
      sdkCatalog =
        Map.mapMaybe
          ( \entry -> do
              (highestLfVersion, _) <- Map.lookupMax entry.packagesByLfVersion
              pure
                SdkCatalogEntry
                  { manifestSdkVersions = entry.manifestSdkVersions
                  , components = entry.components
                  , lfVersion = highestLfVersion
                  , packages =
                      Map.elems $
                        Map.fromList
                          [ (subPackage.packageId, subPackage)
                          | subPackages <- Map.elems entry.packagesByLfVersion
                          , subPackage <- subPackages
                          ]
                  }
          )
          index.sdkCatalog.byDamlcVersion
    , categories = index.categories
    , identityRepositoryUrl = index.identityRepositoryUrl
    , identityRepositoryCommit = index.identityRepositoryCommit
    , identities =
        Map.map
          ( \identity ->
              Identity
                { provider = identity.provider
                , meta = identity.meta
                , activeKey = fromIdentityKey <$> identity.activeKey
                , revokedKeys =
                    [ RevokedKey {revokedKey = fromIdentityKey revoked.revokedKey, revocation = revoked.revocation}
                    | revoked <- identity.revokedKeys
                    ]
                }
          )
          index.identities
    , packages =
        [ Package
            { path = package.path
            , versions =
                [ PackageVersion
                    { subPackages = version.subPackages
                    , dependencies = version.dependencies
                    , version = version.version
                    , mainPackageId = version.mainPackageId
                    , description = version.description
                    , categories = version.categories
                    , manifestSdkVersion = version.manifestSdkVersion
                    , statedBuildVersions = version.statedBuildVersions
                    , lfVersion = version.lfVersion
                    , source = version.source
                    , ociReference = version.ociReference
                    , darDigest = version.darDigest
                    , darSignature = version.darSignature
                    , publishedAt = version.publishedAt
                    , audits = version.audits
                    }
                | version <- package.versions
                ]
            }
        | package <- index.packages
        ]
    }
  where
    fromIdentityKey :: Current.IdentityKey -> IdentityKey
    fromIdentityKey identityKey = IdentityKey {fingerprint = identityKey.fingerprint, key = identityKey.key}
