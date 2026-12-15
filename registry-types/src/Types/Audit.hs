{-# LANGUAGE DerivingVia #-}

-- | The audit reports of the identity repository, and the result of reading
-- the repository.
--
-- @audits\/dars\/@ has one directory per DAR, named by the digest of the DAR
-- in hexadecimal without the @sha256:@ prefix, because Windows does not allow
-- @:@ in a file name:
--
-- > audits/
-- >     dars/
-- >         <dar-hash>/
-- >             <identity>-<date>.json
-- >             <identity>-<date>.json.sig
-- >             <identity>-<date>.revoke.json
-- >             <identity>-<date>.revoke.json.sig
--
-- The directory name and the file name are not signed, so they only locate the
-- files. The reports of a DAR are the reports whose 'darHash' is the digest of
-- the DAR, also when they are in the directory of another DAR. The file name
-- stem pairs a report with its signature and its audit revocation.

module Types.Audit
  ( AuditId (..)
  , ReportVersion (..)
  , Audit (..)
  , GitRevision (..)
  , Source (..)
  , SourceRepository (..)
  , Assessment (..)
  , Decision (..)
  , renderDecision
  , AuditRevocation (..)
  , RepositoryAudit (..)
  , repositoryAuditPassed
  , repositoryAuditFailed
  , IdentityRepository (..)
  ) where

import Data.Aeson
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time (UTCTime)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Types.Identity (Fingerprint, Identity, KeyRevocation)
import Types.Shared (AsJsonString (..), DarDigest, IdentityName, JsonString (..), SourceDigest, WithJsonOptions (..), WithStrictJsonOptions (..), isLowercaseHexadecimal, parseJSONWithComputedField, toJSONWithComputedField)

-- | The @audit-id@ of a report, a UUID. A revocation names the report that it
-- revokes by its audit-id.
newtype AuditId = AuditId Text
  deriving stock (Eq, Ord, Show)
  deriving newtype (FromJSON, ToJSON)

-- | The format of an audit report, from its @version@ field. 'parseJSON'
-- rejects a report with a version that this build does not know, because the
-- meaning of every other field depends on the version.
--
-- The version is a JSON string and not a number. JSON has more than one
-- spelling of a number, for example @1@, @1.0@ and @1e0@, and a program that
-- writes a report again can change the spelling, which changes the bytes that
-- the detached signature covers.
data ReportVersion
  = ReportVersion1
  deriving stock (Eq, Ord, Show)
  deriving (FromJSON, ToJSON) via AsJsonString ReportVersion

instance JsonString ReportVersion where
  renderJsonString = renderReportVersion
  parseJsonString = parseReportVersion

parseReportVersion :: Text -> Either Text ReportVersion
parseReportVersion = \case
  "1.0" -> Right ReportVersion1
  text -> Left ("unknown audit report version " <> text <> ": the version must be 1.0")

renderReportVersion :: ReportVersion -> Text
renderReportVersion = \case
  ReportVersion1 -> "1.0"


-- | An audit report about one DAR, named by its digest. The report does not
-- apply to the dependencies in the closure of the DAR, which are DARs with
-- their own audit reports.
--
-- Every field of 'Audit' is required, and 'Types.Shared.strictJsonOptions' rejects
-- unknown fields, so a report that does not match the format of its 'version'
-- does not decode. A field that is added to a version must be required too: a
-- report without an optional field could also be a report from before the
-- field was added, so an optional field needs a new version.
data Audit = Audit
  { version :: ReportVersion
  , auditId :: AuditId
  , -- | The identity that signed the report, by the name of its directory in
    -- @identities\/@.
    auditor :: IdentityName
  , -- | The fingerprint of the key that signed the report, in
    -- @identities\/\<auditor\>\/\<fingerprint\>\/key.asc@. Reading the
    -- repository fails when the identity 'auditor' does not have a key with
    -- this fingerprint, also when another identity has the key.
    auditorFingerprint :: Fingerprint
  , -- | The digest of the audited DAR.
    darHash :: DarDigest
  , source :: Source
  , assessment :: Assessment
  }
  deriving stock (Generic, Eq, Show)
  deriving (FromJSON, ToJSON) via WithStrictJsonOptions Audit

-- | A git object ID in lowercase hexadecimal, as git writes it: the @rev@ of a
-- 'Source'.
--
-- A branch or a tag is not a revision here, because a branch or a tag can
-- point to another commit after the report is signed, and the audited source
-- would then change.
newtype GitRevision = GitRevision Text
  deriving stock (Eq, Ord, Show)
  deriving (FromJSON, ToJSON) via AsJsonString GitRevision

instance JsonString GitRevision where
  renderJsonString (GitRevision revision) = revision
  parseJsonString = parseGitRevision

parseGitRevision :: Text -> Either Text GitRevision
parseGitRevision text
  | (Text.length text == 40 || Text.length text == 64) && isLowercaseHexadecimal text = Right (GitRevision text)
  | otherwise = Left ("invalid git revision " <> text <> ": the revision must be a commit hash of 40 or 64 lowercase hexadecimal digits")

data Source = Source
  { closed :: Bool
  , repository :: Maybe SourceRepository
  , -- | Binds the report to the audited source, also when the source isn't
    -- published.
    hash :: SourceDigest
  }
  deriving stock (Eq, Show)

data SourceRepository = SourceRepository
  { url :: Text
  , rev :: GitRevision
  }
  deriving stock (Eq, Show)

-- | The JSON form of 'Source', which has url and rev next to the other fields.
data SourceFields = SourceFields
  { closed :: Bool
  , url :: Maybe Text
  , rev :: Maybe GitRevision
  , hash :: SourceDigest
  }
  deriving stock (Generic)
  deriving (FromJSON, ToJSON) via WithStrictJsonOptions SourceFields

instance FromJSON Source where
  parseJSON value = do
    fields <- parseJSON @SourceFields value
    repository <- case (fields.url, fields.rev) of
      (Just url, Just rev) -> pure (Just SourceRepository {url, rev})
      (Nothing, Nothing) -> pure Nothing
      (Just _, Nothing) -> fail "the source has a url without the rev that was audited"
      (Nothing, Just _) -> fail "the source has a rev without the url of the repository"
    pure Source {closed = fields.closed, repository, hash = fields.hash}

instance ToJSON Source where
  toJSON source =
    toJSON
      SourceFields
        { closed = source.closed
        , url = (.url) <$> source.repository
        , rev = (.rev) <$> source.repository
        , hash = source.hash
        }

data Assessment = Assessment
  { date :: UTCTime
  , decision :: Decision
  , message :: Text
  }
  deriving stock (Generic, Eq, Show)
  deriving (FromJSON, ToJSON) via WithStrictJsonOptions Assessment

data Decision = Passed | Failed
  deriving stock (Eq, Ord, Show)
  deriving (FromJSON, ToJSON) via AsJsonString Decision

instance JsonString Decision where
  renderJsonString = renderDecision
  parseJsonString = \case
    "passed" -> Right Passed
    "failed" -> Right Failed
    other -> Left ("expected \"passed\" or \"failed\", got: " <> Text.pack (show other))

renderDecision :: Decision -> Text
renderDecision = \case
  Passed -> "passed"
  Failed -> "failed"

-- | The content of @audits\/dars\/\<dar-hash\>\/\<stem\>.revoke.json@.
data AuditRevocation = AuditRevocation
  { -- | The @audit-id@ of the revoked report. The file name is not signed, so
    -- reading the repository fails when this is not the @audit-id@ of
    -- @\<stem\>.json@.
    auditId :: AuditId
  , revokedAt :: UTCTime
  , -- | Free text, which can be empty. Every audit revocation with a valid
    -- signature invalidates the report, whatever its reason.
    reason :: Text
  }
  deriving stock (Generic, Eq, Show)
  deriving (FromJSON, ToJSON) via WithJsonOptions AuditRevocation

-- | An audit report of the identity repository whose signature verifies
-- against the key of its auditor, with the revocations that invalidate it.
data RepositoryAudit = RepositoryAudit
  { report :: Audit
  , path :: Text
    -- ^ The path of the report in the repository, for example
    -- @audits\/dars\/\<dar-hash\>\/\<stem\>.json@.
  , revocation :: Maybe AuditRevocation
  , keyRevocation :: Maybe KeyRevocation
    -- ^ The revocation of the auditor's key, if it invalidates the report. A
    -- report that was added or changed after its key was revoked is invalid,
    -- whatever the reason of the revocation. A key revoked as compromised or
    -- malicious also invalidates the reports from before the revocation.
  }
  deriving stock (Generic, Eq, Show)

repositoryAuditPassed :: RepositoryAudit -> Bool
repositoryAuditPassed audit =
  isNothing audit.revocation
    && isNothing audit.keyRevocation
    && audit.report.assessment.decision == Passed

repositoryAuditFailed :: RepositoryAudit -> Bool
repositoryAuditFailed audit =
  isNothing audit.revocation
    && isNothing audit.keyRevocation
    && audit.report.assessment.decision == Failed

instance ToJSON RepositoryAudit where
  toJSON = toJSONWithComputedField "passed" repositoryAuditPassed

instance FromJSON RepositoryAudit where
  parseJSON = parseJSONWithComputedField "passed" repositoryAuditPassed

-- | The identities and the audit reports of a clone of the identity
-- repository.
data IdentityRepository = IdentityRepository
  { identities :: Map IdentityName Identity
  , audits :: Map DarDigest [RepositoryAudit]
    -- ^ The audit reports by the digest of their @dar-hash@ field.
  }
  deriving stock (Eq, Show)
