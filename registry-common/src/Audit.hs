{-# LANGUAGE DerivingVia #-}

-- | Which audit reports of the identity repository apply to a DAR, and the
-- output of the @audit@ command.
module Audit
  ( ReportStatus (..)
  , AuditResult (..)
  , checkReports
  , reportStatus
  , renderReportStatus
  , renderAuditDate
  , renderAuditState
  , auditExitCode
  , Style (..)
  , renderAuditResult
  ) where

import DAR.Inspect (DarPackage (..), qualifiedPackageId)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Output (alignColumns, escapeTerminalControls)
import System.Console.ANSI (Color (..), ColorIntensity (..), ConsoleIntensity (..), ConsoleLayer (..), SGR (..), setSGRCode)
import System.Exit (ExitCode (..))
import Types.Audit
import Types.Identity (Fingerprint (..), IdentityKey (..), KeyRevocation (..), RevokedKey (..), renderRevocationReason)
import Types.Shared (CommitHash (..), DarDigest, KeyExpiry (..), renderIdentityName, renderPackageName)

-- | Whether a report applies to the DAR. A report that is valid can still have
-- the decision "failed".
data ReportStatus
  = Valid
  | AuditRevoked Text
    -- ^ The reason, as the output of @audit@ shows it.
  | IdentityRevoked Text
    -- ^ A key of the auditor's identity is revoked. The reason, as the output
    -- of @audit@ shows it.
  | KeyExpired Text
    -- ^ The report was signed after the auditor's key expired. The reason, as
    -- the output of @audit@ shows it.
  deriving stock (Eq, Show)

renderReportStatus :: ReportStatus -> Text
renderReportStatus = \case
  Valid -> "valid"
  AuditRevoked _ -> "revoked"
  IdentityRevoked _ -> "identity revoked"
  KeyExpired _ -> "key expired"

invalidReason :: ReportStatus -> Maybe Text
invalidReason = \case
  Valid -> Nothing
  AuditRevoked reason -> Just reason
  IdentityRevoked reason -> Just reason
  KeyExpired reason -> Just reason

reportStatus :: RepositoryAudit -> ReportStatus
reportStatus audit
  | Just revocation <- audit.revocation =
      AuditRevoked ("the auditor revoked the report" <> if Text.null revocation.reason then "" else ": " <> revocation.reason)
  | Just revokedKey <- audit.identityRevocation =
      let Fingerprint fingerprint = revokedKey.revokedKey.fingerprint
       in IdentityRevoked
            ( "the auditor's key "
                <> fingerprint
                <> " is revoked as "
                <> renderRevocationReason revokedKey.revocation.reason
                <> ", which invalidates every report of the auditor"
            )
  | Just keyExpiry <- audit.keyExpiry =
      KeyExpired
        ( "the report was signed on "
            <> renderAuditDate keyExpiry.signedAt
            <> ", after the auditor's key expired on "
            <> renderAuditDate keyExpiry.keyExpiredAt
        )
  | otherwise = Valid

renderAuditDate :: UTCTime -> Text
renderAuditDate = Text.pack . formatTime defaultTimeLocale "%Y-%m-%d"

renderAuditState :: Bool -> Text
renderAuditState audited = if audited then "audited" else "unaudited"

data AuditResult = AuditResult
  { commit :: CommitHash
    -- ^ The commit of the identity repository that was read.
  , mainPackage :: DarPackage
  , reports :: [RepositoryAudit]
  }
  deriving stock (Eq, Show)

checkReports :: IdentityRepository -> DarDigest -> [RepositoryAudit]
checkReports repository darDigest = Map.findWithDefault [] darDigest repository.audits

-- | The exit code of @audit@: 0 when the DAR has a valid report that passed
-- and no valid report that failed, 2 when it does not have reports, and 4
-- otherwise. 1 is for a failure of the command.
--
-- One valid report with the decision "failed" is enough for 4, also when a
-- valid report of another auditor passed. A report that is not valid does not
-- count either way.
auditExitCode :: AuditResult -> ExitCode
auditExitCode auditResult
  | any validAndFailed auditResult.reports = ExitFailure 4
  | any repositoryAuditPassed auditResult.reports = ExitSuccess
  | null auditResult.reports = ExitFailure 2
  | otherwise = ExitFailure 4
  where
    validAndFailed report = reportStatus report == Valid && report.report.assessment.decision == Failed

-- | Whether the text gets ANSI colours.
newtype Style = Style Bool

paint :: Style -> [SGR] -> Text -> Text
paint (Style enabled) sgr text
  | not enabled || Text.null text = text
  | otherwise = Text.pack (setSGRCode sgr) <> text <> Text.pack (setSGRCode [Reset])

bold, dim, red, green, yellow, warning :: Style -> Text -> Text
bold style = paint style [SetConsoleIntensity BoldIntensity]
dim style = paint style [SetConsoleIntensity FaintIntensity]
red style = paint style [SetColor Foreground Dull Red]
green style = paint style [SetColor Foreground Dull Green]
yellow style = paint style [SetColor Foreground Dull Yellow]
warning style = paint style [SetConsoleIntensity BoldIntensity, SetColor Foreground Dull Yellow]

-- | Lists the reports that aren't valid after the valid ones, because they
-- don't apply to the DAR.
renderAuditResult :: Style -> AuditResult -> [Text]
renderAuditResult style auditResult =
  ["identity repository at " <> dim style (escapeTerminalControls commitText), ""]
    <> renderReports validReports
    <> case otherReports of
      [] -> []
      _ -> ["", warning style ("!! " <> countOfOthers <> " not valid and " <> were <> " ignored")] <> renderReports otherReports
  where
    validReports = filter ((== Valid) . reportStatus) auditResult.reports
    otherReports = filter ((/= Valid) . reportStatus) auditResult.reports
    (countOfOthers, were) = case length otherReports of
      1 -> ("1 audit is", "was")
      count -> (Text.pack (show count) <> " audits are", "were")
    CommitHash commitText = auditResult.commit

    renderReports reports =
      [ "  " <> bold style (escapeTerminalControls (Text.unwords (filter (not . Text.null) [renderPackageName auditResult.mainPackage.name, auditResult.mainPackage.version])))
      , "    " <> dim style (escapeTerminalControls (qualifiedPackageId auditResult.mainPackage))
      ]
        <> case reports of
          -- "no audit" is not correct when there are reports that are not
          -- valid.
          [] -> ["    " <> yellow style (if null auditResult.reports then "no audit" else "no valid audit")]
          _ -> concat (zipWith renderReport (alignColumns (map reportRow reports)) reports)

    reportRow report =
      [ ("    " <> leadOf report, "    " <> colourOf report (leadOf report))
      , (auditorName report, auditorName report)
      , (renderAuditDate report.report.assessment.date, dim style (renderAuditDate report.report.assessment.date))
      ]

    renderReport mainLine report =
      [mainLine]
        <> map ("      " <>) (wrap 72 (escapeTerminalControls (fromMaybe report.report.assessment.message (invalidReason (reportStatus report)))))

    leadOf report = case reportStatus report of
      Valid -> renderDecision report.report.assessment.decision
      status -> renderReportStatus status

    auditorName report = escapeTerminalControls (renderIdentityName report.report.auditor)

    colourOf report = case reportStatus report of
      Valid | repositoryAuditPassed report -> green style
      Valid -> red style
      _ -> yellow style

-- | Breaks a text into lines of at most the width, at spaces. A word that is
-- longer than the width gets a line of its own.
wrap :: Int -> Text -> [Text]
wrap width text = case Text.words text of
  [] -> []
  firstWord : otherWords -> reverse (foldl addWord [firstWord] otherWords)
  where
    addWord wrapped word = case wrapped of
      line : earlierLines
        | Text.length line + 1 + Text.length word <= width -> (line <> " " <> word) : earlierLines
      _ -> word : wrapped
