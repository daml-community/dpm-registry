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
import Types.Identity (KeyRevocation (..), renderRevocationReason, revokesEveryAudit)
import Types.Index (AuditState (..))
import Types.Shared (CommitHash (..), DarDigest, renderIdentityName, renderPackageName)

-- | Whether a report applies to the DAR. A report that is valid can still have
-- the decision "failed".
data ReportStatus
  = Valid
  | AuditRevoked Text
    -- ^ The reason, as the output of @audit@ shows it.
  | KeyRevoked Text
    -- ^ The reason, as the output of @audit@ shows it.
  deriving stock (Eq, Show)

renderReportStatus :: ReportStatus -> Text
renderReportStatus = \case
  Valid -> "valid"
  AuditRevoked _ -> "revoked"
  KeyRevoked _ -> "key revoked"

invalidReason :: ReportStatus -> Maybe Text
invalidReason = \case
  Valid -> Nothing
  AuditRevoked reason -> Just reason
  KeyRevoked reason -> Just reason

reportStatus :: RepositoryAudit -> ReportStatus
reportStatus audit = case (audit.revocation, audit.keyRevocation) of
  (Just revocation, _) ->
    AuditRevoked ("the auditor revoked the report" <> if Text.null revocation.reason then "" else ": " <> revocation.reason)
  (Nothing, Just keyRevocation)
    | revokesEveryAudit keyRevocation.reason ->
        KeyRevoked
          ( "the auditor's key is revoked as "
              <> renderRevocationReason keyRevocation.reason
              <> ", which invalidates every report that it signed"
          )
    | otherwise -> KeyRevoked "the auditor's key is revoked as rotated, and the report was added after the revocation"
  (Nothing, Nothing) -> Valid

renderAuditDate :: UTCTime -> Text
renderAuditDate = Text.pack . formatTime defaultTimeLocale "%Y-%m-%d"

renderAuditState :: AuditState -> Text
renderAuditState = \case
  FailedAudit -> "failed audit"
  Audited -> "audited"
  Unaudited -> "unaudited"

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
-- and none that failed, 2 when it does not have reports, and 4 otherwise. 1 is
-- for a failure of the command.
auditExitCode :: AuditResult -> ExitCode
auditExitCode auditResult
  | any repositoryAuditPassed auditResult.reports && not (any repositoryAuditFailed auditResult.reports) = ExitSuccess
  | null auditResult.reports = ExitFailure 2
  | otherwise = ExitFailure 4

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
  ["Identities & audits repository at " <> dim style (escapeTerminalControls commitText), ""]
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
