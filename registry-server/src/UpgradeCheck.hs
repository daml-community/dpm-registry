-- | Interprets @dpm upgrade-check --participant@. It exits with 1 both when the
-- upload is not an upgrade and when the check cannot run, for example without
-- java, and only the first prints reasons.
module UpgradeCheck
  ( UpgradeCheckResult (..)
  , upgradeCheckResult
  ) where

import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Exit (ExitCode (..))

data UpgradeCheckResult
  = UpgradeCheckPassed
  | UpgradeCheckRefused {reasons :: NonEmpty Text}
  | UpgradeCheckDidNotRun
  deriving stock (Eq, Show)

upgradeCheckResult :: ExitCode -> Text -> UpgradeCheckResult
upgradeCheckResult exitCode standardOutput =
  case (nonEmpty notAnUpgradeReasons, exitCode) of
    (Just reasons, _) -> UpgradeCheckRefused {reasons}
    (Nothing, ExitSuccess) -> UpgradeCheckPassed
    (Nothing, ExitFailure _) -> UpgradeCheckDidNotRun
  where
    notAnUpgradeReasons = filter ("Upgrade checks indicate that " `Text.isPrefixOf`) (Text.lines standardOutput)
