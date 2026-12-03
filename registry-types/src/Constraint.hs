{-# LANGUAGE DerivingVia #-}

-- | Version constraints of daml.yaml and the registry index, in the npm range
-- syntax that salve parses, for example @^1.2.0@. Each version in a
-- constraint has three numbers.
module Constraint
  ( Constraint
  , constraintText
  , parseConstraint
  , matches
  , anyVersion
  , matchesEveryVersion
  , caretConstraint
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Salve
import Types.Shared (AsJsonString (..), JsonString (..), VersionNumber (..), renderVersionNumber)

-- | Keeps the text as written, so that messages and daml.yaml show the user's
-- spelling.
data Constraint = Constraint
  { text :: Text
  , parsed :: Salve.Constraint
  }
  deriving stock (Eq, Ord, Show)
  deriving (FromJSON, ToJSON) via AsJsonString Constraint

instance JsonString Constraint where
  renderJsonString = constraintText
  parseJsonString = parseConstraint

constraintText :: Constraint -> Text
constraintText constraint = constraint.text

parseConstraint :: Text -> Either Text Constraint
parseConstraint written =
  maybe
    (Left ("invalid constraint " <> text <> ": the constraint must be like ^1.2.0, >=1.2.0 <2.0.0 or 1.x.x"))
    (Right . Constraint text)
    (Salve.parseConstraint (Text.unpack text))
  where
    text = Text.strip written

matches :: Constraint -> VersionNumber -> Bool
matches constraint version =
  Salve.satisfiesConstraint constraint.parsed (Salve.makeVersion version.major version.minor version.patch [] [])

anyVersion :: Constraint
anyVersion = unsafeConstraint "x.x.x"

matchesEveryVersion :: Constraint -> Bool
matchesEveryVersion constraint = constraint.parsed == anyVersion.parsed

-- | The constraint @^x.y.z@: the versions from x.y.z on that have the same
-- numbers as x.y.z up to and including its leftmost non-zero number.
caretConstraint :: VersionNumber -> Constraint
caretConstraint version = unsafeConstraint ("^" <> renderVersionNumber version)

unsafeConstraint :: Text -> Constraint
unsafeConstraint text = Constraint {text, parsed = Salve.unsafeParseConstraint (Text.unpack text)}
