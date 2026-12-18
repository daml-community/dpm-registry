-- | Text output of commands.
module Output
  ( alignColumns
  , escapeTerminalControls
  , writeLines
  , writeStyledLines
  , Style (..)
  , bold
  , dim
  , red
  , green
  , yellow
  , warning
  ) where

import Data.Char (isControl, showLitChar)
import Data.List (unsnoc)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import System.Console.ANSI (Color (..), ColorIntensity (..), ConsoleIntensity (..), ConsoleLayer (..), SGR (..), setSGRCode)

-- | Lines of plain and painted cells, with each cell but the last padded to
-- the width of its column's plain text and two spaces between the cells.
alignColumns :: [[(Text, Text)]] -> [Text]
alignColumns rows = map alignRow rows
  where
    widths = Map.fromListWith max [(column, Text.length plain) | Just (cells, _) <- map unsnoc rows, (column, (plain, _)) <- zip [0 :: Int ..] cells]
    alignRow row = case unsnoc row of
      Nothing -> ""
      Just (cells, (_, lastCell)) ->
        Text.concat [paintCell column cell | (column, cell) <- zip [0 ..] cells] <> lastCell
    paintCell column (plain, painted) =
      painted <> Text.replicate (Map.findWithDefault 0 column widths + 2 - Text.length plain) " "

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

-- | Makes terminal control characters visible without quoting the text around them.
escapeTerminalControls :: Text -> Text
escapeTerminalControls = Text.concatMap $ \character ->
  if isControl character
    then Text.pack (showLitChar character "")
    else Text.singleton character

writeLines :: [Text] -> IO ()
writeLines = Text.putStr . Text.unlines . map escapeTerminalControls

-- | The caller escapes untrusted text with 'escapeTerminalControls' before it
-- adds styling.
writeStyledLines :: [Text] -> IO ()
writeStyledLines = Text.putStr . Text.unlines
