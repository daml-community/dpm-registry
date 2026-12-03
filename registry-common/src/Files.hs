module Files
  ( readFileIfExists
  ) where

import Control.Exception (tryJust)
import Control.Monad (guard)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import System.IO.Error (isDoesNotExistError)

readFileIfExists :: FilePath -> IO (Maybe ByteString)
readFileIfExists path = either (const Nothing) Just <$> tryJust (guard . isDoesNotExistError) (ByteString.readFile path)
