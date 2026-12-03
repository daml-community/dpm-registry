-- | The source archive of a project, uploaded by @dpm registry publish@.
module SourceArchive
  ( SourceArchiveError (..)
  , sourceArchive
  ) where

import qualified Codec.Archive.Zip as Zip
import Control.Exception (Exception (..), throwIO)
import Control.Monad (filterM, forM, unless, when)
import qualified Data.ByteString.Lazy as LazyByteString
import Data.List (isPrefixOf)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import System.Directory (doesDirectoryExist, doesFileExist, getModificationTime, listDirectory, pathIsSymbolicLink)
import System.FilePath (isExtensionOf, isRelative, splitDirectories, (</>))
import Data.Text (Text)
import qualified Data.Text as Text
import Types.Api (changelogFileName, licenseFileName, readmeFileName)

data SourceArchiveError
  = MissingLicense {projectDirectory :: FilePath}
  | InvalidSourceArchivePath FilePath Text

instance Show SourceArchiveError where
  show = displayException

instance Exception SourceArchiveError where
  displayException exception = Text.unpack $ case exception of
    MissingLicense {projectDirectory} ->
      "the project directory " <> Text.pack projectDirectory <> " does not have a LICENSE file"
    InvalidSourceArchivePath path reason ->
      "the source archive cannot include " <> Text.pack path <> ": " <> reason

sourceArchive :: FilePath -> FilePath -> IO Zip.Archive
sourceArchive projectDirectory sourceDirectory = do
  unless (isRelative sourceDirectory && ".." `notElem` splitDirectories sourceDirectory) $
    throwIO (InvalidSourceArchivePath sourceDirectory "the source directory must be relative and cannot contain '..'")
  hasLicense <- doesFileExist (projectDirectory </> Text.unpack licenseFileName)
  unless hasLicense (throwIO MissingLicense {projectDirectory})
  documentationFiles <- filterM (doesFileExist . (projectDirectory </>)) (map Text.unpack [readmeFileName, changelogFileName])
  damlFiles <- damlFilesIn sourceDirectory
  entries <- forM (["daml.yaml", Text.unpack licenseFileName] <> documentationFiles <> damlFiles) $ \path -> do
    rejectSymbolicLink path
    content <- LazyByteString.readFile (projectDirectory </> path)
    modificationTime <- getModificationTime (projectDirectory </> path)
    pure (Zip.toEntry path (floor (utcTimeToPOSIXSeconds modificationTime)) content)
  pure (foldr Zip.addEntryToArchive Zip.emptyArchive entries)
  where
    rejectSymbolicLink path = do
      isSymbolicLink <- pathIsSymbolicLink (projectDirectory </> path)
      when isSymbolicLink $
        throwIO (InvalidSourceArchivePath path "symbolic links are not allowed")
    damlFilesIn directory = do
      rejectSymbolicLink directory
      names <- listDirectory (projectDirectory </> directory)
      fmap concat . forM names $ \name -> do
        let path = directory </> name
        isDirectory <- doesDirectoryExist (projectDirectory </> path)
        if isDirectory
          then if "." `isPrefixOf` name then pure [] else damlFilesIn path
          else pure [path | ".daml" `isExtensionOf` name]
