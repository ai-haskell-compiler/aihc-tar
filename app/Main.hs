-- | Extract one tar archive onto the filesystem.
--
-- > aihc-tar extract ARCHIVE -C DEST
--
-- The archive is parsed by the pure library. This program only reads the
-- archive and writes the entries. Exit 0 when the archive is extracted, 1
-- when it is rejected, 2 on a usage error. A rejection writes nothing.
-- @--version@ prints the package version.
module Main (main) where

import Codec.Archive.Tar (Content (..), Entry (..), Error, readEntries)
import Data.ByteString qualified as BS
import Data.Version (showVersion)
import Paths_aihc_tar (version)
import System.Directory
  ( Permissions,
    createDirectoryIfMissing,
    emptyPermissions,
    setOwnerExecutable,
    setOwnerReadable,
    setOwnerSearchable,
    setOwnerWritable,
    setPermissions,
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--version"] -> putStrLn ("aihc-tar " ++ showVersion version)
    ["extract", archive, "-C", dest] -> do
      bytes <- BS.readFile archive
      case readEntries bytes of
        Left err -> reject err
        Right entries -> mapM_ (writeEntry dest) entries
    _ -> do
      hPutStrLn stderr "usage: aihc-tar extract ARCHIVE -C DEST"
      exitWith (ExitFailure 2)

writeEntry :: FilePath -> Entry -> IO ()
writeEntry dest entry =
  let path = foldl (</>) dest (entryComponents entry)
   in case entryContent entry of
        Directory -> createDirectoryIfMissing True path
        Regular {regularExecutable = executable, regularBytes = bytes} -> do
          createDirectoryIfMissing True (takeDirectory path)
          BS.writeFile path bytes
          setPermissions path (filePermissions executable)

filePermissions :: Bool -> Permissions
filePermissions executable =
  setOwnerReadable True $
    setOwnerWritable True $
      setOwnerExecutable executable $
        setOwnerSearchable False emptyPermissions

reject :: Error -> IO a
reject err = do
  hPutStrLn stderr (show err)
  exitWith (ExitFailure 1)
