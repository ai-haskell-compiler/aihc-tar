{-# LANGUAGE GADTs #-}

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
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Coerce (coerce)
import Data.Type.Coercion (Coercion (..))
import Data.Version (showVersion)
import Paths_aihc_tar (version)
import System.Directory
  ( Permissions,
    emptyPermissions,
    setOwnerExecutable,
    setOwnerReadable,
    setOwnerSearchable,
    setOwnerWritable,
  )
import System.Directory.OsPath (createDirectoryIfMissing, setPermissions)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)
import System.OsPath (OsPath, encodeFS, takeDirectory, (</>))
import System.OsString (coercionToPlatformTypes)
import System.OsString.Internal.Types (PosixString (PosixString))
import System.OsString.Posix qualified as Posix
import System.Posix.Files.ByteString (createLink, createSymbolicLink, ownerReadMode, ownerWriteMode, unionFileModes)
import System.Posix.IO.ByteString (closeFd, createFile, fdWrite)
import System.Posix.Types (Fd)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--version"] -> putStrLn ("aihc-tar " ++ showVersion version)
    ["extract", archive, "-C", dest] -> do
      bytes <- BS.readFile archive
      destPath <- encodeFS dest
      case readEntries bytes of
        Left err -> reject err
        Right entries -> mapM_ (writeEntry destPath) entries
    _ -> do
      hPutStrLn stderr "usage: aihc-tar extract ARCHIVE -C DEST"
      exitWith (ExitFailure 2)

writeEntry :: OsPath -> Entry -> IO ()
writeEntry dest entry =
  let inside = foldl (</>) dest . map segment
      path = inside (entryComponents entry)
   in case entryContent entry of
        Directory -> createDirectoryIfMissing True path
        Regular {regularExecutable = executable, regularBytes = bytes} -> do
          createDirectoryIfMissing True (takeDirectory path)
          writeBytes path bytes
          setPermissions path (filePermissions executable)
        Symlink target -> do
          createDirectoryIfMissing True (takeDirectory path)
          createSymbolicLink target (rawPath path)
        Hardlink target -> do
          createDirectoryIfMissing True (takeDirectory path)
          createLink (rawPath (inside target)) (rawPath path)

-- | One archive path segment, as a single relative path.
segment :: ByteString -> OsPath
segment = osPath . Posix.fromBytestring

writeBytes :: OsPath -> ByteString -> IO ()
writeBytes path bytes = do
  fd <-
    createFile
      (rawPath path)
      (unionFileModes ownerReadMode ownerWriteMode)
  writeAll fd bytes
  closeFd fd

writeAll :: Fd -> ByteString -> IO ()
writeAll fd bytes
  | BS.null bytes = pure ()
  | otherwise = do
      written <- fdWrite fd bytes
      let count = fromIntegral written :: Int
      if count <= 0
        then fail "incomplete write"
        else writeAll fd (BS.drop count bytes)

rawPath :: OsPath -> ByteString
rawPath path =
  let PosixString short = posixString path
   in SBS.fromShort short

osPath :: Posix.PosixString -> OsPath
osPath path = case coercionToPlatformTypes of
  Right (_, Coercion) -> coerce path
  Left _ -> error "aihc-tar requires a POSIX operating system"

posixString :: OsPath -> Posix.PosixString
posixString path = case coercionToPlatformTypes of
  Right (_, Coercion) -> coerce path
  Left _ -> error "aihc-tar requires a POSIX operating system"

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
