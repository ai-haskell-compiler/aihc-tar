-- | Extract one tar archive.
--
-- > aihc-tar extract ARCHIVE -C DEST
--
-- Exit 0 when the archive is extracted, 1 when it is rejected, 2 on a usage
-- error. A rejection writes nothing. @--version@ prints the package version.
module Main (main) where

import Codec.Archive.Tar (ExtractError, extract)
import Data.Version (showVersion)
import Paths_aihc_tar (version)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--version"] -> putStrLn ("aihc-tar " ++ showVersion version)
    ["extract", archive, "-C", dest] -> do
      result <- extract archive dest
      case result of
        Right () -> pure ()
        Left err -> reject err
    _ -> do
      hPutStrLn stderr "usage: aihc-tar extract ARCHIVE -C DEST"
      exitWith (ExitFailure 2)

reject :: ExtractError -> IO a
reject err = do
  hPutStrLn stderr (show err)
  exitWith (ExitFailure 1)
