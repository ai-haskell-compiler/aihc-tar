module Main (main) where

import Codec.Archive.Tar
import Control.Monad (unless)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Numeric (showOct)
import System.Exit (exitFailure)

main :: IO ()
main = do
  let longPath = C.pack (replicate 90 'a' ++ "/" ++ replicate 90 'b')
      entries = [Directory (C.pack "dir") 0o755, File (C.pack "dir/empty") 0o644 B.empty,
                 File longPath 0o755 (B.replicate 513 42)]
      directories = [Directory (B.replicate 100 97) 0o755, Directory longPath 0o755]
  archive <- case writeTar entries of
    Left err -> fail err
    Right bytes -> pure bytes
  check "round trip" (readTar archive == Right entries)
  check "long directory names" ((writeTar directories >>= readTar) == Right directories)
  check "empty archive" (readTar (B.replicate 1024 0) == Right [])
  check "empty write" (writeTar [] == Right (B.replicate 1024 0))
  check "invalid checksum" (isLeft (readTar (replace 0 (C.pack "z") archive)))
  check "truncated archive" (isLeft (readTar (B.take (B.length archive - 1) archive)))
  check "missing end marker" (isLeft (readTar (B.take (B.length archive - 1024) archive)))
  check "one end block" (isLeft (readTar (B.take (B.length archive - 512) archive)))
  check "truncated file data" (isLeft (readTar (B.take (3 * 512 + 200) archive)))
  check "nonzero trailing data" (isLeft (readTar (archive <> B.replicate 511 0 <> C.pack "x")))
  check "unsupported type" (isLeft (readTar (changeHeader 156 (C.pack "2") archive)))
  check "directory with data" (isLeft (readTar (changeHeader 124 (C.pack "00000000001\0") archive)))
  check "invalid size" (isLeft (readTar (changeHeader 124 (C.pack "000000 1000\0") archive)))
  check "unsafe read path" (isLeft (readTar (changeHeader 0 (C.pack "../") archive)))
  check "unsupported magic" (isLeft (readTar (changeHeader 257 (C.pack "xxxxx\0") archive)))
  check "unsafe write path" (isLeft (writeTar [File (C.pack "../escape") 0o644 B.empty]))
  check "absolute write path" (isLeft (writeTar [File (C.pack "/escape") 0o644 B.empty]))
  check "bad mode" (isLeft (writeTar [Directory (C.pack "dir") 0o10000]))
  check "unsplittable name" (isLeft (writeTar [File (C.pack (replicate 101 'x')) 0o644 B.empty]))
  putStrLn "All tests passed"

check :: String -> Bool -> IO ()
check label ok = unless ok $ putStrLn ("FAIL: " ++ label) >> exitFailure

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

replace :: Int -> B.ByteString -> B.ByteString -> B.ByteString
replace offset value bytes =
  B.take offset bytes <> value <> B.drop (offset + B.length value) bytes

changeHeader :: Int -> B.ByteString -> B.ByteString -> B.ByteString
changeHeader offset value archive =
  let changed = replace 148 (B.replicate 8 32) (replace offset value archive)
      checksum = sum (map toInteger (B.unpack (B.take 512 changed)))
      digits = C.pack (showOct checksum "")
      checkField = B.replicate (7 - B.length digits) 48 <> digits <> B.singleton 0
  in replace 148 checkField changed
