-- | A deliberately limited, in-memory POSIX ustar codec.
module Codec.Archive.Tar
  ( Entry(..)
  , readTar
  , writeTar
  ) where

import Control.Monad (unless, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (find)
import Numeric (showOct)

-- | Paths are relative, slash-separated bytes, with no trailing slash.
-- Modes contain only the low twelve permission and special bits.
data Entry
  = File B.ByteString Int B.ByteString
  | Directory B.ByteString Int
  deriving (Eq, Show)

-- | Read an entire archive. Unsupported or malformed input is rejected.
-- This does not extract files or validate interactions between entries.
readTar :: B.ByteString -> Either String [Entry]
readTar = go
  where
    go input
      | B.length input < 512 = Left "truncated archive"
      | B.all (== 0) header =
          if B.length input >= 1024 && B.length input `mod` 512 == 0
             && B.all (== 0) input
          then Right []
          else Left "invalid end of archive"
      | otherwise = do
          entry <- parseHeader header
          size <- number "size" (field 124 12 header)
          let padded = ((size + 511) `div` 512) * 512
              rest = B.drop 512 input
          when (padded > toInteger (B.length rest)) (Left "truncated entry")
          let content = B.take (fromInteger size) rest
              padding = B.take (fromInteger (padded - size)) (B.drop (fromInteger size) rest)
          unless (B.all (== 0) padding) (Left "nonzero entry padding")
          actual <- case entry of
            File path mode _ -> Right (File path mode content)
            Directory path mode ->
              if size == 0 then Right (Directory path mode)
              else Left "directory has data"
          (actual :) <$> go (B.drop (fromInteger padded) rest)
      where
        header = B.take 512 input

-- | Write a POSIX ustar archive, rejecting entries outside the supported subset.
writeTar :: [Entry] -> Either String B.ByteString
writeTar entries = do
  chunks <- mapM encodeEntry entries
  pure (B.concat chunks <> B.replicate 1024 0)

parseHeader :: B.ByteString -> Either String Entry
parseHeader h = do
  unless (field 257 6 h == C.pack "ustar\0" && field 263 2 h == C.pack "00")
    (Left "unsupported tar format")
  expected <- number "checksum" (field 148 8 h)
  let checksum = sum (map toInteger (B.unpack (B.take 148 h)))
               + 8 * 32 + sum (map toInteger (B.unpack (B.drop 156 h)))
  unless (expected == checksum) (Left "invalid checksum")
  name <- textField "name" (field 0 100 h)
  prefix <- textField "prefix" (field 345 155 h)
  link <- textField "link name" (field 157 100 h)
  unless (B.null link) (Left "link names are unsupported")
  mode <- number "mode" (field 100 8 h)
  when (mode > 4095) (Left "unsupported mode")
  let fullName = if B.null prefix then name else prefix <> C.pack "/" <> name
      kind = B.index h 156
      path = if kind == 53 && C.isSuffixOf (C.pack "/") fullName
             then B.init fullName else fullName
  validatePath path
  case kind of
    0  -> Right (File path (fromInteger mode) B.empty)
    48 -> Right (File path (fromInteger mode) B.empty)
    53 -> Right (Directory path (fromInteger mode))
    _  -> Left "unsupported entry type"

encodeEntry :: Entry -> Either String B.ByteString
encodeEntry entry = do
  let (path, mode, kind, content) = case entry of
        File p m bytes -> (p, m, 48, bytes)
        Directory p m -> (p, m, 53, B.empty)
  validatePath path
  when (mode < 0 || mode > 4095) (Left "unsupported mode")
  let storedPath = if kind == 53 then path <> C.pack "/" else path
  (name, prefix) <- splitPath storedPath
  modeField <- octal 8 (toInteger mode)
  sizeField <- octal 12 (toInteger (B.length content))
  zero8 <- octal 8 0
  zero12 <- octal 12 0
  let header = B.concat
        [ pad 100 name, modeField, zero8, zero8, sizeField, zero12
        , B.replicate 8 32, B.singleton kind, B.replicate 100 0
        , C.pack "ustar\0" , C.pack "00", B.replicate 32 0, B.replicate 32 0
        , zero8, zero8, pad 155 prefix, B.replicate 12 0
        ]
      checksum = sum (map toInteger (B.unpack header))
  check <- octal 8 checksum
  let finalHeader = B.take 148 header <> check <> B.drop 156 header
      padding = (512 - B.length content `mod` 512) `mod` 512
  pure (finalHeader <> content <> B.replicate padding 0)

field :: Int -> Int -> B.ByteString -> B.ByteString
field offset len = B.take len . B.drop offset

textField :: String -> B.ByteString -> Either String B.ByteString
textField label bytes =
  let (value, rest) = B.break (== 0) bytes
  in if B.all (== 0) rest then Right value else Left ("invalid " ++ label)

number :: String -> B.ByteString -> Either String Integer
number label bytes =
  let stripped = B.dropWhile (== 32) bytes
      (digits, suffix) = B.span (\c -> c >= 48 && c <= 55) stripped
  in if B.null digits || not (B.all (\c -> c == 0 || c == 32) suffix)
     then Left ("invalid " ++ label)
     else Right (B.foldl' (\n c -> n * 8 + toInteger (c - 48)) 0 digits)

octal :: Int -> Integer -> Either String B.ByteString
octal width n =
  let digits = C.pack (showOct n "")
  in if B.length digits >= width then Left "number too large for ustar"
     else Right (B.replicate (width - B.length digits - 1) 48 <> digits <> B.singleton 0)

pad :: Int -> B.ByteString -> B.ByteString
pad n s = s <> B.replicate (n - B.length s) 0

splitPath :: B.ByteString -> Either String (B.ByteString, B.ByteString)
splitPath path
  | B.length path <= 100 = Right (path, B.empty)
  | otherwise =
      case find suitable (reverse [i | i <- [1 .. B.length path - 1], B.index path i == 47]) of
        Just i -> Right (B.drop (i + 1) path, B.take i path)
        Nothing -> Left "path too long for ustar"
  where
    suitable i = i <= 155 && B.length path - i - 1 > 0 && B.length path - i - 1 <= 100

validatePath :: B.ByteString -> Either String ()
validatePath path =
  let parts = C.split '/' path
      badPart p = B.null p || p == C.pack "." || p == C.pack ".."
      badByte c = c == 0 || c == 92 || c == 58
  in if any badPart parts || B.any badByte path
     then Left "unsafe or noncanonical path"
     else Right ()
