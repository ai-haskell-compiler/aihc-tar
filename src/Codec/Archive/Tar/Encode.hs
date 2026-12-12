-- | Write the strict ustar subset that "Codec.Archive.Tar.Decode" reads.
--
-- Paths that fit the ustar @name@ and @prefix@ fields are written there.
-- Anything else (a longer path, non-ASCII bytes, a long link target) goes in
-- a pax extended header. Output is deterministic: owners, times and
-- directory modes are fixed, and only the owner-execute bit of a regular
-- file is kept.
--
-- The encoder checks what it needs to write a header. It does not check
-- the rules between members, such as duplicate paths. The reader enforces
-- those.
module Codec.Archive.Tar.Encode
  ( EncodeError (..),
    encodeEntries,
  )
where

import Codec.Archive.Tar.Types (Content (..), Entry (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text.Encoding (decodeUtf8')
import Data.Word (Word8)
import Numeric (showOct)

-- | Why an entry cannot be written.
data EncodeError
  = -- | The entry has no path segments.
    EmptyEntryPath
  | -- | A path segment is empty, @.@, @..@, or holds @/@, a backslash, a
    -- colon, a NUL, or bytes that are not UTF-8.
    InvalidSegment ByteString
  | -- | A link target is empty, holds a NUL, or is not UTF-8.
    InvalidTarget ByteString
  | -- | A hardlink names no earlier regular file.
    HardlinkTargetMissing [ByteString]
  | -- | A regular file has 8 GiB or more, which the size field cannot hold.
    FileTooLarge Int
  deriving (Eq, Show)

-- | Write entries in order, followed by the two zero blocks that end an
-- archive.
encodeEntries :: [Entry] -> Either EncodeError LBS.ByteString
encodeEntries = go Map.empty []
  where
    go _ acc [] = Right (LBS.fromChunks (reverse (endMarker : acc)))
    go regulars acc (entry : rest) = do
      chunks <- encodeEntry regulars entry
      let regulars' = case entryContent entry of
            Regular {regularExecutable = x} ->
              Map.insert (joinPath (entryComponents entry)) x regulars
            _ -> regulars
      go regulars' (reverse chunks ++ acc) rest

endMarker :: ByteString
endMarker = BS.replicate (2 * blockSize) 0

blockSize :: Int
blockSize = 512

encodeEntry :: Map ByteString Bool -> Entry -> Either EncodeError [ByteString]
encodeEntry regulars (Entry components content) = do
  require (not (null components)) EmptyEntryPath
  mapM_ checkSegment components
  let path = joinPath components
  case content of
    Directory ->
      Right (member (path <> C.singleton '/') 0o755 53 BS.empty 0 [])
    Regular {regularExecutable = x, regularBytes = bytes} -> do
      let size = BS.length bytes
      require (size < 8 ^ (11 :: Int)) (FileTooLarge size)
      Right (member path (fileMode x) 48 BS.empty size (padded bytes))
    Symlink target -> do
      checkTarget target
      Right (member path 0o777 50 target 0 [])
    Hardlink target -> do
      require (not (null target)) (HardlinkTargetMissing target)
      mapM_ checkSegment target
      let key = joinPath target
      x <- maybe (Left (HardlinkTargetMissing target)) Right (Map.lookup key regulars)
      Right (member path (fileMode x) 49 key 0 [])
  where
    fileMode x = if x then 0o755 else 0o644

-- | A member's header, preceded by an extended header when a path or link
-- target overflows its field, followed by its payload blocks.
member :: ByteString -> Int -> Word8 -> ByteString -> Int -> [ByteString] -> [ByteString]
member path mode typeflag target size payload =
  pax ++ [headerBlock shown prefix mode typeflag linkField size] ++ payload
  where
    (name, prefix, needsPax) = placePath path
    longTarget = BS.length target > 100
    linkField = if longTarget then BS.empty else target
    shown = if needsPax then BS.map ascii (BS.take 100 path) else name
    records =
      [(C.pack "path", path) | needsPax]
        ++ [(C.pack "linkpath", target) | longTarget]
    pax
      | null records = []
      | otherwise =
          let bytes = BS.concat (map record records)
           in headerBlock (C.pack "PaxHeader") BS.empty 0o644 120 BS.empty (BS.length bytes)
                : padded bytes
    ascii b = if b >= 128 then 95 else b

-- | The ustar name and prefix for a path, or a flag that it needs pax.
placePath :: ByteString -> (ByteString, ByteString, Bool)
placePath path
  | BS.any (>= 128) path = (BS.empty, BS.empty, True)
  | BS.length path <= 100 = (path, BS.empty, False)
  | otherwise = case splits of
      (i : _) -> (BS.drop (i + 1) path, BS.take i path, False)
      [] -> (BS.empty, BS.empty, True)
  where
    len = BS.length path
    splits = [i | i <- BS.elemIndices 47 path, len - i - 1 <= 100, i <= 155, i < len - 1]

-- | One pax record: its decimal length, a space, @key=value@ and a newline.
-- The length counts its own digits.
record :: (ByteString, ByteString) -> ByteString
record (key, value) =
  let rest = C.singleton ' ' <> key <> C.singleton '=' <> value <> C.singleton '\n'
      settle n =
        let n' = BS.length rest + length (show n)
         in if n' == n then n else settle n'
   in C.pack (show (settle (BS.length rest + 1))) <> rest

-- | Bytes followed by NULs up to the next block boundary.
padded :: ByteString -> [ByteString]
padded bytes
  | BS.null bytes = []
  | otherwise = [bytes <> BS.replicate ((blockSize - BS.length bytes `mod` blockSize) `mod` blockSize) 0]

headerBlock :: ByteString -> ByteString -> Int -> Word8 -> ByteString -> Int -> ByteString
headerBlock name prefix mode typeflag linkname size =
  BS.take 148 blank <> checksum <> BS.drop 156 blank
  where
    blank =
      BS.concat
        [ field 100 name,
          octal 8 mode,
          octal 8 0,
          octal 8 0,
          octal 12 size,
          octal 12 0,
          C.replicate 8 ' ',
          BS.singleton typeflag,
          field 100 linkname,
          C.pack "ustar\0",
          C.pack "00",
          BS.replicate 64 0,
          octal 8 0,
          octal 8 0,
          field 155 prefix,
          BS.replicate 12 0
        ]
    total = BS.foldl' (\n b -> n + fromIntegral b) (0 :: Int) blank
    checksum = C.pack (pad 6 (showOct total "")) <> BS.pack [0, 32]

field :: Int -> ByteString -> ByteString
field width bytes = bytes <> BS.replicate (width - BS.length bytes) 0

-- | Zero-padded octal digits and a NUL, @width@ bytes in all.
octal :: Int -> Int -> ByteString
octal width n = C.pack (pad (width - 1) (showOct n "")) <> BS.singleton 0

pad :: Int -> String -> String
pad width digits = replicate (width - length digits) '0' ++ digits

joinPath :: [ByteString] -> ByteString
joinPath = BS.intercalate (C.singleton '/')

checkSegment :: ByteString -> Either EncodeError ()
checkSegment segment =
  require
    ( not (BS.null segment)
        && segment /= C.pack "."
        && segment /= C.pack ".."
        && BS.all (`notElem` [0, 47, 58, 92]) segment
        && isUtf8 segment
    )
    (InvalidSegment segment)

checkTarget :: ByteString -> Either EncodeError ()
checkTarget target =
  require (not (BS.null target) && BS.notElem 0 target && isUtf8 target) (InvalidTarget target)

isUtf8 :: ByteString -> Bool
isUtf8 = either (const False) (const True) . decodeUtf8'

require :: Bool -> EncodeError -> Either EncodeError ()
require True _ = Right ()
require False err = Left err
