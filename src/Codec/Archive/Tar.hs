-- | Read a strict subset of ustar archives.
--
-- Reading is pure: the archive is a 'ByteString' and the result is the
-- list of entries. Writing those entries onto a filesystem is left to the
-- caller.
module Codec.Archive.Tar
  ( Error (..),
    NumericField (..),
    NameField (..),
    Entry (..),
    Content (..),
    readEntries,
  )
where

import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)

-- | A header field stored as an octal number.
data NumericField
  = Mode
  | UserId
  | GroupId
  | Size
  | ModificationTime
  | Checksum
  | DeviceMajor
  | DeviceMinor
  deriving (Eq, Show)

-- | A header field that holds a NUL-terminated path.
data NameField
  = Name
  | Prefix
  deriving (Eq, Show)

-- | Why 'readEntries' rejected an archive.
data Error
  = -- | Fewer than 512 bytes were left where a header was required.
    TruncatedHeader
  | -- | The declared body, including its block padding, does not fit.
    TruncatedBody
  | -- | The archive ended without the two zero blocks that end an archive.
    MissingEndMarker
  | -- | The end marker was a single zero block.
    LoneZeroBlock
  | -- | A header followed a single zero block.
    MemberAfterZeroBlock
  | -- | Bytes followed the two zero blocks that end an archive.
    TrailingBytes
  | -- | The header checksum does not match the unsigned sum of its bytes.
    BadChecksum
  | -- | A numeric field was not octal digits followed by NUL or space.
    InvalidOctal NumericField
  | -- | A numeric field does not fit in memory.
    FieldTooLarge NumericField
  | -- | The type flag is not a regular file or a directory.
    UnsupportedTypeFlag Word8
  | -- | The magic is not the POSIX @ustar\\0@ magic.
    UnrecognizedFormat
  | -- | The ustar version is not @00@.
    UnsupportedVersion
  | -- | The twelve header bytes after the prefix are not NUL.
    NonZeroHeaderPadding
  | -- | Bytes other than NUL followed the NUL that ends a name.
    JunkAfterNul NameField
  | -- | The path has no components.
    EmptyPath
  | -- | The path is absolute.
    AbsolutePath
  | -- | A path component is empty, as in @a//b@.
    EmptyPathComponent
  | -- | A path component is @.@.
    DotPathComponent
  | -- | A path component is @..@.
    ParentPathComponent
  | -- | A path byte is outside ASCII.
    NonAsciiPath
  | -- | A path contains a backslash.
    BackslashInPath
  | -- | A path contains a colon, as in a drive letter.
    ColonInPath
  | -- | A regular file's name ends in @/@.
    TrailingSlashOnFile
  | -- | A directory header declares a non-zero size.
    NonZeroDirectorySize
  | -- | The same path is used by two members that are not both directories.
    DuplicatePath
  | -- | A regular file's path is a prefix of another member's path.
    FilePathPrefix
  deriving (Eq, Show)

-- | One member, in archive order.
--
-- 'entryComponents' are the bytes of each path segment. A segment contains
-- no slashes.
data Entry = Entry
  { entryComponents :: [ByteString],
    entryContent :: Content
  }
  deriving (Eq, Show)

-- | The payload of an entry. Modes other than the owner-execute bit of a
-- regular file are not part of the result.
data Content
  = Regular
      { regularExecutable :: Bool,
        regularBytes :: ByteString
      }
  | Directory
  deriving (Eq, Show)

-- | Read every member of an archive.
--
-- The archive must be POSIX ustar, end with two zero blocks and nothing
-- after them, and contain only regular files and directories. Each path
-- segment is relative ASCII without @.@, @..@, a backslash, or a colon. A
-- regular file's path is not a prefix of another member. Anything else is
-- an 'Error'.
readEntries :: ByteString -> Either Error [Entry]
readEntries bs = go [] bs >>= validateEntries
  where
    go acc rest
      | BS.length rest < blockSize =
          if BS.null rest then Left MissingEndMarker else Left TruncatedHeader
      | isZeroBlock (BS.take blockSize rest) = finish acc (BS.drop blockSize rest)
      | otherwise = do
          (entry, after) <- readMember rest
          go (entry : acc) after
    finish acc rest
      | BS.length rest < blockSize = Left LoneZeroBlock
      | isZeroBlock (BS.take blockSize rest) =
          if BS.null (BS.drop blockSize rest)
            then Right (reverse acc)
            else Left TrailingBytes
      | otherwise = Left MemberAfterZeroBlock

readMember :: ByteString -> Either Error (Entry, ByteString)
readMember bs = do
  let header = BS.take blockSize bs
      afterHeader = BS.drop blockSize bs
  stored <- parseOctal Checksum (slice 148 8 header)
  require (stored == headerChecksum header) BadChecksum
  require (slice 257 6 header == ustarMagic) UnrecognizedFormat
  require (slice 263 2 header == ustarVersion) UnsupportedVersion
  require (slice 500 12 header == BS.replicate 12 0) NonZeroHeaderPadding
  let flag = BS.index header 156
  contentKind <- case flag of
    0 -> Right FileKind
    48 -> Right FileKind -- '0'
    53 -> Right DirectoryKind -- '5'
    other -> Left (UnsupportedTypeFlag other)
  mode <- parseOctal Mode (slice 100 8 header)
  _uid <- parseOctal UserId (slice 108 8 header)
  _gid <- parseOctal GroupId (slice 116 8 header)
  size <- parseOctal Size (slice 124 12 header)
  _mtime <- parseOctal ModificationTime (slice 136 12 header)
  _major <- parseOctal DeviceMajor (slice 329 8 header)
  _minor <- parseOctal DeviceMinor (slice 337 8 header)
  name <- parseName Name (slice 0 100 header)
  prefix <- parseName Prefix (slice 345 155 header)
  components <- entryPath contentKind prefix name
  case contentKind of
    DirectoryKind
      | size /= 0 -> Left NonZeroDirectorySize
      | otherwise -> Right (Entry components Directory, afterHeader)
    FileKind -> do
      (body, afterBody) <- readFileBody size afterHeader
      let entry =
            Entry
              { entryComponents = components,
                entryContent =
                  Regular
                    { regularExecutable = mode .&. 0o100 /= 0,
                      regularBytes = body
                    }
              }
      Right (entry, afterBody)

data ContentKind = FileKind | DirectoryKind
  deriving (Eq)

-- | An empty name with a prefix is that prefix followed by a slash.
-- On a regular file the trailing slash is an error.
entryPath :: ContentKind -> ByteString -> ByteString -> Either Error [ByteString]
entryPath kind prefix name
  | not (BS.null name) && not (BS.null prefix) =
      pathComponents kind (prefix <> BS.singleton slash <> name)
  | not (BS.null prefix) =
      pathComponents kind (prefix <> BS.singleton slash)
  | otherwise = pathComponents kind name

pathComponents :: ContentKind -> ByteString -> Either Error [ByteString]
pathComponents kind path
  | BS.null path = Left EmptyPath
  | BS.head path == slash = Left AbsolutePath
  | kind == FileKind && BS.last path == slash = Left TrailingSlashOnFile
  | otherwise = do
      let stripped = case kind of
            DirectoryKind -> stripTrailingSlashes path
            FileKind -> path
      mapM classify (BS.split slash stripped)

classify :: ByteString -> Either Error ByteString
classify part
  | BS.null part = Left EmptyPathComponent
  | BS.any (>= 128) part = Left NonAsciiPath
  | part == dot = Left DotPathComponent
  | part == dotDot = Left ParentPathComponent
  | BS.elem backslash part = Left BackslashInPath
  | BS.elem colon part = Left ColonInPath
  | otherwise = Right part

stripTrailingSlashes :: ByteString -> ByteString
stripTrailingSlashes bs
  | not (BS.null bs) && BS.last bs == slash = stripTrailingSlashes (BS.init bs)
  | otherwise = bs

readFileBody :: Integer -> ByteString -> Either Error (ByteString, ByteString)
readFileBody size bs = do
  n <- fitInt Size size
  pad <- fitInt Size (((size + 511) `div` 512) * 512)
  if BS.length bs < pad
    then Left TruncatedBody
    else Right (BS.take n bs, BS.drop pad bs)

-- | Octal digits followed by a terminator of only NUL and space.
-- An empty digit run, or a field of digits with no terminator, is invalid.
parseOctal :: NumericField -> ByteString -> Either Error Integer
parseOctal field bs =
  let (digits, rest) = BS.span isOctalDigit bs
   in if BS.null digits
        || BS.null rest
        || not (BS.all (\w -> w == 0 || w == space) rest)
        then Left (InvalidOctal field)
        else do
          let value =
                BS.foldl'
                  (\n w -> n * 8 + fromIntegral (w - 48))
                  0
                  digits
          _ <- fitInt field value
          Right value

fitInt :: NumericField -> Integer -> Either Error Int
fitInt field n
  | n < 0 || n > fromIntegral (maxBound :: Int) = Left (FieldTooLarge field)
  | otherwise = Right (fromInteger n)

headerChecksum :: ByteString -> Integer
headerChecksum header =
  sumBytes (BS.take 148 header)
    + 8 * fromIntegral space
    + sumBytes (BS.drop 156 header)

sumBytes :: ByteString -> Integer
sumBytes = BS.foldl' (\n w -> n + fromIntegral w) 0

parseName :: NameField -> ByteString -> Either Error ByteString
parseName field bs =
  case BS.elemIndex 0 bs of
    Nothing -> Right bs
    Just i ->
      let padding = BS.drop (i + 1) bs
       in if BS.all (== 0) padding
            then Right (BS.take i bs)
            else Left (JunkAfterNul field)

validateEntries :: [Entry] -> Either Error [Entry]
validateEntries entries =
  mapM_ check (zip [0 :: Int ..] entries) >> Right entries
  where
    check (i, entry) = mapM_ (clash entry) (drop (i + 1) entries)
    clash a b
      | entryComponents a == entryComponents b =
          case (entryContent a, entryContent b) of
            (Directory, Directory) -> Right ()
            _ -> Left DuplicatePath
      | isFile a && strictPrefix (entryComponents a) (entryComponents b) =
          Left FilePathPrefix
      | isFile b && strictPrefix (entryComponents b) (entryComponents a) =
          Left FilePathPrefix
      | otherwise = Right ()
    isFile entry = case entryContent entry of
      Regular {} -> True
      Directory -> False
    strictPrefix xs ys = length xs < length ys && xs == take (length xs) ys

require :: Bool -> Error -> Either Error ()
require True _ = Right ()
require False err = Left err

isOctalDigit :: Word8 -> Bool
isOctalDigit w = w >= 48 && w <= 55

isZeroBlock :: ByteString -> Bool
isZeroBlock = BS.all (== 0)

slice :: Int -> Int -> ByteString -> ByteString
slice start len = BS.take len . BS.drop start

blockSize :: Int
blockSize = 512

slash :: Word8
slash = 47

backslash :: Word8
backslash = 92

colon :: Word8
colon = 58

dot :: ByteString
dot = BS.singleton 46

dotDot :: ByteString
dotDot = BS.pack [46, 46]

space :: Word8
space = 32

ustarMagic :: ByteString
ustarMagic = BS.pack [0x75, 0x73, 0x74, 0x61, 0x72, 0x00]

ustarVersion :: ByteString
ustarVersion = BS.pack [0x30, 0x30]
