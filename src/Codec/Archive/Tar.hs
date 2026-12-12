-- | Read a strict subset of ustar archives.
--
-- Reading is pure. 'supply' adds bytes and 'advance' takes one step: wait,
-- yield one entry, or reject. 'readArchive' drives that machine over a lazy
-- bytestring. 'readEntries' reads one complete archive. Writing entries
-- onto a filesystem is left to the caller.
module Codec.Archive.Tar
  ( Error (..),
    NumericField (..),
    NameField (..),
    Entry (..),
    Content (..),
    State,
    Step (..),
    start,
    supply,
    advance,
    finish,
    Archive (..),
    readArchive,
    readEntries,
  )
where

import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, byteString, toLazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Set (Set)
import Data.Set qualified as Set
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

-- | Why reading an archive stopped.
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
--
-- A regular file is yielded once its body bytes have all arrived, as one
-- strict 'ByteString'.
data Content
  = Regular
      { regularExecutable :: Bool,
        regularBytes :: ByteString
      }
  | Directory
  deriving (Eq, Show)

-- | Reader state. Begin with 'start', add bytes with 'supply', and pull
-- with 'advance'.
data State = State
  { mode :: Mode,
    input :: ByteString,
    file :: File,
    dirPaths :: Set ByteString,
    filePaths :: Set ByteString
  }

-- | What the machine is doing.
--
-- 'Header' and 'EndBlock' each want 512 bytes. 'Content' saves a file body
-- and 'Padding' discards the block padding after it. 'Done' is the end
-- marker.
data Mode
  = Header
  | Content
  | Padding
  | EndBlock
  | Done

-- | The file whose body is still arriving. Ignored in every other mode.
data File = File
  { filePath :: ByteString,
    fileExecutable :: Bool,
    fileBody :: Builder,
    fileLeft :: Int,
    filePad :: Int
  }

-- | One step of the machine.
data Step
  = -- | More input is required.
    Wait State
  | -- | One finished entry. 'advance' again to continue.
    Yield Entry State
  | -- | The archive is rejected and the machine has stopped.
    Reject Error

-- | Waiting for the first header.
start :: State
start = State Header BS.empty blank Set.empty Set.empty

blank :: File
blank = File BS.empty False mempty 0 0

-- | Append a chunk to the unconsumed input.
supply :: State -> ByteString -> State
supply st chunk = st {input = input st <> chunk}

-- | Take one step. A step yields at most one entry.
advance :: State -> Step
advance st = case mode st of
  Header -> header st
  Content -> content st
  Padding -> padding st
  EndBlock -> endBlock st
  Done -> done st

-- | End of input.
--
-- Call this only after 'advance' has returned 'Wait'. It succeeds once the
-- two zero blocks that end an archive have been seen.
finish :: State -> Either Error ()
finish State {mode = Header, input}
  | BS.null input = Left MissingEndMarker
  | otherwise = Left TruncatedHeader
finish State {mode = Content} = Left TruncatedBody
finish State {mode = Padding} = Left TruncatedBody
finish State {mode = EndBlock} = Left LoneZeroBlock
finish State {mode = Done, input}
  | BS.null input = Right ()
  | otherwise = Left TrailingBytes

-- | A lazy reading of an archive.
--
-- Forcing the next constructor reads further. 'Failed' follows every entry
-- that was complete before the error.
data Archive
  = Next Entry Archive
  | End
  | Failed Error

-- | Read a lazy bytestring one chunk at a time.
readArchive :: LBS.ByteString -> Archive
readArchive = go start . LBS.toChunks
  where
    go st [] = case finish st of
      Left err -> Failed err
      Right () -> End
    go st (chunk : chunks) = drain (supply st chunk) chunks
    drain st chunks = case advance st of
      Wait st' -> go st' chunks
      Yield entry st' -> Next entry (drain st' chunks)
      Reject err -> Failed err

-- | Read one complete archive.
--
-- An error yields no entries.
readEntries :: ByteString -> Either Error [Entry]
readEntries bs = collect (readArchive (LBS.fromStrict bs)) []
  where
    collect (Next entry rest) acc = collect rest (entry : acc)
    collect End acc = Right (reverse acc)
    collect (Failed err) _ = Left err

-- | The archive must be POSIX ustar, end with two zero blocks and nothing
-- after them, and contain only regular files and directories. Each path
-- segment is relative ASCII without @.@, @..@, a backslash, or a colon. A
-- regular file's path is not a prefix of another member. Anything else is
-- an 'Error'.
header :: State -> Step
header st
  | BS.length (input st) < blockSize = Wait st
  | isZeroBlock (BS.take blockSize (input st)) =
      advance st {mode = EndBlock, input = BS.drop blockSize (input st)}
  | otherwise = case parseHeader (BS.take blockSize (input st)) of
      Left err -> Reject err
      Right parsed ->
        let rest = BS.drop blockSize (input st)
         in case parsed of
              DirectoryHeader components ->
                case observe (joined components) True st of
                  Left err -> Reject err
                  Right st' -> Yield (Entry components Directory) st' {input = rest}
              FileHeader components executable contentLen padLen ->
                openFile
                  st {input = rest}
                  (joined components)
                  executable
                  contentLen
                  padLen

content :: State -> Step
content st =
  let cur = file st
      (now, rest) = BS.splitAt (fileLeft cur) (input st)
      left = fileLeft cur - BS.length now
      cur' =
        cur
          { fileBody = fileBody cur <> byteString now,
            fileLeft = left
          }
      st' = st {input = rest, file = cur'}
   in if left > 0
        then Wait st'
        else if filePad cur' > 0
          then advance st' {mode = Padding}
          else yieldFile st'

padding :: State -> Step
padding st =
  let cur = file st
      have = BS.length (input st)
   in if have < filePad cur
        then
          Wait
            st
              { input = BS.empty,
                file = cur {filePad = filePad cur - have}
              }
        else
          yieldFile
            st
              { input = BS.drop (filePad cur) (input st),
                file = cur {filePad = 0}
              }

endBlock :: State -> Step
endBlock st
  | BS.length (input st) < blockSize = Wait st
  | isZeroBlock (BS.take blockSize (input st)) =
      let rest = BS.drop blockSize (input st)
       in if BS.null rest
            then Wait st {mode = Done, input = rest}
            else Reject TrailingBytes
  | otherwise = Reject MemberAfterZeroBlock

done :: State -> Step
done st
  | BS.null (input st) = Wait st
  | otherwise = Reject TrailingBytes

openFile :: State -> ByteString -> Bool -> Int -> Int -> Step
openFile st path executable contentLen padLen =
  let st' =
        st
          { file =
              File
                { filePath = path,
                  fileExecutable = executable,
                  fileBody = mempty,
                  fileLeft = contentLen,
                  filePad = padLen
                }
          }
   in if contentLen > 0
        then advance st' {mode = Content}
        else if padLen > 0
          then advance st' {mode = Padding}
          else yieldFile st'

yieldFile :: State -> Step
yieldFile st =
  case observe (filePath (file st)) False st of
    Left err -> Reject err
    Right st' ->
      Yield (entryFrom (file st)) st' {mode = Header, file = blank}

entryFrom :: File -> Entry
entryFrom cur =
  Entry
    { entryComponents = BS.split slash (filePath cur),
      entryContent =
        Regular
          { regularExecutable = fileExecutable cur,
            regularBytes = LBS.toStrict (toLazyByteString (fileBody cur))
          }
    }

data Header
  = DirectoryHeader [ByteString]
  | FileHeader [ByteString] Bool Int Int

parseHeader :: ByteString -> Either Error Header
parseHeader block = do
  stored <- parseOctal Checksum (slice 148 8 block)
  require (stored == headerChecksum block) BadChecksum
  require (slice 257 6 block == ustarMagic) UnrecognizedFormat
  require (slice 263 2 block == ustarVersion) UnsupportedVersion
  require (slice 500 12 block == BS.replicate 12 0) NonZeroHeaderPadding
  let flag = BS.index block 156
  contentKind <- case flag of
    0 -> Right FileKind
    48 -> Right FileKind -- '0'
    53 -> Right DirectoryKind -- '5'
    other -> Left (UnsupportedTypeFlag other)
  mode <- parseOctal Mode (slice 100 8 block)
  _uid <- parseOctal UserId (slice 108 8 block)
  _gid <- parseOctal GroupId (slice 116 8 block)
  size <- parseOctal Size (slice 124 12 block)
  _mtime <- parseOctal ModificationTime (slice 136 12 block)
  _major <- parseOctal DeviceMajor (slice 329 8 block)
  _minor <- parseOctal DeviceMinor (slice 337 8 block)
  name <- parseName Name (slice 0 100 block)
  prefix <- parseName Prefix (slice 345 155 block)
  components <- entryPath contentKind prefix name
  case contentKind of
    DirectoryKind
      | size /= 0 -> Left NonZeroDirectorySize
      | otherwise -> Right (DirectoryHeader components)
    FileKind -> do
      contentLen <- fitInt Size size
      padded <- fitInt Size (((size + 511) `div` 512) * 512)
      Right
        ( FileHeader
            components
            (mode .&. 0o100 /= 0)
            contentLen
            (padded - contentLen)
        )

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
headerChecksum block =
  sumBytes (BS.take 148 block)
    + 8 * fromIntegral space
    + sumBytes (BS.drop 156 block)

sumBytes :: ByteString -> Integer
sumBytes = BS.foldl' (\n w -> n + fromIntegral w) 0

parseName :: NameField -> ByteString -> Either Error ByteString
parseName field bs =
  case BS.elemIndex 0 bs of
    Nothing -> Right bs
    Just i ->
      let after = BS.drop (i + 1) bs
       in if BS.all (== 0) after
            then Right (BS.take i bs)
            else Left (JunkAfterNul field)

joined :: [ByteString] -> ByteString
joined = BS.intercalate (BS.singleton slash)

-- | Remember a path. A repeated directory is allowed. A file may not repeat
-- a path or be a prefix of one, and nothing may be created under a file.
observe :: ByteString -> Bool -> State -> Either Error State
observe path directory st
  | Set.member path (filePaths st) = Left DuplicatePath
  | Set.member path (dirPaths st) && not directory = Left DuplicatePath
  | extendsFile path (filePaths st) = Left FilePathPrefix
  | directory = Right st {dirPaths = Set.insert path (dirPaths st)}
  | covers path st = Left FilePathPrefix
  | otherwise = Right st {filePaths = Set.insert path (filePaths st)}

extendsFile :: ByteString -> Set ByteString -> Bool
extendsFile path =
  Set.foldr (\other found -> childOf other path || found) False

covers :: ByteString -> State -> Bool
covers path st = hit (filePaths st) || hit (dirPaths st)
  where
    hit = Set.foldr (\other found -> childOf path other || found) False

childOf :: ByteString -> ByteString -> Bool
childOf parent path = BS.isPrefixOf (parent <> BS.singleton slash) path

require :: Bool -> Error -> Either Error ()
require True _ = Right ()
require False err = Left err

isOctalDigit :: Word8 -> Bool
isOctalDigit w = w >= 48 && w <= 55

isZeroBlock :: ByteString -> Bool
isZeroBlock = BS.all (== 0)

slice :: Int -> Int -> ByteString -> ByteString
slice from len = BS.take len . BS.drop from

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
