-- | Read a strict subset of ustar archives.
--
-- Reading is pure. 'feed' and 'finish' are the state machine: pass chunks
-- in, get entries out, and signal the end of input. 'readArchive' drives
-- that machine over a lazy bytestring. 'readEntries' reads one complete
-- archive. Writing entries onto a filesystem is left to the caller.
module Codec.Archive.Tar
  ( Error (..),
    NumericField (..),
    NameField (..),
    Entry (..),
    Content (..),
    State,
    start,
    feed,
    finish,
    Archive (..),
    readArchive,
    readEntries,
  )
where

import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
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

-- | Reader state. Begin with 'start'.
data State = State
  { phase :: Phase,
    buffer :: ByteString,
    seen :: [Seen]
  }

-- | What the machine is waiting for.
--
-- 'AwaitHeader' collects the next 512-byte block. A zero block moves to
-- 'AwaitEnd'; another zero block moves to 'Complete'. A file header moves
-- through 'NeedContent' and then 'NeedPad' before the entry is yielded.
data Phase
  = AwaitHeader
  | NeedContent !FileMeta [ByteString] !Int !Int
  | NeedPad !FileMeta [ByteString] !Int
  | AwaitEnd
  | Complete

data FileMeta = FileMeta
  { fileComponents :: [ByteString],
    fileExecutable :: Bool
  }

data Seen = Seen [ByteString] Bool

data Progress
  = NeedMore State
  | Yield Entry State
  | Continue State

-- | The initial state. It is waiting for a header.
start :: State
start = State AwaitHeader BS.empty []

-- | Feed the next chunk.
--
-- Completed entries come out in archive order. When this chunk fails, the
-- entries completed earlier in the chunk are returned with the error, and
-- the machine stops. An empty chunk is not the end of input. Call 'finish'
-- for that.
feed :: State -> ByteString -> ([Entry], Either Error State)
feed st chunk = consume st {buffer = buffer st <> chunk} []
  where
    consume cur acc = case step cur of
      Left err -> (reverse acc, Left err)
      Right (NeedMore cur') -> (reverse acc, Right cur')
      Right (Yield entry cur') -> consume cur' (entry : acc)
      Right (Continue cur') -> consume cur' acc

-- | End of input.
--
-- Succeeds only after the two zero blocks that end an archive, with nothing
-- left over and nothing still owed to a member.
finish :: State -> Either Error ()
finish State {phase = AwaitHeader, buffer}
  | BS.null buffer = Left MissingEndMarker
  | otherwise = Left TruncatedHeader
finish State {phase = NeedContent {}} = Left TruncatedBody
finish State {phase = NeedPad {}} = Left TruncatedBody
finish State {phase = AwaitEnd} = Left LoneZeroBlock
finish State {phase = Complete, buffer}
  | BS.null buffer = Right ()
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
    go st (chunk : chunks) = case feed st chunk of
      (entries, Right st') -> emit entries (go st' chunks)
      (entries, Left err) -> emit entries (Failed err)
    emit [] rest = rest
    emit (entry : entries) rest = Next entry (emit entries rest)

-- | Read one complete archive.
--
-- This feeds the bytes as a single chunk and then finishes. An error
-- yields no entries.
readEntries :: ByteString -> Either Error [Entry]
readEntries bs = case feed start bs of
  (entries, Right st) -> case finish st of
    Right () -> Right entries
    Left err -> Left err
  (_, Left err) -> Left err

-- | The archive must be POSIX ustar, end with two zero blocks and nothing
-- after them, and contain only regular files and directories. Each path
-- segment is relative ASCII without @.@, @..@, a backslash, or a colon. A
-- regular file's path is not a prefix of another member. Anything else is
-- an 'Error'.
step :: State -> Either Error Progress
step st@State {phase = AwaitHeader, buffer = buf}
  | BS.length buf < blockSize = Right (NeedMore st)
  | isZeroBlock (BS.take blockSize buf) =
      Right (Continue st {phase = AwaitEnd, buffer = BS.drop blockSize buf})
  | otherwise = do
      parsed <- parseHeader (BS.take blockSize buf)
      let rest = BS.drop blockSize buf
      case parsed of
        DirectoryHeader entry -> accept st entry rest
        FileHeader meta contentLen padLen ->
          takeContent st meta [] contentLen padLen rest
step st@State {phase = NeedContent meta chunks still pad, buffer = buf} =
  takeContent st meta chunks still pad buf
step st@State {phase = NeedPad meta chunks pad, buffer = buf} =
  takePad st meta chunks pad buf
step st@State {phase = AwaitEnd, buffer = buf}
  | BS.length buf < blockSize = Right (NeedMore st)
  | isZeroBlock (BS.take blockSize buf) =
      let rest = BS.drop blockSize buf
       in if BS.null rest
            then Right (Continue st {phase = Complete, buffer = rest})
            else Left TrailingBytes
  | otherwise = Left MemberAfterZeroBlock
step st@State {phase = Complete, buffer = buf}
  | BS.null buf = Right (NeedMore st)
  | otherwise = Left TrailingBytes

takeContent ::
  State ->
  FileMeta ->
  [ByteString] ->
  Int ->
  Int ->
  ByteString ->
  Either Error Progress
takeContent st meta chunks still pad buf
  | still == 0 = takePad st meta chunks pad buf
  | otherwise =
      let (now, rest) = BS.splitAt still buf
          still' = still - BS.length now
          chunks' = consChunk now chunks
       in if still' > 0
            then
              Right
                ( NeedMore
                    st
                      { phase = NeedContent meta chunks' still' pad,
                        buffer = rest
                      }
                )
            else takePad st meta chunks' pad rest

takePad ::
  State ->
  FileMeta ->
  [ByteString] ->
  Int ->
  ByteString ->
  Either Error Progress
takePad st meta chunks pad buf
  | pad == 0 = emitFile st meta chunks buf
  | BS.length buf < pad =
      Right
        ( NeedMore
            st
              { phase = NeedPad meta chunks (pad - BS.length buf),
                buffer = BS.empty
              }
        )
  | otherwise = emitFile st meta chunks (BS.drop pad buf)

emitFile :: State -> FileMeta -> [ByteString] -> ByteString -> Either Error Progress
emitFile st meta chunks buf =
  let entry =
        Entry
          { entryComponents = fileComponents meta,
            entryContent =
              Regular
                { regularExecutable = fileExecutable meta,
                  regularBytes = BS.concat (reverse chunks)
                }
          }
   in accept st entry buf

accept :: State -> Entry -> ByteString -> Either Error Progress
accept st entry buf = do
  seen' <- notice (seen st) entry
  Right (Yield entry st {phase = AwaitHeader, buffer = buf, seen = seen'})

data Header
  = DirectoryHeader Entry
  | FileHeader FileMeta Int Int

parseHeader :: ByteString -> Either Error Header
parseHeader header = do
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
      | otherwise -> Right (DirectoryHeader (Entry components Directory))
    FileKind -> do
      contentLen <- fitInt Size size
      padded <- fitInt Size (((size + 511) `div` 512) * 512)
      Right
        ( FileHeader
            ( FileMeta
                { fileComponents = components,
                  fileExecutable = mode .&. 0o100 /= 0
                }
            )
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

notice :: [Seen] -> Entry -> Either Error [Seen]
notice seen entry = do
  let item = Seen (entryComponents entry) (isFile entry)
  mapM_ (clash item) seen
  Right (item : seen)

clash :: Seen -> Seen -> Either Error ()
clash (Seen compsA fileA) (Seen compsB fileB)
  | compsA == compsB =
      if not fileA && not fileB then Right () else Left DuplicatePath
  | fileA && strictPrefix compsA compsB = Left FilePathPrefix
  | fileB && strictPrefix compsB compsA = Left FilePathPrefix
  | otherwise = Right ()

isFile :: Entry -> Bool
isFile entry = case entryContent entry of
  Regular {} -> True
  Directory -> False

strictPrefix :: [ByteString] -> [ByteString] -> Bool
strictPrefix xs ys = length xs < length ys && xs == take (length xs) ys

require :: Bool -> Error -> Either Error ()
require True _ = Right ()
require False err = Left err

consChunk :: ByteString -> [ByteString] -> [ByteString]
consChunk now chunks
  | BS.null now = chunks
  | otherwise = now : chunks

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
