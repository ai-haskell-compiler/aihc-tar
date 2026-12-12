-- | Parse one 512-byte header block, pax records and path rules. The reader
-- in "Codec.Archive.Tar.Decode" is built from these.
module Codec.Archive.Tar.Header where

import Codec.Archive.Tar.Types
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text.Encoding (decodeUtf8')
import Data.Word (Word8)

-- | What extended headers have said about the next member.
data Pending = Pending
  { pendingPath :: Maybe ByteString,
    pendingLink :: Maybe ByteString,
    pendingSize :: Maybe Integer,
    pendingPax :: Bool,
    pendingGnu :: Bool
  }

noPending :: Pending
noPending = Pending Nothing Nothing Nothing False False

hasPending :: Pending -> Bool
hasPending (Pending p l z x g) = isJust p || isJust l || isJust z || x || g

-- | Combine extended header values. A value may be set only once.
mergePending :: Pending -> Pending -> Maybe Pending
mergePending old new =
  Pending
    <$> pick (pendingPath old) (pendingPath new)
    <*> pick (pendingLink old) (pendingLink new)
    <*> pick (pendingSize old) (pendingSize new)
    <*> Just True
    <*> (if pendingGnu old then Nothing else Just False)
  where
    pick (Just _) (Just _) = Nothing
    pick a b = Just (maybe b Just a)

-- | The @path@, @linkpath@ and @size@ records of a pax extended header.
-- Records are read by their declared length, so a newline in a value does
-- not split a record. Keywords that change the mode or layout of a member
-- are refused.
paxRecords :: ByteString -> Either Error Pending
paxRecords = go Set.empty noPending
  where
    go seen found body
      | BS.null body = Right found
      | otherwise = do
          let (digits, afterDigits) = BS.span (\b -> b >= 48 && b <= 57) body
              len = BS.foldl' (\n b -> n * 10 + fromIntegral b - 48) (0 :: Int) digits
          require
            ( not (BS.null digits)
                && BS.length digits < 9
                && BS.take 1 afterDigits == BS.singleton 32
                && len <= BS.length body
                && len > BS.length digits + 1
                && BS.index body (len - 1) == 10
            )
            InvalidExtendedHeader
          let record = BS.take (len - BS.length digits - 2) (BS.drop 1 afterDigits)
              (key, value) = BS.break (== 61) record
          require (not (BS.null value)) InvalidExtendedHeader
          require (acceptedKey key && not (Set.member key seen)) InvalidExtendedHeader
          require (key /= path || BS.notElem 10 value) InvalidExtendedHeader
          let value' = BS.drop 1 value
          found' <- case () of
            _
              | key == C.pack "comment" ->
                  require (isUtf8 value') InvalidExtendedHeader >> Right found
              | key == path -> Right found {pendingPath = Just value'}
              | key == C.pack "linkpath" -> Right found {pendingLink = Just value'}
              | key == C.pack "size" -> do
                  require
                    (not (BS.null value') && (BS.head value' /= 48 || BS.length value' == 1) && BS.length value' < 19 && BS.all (\b -> b >= 48 && b <= 57) value')
                    InvalidExtendedHeader
                  Right found {pendingSize = Just (read (C.unpack value'))}
              | otherwise -> Right found
          go (Set.insert key seen) found' (BS.drop len body)
    path = C.pack "path"
    -- Keys that change the mode or layout of a member are refused.
    acceptedKey key =
      BS.notElem 0 key
        && key `notElem` map C.pack ["mode", "SCHILY.realsize"]
        && not (any (`BS.isPrefixOf` key) (map C.pack ["GNU.sparse.", "SCHILY.acl", "SCHILY.ace"]))

-- | A pax global header is accepted only when every record is a @comment@,
-- since other keywords would change how later members are read.
globalCommentsOnly :: ByteString -> Bool
globalCommentsOnly body
  | BS.null body = True
  | otherwise =
      let (digits, afterDigits) = BS.span (\b -> b >= 48 && b <= 57) body
          len = BS.foldl' (\n b -> n * 10 + fromIntegral b - 48) (0 :: Int) digits
       in not (BS.null digits)
            && BS.length digits < 9
            && BS.take 1 afterDigits == BS.singleton 32
            && len <= BS.length body
            && len > BS.length digits + 1
            && BS.index body (len - 1) == 10
            && BS.isPrefixOf (BS.pack [99, 111, 109, 109, 101, 110, 116, 61]) (BS.drop 1 afterDigits)
            && isUtf8 (BS.drop (BS.length digits + 9) (BS.take (len - 1) body))
            && globalCommentsOnly (BS.drop len body)

data Meta = GlobalMeta | PaxMeta | LongNameMeta | LongLinkMeta
  deriving (Eq)

data Header
  = DirectoryHeader [ByteString]
  | FileHeader [ByteString] Bool Int Int
  | -- | A link with its target.
    LinkHeader [ByteString] Bool Content
  | -- | A pax or GNU header that carries data about the next member.
    MetaHeader Meta Int Int

parseHeader :: Pending -> ByteString -> Either Error Header
parseHeader pending block = do
  stored <- parseOctal Checksum (slice 148 8 block)
  require (stored == headerChecksum block) BadChecksum
  let gnu = slice 257 8 block == gnuMagic
  require (gnu || slice 257 6 block == ustarMagic) UnrecognizedFormat
  require (gnu || slice 263 2 block `elem` [ustarVersion, BS.pack [0, 0]]) UnsupportedVersion
  require (gnu || slice 500 12 block == BS.replicate 12 0) NonZeroHeaderPadding
  require (not gnu || BS.all (== 0) (slice 345 155 block)) NonZeroHeaderPadding
  let flag = BS.index block 156
  contentKind <- case flag of
    0 -> Right FileKind
    48 -> Right FileKind -- '0'
    55 -> Right FileKind -- '7', a contiguous file
    53 -> Right DirectoryKind -- '5'
    103 -> Right (MetaKind GlobalMeta) -- 'g'
    120 -> Right (MetaKind PaxMeta) -- 'x'
    76 -> Right (MetaKind LongNameMeta) -- 'L'
    75 -> Right (MetaKind LongLinkMeta) -- 'K'
    49 -> Right HardlinkKind -- '1'
    50 -> Right SymlinkKind -- '2'
    other -> Left (UnsupportedTypeFlag other)
  case contentKind of
    MetaKind meta -> do
      require
        (meta == GlobalMeta || dotDot `notElem` BS.split slash (BS.takeWhile (/= 0) (slice 0 100 block)))
        InvalidExtendedHeader
      parseMeta meta block
    _ -> parseMember pending gnu block contentKind

parseMeta :: Meta -> ByteString -> Either Error Header
parseMeta meta block = do
  size <- parseOctal Size (slice 124 12 block)
  contentLen <- fitInt Size size
  padded <- fitInt Size (((size + 511) `div` 512) * 512)
  Right (MetaHeader meta contentLen (padded - contentLen))

parseMember :: Pending -> Bool -> ByteString -> ContentKind -> Either Error Header
parseMember pend gnu block contentKind = do
  mode <- parseOctal Mode (slice 100 8 block)
  parseId UserId (slice 108 8 block)
  parseId GroupId (slice 116 8 block)
  size <- parseOctal Size (slice 124 12 block)
  _mtime <- parseOctal ModificationTime (slice 136 12 block)
  _major <- parseOctal DeviceMajor (slice 329 8 block)
  _minor <- parseOctal DeviceMinor (slice 337 8 block)
  name <- parseName Name (slice 0 100 block)
  prefix <- if gnu then Right BS.empty else parseName Prefix (slice 345 155 block)
  let linkKind = contentKind == SymlinkKind || contentKind == HardlinkKind
      pathKind = if linkKind then FileKind else contentKind
  components <- case pendingPath pend of
    Nothing -> entryPath pathKind prefix name
    Just path -> do
      require (isUtf8 path) InvalidExtendedHeader
      pathComponents' True pathKind path
  stored <- parseName LinkName (slice 157 100 block)
  require (maybe True (== size) (pendingSize pend)) InvalidExtendedHeader
  require (linkKind || (BS.null stored && not (isJust (pendingLink pend)))) InvalidLinkTarget
  let effective = maybe size id (pendingSize pend)
  case contentKind of
    DirectoryKind
      | effective /= 0 -> Left NonZeroDirectorySize
      | otherwise -> Right (DirectoryHeader components)
    MetaKind _ -> Left EmptyPath
    FileKind -> do
      contentLen <- fitInt Size effective
      padded <- fitInt Size (((effective + 511) `div` 512) * 512)
      Right
        ( FileHeader
            components
            (mode .&. 0o100 /= 0)
            contentLen
            (padded - contentLen)
        )
    _ -> do
      require (effective == 0) NonZeroLinkSize
      let target = maybe stored id (pendingLink pend)
      require (not (BS.null target) && BS.notElem 0 target && isUtf8 target) InvalidLinkTarget
      if contentKind == SymlinkKind
        then do
          require (symlinkStaysInside components target) InvalidLinkTarget
          Right (LinkHeader components False (Symlink target))
        else do
          targetPath <- pathComponents' True FileKind target
          Right (LinkHeader components (mode .&. 0o100 /= 0) (Hardlink targetPath))

isUtf8 :: ByteString -> Bool
isUtf8 = either (const False) (const True) . decodeUtf8'

-- | A symlink target must be relative and, read lexically, must not climb
-- above the destination.
symlinkStaysInside :: [ByteString] -> ByteString -> Bool
symlinkStaysInside components target =
  BS.head target /= slash && go (length components - 1) (BS.split slash target)
  where
    go _ [] = True
    go depth (part : rest)
      | part == dotDot = depth > 0 && go (depth - 1) rest
      | BS.null part || part == dot = go depth rest
      | otherwise = go (depth + 1) rest

data ContentKind = FileKind | DirectoryKind | SymlinkKind | HardlinkKind | MetaKind Meta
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
pathComponents = pathComponents' False

-- | The flag allows UTF-8 beyond ASCII, for paths from extended headers.
pathComponents' :: Bool -> ContentKind -> ByteString -> Either Error [ByteString]
pathComponents' utf8 kind path
  | BS.null path = Left EmptyPath
  | BS.head path == slash = Left AbsolutePath
  | kind == FileKind && BS.last path == slash = Left TrailingSlashOnFile
  | otherwise = do
      let stripped = case kind of
            DirectoryKind -> stripTrailingSlashes path
            _ -> path
      mapM (classify utf8) (BS.split slash stripped)

classify :: Bool -> ByteString -> Either Error ByteString
classify utf8 part
  | BS.null part = Left EmptyPathComponent
  | not utf8 && BS.any (>= 128) part = Left NonAsciiPath
  | part == dot = Left DotPathComponent
  | part == dotDot = Left ParentPathComponent
  | BS.elem 0 part = Left NulInPath
  | BS.elem backslash part = Left BackslashInPath
  | BS.elem colon part = Left ColonInPath
  | otherwise = Right part

stripTrailingSlashes :: ByteString -> ByteString
stripTrailingSlashes bs
  | not (BS.null bs) && BS.last bs == slash = stripTrailingSlashes (BS.init bs)
  | otherwise = bs

-- | Optional leading spaces, as old tars write, then octal digits followed by
-- a terminator of only NUL and space.
-- An empty digit run, or a field of digits with no terminator, is invalid.
parseOctal :: NumericField -> ByteString -> Either Error Integer
parseOctal field bs0 =
  let bs = BS.dropWhile (== space) bs0
      (digits, rest) = BS.span isOctalDigit bs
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

-- | The owner ids are not part of the result, so an all-NUL field and a
-- base-256 field (high bit set, as GNU tar writes for large ids) are accepted.
parseId :: NumericField -> ByteString -> Either Error ()
parseId field bs
  | BS.all (== 0) bs = Right ()
  | BS.head bs == 0x80 = Right ()
  | otherwise = () <$ parseOctal field bs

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

-- | Old GNU magic and version. The bytes after the name are not a ustar prefix.
gnuMagic :: ByteString
gnuMagic = BS.pack [0x75, 0x73, 0x74, 0x61, 0x72, 0x20, 0x20, 0x00]

ustarVersion :: ByteString
ustarVersion = BS.pack [0x30, 0x30]
