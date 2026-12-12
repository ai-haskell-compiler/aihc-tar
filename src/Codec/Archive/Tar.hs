-- | Read a strict subset of ustar archives.
--
-- Reading is pure. 'supply' adds bytes and 'advance' takes one step: wait,
-- yield one entry, or reject. 'readArchive' drives that machine over a lazy
-- bytestring. 'readEntries' reads one complete archive. Writing entries
-- onto a filesystem is left to the caller.
module Codec.Archive.Tar
  ( Error (..),
    Limit (..),
    Limits (..),
    defaultLimits,
    NumericField (..),
    NameField (..),
    Entry (..),
    Content (..),
    State,
    Step (..),
    start,
    startWith,
    supply,
    advance,
    finish,
    Archive (..),
    readArchive,
    readEntries,
    readEntriesWith,
    readArchiveWith,
  )
where

import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, byteString, toLazyByteString)
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text.Encoding (decodeUtf8')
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
  | LinkName
  deriving (Eq, Show)

-- | Which resource limit an archive went over.
data Limit
  = EntryCount
  | MemberSize
  | TotalSize
  | HeaderBodySize
  deriving (Eq, Show)

-- | Bounds on what one archive may ask of the reader.
data Limits = Limits
  { -- | Members, including links and directories.
    maxEntries :: Int,
    -- | The declared body of one regular file, in bytes.
    maxMemberSize :: Int,
    -- | The declared bodies of all regular files together, in bytes.
    maxTotalSize :: Int,
    -- | The body of one pax or GNU extended header, in bytes.
    maxHeaderBodySize :: Int,
    -- | Skip the path checks, so paths may repeat and nest freely, as in an
    -- append-only log. Entries come out in archive order and are not safe to
    -- extract blindly.
    allowDuplicates :: Bool
  }
  deriving (Eq, Show)

-- | One million members, 4 GiB per file, 16 GiB in all, 1 MiB of extended
-- header.
defaultLimits :: Limits
defaultLimits =
  Limits
    { maxEntries = 1000000,
      maxMemberSize = 4 * 1024 ^ (3 :: Int),
      maxTotalSize = 16 * 1024 ^ (3 :: Int),
      maxHeaderBodySize = 1024 * 1024,
      allowDuplicates = False
    }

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
  | -- | A pax or GNU long-name record is malformed, or sets something
    -- other than a path.
    InvalidExtendedHeader
  | -- | A link has a non-zero size.
    NonZeroLinkSize
  | -- | A link target is empty, absolute, not UTF-8, escapes the
    -- destination, or a hardlink does not name an earlier regular file with
    -- the same mode.
    InvalidLinkTarget
  | -- | A resource limit was exceeded.
    LimitExceeded Limit
  | -- | The type flag is not a supported member type.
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
  | -- | A path contains a NUL byte.
    NulInPath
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
  | -- | A symbolic link and its target.
    Symlink ByteString
  | -- | A hard link to an earlier regular file, as path segments.
    Hardlink [ByteString]
  deriving (Eq, Show)

-- | Reader state. Begin with 'start', add bytes with 'supply', and pull
-- with 'advance'.
data State = State
  { mode :: Mode,
    input :: ByteString,
    file :: File,
    dirPaths :: Set ByteString,
    filePaths :: Set ByteString,
    regulars :: Map ByteString Bool,
    pending :: Pending,
    limits :: Limits,
    entryCount :: Int,
    totalSize :: Int
  }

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
    filePad :: Int,
    fileMeta :: Maybe Meta
  }

-- | One step of the machine.
data Step
  = -- | More input is required.
    Wait State
  | -- | One finished entry. 'advance' again to continue.
    Yield Entry State
  | -- | The archive is rejected and the machine has stopped.
    Reject Error

-- | Waiting for the first header, with 'defaultLimits'.
start :: State
start = startWith defaultLimits

-- | Waiting for the first header.
startWith :: Limits -> State
startWith lims = State Header BS.empty blank Set.empty Set.empty Map.empty noPending lims 0 0

blank :: File
blank = File BS.empty False mempty 0 0 Nothing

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
readArchive = readArchiveWith defaultLimits

-- | 'readArchive' under the given limits.
readArchiveWith :: Limits -> LBS.ByteString -> Archive
readArchiveWith lims = go (startWith lims) . LBS.toChunks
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
readEntries = readEntriesWith defaultLimits

-- | 'readEntries' under the given limits.
readEntriesWith :: Limits -> ByteString -> Either Error [Entry]
readEntriesWith lims bs = collect (readArchiveWith lims (LBS.fromStrict bs)) []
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
      if hasPending (pending st)
        then Reject InvalidExtendedHeader
        else advance st {mode = EndBlock, input = BS.drop blockSize (input st)}
  | otherwise = case parseHeader (pending st) (BS.take blockSize (input st)) of
      Left err -> Reject err
      Right parsed ->
        let rest = BS.drop blockSize (input st)
         in case admit parsed st of
              Left err -> Reject err
              Right counted -> dispatch parsed counted rest

dispatch :: Header -> State -> ByteString -> Step
dispatch parsed st rest =
  case parsed of
        DirectoryHeader components ->
          case observe (joined components) True st of
            Left err -> Reject err
            Right st' -> Yield (Entry components Directory) st' {input = rest, pending = noPending}
        FileHeader components executable contentLen padLen ->
          openFile
            st {input = rest, pending = noPending}
            (joined components)
            executable
            Nothing
            contentLen
            padLen
        LinkHeader components executable payload ->
          linkEntry st {input = rest, pending = noPending} components executable payload
        MetaHeader meta contentLen padLen ->
          openFile st {input = rest} BS.empty False (Just meta) contentLen padLen

-- | Count a member against the limits, or an extended header against its
-- size limit.
admit :: Header -> State -> Either Error State
admit parsed st = case parsed of
  MetaHeader _ len _ -> do
    require (len <= maxHeaderBodySize lims) (LimitExceeded HeaderBodySize)
    Right st
  FileHeader _ _ len _ -> do
    st' <- counted
    require (len <= maxMemberSize lims) (LimitExceeded MemberSize)
    require (len <= maxTotalSize lims - totalSize st') (LimitExceeded TotalSize)
    Right st' {totalSize = totalSize st' + len}
  _ -> counted
  where
    lims = limits st
    counted = do
      require (entryCount st < maxEntries lims) (LimitExceeded EntryCount)
      Right st {entryCount = entryCount st + 1}

linkEntry :: State -> [ByteString] -> Bool -> Content -> Step
linkEntry st components executable payload =
  let valid = case payload of
        Hardlink target ->
          Map.lookup (joined target) (regulars st) == Just executable
        _ -> True
   in if not valid
        then Reject InvalidLinkTarget
        else case observe (joined components) False st of
          Left err -> Reject err
          Right st' -> Yield (Entry components payload) st'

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

openFile :: State -> ByteString -> Bool -> Maybe Meta -> Int -> Int -> Step
openFile st path executable skipped contentLen padLen =
  let st' =
        st
          { file =
              File
                { filePath = path,
                  fileExecutable = executable,
                  fileBody = mempty,
                  fileLeft = contentLen,
                  filePad = padLen,
                  fileMeta = skipped
                }
          }
   in if contentLen > 0
        then advance st' {mode = Content}
        else if padLen > 0
          then advance st' {mode = Padding}
          else yieldFile st'

yieldFile :: State -> Step
yieldFile st
  | Just meta <- fileMeta (file st) =
      let body = LBS.toStrict (toLazyByteString (fileBody (file st)))
          resume pend = advance st {mode = Header, file = blank, pending = pend}
          cur = pending st
          gnuResume pend
            | pendingPax pend = Reject InvalidExtendedHeader
            | otherwise = resume pend {pendingGnu = True}
          longName slot = case slot cur of
            Nothing
              | BS.null body || BS.last body /= 0 || BS.elem 0 (BS.init body) ->
                  Left InvalidExtendedHeader
              | otherwise -> Right (BS.init body)
            Just _ -> Left InvalidExtendedHeader
       in case meta of
            GlobalMeta
              | hasPending cur -> Reject InvalidExtendedHeader
              | Set.null (dirPaths st) && Set.null (filePaths st) && globalCommentsOnly body -> resume noPending
              | otherwise -> Reject (UnsupportedTypeFlag 103)
            PaxMeta -> case paxRecords body of
              Left err -> Reject err
              Right new -> case mergePending cur new of
                Nothing -> Reject InvalidExtendedHeader
                Just merged -> resume merged
            LongNameMeta -> case longName pendingPath of
              Left err -> Reject err
              Right name -> gnuResume cur {pendingPath = Just name}
            LongLinkMeta -> case longName pendingLink of
              Left err -> Reject err
              Right name -> gnuResume cur {pendingLink = Just name}
yieldFile st =
  case observe (filePath (file st)) False st of
    Left err -> Reject err
    Right st' ->
      Yield
        (entryFrom (file st))
        st'
          { mode = Header,
            file = blank,
            regulars = Map.insert (filePath (file st)) (fileExecutable (file st)) (regulars st')
          }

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

-- | Remember a path. A repeated directory is allowed. A file may not repeat
-- a path or be a prefix of one, and nothing may be created under a file.
observe :: ByteString -> Bool -> State -> Either Error State
observe path directory st
  | allowDuplicates (limits st) = Right st
  | Set.member path (filePaths st) = Left DuplicatePath
  | Set.member path (dirPaths st) && not directory = Left DuplicatePath
  | extendsFile path (filePaths st) = Left FilePathPrefix
  | directory = Right st {dirPaths = Set.insert path (dirPaths st)}
  | covers path st = Left FilePathPrefix
  | otherwise = Right st {filePaths = Set.insert path (filePaths st)}

-- | Some proper ancestor of the path is in the set.
extendsFile :: ByteString -> Set ByteString -> Bool
extendsFile path set =
  any (`Set.member` set) (init (scanl1 (\a b -> a <> BS.singleton slash <> b) (BS.split slash path)))

-- | Some member lies under the path. Such members sort together, directly
-- after @path/@.
covers :: ByteString -> State -> Bool
covers path st = hit (filePaths st) || hit (dirPaths st)
  where
    prefix = path <> BS.singleton slash
    hit set = maybe False (BS.isPrefixOf prefix) (Set.lookupGE prefix set)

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
