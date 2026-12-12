-- | Read a strict subset of ustar archives.
--
-- Reading is pure. 'supply' adds bytes and 'advance' takes one step: wait,
-- yield one entry, or reject. 'readArchive' drives that machine over a lazy
-- bytestring. 'readEntries' reads one complete archive. Writing entries
-- onto a filesystem is left to the caller.
module Codec.Archive.Tar.Decode
  ( State,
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

import Codec.Archive.Tar.Header
import Codec.Archive.Tar.Types
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, byteString, toLazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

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
