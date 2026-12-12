{-# LANGUAGE OverloadedStrings #-}

-- | Property tests for the reader and the encoder.
--
-- The encoder is the oracle: generated trees are written, read back and
-- compared. Damaged archives (truncated, mutated, random) must never crash,
-- hang, or yield an entry that is unsafe to extract.
module Main (main) where

import Codec.Archive.Tar
import Codec.Archive.Tar.Encode
import Control.Exception (evaluate)
import Control.Monad.IO.Class (MonadIO)
import Control.Monad (foldM, forM, unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as LBS
import Data.Char (ord)
import Data.List (isSuffixOf)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Data.Word (Word8)
import Hedgehog
import Hedgehog.Gen qualified as Gen
import Hedgehog.Main (defaultMain)
import Hedgehog.Range qualified as Range
import System.Directory (doesDirectoryExist, listDirectory)
import System.Timeout (timeout)

main :: IO ()
main = do
  corpus <- loadCorpus "minefield/suite/archives"
  defaultMain
    [ checkSequential $
        Group
          "aihc-tar"
          [ ("round trip", roundTrip),
            ("chunking does not change the result", chunking),
            ("truncation is rejected", truncation),
            ("encoder rejects unwritable entries", encoderRejects),
            ("entry limit", entryLimit),
            ("duplicates are opt-in", duplicates),
            ("member size limit", memberLimit),
            ("header body limit", headerLimit),
            ("mutated archives are safe", mutated corpus),
            ("random bytes are safe", randomBytes),
            ("many entries read in time", manyEntries)
          ]
    ]

loadCorpus :: FilePath -> IO [ByteString]
loadCorpus dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then pure []
    else do
      names <- listDirectory dir
      forM (filter (".tar" `isSuffixOf`) names) (\n -> BS.readFile (dir ++ "/" ++ n))

-- Generators --------------------------------------------------------------

genSegment :: Gen ByteString
genSegment =
  Gen.frequency
    [ (8, ascii (Range.linear 0 10)),
      (2, unicode),
      (1, ascii (Range.linear 60 130))
    ]
  where
    ascii range = do
      first <- Gen.alphaNum
      rest <- Gen.string range (Gen.element (['a' .. 'z'] ++ ['0' .. '9'] ++ "_-.+,=@"))
      pure (C.pack (first : rest))
    unicode = do
      t <- Gen.text (Range.linear 1 6) (Gen.element ("éß日本語😀€" :: String))
      pure (encodeUtf8 t)

data Model = Model
  { dirs :: [[ByteString]],
    files :: [([ByteString], Bool)],
    used :: Set [ByteString],
    made :: [Entry]
  }

genEntries :: Gen [Entry]
genEntries = do
  n <- Gen.int (Range.linear 0 30)
  m <- foldM (\acc _ -> step acc) (Model [] [] Set.empty []) [1 .. n :: Int]
  pure (reverse (made m))
  where
    step m = do
      parent <- Gen.element ([] : dirs m)
      name <- genSegment
      let path = parent ++ [name]
      if Set.member path (used m)
        then pure m
        else do
          let m' = m {used = Set.insert path (used m)}
          Gen.choice (kinds m' path)
    kinds m path =
      [ pure m {dirs = path : dirs m, made = Entry path Directory : made m},
        do
          x <- Gen.bool
          bytes <- Gen.bytes (Range.linear 0 1200)
          pure m {files = (path, x) : files m, made = Entry path (Regular x bytes) : made m},
        do
          ups <- Gen.int (Range.linear 0 (length path - 1))
          names <- Gen.list (Range.linear 1 3) genSegment
          let target = BS.intercalate (C.singleton '/') (replicate ups (C.pack "..") ++ names)
          pure m {made = Entry path (Symlink target) : made m}
      ]
        ++ [ do
               (target, _) <- Gen.element (files m)
               pure m {made = Entry path (Hardlink target) : made m}
           | not (null (files m))
           ]

genArchive :: Gen ByteString
genArchive = do
  entries <- genEntries
  case encodeEntries entries of
    Left err -> error ("generator produced an unwritable tree: " ++ show err)
    Right bytes -> pure (LBS.toStrict bytes)

-- Reading -----------------------------------------------------------------

-- | Everything a lazy read yields, and how it ended.
drain :: Archive -> ([Entry], Maybe Error)
drain = go []
  where
    go acc (Next e rest) = go (e : acc) rest
    go acc End = (reverse acc, Nothing)
    go acc (Failed err) = (reverse acc, Just err)

chunksOf :: [Int] -> ByteString -> [ByteString]
chunksOf sizes bytes = go (cycle sizes) bytes
  where
    go _ b | BS.null b = []
    go (s : ss) b = BS.take s b : go ss (BS.drop s b)
    go [] _ = []

-- | Run a pure result to completion within five seconds.
total :: (MonadTest m, MonadIO m, Show a) => a -> m a
total value = do
  r <- evalIO (timeout 5000000 (evaluate (length (show value) `seq` value)))
  maybe (annotate "timed out" >> failure) pure r

-- Properties --------------------------------------------------------------

roundTrip :: Property
roundTrip = property $ do
  entries <- forAll genEntries
  bytes <- evalEither (either (Left . show) Right (encodeEntries entries))
  readEntries (LBS.toStrict bytes) === Right entries

chunking :: Property
chunking = property $ do
  bytes <- forAll genArchive
  sizes <- forAll (Gen.list (Range.linear 1 5) (Gen.frequency [(2, pure 1), (3, Gen.int (Range.linear 1 1500))]))
  let (entries, failure') = drain (readArchive (LBS.fromChunks (chunksOf sizes bytes)))
  case readEntries bytes of
    Right expected -> (entries, failure') === (expected, Nothing)
    Left err -> failure' === Just err

truncation :: Property
truncation = property $ do
  bytes <- forAll genArchive
  cut <- forAll (Gen.int (Range.linear 0 (BS.length bytes - 1)))
  case readEntries (BS.take cut bytes) of
    Left _ -> pure ()
    Right _ -> annotate "a truncated archive was accepted" >> failure

encoderRejects :: Property
encoderRejects = property $ do
  bad <- forAll (Gen.element (map C.pack ["", ".", "..", "a/b", "a\\b", "c:d", "a\0b", "\xff\xfe"]))
  good <- forAll genSegment
  let result = encodeEntries [Entry [good, bad] Directory]
  case result of
    Left (InvalidSegment _) -> pure ()
    _ -> annotate (show result) >> failure
  encodeEntries [Entry [] Directory] === Left EmptyEntryPath
  case encodeEntries [Entry [good] (Hardlink [bad])] of
    Left _ -> pure ()
    Right _ -> failure

entryLimit :: Property
entryLimit = property $ do
  entries <- forAll genEntries
  limit <- forAll (Gen.int (Range.linear 0 35))
  bytes <- evalEither (either (Left . show) Right (encodeEntries entries))
  let result = readEntriesWith defaultLimits {maxEntries = limit} (LBS.toStrict bytes)
  if length entries <= limit
    then result === Right entries
    else result === Left (LimitExceeded EntryCount)

duplicates :: Property
duplicates = property $ do
  entries <- forAll genEntries
  let repeated = entries ++ entries
  bytes <- evalEither (either (Left . show) Right (encodeEntries repeated))
  let strict = LBS.toStrict bytes
  readEntriesWith defaultLimits {allowDuplicates = True} strict === Right repeated
  if all (\e -> entryContent e == Directory) entries
    then readEntries strict === Right repeated
    else assert (either (const True) (const False) (readEntries strict))

memberLimit :: Property
memberLimit = property $ do
  size <- forAll (Gen.int (Range.linear 1 3000))
  limit <- forAll (Gen.int (Range.linear 0 3000))
  let entries = [Entry [C.pack "a"] (Regular False (BS.replicate size 120))]
  bytes <- evalEither (either (Left . show) Right (encodeEntries entries))
  let lims = defaultLimits {maxMemberSize = limit, maxTotalSize = limit}
  case readEntriesWith lims (LBS.toStrict bytes) of
    Right es -> unless (size <= limit) failure >> es === entries
    Left err -> do
      unless (size > limit) failure
      assert (err `elem` [LimitExceeded MemberSize, LimitExceeded TotalSize])

headerLimit :: Property
headerLimit = property $ do
  len <- forAll (Gen.int (Range.linear 101 400))
  limit <- forAll (Gen.int (Range.linear 0 500))
  let entries = [Entry [C.replicate len 'x'] Directory]
  bytes <- evalEither (either (Left . show) Right (encodeEntries entries))
  let result = readEntriesWith defaultLimits {maxHeaderBodySize = limit} (LBS.toStrict bytes)
  -- A segment over 100 bytes cannot be split, so it needs a pax record:
  -- three length digits, " path=", the path with its directory slash and a
  -- newline.
  if len + 11 > limit
    then result === Left (LimitExceeded HeaderBodySize)
    else result === Right entries

-- | Overwrite a few bytes, repair header checksums, and sometimes drop or
-- repeat a block.
genMutation :: [ByteString] -> Gen ByteString
genMutation corpus = do
  seed <- Gen.frequency ([(3, genArchive)] ++ [(2, Gen.element corpus) | not (null corpus)])
  edits <- Gen.list (Range.linear 1 4) $ do
    i <- Gen.int (Range.linear 0 (max 0 (BS.length seed - 1)))
    b <- Gen.frequency [(3, Gen.word8 Range.constantBounded), (2, Gen.element (map (fromIntegral . ord) ("\0 /.\\:05127xgKL=\n" :: String)))]
    pure (i, b)
  shape <- Gen.element [id, dropBlock, repeatBlock]
  fixed <- Gen.bool
  let edited = foldl (\acc (i, b) -> setByte i b acc) seed edits
  let shaped = shape edited
  pure (if fixed then fixChecksums shaped else shaped)

setByte :: Int -> Word8 -> ByteString -> ByteString
setByte i b bytes
  | i < BS.length bytes = BS.take i bytes <> BS.singleton b <> BS.drop (i + 1) bytes
  | otherwise = bytes

dropBlock, repeatBlock :: ByteString -> ByteString
dropBlock = BS.drop 512
repeatBlock bytes = BS.take 512 bytes <> bytes

fixChecksums :: ByteString -> ByteString
fixChecksums bytes
  | BS.null bytes = bytes
  | otherwise = fixed <> fixChecksums (BS.drop 512 bytes)
  where
    block = BS.take 512 bytes
    fixed
      | BS.length block == 512 && BS.any (/= 0) block =
          let blank = BS.take 148 block <> BS.replicate 8 32 <> BS.drop 156 block
              total' = BS.foldl' (\n b -> n + fromIntegral b) (0 :: Int) blank
              digits = C.pack (replicate (6 - length (octal total')) '0' ++ octal total')
           in BS.take 148 block <> digits <> BS.pack [0, 32] <> BS.drop 156 block
      | otherwise = block
    octal 0 = "0"
    octal n = reverse (go n)
      where
        go 0 = ""
        go k = toEnum (48 + k `mod` 8) : go (k `div` 8)

mutated :: [ByteString] -> Property
mutated corpus = withTests 3000 . property $ do
  bytes <- forAll (genMutation corpus)
  result <- total (readEntries bytes)
  case result of
    Left _ -> pure ()
    Right entries -> assert (safe entries)
  -- Chunking must agree on damaged input too.
  let (es, failure') = drain (readArchive (LBS.fromChunks (chunksOf [1, 7, 512, 3] bytes)))
  case result of
    Right expected -> (es, failure') === (expected, Nothing)
    Left err -> failure' === Just err

randomBytes :: Property
randomBytes = withTests 500 . property $ do
  bytes <- forAll (Gen.bytes (Range.linear 0 3000))
  result <- total (readEntries bytes)
  either (const (pure ())) (assert . safe) result

-- | Reading many entries must not be quadratic.
manyEntries :: Property
manyEntries = withTests 1 . property $ do
  let n = 30000 :: Int
      name i = C.pack (show i)
      entries =
        [Entry [C.pack ("d" ++ show (i `mod` 50)), name i] (Regular False (C.pack "x")) | i <- [1 .. n]]
          ++ [Entry [C.pack "s", name i] (Symlink (C.pack "t")) | i <- [1 .. n]]
  bytes <- evalEither (either (Left . show) Right (encodeEntries entries))
  result <- evalIO (timeout 20000000 (evaluate (fmap length (readEntries (LBS.toStrict bytes)))))
  result === Just (Right (2 * n))

-- Safety ------------------------------------------------------------------

-- | What an extractor needs from an accepted archive. Every path is
-- relative and clean, nothing is written below a file or link, links stay
-- inside the destination, and hardlinks name an earlier regular file.
safe :: [Entry] -> Bool
safe entries = go Set.empty Set.empty entries
  where
    go _ _ [] = True
    go regulars nonDirs (Entry comps content : rest) =
      not (null comps)
        && all cleanSegment comps
        && not (any (`Set.member` nonDirs) (properPrefixes comps))
        && not (Set.member comps nonDirs)
        && contentOk regulars comps content
        && case content of
          Directory -> go regulars nonDirs rest
          Regular {} -> go (Set.insert comps regulars) (Set.insert comps nonDirs) rest
          _ -> go regulars (Set.insert comps nonDirs) rest
    contentOk regulars comps content = case content of
      Symlink target -> relativeInside comps target
      Hardlink target -> Set.member target regulars
      _ -> True

cleanSegment :: ByteString -> Bool
cleanSegment s =
  not (BS.null s)
    && s /= C.pack "."
    && s /= C.pack ".."
    && BS.all (`notElem` [0, 47, 58, 92]) s
    && validUtf8 s

validUtf8 :: ByteString -> Bool
validUtf8 = either (const False) (const True) . decodeUtf8'

properPrefixes :: [a] -> [[a]]
properPrefixes xs = [take i xs | i <- [1 .. length xs - 1]]

-- | A symlink target is relative and never climbs above the destination.
relativeInside :: [ByteString] -> ByteString -> Bool
relativeInside comps target =
  not (BS.null target)
    && BS.head target /= 47
    && BS.notElem 0 target
    && walk (length comps - 1) (BS.split 47 target)
  where
    walk _ [] = True
    walk depth (p : ps)
      | p == C.pack ".." = depth > 0 && walk (depth - 1) ps
      | BS.null p || p == C.pack "." = walk depth ps
      | otherwise = walk (depth + 1) ps
