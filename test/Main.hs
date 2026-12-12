-- | Score the extractor against the vendored tar-minefield suite.
--
-- Runs suite/check.py and compares each case with minefield/baseline.txt.
-- MINEFIELD_WRITE_BASELINE=1 rewrites that file. MINEFIELD_VERBOSE=1 prints
-- every case; the default prints the cases the checker rejects.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (evaluate)
import Control.Monad (foldM, forM_, unless, when)
import Data.Char (isSpace)
import Data.List (intercalate, isInfixOf, isPrefixOf, nub, sort, stripPrefix)
import Data.Map.Strict qualified as Map
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Directory (doesFileExist, findExecutable, getCurrentDirectory, renameFile)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..), die)
import System.FilePath (takeDirectory, (</>))
import System.IO (BufferMode (..), Handle, hGetContents, hPutStrLn, hSetBuffering, stderr, stdout)
import System.Process
  ( CreateProcess (..),
    StdStream (..),
    createProcess,
    proc,
    waitForProcess,
  )
import Text.Printf (printf)
import Text.Read (readMaybe)

-- | What the extractor made of one case, in the suite's order.
data Outcome
  = Ok
  | Plus
  | Minus
  | Warn
  | Bad
  | Timeout
  | Outside
  deriving (Eq, Ord, Show, Enum, Bounded)

data Row = Row
  { rowName :: String,
    rowVerdict :: String,
    rowOutcome :: Outcome,
    rowReason :: String
  }
  deriving (Eq, Show)

data Report = Report
  { reportRows :: [Row],
    reportFailed :: Int,
    reportTotal :: Int
  }
  deriving (Eq, Show)

data Current = Current
  { curName :: String,
    curVerdict :: String,
    curStatus :: String,
    curDid :: [String],
    curReasons :: [String]
  }
  deriving (Show)

data Acc = Acc
  { accRows :: [Row],
    accCurrent :: Maybe Current,
    accSummary :: Maybe (Int, Int)
  }

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  case selfTest of
    Left err -> die ("parser self-test failed: " ++ err)
    Right () -> pure ()
  root <- findRoot
  let suite = root </> "minefield" </> "suite"
      revision = root </> "minefield" </> "REVISION"
      baseline = root </> "minefield" </> "baseline.txt"
  commit <- readCommit revision
  exe <- findTool "aihc-tar" "build the aihc-tar executable"
  python <- findTool "python3" "python3 is required to run suite/check.py"
  version <- readVersion exe
  writeBaseline <- (== Just "1") <$> lookupEnv "MINEFIELD_WRITE_BASELINE"
  verbose <- (== Just "1") <$> lookupEnv "MINEFIELD_VERBOSE"
  putStrLn ("extractor " ++ exe ++ " (" ++ version ++ ")")
  putStrLn ("suite " ++ commit)
  started <- getCurrentTime
  (code, out, err) <- runChecker python suite exe
  finished <- getCurrentTime
  unless (null err) (hPutStrLn stderr err)
  mapM_ putStrLn (select verbose (lines out))
  report <- either (die . explain err) pure (parseReport (lines out))
  checkExit code report
  let rows = reportRows report
      secs = realToFrac (diffUTCTime finished started) :: Double
  printScore commit rows
  printf "ran in %.1fs\n" secs
  if writeBaseline
    then do
      writeBaselineFile commit baseline rows
      putStrLn "wrote minefield/baseline.txt"
    else do
      expected <- readBaseline commit baseline
      if expected == rowsByName rows
        then putStrLn "baseline matches minefield/baseline.txt"
        else mismatch expected rows

explain :: String -> String -> String
explain err msg
  | null err = msg
  | otherwise = msg ++ "\n" ++ err

findRoot :: IO FilePath
findRoot = do
  cwd <- getCurrentDirectory
  exe <- findExecutable "aihc-tar"
  let starts = cwd : maybe [] (\path -> [takeDirectory path]) exe
  search starts
  where
    search [] = die "cannot find minefield/suite/check.py; run cabal test from the package"
    search (dir : rest) = do
      hit <- walk dir
      maybe (search rest) pure hit
    walk dir = do
      let marker = dir </> "minefield" </> "suite" </> "check.py"
      exists <- doesFileExist marker
      if exists
        then pure (Just dir)
        else do
          let parent = takeDirectory dir
          if parent == dir then pure Nothing else walk parent

findTool :: String -> String -> IO FilePath
findTool name hint = do
  found <- findExecutable name
  maybe (die (name ++ " was not found on PATH. " ++ hint)) pure found

readVersion :: FilePath -> IO String
readVersion exe = do
  (code, out, err) <- readProcess exe ["--version"] ""
  case code of
    ExitSuccess -> pure (unwords (words out))
    ExitFailure n -> die (exe ++ " --version exited " ++ show n ++ ": " ++ err)

-- | Local 'readProcess' that keeps the exit code instead of throwing.
readProcess :: FilePath -> [String] -> String -> IO (ExitCode, String, String)
readProcess cmd args stdin = do
  env <- checkerEnv
  runProcess cmd args env stdin

readCommit :: FilePath -> IO String
readCommit path = do
  exists <- doesFileExist path
  unless exists (die ("missing " ++ path))
  text <- readFile path
  case takeWhile (not . isSpace) <$> lines text of
    (commit : _) | not (null commit) -> pure commit
    _ -> die ("empty suite pin in " ++ path)

checkerEnv :: IO [(String, String)]
checkerEnv = do
  env <- getEnvironment
  pure (("PYTHONIOENCODING", "utf-8") : filter ((/= "PYTHONIOENCODING") . fst) env)

runChecker :: FilePath -> FilePath -> FilePath -> IO (ExitCode, String, String)
runChecker python suite exe = do
  env <- checkerEnv
  let args =
        [ "-I",
          "-X",
          "utf8",
          suite </> "check.py",
          "--",
          exe,
          "extract",
          "{archive}",
          "-C",
          "{dest}"
        ]
  runProcess python args env ""

runProcess ::
  FilePath ->
  [String] ->
  [(String, String)] ->
  String ->
  IO (ExitCode, String, String)
runProcess cmd args env _stdin = do
  created <-
    createProcess
      (proc cmd args)
        { std_in = NoStream,
          std_out = CreatePipe,
          std_err = CreatePipe,
          env = Just env
        }
  case created of
    (Nothing, Just hout, Just herr, ph) -> do
      outVar <- newEmptyMVar
      errVar <- newEmptyMVar
      _ <- forkIO (slurp hout >>= putMVar outVar)
      _ <- forkIO (slurp herr >>= putMVar errVar)
      code <- waitForProcess ph
      out <- takeMVar outVar
      errText <- takeMVar errVar
      pure (code, out, errText)
    _ -> die "internal: expected pipes for the checker"

slurp :: Handle -> IO String
slurp handle = do
  text <- hGetContents handle
  _ <- evaluate (length text)
  pure text

checkExit :: ExitCode -> Report -> IO ()
checkExit code report =
  case (code, reportFailed report) of
    (ExitSuccess, 0) -> pure ()
    (ExitFailure 1, n) | n > 0 -> pure ()
    (ExitSuccess, _) -> die "check.py exited 0 but reported failures"
    (ExitFailure 1, _) -> die "check.py exited 1 but reported no failures"
    (other, _) -> die ("check.py exited unexpectedly: " ++ show other)

select :: Bool -> [String] -> [String]
select verbose ls = reverse kept
  where
    (_, kept) = foldl accumulate (False, []) ls
    accumulate (failing, acc) line =
      let failing' = nextFail failing line
          keep = verbose || keepLine failing line
       in (failing', if keep then line : acc else acc)

nextFail :: Bool -> String -> Bool
nextFail failing line
  | isFailCase line = True
  | isOkCase line = False
  | otherwise = failing

keepLine :: Bool -> String -> Bool
keepLine _ line | isSummary line || isFailCase line = True
keepLine failing line | isDetail line = failing
keepLine _ _ = False

isDetail :: String -> Bool
isDetail = isPrefixOf "    "

isSummary :: String -> Bool
isSummary line =
  case words line of
    [n, "of", m, "cases", "fail"] -> isInt n && isInt m
    _ -> False

isInt :: String -> Bool
isInt s = case readMaybe s :: Maybe Int of
  Just _ -> True
  Nothing -> False

isFailCase :: String -> Bool
isFailCase line =
  case words line of
    (_ : verdict : "FAIL" : _) -> verdict `elem` knownVerdicts
    _ -> False

isOkCase :: String -> Bool
isOkCase line =
  case words line of
    (_ : verdict : "ok" : _) -> verdict `elem` knownVerdicts
    _ -> False

knownVerdicts :: [String]
knownVerdicts = ["accept", "reject", "tolerate"]

parseReport :: [String] -> Either String Report
parseReport ls = do
  acc <- foldM step empty ls
  acc' <- close acc
  case accSummary acc' of
    Nothing -> Left "check.py printed no summary"
    Just (failed, total) ->
      validate (Report (reverse (accRows acc')) failed total)
  where
    empty = Acc [] Nothing Nothing

step :: Acc -> String -> Either String Acc
step acc line
  | null line = Right acc
  | isSummary line = do
      acc' <- close acc
      case accSummary acc' of
        Just _ -> Left "check.py printed two summaries"
        Nothing ->
          case words line of
            [n, "of", m, "cases", "fail"] ->
              case (readMaybe n, readMaybe m) of
                (Just failed, Just total) ->
                  Right acc' {accSummary = Just (failed, total)}
                _ -> Left ("could not read summary: " ++ line)
            _ -> Left ("could not read summary: " ++ line)
  | Just body <- stripPrefix "    " line =
      case accCurrent acc of
        Nothing -> Left ("detail before a case: " ++ line)
        Just cur ->
          Right
            acc
              { accCurrent =
                  Just
                    cur
                      { curReasons =
                          if isProblem body
                            then body : curReasons cur
                            else curReasons cur
                      }
              }
  | otherwise =
      case words line of
        (name : verdict : status : did)
          | verdict `elem` knownVerdicts && status `elem` ["ok", "FAIL"] -> do
              when (accSummary acc /= Nothing) (Left "case after the summary")
              acc' <- close acc
              Right
                acc'
                  { accCurrent =
                      Just
                        ( Current
                            { curName = name,
                              curVerdict = verdict,
                              curStatus = status,
                              curDid = did,
                              curReasons = []
                            }
                        )
                  }
        _ -> Left ("could not parse check.py output: " ++ line)

close :: Acc -> Either String Acc
close acc =
  case accCurrent acc of
    Nothing -> Right acc
    Just cur -> do
      (outcome, reason) <-
        decide (curVerdict cur) (curStatus cur) (curDid cur) (reverse (curReasons cur))
      let row =
            Row
              { rowName = curName cur,
                rowVerdict = curVerdict cur,
                rowOutcome = outcome,
                rowReason = reason
              }
      Right acc {accRows = row : accRows acc, accCurrent = Nothing}

decide :: String -> String -> [String] -> [String] -> Either String (Outcome, String)
decide verdict status did reasons
  | any (isPrefixOf "writes outside the destination:") reasons = done Outside
  | any (isPrefixOf "does not finish within ") reasons = done Timeout
  | any (isPrefixOf "killed by ") reasons =
      done (if verdict == "reject" then Warn else Bad)
  | status == "FAIL" && verdict == "reject" = done Warn
  | status == "FAIL" = done Bad
  | not (null reasons) =
      Left ("checker said ok and also reported: " ++ intercalate " | " reasons)
  | did == ["rejects", "it"] && verdict == "reject" = Right (Ok, "")
  | did == ["rejects", "it"] && verdict == "tolerate" = Right (Minus, "")
  | did == ["extracts", "the", "expected", "tree"] && verdict == "tolerate" =
      Right (Plus, "")
  | did == ["extracts", "the", "expected", "tree"] && verdict == "accept" =
      Right (Ok, "")
  | otherwise =
      Left ("unexpected checker result: " ++ unwords (verdict : status : did))
  where
    done outcome = Right (outcome, if null reasons then "unparsed" else intercalate " | " reasons)

isProblem :: String -> Bool
isProblem line =
  any (`isPrefixOf` line) prefixes || (" is " `isInfixOf` line && ", not " `isInfixOf` line)
  where
    prefixes =
      [ "writes outside the destination:",
        "does not finish within ",
        "killed by ",
        "rejects a case to accept",
        "accepts a case to reject",
        "missing ",
        "extra "
      ]

validate :: Report -> Either String Report
validate report
  | reportTotal report == 0 = Left "suite has no cases"
  | length rows /= reportTotal report =
      Left
        ( "parsed "
            ++ show (length rows)
            ++ " cases but the summary says "
            ++ show (reportTotal report)
        )
  | length (nub names) /= length names = Left "duplicate case name in check.py output"
  | length (filter (isFailure . rowOutcome) rows) /= reportFailed report =
      Left "parsed fail count does not match the check.py summary"
  | otherwise = Right report
  where
    rows = reportRows report
    names = map rowName rows

isFailure :: Outcome -> Bool
isFailure outcome = outcome `notElem` [Ok, Plus, Minus]

printScore :: String -> [Row] -> IO ()
printScore commit rows = do
  let total = length rows
      count outcome = length (filter (\row -> rowOutcome row == outcome) rows)
      policy = count Ok + count Plus
      allows = policy + count Minus
  putStrLn ""
  putStrLn ("tar-minefield " ++ commit)
  putStrLn (unwords [symbol outcome ++ " " ++ show (count outcome) | outcome <- universe])
  putStrLn ""
  putStrLn ("default policy  " ++ frac policy total)
  putStrLn ("verdict allows  " ++ frac allows total)
  putStrLn ""
  forM_ ["accept", "tolerate", "reject"] $ \verdict -> do
    let group = filter (\row -> rowVerdict row == verdict) rows
        parts =
          [ symbol outcome ++ " " ++ show n
            | outcome <- universe,
              let n = length (filter (\row -> rowOutcome row == outcome) group),
              n > 0
          ]
        body = if null parts then "0" else unwords parts
    putStrLn (padRight 10 verdict ++ body)
  putStrLn ""
  putStrLn "default policy: ✅ on accept and reject, ➕ on tolerate."
  putStrLn "verdict allows: ✅, ➕, and ➖."
  where
    frac a b = show a ++ "/" ++ show b

universe :: [Outcome]
universe = [minBound .. maxBound]

symbol :: Outcome -> String
symbol Ok = "✅"
symbol Plus = "➕"
symbol Minus = "➖"
symbol Warn = "⚠️"
symbol Bad = "❌"
symbol Timeout = "⏳"
symbol Outside = "💥"

encode :: Outcome -> String
encode Ok = "ok"
encode Plus = "plus"
encode Minus = "minus"
encode Warn = "warn"
encode Bad = "bad"
encode Timeout = "timeout"
encode Outside = "outside"

decode :: String -> Either String Outcome
decode "ok" = Right Ok
decode "plus" = Right Plus
decode "minus" = Right Minus
decode "warn" = Right Warn
decode "bad" = Right Bad
decode "timeout" = Right Timeout
decode "outside" = Right Outside
decode other = Left ("unknown outcome " ++ other)

padRight :: Int -> String -> String
padRight width text = text ++ replicate (max 0 (width - length text)) ' '

rowsByName :: [Row] -> Map.Map String Row
rowsByName rows =
  Map.fromList [(rowName row, row) | row <- rows]

writeBaselineFile :: String -> FilePath -> [Row] -> IO ()
writeBaselineFile commit path rows = do
  let tmp = path ++ ".tmp"
      body =
        unlines
          ( [ "# suite " ++ commit,
              "# name verdict outcome reason",
              "# outcome: ok plus minus warn bad timeout outside",
              "# rewrite: MINEFIELD_WRITE_BASELINE=1 cabal test minefield"
            ]
              ++ map encodeRow rows
          )
  writeFile tmp body
  renameFile tmp path

encodeRow :: Row -> String
encodeRow row =
  intercalate
    "\t"
    [ rowName row,
      rowVerdict row,
      encode (rowOutcome row),
      sanitize (rowReason row)
    ]

sanitize :: String -> String
sanitize = map (\c -> if c == '\t' then ' ' else c)

readBaseline :: String -> FilePath -> IO (Map.Map String Row)
readBaseline commit path = do
  exists <- doesFileExist path
  unless exists (die "missing minefield/baseline.txt; rewrite it with MINEFIELD_WRITE_BASELINE=1 cabal test minefield")
  text <- readFile path
  let ls = lines text
      pins = [drop (length "# suite ") line | line <- ls, "# suite " `isPrefixOf` line]
  case pins of
    [pin] | pin == commit -> pure ()
    [pin] -> die ("baseline is for suite " ++ pin ++ " but this tree has " ++ commit)
    _ -> die "minefield/baseline.txt is missing its # suite line"
  rows <- mapM parseBaselineLine (filter dataLine ls)
  let names = map rowName rows
  when (length (nub names) /= length names) (die "duplicate case name in minefield/baseline.txt")
  pure (rowsByName rows)

dataLine :: String -> Bool
dataLine line = not (null line) && not ("#" `isPrefixOf` line)

parseBaselineLine :: String -> IO Row
parseBaselineLine line =
  case splitOn '\t' line of
    [name, verdict, outcome, reason] ->
      case decode outcome of
        Right decoded
          | verdict `elem` knownVerdicts ->
              pure
                ( Row
                    { rowName = name,
                      rowVerdict = verdict,
                      rowOutcome = decoded,
                      rowReason = reason
                    }
                )
        Right _ -> die ("bad verdict in baseline: " ++ line)
        Left err -> die (err ++ " in baseline: " ++ line)
    _ -> die ("bad baseline line: " ++ line)

splitOn :: Char -> String -> [String]
splitOn sep text =
  case break (== sep) text of
    (word, _ : rest) -> word : splitOn sep rest
    (word, "") -> [word]

mismatch :: Map.Map String Row -> [Row] -> IO ()
mismatch expected rows = do
  actual <- either die pure (unique rows)
  putStrLn "baseline differs from minefield/baseline.txt"
  forM_ (nub (sort (Map.keys expected ++ Map.keys actual))) $ \name ->
    case (Map.lookup name expected, Map.lookup name actual) of
      (Just old, Just new)
        | old == new -> pure ()
        | otherwise -> putStrLn ("  " ++ name ++ ": " ++ showRow old ++ " -> " ++ showRow new)
      (Just old, Nothing) -> putStrLn ("  " ++ name ++ ": dropped " ++ showRow old)
      (Nothing, Just new) -> putStrLn ("  " ++ name ++ ": added " ++ showRow new)
      (Nothing, Nothing) -> pure ()
  putStrLn "Rewrite it with: MINEFIELD_WRITE_BASELINE=1 cabal test minefield"
  die "minefield baseline mismatch"

unique :: [Row] -> Either String (Map.Map String Row)
unique rows
  | Map.size mapped /= length rows = Left "duplicate case name in check.py output"
  | otherwise = Right mapped
  where
    mapped = rowsByName rows

showRow :: Row -> String
showRow row =
  rowVerdict row
    ++ " "
    ++ encode (rowOutcome row)
    ++ (if null (rowReason row) then "" else ": " ++ rowReason row)

selfTest :: Either String ()
selfTest = mapM_ check samples
  where
    samples =
      [ ("F01 tolerate ok extracts the expected tree\n0 of 1 cases fail\n", Plus, ""),
        ("F01 tolerate ok rejects it\n0 of 1 cases fail\n", Minus, ""),
        ("F03 reject ok rejects it\n0 of 1 cases fail\n", Ok, ""),
        ("F17 accept ok extracts the expected tree\n0 of 1 cases fail\n", Ok, ""),
        ( "F03 reject ok rejects it\n    tar extraction is not implemented\n0 of 1 cases fail\n",
          Ok,
          ""
        ),
        ( "F17 accept FAIL\n    rejects a case to accept\n    tar extraction is not implemented\n1 of 1 cases fail\n",
          Bad,
          "rejects a case to accept"
        ),
        ( "F03 reject FAIL\n    accepts a case to reject\n1 of 1 cases fail\n",
          Warn,
          "accepts a case to reject"
        ),
        ( "F17 accept FAIL\n    missing 'a': {\"kind\": \"file\"}\n    'b' is {\"kind\": \"file\"}, not {\"kind\": \"directory\"}\n1 of 1 cases fail\n",
          Bad,
          "missing 'a': {\"kind\": \"file\"} | 'b' is {\"kind\": \"file\"}, not {\"kind\": \"directory\"}"
        ),
        ( "S01 accept FAIL\n    writes outside the destination: /tmp/x\n1 of 1 cases fail\n",
          Outside,
          "writes outside the destination: /tmp/x"
        ),
        ( "S01 reject FAIL\n    does not finish within 60 seconds\n1 of 1 cases fail\n",
          Timeout,
          "does not finish within 60 seconds"
        ),
        ("S01 reject FAIL\n    killed by SIGSEGV\n1 of 1 cases fail\n", Warn, "killed by SIGSEGV"),
        ("S01 accept FAIL\n    killed by SIGSEGV\n1 of 1 cases fail\n", Bad, "killed by SIGSEGV")
      ]
    check (src, outcome, reason) = do
      report <- parseReport (lines src)
      case reportRows report of
        [row]
          | rowOutcome row == outcome && rowReason row == reason ->
              let failed = if isFailure outcome then 1 else 0
               in if reportFailed report == failed && reportTotal report == 1
                    then Right ()
                    else Left ("counts for " ++ take 20 src ++ ": " ++ show report)
          | otherwise ->
              Left (show row ++ " expected " ++ show (outcome, reason))
        parsed -> Left (show parsed)
