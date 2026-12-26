module Fuzz.Run
  ( Options(..)
  , Class(..)
  , className
  , runSuite
  , runCmd
  , shrinkOne
  , RunRes(..)
  ) where

import Control.Concurrent
  ( MVar
  , forkIO
  , killThread
  , newEmptyMVar
  , readMVar
  , threadDelay
  , tryPutMVar
  )
import Control.Exception (SomeException, evaluate, try)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Data.Word (Word64)
import Fuzz.Gen
import System.Directory (createDirectoryIfMissing)
import System.Environment (getEnvironment)
import System.Exit (ExitCode(..))
import System.IO (Handle, hGetContents, hPutStrLn, hSetEncoding, latin1, stderr)
import System.Process

data Options = Options
  { oCount :: Int
  , oSeed :: Word64
  , oVm :: String
  , oNative :: String
  , oOutDir :: String
  , oTimeout :: Int
  , oShrink :: Int
  }

data RunRes = RunRes
  { rsOut :: String
  , rsErr :: String
  , rsCode :: Int
  , rsTo :: Bool
  }

data Class
  = COk
  | CNoise
  | CTimeoutVm
  | CTimeoutNat
  | CVmCrash
  | CNatCrash
  | COut
  | CStream
  | CExit
  | CErr
  | COpt
  | CCc
  deriving (Eq, Show)

className :: Class -> String
className COk = "ok"
className CNoise = "noise"
className CTimeoutVm = "timeout-vm"
className CTimeoutNat = "timeout-native"
className CVmCrash = "vm-crash"
className CNatCrash = "native-crash"
className COut = "output-mismatch"
className CStream = "stream-mismatch"
className CExit = "exit-mismatch"
className CErr = "stderr-mismatch"
className COpt = "opt-mismatch"
className CCc = "native-compile-fail"

allClasses :: [Class]
allClasses =
  [ CNoise, CTimeoutVm, CTimeoutNat, CVmCrash, CNatCrash
  , COut, CStream, CExit, CErr, COpt, CCc
  ]

progSeed :: Word64 -> Int -> Word64
progSeed seed i =
  fst (stepMix (seed + fromIntegral i * 0x9e3779b97f4a7c15))

runCmd :: Int -> [(String, String)] -> String -> [String] -> IO RunRes
runCmd tmo envExtra cmd args = do
  base <- getEnvironment
  let e = filterRask base ++ envExtra
  (_, mOut, mErr, ph) <-
    createProcess (proc cmd args)
      { env = Just e
      , std_in = NoStream
      , std_out = CreatePipe
      , std_err = CreatePipe
      }
  case (mOut, mErr) of
    (Just oh, Just eh) -> do
      outM <- newEmptyMVar
      errM <- newEmptyMVar
      _ <- forkIO (reader oh outM)
      _ <- forkIO (reader eh errM)
      flag <- newIORef False
      wd <- forkIO $ do
        threadDelay (tmo * 1000000)
        writeIORef flag True
        _ <- try (terminateProcess ph) :: IO (Either SomeException ())
        return ()
      ec <- waitForProcess ph
      k <- readIORef flag
      killThread wd
      o <- grab outM
      r <- grab errM
      return RunRes { rsOut = o, rsErr = r, rsCode = codeOf ec, rsTo = k }
    _ -> return RunRes { rsOut = "", rsErr = "", rsCode = 1, rsTo = True }

filterRask :: [(String, String)] -> [(String, String)]
filterRask = filter (\(k, _) -> k /= "RASK_OPT")

reader :: Handle -> MVar (Maybe String) -> IO ()
reader h mv = do
  hSetEncoding h latin1
  s <- hGetContents h
  _ <- evaluate (length s)
  _ <- tryPutMVar mv (Just s)
  return ()

grab :: MVar (Maybe String) -> IO String
grab mv = do
  tid <- forkIO $ do
    threadDelay 5000000
    _ <- tryPutMVar mv Nothing
    return ()
  r <- readMVar mv
  killThread tid
  return (fromMaybe "" r)

codeOf :: ExitCode -> Int
codeOf ExitSuccess = 0
codeOf (ExitFailure n) = n

isCrash :: Int -> Bool
isCrash c = c < 0 || c >= 128

shrinkOne :: Options -> Int -> IO ()
shrinkOne o i = do
  let prog = generate (progSeed (oSeed o) i)
      path = oOutDir o ++ "/shrink_src_" ++ show i ++ ".rhs"
      tmo = oTimeout o
  createDirectoryIfMissing True (oOutDir o)
  writeFile path (renderProgram prog)
  pr <- runCmd tmo [] (oVm o) ["--ast", path]
  if rsCode pr /= 0
    then hPutStrLn stderr "shrink: program does not parse, nothing to do"
    else do
      vm <- runCmd tmo [] (oVm o) [path]
      noopt <- runCmd tmo [("RASK_OPT", "off")] (oVm o) [path]
      let binPath = oOutDir o ++ "/shrink_src_" ++ show i ++ ".bin"
      cc <- runCmd (max tmo 60) [] (oNative o) [path, "-o", binPath]
      if rsCode cc /= 0
        then do
          hPutStrLn stderr "shrink: native-compile-fail, shrinking"
          saveMismatch o i prog CCc vm noopt cc Nothing
          shrinkAndSave o CCc (errSig (rsErr cc)) (oShrink o) i prog
        else do
          nat <- runCmd tmo [] binPath []
          let cls0 = classify vm noopt nat
          hPutStrLn stderr ("shrink: initial class " ++ className cls0)
          if cls0 == COk
            then hPutStrLn stderr "shrink: no mismatch, nothing to shrink"
            else do
              saveMismatch o i prog cls0 vm noopt cc (Just nat)
              shrinkAndSave o cls0 (errSig (rsErr cc)) (oShrink o) i prog

runSuite :: Options -> IO ()
runSuite o = do
  createDirectoryIfMissing True (oOutDir o)
  results <- mapM (runOne o) [0 .. oCount o - 1]
  writeResults o results
  printSummary o results

writeResults :: Options -> [Class] -> IO ()
writeResults o results = do
  let rows = [show i ++ "\t" ++ className cls | (i, cls) <- zip [0 ..] results]
  writeFile (oOutDir o ++ "/results.tsv") (unlines rows)

printSummary :: Options -> [Class] -> IO ()
printSummary o results = do
  let total = length results
      mism = length (filter (\c -> c /= COk && c /= CNoise) results)
      noise = length (filter (== CNoise) results)
      counts = [(cl, length (filter (== cl) results)) | cl <- allClasses]
  hPutStrLn stderr "== fuzz summary =="
  hPutStrLn stderr ("programs: " ++ show total)
  hPutStrLn stderr ("mismatches: " ++ show mism)
  hPutStrLn stderr ("generator-noise (parse failures): " ++ show noise
                    ++ " (" ++ pct noise total ++ "%)")
  hPutStrLn stderr ("by class: "
                    ++ intercalate " "
                         [className cl ++ "=" ++ show n
                         | (cl, n) <- counts, n > 0])
  hPutStrLn stderr ("corpus: " ++ oOutDir o)
  hPutStrLn stderr ("mismatch dirs: " ++ oOutDir o ++ "/mismatch_*")

pct :: Int -> Int -> String
pct _ 0 = "0"
pct n t = show (div (n * 100) t)

runOne :: Options -> Int -> IO Class
runOne o i = do
  let prog = generate (progSeed (oSeed o) i)
      path = oOutDir o ++ "/prog_" ++ show i ++ ".rhs"
      tmo = oTimeout o
  writeFile path (renderProgram prog)
  pr <- runCmd tmo [] (oVm o) ["--ast", path]
  if rsCode pr /= 0
    then do
      hPutStrLn stderr ("[" ++ show i ++ "] noise")
      return CNoise
    else do
      vm <- runCmd tmo [] (oVm o) [path]
      noopt <- runCmd tmo [("RASK_OPT", "off")] (oVm o) [path]
      let binPath = oOutDir o ++ "/prog_" ++ show i ++ ".bin"
      cc <- runCmd (max tmo 60) [] (oNative o) [path, "-o", binPath]
      if rsCode cc /= 0
        then do
          hPutStrLn stderr ("[" ++ show i ++ "] " ++ className CCc)
          saveMismatch o i prog CCc vm noopt cc Nothing
          if oShrink o > 0
            then shrinkAndSave o CCc (errSig (rsErr cc)) (oShrink o) i prog
            else return ()
          return CCc
        else do
          nat <- runCmd tmo [] binPath []
          let cls = classify vm noopt nat
          hPutStrLn stderr ("[" ++ show i ++ "] " ++ className cls)
          if cls == COk
            then return COk
            else do
              saveMismatch o i prog cls vm noopt cc (Just nat)
              if oShrink o > 0
                then shrinkAndSave o cls (errSig (rsErr cc)) (oShrink o) i prog
                else return ()
              return cls

classify :: RunRes -> RunRes -> RunRes -> Class
classify vm noopt nat
  | rsTo vm = CTimeoutVm
  | rsTo nat = CTimeoutNat
  | rsCode vm /= rsCode nat =
      if isCrash (rsCode vm)
        then CVmCrash
        else if isCrash (rsCode nat) then CNatCrash else CExit
  | isCrash (rsCode vm) = CVmCrash
  | isCrash (rsCode nat) = CNatCrash
  | rsOut vm /= rsOut nat =
      if rsOut vm ++ rsErr vm == rsOut nat ++ rsErr nat
        then CStream
        else COut
  | rsErr vm /= rsErr nat = CErr
  | optDiff = COpt
  | otherwise = COk
  where
    optDiff =
      (rsOut noopt, rsCode noopt, rsErr noopt)
      /= (rsOut vm, rsCode vm, rsErr vm)

saveMismatch :: Options -> Int -> Program -> Class
             -> RunRes -> RunRes -> RunRes -> Maybe RunRes -> IO ()
saveMismatch o i prog cls vm noopt cc nat = do
  let dir = oOutDir o ++ "/mismatch_" ++ show i
  createDirectoryIfMissing True dir
  writeFile (dir ++ "/prog.rhs") (renderProgram prog)
  writeFile (dir ++ "/CLASS") (className cls ++ "\n")
  dumpRun dir "vm" vm
  dumpRun dir "noopt" noopt
  dumpRun dir "cc" cc
  case nat of
    Just r -> dumpRun dir "nat" r
    Nothing -> return ()

dumpRun :: String -> String -> RunRes -> IO ()
dumpRun dir tag r = do
  writeFile (dir ++ "/" ++ tag ++ ".out") (rsOut r)
  writeFile (dir ++ "/" ++ tag ++ ".err") (rsErr r)
  writeFile (dir ++ "/" ++ tag ++ ".code") (show (rsCode r) ++ "\n")

errSig :: String -> String
errSig s = case lines s of
  (l:_) -> case l of
    ('l':'i':'n':'e':' ':r) -> case break (== ':') r of
      (_, ':' : rest) -> dropWhile (== ' ') rest
      _ -> l
    _ -> l
  _ -> ""

shrinkAndSave :: Options -> Class -> String -> Int -> Int -> Program -> IO ()
shrinkAndSave o target sig budget i prog = do
  let dir = oOutDir o ++ "/mismatch_" ++ show i
      tmo = oTimeout o
  createDirectoryIfMissing True dir
  shrunk <- shrinkLoop o target sig budget prog
  writeFile (dir ++ "/shrunk.rhs") (renderProgram shrunk)
  pr <- runCmd tmo [] (oVm o) ["--ast", dir ++ "/shrunk.rhs"]
  if rsCode pr /= 0
    then writeFile (dir ++ "/shrunk.CLASS") "noise-dropped\n"
    else do
      vm2 <- runCmd tmo [] (oVm o) [dir ++ "/shrunk.rhs"]
      noopt2 <- runCmd tmo [("RASK_OPT", "off")] (oVm o) [dir ++ "/shrunk.rhs"]
      let bin2 = oOutDir o ++ "/shrunk_" ++ show i ++ ".bin"
      cc2 <- runCmd (max tmo 60) [] (oNative o) [dir ++ "/shrunk.rhs", "-o", bin2]
      if rsCode cc2 /= 0
        then do
          dumpRun dir "shrunk_vm" vm2
          dumpRun dir "shrunk_noopt" noopt2
          dumpRun dir "shrunk_cc" cc2
          writeFile (dir ++ "/shrunk.CLASS") (className CCc ++ "\n")
        else do
          nat2 <- runCmd tmo [] bin2 []
          let cls2 = classify vm2 noopt2 nat2
          dumpRun dir "shrunk_vm" vm2
          dumpRun dir "shrunk_noopt" noopt2
          dumpRun dir "shrunk_cc" cc2
          dumpRun dir "shrunk_nat" nat2
          writeFile (dir ++ "/shrunk.CLASS") (className cls2 ++ "\n")

shrinkLoop :: Options -> Class -> String -> Int -> Program -> IO Program
shrinkLoop o target sig budget prog
  | budget <= 0 = return prog
  | otherwise = do
      let cands = shrinkCandidates prog
          curSrc = renderProgram prog
          fresh = filter ((/= curSrc) . renderProgram) cands
      hit <- tryCands o target sig budget fresh
      case hit of
        Just (p, used) -> shrinkLoop o target sig (budget - used) p
        Nothing -> return prog

tryCands :: Options -> Class -> String -> Int -> [Program] -> IO (Maybe (Program, Int))
tryCands _ _ _ b _ | b <= 0 = return Nothing
tryCands _ _ _ _ [] = return Nothing
tryCands o target sig budget (p : ps) = do
  keep <- tryCand o target sig p
  if keep
    then return (Just (p, 1))
    else do
      r <- tryCands o target sig (budget - 1) ps
      case r of
        Just (q, u) -> return (Just (q, u + 1))
        Nothing -> return Nothing

tryCand :: Options -> Class -> String -> Program -> IO Bool
tryCand o target sig p = do
  let path = oOutDir o ++ "/shrink_tmp.rhs"
      tmo = oTimeout o
  writeFile path (renderProgram p)
  pr <- runCmd tmo [] (oVm o) ["--ast", path]
  if rsCode pr /= 0
    then return False
    else do
      vm <- runCmd tmo [] (oVm o) [path]
      noopt <- runCmd tmo [("RASK_OPT", "off")] (oVm o) [path]
      let bin = oOutDir o ++ "/shrink_tmp.bin"
      cc <- runCmd (max tmo 60) [] (oNative o) [path, "-o", bin]
      if rsCode cc /= 0
        then return (target == CCc
                    && (sig == "" || errSig (rsErr cc) == sig))
        else do
          nat <- runCmd tmo [] bin []
          return (classify vm noopt nat == target)

shrinkCandidates :: Program -> [Program]
shrinkCandidates (Program ts) =
  [dropTop j (Program ts) | j <- [0 .. length ts - 1]]
  ++ [dropBody ti si (Program ts)
      | (ti, t) <- zip [0 ..] ts
      , TDef _ _ body <- [t]
      , length body >= 2
      , si <- [0 .. length body - 1]]
  ++ [truncTop j (Program ts) | j <- [0 .. length ts - 1]]

dropTop :: Int -> Program -> Program
dropTop j (Program ts) = Program (dropOne j ts)

dropOne :: Int -> [a] -> [a]
dropOne j xs = case splitAt j xs of
  (a, _ : b) -> a ++ b
  _ -> xs

dropBody :: Int -> Int -> Program -> Program
dropBody ti si (Program ts) = Program (zipWith fix [0 ..] ts)
  where
    fix j t
      | j == ti, TDef f ps body <- t = TDef f ps (dropOne si body)
      | otherwise = t

truncTop :: Int -> Program -> Program
truncTop j (Program ts) = Program (zipWith fix [0 ..] ts)
  where
    fix k t
      | k == j = truncTop1 t
      | otherwise = t

truncTop1 :: Top -> Top
truncTop1 (TFun f ps e) = TFun f ps (tr e)
truncTop1 (TDef f ps body) = TDef f ps (map truncStmt body)
truncTop1 (TStmt s) = TStmt (truncStmt s)

truncStmt :: Stmt -> Stmt
truncStmt (SBind v e) = SBind v (tr e)
truncStmt (SPuts e) = SPuts (tr e)
truncStmt (SExpr e) = SExpr (tr e)
truncStmt (SIf c t e) = SIf (tr c) (map truncStmt t) (map truncStmt e)

tr :: Expr -> Expr
tr x = fromMaybe x (leftAtom x)

leftAtom :: Expr -> Maybe Expr
leftAtom e = case e of
  EInt{} -> Just e
  EFloat{} -> Just e
  EBool{} -> Just e
  ENil -> Just e
  EStr{} -> Just e
  EVar{} -> Just e
  EBin _ a b -> orM [leftAtom a, leftAtom b]
  ENeg x -> leftAtom x
  ECall _ args -> orM (map leftAtom args)
  EList xs -> orM (map leftAtom xs)
  EDict kvs -> orM (map (leftAtom . snd) kvs)
  EIndex c i -> orM [leftAtom c, leftAtom i]
  EComp b _ _ -> leftAtom b
  EIf c a b -> orM [leftAtom c, leftAtom a, leftAtom b]

orM :: [Maybe a] -> Maybe a
orM [] = Nothing
orM (Just x : _) = Just x
orM (Nothing : xs) = orM xs