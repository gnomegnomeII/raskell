module JIT.JIT where

import VM.VM
import Debug.Disasm (disassemble)
import Control.Exception (SomeException, catch)
import Data.Array (elems)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.IORef (IORef, atomicModifyIORef', newIORef, modifyIORef', readIORef)
import Data.Int (Int64)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (isNothing, listToMaybe)
import Foreign.C (CInt (..))
import Foreign.Ptr (FunPtr, Ptr)
import Foreign.Marshal.Array (withArray)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.DynamicLinker (dlopen, dlsym, RTLDFlags (RTLD_NOW, RTLD_LOCAL))
import System.Process (rawSystem)
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime)

type NativeFn = FunPtr (CInt -> Ptr Int64 -> IO Int64)

foreign import ccall "dynamic"
  mkNative :: NativeFn -> CInt -> Ptr Int64 -> IO Int64

data DumpMode = NoDump | DumpAt FilePath

data CompileInfo = CompileInfo
  { ciStatus :: String
  , ciMs :: Double
  }

data JitReport = JitReport
  { jrCache :: String
  , jrTime :: String
  }

jitCache :: IORef (Map String (Maybe NativeFn))
jitCache = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE jitCache #-}

jitCounter :: IORef Int
jitCounter = unsafePerformIO (newIORef 0)
{-# NOINLINE jitCounter #-}

enableJIT :: IO ()
enableJIT = setJitHook (Just jitHook)

disableJIT :: IO ()
disableJIT = setJitHook Nothing

isJitEnabled :: IO Bool
isJitEnabled = return True

readDumpMode :: IO DumpMode
readDumpMode = do
  e <- lookupEnv "RASK_JIT_DUMP"
  return (case e of
            Nothing -> NoDump
            Just s | null s || s == "1" -> DumpAt (".raskell-cache" </> "jit")
                   | otherwise -> DumpAt s)

jitHook :: Int -> Code -> [Value] -> IO (Maybe Value)
jitHook idx code args = do
  dbg <- lookupEnv "RASKELL_JIT_DEBUG"
  dump <- readDumpMode
  case dbg of
    Just _ -> do
      (res, rep) <- jitRun idx code args dump
      hPutStrLn stderr (formatDebugLine code args (jittableReason idx code) rep)
      return res
    Nothing -> do
      (res, _) <- jitRun idx code args dump
      return res

jitRun :: Int -> Code -> [Value] -> DumpMode -> IO (Maybe Value, JitReport)
jitRun idx code args dump =
  case traverse asInt args of
    Just ns
      | length ns == codeArity code -> do
          cache <- readIORef jitCache
          case Map.lookup key cache of
            Just entry -> do
              r <- runNative entry ns
              return (r, JitReport "hit" "")
            Nothing -> do
              let selfIdx = selfIndex key
              (entry, info) <- if jittable selfIdx code
                                 then compileToNative key code dump
                                 else return (Nothing, CompileInfo "skipped" 0)
              modifyIORef' jitCache (Map.insert key entry)
              r <- runNative entry ns
              return (r, JitReport "miss" (statusText info))
    _ -> return (Nothing, JitReport "n/a" "")
  where
    key = cacheKey idx code
    asInt (VInt n) = Just n
    asInt _ = Nothing
    runNative Nothing _ = return Nothing
    runNative (Just fn) ns = do
      r <- withArray ns (\arr -> mkNative fn (fromIntegral (length ns)) arr)
      return (Just (VInt r))

getJitted :: String -> Code -> IO (Maybe NativeFn)
getJitted key code = do
  cache <- readIORef jitCache
  case Map.lookup key cache of
    Just entry -> return entry
    Nothing -> do
      let selfIdx = selfIndex key
      entry <- if jittable selfIdx code
                 then fmap fst (compileToNative key code NoDump)
                 else return Nothing
      modifyIORef' jitCache (Map.insert key entry)
      return entry

statusText :: CompileInfo -> String
statusText info = case ciStatus info of
  "compiled" -> msText (ciMs info)
  "skipped" -> "n/a"
  _ -> "failed"

diffMs :: POSIXTime -> POSIXTime -> Double
diffMs a b = realToFrac (a - b) * 1000.0 :: Double

msText :: Double -> String
msText ms = show (fromIntegral (round (ms * 10.0)) / 10.0 :: Double)

formatDebugLine :: Code -> [Value] -> Maybe String -> JitReport -> String
formatDebugLine code args mreason rep =
  "jit: " ++ codeName code
    ++ " argc=" ++ show (length args)
    ++ " arity=" ++ show (codeArity code)
    ++ " instrs=" ++ show (length (elems (codeInstrs code)))
    ++ " captures=" ++ show (codeNCaptures code)
    ++ " jittable=" ++ jittableText mreason
    ++ " cache=" ++ jrCache rep
    ++ timePart
  where
    jittableText Nothing = "yes"
    jittableText (Just r) = "no(" ++ r ++ ")"
    timePart = if null (jrTime rep) then "" else " compile+load=" ++ jrTime rep

cacheKey :: Int -> Code -> String
cacheKey idx code = show idx ++ ":" ++ codeName code ++ ":" ++ show (length (elems (codeInstrs code)))

selfIndex :: String -> Int
selfIndex key =
  case reads (takeWhile (/= ':') key) of
    ((n, _) : _) -> n
    [] -> -1

jittable :: Int -> Code -> Bool
jittable selfIdx code = isNothing (jittableReason selfIdx code)

jittableReason :: Int -> Code -> Maybe String
jittableReason idx code
  | codeNCaptures code > 0 = Just ("captures>0(" ++ show (codeNCaptures code) ++ ")")
  | codeArity code > 8 = Just ("arity>8(" ++ show (codeArity code) ++ ")")
  | otherwise =
      case listToMaybe [ (pc, i) | (pc, i) <- zip [0 :: Int ..] (elems (codeInstrs code)), not (supportedInstr idx (codeArity code) i) ] of
        Just (pc, i) -> Just (show i ++ "@pc" ++ show pc)
        Nothing -> Nothing

supportedInstr :: Int -> Int -> Instr -> Bool
supportedInstr selfIdx arity i =
  case i of
    IPushFunc n -> n == selfIdx
    ICall n -> n == arity
    ITailCall _ -> False
    IPushInt _ -> True
    IPushNil -> True
    IPushBool _ -> True
    ILoadLocal _ -> True
    IStoreLocal _ -> True
    IAdd -> True
    ISub -> True
    IMul -> True
    INeg -> True
    IEq -> True
    INe -> True
    ILt -> True
    IGt -> True
    ILe -> True
    IGe -> True
    IJump _ -> True
    IJumpIfFalse _ -> True
    IJumpIfTrue _ -> True
    ILabel _ -> True
    IReturn -> True
    IPop -> True
    IDup -> True
    ISwap -> True
    ILoadLocalRef _ -> True
    IDeref -> True
    IMakeCellLocal _ -> True
    _ -> False

emitC :: Int -> Code -> String
emitC selfIdx code = unlines $
  [ "#include <stdint.h>"
  , ""
  , "int64_t jit_fn(int64_t nargs, int64_t* args) {"
  , "  int64_t locals[" ++ show nlocals ++ "];"
  , "  int64_t stack[" ++ show stackSize ++ "];"
  , "  int sp = 0;"
  , "  int64_t a, b;"
  , "  (void)a; (void)b; (void)nargs;"
  , "  for (int i = 0; i < " ++ show nlocals ++ "; i++) locals[i] = (i < nargs) ? args[i] : 0;"
  ] ++ concatMap (\(pc, i) -> ("L" ++ show pc ++ ":;") : emitInstr selfIdx code i) (zip [0 ..] (elems (codeInstrs code))) ++
  [ "  return 0;"
  , "}"
  ]
  where
    nlocals = max 1 (codeNLocals code)
    stackSize = max 16 (2 * length (elems (codeInstrs code)) + codeArity code)

emitInstr :: Int -> Code -> Instr -> [String]
emitInstr selfIdx code i =
  case i of
    IPushFunc n -> ["  stack[sp++] = " ++ show (negate (n + 1)) ++ "LL;"]
    ICall n ->
      [ "  { int64_t cargs[" ++ show (max 1 n) ++ "];"
      , "    for (int k = " ++ show (n - 1) ++ "; k >= 0; k--) cargs[k] = stack[--sp];"
      , "    int64_t callee = stack[--sp];"
      , "    if (callee != " ++ show (negate (selfIdx + 1)) ++ "LL) return 0;"
      , "    stack[sp++] = jit_fn(" ++ show n ++ ", cargs); }"
      ]
    IPushInt n -> ["  stack[sp++] = " ++ show n ++ "LL;"]
    IPushNil -> ["  stack[sp++] = 0;"]
    IPushBool b -> ["  stack[sp++] = " ++ (if b then "1" else "0") ++ ";"]
    ILoadLocal idx -> ["  stack[sp++] = locals[" ++ show idx ++ "];"]
    IStoreLocal idx -> ["  locals[" ++ show idx ++ "] = stack[--sp];"]
    IAdd -> binOp "+"
    ISub -> binOp "-"
    IMul -> binOp "*"
    INeg -> ["  stack[sp-1] = -stack[sp-1];"]
    IEq -> cmpOp "=="
    INe -> cmpOp "!="
    ILt -> cmpOp "<"
    IGt -> cmpOp ">"
    ILe -> cmpOp "<="
    IGe -> cmpOp ">="
    IJump l -> ["  goto L" ++ show l ++ ";"]
    IJumpIfFalse l -> ["  if (!stack[--sp]) goto L" ++ show l ++ ";"]
    IJumpIfTrue l -> ["  if (stack[--sp]) goto L" ++ show l ++ ";"]
    ILabel l -> ["L" ++ show l ++ ":;"]
    IReturn -> ["  return stack[--sp];"]
    IPop -> ["  sp--;"]
    IDup -> ["  stack[sp] = stack[sp-1]; sp++;"]
    ISwap -> ["  a = stack[sp-1]; stack[sp-1] = stack[sp-2]; stack[sp-2] = a;"]
    ILoadLocalRef idx -> ["  stack[sp++] = locals[" ++ show idx ++ "];"]
    IDeref -> []
    IMakeCellLocal idx -> ["  locals[" ++ show idx ++ "] = 0;"]
    _ -> ["  return 0;"]
  where
    binOp op = ["  b = stack[--sp]; a = stack[--sp]; stack[sp++] = a " ++ op ++ " b;"]
    cmpOp op = ["  b = stack[--sp]; a = stack[--sp]; stack[sp++] = (a " ++ op ++ " b) ? 1 : 0;"]

jitDisasmOf :: Code -> String
jitDisasmOf code = disassemble Map.empty 0 code

compileToNative :: String -> Code -> DumpMode -> IO (Maybe NativeFn, CompileInfo)
compileToNative key code dump = do
  n <- atomicModifyIORef' jitCounter (\k -> (k + 1, k))
  t0 <- getPOSIXTime
  r <- catch
    (compileAttempt key code dump n t0)
    (\ (_ :: SomeException) -> do
        t1 <- getPOSIXTime
        let ms = diffMs t1 t0
        writeDumpLog dump key code n "yes" "exception" "exception" ms
        return (Nothing, CompileInfo "exception" ms))
  return r

compileAttempt :: String -> Code -> DumpMode -> Int -> POSIXTime -> IO (Maybe NativeFn, CompileInfo)
compileAttempt key code dump n t0 = do
  tmpDir <- getTemporaryDirectory
  let safeKey = sanitize key
      base = "jit_" ++ show n ++ "_" ++ sanitize (codeName code)
      soFile = tmpDir </> ("raskell_jit_" ++ safeKey ++ "_" ++ show n ++ ".so")
      cFile = case dump of
                DumpAt dir -> dir </> (base ++ ".c")
                NoDump -> tmpDir </> ("raskell_jit_" ++ safeKey ++ "_" ++ show n ++ ".c")
  case dump of
    DumpAt dir -> createDirectoryIfMissing True dir
    NoDump -> return ()
  writeFile cFile (emitC (selfIndex key) code)
  exitCode <- rawSystem "clang" ["-O2", "-shared", "-fPIC", "-o", soFile, cFile]
  t1 <- getPOSIXTime
  let ms = diffMs t1 t0
  case exitCode of
    ExitSuccess -> do
      writeDumpDis dump base code
      dl <- dlopen soFile [RTLD_NOW, RTLD_LOCAL]
      fn <- dlsym dl "jit_fn"
      writeDumpLog dump key code n "yes" (clangText exitCode) "ok" ms
      return (Just fn, CompileInfo "compiled" ms)
    _ -> do
      writeDumpLog dump key code n "yes" (clangText exitCode) "not-attempted" ms
      return (Nothing, CompileInfo "failed" ms)

clangText :: ExitCode -> String
clangText ExitSuccess = "0"
clangText (ExitFailure c) = show c

writeDumpDis :: DumpMode -> String -> Code -> IO ()
writeDumpDis (DumpAt dir) base code = do
  createDirectoryIfMissing True dir
  writeFile (dir </> (base ++ ".dis")) (jitDisasmOf code)
writeDumpDis NoDump _ _ = return ()

writeDumpLog :: DumpMode -> String -> Code -> Int -> String -> String -> String -> Double -> IO ()
writeDumpLog NoDump _ _ _ _ _ _ _ = return ()
writeDumpLog (DumpAt dir) key code n verdict clang dl ms = do
  createDirectoryIfMissing True dir
  writeFile (dir </> ("jit_" ++ show n ++ "_" ++ sanitize (codeName code) ++ ".log")) logText
  where
    logText = unlines
      [ "key=" ++ key
      , "name=" ++ codeName code
      , "jittable=" ++ verdict
      , "clang=" ++ clang
      , "dlopen=" ++ dl
      , "compile+load-ms=" ++ msText ms
      ]

safeChar :: Char -> Bool
safeChar c = isAsciiUpper c || isAsciiLower c || isDigit c

sanitize :: String -> String
sanitize = map (\c -> if safeChar c then c else '_')