module JIT.JIT where

import VM.VM
import Control.Exception (SomeException, catch)
import Data.Array (elems)
import Data.IORef (IORef, atomicModifyIORef', newIORef, modifyIORef', readIORef)
import Data.Int (Int64)
import Data.Map (Map)
import qualified Data.Map as Map
import Foreign.C (CInt (..))
import Foreign.Ptr (FunPtr, Ptr)
import Foreign.Marshal.Array (withArray)
import System.Directory (getTemporaryDirectory)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.DynamicLinker (dlopen, dlsym, RTLDFlags (RTLD_NOW, RTLD_LOCAL))
import System.Process (rawSystem)

type NativeFn = FunPtr (CInt -> Ptr Int64 -> IO Int64)

foreign import ccall "dynamic"
  mkNative :: NativeFn -> CInt -> Ptr Int64 -> IO Int64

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

jitHook :: Int -> Code -> [Value] -> IO (Maybe Value)
jitHook idx code args = do
  dbg <- lookupEnv "RASKELL_JIT_DEBUG"
  case dbg of
    Just _ -> hPutStrLn stderr ("jit: " ++ codeName code ++ " argc=" ++ show (length args) ++ " captures=" ++ show (codeNCaptures code) ++ " jittable=" ++ show (jittable idx code))
    Nothing -> return ()
  jitHookBody idx code args

jitHookBody :: Int -> Code -> [Value] -> IO (Maybe Value)
jitHookBody idx code args =
  case traverse asInt args of
    Just ns
      | length ns == codeArity code -> do
          mfn <- getJitted (cacheKey idx code) code
          case mfn of
            Just fn -> do
              r <- withArray ns (\arr -> mkNative fn (fromIntegral (length ns)) arr)
              return (Just (VInt r))
            Nothing -> return Nothing
    _ -> return Nothing
  where
    asInt (VInt n) = Just n
    asInt _ = Nothing

cacheKey :: Int -> Code -> String
cacheKey idx code = show idx ++ ":" ++ codeName code ++ ":" ++ show (length (elems (codeInstrs code)))

getJitted :: String -> Code -> IO (Maybe NativeFn)
getJitted key code = do
  cache <- readIORef jitCache
  case Map.lookup key cache of
    Just entry -> return entry
    Nothing -> do
      let selfIdx = selfIndex key
      entry <- if jittable selfIdx code then compileToNative key code else return Nothing
      modifyIORef' jitCache (Map.insert key entry)
      return entry

selfIndex :: String -> Int
selfIndex key =
  case reads (takeWhile (/= ':') key) of
    ((n, _) : _) -> n
    [] -> -1

jittable :: Int -> Code -> Bool
jittable selfIdx code =
  codeNCaptures code == 0
  && codeArity code <= 8
  && all (supportedInstr selfIdx (codeArity code)) (elems (codeInstrs code))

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

compileToNative :: String -> Code -> IO (Maybe NativeFn)
compileToNative key code =
  catch
    (do
       n <- atomicModifyIORef' jitCounter (\k -> (k + 1, k))
       tmpDir <- getTemporaryDirectory
       let safeKey = map (\ c -> if c `elem` ['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] then c else '_') key
           cFile = tmpDir </> ("raskell_jit_" ++ safeKey ++ "_" ++ show n ++ ".c")
           soFile = tmpDir </> ("raskell_jit_" ++ safeKey ++ "_" ++ show n ++ ".so")
       writeFile cFile (emitC (selfIndex key) code)
       exitCode <- rawSystem "clang" ["-O2", "-shared", "-fPIC", "-o", soFile, cFile]
       case exitCode of
         ExitSuccess -> do
           dl <- dlopen soFile [RTLD_NOW, RTLD_LOCAL]
           fn <- dlsym dl "jit_fn"
           return (Just fn)
         _ -> return Nothing)
    (\ (_ :: SomeException) -> return Nothing)