module VM.VM where

import Control.Exception (Exception, SomeException, catch, throwIO)
import Control.Monad (forM_, when, unless)
import Data.Array (Array, array, bounds, elems, listArray, (!))
import Data.Array.IO (IOArray, newListArray)
import Data.Array.Base (unsafeRead, unsafeWrite)
import Data.Bits ((.&.), complement, shiftL, shiftR, shiftR, xor)
import Data.Char (chr, digitToInt, isAlphaNum, isDigit, isHexDigit, isLower, isSpace, isUpper, ord, toLower, toUpper)
import Data.Int (Int64)
import Data.IORef (IORef, newIORef, readIORef, writeIORef, atomicModifyIORef', modifyIORef')
import Data.List (intercalate, isInfixOf, isPrefixOf, isSuffixOf, sort, sortBy)
import Numeric (showEFloat, showFFloat, showHex, showOct)
import Data.Ord (comparing)
import qualified Data.Map as Map
import System.CPUTime (getCPUTime)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.Directory (doesFileExist, listDirectory, removeFile, getFileSize)
import System.Process (rawSystem, readProcessWithExitCode)
import Uring.Uring (ioUringAvailable)
import HTTP.HTTP (HTTPResponse (..), httpGet, httpPost, httpRequest)
import SQLite.SQLite (SQLValue (..), openDB, closeDB, execSQL, querySQL)
import Net.Net (sha256Hex, base64Encode, base64Decode, randomBytesIO, Conn, openConn, sendConn, recvConn, closeConn)
import System.IO (hFlush, isEOF, stdin, stdout, stderr, Handle, openFile, IOMode (..), hClose, hSeek, SeekMode (..), hIsEOF, hIsOpen, hPutStrLn)
import Foreign.Ptr (Ptr, FunPtr, castFunPtr, ptrToWordPtr, nullPtr)
import Foreign.C (CChar, peekCString, newCString)
import Foreign.Ptr (IntPtr, intPtrToPtr, ptrToIntPtr)
import Foreign.Marshal.Alloc (mallocBytes, free)
import System.Posix.DynamicLinker (dlopen, dlsym, dlclose, DL, RTLDFlags (..))
import Data.Word (Word8)
import System.IO.Unsafe (unsafePerformIO)
import Control.Concurrent (forkIO, threadDelay, MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Chan (Chan, newChan, writeChan, readChan)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Binary.Put
import Data.Binary.Get
import GHC.Float (castDoubleToWord64, castWord64ToDouble)

data Value
  = VInt !Int64
  | VFloat !Double
  | VBool !Bool
  | VStr !String
  | VSym !String
  | VList [Value]
  | VDict [(Value, Value)]
  | VFunc !Int [Value]
  | VBuiltin !Int
  | VPartial !Int [Value]
  | VObject (IORef [(String, Value)]) Value
  | VCell (IORef Value)
  | VNil

instance Show Value where
  show = inspectVal

data VMError = VMError String deriving (Show)

instance Exception VMError

{-# NOINLINE envTracesOn #-}
envTracesOn :: Bool
envTracesOn = unsafePerformIO (fmap (maybe False (/= "0")) (lookupEnv "RASK_TRACES"))

{-# NOINLINE traceOnRef #-}
traceOnRef :: IORef Bool
traceOnRef = unsafePerformIO (newIORef envTracesOn)

{-# NOINLINE callHistRef #-}
callHistRef :: IORef [String]
callHistRef = unsafePerformIO (newIORef [])

setVMTraces :: Bool -> IO ()
setVMTraces b = writeIORef traceOnRef b

tracesEnabled :: IO Bool
tracesEnabled = readIORef traceOnRef

throwVM :: String -> IO a
throwVM msg = do
  on <- readIORef traceOnRef
  if on
    then printTraceHistory >> throwIO (VMError msg)
    else throwIO (VMError msg)

throwVMAt :: Code -> Int -> String -> IO a
throwVMAt code pc msg = throwVMCtx (Just (codeName code ++ "@pc" ++ show pc)) msg

throwVMCtx :: Maybe String -> String -> IO a
throwVMCtx mctx msg = do
  on <- readIORef traceOnRef
  if on
    then do
      printTraceHistory
      throwIO (VMError (ctxPrefix mctx ++ msg))
    else throwIO (VMError msg)

ctxPrefix :: Maybe String -> String
ctxPrefix Nothing = ""
ctxPrefix (Just c) = c ++ ": "

printTraceHistory :: IO ()
printTraceHistory = do
  hs <- readIORef callHistRef
  let kept = reverse (take 32 hs)
      older = length hs - length kept
      body = if null kept
               then "<none>"
               else intercalate " > " kept ++ (if older > 0 then " (+" ++ show older ++ " older)" else "")
  hPutStrLn stderr ("call history: " ++ body)
  hFlush stderr

pushTraceFrame :: VMState -> String -> IO ()
pushTraceFrame st name = when (vmTraceOn st) (modifyIORef' callHistRef (name :))

popTraceFrame :: VMState -> IO ()
popTraceFrame st = when (vmTraceOn st) (modifyIORef' callHistRef popOne)

switchTraceFrame :: VMState -> String -> IO ()
switchTraceFrame st name = when (vmTraceOn st) (modifyIORef' callHistRef (\ hs -> name : popOne hs))

popOne :: [a] -> [a]
popOne [] = []
popOne (_ : xs) = xs

valueEq :: Value -> Value -> Bool
valueEq (VInt a) (VInt b) = a == b
valueEq (VInt a) (VFloat b) = fromIntegral a == b
valueEq (VFloat a) (VInt b) = a == fromIntegral b
valueEq (VFloat a) (VFloat b) = a == b
valueEq (VBool a) (VBool b) = a == b
valueEq (VStr a) (VStr b) = a == b
valueEq (VSym a) (VSym b) = a == b
valueEq (VStr a) (VSym b) = a == b
valueEq (VSym a) (VStr b) = a == b
valueEq (VList a) (VList b) = length a == length b && and (zipWith valueEq a b)
valueEq (VDict a) (VDict b) =
  length a == length b && all (\ (k, v) -> case dictLookup k b of Just v2 -> valueEq v v2; Nothing -> False) a
valueEq (VFunc a ca) (VFunc b cb) = a == b && length ca == length cb && and (zipWith valueEq ca cb)
valueEq (VBuiltin a) (VBuiltin b) = a == b
valueEq (VPartial a ca) (VPartial b cb) = a == b && length ca == length cb && and (zipWith valueEq ca cb)
valueEq (VObject a ca) (VObject b cb) = a == b && valueEq ca cb
valueEq VNil VNil = True
valueEq _ _ = False

truthy :: Value -> Bool
truthy (VBool False) = False
truthy VNil = False
truthy _ = True

typeName :: Value -> String
typeName (VInt _) = "Int"
typeName (VFloat _) = "Float"
typeName (VBool _) = "Bool"
typeName (VStr _) = "String"
typeName (VSym _) = "Symbol"
typeName (VList _) = "List"
typeName (VDict _) = "Dict"
typeName (VFunc _ _) = "Function"
typeName (VBuiltin _) = "Function"
typeName (VPartial _ _) = "Function"
typeName (VObject _ cls) = classDisplayName cls
typeName (VCell _) = "Cell"
typeName VNil = "Nil"

classDisplayName :: Value -> String
classDisplayName (VDict xs) =
  case dictLookup (VSym "__name") xs of
    Just (VStr n) -> n
    Just (VSym n) -> n
    _ -> "Object"
classDisplayName _ = "Object"

displayVal :: Value -> String
displayVal (VStr s) = s
displayVal (VSym s) = s
displayVal v = inspectVal v

inspectVal :: Value -> String
inspectVal (VInt n) = show n
inspectVal (VFloat d) = show d
inspectVal (VBool b) = if b then "true" else "false"
inspectVal (VStr s) = show s
inspectVal (VSym s) = ":" ++ s
inspectVal (VList xs) = "[" ++ intercalate ", " (map inspectVal xs) ++ "]"
inspectVal (VDict xs) = "{" ++ intercalate ", " (map (\ (k, v) -> inspectVal k ++ "=>" ++ inspectVal v) xs) ++ "}"
inspectVal (VFunc i _) = "<func " ++ show i ++ ">"
inspectVal (VBuiltin i) = "<builtin " ++ builtinName i ++ ">"
inspectVal (VPartial i args) = "<partial " ++ builtinName i ++ " " ++ show (length args) ++ ">"
inspectVal (VObject _ cls) = "<" ++ classDisplayName cls ++ " object>"
inspectVal (VCell _) = "<cell>"
inspectVal VNil = "nil"

floatVal :: Double -> Value
floatVal d
  | isNaN d = VFloat d
  | isInfinite d = VFloat d
  | otherwise = VFloat d

toNumDouble :: Value -> IO Double
toNumDouble (VInt n) = return (fromIntegral n)
toNumDouble (VFloat d) = return d
toNumDouble v = throwVM ("expected number, got " ++ typeName v)

toNumInt :: Value -> IO Int64
toNumInt (VInt n) = return n
toNumInt (VFloat d)
  | isNaN d || isInfinite d = throwVM "cannot convert NaN or Infinity to Int"
  | otherwise = return (round d)
toNumInt v = throwVM ("expected number, got " ++ typeName v)

isIntVal :: Value -> Bool
isIntVal (VInt _) = True
isIntVal _ = False

numArith :: Value -> Value -> (Int64 -> Int64 -> Value) -> (Double -> Double -> Value) -> (String -> IO Value) -> IO Value
numArith a b iop fop err =
  case (a, b) of
    (VInt x, VInt y) -> return (iop x y)
    _ -> do
      dx <- numOrErr a
      dy <- numOrErr b
      case dx of
        Just x -> case dy of
                    Just y -> return (fop x y)
                    Nothing -> err "number"
        Nothing -> err "number"
  where
    numOrErr (VInt n) = return (Just (fromIntegral n))
    numOrErr (VFloat d) = return (Just d)
    numOrErr _ = return Nothing

opAdd :: Value -> Value -> IO Value
opAdd (VStr a) (VStr b) = return (VStr (a ++ b))
opAdd (VList a) (VList b) = return (VList (a ++ b))
opAdd (VStr a) b = return (VStr (a ++ displayVal b))
opAdd a (VStr b) = return (VStr (displayVal a ++ b))
opAdd a b = numArith a b (\ x y -> VInt (x + y)) (\ x y -> VFloat (x + y)) (\ _ -> throwVM ("undefined + for " ++ typeName a ++ " and " ++ typeName b))

opSub :: Value -> Value -> IO Value
opSub a b = numArith a b (\ x y -> VInt (x - y)) (\ x y -> VFloat (x - y)) (\ _ -> throwVM ("undefined - for " ++ typeName a ++ " and " ++ typeName b))

opMul :: Value -> Value -> IO Value
opMul (VStr s) (VInt n) = return (VStr (concat (replicate (fromIntegral (max 0 n)) s)))
opMul (VInt n) (VStr s) = return (VStr (concat (replicate (fromIntegral (max 0 n)) s)))
opMul a b = numArith a b (\ x y -> VInt (x * y)) (\ x y -> VFloat (x * y)) (\ _ -> throwVM ("undefined * for " ++ typeName a ++ " and " ++ typeName b))

opDiv :: Value -> Value -> IO Value
opDiv a b =
  case (a, b) of
    (VInt _, VInt 0) -> throwVM "division by zero"
    (VInt x, VInt (-1)) | x == minBound -> return (VInt minBound)
    (VFloat _, VFloat 0) -> return (VFloat (0 / 0))
    _ -> numArith a b (\ x y -> if y == 0 then VInt 0 else VInt (x `div` y)) (\ x y -> VFloat (x / y)) (\ _ -> throwVM ("undefined / for " ++ typeName a ++ " and " ++ typeName b))

opMod :: Value -> Value -> IO Value
opMod a b =
  case (a, b) of
    (VInt _, VInt 0) -> throwVM "division by zero"
    (VInt x, VInt (-1)) | x == minBound -> return (VInt 0)
    (VFloat _, VFloat 0) -> return (VFloat (0 / 0))
    _ -> numArith a b (\ x y -> VInt (x `mod` y)) (\ x y -> VFloat (x - y * fromIntegral (truncate (x / y)))) (\ _ -> throwVM ("undefined % for " ++ typeName a ++ " and " ++ typeName b))

opPow :: Value -> Value -> IO Value
opPow a b =
  case (a, b) of
    (VInt x, VInt y)
      | y >= 0 -> return (VInt (x ^ fromIntegral y))
      | otherwise -> return (VFloat (fromIntegral x ** fromIntegral y))
    _ -> do
      dx <- toNumDouble a
      dy <- toNumDouble b
      return (VFloat (dx ** dy))



opBitAnd :: Value -> Value -> IO Value
opBitAnd (VInt a) (VInt b) = return (VInt (a .&. b))
opBitAnd a b = throwVM ("undefined & for " ++ typeName a ++ " and " ++ typeName b)

opBitXor :: Value -> Value -> IO Value
opBitXor (VInt a) (VInt b) = return (VInt (a `xor` b))
opBitXor a b = throwVM ("undefined ^ for " ++ typeName a ++ " and " ++ typeName b)

opShiftR :: Value -> Value -> IO Value
opShiftR (VInt a) (VInt b) = return (VInt (a `shiftR` fromIntegral (max 0 (min 63 b))))
opShiftR a b = throwVM ("undefined >> for " ++ typeName a ++ " and " ++ typeName b)

opBnot :: Value -> IO Value
opBnot (VInt a) = return (VInt (complement a))
opBnot v = throwVM ("undefined ~ for " ++ typeName v)

iterateAll :: Value -> Value
iterateAll (VList xs) = VList xs
iterateAll (VStr s) = VList (map (VStr . (: [])) s)
iterateAll (VDict kvs) = VList [VList [k, v] | (k, v) <- kvs]
iterateAll VNil = VList []
iterateAll v = VList [v]

sliceValue :: Value -> Value -> Value -> IO Value
sliceValue coll loV hiV = do
  lo <- clampLo loV
  hi <- clampHi hiV len
  case coll of
    VList xs -> return (VList (take (hi - lo + 1) (drop lo xs)))
    VStr str -> return (VStr (take (hi - lo + 1) (drop lo str)))
    VNil -> return (VList [])
    _ -> throwVM "slice expects a list or string"
  where
    len = case coll of
            VList xs -> length xs
            VStr str -> length str
            _ -> 0
    clampLo v = case v of
                  VInt n -> return (max 0 (min (max 0 len) (fromIntegral n)))
                  _ -> throwVM "slice expects integer bounds"
    clampHi v l = case v of
                    VInt n -> return (if n < 0 then l - 1 else min (l - 1) (fromIntegral n))
                    _ -> throwVM "slice expects integer bounds"

sprintfRun :: String -> [Value] -> String
sprintfRun fmt vals = go fmt vals
  where
    go [] _ = []
    go ('%' : rest) vs =
      case rest of
        ('%' : r) -> '%' : go r vs
        _ ->
          let (flags, r1) = span (`elem` "-0") rest
              (widthDg, r2) = span isDigit r1
              (mprec, r3) = case r2 of
                              ('.' : r) -> let (p, rr) = span isDigit r in (Just (max 0 (read p :: Int)), rr)
                              _ -> (Nothing, r2)
          in case r3 of
               (spec : r4) ->
                 let (v, vs') = case vs of
                                  (x : xs) -> (x, xs)
                                  [] -> (VStr "", [])
                 in formatOne (flags, readW widthDg, mprec, spec) v ++ go r4 vs'
               [] -> "%"
    go (c : rest) vs = c : go rest vs
    readW w = if null w then Nothing else Just (read w :: Int)
    formatOne (flags, mw, mprec, spec) v =
      let left = '-' `elem` flags
          zero = '0' `elem` flags
          w = fromMaybeD 0 mw
          prec = case mprec of
                   Just p -> p
                   Nothing -> 6
          body = case spec of
                   'd' -> show (toInt v)
                   'i' -> show (toInt v)
                   'u' -> show (toInt v)
                   's' -> displayVal v
                   'f' -> formatFixed prec (toDouble v)
                   'F' -> formatFixed prec (toDouble v)
                   'e' -> showEFloat (Just prec) (toDouble v) ""
                   'E' -> map toUpper (showEFloat (Just prec) (toDouble v) "")
                   'g' -> showGDouble (toDouble v)
                   'G' -> map toUpper (showGDouble (toDouble v))
                   'x' -> showHex (toInt v) ""
                   'X' -> map toUpper (showHex (toInt v) "")
                   'o' -> showOct (toInt v) ""
                   'c' -> [chr (fromIntegral (toInt v))]
                   other -> ['%', other]
      in padTo left zero w body
    formatFixed p x =
      let pow10 = 10.0 ^^ (fromIntegral p)
          scaled = x * pow10
          r = round scaled
          sign = if r < 0 || (r == 0 && (x < 0 || (x == 0 && 1 / x < 0))) then "-" else ""
          ar = abs r
          ip = ar `div` (10 ^ p)
          fp = ar `mod` (10 ^ p)
          fpStr = replicate (p - length (show fp)) '0' ++ show fp
      in sign ++ show ip ++ (if p > 0 then "." ++ fpStr else "")
    padTo left zero w body
      | length body >= w = body
      | left = body ++ replicate (w - length body) ' '
      | zero && not (null body) && (head body == '-' || head body == '+') =
          head body : replicate (w - length body) '0' ++ tail body
      | zero = replicate (w - length body) '0' ++ body
      | otherwise = replicate (w - length body) ' ' ++ body
    toInt v = case v of
      VInt n -> n
      VFloat d -> round d
      VBool b -> if b then 1 else 0
      _ -> 0
    toDouble v = case v of
      VInt n -> fromIntegral n
      VFloat d -> d
      _ -> 0
    showGDouble d
      | d == 0 = "0.0"
      | abs d >= 0.0001 && abs d < 1e7 = showFFloat Nothing d ""
      | otherwise = showEFloat Nothing d ""

fromMaybeD :: Int -> Maybe Int -> Int
fromMaybeD d m = case m of
  Just x -> x
  Nothing -> d

intOfBase :: String -> Int64 -> IO Value
intOfBase str base
  | base < 2 || base > 36 = throwVM "int_of_base expects a base between 2 and 36"
  | otherwise = do
      let (sign, rest) = case str of
                           ('-' : r) -> (-1, r)
                           ('+' : r) -> (1, r)
                           _ -> (1, str)
          ds = map digitVal rest
          digitVal c
            | isDigit c = digitToInt c
            | isHexDigit c = 10 + (ord (toUpper c) - ord 'A')
            | otherwise = -1
          valid = all (\ d -> d >= 0 && d < fromIntegral base) ds
      if not valid || null ds
        then throwVM ("int_of_base: invalid digits for base " ++ show base)
        else return (VInt (sign * foldl (\ acc d -> acc * base + fromIntegral d) 0 ds))

toSBase :: Int64 -> Int64 -> IO Value
toSBase n base
  | base < 2 || base > 36 = throwVM "to_s_base expects a base between 2 and 36"
  | otherwise = return (VStr (baseDigits n base))
  where
    digitChars = "0123456789abcdefghijklmnopqrstuvwxyz"
    baseDigits v b
      | v == 0 = "0"
      | v < 0 = '-' : baseDigitsPos (negate v) b
      | otherwise = baseDigitsPos v b
    baseDigitsPos v b =
      let digit = digitChars !! fromIntegral (v `mod` b)
          rest = v `div` b
      in if rest == 0 then [digit] else baseDigitsPos rest b ++ [digit]

opConcat :: Value -> Value -> IO Value
opConcat (VInt a) (VInt b) = return (VInt (a `shiftL` fromIntegral (max 0 (min 62 b))))
opConcat (VStr a) (VStr b) = return (VStr (a ++ b))
opConcat (VList a) (VList b) = return (VList (a ++ b))
opConcat (VList a) b = return (VList (a ++ [b]))
opConcat a b = throwVM ("undefined ++ for " ++ typeName a ++ " and " ++ typeName b)

opCons :: Value -> Value -> IO Value
opCons x (VList xs) = return (VList (x : xs))
opCons x (VStr s) = return (VStr (displayVal x ++ s))
opCons _ b = throwVM ("undefined : for List/String and " ++ typeName b)

valueOrd :: Value -> Value -> Ordering
valueOrd (VInt a) (VInt b) = compare a b
valueOrd (VInt a) (VFloat b) = compare (fromIntegral a :: Double) b
valueOrd (VFloat a) (VInt b) = compare a (fromIntegral b :: Double)
valueOrd (VFloat a) (VFloat b) = compare a b
valueOrd (VStr a) (VStr b) = compare a b
valueOrd (VSym a) (VSym b) = compare a b
valueOrd (VBool a) (VBool b) = compare a b
valueOrd (VList a) (VList b) = compareValueLists a b
valueOrd a b = compare (typeName a) (typeName b)

compareValueLists :: [Value] -> [Value] -> Ordering
compareValueLists [] [] = EQ
compareValueLists [] _ = LT
compareValueLists _ [] = GT
compareValueLists (x : xs) (y : ys) =
  case valueOrd x y of
    EQ -> compareValueLists xs ys
    o -> o

opCmp :: String -> Value -> Value -> IO Value
opCmp op a b = return (VBool (applyCmp op (valueOrd a b)))
  where
    applyCmp "<" LT = True
    applyCmp "<" _ = False
    applyCmp ">" GT = True
    applyCmp ">" _ = False
    applyCmp "<=" o = o /= GT
    applyCmp ">=" o = o /= LT
    applyCmp _ _ = False

dictLookup :: Value -> [(Value, Value)] -> Maybe Value
dictLookup _ [] = Nothing
dictLookup k ((k2, v) : rest)
  | valueEq k k2 = Just v
  | otherwise = dictLookup k rest

dictStore :: Value -> Value -> [(Value, Value)] -> [(Value, Value)]
dictStore k v [] = [(k, v)]
dictStore k v ((k2, v2) : rest)
  | valueEq k k2 = (k, v) : rest
  | otherwise = (k2, v2) : dictStore k v rest

splitOn :: String -> String -> [String]
splitOn sep s = go s
  where
    go str
      | sep `isPrefixOf` str = "" : go (drop (length sep) str)
      | null str = [""]
      | otherwise =
          case go (tail str) of
            [] -> [[head str]]
            (x : xs) -> (head str : x) : xs

splitWs :: String -> [String]
splitWs = words

data Instr
  = IPushInt Int64
  | IPushFloat Double
  | IPushStr String
  | IPushSym String
  | IPushBool Bool
  | IPushNil
  | ILoadLocal Int
  | ILoadLocalRef Int
  | ILoadCapture Int
  | ILoadCaptureRef Int
  | ILoadGlobal Int
  | IStoreLocal Int
  | IStoreCapture Int
  | IStoreGlobal Int
  | IPushFunc Int
  | IPushBuiltin Int
  | IPushClosure Int Int
  | ICall Int
  | ITailCall Int
  | IReturn
  | IPop
  | IDup
  | ISwap
  | IJump Int
  | IJumpIfFalse Int
  | IJumpIfTrue Int
  | ILabel Int
  | IAdd
  | ISub
  | IMul
  | IDiv
  | IMod
  | IPow
  | IConcat
  | ICons
  | INeg
  | INot
  | IEq
  | INe
  | ILt
  | IGt
  | ILe
  | IGe
  | IMakeList Int
  | IMakeDict Int
  | IIndex
  | IStoreIndex
  | IHead
  | ITail
  | ILength
  | IReverseList
  | IToS
  | IWrite Int
  | IWrite0 Int
  | IMethod String Int
  | IRange Bool
  | IBoxLocal Int
  | IMakeCellLocal Int
  | IPrependLocal Int
  | IListLenEq Int
  | IListLenAtLeast Int
  | ISliceFrom Int
  | IIsNonEmpty
  | IFail String
  | IDeref
  deriving (Show, Read, Eq)

data Code = Code
  { codeName :: String
  , codeArity :: Int
  , codeInstrs :: Array Int Instr
  , codeNLocals :: Int
  , codeNCaptures :: Int
  } deriving (Show)

type JitHook = Int -> Code -> [Value] -> IO (Maybe Value)

jitHookRef :: IORef (Maybe JitHook)
jitHookRef = unsafePerformIO (newIORef Nothing)
{-# NOINLINE jitHookRef #-}

setJitHook :: Maybe JitHook -> IO ()
setJitHook = writeIORef jitHookRef

data VMState = VMState
  { vmGlobals :: IOArray Int Value
  , vmNGlobals :: Int
  , vmCodes :: Array Int Code
  , vmOut :: IORef [String]
  , vmOutSize :: IORef Int
  , vmRand :: IORef Int64
  , vmDebug :: IORef (Maybe DebugHook)
  , vmTraceOn :: Bool
  }

type DebugHook = String -> [Value] -> IO ()

builtinNames :: [String]
builtinNames =
  [ "$write", "puts", "print", "write0"
  , "map", "filter", "select", "reject", "reduce", "foldl", "each"
  , "head", "first", "tail", "rest", "last", "init", "reverse", "sort"
  , "sum", "length", "len", "to_s", "to_i", "to_f", "int", "float", "str"
  , "type_of", "type", "class_of", "abs", "min2", "max2", "sqrt", "floor"
  , "ceil", "round", "gets", "read_line", "read_all", "rand", "rand_int"
  , "srand", "exit", "error", "raise", "now_ms", "time_ms", "sleep_ms"
  , "join", "split", "upcase", "downcase", "strip", "env", "zip"
  , "flatten", "range_list", "is_nil"
  , "replace", "substring", "index_of", "take", "drop", "any", "all"
  , "min_list", "max_list", "gcd", "clamp", "merge", "assert", "panic", "try", "ref", "deref", "set_ref"
  , "to_a", "dict_from", "entries", "uring_available"
  , "http_get", "http_post", "http_request", "sha256", "base64_encode", "base64_decode", "random_bytes"
  , "sqlite_open", "sqlite_exec", "sqlite_query", "sqlite_close"
  , "step", "each_with_index", "to_h", "min_by", "max_by"
  , "spawn", "await", "channel", "send", "recv", "marshal", "unmarshal", "remote_eval"
  , "sort_by", "group_by", "chunk", "window", "uniq", "count", "zip_with", "flat_map"
  , "partition", "read_file", "write_file", "append_file", "file_exists", "system", "capture"
  , "+", "-", "*", "/", "%", "**", "++", "==", "!=", "<", ">", "<=", ">="
  , "region_new", "region_alloc", "region_free", "region_bytes"
  , "strbuf_new", "strbuf_push", "strbuf_str", "strbuf_len"
  , "arr_new", "arr_push", "arr_get", "arr_set", "arr_len", "arr_pop", "arr_to_list", "arr_from_list"
  , "io_open", "io_read", "io_write", "io_close", "io_eof", "io_seek", "io_flush"
  , "ffi_lib", "ffi_sym", "ffi_call", "ffi_close"
  , "mem_stats", "set_alloc_hook"
  , "&", "^", ">>", "bnot", "items", "slice", "sprintf", "int_of_base", "to_s_base"
  , "read_bytes", "write_bytes", "file_size", "file_delete", "dir_list", "io_read_byte", "io_write_byte"
  , "ord", "chr"
  ]

builtinIdOf :: String -> Maybe Int
builtinIdOf name = lookup name (zip builtinNames [0 ..])

builtinNameMap :: Map.Map String Int
builtinNameMap = Map.fromList (zip builtinNames [0 ..])

builtinName :: Int -> String
builtinName i
  | i >= 0 && i < length builtinNames = builtinNames !! i
  | otherwise = "?"

builtinArity :: Int -> Int
builtinArity i
  | i == 0 || i == 1 || i == 2 || i == 3 = -1
  | otherwise = -2

newVMState :: IOArray Int Value -> Int -> Array Int Code -> IO VMState
newVMState globals n codes = do
  outRef <- newIORef []
  sizeRef <- newIORef 0
  seed <- getCPUTime
  randRef <- newIORef (fromIntegral (seed `div` 1000003) + 88172645463325252)
  dbgRef <- newIORef Nothing
  tr <- readIORef traceOnRef
  return (VMState globals n codes outRef sizeRef randRef dbgRef tr)

flushOut :: VMState -> IO ()
flushOut st = do
  chunks <- readIORef (vmOut st)
  writeIORef (vmOut st) []
  writeIORef (vmOut st) []
  writeIORef (vmOut st) []
  writeIORef (vmOutSize st) 0
  case reverse chunks of
    [] -> return ()
    cs -> BS.putStr (BS.pack (concatMap (map (fromIntegral . ord)) cs)) >> hFlush stdout

appendOut :: VMState -> String -> IO ()
appendOut st s = do
  unless (null s) $ do
    size <- readIORef (vmOutSize st)
    let !size' = size + length s
    writeIORef (vmOutSize st) size'
    writeIORef (vmOut st) =<< (\cs -> s : cs) <$> readIORef (vmOut st)
    when (size' >= 65536) (flushOut st)

writeValues :: VMState -> Bool -> [Value] -> IO Value
writeValues st newline vals = do
  let txt = intercalate " " (map displayVal vals)
  if newline
    then appendOut st (txt ++ "\n")
    else appendOut st txt
  return VNil

nextRand :: VMState -> IO Int64
nextRand st = do
  s <- readIORef (vmRand st)
  let !s' = s * 6364136223846793005 + 1442695040888963407
  writeIORef (vmRand st) s'
  return s'

callValue :: VMState -> Value -> [Value] -> IO Value
callValue st callee args = do
  mdbg <- readIORef (vmDebug st)
  case mdbg of
    Just hook -> hook (calleeNameOf st callee) args
    Nothing -> return ()
  callValueGo st callee args

calleeNameOf :: VMState -> Value -> String
calleeNameOf st callee = case callee of
  VFunc idx _ | idx >= 0 && idx <= snd (bounds (vmCodes st)) -> codeName (vmCodes st ! idx)
  VBuiltin bid -> builtinName bid
  VPartial bid _ -> builtinName bid
  _ -> "<closure>"

callValueGo :: VMState -> Value -> [Value] -> IO Value
callValueGo st callee args =
  case callee of
    VFunc idx caps -> do
      let code = vmCodes st ! idx
          (realCaps, preArgs) = splitAt (codeNCaptures code) caps
          allArgs = preArgs ++ args
      if length allArgs == codeArity code
        then do
          jitted <- tryJit idx code allArgs
          case jitted of
            Just v -> return v
            Nothing -> do
              locals <- newFrameLocals code allArgs
              execFrame st code locals realCaps
        else if length allArgs < codeArity code
          then return (VFunc idx (caps ++ args))
        else throwVM ("wrong number of arguments for " ++ codeName code ++ ": expected " ++ show (codeArity code) ++ ", got " ++ show (length allArgs))
    VBuiltin bid -> callBuiltin st bid args
    VPartial bid preArgs -> callBuiltin st bid (preArgs ++ args)
    VDict xs | isClassDict xs -> callMethod st callee "new" args
    VCell ref -> do
      v <- readIORef ref
      callValue st v args
    _ -> throwVM ("not callable: " ++ inspectVal callee)

tryJit :: Int -> Code -> [Value] -> IO (Maybe Value)
tryJit idx code args = do
  hook <- readIORef jitHookRef
  case hook of
    Nothing -> return Nothing
    Just h -> h idx code args

newFrameLocals :: Code -> [Value] -> IO (IOArray Int Value)
newFrameLocals code args = do
  let n = max (codeNLocals code) (length args)
  arr <- newListArray (0, max 0 (n - 1)) (replicate (max 0 n) VNil)
  forM_ (zip [0 ..] args) (\(i, v) -> unsafeWrite arr i v)
  return arr

execTop :: VMState -> Int -> IO Value
execTop st idx = do
  let code = vmCodes st ! idx
  locals <- newFrameLocals code []
  execFrame st code locals []

execFrame :: VMState -> Code -> IOArray Int Value -> [Value] -> IO Value
execFrame st code locals caps
  | vmTraceOn st = traceFrameRun (codeName code) (loop code locals caps 0 [])
  | otherwise = loop code locals caps 0 []
  where
    traceFrameRun :: String -> IO Value -> IO Value
    traceFrameRun name action = do
      pushTraceFrame st name
      r <- action `catch` \(e :: SomeException) -> popTraceFrame st >> throwIO e
      popTraceFrame st
      return r
    loop code !locals !caps !pc !stack =
      case codeInstrs code ! pc of
        IPushInt n -> loop code locals caps (pc + 1) (VInt n : stack)
        IPushFloat d -> loop code locals caps (pc + 1) (VFloat d : stack)
        IPushStr s -> loop code locals caps (pc + 1) (VStr s : stack)
        IPushSym s -> loop code locals caps (pc + 1) (VSym s : stack)
        IPushBool b -> loop code locals caps (pc + 1) (VBool b : stack)
        IPushNil -> loop code locals caps (pc + 1) (VNil : stack)
        IPushFunc idx -> loop code locals caps (pc + 1) (VFunc idx [] : stack)
        IPushBuiltin bid -> loop code locals caps (pc + 1) (VBuiltin bid : stack)
        ILoadLocal i -> do
          v <- unsafeRead locals i
          fused <- fuseAfter code locals pc v stack
          case fused of
            Just (pc', stack') -> loop code locals caps pc' stack'
            Nothing -> loop code locals caps (pc + 1) (v : stack)
        ILoadLocalRef i -> do
          v <- unsafeRead locals i
          loop code locals caps (pc + 1) (v : stack)
        ILoadCapture i ->
          if i < length caps
            then loop code locals caps (pc + 1) ((caps !! i) : stack)
            else throwVMAt code pc ("capture index out of range: " ++ show i)
        ILoadCaptureRef i ->
          if i < length caps
            then loop code locals caps (pc + 1) ((caps !! i) : stack)
            else throwVMAt code pc ("capture index out of range: " ++ show i)
        ILoadGlobal i -> do
          v <- unsafeRead (vmGlobals st) i
          loop code locals caps (pc + 1) (v : stack)
        IStoreLocal i ->
          case stack of
            (v : rest) -> do
              old <- unsafeRead locals i
              storeThrough old v (unsafeWrite locals i)
              loop code locals caps (pc + 1) rest
            [] -> throwVMAt code pc "stack underflow on store"
        IStoreCapture i ->
          case stack of
            (v : rest)
              | i < length caps -> do
                  caps' <- storeCapture caps i v
                  loop code locals caps' (pc + 1) rest
              | otherwise -> throwVMAt code pc ("capture index out of range: " ++ show i)
            [] -> throwVMAt code pc "stack underflow on store capture"
        IStoreGlobal i ->
          case stack of
            (v : rest) -> do
              old <- unsafeRead (vmGlobals st) i
              storeThrough old v (unsafeWrite (vmGlobals st) i)
              loop code locals caps (pc + 1) rest
            [] -> throwVMAt code pc "stack underflow on store global"
        IPushClosure idx ncap ->
          let (capVals, rest) = splitAt ncap stack
              capList = reverse capVals
          in loop code locals caps (pc + 1) (VFunc idx capList : rest)
        ICall n -> do
          let (argVals, rest1) = splitAt n stack
              args = reverse argVals
          case rest1 of
            (callee : rest2)
              | vmTraceOn st, not (callableShape callee) -> throwVMAt code pc ("not callable: " ++ inspectVal callee)
            (callee : rest2) -> do
              r <- callValue st callee args
              loop code locals caps (pc + 1) (r : rest2)
            [] -> throwVMAt code pc "stack underflow on call"
        ITailCall n -> do
          let (argVals, rest1) = splitAt n stack
              args = reverse argVals
          case rest1 of
            (callee : _) ->
              case callee of
                VFunc idx capVals -> do
                  let code2 = vmCodes st ! idx
                      (realCaps, preArgs) = splitAt (codeNCaptures code2) capVals
                      allArgs = preArgs ++ args
                  if length allArgs == codeArity code2
                    then do
                      locals2 <- newFrameLocals code2 allArgs
                      switchTraceFrame st (codeName code2)
                      loop code2 locals2 realCaps 0 []
                    else do
                      r <- callValue st callee args
                      return r
                VBuiltin bid -> do
                  r <- callBuiltin st bid args
                  return r
                VPartial _ _ -> do
                  r <- callValue st callee args
                  return r
                VDict xs | isClassDict xs -> do
                  r <- callMethod st callee "new" args
                  return r
                VCell ref -> do
                  v <- readIORef ref
                  case v of
                    VFunc _ _ -> do
                      r <- callValue st v args
                      return r
                    _ -> throwVMAt code pc ("not callable: " ++ inspectVal callee)
                _ -> throwVMAt code pc ("not callable: " ++ inspectVal callee)
            [] -> throwVMAt code pc "stack underflow on tail call"
        IReturn ->
          case stack of
            (v : _) -> return v
            [] -> return VNil
        IPop ->
          case stack of
            (_ : rest) -> loop code locals caps (pc + 1) rest
            [] -> throwVMAt code pc "stack underflow on pop"
        IDup ->
          case stack of
            (v : _) -> loop code locals caps (pc + 1) (v : stack)
            [] -> throwVMAt code pc "stack underflow on dup"
        ISwap ->
          case stack of
            (a : b : rest) -> loop code locals caps (pc + 1) (b : a : rest)
            _ -> throwVMAt code pc "stack underflow on swap"
        IJump target -> loop code locals caps target stack
        IJumpIfFalse target ->
          case stack of
            (v : rest) -> if truthy v then loop code locals caps (pc + 1) rest else loop code locals caps target rest
            [] -> throwVMAt code pc "stack underflow on jump"
        IJumpIfTrue target ->
          case stack of
            (v : rest) -> if truthy v then loop code locals caps target rest else loop code locals caps (pc + 1) rest
            [] -> throwVMAt code pc "stack underflow on jump"
        ILabel _ -> loop code locals caps (pc + 1) stack
        IAdd -> do r <- binOp2 code pc stack opAdd; loop code locals caps (pc + 1) r
        ISub -> do r <- binOp2 code pc stack opSub; loop code locals caps (pc + 1) r
        IMul -> do r <- binOp2 code pc stack opMul; loop code locals caps (pc + 1) r
        IDiv -> do r <- binOp2 code pc stack opDiv; loop code locals caps (pc + 1) r
        IMod -> do r <- binOp2 code pc stack opMod; loop code locals caps (pc + 1) r
        IPow -> do r <- binOp2 code pc stack opPow; loop code locals caps (pc + 1) r
        IConcat -> do r <- binOp2 code pc stack opConcat; loop code locals caps (pc + 1) r
        ICons -> do r <- binOp2 code pc stack opCons; loop code locals caps (pc + 1) r
        INeg ->
          case stack of
            (VInt n : rest) -> loop code locals caps (pc + 1) (VInt (negate n) : rest)
            (VFloat d : rest) -> loop code locals caps (pc + 1) (VFloat (negate d) : rest)
            (_ : _) -> throwVMAt code pc "undefined unary -"
            [] -> throwVMAt code pc "stack underflow on neg"
        INot ->
          case stack of
            (v : rest) -> loop code locals caps (pc + 1) (VBool (not (truthy v)) : rest)
            [] -> throwVMAt code pc "stack underflow on not"
        IEq -> loop code locals caps (pc + 1) (popCmp stack (\ a b -> valueEq a b))
        INe -> loop code locals caps (pc + 1) (popCmp stack (\ a b -> not (valueEq a b)))
        ILt -> do r <- popCmpIO code pc stack (opCmp "<"); loop code locals caps (pc + 1) r
        IGt -> do r <- popCmpIO code pc stack (opCmp ">"); loop code locals caps (pc + 1) r
        ILe -> do r <- popCmpIO code pc stack (opCmp "<="); loop code locals caps (pc + 1) r
        IGe -> do r <- popCmpIO code pc stack (opCmp ">="); loop code locals caps (pc + 1) r
        IMakeList n ->
          let (vals, rest) = splitAt n stack
          in loop code locals caps (pc + 1) (VList (reverse vals) : rest)
        IMakeDict n ->
          let (vals, rest) = splitAt (2 * n) stack
              rev = reverse vals
              pairs = zip (takeEveryOther rev) (takeEveryOther (drop 1 rev))
          in loop code locals caps (pc + 1) (VDict (foldl (\ acc (k, v) -> dictStore k v acc) [] pairs) : rest)
        IIndex ->
          case stack of
            (idx : cont : rest) -> do
              r <- indexValue code pc cont idx
              loop code locals caps (pc + 1) (r : rest)
            _ -> throwVMAt code pc "stack underflow on index"
        IStoreIndex ->
          case stack of
            (v : idx : cont : rest) -> do
              r <- storeIndexValue code pc cont idx v
              loop code locals caps (pc + 1) (r : rest)
            _ -> throwVMAt code pc "stack underflow on store index"
        IHead ->
          case stack of
            (VList (x : _) : rest) -> loop code locals caps (pc + 1) (x : rest)
            (VList [] : _) -> throwVMAt code pc "head of empty list"
            (VStr (x : _) : rest) -> loop code locals caps (pc + 1) (VStr [x] : rest)
            (_ : _) -> throwVMAt code pc "head of non-list"
            [] -> throwVMAt code pc "stack underflow on head"
        ITail ->
          case stack of
            (VList (_ : xs) : rest) -> loop code locals caps (pc + 1) (VList xs : rest)
            (VList [] : _) -> throwVMAt code pc "tail of empty list"
            (VStr (_ : xs) : rest) -> loop code locals caps (pc + 1) (VStr xs : rest)
            (_ : _) -> throwVMAt code pc "tail of non-list"
            [] -> throwVMAt code pc "stack underflow on tail"
        ILength ->
          case stack of
            (v : rest) -> do
              n <- lengthValue v
              loop code locals caps (pc + 1) (VInt n : rest)
            [] -> throwVMAt code pc "stack underflow on length"
        IReverseList ->
          case stack of
            (VList xs : rest) -> loop code locals caps (pc + 1) (VList (reverse xs) : rest)
            (v : rest) -> loop code locals caps (pc + 1) (v : rest)
            [] -> throwVMAt code pc "stack underflow on reverse"
        IToS ->
          case stack of
            (v : rest) -> loop code locals caps (pc + 1) (VStr (displayVal v) : rest)
            [] -> throwVMAt code pc "stack underflow on to_s"
        IWrite n ->
          let (vals, rest) = splitAt n stack
          in do
            _ <- writeValues st True (reverse vals)
            loop code locals caps (pc + 1) (VNil : rest)
        IWrite0 n ->
          let (vals, rest) = splitAt n stack
          in do
            _ <- writeValues st False (reverse vals)
            loop code locals caps (pc + 1) (VNil : rest)
        IMethod name n -> do
          let (argVals, rest1) = splitAt n stack
              args = reverse argVals
          case rest1 of
            (recv : rest2) -> do
              r <- callMethod st recv name args
              loop code locals caps (pc + 1) (r : rest2)
            [] -> throwVMAt code pc "stack underflow on method"
        IRange incl ->
          case stack of
            (hi : lo : rest) -> do
              r <- makeRange lo hi incl
              loop code locals caps (pc + 1) (r : rest)
            _ -> throwVMAt code pc "stack underflow on range"
        IBoxLocal i -> do
          old <- unsafeRead locals i
          case old of
            VCell _ -> loop code locals caps (pc + 1) stack
            _ -> do
              ref <- newIORef old
              unsafeWrite locals i (VCell ref)
              loop code locals caps (pc + 1) stack
        IMakeCellLocal i -> do
          ref <- newIORef VNil
          unsafeWrite locals i (VCell ref)
          loop code locals caps (pc + 1) stack
        IPrependLocal i -> do
          case stack of
            (v : rest) -> do
              old <- unsafeRead locals i
              vOld <- derefCell old
              case vOld of
                VList xs -> do
                  storeThrough old (VList (v : xs)) (unsafeWrite locals i)
                  loop code locals caps (pc + 1) rest
                _ -> throwVMAt code pc "prepend accumulator is not a list"
            [] -> throwVMAt code pc "stack underflow on prepend"
        IListLenEq n ->
          case stack of
            (VList xs : rest) -> loop code locals caps (pc + 1) (VBool (length xs == n) : rest)
            (_ : rest) -> loop code locals caps (pc + 1) (VBool False : rest)
            [] -> throwVMAt code pc "stack underflow on list len eq"
        IListLenAtLeast n ->
          case stack of
            (VList xs : rest) -> loop code locals caps (pc + 1) (VBool (length xs >= n) : rest)
            (_ : rest) -> loop code locals caps (pc + 1) (VBool False : rest)
            [] -> throwVMAt code pc "stack underflow on list len at least"
        ISliceFrom n ->
          case stack of
            (VList xs : rest) -> loop code locals caps (pc + 1) (VList (drop n xs) : rest)
            (VStr s : rest) -> loop code locals caps (pc + 1) (VStr (drop n s) : rest)
            (_ : _) -> throwVMAt code pc "slice from non-list"
            [] -> throwVMAt code pc "stack underflow on slice"
        IIsNonEmpty ->
          case stack of
            (VList xs : rest) -> loop code locals caps (pc + 1) (VBool (not (null xs)) : rest)
            (VStr s : rest) -> loop code locals caps (pc + 1) (VBool (not (null s)) : rest)
            (_ : rest) -> loop code locals caps (pc + 1) (VBool False : rest)
            [] -> throwVMAt code pc "stack underflow on is nonempty"
        IFail msg -> throwVMAt code pc msg
        IDeref ->
          case stack of
            (v : rest) -> do
              v' <- derefCell v
              loop code locals caps (pc + 1) (v' : rest)
            [] -> throwVMAt code pc "stack underflow on deref"

fuseAfter :: Code -> IOArray Int Value -> Int -> Value -> [Value] -> IO (Maybe (Int, [Value]))
fuseAfter code locals pc v stack = do
  let instrs = codeInstrs code
      (_, hi) = bounds instrs
  if pc + 2 > hi
    then return Nothing
    else case (v, instrs ! (pc + 1)) of
      (VInt x, IPushInt n) ->
        case instrs ! (pc + 2) of
          IAdd -> return (Just (pc + 3, VInt (x + n) : stack))
          ISub -> return (Just (pc + 3, VInt (x - n) : stack))
          IMul -> return (Just (pc + 3, VInt (x * n) : stack))
          _ -> return Nothing
      (VInt x, ILoadLocal j) -> do
        w <- unsafeRead locals j
        case (w, instrs ! (pc + 2)) of
          (VInt y, IAdd) -> return (Just (pc + 3, VInt (x + y) : stack))
          (VInt y, ILe) -> return (Just (pc + 3, VBool (x <= y) : stack))
          (VInt y, ILt) -> return (Just (pc + 3, VBool (x < y) : stack))
          _ -> return Nothing
      _ -> return Nothing

derefCell :: Value -> IO Value
derefCell (VCell ref) = readIORef ref
derefCell v = return v

storeThrough :: Value -> Value -> (Value -> IO ()) -> IO ()
storeThrough (VCell ref) v _ = writeIORef ref v
storeThrough _ v setter = setter v

storeCapture :: [Value] -> Int -> Value -> IO [Value]
storeCapture caps i v =
  case caps !! i of
    VCell ref -> writeIORef ref v >> return caps
    _ -> return (take i caps ++ [v] ++ drop (i + 1) caps)

everyNth :: Int64 -> [Value] -> [Value]
everyNth n xs = go xs
  where
    go [] = []
    go ys = let (first : _) = ys in first : go (drop (fromIntegral n) ys)

extremeBy :: VMState -> [Value] -> Ordering -> IO Value
extremeBy st [f, VList []] _ = throwVM "extreme of empty list"
extremeBy st [f, VList (x : xs)] want = do
  kx <- callValue st f [x]
  go f want x kx xs
  where
    go _ _ best _ [] = return best
    go f want best kbest (y : ys) = do
      ky <- callValue st f [y]
      let rel = valueOrd ky kbest
          better = if want == LT then rel == LT else rel == GT
      if better then go f want y ky ys else go f want best kbest ys
extremeBy _ _ _ = throwVM "min_by/max_by expect (function, list)"

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (chunk, rest) = splitAt n xs in chunk : chunksOf n rest

windowsOf :: Int -> [a] -> [[a]]
windowsOf n xs
  | length xs < n = []
  | otherwise = take n xs : windowsOf n (tail xs)

uniqVals :: [Value] -> [Value]
uniqVals [] = []
uniqVals (x : xs) = x : uniqVals (filter (not . valueEq x) xs)

exitCodeNum :: ExitCode -> Int
exitCodeNum ExitSuccess = 0
exitCodeNum (ExitFailure n) = n

{-# NOINLINE threadTable #-}
threadTable :: IORef (Map.Map Int (MVar (Maybe Value)))
threadTable = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE chanTable #-}
chanTable :: IORef (Map.Map Int (Chan Value))
chanTable = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE concCounter #-}
concCounter :: IORef Int
concCounter = unsafePerformIO (newIORef 1)

nextConcHandle :: IO Int
nextConcHandle = atomicModifyIORef' concCounter (\k -> (k + 1, k))

catchAny :: IO a -> (SomeException -> IO a) -> IO a
catchAny = catch

prefixLen :: Int -> BS.ByteString
prefixLen n = BS.pack [ fromIntegral (n `div` 16777216)
                      , fromIntegral ((n `div` 65536) `mod` 256)
                      , fromIntegral ((n `div` 256) `mod` 256)
                      , fromIntegral (n `mod` 256) ]

decodeLen :: BS.ByteString -> Int
decodeLen bytes =
  case BS.unpack bytes of
    [a, b, c, d] -> foldl1 (\x y -> x * 256 + y) (map fromIntegral [a, b, c, d])
    _ -> 0

recvExactly :: Conn -> Int -> IO BS.ByteString
recvExactly conn want = go BS.empty
  where
    go acc
      | BS.length acc >= want = return acc
      | otherwise = do
          chunk <- recvConn conn 4096
          if BS.null chunk then return acc else go (acc `BS.append` chunk)

marshalValue :: Value -> IO BS.ByteString
marshalValue v = return (BL.toStrict (runPut (putValue 0 v)))

putValue :: Int -> Value -> Put
putValue depth v
  | depth > 512 = putWord8 255
  | otherwise =
  case v of
    VInt n -> tag 0 >> putWord64le (fromIntegral n)
    VFloat d -> tag 1 >> putWord64le (castDoubleToWord64 d)
    VBool b -> tag 2 >> putWord8 (if b then 1 else 0)
    VStr str -> tag 3 >> putText str
    VSym str -> tag 4 >> putText str
    VList xs -> tag 5 >> putList depth xs
    VDict xs -> tag 6 >> putCount (length xs) >> mapM_ (\(k, val) -> putValue depth k >> putValue depth val) xs
    VFunc i caps -> tag 7 >> putWord32le (fromIntegral i) >> putList depth caps
    VBuiltin i -> tag 8 >> putWord32le (fromIntegral i)
    VPartial i args -> tag 9 >> putWord32le (fromIntegral i) >> putList depth args
    VObject _ _ -> tag 10
    VCell _ -> tag 11
    VNil -> tag 12
  where
    tag n = putWord8 n
    putText str = putCount (length str) >> mapM_ (putWord8 . fromIntegral . fromEnum) str
    putCount n = putWord32le (fromIntegral n)
    putList d xs = putCount (length xs) >> mapM_ (putValue (d + 1)) xs

unmarshalValue :: BS.ByteString -> IO (Either String Value)
unmarshalValue bytes =
  case runGetOrFail (getValue 0) (BL.fromStrict bytes) of
    Left (_, off, err) -> return (Left ("unmarshal error at " ++ show off ++ ": " ++ err))
    Right (_, _, v) -> return (Right v)

getValue :: Int -> Get Value
getValue depth
  | depth > 512 = fail "unmarshal: value too deep"
  | otherwise = do
      t <- getWord8
      case t of
        0 -> VInt . fromIntegral <$> getWord64le
        1 -> VFloat . castWord64ToDouble <$> getWord64le
        2 -> do b <- getWord8; return (VBool (b /= 0))
        3 -> VStr <$> getText
        4 -> VSym <$> getText
        5 -> VList <$> getList depth
        6 -> do
          n <- getCount
          pairs <- mapM (\_ -> (,) <$> getValue depth <*> getValue depth) [1 .. n]
          return (VDict pairs)
        7 -> do
          i <- fromIntegral <$> getWord32le
          caps <- getList depth
          return (VFunc i caps)
        8 -> VBuiltin . fromIntegral <$> getWord32le
        9 -> do
          i <- fromIntegral <$> getWord32le
          args <- getList depth
          return (VPartial i args)
        12 -> return VNil
        _ -> fail ("unmarshal: unsupported value tag " ++ show t ++ " (objects and refs are not serializable)")
  where
    getText = do
      n <- getCount
      chars <- mapM (\_ -> toEnum . fromIntegral <$> getWord8) [1 .. n]
      return chars
    getCount = fromIntegral <$> getWord32le
    getList d = do
      n <- getCount
      mapM (\_ -> getValue (d + 1)) [1 .. n]

takeEveryOther :: [a] -> [a]
takeEveryOther [] = []
takeEveryOther [x] = [x]
takeEveryOther (x : _ : rest) = x : takeEveryOther rest

binOp2 :: Code -> Int -> [Value] -> (Value -> Value -> IO Value) -> IO [Value]
binOp2 _ _ (b : a : rest) f = do
  r <- f a b
  return (r : rest)
binOp2 code pc _ _ = throwVMAt code pc "stack underflow"

popCmp :: [Value] -> (Value -> Value -> Bool) -> [Value]
popCmp (b : a : rest) f = VBool (f a b) : rest
popCmp _ _ = [VBool False]

popCmpIO :: Code -> Int -> [Value] -> (Value -> Value -> IO Value) -> IO [Value]
popCmpIO _ _ (b : a : rest) f = do
  r <- f a b
  return (r : rest)
popCmpIO code pc _ _ = throwVMAt code pc "stack underflow on compare"

lengthValue :: Value -> IO Int64
lengthValue (VList xs) = return (fromIntegral (length xs))
lengthValue (VStr s) = return (fromIntegral (length s))
lengthValue (VDict xs) = return (fromIntegral (length xs))
lengthValue v = throwVM ("no length for " ++ typeName v)

indexValue :: Code -> Int -> Value -> Value -> IO Value
indexValue code pc (VList xs) idx = do
  i <- toNumInt idx
  let i' = if i < 0 then fromIntegral i + fromIntegral (length xs) else i
  if i' < 0 || i' >= fromIntegral (length xs)
    then throwVMAt code pc "list index out of bounds"
    else return (xs !! fromIntegral i')
indexValue code pc (VStr s) idx = do
  i <- toNumInt idx
  let i' = if i < 0 then fromIntegral i + fromIntegral (length s) else i
  if i' < 0 || i' >= fromIntegral (length s)
    then throwVMAt code pc "string index out of bounds"
    else return (VStr [s !! fromIntegral i'])
indexValue _ _ (VDict xs) idx =
  case dictLookup idx xs of
    Just v -> return v
    Nothing -> return VNil
indexValue code pc v _ = throwVMAt code pc ("cannot index " ++ typeName v)

storeIndexValue :: Code -> Int -> Value -> Value -> Value -> IO Value
storeIndexValue code pc (VList xs) idx v = do
  i <- toNumInt idx
  let i' = if i < 0 then fromIntegral i + fromIntegral (length xs) else i
  if i' < 0 || i' >= fromIntegral (length xs)
    then throwVMAt code pc "list index out of bounds"
    else return (VList (take (fromIntegral i') xs ++ [v] ++ drop (fromIntegral i' + 1) xs))
storeIndexValue _ _ (VDict xs) idx v = return (VDict (dictStore idx v xs))
storeIndexValue code pc v _ _ = throwVMAt code pc ("cannot store index into " ++ typeName v)

makeRange :: Value -> Value -> Bool -> IO Value
makeRange lo hi incl = do
  a <- toNumInt lo
  b <- toNumInt hi
  let endVal = if incl then b else b - 1
      vals = if a <= endVal then map VInt [a .. endVal] else []
  return (VList vals)



foreign import ccall "dynamic" rsFfiV0 :: FunPtr (IO ()) -> IO ()
foreign import ccall "dynamic" rsFfiI0 :: FunPtr (IO Int64) -> IO Int64
foreign import ccall "dynamic" rsFfiS0 :: FunPtr (IO (Ptr CChar)) -> IO (Ptr CChar)
foreign import ccall "dynamic" rsFfiV1 :: FunPtr (Int64 -> IO ()) -> Int64 -> IO ()
foreign import ccall "dynamic" rsFfiI1 :: FunPtr (Int64 -> IO Int64) -> Int64 -> IO Int64
foreign import ccall "dynamic" rsFfiS1 :: FunPtr (Int64 -> IO (Ptr CChar)) -> Int64 -> IO (Ptr CChar)
foreign import ccall "dynamic" rsFfiV2 :: FunPtr (Int64 -> Int64 -> IO ()) -> Int64 -> Int64 -> IO ()
foreign import ccall "dynamic" rsFfiI2 :: FunPtr (Int64 -> Int64 -> IO Int64) -> Int64 -> Int64 -> IO Int64
foreign import ccall "dynamic" rsFfiS2 :: FunPtr (Int64 -> Int64 -> IO (Ptr CChar)) -> Int64 -> Int64 -> IO (Ptr CChar)
foreign import ccall "dynamic" rsFfiV3 :: FunPtr (Int64 -> Int64 -> Int64 -> IO ()) -> Int64 -> Int64 -> Int64 -> IO ()
foreign import ccall "dynamic" rsFfiI3 :: FunPtr (Int64 -> Int64 -> Int64 -> IO Int64) -> Int64 -> Int64 -> Int64 -> IO Int64
foreign import ccall "dynamic" rsFfiS3 :: FunPtr (Int64 -> Int64 -> Int64 -> IO (Ptr CChar)) -> Int64 -> Int64 -> Int64 -> IO (Ptr CChar)
foreign import ccall "dynamic" rsFfiV4 :: FunPtr (Int64 -> Int64 -> Int64 -> Int64 -> IO ()) -> Int64 -> Int64 -> Int64 -> Int64 -> IO ()
foreign import ccall "dynamic" rsFfiI4 :: FunPtr (Int64 -> Int64 -> Int64 -> Int64 -> IO Int64) -> Int64 -> Int64 -> Int64 -> Int64 -> IO Int64
foreign import ccall "dynamic" rsFfiS4 :: FunPtr (Int64 -> Int64 -> Int64 -> Int64 -> IO (Ptr CChar)) -> Int64 -> Int64 -> Int64 -> Int64 -> IO (Ptr CChar)


systemsBuiltin :: VMState -> String -> [Value] -> IO Value
systemsBuiltin st name args = case name of
  "region_new" -> do
    (h, _) <- newRegion
    return (VInt (fromIntegral h))
  "region_alloc" -> case args of
    [h, VInt size] -> do
      reg <- getRegion (fromIntegral (toInt64V h))
      if size < 0 then throwVM "region_alloc expects a non-negative size" else return ()
      ptr <- mallocBytes (fromIntegral size)
      ps <- readIORef (regPtrs reg)
      writeIORef (regPtrs reg) (ptr : ps)
      modifyIORef' (regBytes reg) (+ size)
      modifyIORef' allocStats (\ (c, b) -> (c + 1, b + fromIntegral size))
      allocEvent st "region" size
      return (VInt (fromIntegral (ptrToWordPtr ptr)))
    _ -> throwVM "region_alloc expects (handle, size)"
  "region_free" -> case args of
    [h] -> do
      reg <- getRegion (fromIntegral (toInt64V h))
      ps <- readIORef (regPtrs reg)
      mapM_ free ps
      writeIORef (regPtrs reg) []
      writeIORef (regBytes reg) 0
      return VNil
    _ -> throwVM "region_free expects a handle"
  "region_bytes" -> case args of
    [h] -> do
      reg <- getRegion (fromIntegral (toInt64V h))
      b <- readIORef (regBytes reg)
      return (VInt b)
    _ -> throwVM "region_bytes expects a handle"
  "strbuf_new" -> do
    d <- newIORef ""
    let sb = StrBufState d
    h <- nextHandle
    modifyIORef' strbufTable (Map.insert h sb)
    return (VInt (fromIntegral h))
  "strbuf_push" -> case args of
    [h, v] -> do
      sb <- getStrBuf (fromIntegral (toInt64V h))
      case v of
        VStr s -> do
          old <- readIORef (sbData sb)
          writeIORef (sbData sb) (old ++ s)
          return (VInt (fromIntegral (length (old ++ s))))
        VSym s -> do
          old <- readIORef (sbData sb)
          writeIORef (sbData sb) (old ++ s)
          return (VInt (fromIntegral (length (old ++ s))))
        _ -> throwVM "strbuf_push expects a string"
    _ -> throwVM "strbuf_push expects (handle, string)"
  "strbuf_str" -> case args of
    [h] -> do
      sb <- getStrBuf (fromIntegral (toInt64V h))
      VStr <$> readIORef (sbData sb)
    _ -> throwVM "strbuf_str expects a handle"
  "strbuf_len" -> case args of
    [h] -> do
      sb <- getStrBuf (fromIntegral (toInt64V h))
      s <- readIORef (sbData sb)
      return (VInt (fromIntegral (length s)))
    _ -> throwVM "strbuf_len expects a handle"
  "arr_new" -> do
    items <- newIORef []
    let arr = ArrState items
    h <- nextHandle
    modifyIORef' arrayTable (Map.insert h arr)
    return (VInt (fromIntegral h))
  "arr_push" -> case args of
    [h, v] -> do
      arr <- getArr (fromIntegral (toInt64V h))
      old <- readIORef (arrItems arr)
      let n = length old
      if n >= 8 && n `mod` 8 == 0 then allocEvent st "array" 64 else return ()
      writeIORef (arrItems arr) (old ++ [v])
      return (VInt (fromIntegral (n + 1)))
    _ -> throwVM "arr_push expects (handle, value)"
  "arr_get" -> case args of
    [h, VInt i] -> do
      arr <- getArr (fromIntegral (toInt64V h))
      xs <- readIORef (arrItems arr)
      if i < 0 || fromIntegral i >= length xs
        then throwVM "array index out of bounds"
        else return (xs !! fromIntegral i)
    _ -> throwVM "arr_get expects (handle, index)"
  "arr_set" -> case args of
    [h, VInt i, v] -> do
      arr <- getArr (fromIntegral (toInt64V h))
      xs <- readIORef (arrItems arr)
      if i < 0 || fromIntegral i >= length xs
        then throwVM "array index out of bounds"
        else do
          let (pre, _old : post) = splitAt (fromIntegral i) xs
          writeIORef (arrItems arr) (pre ++ [v] ++ post)
          return v
    _ -> throwVM "arr_set expects (handle, index, value)"
  "arr_len" -> case args of
    [h] -> do
      arr <- getArr (fromIntegral (toInt64V h))
      xs <- readIORef (arrItems arr)
      return (VInt (fromIntegral (length xs)))
    _ -> throwVM "arr_len expects a handle"
  "arr_pop" -> case args of
    [h] -> do
      arr <- getArr (fromIntegral (toInt64V h))
      xs <- readIORef (arrItems arr)
      case reverse xs of
        [] -> return VNil
        (lastV : restRev) -> do
          writeIORef (arrItems arr) (reverse restRev)
          return lastV
    _ -> throwVM "arr_pop expects a handle"
  "arr_to_list" -> case args of
    [h] -> do
      arr <- getArr (fromIntegral (toInt64V h))
      xs <- readIORef (arrItems arr)
      return (VList xs)
    _ -> throwVM "arr_to_list expects a handle"
  "arr_from_list" -> case args of
    [VList xs] -> do
      items <- newIORef xs
      let arr = ArrState items
      h <- nextHandle
      modifyIORef' arrayTable (Map.insert h arr)
      return (VInt (fromIntegral h))
    _ -> throwVM "arr_from_list expects a list"
  "io_open" -> case args of
    [VStr path, VStr mode] -> do
      let m = case mode of
                "r" -> ReadMode
                "w" -> WriteMode
                "a" -> AppendMode
                "r+" -> ReadWriteMode
                _ -> ReadMode
      fh <- openFile path m
      ioSt <- IoState <$> newIORef fh
      h <- nextHandle
      modifyIORef' ioTable (Map.insert h ioSt)
      return (VInt (fromIntegral h))
    _ -> throwVM "io_open expects (path, mode)"
  "io_read" -> case args of
    [h, VInt n] -> do
      ioSt <- getIo (fromIntegral (toInt64V h))
      fh <- readIORef (ioHandle ioSt)
      if n <= 0
        then return (VStr "")
        else do
          bs <- BS.hGet fh (fromIntegral n)
          return (VStr (map (chr . fromIntegral) (BS.unpack bs)))
    _ -> throwVM "io_read expects (handle, count)"
  "io_write" -> case args of
    [h, VStr str] -> do
      ioSt <- getIo (fromIntegral (toInt64V h))
      fh <- readIORef (ioHandle ioSt)
      BS.hPut fh (BS.pack (map (fromIntegral . ord) str))
      return (VInt (fromIntegral (length str)))
    _ -> throwVM "io_write expects (handle, string)"
  "io_close" -> case args of
    [h] -> do
      ioSt <- getIo (fromIntegral (toInt64V h))
      fh <- readIORef (ioHandle ioSt)
      hClose fh
      return VNil
    _ -> throwVM "io_close expects a handle"
  "io_eof" -> case args of
    [h] -> do
      ioSt <- getIo (fromIntegral (toInt64V h))
      fh <- readIORef (ioHandle ioSt)
      VBool <$> hIsEOF fh
    _ -> throwVM "io_eof expects a handle"
  "io_seek" -> case args of
    [h, VInt off] -> do
      ioSt <- getIo (fromIntegral (toInt64V h))
      fh <- readIORef (ioHandle ioSt)
      hSeek fh AbsoluteSeek (fromIntegral off)
      return (VBool True)
    _ -> throwVM "io_seek expects (handle, offset)"
  "io_flush" -> case args of
    [h] -> do
      ioSt <- getIo (fromIntegral (toInt64V h))
      fh <- readIORef (ioHandle ioSt)
      hFlush fh
      return VNil
    _ -> throwVM "io_flush expects a handle"
  "ffi_lib" -> case args of
    [VStr path] -> do
      dl <- dlopen path [RTLD_NOW, RTLD_LOCAL]
      h <- nextHandle
      modifyIORef' ffiLibTable (Map.insert h dl)
      return (VInt (fromIntegral h))
    _ -> throwVM "ffi_lib expects a path"
  "ffi_sym" -> case args of
    [h, VStr nm] -> do
      m <- readIORef ffiLibTable
      case Map.lookup (fromIntegral (toInt64V h)) m of
        Nothing -> throwVM "invalid ffi library handle"
        Just dl -> do
          fp <- dlsym dl nm
          sh <- nextHandle
          modifyIORef' ffiSymTable (Map.insert sh fp)
          return (VInt (fromIntegral sh))
    _ -> throwVM "ffi_sym expects (library, name)"
  "ffi_close" -> case args of
    [h] -> do
      m <- readIORef ffiLibTable
      case Map.lookup (fromIntegral (toInt64V h)) m of
        Nothing -> throwVM "invalid ffi library handle"
        Just dl -> do
          _ <- tryDlclose dl
          modifyIORef' ffiLibTable (Map.delete (fromIntegral (toInt64V h)))
          return VNil
    _ -> throwVM "ffi_close expects a handle"
  "ffi_call" -> case args of
    [h, VStr sig, VList xs] -> do
      m <- readIORef ffiSymTable
      case Map.lookup (fromIntegral (toInt64V h)) m of
        Nothing -> throwVM "invalid ffi symbol handle"
        Just fp -> do
          let (sigArgs, ret) = parseFfiSig sig
          if length sigArgs > 4
            then throwVM "ffi_call supports at most 4 arguments"
            else if any (== 'd') sigArgs
              then throwVM "double arguments in ffi_call need the native runtime (raskellcc)"
              else if length xs /= length sigArgs
                then throwVM "ffi_call argument count does not match signature"
                else do
                  prepared <- mapM ffiArgOf (zip sigArgs xs)
                  v <- ffiRun fp sigArgs ret (map fst prepared)
                  mapM_ (\ a -> if a == 0 then return () else free (ffiAddrPtr a)) (map snd prepared)
                  return v
    _ -> throwVM "ffi_call expects (symbol, signature, args)"
  "mem_stats" -> do
    (ac, ab) <- readIORef allocStats
    rm <- readIORef regionTable
    sm <- readIORef strbufTable
    am <- readIORef arrayTable
    im <- readIORef ioTable
    lm <- readIORef ffiLibTable
    ym <- readIORef ffiSymTable
    return (VDict
      [ (VStr "allocs", VInt (fromIntegral ac))
      , (VStr "bytes", VInt (fromIntegral ab))
      , (VStr "regions", VInt (fromIntegral (Map.size rm)))
      , (VStr "strbufs", VInt (fromIntegral (Map.size sm)))
      , (VStr "arrays", VInt (fromIntegral (Map.size am)))
      , (VStr "io", VInt (fromIntegral (Map.size im)))
      , (VStr "ffi_libs", VInt (fromIntegral (Map.size lm)))
      , (VStr "ffi_syms", VInt (fromIntegral (Map.size ym)))
      ])
  "set_alloc_hook" -> case args of
    [fn] -> case fn of
      VFunc _ _ -> writeIORef allocHookFn (Just fn) >> return VNil
      VPartial _ _ -> writeIORef allocHookFn (Just fn) >> return VNil
      VBuiltin _ -> writeIORef allocHookFn (Just fn) >> return VNil
      VNil -> writeIORef allocHookFn Nothing >> return VNil
      _ -> throwVM "set_alloc_hook expects a function or nil"
    _ -> throwVM "set_alloc_hook expects a function"
  _ -> throwVM ("unknown systems builtin " ++ name)
  where
    toInt64V v = case v of
      VInt n -> n
      _ -> 0


ffiArgOf :: (Char, Value) -> IO (Int64, Int64)
ffiArgOf (kind, v) =
  case kind of
    's' -> case v of
             VStr str -> do
               p <- newCString str
               return (ffiPtrAddr p, ffiPtrAddr p)
             VSym str -> do
               p <- newCString str
               return (ffiPtrAddr p, ffiPtrAddr p)
             _ -> throwVM "ffi string argument expected"
    _ -> return (valueOf v, 0)
  where
    valueOf val = case val of
      VInt n -> n
      VBool b -> if b then 1 else 0
      _ -> 0

ffiPtrAddr :: Ptr CChar -> Int64
ffiPtrAddr = fromIntegral . ptrToIntPtr

ffiAddrPtr :: Int64 -> Ptr CChar
ffiAddrPtr = intPtrToPtr . fromIntegral

parseFfiSig :: String -> ([Char], Char)
parseFfiSig sig =
  let (a, b) = break (== ')') sig
      retC = case drop 1 b of
               (c : _) -> c
               [] -> 'i'
  in (filter (`elem` "idps") a, retC)

ffiRun :: FunPtr () -> [Char] -> Char -> [Int64] -> IO Value
ffiRun fp sigArgs ret gpVals = do
  r <- case (length sigArgs, ret, gpVals) of
    (0, 's', []) -> do
      p <- rsFfiS0 (castFunPtr fp)
      strFromC p
    (0, 'v', []) -> rsFfiV0 (castFunPtr fp) >> return VNil
    (0, _, []) -> VInt <$> rsFfiI0 (castFunPtr fp)
    (1, 's', [a]) -> do
      p <- rsFfiS1 (castFunPtr fp) a
      strFromC p
    (1, 'v', [a]) -> rsFfiV1 (castFunPtr fp) a >> return VNil
    (1, _, [a]) -> VInt <$> rsFfiI1 (castFunPtr fp) a
    (2, 's', [a, b]) -> do
      p <- rsFfiS2 (castFunPtr fp) a b
      strFromC p
    (2, 'v', [a, b]) -> rsFfiV2 (castFunPtr fp) a b >> return VNil
    (2, _, [a, b]) -> VInt <$> rsFfiI2 (castFunPtr fp) a b
    (3, 's', [a, b, c]) -> do
      p <- rsFfiS3 (castFunPtr fp) a b c
      strFromC p
    (3, 'v', [a, b, c]) -> rsFfiV3 (castFunPtr fp) a b c >> return VNil
    (3, _, [a, b, c]) -> VInt <$> rsFfiI3 (castFunPtr fp) a b c
    (4, 's', [a, b, c, d]) -> do
      p <- rsFfiS4 (castFunPtr fp) a b c d
      strFromC p
    (4, 'v', [a, b, c, d]) -> rsFfiV4 (castFunPtr fp) a b c d >> return VNil
    (4, _, [a, b, c, d]) -> VInt <$> rsFfiI4 (castFunPtr fp) a b c d
    _ -> throwVM "ffi_call supports at most 4 arguments"
  return r

strFromC :: Ptr CChar -> IO Value
strFromC p
  | p == nullPtr = return (VStr "")
  | otherwise = do
      str <- peekCString p
      free p
      return (VStr str)

tryDlclose :: DL -> IO ()
tryDlclose dl = do
  _ <- dlclose dl
  return ()


data RegionState = RegionState
  { regPtrs :: IORef [Ptr ()]
  , regBytes :: IORef Int64
  }

data StrBufState = StrBufState
  { sbData :: IORef String
  }

data ArrState = ArrState
  { arrItems :: IORef [Value]
  }

data IoState = IoState
  { ioHandle :: IORef Handle
  }

{-# NOINLINE regionTable #-}
regionTable :: IORef (Map.Map Int RegionState)
regionTable = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE strbufTable #-}
strbufTable :: IORef (Map.Map Int StrBufState)
strbufTable = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE arrayTable #-}
arrayTable :: IORef (Map.Map Int ArrState)
arrayTable = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE ioTable #-}
ioTable :: IORef (Map.Map Int IoState)
ioTable = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE ffiLibTable #-}
ffiLibTable :: IORef (Map.Map Int DL)
ffiLibTable = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE ffiSymTable #-}
ffiSymTable :: IORef (Map.Map Int (FunPtr ()))
ffiSymTable = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE handleCounter #-}
handleCounter :: IORef Int
handleCounter = unsafePerformIO (newIORef 0)

{-# NOINLINE allocStats #-}
allocStats :: IORef (Int, Int)
allocStats = unsafePerformIO (newIORef (0, 0))

{-# NOINLINE allocHookFn #-}
allocHookFn :: IORef (Maybe Value)
allocHookFn = unsafePerformIO (newIORef Nothing)

{-# NOINLINE allocInEvent #-}
allocInEvent :: IORef Bool
allocInEvent = unsafePerformIO (newIORef False)

nextHandle :: IO Int
nextHandle = atomicModifyIORef' handleCounter (\k -> (k + 1, k + 1))

newRegion :: IO (Int, RegionState)
newRegion = do
  ps <- newIORef []
  by <- newIORef 0
  let rs = RegionState ps by
  h <- nextHandle
  modifyIORef' regionTable (Map.insert h rs)
  return (h, rs)

getRegion :: Int -> IO RegionState
getRegion h = do
  m <- readIORef regionTable
  case Map.lookup h m of
    Just r -> return r
    Nothing -> throwVM "invalid region handle"

getStrBuf :: Int -> IO StrBufState
getStrBuf h = do
  m <- readIORef strbufTable
  case Map.lookup h m of
    Just b -> return b
    Nothing -> throwVM "invalid strbuf handle"

getArr :: Int -> IO ArrState
getArr h = do
  m <- readIORef arrayTable
  case Map.lookup h m of
    Just a -> return a
    Nothing -> throwVM "invalid array handle"

getIo :: Int -> IO IoState
getIo h = do
  m <- readIORef ioTable
  case Map.lookup h m of
    Just i -> return i
    Nothing -> throwVM "invalid io handle"

allocEvent :: VMState -> String -> Int64 -> IO ()
allocEvent st kind bytes = do
  inEv <- readIORef allocInEvent
  hook <- readIORef allocHookFn
  case (inEv, hook) of
    (False, Just fn) -> do
      writeIORef allocInEvent True
      _ <- callValue st fn [VStr kind, VInt bytes]
      writeIORef allocInEvent False
    _ -> return ()

systemsNames :: [String]
systemsNames =
  [ "region_new", "region_alloc", "region_free", "region_bytes"
  , "strbuf_new", "strbuf_push", "strbuf_str", "strbuf_len"
  , "arr_new", "arr_push", "arr_get", "arr_set", "arr_len", "arr_pop", "arr_to_list", "arr_from_list"
  , "io_open", "io_read", "io_write", "io_close", "io_eof", "io_seek", "io_flush"
  , "ffi_lib", "ffi_sym", "ffi_call", "ffi_close"
  , "mem_stats", "set_alloc_hook"
  ]

callBuiltin :: VMState -> Int -> [Value] -> IO Value
callBuiltin st bid args
  | isHoPartial bid args = return (VPartial bid args)
  | builtinName bid `elem` systemsNames = systemsBuiltin st (builtinName bid) args
  | otherwise =
  case builtinName bid of
    "$write" -> writeValues st True args
    "puts" -> writeValues st True args
    "print" -> writeValues st True args
    "write0" -> writeValues st False args
    "map" -> hoMapPartial st bid args
    "filter" -> hoFilterPartial st bid args True
    "select" -> hoFilterPartial st bid args True
    "reject" -> hoFilterPartial st bid args False
    "reduce" -> hoReducePartial st bid args
    "foldl" -> hoReducePartial st bid args
    "each" -> hoEachPartial st bid args
    "head" -> case args of
                [VList (x : _)] -> return x
                [VStr (x : _)] -> return (VStr [x])
                [VList []] -> throwVM "head of empty list"
                _ -> throwVM "head expects a list"
    "first" -> callBuiltin st (builtinIdOf' "head") args
    "tail" -> case args of
                [VList (_ : xs)] -> return (VList xs)
                [VStr (_ : xs)] -> return (VStr xs)
                [VList []] -> throwVM "tail of empty list"
                _ -> throwVM "tail expects a list"
    "rest" -> callBuiltin st (builtinIdOf' "tail") args
    "last" -> case args of
                [VList xs] -> if null xs then throwVM "last of empty list" else return (last xs)
                [VStr xs] -> if null xs then throwVM "last of empty string" else return (VStr [last xs])
                _ -> throwVM "last expects a list"
    "init" -> case args of
                [VList xs] -> if null xs then throwVM "init of empty list" else return (VList (init xs))
                _ -> throwVM "init expects a list"
    "reverse" -> case args of
                   [VList xs] -> return (VList (reverse xs))
                   [VStr s] -> return (VStr (reverse s))
                   _ -> throwVM "reverse expects a list or string"
    "sort" -> case args of
                [VList xs] -> return (VList (sortBy valueOrd xs))
                _ -> throwVM "sort expects a list"
    "sum" -> case args of
               [VList xs] -> foldNums xs
               _ -> throwVM "sum expects a list"
    "length" -> case args of
                  [v] -> VInt <$> lengthValue v
                  _ -> throwVM "length expects one argument"
    "len" -> callBuiltin st (builtinIdOf' "length") args
    "to_s" -> case args of [v] -> return (VStr (displayVal v)); _ -> throwVM "to_s expects one argument"
    "to_i" -> case args of [v] -> toIntValue v; _ -> throwVM "to_i expects one argument"
    "to_f" -> case args of [v] -> toFloatValue v; _ -> throwVM "to_f expects one argument"
    "int" -> case args of [v] -> toIntValue v; _ -> throwVM "int expects one argument"
    "float" -> case args of [v] -> toFloatValue v; _ -> throwVM "float expects one argument"
    "str" -> case args of [v] -> return (VStr (displayVal v)); _ -> throwVM "str expects one argument"
    "type_of" -> case args of [v] -> return (VStr (typeName v)); _ -> throwVM "type_of expects one argument"
    "type" -> callBuiltin st (builtinIdOf' "type_of") args
    "class_of" -> callBuiltin st (builtinIdOf' "type_of") args
    "abs" -> case args of
               [VInt n] -> return (VInt (abs n))
               [VFloat d] -> return (VFloat (abs d))
               _ -> throwVM "abs expects a number"
    "min2" -> cmpBuiltin args (== GT)
    "max2" -> cmpBuiltin args (== LT)
    "sqrt" -> case args of [v] -> sqrtOf v; _ -> throwVM "sqrt expects a number"
    "floor" -> case args of [v] -> floorOf v; _ -> throwVM "floor expects a number"
    "ceil" -> case args of [v] -> ceilOf v; _ -> throwVM "ceil expects a number"
    "round" -> case args of [v] -> roundOf v; _ -> throwVM "round expects a number"
    "gets" -> do
      flushOut st
      eof <- isEOF
      if eof
        then return VNil
        else VStr <$> getLine
    "read_line" -> callBuiltin st (builtinIdOf' "gets") args
    "read_all" -> do
      flushOut st
      s <- getContents
      _ <- return (length s)
      return (VStr s)
    "rand" -> do
      r <- nextRand st
      let u = (r `shiftR` 11) .&. maxBound
          d = fromIntegral (u `mod` 9007199254740992) / 9007199254740992.0
      return (VFloat d)
    "rand_int" -> case args of
                    [VInt n] -> do
                      r <- nextRand st
                      if n <= 0 then return (VInt 0) else return (VInt (abs (r `mod` n)))
                    [VFloat d] -> callBuiltin st (builtinIdOf' "rand_int") [VInt (round d)]
                    _ -> throwVM "rand_int expects an integer"
    "srand" -> case args of
                 [v] -> do
                   n <- toNumInt v
                   writeIORef (vmRand st) n
                   return (VInt n)
                 [] -> do
                   t <- getCPUTime
                   writeIORef (vmRand st) (fromIntegral (t `div` 7919) + 12345)
                   return VNil
                 _ -> throwVM "srand expects at most one argument"
    "exit" -> case args of
                [] -> exitWith ExitSuccess
                [v] -> do n <- toNumInt v; exitWith (ExitFailure (fromIntegral n))
                _ -> throwVM "exit expects at most one argument"
    "error" -> throwVM (case args of [v] -> displayVal v; _ -> "error")
    "raise" -> callBuiltin st (builtinIdOf' "error") args
    "now_ms" -> do
      t <- getCPUTime
      return (VInt (fromIntegral (t `div` 1000000000)))
    "time_ms" -> callBuiltin st (builtinIdOf' "now_ms") args
    "sleep_ms" -> case args of
                    [v] -> do
                      n <- toNumInt v
                      threadDelay (fromIntegral (max 0 n * 1000))
                      return VNil
                    _ -> throwVM "sleep_ms expects an integer"
    "join" -> builtinJoin args
    "split" -> builtinSplit args
    "upcase" -> case args of [VStr s] -> return (VStr (map toUpper s)); [v] -> return (VStr (map toUpper (displayVal v))); _ -> throwVM "upcase expects a string"
    "downcase" -> case args of [VStr s] -> return (VStr (map toLower s)); [v] -> return (VStr (map toLower (displayVal v))); _ -> throwVM "downcase expects a string"
    "strip" -> case args of [VStr s] -> return (VStr (trimWs s)); [v] -> return (VStr (trimWs (displayVal v))); _ -> throwVM "strip expects a string"
    "env" -> case args of
               [VStr name] -> do
                 mv <- lookupEnv name
                 return (case mv of Just v -> VStr v; Nothing -> VNil)
               [VSym name] -> callBuiltin st bid [VStr name]
               _ -> throwVM "env expects a string"
    "zip" -> builtinZip args
    "flatten" -> case args of [VList xs] -> return (VList (concatMap flattenOne xs)); _ -> throwVM "flatten expects a list"
    "range_list" -> case args of
                      [a, b] -> makeRange a b True
                      [a] -> makeRange (VInt 0) a True
                      _ -> throwVM "range_list expects one or two arguments"
    "is_nil" -> case args of [v] -> return (VBool (isNilVal v)); _ -> throwVM "is_nil expects one argument"
    "replace" -> case args of
                   [VStr s, VStr old, VStr new] -> return (VStr (replaceAll old new s))
                   [v, old, new] -> return (VStr (replaceAll (displayVal old) (displayVal new) (displayVal v)))
                   _ -> throwVM "replace expects (string, old, new)"
    "substring" -> case args of
                     [v, start] -> substringOf v start Nothing
                     [v, start, len] -> substringOf v start (Just len)
                     _ -> throwVM "substring expects (string, start[, len])"
    "index_of" -> case args of
                    [VStr s, VStr sub] -> return (VInt (findIndexStr sub s))
                    [VList xs, v] -> return (VInt (findIndexVal v xs))
                    [v, sub] -> return (VInt (findIndexStr (displayVal sub) (displayVal v)))
                    _ -> throwVM "index_of expects (collection, item)"
    "take" -> case args of
                [VInt n, VList xs] -> return (VList (take (fromIntegral n) xs))
                [VList xs, VInt n] -> return (VList (take (fromIntegral n) xs))
                [VInt n, VStr s] -> return (VStr (take (fromIntegral n) s))
                [VStr s, VInt n] -> return (VStr (take (fromIntegral n) s))
                _ -> throwVM "take expects (n, collection)"
    "drop" -> case args of
                [VInt n, VList xs] -> return (VList (drop (fromIntegral n) xs))
                [VList xs, VInt n] -> return (VList (drop (fromIntegral n) xs))
                [VInt n, VStr s] -> return (VStr (drop (fromIntegral n) s))
                [VStr s, VInt n] -> return (VStr (drop (fromIntegral n) s))
                _ -> throwVM "drop expects (n, collection)"
    "any" -> hoPredicate st bid args False True
    "all" -> hoPredicate st bid args True False
    "min_list" -> case args of
                    [VList []] -> throwVM "min of empty list"
                    [VList xs] -> return (minimumByVal xs)
                    _ -> throwVM "min_list expects a list"
    "max_list" -> case args of
                    [VList []] -> throwVM "max of empty list"
                    [VList xs] -> return (maximumByVal xs)
                    _ -> throwVM "max_list expects a list"
    "gcd" -> case args of
               [a, b] -> do x <- toNumInt a; y <- toNumInt b; return (VInt (gcdI x y))
               _ -> throwVM "gcd expects two integers"
    "clamp" -> case args of
                 [VInt x, VInt lo, VInt hi] -> return (VInt (max lo (min hi x)))
                 [VFloat x, lo, hi] -> do d <- toNumDouble (VFloat x); l <- toNumDouble lo; h <- toNumDouble hi; return (VFloat (max l (min h d)))
                 [x, lo, hi] -> do d <- toNumDouble x; l <- toNumDouble lo; h <- toNumDouble hi; return (VFloat (max l (min h d)))
                 _ -> throwVM "clamp expects (value, lo, hi)"
    "merge" -> case args of
                 [VDict a, VDict b] -> return (VDict (foldl (\ acc (k, v) -> dictStore k v acc) a b))
                 _ -> throwVM "merge expects two dicts"
    "assert" -> case args of
                  [VBool True] -> return VNil
                  [VBool False] -> throwVM "assertion failed"
                  [VBool False, msg] -> throwVM (displayVal msg)
                  [VBool True, _] -> return VNil
                  _ -> throwVM "assert expects a boolean"
    "panic" -> case args of
                 [msg] -> throwVM (displayVal msg)
                 [] -> throwVM "panic"
                 _ -> throwVM "panic expects one message"
    "try" -> case args of
               [body, handler] ->
                 catch (callValue st body []) (\(VMError msg) -> callValue st handler [VStr msg])
               _ -> throwVM "try expects a body and a handler"
    "ref" -> case args of
               [v] -> VCell <$> newIORef v
               _ -> throwVM "ref expects one value"
    "to_a" -> case args of
                [VDict xs] -> return (VList [VList [k, v] | (k, v) <- xs])
                [VList xs] -> return (VList xs)
                [v] -> return (VList [v])
                _ -> throwVM "to_a expects one argument"
    "entries" -> callBuiltin st (builtinIdOf' "to_a") args
    "uring_available" -> VBool <$> ioUringAvailable
    "http_get" -> case args of
                    [VStr url] -> responseToValue <$> httpGet url
                    _ -> throwVM "http_get expects a url"
    "http_post" -> case args of
                     [VStr url, body] -> responseToValue <$> httpPost url (displayVal body)
                     _ -> throwVM "http_post expects (url, body)"
    "sha256" -> case args of
                  [v] -> VStr <$> sha256Hex (BS.pack (map (fromIntegral . fromEnum) (displayVal v)))
                  _ -> throwVM "sha256 expects one value"
    "base64_encode" -> case args of
                         [v] -> return (VStr (base64Encode (BS.pack (map (fromIntegral . fromEnum) (displayVal v)))))
                         _ -> throwVM "base64_encode expects one value"
    "base64_decode" -> case args of
                         [v] -> return (VStr (map (toEnum . fromIntegral) (BS.unpack (base64Decode (displayVal v)))))
                         _ -> throwVM "base64_decode expects one string"
    "random_bytes" -> case args of
                        [VInt n] -> do
                          bytes <- randomBytesIO (fromIntegral (max 0 n))
                          return (VStr (map (toEnum . fromIntegral) (BS.unpack bytes)))
                        _ -> throwVM "random_bytes expects a count"
    "marshal" -> case args of
                   [v] -> do
                     bytes <- marshalValue v
                     return (VStr (map (toEnum . fromIntegral) (BS.unpack bytes)))
                   _ -> throwVM "marshal expects one value"
    "unmarshal" -> case args of
                     [v] -> do
                       let bytes = BS.pack (map (fromIntegral . fromEnum) (displayVal v))
                       r <- unmarshalValue bytes
                       case r of
                         Left err -> throwVM err
                         Right val -> return val
                     _ -> throwVM "unmarshal expects one string"
    "remote_eval" -> case args of
                       [VStr host, VInt port, VStr source] -> do
                         opened <- openConn host (fromIntegral port) False
                         case opened of
                           Left err -> throwVM err
                           Right conn -> do
                             let payload = BS.pack (map (fromIntegral . fromEnum) source)
                             _ <- sendConn conn (prefixLen (BS.length payload))
                             _ <- sendConn conn payload
                             lenBytes <- recvExactly conn 4
                             let len = decodeLen lenBytes
                             body <- recvExactly conn len
                             closeConn conn
                             r <- unmarshalValue body
                             case r of
                               Left err -> throwVM err
                               Right v -> return v
                       _ -> throwVM "remote_eval expects (host, port, source)"
    "spawn" -> case args of
                 [f] -> do
                   mv <- newEmptyMVar
                   n <- nextConcHandle
                   modifyIORef' threadTable (Map.insert n mv)
                   _ <- forkIO $ (callValue st f []) `catchAny` (\_ -> return VNil) >>= \r -> putMVar mv (Just r)
                   return (VInt (fromIntegral n))
                 _ -> throwVM "spawn expects a function"
    "await" -> case args of
                [VInt h] -> do
                  table <- readIORef threadTable
                  case Map.lookup (fromIntegral h) table of
                    Just mv -> do
                      mr <- takeMVar mv
                      return (maybe VNil id mr)
                    Nothing -> throwVM "invalid thread handle"
                _ -> throwVM "await expects a thread handle"
    "channel" -> case args of
                   [] -> do
                     ch <- newChan
                     n <- nextConcHandle
                     modifyIORef' chanTable (Map.insert n ch)
                     return (VInt (fromIntegral n))
                   _ -> throwVM "channel takes no arguments"
    "send" -> case args of
                [VInt h, v] -> do
                  table <- readIORef chanTable
                  case Map.lookup (fromIntegral h) table of
                    Just ch -> writeChan ch v >> return v
                    Nothing -> throwVM "invalid channel handle"
                _ -> throwVM "send expects (channel, value)"
    "recv" -> case args of
                [VInt h] -> do
                  table <- readIORef chanTable
                  case Map.lookup (fromIntegral h) table of
                    Just ch -> readChan ch
                    Nothing -> throwVM "invalid channel handle"
                _ -> throwVM "recv expects a channel"
    "step" -> case args of
                [VInt n, VList xs] | n > 0 -> return (VList (everyNth n xs))
                [VList xs, VInt n] | n > 0 -> return (VList (everyNth n xs))
                [VInt _, VList xs] -> return (VList xs)
                _ -> throwVM "step expects (n, list)"
    "each_with_index" -> case args of
                           [f, VList xs] -> do
                             mapM_ (\(i, x) -> callValue st f [x, VInt (fromIntegral i)] >> return ()) (zip [0 :: Int ..] xs)
                             return (VList xs)
                           _ -> throwVM "each_with_index expects (function, list)"
    "to_h" -> case args of
                [VList pairs] -> return (VDict [(k, v) | VList [k, v] <- pairs])
                [VDict d] -> return (VDict d)
                _ -> throwVM "to_h expects a list of pairs"
    "min_by" -> extremeBy st args LT
    "max_by" -> extremeBy st args GT
    "sqlite_open" -> case args of
                       [VStr path] -> do
                         r <- openDB path
                         case r of
                           Left err -> throwVM err
                           Right h -> return (VInt (fromIntegral h))
                       _ -> throwVM "sqlite_open expects a path"
    "sqlite_exec" -> case args of
                       [VInt h, VStr sql] -> do
                         r <- execSQL (fromIntegral h) sql
                         case r of
                           Left err -> throwVM err
                           Right n -> return (VInt (fromIntegral n))
                       _ -> throwVM "sqlite_exec expects (handle, sql)"
    "sqlite_query" -> case args of
                        [VInt h, VStr sql] -> do
                          r <- querySQL (fromIntegral h) sql
                          case r of
                            Left err -> throwVM err
                            Right rows -> return (VList (map rowValue rows))
                        _ -> throwVM "sqlite_query expects (handle, sql)"
    "sqlite_close" -> case args of
                        [VInt h] -> closeDB (fromIntegral h) >> return VNil
                        _ -> throwVM "sqlite_close expects a handle"
    "http_request" -> case args of
                        [VStr method, VStr url, body, VDict hdrs] -> do
                          let headers = [ (displayVal k, displayVal v) | (k, v) <- hdrs ]
                          responseToValue <$> httpRequest method url (displayVal body) headers
                        _ -> throwVM "http_request expects (method, url, body, headers)"
    "dict_from" -> case args of
                     [VList pairs] -> return (VDict [(k, v) | VList [k, v] <- pairs])
                     _ -> throwVM "dict_from expects a list of pairs"
    "deref" -> case args of
                 [VCell r] -> readIORef r
                 [v] -> return v
                 _ -> throwVM "deref expects one argument"
    "set_ref" -> case args of
                   [VCell r, v] -> writeIORef r v >> return v
                   _ -> throwVM "set_ref expects (ref, value)"
    "sort_by" -> case args of
                   [f, VList xs] -> do
                     keys <- mapM (\x -> callValue st f [x]) xs
                     let keyed = sortBy (\(k1, _) (k2, _) -> valueOrd k1 k2) (zip keys xs)
                     return (VList (map snd keyed))
                   _ -> throwVM "sort_by expects (function, list)"
    "group_by" -> case args of
                    [f, VList xs] -> do
                      keys <- mapM (\x -> callValue st f [x]) xs
                      let pairs = zip keys xs
                          grouped = foldl (\acc (k, v) -> dictStore k (case dictLookup k acc of Just (VList old) -> VList (old ++ [v]); _ -> VList [v]) acc) [] pairs
                      return (VDict grouped)
                    _ -> throwVM "group_by expects (function, list)"
    "chunk" -> case args of
                 [VInt n, VList xs] | n > 0 -> return (VList (map VList (chunksOf (fromIntegral n) xs)))
                 [VList xs, VInt n] | n > 0 -> return (VList (map VList (chunksOf (fromIntegral n) xs)))
                 _ -> throwVM "chunk expects (size, list)"
    "window" -> case args of
                  [VInt n, VList xs] | n > 0 -> return (VList (map VList (windowsOf (fromIntegral n) xs)))
                  _ -> throwVM "window expects (size, list)"
    "uniq" -> case args of
                [VList xs] -> return (VList (uniqVals xs))
                _ -> throwVM "uniq expects a list"
    "count" -> case args of
                 [VList xs, v] -> return (VInt (fromIntegral (length (filter (valueEq v) xs))))
                 [v, VList xs] -> return (VInt (fromIntegral (length (filter (valueEq v) xs))))
                 _ -> throwVM "count expects (list, value)"
    "zip_with" -> case args of
                    [f, VList a, VList b] -> VList <$> mapM (\(x, y) -> callValue st f [x, y]) (zip a b)
                    _ -> throwVM "zip_with expects (function, list, list)"
    "flat_map" -> case args of
                    [f, VList xs] -> do
                      ys <- mapM (\x -> callValue st f [x]) xs
                      return (VList (concatMap flattenOne ys))
                    _ -> throwVM "flat_map expects (function, list)"
    "partition" -> case args of
                     [f, VList xs] -> do
                       flags <- mapM (\x -> truthy <$> callValue st f [x]) xs
                       let yes = [x | (x, fl) <- zip xs flags, fl]
                           no = [x | (x, fl) <- zip xs flags, not fl]
                       return (VList [VList yes, VList no])
                     _ -> throwVM "partition expects (function, list)"
    "read_file" -> case args of
                     [VStr path] -> do
                       exist <- doesFileExist path
                       if exist then VStr <$> readFile path else throwVM ("no such file: " ++ path)
                     _ -> throwVM "read_file expects a path"
    "write_file" -> case args of
                      [VStr path, content] -> writeFile path (displayVal content) >> return VNil
                      _ -> throwVM "write_file expects (path, content)"
    "append_file" -> case args of
                       [VStr path, content] -> appendFile path (displayVal content) >> return VNil
                       _ -> throwVM "append_file expects (path, content)"
    "file_exists" -> case args of
                       [VStr path] -> VBool <$> doesFileExist path
                       _ -> throwVM "file_exists expects a path"
    "system" -> case args of
                  [VStr cmd] -> do
                    flushOut st
                    code <- rawSystem "sh" ["-c", cmd]
                    return (VInt (fromIntegral (exitCodeNum code)))
                  _ -> throwVM "system expects a command string"
    "capture" -> case args of
                   [VStr cmd] -> do
                     flushOut st
                     (code, out, _err) <- readProcessWithExitCode "sh" ["-c", cmd] ""
                     return (VStr out)
                   _ -> throwVM "capture expects a command string"
    "&" -> case args of
             [a, b] -> opBitAnd a b
             _ -> throwVM "wrong number of arguments for &"
    "^" -> case args of
             [a, b] -> opBitXor a b
             _ -> throwVM "wrong number of arguments for ^"
    ">>" -> case args of
             [a, b] -> opShiftR a b
             _ -> throwVM "wrong number of arguments for >>"
    "bnot" -> case args of
             [a] -> opBnot a
             _ -> throwVM "bnot expects one argument"
    "items" -> case args of
             [v] -> return (iterateAll v)
             _ -> throwVM "iterate expects one argument"
    "slice" -> case args of
             [coll, lo, hi] -> sliceValue coll lo hi
             _ -> throwVM "slice expects (collection, lo, hi)"
    "sprintf" -> case args of
             (VStr fmt : rest) -> return (VStr (sprintfRun fmt rest))
             _ -> throwVM "sprintf expects a format string"
    "int_of_base" -> case args of
             [VStr str, VInt base] -> intOfBase str base
             _ -> throwVM "int_of_base expects (string, base)"
    "to_s_base" -> case args of
             [VInt n, VInt base] -> toSBase n base
             _ -> throwVM "to_s_base expects (number, base)"
             [VStr path] -> do
               bs <- BS.readFile path
               return (VList (map (VInt . fromIntegral) (BS.unpack bs)))
             _ -> throwVM "read_bytes expects a path"
    "write_bytes" -> case args of
             [VStr path, VList bytes] -> do
               let byteVals = map byteOf bytes
                   byteOf v = case v of
                                VInt n -> fromIntegral (n .&. 255) :: Word8
                                _ -> 0
               BS.writeFile path (BS.pack byteVals)
               return (VInt (fromIntegral (length bytes)))
             _ -> throwVM "write_bytes expects (path, bytes)"
    "file_size" -> case args of
             [VStr path] -> do
               size <- getFileSize path
               return (VInt (fromIntegral size))
             _ -> throwVM "file_size expects a path"
    "file_delete" -> case args of
             [VStr path] -> do
               removeFile path
               return VNil
             _ -> throwVM "file_delete expects a path"
    "dir_list" -> case args of
             [VStr path] -> do
               names <- listDirectory path
               return (VList (map VStr (sort names)))
             _ -> throwVM "dir_list expects a directory path"
    "io_read_byte" -> case args of
             [h] -> do
               ioSt <- getIo (fromIntegral (case h of VInt n -> n; _ -> 0))
               fh <- readIORef (ioHandle ioSt)
               b <- BS.hGet fh 1
               case BS.uncons b of
                 Just (w, _) -> return (VInt (fromIntegral w))
                 Nothing -> return VNil
             _ -> throwVM "io_read_byte expects a handle"
    "io_write_byte" -> case args of
             [h, VInt n] -> do
               ioSt <- getIo (fromIntegral (case h of VInt n2 -> n2; _ -> 0))
               fh <- readIORef (ioHandle ioSt)
               BS.hPut fh (BS.pack [fromIntegral (n .&. 255)])
               return (VInt 1)
             _ -> throwVM "io_write_byte expects (handle, byte)"
    "read_bytes" -> case args of
             [VStr [c]] -> return (VInt (fromIntegral (ord c)))
             [VStr (c : _)] -> return (VInt (fromIntegral (ord c)))
             [VStr []] -> throwVM "ord expects a non-empty string"
             _ -> throwVM "ord expects a string"
    "ord" -> case args of
             [VStr [c]] -> return (VInt (fromIntegral (ord c)))
             [VStr (c : _)] -> return (VInt (fromIntegral (ord c)))
             [VStr []] -> throwVM "ord expects a non-empty string"
             _ -> throwVM "ord expects a string"
    "chr" -> case args of
             [VInt n] -> return (VStr [chr (fromIntegral (n .&. 0x10FFFF))])
             _ -> throwVM "chr expects a codepoint"
    "+" -> case args of [a, b] -> opAdd a b; _ -> throwVM "wrong number of arguments for +"
    "-" -> builtinSub args
    "*" -> case args of [a, b] -> opMul a b; _ -> throwVM "wrong number of arguments for *"
    "/" -> case args of [a, b] -> opDiv a b; _ -> throwVM "wrong number of arguments for /"
    "%" -> case args of [a, b] -> opMod a b; _ -> throwVM "wrong number of arguments for %"
    "**" -> case args of [a, b] -> opPow a b; _ -> throwVM "wrong number of arguments for **"
    "++" -> case args of [a, b] -> opConcat a b; _ -> throwVM "wrong number of arguments for ++"
    "==" -> case args of [a, b] -> return (VBool (valueEq a b)); _ -> throwVM "wrong number of arguments for =="
    "!=" -> case args of [a, b] -> return (VBool (not (valueEq a b))); _ -> throwVM "wrong number of arguments for !="
    "<" -> case args of [a, b] -> opCmp "<" a b; _ -> throwVM "wrong number of arguments for <"
    ">" -> case args of [a, b] -> opCmp ">" a b; _ -> throwVM "wrong number of arguments for >"
    "<=" -> case args of [a, b] -> opCmp "<=" a b; _ -> throwVM "wrong number of arguments for <="
    ">=" -> case args of [a, b] -> opCmp ">=" a b; _ -> throwVM "wrong number of arguments for >="
    other -> throwVM ("unknown builtin " ++ other)

rowValue :: [(String, SQLValue)] -> Value
rowValue fields = VDict [(VStr k, sqlValue v) | (k, v) <- fields]

sqlValue :: SQLValue -> Value
sqlValue (SQLInt n) = VInt n
sqlValue (SQLFloat d) = VFloat d
sqlValue (SQLText s) = VStr s
sqlValue SQLNull = VNil

responseToValue :: HTTPResponse -> Value
responseToValue r = VDict
  [ (VStr "status", VInt (fromIntegral (hrStatus r)))
  , (VStr "body", VStr (hrBody r))
  , (VStr "headers", VDict [(VStr k, VStr v) | (k, v) <- hrHeaders r])
  , (VStr "ok", VBool (hrStatus r >= 200 && hrStatus r < 300))
  , (VStr "raw", VStr (hrRaw r))
  ]

isHoPartial :: Int -> [Value] -> Bool
isHoPartial bid args =
  let n = builtinName bid
      hoNames = ["map", "filter", "select", "reject", "reduce", "foldl", "each"
                , "sort_by", "group_by", "flat_map", "partition", "zip_with", "any", "all", "min_by", "max_by", "each_with_index"]
  in n `elem` hoNames && case args of
       [v] -> isCallableVal v
       [v, _] -> n == "zip_with" && isCallableVal v
       _ -> False

isCallableVal :: Value -> Bool
isCallableVal (VFunc _ _) = True
isCallableVal (VBuiltin _) = True
isCallableVal (VPartial _ _) = True
isCallableVal _ = False

callableShape :: Value -> Bool
callableShape (VFunc _ _) = True
callableShape (VBuiltin _) = True
callableShape (VPartial _ _) = True
callableShape (VDict xs) = isClassDict xs
callableShape (VCell _) = True
callableShape _ = False

sqrtOf :: Value -> IO Value
sqrtOf v = do d <- toNumDouble v; return (VFloat (sqrt d))

floorOf :: Value -> IO Value
floorOf v = do d <- toNumDouble v; return (VInt (floor d))

ceilOf :: Value -> IO Value
ceilOf v = do d <- toNumDouble v; return (VInt (ceiling d))

roundOf :: Value -> IO Value
roundOf v = do n <- toNumInt v; return (VInt n)

builtinIdOf' :: String -> Int
builtinIdOf' name =
  case builtinIdOf name of
    Just i -> i
    Nothing -> -1

isNilVal :: Value -> Bool
isNilVal VNil = True
isNilVal _ = False

trimWs :: String -> String
trimWs = f . f
  where
    f = reverse . dropWhile isSpace

builtinSub :: [Value] -> IO Value
builtinSub [a] = case a of
                   VInt n -> return (VInt (negate n))
                   VFloat d -> return (VFloat (negate d))
                   _ -> throwVM "undefined unary -"
builtinSub [a, b] = opSub a b
builtinSub _ = throwVM "wrong number of arguments for -"

cmpBuiltin :: [Value] -> (Ordering -> Bool) -> IO Value
cmpBuiltin [a, b] preferB =
  if preferB (valueOrd a b) then return b else return a
cmpBuiltin _ _ = throwVM "min2/max2 expect two arguments"

foldNums :: [Value] -> IO Value
foldNums [] = return (VInt 0)
foldNums xs = do
  ds <- mapM toNumDouble xs
  if all isIntVal xs
    then do
      ns <- mapM toNumInt xs
      return (VInt (sum ns))
    else return (VFloat (sum ds))

toIntValue :: Value -> IO Value
toIntValue (VInt n) = return (VInt n)
toIntValue (VFloat d) = return (VInt (round d))
toIntValue (VBool b) = return (VInt (if b then 1 else 0))
toIntValue (VStr s) = return (VInt (parseIntPrefix s))
toIntValue VNil = return (VInt 0)
toIntValue v = throwVM ("cannot convert to Int: " ++ typeName v)

parseIntPrefix :: String -> Int64
parseIntPrefix s0 =
  let (signCh, rest0) = case s0 of
        ('-' : r) -> (-1, r)
        ('+' : r) -> (1, r)
        _ -> (1, s0)
      ds = takeWhile isDigit rest0
  in if null ds
       then 0
       else signCh * foldl (\ acc c -> acc * 10 + fromIntegral (ord c - ord '0')) 0 ds

toFloatValue :: Value -> IO Value
toFloatValue (VInt n) = return (VFloat (fromIntegral n))
toFloatValue (VFloat d) = return (VFloat d)
toFloatValue (VStr s) =
  case reads s of
    ((d, _) : _) -> return (VFloat d)
    [] -> return (VFloat 0)
toFloatValue (VSym s) = toFloatValue (VStr s)
toFloatValue VNil = return (VFloat 0)
toFloatValue v = throwVM ("cannot convert " ++ typeName v ++ " to Float")

splitCallArgs :: [Value] -> IO (Value, Value)
splitCallArgs [f, VList xs] = return (f, VList xs)
splitCallArgs [VList xs, f] = return (f, VList xs)
splitCallArgs args = throwVM ("expected (function, list); got " ++ show (map typeName args))

hoMap :: VMState -> [Value] -> IO Value
hoMap st [f, VDict xs] = do
  ys <- mapM (\(k, v) -> callKeyVal st f k v) xs
  return (VList ys)
hoMap st args = do
  (f, VList xs) <- splitCallArgs args
  ys <- mapM (callValue st f . (: [])) xs
  return (VList ys)
  where
    _ = st

hoFilter :: VMState -> [Value] -> Bool -> IO Value
hoFilter st [f, VDict xs] keep = do
  flags <- mapM (\(k, v) -> do r <- callKeyVal st f k v; return (truthy r == keep)) xs
  return (VDict [kv | (kv, fl) <- zip xs flags, fl])
hoFilter st args keep = do
  (f, VList xs) <- splitCallArgs args
  flags <- mapM (\ x -> do r <- callValue st f [x]; return (truthy r == keep)) xs
  return (VList [x | (x, fl) <- zip xs flags, fl])

hoEach :: VMState -> [Value] -> IO Value
hoEach st [f, dict@(VDict xs)] = do
  forM_ xs (\(k, v) -> callKeyVal st f k v >> return ())
  return dict
hoEach st args = do
  (f, VList xs) <- splitCallArgs args
  forM_ xs (\ x -> callValue st f [x] >> return ())
  return (VList xs)

callKeyVal :: VMState -> Value -> Value -> Value -> IO Value
callKeyVal st f k v =
  if calleeArity st f == Just 1
    then callValue st f [VList [k, v]]
    else callValue st f [k, v]

calleeArity :: VMState -> Value -> Maybe Int
calleeArity st (VFunc idx _) = Just (codeArity (vmCodes st ! idx))
calleeArity _ _ = Nothing

hoReduce :: VMState -> [Value] -> IO Value
hoReduce st args =
  case args of
    [f, init, VList xs] -> foldStep f init xs
    [VList xs, f, init] -> foldStep f init xs
    [f, VList (x : xs)] -> foldStep f x xs
    [VList (x : xs), f] -> foldStep f x xs
    [_, VList []] -> throwVM "reduce of empty list"
    _ -> throwVM "reduce expects a function and a list"
  where
    foldStep f init xs = foldlStep f init xs
    foldlStep _ acc [] = return acc
    foldlStep f acc (x : rest) = do
      acc' <- callValue st f [acc, x]
      foldlStep f acc' rest

hoMapPartial :: VMState -> Int -> [Value] -> IO Value
hoMapPartial st bid [f] = return (VPartial bid [f])
hoMapPartial st _ args = hoMap st args

hoFilterPartial :: VMState -> Int -> [Value] -> Bool -> IO Value
hoFilterPartial st bid [f] keep = return (VPartial (if keep then builtinIdOf' "filter" else builtinIdOf' "reject") [f])
hoFilterPartial st _ args keep = hoFilter st args keep

hoEachPartial :: VMState -> Int -> [Value] -> IO Value
hoEachPartial st bid [f] = return (VPartial bid [f])
hoEachPartial st _ args = hoEach st args

hoReducePartial :: VMState -> Int -> [Value] -> IO Value
hoReducePartial st bid args@[f, VList _] = hoReduce st args
hoReducePartial st bid args@[VList _, f] = hoReduce st args
hoReducePartial _ bid [f] = return (VPartial bid [f])
hoReducePartial _ bid [f, init] = return (VPartial bid [f, init])
hoReducePartial st _ args = hoReduce st args

builtinJoin :: [Value] -> IO Value
builtinJoin [VStr sep, VList xs] = return (VStr (intercalate sep (map displayVal xs)))
builtinJoin [VList xs, VStr sep] = return (VStr (intercalate sep (map displayVal xs)))
builtinJoin [VList xs] = return (VStr (intercalate "" (map displayVal xs)))
builtinJoin _ = throwVM "join expects a separator and a list"

builtinSplit :: [Value] -> IO Value
builtinSplit [VStr sep, VStr s]
  | null sep = return (VList (map (\ c -> VStr [c]) s))
  | otherwise = return (VList (map VStr (splitOn sep s)))
builtinSplit [VStr s] = return (VList (map VStr (words s)))
builtinSplit _ = throwVM "split expects separator and string"

builtinZip :: [Value] -> IO Value
builtinZip [VList a, VList b] = return (VList [VList [x, y] | (x, y) <- zip a b])
builtinZip _ = throwVM "zip expects two lists"

flattenOne :: Value -> [Value]
flattenOne (VList xs) = concatMap flattenOne xs
flattenOne v = [v]

substringOf :: Value -> Value -> Maybe Value -> IO Value
substringOf v start mlen = do
  s0 <- toNumInt start
  let s = displayVal v
      n = length s
      i = max 0 (min n (fromIntegral s0))
  case mlen of
    Nothing -> return (VStr (drop i s))
    Just lenVal -> do
      l <- toNumInt lenVal
      return (VStr (take (max 0 (fromIntegral l)) (drop i s)))

findIndexStr :: String -> String -> Int64
findIndexStr sub s = go 0 s
  where
    go i str
      | sub `isPrefixOf` str = fromIntegral i
      | null str = -1
      | otherwise = go (i + 1) (tail str)

findIndexVal :: Value -> [Value] -> Int64
findIndexVal v xs = go 0 xs
  where
    go _ [] = -1
    go i (y : ys) = if valueEq v y then fromIntegral i else go (i + 1) ys

hoPredicate :: VMState -> Int -> [Value] -> Bool -> Bool -> IO Value
hoPredicate st bid [f] _ _ = return (VPartial bid [f])
hoPredicate st _ args emptyResult _ = do
  (f, VList xs) <- splitCallArgs args
  results <- mapM (\ x -> truthy <$> callValue st f [x]) xs
  if null results
    then return (VBool emptyResult)
    else return (VBool (if emptyResult then and results else or results))

minimumByVal :: [Value] -> Value
minimumByVal (x : xs) = foldl (\ acc y -> if valueOrd acc y == GT then y else acc) x xs
minimumByVal [] = VNil

maximumByVal :: [Value] -> Value
maximumByVal (x : xs) = foldl (\ acc y -> if valueOrd acc y == LT then y else acc) x xs
maximumByVal [] = VNil

gcdI :: Int64 -> Int64 -> Int64
gcdI a b
  | b == 0 = abs a
  | otherwise = gcdI b (a `mod` b)

callMethod :: VMState -> Value -> String -> [Value] -> IO Value
callMethod st recv name args =
  case recv of
    VObject fields cls -> objectDispatch st fields cls name args
    VDict xs
      | isClassDict xs -> classDispatch st recv name args
    _ -> plainMethod st recv name args

isClassDict :: [(Value, Value)] -> Bool
isClassDict xs =
  case dictLookup (VSym "__class") xs of
    Just (VBool True) -> True
    _ -> False

classLookup :: String -> [(Value, Value)] -> IO (Maybe Value)
classLookup key xs =
  case dictLookup (VSym key) xs of
    Just v -> return (Just v)
    Nothing ->
      case dictLookup (VStr key) xs of
        Just v -> return (Just v)
        Nothing ->
          case dictLookup (VSym "__parent") xs of
            Just (VDict parent) -> classLookup key parent
            Just (VObject _ parent) -> classLookup key (dictPairs parent)
            _ -> return Nothing

classDispatch :: VMState -> Value -> String -> [Value] -> IO Value
classDispatch st cls name args
  | name == "new" = do
      fieldsRef <- newIORef []
      let obj = VObject fieldsRef cls
      minit <- classLookup "init" (dictPairs cls)
      case minit of
        Just initFn -> callValue st initFn (obj : args) >> return obj
        Nothing -> return obj
  | name == "class_name" =
      return (VStr (classDisplayName cls))
  | otherwise = do
      mm <- classLookup name (dictPairs cls)
      case mm of
        Just f -> callValue st f (cls : args)
        Nothing -> throwVM ("undefined class method `" ++ name ++ "'")

objectDispatch :: VMState -> IORef [(String, Value)] -> Value -> String -> [Value] -> IO Value
objectDispatch st fieldsRef cls name args
  | "__field_" `isPrefixOf` name = do
      fields <- readIORef fieldsRef
      return (maybe VNil id (lookup (drop 8 name) fields))
  | "__setfield_" `isPrefixOf` name = do
      let fld = drop 11 name
      case args of
        [v] -> do
          fields <- readIORef fieldsRef
          let fields' = if any (\(k, _) -> k == fld) fields
                         then map (\(k, old) -> if k == fld then (k, v) else (k, old)) fields
                         else fields ++ [(fld, v)]
          writeIORef fieldsRef fields'
          return v
        _ -> throwVM "field assignment expects one value"
  | "__super_" `isPrefixOf` name = do
      let (dname, real) = case break (== '.') (drop 8 name) of
                            (d, '.' : r) -> (d, r)
                            (d, _) -> ("", d)
      case findSuperParent cls dname of
        Nothing -> throwVM ("no superclass method `" ++ real ++ "'")
        Just parentCls -> do
          mm <- classLookup real (dictPairs parentCls)
          case mm of
            Just f -> callValue st f (VObject fieldsRef cls : args)
            Nothing -> throwVM ("no superclass method `" ++ real ++ "'")
  | not (null name) && last name == '=' && length name > 1 = do
      mm <- classLookup name (dictPairs cls)
      case mm of
        Just f -> callValue st f (VObject fieldsRef cls : args)
        Nothing -> do
          let fld = init name
          fields <- readIORef fieldsRef
          case args of
            [v] -> do
              let fields' = if any (\(k, _) -> k == fld) fields
                             then map (\(k, old) -> if k == fld then (k, v) else (k, old)) fields
                             else fields ++ [(fld, v)]
              writeIORef fieldsRef fields'
              return v
            _ -> throwVM "field assignment expects one value"
  | otherwise = do
      mm <- classLookup name (dictPairs cls)
      case mm of
        Just f -> callValue st f (VObject fieldsRef cls : args)
        Nothing -> do
          fields <- readIORef fieldsRef
          case lookup name fields of
            Just v
              | not (null args) && isCallableVal v -> callValue st v args
              | otherwise -> return v
            Nothing -> throwVM ("undefined method `" ++ name ++ "' for " ++ "<" ++ classDisplayName cls ++ " object>")

findSuperParent :: Value -> String -> Maybe Value
findSuperParent cls dname
  | null dname = parentClassOf cls
  | otherwise =
      let nm = case dictLookup (VSym "__name") (dictPairs cls) of
                 Just (VStr n) -> Just n
                 Just (VSym n) -> Just n
                 _ -> case dictLookup (VStr "__name") (dictPairs cls) of
                        Just (VStr n) -> Just n
                        _ -> Nothing
      in if nm == Just dname
           then parentClassOf cls
           else case parentClassOf cls of
                  Just pv -> findSuperParent pv dname
                  Nothing -> Nothing

parentClassOf :: Value -> Maybe Value
parentClassOf cls =
  case dictLookup (VSym "__parent") (dictPairs cls) of
    Just v -> Just v
    Nothing -> case dictLookup (VStr "__parent") (dictPairs cls) of
                 Just v -> Just v
                 Nothing -> Nothing


hoSortBy :: VMState -> [Value] -> Value -> IO Value
hoSortBy st args recv = callBuiltin st (builtinIdOf' "sort_by") (args ++ [recv])

hoGroupBy :: VMState -> [Value] -> Value -> IO Value
hoGroupBy st args recv = callBuiltin st (builtinIdOf' "group_by") (args ++ [recv])

hoFlatMap :: VMState -> [Value] -> Value -> IO Value
hoFlatMap st args recv = callBuiltin st (builtinIdOf' "flat_map") (args ++ [recv])

hoPartition :: VMState -> [Value] -> Value -> IO Value
hoPartition st args recv = callBuiltin st (builtinIdOf' "partition") (args ++ [recv])

hoChunk :: VMState -> [Value] -> Value -> IO Value
hoChunk st args recv = callBuiltin st (builtinIdOf' "chunk") (args ++ [recv])

hoWindow :: VMState -> [Value] -> Value -> IO Value
hoWindow st args recv = callBuiltin st (builtinIdOf' "window") (args ++ [recv])

hoZipWith :: VMState -> [Value] -> Value -> IO Value
hoZipWith st args recv = callBuiltin st (builtinIdOf' "zip_with") (args ++ [recv])

hoExtremeBy :: VMState -> Value -> [Value] -> Ordering -> IO Value
hoExtremeBy st recv args want = case args of
  [f] -> callBuiltin st (builtinIdOf' (if want == LT then "min_by" else "max_by")) [f, recv]
  _ -> throwVM "min_by/max_by expects a function"

padMethod :: VMState -> Value -> [Value] -> Bool -> IO Value
padMethod st recv args left = case args of
  [VInt n] -> do
    let s = displayVal recv
        padn = fromIntegral n - length s
        padStr = replicate (max 0 padn) ' '
    return (VStr (if left then padStr ++ s else s ++ padStr))
  _ -> throwVM "pad_left/pad_right expects a width"

plainMethod :: VMState -> Value -> String -> [Value] -> IO Value
plainMethod st recv name args =
  case name of
    "to_s" -> return (VStr (displayVal recv))
    "inspect" -> return (VStr (inspectVal recv))
    "to_i" -> toIntValue recv
    "to_f" -> toFloatValue recv
    "class" -> return (VStr (type_of_name recv))
    "type" -> return (VStr (type_of_name recv))
    "nil?" -> return (VBool (isNilVal recv))
    "empty?" -> methodEmpty recv
    "zero?" -> case recv of VInt 0 -> return (VBool True); VFloat 0 -> return (VBool True); _ -> return (VBool False)
    "abs" -> callBuiltin st (builtinIdOf' "abs") [recv]
    "length" -> VInt <$> lengthValue recv
    "size" -> VInt <$> lengthValue recv
    "reverse" -> callBuiltin st (builtinIdOf' "reverse") [recv]
    "upcase" -> methodStringMap recv toUpper
    "downcase" -> methodStringMap recv toLower
    "strip" -> methodStringMap recv id >>= \ v -> case v of VStr s -> return (VStr (trimWs s)); _ -> return v
    "lstrip" -> methodStringMap recv id >>= \ v -> case v of VStr s -> return (VStr (dropWhile isSpace s)); _ -> return v
    "rstrip" -> methodStringMap recv id >>= \ v -> case v of VStr s -> return (VStr (reverse (dropWhile isSpace (reverse s)))); _ -> return v
    "split" -> methodSplit recv args
    "join" -> case recv of
                VList xs -> case args of
                              [VStr sep] -> return (VStr (intercalate sep (map displayVal xs)))
                              [] -> return (VStr (intercalate "" (map displayVal xs)))
                              _ -> throwVM "join expects a separator"
                _ -> throwVM "join expects a list receiver"
    "chars" -> case recv of VStr s -> return (VList (map (\ c -> VStr [c]) s)); _ -> throwVM "chars expects a string"
    "include?" -> methodInclude recv args
    "contains" -> methodInclude recv args
    "contains?" -> methodInclude recv args
    "start_with?" -> methodStringPred recv args isPrefixOf
    "end_with?" -> methodStringPred recv args (\ pre s -> pre `isSuffixOf` s)
    "starts_with?" -> methodStringPred recv args isPrefixOf
    "ends_with?" -> methodStringPred recv args (\ pre s -> pre `isSuffixOf` s)
    "gsub" -> methodGsub recv args
    "push" -> case recv of
                VList xs -> case args of [v] -> return (VList (xs ++ [v])); _ -> throwVM "push expects one argument"
                _ -> throwVM "push expects a list receiver"
    "append" -> callMethod st recv "push" args
    "first" -> callBuiltin st (builtinIdOf' "head") [recv]
    "head" -> callBuiltin st (builtinIdOf' "head") [recv]
    "last" -> callBuiltin st (builtinIdOf' "last") [recv]
    "tail" -> callBuiltin st (builtinIdOf' "tail") [recv]
    "init" -> callBuiltin st (builtinIdOf' "init") [recv]
    "map" -> hoMap st (args ++ [recv])
    "select" -> hoFilter st (args ++ [recv]) True
    "filter" -> hoFilter st (args ++ [recv]) True
    "reject" -> hoFilter st (args ++ [recv]) False
    "each" -> hoEach st (args ++ [recv])
    "reduce" -> hoReduce st (args ++ [recv])
    "foldl" -> hoReduce st (args ++ [recv])
    "sort" -> case recv of VList xs -> return (VList (sortBy valueOrd xs)); _ -> throwVM "sort expects a list receiver"
    "sum" -> case recv of VList xs -> foldNums xs; _ -> throwVM "sum expects a list receiver"
    "min" -> case recv of VList xs -> if null xs then throwVM "min of empty list" else return (foldl1 (\ a b -> if valueOrd a b == GT then b else a) xs); _ -> throwVM "min expects a list receiver"
    "uniq" -> callBuiltin st (builtinIdOf' "uniq") [recv]
    "sort_by" -> hoSortBy st args recv
    "group_by" -> hoGroupBy st args recv
    "flat_map" -> hoFlatMap st args recv
    "partition" -> hoPartition st args recv
    "chunk" -> hoChunk st args recv
    "window" -> hoWindow st args recv
    "zip_with" -> hoZipWith st args recv
    "min_by" -> hoExtremeBy st recv args LT
    "max_by" -> hoExtremeBy st recv args GT
    "count" -> case args of
                 [v] -> callBuiltin st (builtinIdOf' "count") [recv, v]
                 _ -> throwVM "count expects a value"
    "pad_left" -> padMethod st recv args True
    "pad_right" -> padMethod st recv args False
    "max" -> case recv of VList xs -> if null xs then throwVM "max of empty list" else return (foldl1 (\ a b -> if valueOrd a b == LT then b else a) xs); _ -> throwVM "max expects a list receiver"
    "zip" -> case args of [VList other] -> builtinZip [recv, VList other]; _ -> throwVM "zip expects a list argument"
    "flatten" -> case recv of VList xs -> return (VList (concatMap flattenOne xs)); _ -> throwVM "flatten expects a list receiver"
    "to_a" -> case recv of
                 VDict xs -> return (VList [VList [k, v] | (k, v) <- xs])
                 VList _ -> return recv
                 v -> return (VList [v])
    "entries" -> callMethod st recv "to_a" args
    "keys" -> case recv of VDict xs -> return (VList (map fst xs)); _ -> throwVM "keys expects a dict receiver"
    "values" -> case recv of VDict xs -> return (VList (map snd xs)); _ -> throwVM "values expects a dict receiver"
    "has_key?" -> case recv of
               VDict xs -> case args of
                             [k] -> return (VBool (keyExists k xs))
                             _ -> throwVM "has_key? expects a key"
               _ -> throwVM "has_key? expects a dict receiver"
    "key?" -> callMethod st recv "has_key?" args
    "get" -> case recv of
               VDict xs -> case args of
                             [k] -> return (case dictLookup k xs of Just v -> v; Nothing -> VNil)
                             [k, def] -> return (case dictLookup k xs of Just v -> v; Nothing -> def)
                             _ -> throwVM "get expects a key"
               _ -> throwVM "get expects a dict receiver"
    "times" -> methodTimes st recv args
    "floor" -> do d <- toNumDouble recv; return (VInt (floor d))
    "ceil" -> do d <- toNumDouble recv; return (VInt (ceiling d))
    "round" -> do d <- toNumDouble recv; return (VInt (round d))
    "to_sym" -> return (VSym (displayVal recv))
    "sym" -> return (VSym (displayVal recv))
    "replace" -> case args of
                   [old, new] -> callBuiltin st (builtinIdOf' "replace") [recv, old, new]
                   _ -> throwVM "replace expects (old, new)"
    "substring" -> callBuiltin st (builtinIdOf' "substring") (recv : args)
    "index_of" -> callBuiltin st (builtinIdOf' "index_of") (recv : args)
    "take" -> case args of
                [n] -> callBuiltin st (builtinIdOf' "take") [n, recv]
                _ -> throwVM "take expects a count"
    "drop" -> case args of
                [n] -> callBuiltin st (builtinIdOf' "drop") [n, recv]
                _ -> throwVM "drop expects a count"
    "any?" -> callBuiltin st (builtinIdOf' "any") (args ++ [recv])
    "all?" -> callBuiltin st (builtinIdOf' "all") (args ++ [recv])
    "clamp" -> callBuiltin st (builtinIdOf' "clamp") (recv : args)
    "merge" -> case args of
                 [other] -> callBuiltin st (builtinIdOf' "merge") [recv, other]
                 _ -> throwVM "merge expects one dict"
    "marshal" -> case args of
                   [v] -> do
                     bytes <- marshalValue v
                     return (VStr (map (toEnum . fromIntegral) (BS.unpack bytes)))
                   _ -> throwVM "marshal expects one value"
    "unmarshal" -> case args of
                     [v] -> do
                       let bytes = BS.pack (map (fromIntegral . fromEnum) (displayVal v))
                       r <- unmarshalValue bytes
                       case r of
                         Left err -> throwVM err
                         Right val -> return val
                     _ -> throwVM "unmarshal expects one string"
    "remote_eval" -> case args of
                       [VStr host, VInt port, VStr source] -> do
                         opened <- openConn host (fromIntegral port) False
                         case opened of
                           Left err -> throwVM err
                           Right conn -> do
                             let payload = BS.pack (map (fromIntegral . fromEnum) source)
                             _ <- sendConn conn (prefixLen (BS.length payload))
                             _ <- sendConn conn payload
                             lenBytes <- recvExactly conn 4
                             let len = decodeLen lenBytes
                             body <- recvExactly conn len
                             closeConn conn
                             r <- unmarshalValue body
                             case r of
                               Left err -> throwVM err
                               Right v -> return v
                       _ -> throwVM "remote_eval expects (host, port, source)"
    "spawn" -> case args of
                 [f] -> do
                   mv <- newEmptyMVar
                   n <- nextConcHandle
                   modifyIORef' threadTable (Map.insert n mv)
                   _ <- forkIO $ (callValue st f []) `catchAny` (\_ -> return VNil) >>= \r -> putMVar mv (Just r)
                   return (VInt (fromIntegral n))
                 _ -> throwVM "spawn expects a function"
    "await" -> case args of
                [VInt h] -> do
                  table <- readIORef threadTable
                  case Map.lookup (fromIntegral h) table of
                    Just mv -> do
                      mr <- takeMVar mv
                      return (maybe VNil id mr)
                    Nothing -> throwVM "invalid thread handle"
                _ -> throwVM "await expects a thread handle"
    "channel" -> case args of
                   [] -> do
                     ch <- newChan
                     n <- nextConcHandle
                     modifyIORef' chanTable (Map.insert n ch)
                     return (VInt (fromIntegral n))
                   _ -> throwVM "channel takes no arguments"
    "send" -> case args of
                [VInt h, v] -> do
                  table <- readIORef chanTable
                  case Map.lookup (fromIntegral h) table of
                    Just ch -> writeChan ch v >> return v
                    Nothing -> throwVM "invalid channel handle"
                _ -> throwVM "send expects (channel, value)"
    "recv" -> case args of
                [VInt h] -> do
                  table <- readIORef chanTable
                  case Map.lookup (fromIntegral h) table of
                    Just ch -> readChan ch
                    Nothing -> throwVM "invalid channel handle"
                _ -> throwVM "recv expects a channel"
    "step" -> case args of
                [n] -> callBuiltin st (builtinIdOf' "step") [n, recv]
                _ -> throwVM "step expects a count"
    "each_with_index" -> case args of
                           [f] -> callBuiltin st (builtinIdOf' "each_with_index") [f, recv]
                           _ -> throwVM "each_with_index expects a block"
    "to_h" -> callBuiltin st (builtinIdOf' "to_h") [recv]
    "min_by" -> case args of
                  [f] -> callBuiltin st (builtinIdOf' "min_by") [f, recv]
                  _ -> throwVM "min_by expects a block"
    "max_by" -> case args of
                  [f] -> callBuiltin st (builtinIdOf' "max_by") [f, recv]
                  _ -> throwVM "max_by expects a block"
    "upper" -> methodStringMap recv toUpper
    "lower" -> methodStringMap recv toLower
    other
      | recvIsDict recv && length other > 1 && last other == '=' && length args == 1 ->
          case recv of
            VDict xs -> return (VDict (dictStore (VSym (init other)) (head args) xs))
            _ -> throwVM "bad record update"
      | recvIsDict recv && isSimpleName other ->
          case dictLookup (VSym other) (dictPairs recv) of
            Just v -> return v
            Nothing ->
              case dictLookup (VStr other) (dictPairs recv) of
                Just v -> return v
                Nothing -> throwVM ("undefined method `" ++ other ++ "' for " ++ inspectVal recv)
      | otherwise -> throwVM ("undefined method `" ++ other ++ "' for " ++ inspectVal recv)
  where
    type_of_name (VInt _) = "Int"
    type_of_name (VFloat _) = "Float"
    type_of_name (VBool _) = "Bool"
    type_of_name (VStr _) = "String"
    type_of_name (VSym _) = "Symbol"
    type_of_name (VList _) = "List"
    type_of_name (VDict _) = "Dict"
    type_of_name (VFunc _ _) = "Function"
    type_of_name (VBuiltin _) = "Function"
    type_of_name (VCell _) = "Cell"
    type_of_name VNil = "Nil"

recvIsDict :: Value -> Bool
recvIsDict (VDict _) = True
recvIsDict _ = False

dictPairs :: Value -> [(Value, Value)]
dictPairs (VDict xs) = xs
dictPairs _ = []

keyExists :: Value -> [(Value, Value)] -> Bool
keyExists k xs =
  case dictLookup k xs of
    Just _ -> True
    Nothing -> False

isSimpleName :: String -> Bool
isSimpleName s = not (null s) && all (\ c -> isAlphaNum c || c == '_' || c == '?' || c == '!') s

methodEmpty :: Value -> IO Value
methodEmpty (VStr s) = return (VBool (null s))
methodEmpty (VList xs) = return (VBool (null xs))
methodEmpty (VDict xs) = return (VBool (null xs))
methodEmpty _ = return (VBool False)

methodStringMap :: Value -> (Char -> Char) -> IO Value
methodStringMap (VStr s) f = return (VStr (map f s))
methodStringMap (VSym s) f = return (VStr (map f s))
methodStringMap v _ = throwVM ("expected String, got " ++ typeName v)

methodSplit :: Value -> [Value] -> IO Value
methodSplit (VStr s) [] = return (VList (map VStr (words s)))
methodSplit (VStr s) [VStr sep]
  | null sep = return (VList (map (\ c -> VStr [c]) s))
  | otherwise = return (VList (map VStr (splitOn sep s)))
methodSplit _ _ = throwVM "split expects a string receiver"

methodInclude :: Value -> [Value] -> IO Value
methodInclude (VStr s) [v] = return (VBool (displayVal v `isInfixOf` s))
methodInclude (VList xs) [v] = return (VBool (any (valueEq v) xs))
methodInclude (VDict xs) [k] = return (VBool (keyExists k xs))
methodInclude _ _ = throwVM "include? expects one argument"

methodStringPred :: Value -> [Value] -> (String -> String -> Bool) -> IO Value
methodStringPred (VStr s) [v] p = return (VBool (p (displayVal v) s))
methodStringPred _ _ _ = throwVM "string predicate expects a string argument"

methodGsub :: Value -> [Value] -> IO Value
methodGsub (VStr s) [VStr pat, replacement] = return (VStr (replaceAll pat (displayVal replacement) s))
methodGsub (VStr s) [pat, replacement] = return (VStr (replaceAll (displayVal pat) (displayVal replacement) s))
methodGsub _ _ = throwVM "gsub expects pattern and replacement"

replaceAll :: String -> String -> String -> String
replaceAll pat repl s
  | null pat = s
  | otherwise = go s
  where
    go str
      | pat `isPrefixOf` str = repl ++ go (drop (length pat) str)
      | null str = ""
      | otherwise = head str : go (tail str)

methodTimes :: VMState -> Value -> [Value] -> IO Value
methodTimes st recv args =
  case (recv, args) of
    (VInt n, [f]) -> do
      forM_ [0 .. max 0 (n - 1)] (\ i -> callValue st f [VInt i] >> return ())
      return VNil
    (VInt _, _) -> throwVM "times expects a block"
    _ -> throwVM "times expects an integer receiver"

