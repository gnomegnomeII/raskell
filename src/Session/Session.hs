module Session.Session where

import AST.AST
import Compiler.Compiler as Compiler
import Parser.Parser as Parser
import Desugar.Desugar (desugarProg)
import TypeCheck.TypeCheck (typeCheckProg)
import VM.VM as VM
import Stdlib.Stdlib
import HIR.HIR ()
import Control.Exception (catch, finally, ErrorCall (..))
import Control.Monad (when, unless)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Char (chr, isSpace)
import Data.List (intercalate)
import System.Exit (exitWith, ExitCode (..))
import Data.Array (array, elems)
import Data.Array.IO (IOArray, newListArray, readArray, writeArray)
import qualified Data.Map as Map
import Data.Map (Map)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout, hFlush, hGetLine, stdin)
import qualified Data.ByteString as BS

data Session = Session
  { sessCodes :: Map Int Code
  , sessGlobals :: Map String Int
  , sessNextGlobal :: Int
  , sessFuncs :: Map String Int
  , sessNextCode :: Int
  , sessGlobalVals :: [Value]
  }

emptySession :: IO Session
emptySession = do
  let globals0 = Map.fromList [("$args", 0), ("$ENV", 1)]
  (vals :: IOArray Int Value) <- newListArray (0, 1) [VNil, VNil]
  _ <- readArray vals 0
  return (Session Map.empty globals0 2 Map.empty 0 [])

compileSource :: Session -> String -> Either String (CompResult, Prog)
compileSource sess src =
  case Parser.parseProgram src of
    Left e -> Left e
    Right prog ->
      case Compiler.compileProgramWith (sessGlobals sess) (sessNextGlobal sess) (sessFuncs sess) (sessNextCode sess) prog of
        Left e -> Left e
        Right cr -> Right (cr, prog)

runSource :: Session -> String -> [String] -> IO (Session, Value)
runSource sess src args =
  case compileSource sess src of
    Left e -> do
      putErr ("error: " ++ e)
      exitFailure
    Right (cr, _) -> executeCompiled sess cr args

executeCompiled :: Session -> CompResult -> [String] -> IO (Session, Value)
executeCompiled sess cr args = do
  let codesMap = Map.union (crCodes cr) (sessCodes sess)
      codesList = [ (i, codesMap Map.! i) | i <- [0 .. crNextCode cr - 1] ]
      codesArr = array (0, max (-1) (crNextCode cr - 1)) codesList
      neededGlobals = max (crNextGlobal cr) (sessNextGlobal sess)
  (globalsArr, _) <- resizedGlobals sess neededGlobals
  case Map.lookup "$args" (crGlobals cr) of
    Just gi -> writeArray globalsArr gi (VList (map VStr args))
    Nothing -> return ()
  envList <- getEnvironment
  case Map.lookup "$ENV" (crGlobals cr) of
    Just gi -> writeArray globalsArr gi (VDict [(VStr k, VStr v) | (k, v) <- envList])
    Nothing -> return ()
  st <- VM.newVMState globalsArr neededGlobals codesArr
  result <- VM.execTop st (crMain cr) `finally` VM.flushOut st
  newVals <- mapM (readArray globalsArr) [0 .. neededGlobals - 1]
  let sess' = sess
        { sessCodes = codesMap
        , sessGlobals = crGlobals cr
        , sessNextGlobal = crNextGlobal cr
        , sessFuncs = crFuncs cr
        , sessNextCode = crNextCode cr
        , sessGlobalVals = newVals
        }
  return (sess', result)

resizedGlobals :: Session -> Int -> IO (IOArray Int Value, Int)
resizedGlobals sess needed = do
  let base = sessGlobalVals sess ++ replicate (max 0 (needed - length (sessGlobalVals sess))) VNil
  arr <- newListArray (0, max 0 (needed - 1)) base
  return (arr, needed)

loadPrelude :: Session -> IO Session
loadPrelude sess = do
  noPrelude <- lookupEnv "RASKELL_NO_PRELUDE"
  case noPrelude of
    Just _ -> return sess
    Nothing -> loadPreludeNow sess

loadPreludeNow :: Session -> IO Session
loadPreludeNow sess =
  case compileSource sess preludeSource of
    Left _ -> return sess
    Right (cr, _) ->
      fst <$> (executeCompiled sess cr [] `catch` (\ (_ :: VMError) -> return (sess, VNil)))

checkSourceWithPrelude :: String -> [String]
checkSourceWithPrelude src =
  case compileStandalone preludeSource Map.empty 0 Map.empty 0 of
    Left _ -> either (: []) (const []) (checkOne src Map.empty 0 Map.empty 0)
    Right seed ->
      either (: []) (const []) (checkOne src (crGlobals seed) (crNextGlobal seed) (crFuncs seed) (crNextCode seed))

checkOne :: String -> Map String Int -> Int -> Map String Int -> Int -> Either String ()
checkOne src gl ng fn nc =
  case compileStandalone src gl ng fn nc of
    Left e -> Left e
    Right _ ->
      case Parser.parseProgram src of
        Left e -> Left e
        Right prog ->
          case typeCheckProg (desugarProg prog) of
            Left errs -> Left (head errs)
            Right _ -> Right ()

compileStandalone :: String -> Map String Int -> Int -> Map String Int -> Int -> Either String CompResult
compileStandalone src gl ng fn nc =
  Parser.parseProgram src >>= \prog -> Compiler.compileProgramWith gl ng fn nc prog

runProgramWithArgs :: String -> [String] -> IO ()
runProgramWithArgs src args = do
  hSetBuffering stdout LineBuffering
  sess0 <- emptySession
  sess <- loadPrelude sess0
  _ <- (runSource sess src args `catch` (\ (e :: VMError) -> putErr ("error: " ++ vmErrorMsg e) >> exitFailure))
         `catch` (\ (e :: ErrorCall) -> putErr ("error: " ++ show e) >> exitFailure)
  return ()

runProgram :: String -> IO ()
runProgram src = runProgramWithArgs src []

-- Interactive function-level debugger: `--trace` logs every call;
-- names in `breaks` pause execution at function entry.
runProgramDebug :: String -> [String] -> Bool -> [String] -> IO ()
runProgramDebug src args trace breaks = do
  hSetBuffering stdout LineBuffering
  sess0 <- emptySession
  sess <- loadPrelude sess0
  case compileSource sess src of
    Left e -> do
      putErr ("error: " ++ e)
      exitFailure
    Right (cr, _) -> executeCompiledDebug sess cr args trace breaks

executeCompiledDebug :: Session -> CompResult -> [String] -> Bool -> [String] -> IO ()
executeCompiledDebug sess cr args trace breaks = do
  let codesMap = Map.union (crCodes cr) (sessCodes sess)
      codesList = [ (i, codesMap Map.! i) | i <- [0 .. crNextCode cr - 1] ]
      codesArr = array (0, max (-1) (crNextCode cr - 1)) codesList
      neededGlobals = max (crNextGlobal cr) (sessNextGlobal sess)
  (globalsArr, _) <- resizedGlobals sess neededGlobals
  case Map.lookup "$args" (crGlobals cr) of
    Just gi -> writeArray globalsArr gi (VList (map VStr args))
    Nothing -> return ()
  envList <- getEnvironment
  case Map.lookup "$ENV" (crGlobals cr) of
    Just gi -> writeArray globalsArr gi (VDict [(VStr k, VStr v) | (k, v) <- envList])
    Nothing -> return ()
  st <- VM.newVMState globalsArr neededGlobals codesArr
  counter <- newIORef (0 :: Int)
  active <- newIORef True
  writeIORef (VM.vmDebug st) (Just (debugHook counter active))
  result <- VM.execTop st (crMain cr) `finally` VM.flushOut st
  _ <- return result
  return ()
  where
    debugHook counter active name as = do
      on <- readIORef active
      unless (not on) $ do
        when trace $ do
          n <- readIORef counter
          writeIORef counter (n + 1)
          putStrLn ("  " ++ show n ++ ". " ++ name ++ "(" ++ intercalate ", " (map showValShort as) ++ ")")
        when (name `elem` breaks) $ do
          putStrLn ("[break] " ++ name ++ "(" ++ intercalate ", " (map showValShort as) ++ ")")
          putStr "[debug] Enter=continue  q=abort  b=breakpoints-off> "
          hFlush stdout
          line <- getLine
          case trimStr line of
            "q" -> putErr "debugger: aborted" >> exitWith (ExitFailure 130)
            "b" -> writeIORef active False
            _ -> return ()
    showValShort v = case v of
      VInt n -> show n
      VFloat d -> show d
      VStr str -> let q = chr 34 in [q] ++ take 24 str ++ (if length str > 24 then [q, chr 46, chr 46, chr 46] else [q]) ++ ""
      VBool b -> if b then "true" else "false"
      VNil -> "nil"
      VList xs -> "[" ++ show (length xs) ++ " items]"
      VDict kvs -> "{" ++ show (length kvs) ++ " entries}"
      _ -> "<fn>"
    trimStr = dropWhile isSpace . reverse . dropWhile isSpace . reverse

putErr :: String -> IO ()
putErr s = BS.putStr (BS.pack (map (fromIntegral . fromEnum) (s ++ "\n")))

vmErrorMsg :: VMError -> String
vmErrorMsg (VMError m) = m