{-# LANGUAGE ForeignFunctionInterface #-}

-- iIde - the Raskell IDE. A terminal IDE that links the real compiler and
-- the real VM: editing, syntax highlighting, diagnostics, run, and a
-- function-level debugger, all in one native binary.

module Main (main) where

import AST.AST
import Check.Lint (Lint (..), lintProg, renderLints)
import Control.Exception (catch, SomeException, finally)
import Control.Monad (forM, forM_, when, unless, void)
import Data.Char (isSpace)
import Data.IORef
import Data.List (isPrefixOf, isSuffixOf, sort)
import qualified Data.Map as Map
import Lexer.Lexer (lexAll, Tok (..), TokKind (..))
import Parser.Parser (parseProgram)
import Session.Session
import System.Directory (doesFileExist, getCurrentDirectory, listDirectory)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitSuccess, exitWith, ExitCode (..))
import System.IO
import System.Posix.IO (stdInput, fdRead)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr)
import System.Posix.Terminal

-- ---- editor state ----

data Ed = Ed
  { edLines :: IORef [String]
  , edRow :: IORef Int
  , edCol :: IORef Int
  , edTop :: IORef Int
  , edFile :: IORef FilePath
  , edDirty :: IORef Bool
  , edMsg :: IORef String
  , edBreaks :: IORef [String]
  , edDiag :: IORef [String]
  }

newEd :: FilePath -> [String] -> IO Ed
newEd file ls = do
  l <- newIORef ls
  r <- newIORef 0
  c <- newIORef 0
  t <- newIORef 0
  f <- newIORef file
  d <- newIORef False
  m <- newIORef "ready"
  b <- newIORef []
  dg <- newIORef []
  return (Ed l r c t f d m b dg)

-- ---- terminal ----

foreign import ccall "tcgetattr" c_tcgetattr :: CInt -> Ptr () -> IO CInt
foreign import ccall "tcsetattr" c_tcsetattr :: CInt -> CInt -> Ptr () -> IO CInt
foreign import ccall "cfmakeraw" c_cfmakeraw :: Ptr () -> IO ()

-- Raw terminal mode via libc directly (cfmakeraw), restoring on exit.
withRaw :: IO a -> IO a
withRaw act = allocaBytes 128 $ \ p ->
  allocaBytes 128 $ \ saved -> do
    _ <- c_tcgetattr 0 p
    copyBytes saved p 128
    c_cfmakeraw p
    _ <- c_tcsetattr 0 0 p
    result <- act `finally` (void (c_tcsetattr 0 0 saved))
    return result

enterScreen :: IO ()
enterScreen = putStr "\ESC[?1049h\ESC[2J\ESC[?25l" >> hFlush stdout

leaveScreen :: IO ()
leaveScreen = putStr "\ESC[?1049l\ESC[?25h" >> hFlush stdout

readKey :: IO String
readKey = do
  (c, _) <- fdRead stdInput 1
  case c of
    "\ESC" -> do
      r <- tryRead1
      case r of
        Just "[" -> do
          k <- tryRead1
          case k of
            Just "A" -> return "UP"
            Just "B" -> return "DOWN"
            Just "C" -> return "RIGHT"
            Just "D" -> return "LEFT"
            Just "H" -> return "HOME"
            Just "F" -> return "END"
            _ -> return "ESC?"
        Just _ -> return "ESC?"
        Nothing -> return "ESC"
    ch -> return ch
  where
    tryRead1 = do
      r <- (Just . fst <$> fdRead stdInput 1) `catch` (\ (e :: SomeException) -> return Nothing)
      return r

-- ---- syntax highlighting (via the real lexer) ----

ansi :: String -> String
ansi code = "\ESC[" ++ code

hlLine :: String -> String
hlLine raw =
  let trimmed = dropWhile isSpace raw
  in if any (`isPrefixOf` trimmed) ["#", "--", "=begin"]
       then ansi "90m" ++ raw ++ ansi "0m"
       else case lexAll raw of
              Left _ -> raw
              Right toks -> drawToks raw (tokSpans raw toks)

tokSpans :: String -> [Tok] -> [(Tok, String)]
tokSpans raw toks = map slice (zip toks (drop 1 (tokCols toks)))
  where
    n = length raw
    cols = map (\ t -> tCol t - 1) toks ++ [n]
    tokCols ts = map (\ t -> tCol t - 1) ts ++ [n]
    slice (t, end) =
      let start = tCol t - 1
          e = max start (min n end)
      in (t, take (e - start) (drop (max 0 start) raw))

drawToks :: String -> [(Tok, String)] -> String
drawToks _ spans = concatMap (\ (t, piece) -> colorOf t piece) spans

colorOf :: Tok -> String -> String
colorOf t piece = case tKind t of
  TIdent s
    | s `elem` rasKeywords -> ansi "35m" ++ piece ++ ansi "0m"
    | otherwise -> ansi "97m" ++ piece ++ ansi "0m"
  TUpper _ -> ansi "93m" ++ piece ++ ansi "0m"
  TGlobal _ -> ansi "91m" ++ piece ++ ansi "0m"
  TInt _ -> ansi "36m" ++ piece ++ ansi "0m"
  TFloat _ -> ansi "36m" ++ piece ++ ansi "0m"
  TStr _ -> ansi "32m" ++ piece ++ ansi "0m"
  TSym _ -> ansi "33m" ++ piece ++ ansi "0m"
  TOp _ -> ansi "90m" ++ piece ++ ansi "0m"
  TNewline -> piece
  TEOF -> piece
  _ -> piece

rasKwList :: [String]
rasKwList = rasKeywords

-- ---- diagnostics via the real compiler ----

checkSource :: Ed -> String -> IO ()
checkSource ed src = do
  case parseProgram src of
    Left err -> writeIORef (edDiag ed) ["parse: " ++ err]
    Right prog -> do
      let lints = lintProg prog
          warns = [ "lint: " ++ lintMessage l | l <- lints ]
      writeIORef (edDiag ed) (take 12 warns)

buildSource :: Ed -> String -> IO ()
buildSource ed src = do
  sess0 <- emptySession
  sess <- loadPrelude sess0
  case compileSource sess src of
    Left e -> writeIORef (edDiag ed) ["build: " ++ e]
    Right _ -> writeIORef (edDiag ed) ["build ok (parsed, type-checked, bytecode verified)"]

-- ---- rendering ----

screenW, screenH :: Int
screenW = 100
screenH = 30

fileW :: Int
fileW = 22

render :: Ed -> [FilePath] -> IO ()
render ed files = do
  ls <- readIORef (edLines ed)
  row <- readIORef (edRow ed)
  col <- readIORef (edCol ed)
  top <- readIORef (edTop ed)
  f <- readIORef (edFile ed)
  dirty <- readIORef (edDirty ed)
  msg <- readIORef (edMsg ed)
  breaks <- readIORef (edBreaks ed)
  diags <- readIORef (edDiag ed)
  let viewH = screenH - 4
      visible = take viewH (drop top ls)
      editorW = screenW - fileW - 1
      lineNo i = ansi "90m" ++ pad 3 (show (top + i + 1)) ++ ansi "0m" ++ " "
      marker i = if top + i == row then ansi "30;47m" ++ ">" ++ ansi "0m" else " "
      fileRows = forM [0 .. viewH - 1] $ \ i ->
        if i < length files
          then do
            let fname = files !! i
                mark = if fname == f then ansi "30;46m" else ""
            return (pad fileW (take (fileW - 1) (mark ++ (if fname == f then "* " else "  ") ++ stripExt fname)))
          else return (replicate fileW ' ')
  fileLines <- fileRows
  let hlRows = [ lineNo i ++ marker i ++ padEnd editorW (hlLine l) | (i, l) <- zip [0 ..] visible ]
      barText = " iIde - " ++ f ++ (if dirty then " [modified]" else "") ++ "   breaks: " ++ (if null breaks then "-" else unwords breaks)
      topBar = ansi "7m" ++ pad screenW (take (screenW - 1) barText) ++ ansi "0m"
      fileList = [ ansi "90m" ++ fl ++ ansi "0m" ++ "|" | fl <- fileLines ]
      editorPane = [ r ++ ansi "0m" | r <- hlRows ]
      diagLines = take 2 (if null diags then ["  diagnostics: clean"] else diags)
      diagPane = [ ansi "33m" ++ pad screenW (take (screenW - 1) d) ++ ansi "0m" | d <- diagLines ]
      status = ansi "7m" ++ pad screenW (take (screenW - 1) msg) ++ ansi "0m"
      hints = ansi "90m" ++ pad screenW " type:edit  ^S save  ^B build  ^R run  ^D debug  ^N breakpoint  ^L lint  ^Q quit" ++ ansi "0m"
      rows = [topBar] ++ zipWith (\ a b -> take screenW (a ++ b)) fileList editorPane ++ diagPane ++ [status, hints]
      cursorLine = 2 + (row - top)
      cursorCol = fileW + 2 + col
  out <- return (concat
    [ "\ESC[H"
    , concat [ r ++ "\n" | r <- take (screenH - 1) rows ]
    , "\ESC[" ++ show cursorLine ++ ";" ++ show cursorCol ++ "H"
    ])
  putStr out
  hFlush stdout

pad :: Int -> String -> String
pad w s = s ++ replicate (max 0 (w - length s)) ' '

padEnd :: Int -> String -> String
padEnd w s = take w (s ++ replicate w ' ')

stripExt :: FilePath -> String
stripExt f = case break (== '.') f of
  (b, _) -> b

-- ---- editing operations ----

curLine :: Ed -> IO (Int, String)
curLine ed = do
  ls <- readIORef (edLines ed)
  r <- readIORef (edRow ed)
  return (r, if r < length ls then ls !! r else "")

setLine :: Ed -> Int -> String -> IO ()
setLine ed i v = modifyIORef' (edLines ed) setLineAt
  where
    setLineAt xs = [ if k == i then v else x | (k, x) <- zip [0 ..] xs ]

markDirty :: Ed -> IO ()
markDirty ed = writeIORef (edDirty ed) True

doInsert :: Ed -> String -> IO ()
doInsert ed s = do
  (r, line) <- curLine ed
  c <- readIORef (edCol ed)
  let c' = min c (length line)
      line' = take c' line ++ s ++ drop c' line
  setLine ed r line'
  writeIORef (edCol ed) (c' + length s)
  markDirty ed

doEnter :: Ed -> IO ()
doEnter ed = do
  (r, line) <- curLine ed
  c <- readIORef (edCol ed)
  let c' = min c (length line)
      indent = takeWhile (== ' ') line
      before = take c' line
      after = drop c' line
      newIndent = if not (null after) && head after `elem` "end)" then indent ++ "  " else indent
  modifyIORef' (edLines ed) (insertAt r (before) (newIndent ++ after))
  writeIORef (edRow ed) (r + 1)
  writeIORef (edCol ed) (length newIndent)
  markDirty ed
  where
    insertAt i a b xs = take i xs ++ [a] ++ [b] ++ drop (i + 1) xs

doBackspace :: Ed -> IO ()
doBackspace ed = do
  (r, line) <- curLine ed
  c <- readIORef (edCol ed)
  if c > 0 && c <= length line
    then do
      setLine ed r (take (c - 1) line ++ drop c line)
      writeIORef (edCol ed) (c - 1)
      markDirty ed
    else if c == 0 && r > 0
      then do
        ls <- readIORef (edLines ed)
        let prev = ls !! (r - 1)
        setLine ed (r - 1) (prev ++ line)
        modifyIORef' (edLines ed) (removeAt r)
        writeIORef (edRow ed) (r - 1)
        writeIORef (edCol ed) (length prev)
        markDirty ed
      else return ()
  where
    removeAt i xs = [ x | (k, x) <- zip [0 ..] xs, k /= i ]

doMove :: Ed -> String -> IO ()
doMove ed dir = do
  ls <- readIORef (edLines ed)
  r <- readIORef (edRow ed)
  c <- readIORef (edCol ed)
  case dir of
    "UP" -> when (r > 0) $ do
      writeIORef (edRow ed) (r - 1)
      clampCol ed
    "DOWN" -> when (r < length ls - 1) $ do
      writeIORef (edRow ed) (r + 1)
      clampCol ed
    "LEFT" -> when (c > 0) $ writeIORef (edCol ed) (c - 1)
    "RIGHT" -> do
      let line = if r < length ls then ls !! r else ""
      when (c < length line) $ writeIORef (edCol ed) (c + 1)
    "HOME" -> writeIORef (edCol ed) 0
    "END" -> do
      let line = if r < length ls then ls !! r else ""
      writeIORef (edCol ed) (length line)
    _ -> return ()
  keepVisible ed

clampCol :: Ed -> IO ()
clampCol ed = do
  (r, line) <- curLine ed
  c <- readIORef (edCol ed)
  writeIORef (edCol ed) (min c (length line))

keepVisible :: Ed -> IO ()
keepVisible ed = do
  r <- readIORef (edRow ed)
  top <- readIORef (edTop ed)
  let viewH = screenH - 4
  when (r < top) $ writeIORef (edTop ed) r
  when (r >= top + viewH) $ writeIORef (edTop ed) (r - viewH + 1)

-- ---- actions ----

doSave :: Ed -> IO ()
doSave ed = do
  f <- readIORef (edFile ed)
  ls <- readIORef (edLines ed)
  writeFile f (unlines ls)
  writeIORef (edDirty ed) False
  writeIORef (edMsg ed) ("saved " ++ f)
  src <- return (unlines ls)
  checkSource ed src

wordAtCursor :: Ed -> IO String
wordAtCursor ed = do
  (_, line) <- curLine ed
  c <- readIORef (edCol ed)
  let isWord ch = ch `elem` (['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ "_")
      left = reverse (takeWhile isWord (reverse (take c line)))
      right = takeWhile isWord (drop c line)
  return (left ++ right)

doBreakpoint :: Ed -> IO ()
doBreakpoint ed = do
  w <- wordAtCursor ed
  if null w
    then writeIORef (edMsg ed) "cursor on a name to set a breakpoint"
    else do
      modifyIORef' (edBreaks ed) (toggle w)
      bs <- readIORef (edBreaks ed)
      writeIORef (edMsg ed) ("breakpoints: " ++ (if null bs then "-" else unwords bs))
  where
    toggle w xs = if w `elem` xs then filter (/= w) xs else xs ++ [w]

doRun :: Ed -> IO ()
doRun ed = do
  f <- readIORef (edFile ed)
  ls <- readIORef (edLines ed)
  writeFile f (unlines ls)
  writeIORef (edDirty ed) False
  leaveScreen
  putStrLn "---- run ----"
  r <- runProgramCapture f
  putStrLn "---- done (press Enter) ----"
  _ <- getLine
  enterScreen
  writeIORef (edMsg ed) ("run finished (" ++ r ++ ")")

runProgramCapture :: FilePath -> IO String
runProgramCapture f = do
  src <- readFile f
  res <- (runProgramWithArgs src [] >> return "ok") `catch`
           (\ (e :: SomeException) -> return ("error: " ++ takeWhile (/= '\n') (show e)))
  return res

doDebug :: Ed -> IO ()
doDebug ed = do
  f <- readIORef (edFile ed)
  ls <- readIORef (edLines ed)
  breaks <- readIORef (edBreaks ed)
  writeFile f (unlines ls)
  writeIORef (edDirty ed) False
  leaveScreen
  putStrLn "---- debug (trace + breakpoints) ----"
  src <- readFile f
  res <- (runProgramDebug src [] True breaks >> return "ok") `catch`
           (\ (e :: SomeException) -> return ("stopped: " ++ takeWhile (/= '\n') (show e)))
  putStrLn "---- done (press Enter) ----"
  _ <- getLine
  enterScreen
  writeIORef (edMsg ed) ("debug finished (" ++ res ++ ")")

doBuild :: Ed -> IO ()
doBuild ed = do
  ls <- readIORef (edLines ed)
  buildSource ed (unlines ls)
  writeIORef (edMsg ed) "build done"

doLint :: Ed -> IO ()
doLint ed = do
  ls <- readIORef (edLines ed)
  checkSource ed (unlines ls)
  writeIORef (edMsg ed) "lint done"

-- ---- main loop ----

listSources :: IO [FilePath]
listSources = do
  names <- listDirectory "." `catch` (\ (e :: SomeException) -> return [])
  return (sort [ n | n <- names, ".rhs" `isSuffixOf` n || ".rk" `isSuffixOf` n ])

ideLoop :: Ed -> [FilePath] -> IO ()
ideLoop ed files = do
  render ed files
  k <- readKey
  quit <- handleKey ed files k
  unless quit (ideLoop ed files)

handleKey :: Ed -> [FilePath] -> String -> IO Bool
handleKey ed files k = case k of
  "\ETX" -> do
    leaveScreen
    putStrLn "iIde: bye"
    return True
  "\DC2" -> doRun ed >> return False
  "\STX" -> doBuild ed >> return False
  "\EOT" -> doDebug ed >> return False
  "\SO" -> doBreakpoint ed >> return False
  "\FF" -> doLint ed >> return False
  "\DC3" -> doSave ed >> return False
  "\ESC" -> return False
  "UP" -> doMove ed "UP" >> return False
  "DOWN" -> doMove ed "DOWN" >> return False
  "LEFT" -> doMove ed "LEFT" >> return False
  "RIGHT" -> doMove ed "RIGHT" >> return False
  "HOME" -> doMove ed "HOME" >> return False
  "END" -> doMove ed "END" >> return False
  "\DEL" -> doBackspace ed >> return False
  "\BS" -> doBackspace ed >> return False
  "\r" -> doEnter ed >> return False
  "\n" -> doEnter ed >> return False
  "\t" -> doInsert ed "  " >> return False
  [ch] -> doInsert ed [ch] >> return False
  _ -> return False

-- ---- entry points ----

main :: IO ()
main = do
  hSetBuffering stdout NoBuffering
  args <- getArgs
  case args of
    ("--check":f:_) -> headlessCheck f
    ("--run":rest) -> case rest of
      (f:as) -> readFile f >>= \ src -> runProgramWithArgs src as
      [] -> putStrLn "usage: iIde --run file.rhs"
    ("--debug":rest) -> debugHeadless rest
    ("--help":_) -> usage
    ("--version":_) -> putStrLn "iIde 1.3.0 (Raskell IDE)"
    (f:_) -> startIDE f
    [] -> do
      files <- listSources
      case files of
        (f:_) -> startIDE f
        [] -> startIDE "untitled.rhs"

usage :: IO ()
usage = do
  putStrLn "iIde - the Raskell IDE (terminal, native)"
  putStrLn ""
  putStrLn "usage:"
  putStrLn "  iIde [file.rhs]            open the editor"
  putStrLn "  iIde --check file.rhs      parse + lint + compile check"
  putStrLn "  iIde --run file.rhs        run through the real VM"
  putStrLn "  iIde --debug file.rhs [--break=fn]... [--trace]"
  putStrLn ""
  putStrLn "editor keys: ^S save  ^B build  ^R run  ^D debug  ^N breakpoint  ^L lint  ^Q quit"

headlessCheck :: FilePath -> IO ()
headlessCheck f = do
  src <- readFile f
  case parseProgram src of
    Left err -> putStrLn ("parse error: " ++ err) >> exitWith (ExitFailure 1)
    Right prog -> do
      let lints = lintProg prog
      sess0 <- emptySession
      sess <- loadPrelude sess0
      case compileSource sess src of
        Left e -> putStrLn ("build error: " ++ e) >> exitWith (ExitFailure 1)
        Right _ -> do
          putStrLn "ok: parsed, type-checked, bytecode verified"
          putStrLn (renderLints lints)

debugHeadless :: [String] -> IO ()
debugHeadless rest = do
  let file = case rest of
        (f:_) -> f
        [] -> ""
      trace = "--trace" `elem` rest
      breaks = [ drop 8 a | a <- rest, "--break=" `isPrefixOf` a ]
  if null file
    then putStrLn "usage: iIde --debug file.rhs [--break=fn]... [--trace]"
    else do
      src <- readFile file
      runProgramDebug src [] trace breaks

startIDE :: FilePath -> IO ()
startIDE f = do
  exists <- doesFileExist f
  ls <- if exists then (lines <$> readFile f) else return [""]
  ed <- newEd f ls
  files <- listSources
  writeIORef (edMsg ed) "iIde: ^S save  ^B build  ^R run  ^D debug  ^N breakpoint  ^L lint  ^Q quit"
  enterScreen
  (ideLoop ed files) `finally` leaveScreen

rasKeywords :: [String]
rasKeywords =
  [ "let", "in", "where", "if", "then", "else", "case", "of", "def", "end"
  , "do", "while", "for", "unless", "begin", "return", "when", "rescue"
  , "ensure", "elsif", "and", "or", "not", "try", "catch", "throw", "raise"
  , "class", "attr", "mut", "var", "lazy", "force", "true", "false", "nil"
  ]
