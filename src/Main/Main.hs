module Main where

import AST.AST
import Compiler.Compiler as Compiler
import Lexer.Lexer (lexAll)
import Parser.Parser as Parser
import VM.VM as VM
import HIR.HIR
import Desugar.Desugar
import TypeCheck.TypeCheck
import BackendGHC.BackendGHC
import BackendLIR.BackendLIR
import Linker.Linker
import Session.Session
import Package.Package hiding (trim)
import LSP.Server (runLSP)
import Module.Modules hiding (trim)
import JIT.JIT (enableJIT)
import Assembler.Assembler hiding (trim)
import Verify.Verify
import Compiler.RegLower (lowerCode, renderLowered)
import Web.WebIDE (startWebIDE)
import Distributed.Node (startNode)
import Analysis.Stats
import Check.Lint
import Debug.Disasm (disassembleProg, callGraph, compileTrace)
import IRVerify.IRVerify (verifyLIR)
import Control.Exception (SomeException, catch, finally)
import Data.Array (array, elems, listArray)
import Data.Array.IO (IOArray, newListArray)
import qualified Data.Map as Map
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removePathForcibly)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath (dropExtension, takeExtension, (</>))
import System.IO (BufferMode (LineBuffering), hFlush, hSetBuffering, isEOF, stdout)
import System.Process (rawSystem)
import qualified Data.ByteString as BS

versionStr :: String
versionStr = "Raskell 1.3.0"

usage :: String
usage = unlines
  [ "Raskell - Strict functional language with Haskell syntax + Ruby ergonomics"
  , ""
  , "usage:"
  , "  raskell <file.rhs|file.rk> [args...]  run a program"
  , "  raskell run <file.rhs|file.rk> [args...]  run a program"
  , "  raskell --repl                        interactive session"
  , "  raskell --ast <file.rhs|file.rk>      print AST"
  , "  raskell --hir <file.rhs|file.rk>      print HIR"
  , "  raskell --typecheck <file.rhs|file.rk> type check program"
  , "  raskell --ghc <file.rhs|file.rk>      emit GHC Haskell"
  , "  raskell --lir <file.rhs|file.rk>      emit LIR"
  , "  raskell --c <file.rhs|file.rk>        emit C"
  , "  raskell --asm <file.rhs|file.rk> [arch]  emit ASM (arch: x64|aarch64|arm; default x64)"
  , "  raskell --llvm <file.rhs|file.rk>     emit LLVM IR"
  , "  raskell --bc <file.rhs|file.rk>       print bytecode"
  , "  raskell --dump <file.rhs|file.rk>     print bytecode"
  , "  raskell stats <file.rhs|file.rk>      print AST statistics"
  , "  raskell lint <file.rhs|file.rk>       run static checks"
  , "  raskell build <file.rhs|file.rk>      produce file.ro"
  , "  raskell --link <file.ro> [...]        link .ro files into .exe (encrypted by default)"
  , "      --link options: --key <k> (run with RASK_EXE_KEY=<k>) and --no-encrypt (legacy plaintext .exe)"
  , "  raskell --exe <file.rhs|file.rk>      compile to a native executable"
  , "  raskell - [args...]                  read program from stdin"
  , "  raskell --eval <source>              run source string"
  , "  raskell --version"
  , "  raskell --help"
  ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  if "--jit" `elem` args
    then enableJIT
    else do
      jitEnv <- lookupEnv "RASKELL_JIT"
      case jitEnv of
        Just _ -> enableJIT
        Nothing -> return ()
  dispatch (filter (/= "--jit") args)

dispatch :: [String] -> IO ()
dispatch [] = replLoop
dispatch ["--help"] = putStr usage
dispatch ["-h"] = putStr usage
dispatch ["--version"] = putStrLn versionStr
dispatch ["-v"] = putStrLn versionStr
dispatch ["--repl"] = replLoop
dispatch ["lsp"] = runLSP
dispatch ["web"] = startWebIDE 8080
dispatch ["serve"] = startNode 7070
dispatch ["serve", portStr] = startNode (read portStr)
dispatch ["web", portStr] = startWebIDE (read portStr)
dispatch ["--lsp"] = runLSP
dispatch ["init"] = initProject "." "app"
dispatch ["init", dir] = initProject dir (baseName dir)
dispatch ["init", dir, name] = initProject dir name
dispatch ["check"] = projectCheck
dispatch ["run"] = projectRun
dispatch ["repl"] = replLoop
dispatch ["--tokens", file] = do
  src <- readProgramWithImports file
  case lexAll src of
    Left e -> putErrorExit e
    Right toks -> mapM_ (putStrLn . show) toks
dispatch ["--ast", file] = withProg file (\prog -> putStrLn (show prog))
dispatch ["--hir", file] = withProg file (\prog -> putStrLn (show (desugarProg prog)))
dispatch ["--typecheck", file] = withProg file (\prog -> do
  let hir = desugarProg prog
  case typeCheckProg hir of
    Left errs -> mapM_ putErrorExit errs
    Right _ -> putStrLn "Type checking passed!")
dispatch ["--ghc", file] = withCheckedHIR file (putStr . emitGHC)
dispatch ["--lir", file] = withCheckedHIR file (putStr . emitLIR . lowerHIR)
dispatch ["--c", file] = withCheckedHIR file (putStr . emitC . lowerHIR)
dispatch ["--asm", file] = withCheckedHIR file (putStr . emitASM . lowerHIR)
dispatch ["--asm", file, arch] = withCheckedHIR file (\h -> case parseAsmArch arch of
  Just a -> putStr (emitASMFor a (lowerHIR h))
  Nothing -> putErrorExit ("unknown asm arch: " ++ arch ++ " (want x64|x86_64|amd64|aarch64|arm64|arm|arm32)"))
dispatch ["--llvm", file] = withCheckedHIR file (putStr . emitLLVM . lowerHIR)
dispatch ["--verify-ir", file] = withCheckedHIR file (\h -> case verifyLIR (lowerHIR h) of
  [] -> putStrLn "LIR verification passed!"
  probs -> mapM_ (\p -> putErr ("ir: " ++ p)) probs >> exitFailure)
dispatch ["--verify", file] = withProg file verifyFile
dispatch ["--regs", file] = dumpRegs file
dispatch ["--bc", file] = dumpBytecode file
dispatch ["--dump", file] = dumpBytecode file
dispatch ["--disasm", file] = withCompiledCodes file (putStr . disassembleProg)
dispatch ["--callgraph", file] = withCompiledCodes file (putStr . renderCallGraph . callGraph)
dispatch ["--compile-trace", file] = withCompiledCodes file (putStr . compileTrace)
dispatch ["stats", file] = withProg file (\prog -> putStr (renderStats (computeStats prog)))
dispatch ["lint", file] = withProg file (\prog -> putStr (renderLints (lintProg prog)))
dispatch ["build", file] = buildRO file
dispatch ["--emit-ro", file] = buildRO file
dispatch ("--link" : files) = linkROs files
dispatch ["--assemble", file] = assembleFile file
dispatch ["--run-asm", file] = runAsmFile file
dispatch ["--encode", file] = encodeFileAsm file
dispatch ["--exe", file, "-o", out] = nativeExe file (Just out)
dispatch ["--exe", file] = nativeExe file Nothing
dispatch ("--debug":rest) = debugDispatch rest
dispatch ["--eval", src] = runProgram src
dispatch ["-"] = do
  src <- getContents
  runProgram src
dispatch (file : rest)
  | not (null file) && head file /= '-' =
      case takeExtension file of
        ".ro" -> linkROs (file : filter ((== ".ro") . takeExtension) rest)
        ".exe" -> runExe file rest
        _ -> do
          src <- readProgramWithImports file
          runProgramWithArgs src rest
  | otherwise = putStr usage >> exitFailure

withProg :: String -> (Prog -> IO ()) -> IO ()
withProg file action = do
  graph <- loadModuleGraph file
  case graph of
    Left e -> putErrorExit e
    Right units ->
      case Parser.parseProgram (assembleSources units) of
        Left e -> putErrorExit e
        Right prog -> action prog

withCheckedHIR :: String -> (HIRProg -> IO ()) -> IO ()
withCheckedHIR file action = withProg file (\prog -> do
  let hir = desugarProg prog
  case typeCheckProg hir of
    Left errs -> mapM_ putErrorExit errs
    Right hir' -> action hir')

withCompiledCodes :: String -> (Map.Map Int Code -> IO ()) -> IO ()
withCompiledCodes file emitCodes = do
  src <- readProgramWithImports file
  sess0 <- emptySession
  sessPre <- loadPreludeNow sess0
  case compileSource sessPre src of
    Left e -> putErrorExit e
    Right (cr, _) -> emitCodes (crCodes cr)

renderCallGraph :: Map.Map Int [Int] -> String
renderCallGraph g = unlines [ show i ++ " -> " ++ show cs | (i, cs) <- Map.toList g ]

readProgramWithImports :: String -> IO String
readProgramWithImports file = do
  graph <- loadModuleGraph file
  case graph of
    Left e -> putErrorExit e >> return ""
    Right units -> return (assembleSources units)

buildRO :: String -> IO ()
buildRO file = do
  src <- readProgramWithImports file
  names <- case Parser.parseProgram src of
    Left e -> putErrorExit e >> return []
    Right prog -> return (dedupe ([bName b | TBind b <- prog] ++ ["main"]))
  let out = dropExtension file ++ ".ro"
      obj = RFile
        { rMagic = RMagic 0x52415748 0x00000001 0x00000000 0x00000000
        , rVersion = 1
        , rCodeSections =
            [ CodeSection fname 0 (fromIntegral (length fname)) (BS.pack (map (fromIntegral . fromEnum) fname)) 1
            | fname <- names
            ]
        , rDataSections =
            [ DataSection "source" 0 (fromIntegral (length src)) (BS.pack (map (fromIntegral . fromEnum) src)) ]
        , rSymbols =
            [ Symbol fname STFunc (fromIntegral i) 0 0 SVGlobal
            | (i, fname) <- zip [0 ..] names
            ]
        , rRelocations = []
        , rEntryPoint = Just "main"
        }
  writeRO out obj
  putStrLn ("Wrote object: " ++ out)
  where
    dedupe [] = []
    dedupe (x : xs) = x : dedupe (filter (/= x) xs)

linkROs :: [String] -> IO ()
linkROs rawArgs =
  case parseLinkArgs rawArgs of
    Left err -> putErrorExit err
    Right (mkey, noEncrypt, files) ->
      case files of
        [] -> putStrLn "nothing to link"
        (firstFile : _) -> do
          putStrLn ("Linking " ++ unwords files ++ " ...")
          let out = dropExtension firstFile ++ ".exe"
              cfg = defaultLinkConfig out files
              opts = LinkOptions { loEncrypt = not noEncrypt, loUserKey = mkey }
          linkWith cfg opts
          putStrLn ("Linked: " ++ out)

parseLinkArgs :: [String] -> Either String (Maybe String, Bool, [String])
parseLinkArgs = go Nothing False []
  where
    go mkey noEncrypt acc [] = Right (mkey, noEncrypt, reverse acc)
    go _ noEncrypt acc ("--key" : value : rest) = go (Just value) noEncrypt acc rest
    go _ _ _ ("--key" : []) = Left "--key requires a value"
    go mkey _ acc ("--no-encrypt" : rest) = go mkey True acc rest
    go mkey noEncrypt acc (arg : rest) = go mkey noEncrypt (arg : acc) rest

runExe :: String -> [String] -> IO ()
runExe file args = do
  result <- readExecutable file
  case result of
    Left err -> putErrorExit ("cannot load executable: " ++ err)
    Right exe -> do
      let src = map (toEnum . fromIntegral) (BS.unpack (exeData exe))
      runProgramWithArgs src args

nativeExe :: String -> Maybe String -> IO ()
nativeExe file mout = do
  src <- readProgramWithImports file
  let workDir = ".raskell-cache" </> "native-objects"
      mainPath = workDir </> "NativeMain.hs"
      out = maybe (dropExtension file ++ ".native") id mout
  createDirectoryIfMissing True workDir
  writeFile mainPath (nativeMainSource src)
  code <- rawSystem "ghc" ["-O1", "-isrc", "-outputdir", workDir, "-o", out, mainPath]
  case code of
    ExitSuccess -> putStrLn ("Native executable: " ++ out)
    _ -> putErrorExit "native compilation failed"

baseName :: FilePath -> String
baseName = reverse . takeWhile (/= '/') . reverse

projectRun :: IO ()
projectRun = do
  loaded <- loadProject
  case loaded of
    Left e -> putErrorExit e
    Right (root, manifest) -> do
      sources <- collectProjectSources root manifest
      srcs <- mapM readSourceFile sources
      runProgramWithArgs (concat srcs) []

projectCheck :: IO ()
projectCheck = do
  loaded <- loadProject
  case loaded of
    Left e -> putErrorExit e
    Right (root, manifest) -> do
      sources <- collectProjectSources root manifest
      srcs <- mapM readSourceFile sources
      case Parser.parseProgram (concat srcs) of
        Left e -> putErrorExit e
        Right prog -> do
          let hir = desugarProg prog
          case typeCheckProg hir of
            Left errs -> mapM_ putErrorExit errs
            Right _ -> putStrLn "Type checking passed!"

nativeMainSource :: String -> String
nativeMainSource src = unlines
  [ "module Main where"
  , ""
  , "import Session.Session (runProgram)"
  , ""
  , "main :: IO ()"
  , "main = runProgram " ++ show src
  ]

putErrorExit :: String -> IO ()
putErrorExit e = putErr ("error: " ++ e) >> exitFailure

readSourceFile :: String -> IO String
readSourceFile file =
  catch (readFile file)
    (\ (e :: SomeException) -> putErr ("error: cannot read " ++ file ++ ": " ++ show e) >> exitFailure >> return "")

assembleFile :: String -> IO ()
assembleFile file = do
  src <- readSourceFile file
  case assemble src of
    Left e -> putErrorExit e
    Right instrs -> do
      putStrLn "-- assembled"
      putStr (disassemble instrs)
      let hexStr = encodeHex instrs
      putStrLn ("-- encoded (" ++ show (length hexStr `div` 2) ++ " bytes)")
      putStrLn hexStr
      case decodeHex hexStr of
        Left e -> putErrorExit ("decode: " ++ e)
        Right decoded ->
          if map show decoded == map show instrs
            then putStrLn "-- decode roundtrip OK"
            else putErrorExit "decode roundtrip mismatch"

encodeFileAsm :: String -> IO ()
encodeFileAsm file = do
  src <- readSourceFile file
  case assemble src of
    Left e -> putErrorExit e
    Right instrs -> putStrLn (encodeHex instrs)

runAsmFile :: String -> IO ()
runAsmFile file = do
  src <- readSourceFile file
  case assemble src of
    Left e -> putErrorExit e
    Right instrs
      | null instrs -> return ()
      | otherwise -> runAsm instrs

runAsm :: [Instr] -> IO ()
runAsm instrs = do
  let code = Code "asm_main" 0 (listArray (0, length instrs - 1) instrs) 64 0
      codes = array (0, 0) [(0, code)]
  case verifyProgram codes of
    [] -> return ()
    errs -> do
      putStr (renderVerifyErrors errs)
      exitFailure
  globalsArr <- newListArray (0, 1) [VNil, VNil]
  st <- VM.newVMState globalsArr 2 codes
  _ <- (VM.execTop st 0 >> return ()) `catch` (\ (e :: VMError) -> putErr ("error: " ++ vmErrorMsg e) >> exitFailure)
         `finally` VM.flushOut st
  return ()

verifyFile :: Prog -> IO ()
verifyFile prog = do
  sess <- emptySession
  case Compiler.compileProgramWith (sessGlobals sess) (sessNextGlobal sess) (sessFuncs sess) (sessNextCode sess) prog of
    Left e -> putErrorExit e
    Right cr -> do
      let codesMap = crCodes cr
          codesArr = array (0, max (-1) (crNextCode cr - 1))
                       [ (i, codesMap Map.! i) | i <- [0 .. crNextCode cr - 1] ]
      putStr (renderVerifyErrors (verifyProgram codesArr))
      if null (verifyProgram codesArr)
        then return ()
        else exitFailure

dumpRegs :: String -> IO ()
dumpRegs file = do
  src <- readSourceFile file
  sess <- emptySession
  case compileSource sess src of
    Left e -> putErrorExit e
    Right (cr, _) -> do
      let codesMap = crCodes cr
      mapM_ (\i -> do
               let code = codesMap Map.! i
               putStr (renderLowered (codeName code) (lowerCode code))) [0 .. crNextCode cr - 1]

dumpBytecode :: String -> IO ()
dumpBytecode file = do
  src <- readProgramWithImports file
  sess0 <- emptySession
  sessPre <- loadPreludeNow sess0
  case compileSource sessPre src of
    Left e -> putErrorExit e
    Right (cr, _) -> do
      let codesMap = crCodes cr
      mapM_ (\ (i, code) -> do
               putStrLn ("-- func " ++ show i ++ " " ++ codeName code ++ " arity=" ++ show (codeArity code) ++ " locals=" ++ show (codeNLocals code) ++ " captures=" ++ show (codeNCaptures code))
               mapM_ (\ (pc, ins) -> putStrLn ("  " ++ show pc ++ ": " ++ show ins)) (zip [0 ..] (elems (codeInstrs code)))) (Map.toList codesMap)
      putStrLn ("main = " ++ show (crMain cr))

replLoop :: IO ()
replLoop = do
  sess0 <- emptySession
  sess1 <- loadPrelude sess0
  putStrLn (versionStr ++ " - type :quit to exit, $write is puts/print")
  loop sess1 ""
  where
    loop sess buf = do
      putStr (if null buf then "raw> " else ".. ")
      hFlush stdout
      eof <- isEOF
      if eof
        then return ()
        else do
          line <- getLine
          let trimmed = trim line
          if trimmed == ":quit" || trimmed == "quit" || trimmed == "exit"
            then if null buf then return () else loop sess buf
            else do
              let src = if null buf then line else buf ++ "\n" ++ line
              if isIncomplete src
                then loop sess src
                else do
                  sess' <- replEval sess src
                  loop sess' ""

replEval :: Session -> String -> IO Session
replEval sess src =
  if all (\ c -> c == ' ' || c == '\t' || c == '\n' || c == '\r') src
    then return sess
    else
      case compileSource sess src of
        Left e -> putErr ("error: " ++ e) >> return sess
        Right (cr, _) ->
          catch
            (do
              (sess', result) <- executeCompiled sess cr []
              printReplResult src result
              return sess')
            (\ (e :: VMError) -> putErr ("error: " ++ vmErrorMsg e) >> return sess)

printReplResult :: String -> Value -> IO ()
printReplResult _ VNil = return ()
printReplResult _ v = putStrLn ("=> " ++ inspectVal v)

trim :: String -> String
trim s = reverse (dropWhile isWs (reverse (dropWhile isWs s)))
  where
    isWs c = c == ' ' || c == '\t' || c == '\r' || c == '\n'

isIncomplete :: String -> Bool
isIncomplete src =
  let stripped = stripStrAndComments src
      depthParen = netDepth '(' ')' stripped
      depthBrack = netDepth '[' ']' stripped
      depthBrace = netDepth '{' '}' stripped
      lastChar = lastNonSpace stripped
      trimmed = trim stripped
  in depthParen > 0 || depthBrack > 0 || depthBrace > 0 || lastChar `elem` "+-*/%=<>.,|([{\\$" || endsWithKeyword trimmed
  where
    netDepth o c s = go 0 s
      where
        go n [] = n
        go n (x : xs)
          | x == o = go (n + 1) xs
          | x == c = go (n - 1) xs
          | otherwise = go n xs
    lastNonSpace s =
      case reverse (dropWhile (\ c -> c == ' ' || c == '\t' || c == '\r') s) of
        [] -> ' '
        (x : _) -> x
    endsWithKeyword s =
      any (\ kw -> kw `isSuffixOf` s) [" then", " do", " else", " of", " in", " let", " begin"]

isSuffixOf :: String -> String -> Bool
isSuffixOf needle haystack =
  let n = length needle
      h = drop (length haystack - n) haystack
  in n <= length haystack && h == needle

stripStrAndComments :: String -> String
stripStrAndComments s = go s
  where
    go [] = []
    go ('"' : cs) = '"' : goDouble cs
    go ('\'' : cs) = '\'' : goSingle cs
    go ('-' : '-' : cs) = go (dropLine cs)
    go ('#' : cs) = go (dropLine cs)
    go (c : cs) = c : go cs
    goDouble [] = []
    goDouble ('"' : cs) = '"' : go cs
    goDouble ('\\' : c : cs) = '\\' : c : goDouble cs
    goDouble (c : cs) = c : goDouble cs
    goSingle [] = []
    goSingle ('\'' : cs) = '\'' : go cs
    goSingle ('\\' : c : cs) = '\\' : c : goSingle cs
    goSingle (c : cs) = c : goSingle cs
    dropLine [] = []
    dropLine s'@('\n' : _) = s'
    dropLine (_ : cs) = dropLine cs

debugDispatch :: [String] -> IO ()
debugDispatch rest = do
  let file = case rest of
        (f : _) -> f
        [] -> ""
      trace = "--trace" `elem` rest
      breaks = [ takeWhile (/= ' ') (drop (length "--break=") a) | a <- rest, "--break=" `isPrefixOf'` a ]
  if null file || "-" `isPrefixOf'` file
    then putStrLn "usage: raskell --debug file.rhs [--break=fn]... [--trace]"
    else do
      src <- readFile file
      runProgramDebug src [] trace breaks
  where
    isPrefixOf' p x = take (length p) x == p
