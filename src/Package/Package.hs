module Package.Package where

import Data.Char (isSpace)
import Data.List (isPrefixOf, sort, nub)
import Data.Maybe (mapMaybe)
import System.Directory
  ( createDirectory
  , doesDirectoryExist
  , doesFileExist
  , getCurrentDirectory
  , listDirectory
  )
import System.FilePath ((</>), takeDirectory, takeExtension)

data Dependency = Dependency
  { depName :: String
  , depPath :: FilePath
  } deriving (Show, Eq)

data Manifest = Manifest
  { pkgName :: String
  , pkgVersion :: String
  , pkgEntry :: FilePath
  , pkgSrcDirs :: [FilePath]
  , pkgExtensions :: [String]
  , pkgDeps :: [Dependency]
  } deriving (Show, Eq)

manifestFileName :: FilePath
manifestFileName = "raskell.rhspkg"

manifestFileNames :: [FilePath]
manifestFileNames = ["raskell.rhspkg", "raskell.toml"]

defaultManifest :: String -> Manifest
defaultManifest name = Manifest
  { pkgName = name
  , pkgVersion = "0.1.0"
  , pkgEntry = "src/Main.rhs"
  , pkgSrcDirs = ["src"]
  , pkgExtensions = ["rhs", "rk"]
  , pkgDeps = []
  }

renderManifest :: Manifest -> String
renderManifest m = unlines $
  [ "[package]"
  , "name = \"" ++ pkgName m ++ "\""
  , "version = \"" ++ pkgVersion m ++ "\""
  , "entry = \"" ++ pkgEntry m ++ "\""
  , ""
  , "[source]"
  ] ++ [ "dirs = \"" ++ unwords (pkgSrcDirs m) ++ "\""
       , "extensions = \"" ++ unwords (pkgExtensions m) ++ "\""
       ] ++
  [ ""
  , "[dependencies]"
  ] ++ [ depName d ++ " = { path = \"" ++ depPath d ++ "\" }" | d <- pkgDeps m ]

parseManifest :: String -> Either String Manifest
parseManifest src = do
  entries <- parseLines (lines src)
  let get key def = maybe def stripQuotes (lookup key entries)
      deps = [ Dependency k (stripQuotes v)
             | (k, v) <- entries
             , "{ path" `isPrefixOf` v
             ]
  return Manifest
    { pkgName = get "name" "app"
    , pkgVersion = get "version" "0.1.0"
    , pkgEntry = get "entry" "src/Main.rhs"
    , pkgSrcDirs = words (get "dirs" "src")
    , pkgExtensions = words (get "extensions" "rhs rk")
    , pkgDeps = deps
    }
  where
    parseLines ls = concat <$> mapM parseLine (filter keep ls)
    keep l = let t = trim l in not (null t) && head t /= '#' && head t /= '['
    parseLine l =
      case break (== '=') l of
        (k, '=' : v) -> Right [(trim k, trim v)]
        _ -> Left ("bad manifest line: " ++ l)
    extractQuoted v =
      case v of
        ('"' : rest) -> case break (== '"') rest of
          (q, _ : _) -> Just q
          _ -> Nothing
        _ -> Nothing
    stripQuotes v =
      let v' = trim v
      in case extractQuoted v' of
           Just q -> q
           Nothing -> v'

anyM :: (a -> IO Bool) -> [a] -> IO Bool
anyM _ [] = return False
anyM p (x : xs) = do
  ok <- p x
  if ok then return True else anyM p xs

firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting [] = return Nothing
firstExisting (x : xs) = do
  ok <- doesFileExist x
  if ok then return (Just x) else firstExisting xs

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

findProjectRoot :: IO (Maybe FilePath)
findProjectRoot = do
  cwd <- getCurrentDirectory
  go cwd
  where
    go dir = do
      here <- anyM (\m -> doesFileExist (dir </> m)) manifestFileNames
      if here
        then return (Just dir)
        else do
          let parent = takeDirectory dir
          if parent == dir
            then return Nothing
            else go parent

loadProject :: IO (Either String (FilePath, Manifest))
loadProject = do
  mroot <- findProjectRoot
  case mroot of
    Nothing -> return (Left ("no " ++ manifestFileName ++ " found in this directory or above"))
    Just root -> do
      mfile <- firstExisting manifestFileNames
      case mfile of
        Nothing -> return (Left ("missing " ++ manifestFileName))
        Just path -> do
          src <- readFile (root </> path)
          case parseManifest src of
            Left e -> return (Left e)
            Right m -> return (Right (root, m))

initProject :: FilePath -> String -> IO ()
initProject dir name = do
  let root = if null dir then "." else dir
      manifest = defaultManifest name
  exists <- doesDirectoryExist root
  if not exists then createDirectoryIfMissing' root else return ()
  createDirectoryIfMissing' (root </> "src")
  writeFile (root </> manifestFileName) (renderManifest manifest)
  hasMain <- doesFileExist (root </> "src" </> "Main.rhs")
  if not hasMain
    then writeFile (root </> "src" </> "Main.rhs") (starterProgram name)
    else return ()
  putStrLn ("Created project " ++ name ++ " in " ++ root)

createDirectoryIfMissing' :: FilePath -> IO ()
createDirectoryIfMissing' p = do
  e <- doesDirectoryExist p
  if e
    then return ()
    else do
      let parent = takeDirectory p
      if parent /= p then createDirectoryIfMissing' parent else return ()
      createDirectory p

starterProgram :: String -> String
starterProgram name = unlines
  [ "# " ++ name
  , ""
  , "greet who = \"hello, #{who}!\""
  , ""
  , "puts (greet \"" ++ name ++ "\")"
  ]

collectProjectSources :: FilePath -> Manifest -> IO [FilePath]
collectProjectSources root manifest = do
  entryOk <- doesFileExist (root </> pkgEntry manifest)
  let entry = if entryOk then [root </> pkgEntry manifest] else []
  local <- fmap concat $ mapM (listSources root (pkgExtensions manifest)) (pkgSrcDirs manifest)
  depSrcs <- fmap concat $ mapM (\ d -> do
                                   let depRoot = root </> depPath d
                                   exists <- doesDirectoryExist depRoot
                                   if exists
                                     then listSources depRoot (pkgExtensions manifest) "src"
                                     else return []) (pkgDeps manifest)
  return (sort (nub (entry ++ local ++ depSrcs)))

listSources :: FilePath -> [String] -> FilePath -> IO [FilePath]
listSources root exts sub = do
  let dir = root </> sub
  exists <- doesDirectoryExist dir
  if not exists
    then return []
    else do
      entries <- listDirectory dir
      fmap concat $ mapM (\ e -> do
                              let path = dir </> e
                              isDir <- doesDirectoryExist path
                              if isDir
                                then listSources root exts (sub </> e)
                                else if drop 1 (takeExtension e) `elem` exts
                                  then return [path]
                                  else return []) entries

