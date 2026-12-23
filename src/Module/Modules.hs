module Module.Modules where

import Data.Char (isAlphaNum, isSpace)
import Data.List (isPrefixOf, nub)
import Data.Maybe (fromMaybe)
import System.Directory (doesFileExist, doesDirectoryExist, canonicalizePath)
import System.FilePath (takeDirectory, (</>), dropExtension)

data ModuleUnit = ModuleUnit
  { muPath :: FilePath
  , muName :: String
  , muImports :: [String]
  , muSource :: String
  } deriving (Show)

loadModuleGraph :: FilePath -> IO (Either String [ModuleUnit])
loadModuleGraph rootFile = do
  exists <- doesFileExist rootFile
  if not exists
    then return (Left ("no such file: " ++ rootFile))
    else do
      rootPath <- canonicalizePath rootFile
      rootSrc <- readFile rootPath
      let rootUnit = mkUnit rootPath rootSrc
      go [rootUnit] [rootPath] []
  where
    go [] _ done = return (Right (reverse done))
    go (u : pending) visited done = do
      let dir = takeDirectory (muPath u)
      resolved <- mapM (resolveImport dir) (muImports u)
      case sequence resolved of
        Left err -> return (Left err)
        Right paths -> do
          fresh <- filterM (\p -> return (p `notElem` visited)) paths
          units <- mapM (\p -> do src <- readFile p; return (mkUnit p src)) fresh
          go (units ++ pending) (visited ++ fresh) (if muPath u `elem` map muPath done then done else u : done)
    resolveImport dir name =
      let candidates = [ dir </> name ++ ".rhs"
                       , dir </> name ++ ".rk"
                       , dir </> name </> "Main.rhs"
                       , dir </> name </> "mod.rhs"
                       ]
      in firstExisting name candidates
    firstExisting name [] = return (Left ("cannot resolve import: " ++ name))
    firstExisting name (c : cs) = do
      ok <- doesFileExist c
      if ok then Right <$> canonicalizePath c else firstExisting name cs

mkUnit :: FilePath -> String -> ModuleUnit
mkUnit path src = ModuleUnit
  { muPath = path
  , muName = fromMaybe (dropExtension path) (moduleNameOf src)
  , muImports = importsOf src
  , muSource = src
  }

moduleNameOf :: String -> Maybe String
moduleNameOf src =
  case [ rest | line <- lines src, ("module " `isPrefixOf`) (trim line), let rest = trim (drop 7 line) ] of
    (n : _) -> Just (takeWhile isNameChar n)
    _ -> Nothing
  where
    isNameChar c = isAlphaNum c || c == '_' || c == '.' || c == '/' || c == '/'

importsOf :: String -> [String]
importsOf src =
  nub [ takeWhile isNameChar (trim (drop 7 (trim line)))
      | line <- lines src
      , "import " `isPrefixOf` trim line
      ]
  where
    isNameChar c = isAlphaNum c || c == '_' || c == '.' || c == '/' || c == '/'

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

filterM :: (a -> IO Bool) -> [a] -> IO [a]
filterM _ [] = return []
filterM p (x : xs) = do
  ok <- p x
  rest <- filterM p xs
  return (if ok then x : rest else rest)

stripHeaders :: String -> String
stripHeaders src = unlines
  [ line
  | line <- lines src
  , not ("module " `isPrefixOf` trim line)
  , not ("import " `isPrefixOf` trim line)
  ]

assembleSources :: [ModuleUnit] -> String
assembleSources units = intercalateUnits (map (stripHeaders . muSource) units)
  where
    intercalateUnits [] = ""
    intercalateUnits (s : ss) = s ++ "\n" ++ concatMap (\ x -> ";\n" ++ x) ss