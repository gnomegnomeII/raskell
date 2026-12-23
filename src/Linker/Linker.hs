module Linker.Linker where

import Control.Applicative ((<|>))
import Control.Exception (Exception, throwIO)
import Control.Monad (replicateM)
import Data.Binary (Binary, Get, Put, get, put, decodeFileOrFail, encodeFile)
import Data.Binary.Get (getWord32le, getWord64le, getByteString, getLazyByteString, runGet, getRemainingLazyByteString)
import Data.Binary.Put (putWord32le, putWord64le, putByteString, runPut)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Int (Int64)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)
import System.FilePath (takeExtension, takeBaseName, (</>))
import System.Directory (listDirectory, doesFileExist)

data RMagic = RMagic Word32 Word32 Word32 Word32 deriving (Show, Eq)

magicNumber :: RMagic
magicNumber = RMagic 0x52415748 0x00000001 0x00000000 0x00000000

data RFile = RFile
  { rMagic :: RMagic
  , rVersion :: Word32
  , rCodeSections :: [CodeSection]
  , rDataSections :: [DataSection]
  , rSymbols :: [Symbol]
  , rRelocations :: [Relocation]
  , rEntryPoint :: Maybe String
  } deriving (Show)

data CodeSection = CodeSection
  { csName :: String
  , csOffset :: Word64
  , csSize :: Word64
  , csCode :: ByteString
  , csInstrCount :: Word32
  } deriving (Show, Eq)

data DataSection = DataSection
  { dsName :: String
  , dsOffset :: Word64
  , dsSize :: Word64
  , dsData :: ByteString
  } deriving (Show, Eq)

data Symbol = Symbol
  { symName :: String
  , symType :: SymbolType
  , symSection :: Word32
  , symOffset :: Word64
  , symSize :: Word64
  , symVisibility :: SymbolVisibility
  } deriving (Show)

data SymbolType
  = STFunc
  | STData
  | STGlobal
  | STBuiltin
  | STExternal
  deriving (Show, Eq)

data SymbolVisibility
  = SVGlobal
  | SVLocal
  | SVWeak
  deriving (Show, Eq)

data Relocation = Relocation
  { relSection :: Word32
  , relOffset :: Word64
  , relType :: RelocationType
  , relSymbol :: String
  , relAddend :: Int64
  } deriving (Show)

data RelocationType
  = R_ABS64
  | R_PC32
  | R_REL32
  deriving (Show, Eq)

instance Binary RMagic where
  put (RMagic a b c d) = put a >> put b >> put c >> put d
  get = RMagic <$> get <*> get <*> get <*> get

instance Binary RFile where
  put f = do
    put (rMagic f)
    put (rVersion f)
    put (fromIntegral (length (rCodeSections f)) :: Word32)
    mapM_ put (rCodeSections f)
    put (fromIntegral (length (rDataSections f)) :: Word32)
    mapM_ put (rDataSections f)
    put (fromIntegral (length (rSymbols f)) :: Word32)
    mapM_ put (rSymbols f)
    put (fromIntegral (length (rRelocations f)) :: Word32)
    mapM_ put (rRelocations f)
    put (rEntryPoint f)
  get = do
    m <- get
    v <- get
    nc <- get :: Get Word32
    cs <- replicateM (fromIntegral nc) get
    nd <- get :: Get Word32
    ds <- replicateM (fromIntegral nd) get
    ns <- get :: Get Word32
    ss <- replicateM (fromIntegral ns) get
    nr <- get :: Get Word32
    rs <- replicateM (fromIntegral nr) get
    ep <- get
    return (RFile m v cs ds ss rs ep)

instance Binary CodeSection where
  put s = put (csName s) >> put (csOffset s) >> put (csSize s) >> put (csCode s) >> put (csInstrCount s)
  get = CodeSection <$> get <*> get <*> get <*> get <*> get

instance Binary DataSection where
  put s = put (dsName s) >> put (dsOffset s) >> put (dsSize s) >> put (dsData s)
  get = DataSection <$> get <*> get <*> get <*> get

instance Binary Symbol where
  put s = put (symName s) >> put (symType s) >> put (symSection s) >> put (symOffset s) >> put (symSize s) >> put (symVisibility s)
  get = Symbol <$> get <*> get <*> get <*> get <*> get <*> get

instance Binary SymbolType where
  put STFunc = put (0 :: Word8)
  put STData = put (1 :: Word8)
  put STGlobal = put (2 :: Word8)
  put STBuiltin = put (3 :: Word8)
  put STExternal = put (4 :: Word8)
  get = do
    t <- get :: Get Word8
    return $ case t of
      0 -> STFunc
      1 -> STData
      2 -> STGlobal
      3 -> STBuiltin
      4 -> STExternal
      _ -> STFunc

instance Binary SymbolVisibility where
  put SVGlobal = put (0 :: Word8)
  put SVLocal = put (1 :: Word8)
  put SVWeak = put (2 :: Word8)
  get = do
    t <- get :: Get Word8
    return $ case t of
      0 -> SVGlobal
      1 -> SVLocal
      2 -> SVWeak
      _ -> SVGlobal

instance Binary Relocation where
  put r = put (relSection r) >> put (relOffset r) >> put (relType r) >> put (relSymbol r) >> put (relAddend r)
  get = Relocation <$> get <*> get <*> get <*> get <*> get

instance Binary RelocationType where
  put R_ABS64 = put (0 :: Word8)
  put R_PC32 = put (1 :: Word8)
  put R_REL32 = put (2 :: Word8)
  get = do
    t <- get :: Get Word8
    return $ case t of
      0 -> R_ABS64
      1 -> R_PC32
      2 -> R_REL32
      _ -> R_ABS64

writeRO :: FilePath -> RFile -> IO ()
writeRO path rfile = encodeFile path rfile

readRO :: FilePath -> IO (Either String RFile)
readRO path = do
  result <- decodeFileOrFail path
  case result of
    Left (_, err) -> return (Left err)
    Right rfile -> return (Right rfile)

data LinkConfig = LinkConfig
  { lcOutputPath :: FilePath
  , lcInputFiles :: [FilePath]
  , lcLibraryPaths :: [FilePath]
  , lcLibraries :: [String]
  , lcEntryPoint :: Maybe String
  , lcStrip :: Bool
  , lcDebug :: Bool
  } deriving (Show)

defaultLinkConfig :: FilePath -> [FilePath] -> LinkConfig
defaultLinkConfig out inputs = LinkConfig
  { lcOutputPath = out
  , lcInputFiles = inputs
  , lcLibraryPaths = []
  , lcLibraries = []
  , lcEntryPoint = Nothing
  , lcStrip = False
  , lcDebug = True
  }

data LinkError
  = LEFileNotFound FilePath
  | LEInvalidMagic FilePath
  | LEVersionMismatch FilePath Word32 Word32
  | LESymbolNotFound String
  | LESymbolMultiplyDefined String [FilePath]
  | LEInvalidRelocation FilePath String
  | LEIOError FilePath String
  deriving (Show)

instance Exception LinkError

throwLE :: LinkError -> IO a
throwLE = throwIO

link :: LinkConfig -> IO ()
link cfg = do
  rfiles <- mapM readAndCheck (lcInputFiles cfg)
  let merged = mergeRFiles rfiles
  let resolved = resolveSymbols merged
  let relocated = applyRelocations resolved
  let exe = buildExecutable cfg relocated
  writeExecutable (lcOutputPath cfg) exe

readAndCheck :: FilePath -> IO RFile
readAndCheck path = do
  exists <- doesFileExist path
  if not exists then throwLE (LEFileNotFound path) else return ()
  erfile <- readRO path
  case erfile of
    Left err -> throwLE (LEIOError path err)
    Right rfile -> do
      if rMagic rfile /= magicNumber
        then throwLE (LEInvalidMagic path)
        else if rVersion rfile /= 1
          then throwLE (LEVersionMismatch path 1 (rVersion rfile))
          else return rfile

mergeRFiles :: [RFile] -> RFile
mergeRFiles [] = RFile magicNumber 1 [] [] [] [] Nothing
mergeRFiles rfiles = RFile magicNumber 1 allCode allData allSyms allRels entry
  where
    allCode = concatMap rCodeSections rfiles
    allData = concatMap rDataSections rfiles
    allSyms = concatMap rSymbols rfiles
    allRels = concatMap rRelocations rfiles
    entry = case [ep | ep <- mapMaybe rEntryPoint rfiles, not (null ep)] of
              (e:_) -> Just e
              _ -> Nothing

resolveSymbols :: RFile -> RFile
resolveSymbols rfile = rfile { rSymbols = resolved }
  where
    symMap = Map.fromListWithKey (\name _ _ -> error ("duplicate symbol: " ++ name))
              [(symName s, s) | s <- rSymbols rfile]
    resolved = Map.elems symMap

applyRelocations :: RFile -> RFile
applyRelocations rfile = rfile
  { rCodeSections = map relocateCode (rCodeSections rfile)
  , rDataSections = map relocateData (rDataSections rfile)
  }
  where
    symAddr s = Map.lookup s (Map.fromList [(symName sym, symOffset sym + sectionBase sym) | sym <- rSymbols rfile])
    sectionBase sym =
      case symType sym of
        STFunc -> sum [csOffset cs + csSize cs | cs <- rCodeSections rfile, csOffset cs <= symOffset sym]
        _ -> 0
    relocateCode cs = cs { csCode = applyRelocsToBytes (csCode cs) (filter (\r -> relSection r == findSectionIndex cs (rCodeSections rfile)) (rRelocations rfile)) (symAddr) }
    relocateData ds = ds { dsData = applyRelocsToBytes (dsData ds) (filter (\r -> relSection r == findSectionIndex ds (rDataSections rfile)) (rRelocations rfile)) (symAddr) }
    findSectionIndex sec secs =
      case [i | (i, s) <- zip [0..] secs, s == sec] of
        (i : _) -> fromIntegral i
        [] -> maxBound
    applyRelocsToBytes bs rels lookup = bs

buildExecutable :: LinkConfig -> RFile -> Executable
buildExecutable cfg rfile = Executable
  { exeMagic = exeMagicNumber
  , exeVersion = 1
  , exeEntry = case lcEntryPoint cfg <|> rEntryPoint rfile of
                  Just e -> e
                  Nothing -> "main"
  , exeCode = BS.concat [csCode cs | cs <- rCodeSections rfile]
  , exeData = BS.concat [dsData ds | ds <- rDataSections rfile]
  , exeSymbols = if lcStrip cfg then [] else rSymbols rfile
  , exeRelocations = if lcStrip cfg then [] else rRelocations rfile
  , exeDebugInfo = if lcDebug cfg then buildDebugInfo rfile else BS.empty
  }

exeMagicNumber :: Word64
exeMagicNumber = 0x4558455241574800

data Executable = Executable
  { exeMagic :: Word64
  , exeVersion :: Word32
  , exeEntry :: String
  , exeCode :: ByteString
  , exeData :: ByteString
  , exeSymbols :: [Symbol]
  , exeRelocations :: [Relocation]
  , exeDebugInfo :: ByteString
  } deriving (Show)

instance Binary Executable where
  put e = do
    put (exeMagic e)
    put (exeVersion e)
    put (exeEntry e)
    put (exeCode e)
    put (exeData e)
    put (exeSymbols e)
    put (exeRelocations e)
    put (exeDebugInfo e)
  get = Executable <$> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get

writeExecutable :: FilePath -> Executable -> IO ()
writeExecutable path exe = encodeFile path exe

readExecutable :: FilePath -> IO (Either String Executable)
readExecutable path = do
  result <- decodeFileOrFail path
  case result of
    Left (_, err) -> return (Left err)
    Right exe -> return (Right exe)

buildDebugInfo :: RFile -> ByteString
buildDebugInfo rfile = BSL.toStrict . runPut $ do
  put (fromIntegral (length (rCodeSections rfile)) :: Word32)
  mapM_ putCodeDebug (rCodeSections rfile)
  where
    putCodeDebug cs = do
      put (csName cs)
      put (csOffset cs)
      put (csSize cs)
      put (csInstrCount cs)

loadExecutable :: FilePath -> IO (Either String Executable)
loadExecutable = readExecutable