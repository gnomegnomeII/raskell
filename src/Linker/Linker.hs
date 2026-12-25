module Linker.Linker where

import Control.Applicative ((<|>))
import Control.Exception (Exception, SomeException, evaluate, throwIO, try)
import Control.Monad (replicateM)
import Data.Binary (Binary, Get, Put, get, put, decodeFileOrFail, encodeFile)
import Data.Binary.Get (getWord32le, getWord64le, getByteString, getLazyByteString, runGet, getRemainingLazyByteString)
import Data.Binary.Put (putWord32le, putWord64le, putByteString, runPut)
import Data.Bits (complement, shiftL, shiftR, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Int (Int64)
import Data.List (foldl')
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)
import System.Directory (listDirectory, doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath (takeExtension, takeBaseName, (</>))
import System.IO (Handle, IOMode (ReadMode), hClose, hGetChar, openBinaryFile)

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

data LinkOptions = LinkOptions
  { loEncrypt :: Bool
  , loUserKey :: Maybe String
  }

defaultLinkOptions :: LinkOptions
defaultLinkOptions = LinkOptions
  { loEncrypt = True
  , loUserKey = Nothing
  }

linkWith :: LinkConfig -> LinkOptions -> IO ()
linkWith cfg opts = do
  rfiles <- mapM readAndCheck (lcInputFiles cfg)
  let merged = mergeRFiles rfiles
  let resolved = resolveSymbols merged
  let relocated = applyRelocations resolved
  let exe = buildExecutable cfg relocated
  writeExecutableWith (lcOutputPath cfg) exe opts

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
link cfg = linkWith cfg defaultLinkOptions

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
writeExecutable path exe = writeExecutableWith path exe defaultPlainLinkOptions
  where
    defaultPlainLinkOptions = LinkOptions False Nothing

writeExecutableWith :: FilePath -> Executable -> LinkOptions -> IO ()
writeExecutableWith path exe opts
  | not (loEncrypt opts) = encodeFile path exe
  | otherwise = do
      salt <- randomBytes 16
      nonce <- randomBytes 12
      let payload = BSL.toStrict (runPut (put exe))
          key = deriveExeKey (loUserKey opts) salt
          cipherText = chacha20Crypt key nonce payload
          keyId = case loUserKey opts of
            Just _ -> 1
            Nothing -> 0
          tag = sha256Digest (BS.concat [salt, cipherText, nonce])
          header = BS.concat
            [ encryptedExeMagic
            , leWord32Bytes (1 :: Word32)
            , BS.pack [1 :: Word8]
            , BS.pack [1 :: Word8]
            , BS.pack [keyId]
            , BS.pack [0 :: Word8]
            , salt
            , nonce
            , leWord64Bytes (fromIntegral (BS.length payload) :: Word64)
            , tag
            ]
      BS.writeFile path (BS.concat [header, cipherText])

readExecutable :: FilePath -> IO (Either String Executable)
readExecutable path = do
  mkey <- lookupEnv exeKeyEnvVar
  readExecutableWithKey mkey path

readExecutableWithKey :: Maybe String -> FilePath -> IO (Either String Executable)
readExecutableWithKey mkey path = do
  content <- try (BS.readFile path) :: IO (Either SomeException ByteString)
  case content of
    Left err -> return (Left (show err))
    Right raw
      | encryptedExeMagic `BS.isPrefixOf` raw -> decryptExecutable mkey path raw
      | otherwise -> legacyExecutable path

legacyExecutable :: FilePath -> IO (Either String Executable)
legacyExecutable path = do
  result <- decodeFileOrFail path
  case result of
    Left (_, err) -> return (Left err)
    Right exe -> return (Right exe)

encryptedExeMagic :: ByteString
encryptedExeMagic = asciiBytes "RASKENC1"

encryptedExeHeaderSize :: Int
encryptedExeHeaderSize = 84

exeKeyEnvVar :: String
exeKeyEnvVar = "RASK_EXE_KEY"

kdfConstant :: String
kdfConstant = "raskell-linker-v1"

asciiBytes :: String -> ByteString
asciiBytes s = BS.pack (map (fromIntegral . fromEnum) s)

data ExeHeader = ExeHeader
  { ehVersion :: Word32
  , ehEncFlag :: Word8
  , ehCipherId :: Word8
  , ehKeyId :: Word8
  , ehSalt :: ByteString
  , ehNonce :: ByteString
  , ehPayloadLen :: Word64
  , ehTag :: ByteString
  }

parseExeHeader :: ByteString -> Either String ExeHeader
parseExeHeader content
  | BS.length content < encryptedExeHeaderSize = Left "file too short for encrypted executable header"
  | version /= 1 = Left ("unsupported encrypted executable format version " ++ show version)
  | encFlag /= 1 = Left "encrypted executable header encryption flag mismatch"
  | cipherId /= 1 = Left ("unsupported cipher id " ++ show cipherId ++ " (only 1 = ChaCha20 is supported)")
  | keyId > 1 = Left ("unknown encrypted executable key source id " ++ show keyId)
  | otherwise = Right (ExeHeader version encFlag cipherId keyId salt nonce payloadLen tag)
  where
    version = leWord32At content 8
    encFlag = byteAt content 12
    cipherId = byteAt content 13
    keyId = byteAt content 14
    salt = BS.take 16 (BS.drop 16 content)
    nonce = BS.take 12 (BS.drop 32 content)
    payloadLen = leWord64At content 44
    tag = BS.take 32 (BS.drop 52 content)

decryptExecutable :: Maybe String -> FilePath -> ByteString -> IO (Either String Executable)
decryptExecutable mkey path content =
  case parseExeHeader content of
    Left err -> return (Left (path ++ ": " ++ err))
    Right hdr ->
      let ctLen = fromIntegral (ehPayloadLen hdr) :: Int
          salt = ehSalt hdr
          nonce = ehNonce hdr
          storedTag = ehTag hdr
          cipherText = BS.take ctLen (BS.drop encryptedExeHeaderSize content)
      in if BS.length content /= encryptedExeHeaderSize + ctLen
           then return (Left (path ++ ": encrypted container size mismatch (truncated or tampered)"))
           else case resolveExeKey (ehKeyId hdr) mkey of
             Left err -> return (Left (path ++ ": " ++ err))
             Right userKey ->
               let key = deriveExeKey userKey salt
                   plain = chacha20Crypt key nonce cipherText
               in if sha256Digest (BS.concat [salt, cipherText, nonce]) == storedTag
                    then decodeExecutableBytes path plain
                    else return (Left (path ++ ": integrity check failed: payload was modified or corrupted"))

resolveExeKey :: Word8 -> Maybe String -> Either String (Maybe String)
resolveExeKey keyId mkey =
  case keyId of
    1 -> case mkey of
      Just userKey -> Right (Just userKey)
      Nothing -> Left ("executable was linked with --key; set environment variable " ++ exeKeyEnvVar ++ " to run it")
    _ -> Right Nothing

decodeExecutableBytes :: FilePath -> ByteString -> IO (Either String Executable)
decodeExecutableBytes path plain = do
  result <- try (evaluate (runGet get (BSL.fromStrict plain))) :: IO (Either SomeException Executable)
  case result of
    Left err -> return (Left (path ++ ": cannot decode executable image: " ++ show err))
    Right exe
      | exeMagic exe /= exeMagicNumber -> return (Left (path ++ ": not a Raskell executable image"))
      | otherwise -> return (Right exe)

deriveExeKey :: Maybe String -> ByteString -> ByteString
deriveExeKey muserKey salt =
  sha256Digest (BS.concat [asciiBytes kdfConstant, userKeyBytes, salt])
  where
    userKeyBytes = case muserKey of
      Just userKey -> asciiBytes userKey
      Nothing -> BS.empty

randomBytes :: Int -> IO ByteString
randomBytes n = do
  opened <- try (openBinaryFile "/dev/urandom" ReadMode) :: IO (Either SomeException Handle)
  case opened of
    Left err -> throwLE (LEIOError "/dev/urandom" (show err))
    Right handle -> do
      chars <- mapM (const (hGetChar handle)) [1 .. n]
      hClose handle
      return (BS.pack (map (fromIntegral . fromEnum) chars))

leWord32Bytes :: Word32 -> ByteString
leWord32Bytes w = BS.pack [fromIntegral (shiftR w s) | s <- [0, 8, 16, 24]]

leWord64Bytes :: Word64 -> ByteString
leWord64Bytes w = BS.pack [fromIntegral (shiftR w s) | s <- [0, 8 .. 56]]

leWord32At :: ByteString -> Int -> Word32
leWord32At content off =
  case BS.unpack (BS.take 4 (BS.drop off content)) of
    (a : b : c : d : _) ->
      fromIntegral a + shiftL (fromIntegral b) 8 + shiftL (fromIntegral c) 16 + shiftL (fromIntegral d) 24
    _ -> 0

leWord64At :: ByteString -> Int -> Word64
leWord64At content off =
  case BS.unpack (BS.take 8 (BS.drop off content)) of
    (a : b : c : d : e : f : g : h : _) ->
      fromIntegral a
      + shiftL (fromIntegral b) 8
      + shiftL (fromIntegral c) 16
      + shiftL (fromIntegral d) 24
      + shiftL (fromIntegral e) 32
      + shiftL (fromIntegral f) 40
      + shiftL (fromIntegral g) 48
      + shiftL (fromIntegral h) 56
    _ -> 0

byteAt :: ByteString -> Int -> Word8
byteAt content off =
  case BS.unpack (BS.take 1 (BS.drop off content)) of
    (x : _) -> x
    [] -> 0

sha256Digest :: ByteString -> ByteString
sha256Digest input =
  BS.pack (concatMap word32BytesBe (stateToWords final))
  where
    msg = BS.unpack input
    len = length msg
    padded = msg ++ [0x80] ++ replicate ((55 - len) `mod` 64) 0 ++ bitLengthBytes (fromIntegral len * 8)
    final = foldl' compressSha256Block sha256InitialIv (chunk64 padded)
    bitLengthBytes n = [fromIntegral (shiftR n s) | s <- [56, 48, 40, 32, 24, 16, 8, 0]]

stateToWords :: Sha256State -> [Word32]
stateToWords (a, b, c, d, e, f, g, h) = [a, b, c, d, e, f, g, h]

word32BytesBe :: Word32 -> [Word8]
word32BytesBe w = [fromIntegral (shiftR w s) | s <- [24, 16, 8, 0]]

chunk64 :: [a] -> [[a]]
chunk64 [] = []
chunk64 xs = take 64 xs : chunk64 (drop 64 xs)

type Sha256State = (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32)

sha256InitialIv :: Sha256State
sha256InitialIv =
  ( 0x6a09e667
  , 0xbb67ae85
  , 0x3c6ef372
  , 0xa54ff53a
  , 0x510e527f
  , 0x9b05688c
  , 0x1f83d9ab
  , 0x5be0cd19
  )

compressSha256Block :: Sha256State -> [Word8] -> Sha256State
compressSha256Block state block =
  (a + ha, b + hb, c + hc, d + hd, e + he, f + hf, g + hg, h + hh)
  where
    schedule = take 64 (expandSha256Schedule (sha256BlockWords block))
    (a, b, c, d, e, f, g, h) = sha256Rounds state (zip sha256K schedule)
    (ha, hb, hc, hd, he, hf, hg, hh) = state

sha256BlockWords :: [Word8] -> [Word32]
sha256BlockWords xs = go xs
  where
    go (a : b : c : d : rest) = be32 a b c d : go rest
    go _ = []
    be32 a b c d =
      shiftL (fromIntegral a) 24 .|. shiftL (fromIntegral b) 16 .|. shiftL (fromIntegral c) 8 .|. fromIntegral d

expandSha256Schedule :: [Word32] -> [Word32]
expandSha256Schedule ws16 = ws16 ++ go ws16
  where
    go (w0 : w1 : w2 : w3 : w4 : w5 : w6 : w7 : w8 : w9 : w10 : w11 : w12 : w13 : w14 : w15 : rest) =
      let wi = sha256S1 w14 + w9 + sha256S0 w1 + w0
      in wi : go (w1 : w2 : w3 : w4 : w5 : w6 : w7 : w8 : w9 : w10 : w11 : w12 : w13 : w14 : w15 : [wi] ++ rest)
    go _ = []

sha256S0 :: Word32 -> Word32
sha256S0 x = rotr32 x 7 `xor` rotr32 x 18 `xor` shiftR x 3

sha256S1 :: Word32 -> Word32
sha256S1 x = rotr32 x 17 `xor` rotr32 x 19 `xor` shiftR x 10

sha256Rounds :: Sha256State -> [(Word32, Word32)] -> Sha256State
sha256Rounds state [] = state
sha256Rounds (a, b, c, d, e, f, g, h) ((k, w) : rest) =
  sha256Rounds (t1 + t2, a, b, c, d + t1, e, f, g) rest
  where
    bigS1 = rotr32 e 6 `xor` rotr32 e 11 `xor` rotr32 e 25
    ch = (e .&. f) `xor` (complement e .&. g)
    bigS0 = rotr32 a 2 `xor` rotr32 a 13 `xor` rotr32 a 22
    maj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
    t1 = h + bigS1 + ch + k + w
    t2 = bigS0 + maj

sha256K :: [Word32]
sha256K =
  [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5
  , 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174
  , 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
  , 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967
  , 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85
  , 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070
  , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3
  , 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
  ]

rotr32 :: Word32 -> Int -> Word32
rotr32 w n = shiftR w n .|. shiftL w (32 - n)

rotl32 :: Word32 -> Int -> Word32
rotl32 w n = shiftL w n .|. shiftR w (32 - n)

chacha20Crypt :: ByteString -> ByteString -> ByteString -> ByteString
chacha20Crypt key nonce = chacha20CryptFrom key nonce 0

chacha20CryptFrom :: ByteString -> ByteString -> Word32 -> ByteString -> ByteString
chacha20CryptFrom key nonce initialCounter = go initialCounter
  where
    base = chacha20Init key nonce
    go counter bs
      | BS.null bs = BS.empty
      | otherwise =
          let chunk = BS.take 64 bs
              rest = BS.drop 64 bs
              keystream = leWordListToBytes (chacha20Block (chacha20SetCounter base counter))
          in BS.concat [xorBytes chunk keystream, go (counter + 1) rest]

xorBytes :: ByteString -> ByteString -> ByteString
xorBytes x y = BS.pack (zipWith xor (BS.unpack x) (BS.unpack y))

chacha20Init :: ByteString -> ByteString -> [Word32]
chacha20Init key nonce =
  [0x61707865, 0x3320646e, 0x79622d32, 0x6b206574]
  ++ leWordList (BS.take 32 key)
  ++ [0]
  ++ leWordList (BS.take 12 nonce)

chacha20SetCounter :: [Word32] -> Word32 -> [Word32]
chacha20SetCounter words counter = replaceAt 12 counter words

chacha20Block :: [Word32] -> [Word32]
chacha20Block input = zipWith (+) input (chacha20Rounds 10 input)

chacha20Rounds :: Int -> [Word32] -> [Word32]
chacha20Rounds 0 state = state
chacha20Rounds n state = chacha20Rounds (n - 1) (chacha20DoubleRound state)

chacha20DoubleRound :: [Word32] -> [Word32]
chacha20DoubleRound state =
  foldl' qrStep state1 diagonals
  where
    columns = [(0, 4, 8, 12), (1, 5, 9, 13), (2, 6, 10, 14), (3, 7, 11, 15)]
    diagonals = [(0, 5, 10, 15), (1, 6, 11, 12), (2, 7, 8, 13), (3, 4, 9, 14)]
    qrStep s (i, j, k, l) = chacha20Quarter i j k l s
    state1 = foldl' qrStep state columns

chacha20Quarter :: Int -> Int -> Int -> Int -> [Word32] -> [Word32]
chacha20Quarter ia ib ic id state0 =
  replaceAt ia a2 (replaceAt ib b2 (replaceAt ic c2 (replaceAt id d2 state0)))
  where
    a0 = indexAt ia state0
    b0 = indexAt ib state0
    c0 = indexAt ic state0
    d0 = indexAt id state0
    a1 = a0 + b0
    d1 = rotl32 (d0 `xor` a1) 16
    c1 = c0 + d1
    b1 = rotl32 (b0 `xor` c1) 12
    a2 = a1 + b1
    d2 = rotl32 (d1 `xor` a2) 8
    c2 = c1 + d2
    b2 = rotl32 (b1 `xor` c2) 7

leWordList :: ByteString -> [Word32]
leWordList bs = go (BS.unpack bs)
  where
    go (a : b : c : d : rest) =
      (fromIntegral a + shiftL (fromIntegral b) 8 + shiftL (fromIntegral c) 16 + shiftL (fromIntegral d) 24) : go rest
    go _ = []

leWordListToBytes :: [Word32] -> ByteString
leWordListToBytes ws = BS.pack (concatMap wordBytes ws)
  where
    wordBytes w = [fromIntegral (shiftR w s) | s <- [0, 8, 16, 24]]

replaceAt :: Int -> Word32 -> [Word32] -> [Word32]
replaceAt _ _ [] = []
replaceAt 0 value (_ : xs) = value : xs
replaceAt n value (x : xs) = x : replaceAt (n - 1) value xs

indexAt :: Int -> [Word32] -> Word32
indexAt _ [] = 0
indexAt 0 (x : _) = x
indexAt n (_ : xs) = indexAt (n - 1) xs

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