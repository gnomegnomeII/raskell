module Assembler.Assembler where

import VM.VM (Instr (..))
import Data.Binary.Get
import Data.Binary.Put
import Data.Bits (shiftR, (.&.))
import Data.Char (isDigit, isSpace)
import Data.Int (Int64)
import qualified Data.Map as Map
import Data.Word (Word8, Word32, Word64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import Numeric (showHex, readHex)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL

data AsmLine = AsmLine
  { alMnemonic :: String
  , alOperands :: [String]
  } deriving (Show, Eq)

assemble :: String -> Either String [Instr]
assemble src =
  let ls = numberLines (filter interesting (lines src))
      symTab = collectLabels ls
  in resolveLabels . concat <$> mapM (assembleLine symTab) ls
  where
    interesting line =
      let t = trim line
      in not (null t) && head t /= '#' && head t /= ';'
    numberLines ls = zip [1 ..] ls
    assembleLine symTab (n, line) =
      case tokenize (stripComment line) of
        [] -> Right []
        (mnem : ops) ->
          case mnemonicToInstr mnem (map (substOperand symTab) ops) of
            Just i -> Right [i]
            Nothing -> Left ("line " ++ show n ++ ": unknown instruction `" ++ mnem ++ "' with operands " ++ show ops)
    stripComment line =
      case break (== '#') line of
        (before, _) -> before

collectLabels :: [(Int, String)] -> Map.Map String Int
collectLabels ls = Map.fromList (zip names [1000000 ..])
  where
    names = unique
      [ name
      | (_, line) <- ls
      , (mnem : rest) <- [tokenize (dropComment line)]
      , mnem `elem` ["label", "jump", "jump_if_false", "jump_if_true"]
      , (name : _) <- [rest]
      , not (all isDigit name)
      ]
    unique [] = []
    unique (x : xs) = x : unique (filter (/= x) xs)

dropComment :: String -> String
dropComment line =
  case break (== '#') line of
    (before, _) -> before

substOperand :: Map.Map String Int -> String -> String
substOperand symTab tok =
  case Map.lookup tok symTab of
    Just n -> show n
    Nothing -> tok

resolveLabels :: [Instr] -> [Instr]
resolveLabels instrs = map resolve instrs
  where
    labels = Map.fromList
      [ (n, pc)
      | (pc, ILabel n) <- zip [0 ..] instrs
      ]
    resolve (IJump n) = IJump (Map.findWithDefault n n labels)
    resolve (IJumpIfFalse n) = IJumpIfFalse (Map.findWithDefault n n labels)
    resolve (IJumpIfTrue n) = IJumpIfTrue (Map.findWithDefault n n labels)
    resolve other = other

tokenize :: String -> [String]
tokenize [] = []
tokenize (c : cs)
  | isSpace c = tokenize cs
  | c == '"' =
      let (body, rest) = takeQuoted cs
      in ('"' : body) : tokenize rest
  | otherwise =
      let (word, rest) = span (\ x -> not (isSpace x) && x /= '"') (c : cs)
      in word : tokenize rest

takeQuoted :: String -> (String, String)
takeQuoted = go []
  where
    go acc [] = (reverse acc, [])
    go acc ('\\' : c : rest) = go (c : '\\' : acc) rest
    go acc ('"' : rest) = (reverse ('"' : acc), rest)
    go acc (c : rest) = go (c : acc) rest

mnemonicToInstr :: String -> [String] -> Maybe Instr
mnemonicToInstr mnem ops =
  case (mnem, ops) of
    ("nop", []) -> Nothing
    ("push_int", [n]) -> IPushInt <$> readInt n
    ("push_float", [d]) -> IPushFloat <$> readDouble d
    ("push_str", [s]) -> Just (IPushStr (unquote s))
    ("push_sym", [s]) -> Just (IPushSym (unquote s))
    ("push_bool", [b]) -> IPushBool <$> readBool b
    ("push_nil", []) -> Just IPushNil
    ("push_func", [n]) -> IPushFunc <$> readInt32 n
    ("push_builtin", [n]) -> IPushBuiltin <$> readInt32 n
    ("push_closure", [n, k]) -> IPushClosure <$> readInt32 n <*> readInt32 k
    ("load_local", [n]) -> ILoadLocal <$> readInt32 n
    ("load_local_ref", [n]) -> ILoadLocalRef <$> readInt32 n
    ("load_capture", [n]) -> ILoadCapture <$> readInt32 n
    ("load_capture_ref", [n]) -> ILoadCaptureRef <$> readInt32 n
    ("load_global", [n]) -> ILoadGlobal <$> readInt32 n
    ("store_local", [n]) -> IStoreLocal <$> readInt32 n
    ("store_capture", [n]) -> IStoreCapture <$> readInt32 n
    ("store_global", [n]) -> IStoreGlobal <$> readInt32 n
    ("call", [n]) -> ICall <$> readInt32 n
    ("tail_call", [n]) -> ITailCall <$> readInt32 n
    ("return", []) -> Just IReturn
    ("pop", []) -> Just IPop
    ("dup", []) -> Just IDup
    ("swap", []) -> Just ISwap
    ("jump", [n]) -> IJump <$> readInt32 n
    ("jump_if_false", [n]) -> IJumpIfFalse <$> readInt32 n
    ("jump_if_true", [n]) -> IJumpIfTrue <$> readInt32 n
    ("label", [n]) -> ILabel <$> readInt32 n
    ("add", []) -> Just IAdd
    ("sub", []) -> Just ISub
    ("mul", []) -> Just IMul
    ("div", []) -> Just IDiv
    ("mod", []) -> Just IMod
    ("pow", []) -> Just IPow
    ("concat", []) -> Just IConcat
    ("cons", []) -> Just ICons
    ("neg", []) -> Just INeg
    ("not", []) -> Just INot
    ("eq", []) -> Just IEq
    ("ne", []) -> Just INe
    ("lt", []) -> Just ILt
    ("gt", []) -> Just IGt
    ("le", []) -> Just ILe
    ("ge", []) -> Just IGe
    ("make_list", [n]) -> IMakeList <$> readInt32 n
    ("make_dict", [n]) -> IMakeDict <$> readInt32 n
    ("index", []) -> Just IIndex
    ("store_index", []) -> Just IStoreIndex
    ("head", []) -> Just IHead
    ("tail", []) -> Just ITail
    ("length", []) -> Just ILength
    ("reverse_list", []) -> Just IReverseList
    ("to_s", []) -> Just IToS
    ("write", [n]) -> IWrite <$> readInt32 n
    ("write0", [n]) -> IWrite0 <$> readInt32 n
    ("method", [name, n]) -> IMethod (unquote name) <$> readInt32 n
    ("range", [b]) -> IRange <$> readBool b
    ("box_local", [n]) -> IBoxLocal <$> readInt32 n
    ("make_cell_local", [n]) -> IMakeCellLocal <$> readInt32 n
    ("prepend_local", [n]) -> IPrependLocal <$> readInt32 n
    ("list_len_eq", [n]) -> IListLenEq <$> readInt32 n
    ("list_len_at_least", [n]) -> IListLenAtLeast <$> readInt32 n
    ("slice_from", [n]) -> ISliceFrom <$> readInt32 n
    ("is_nonempty", []) -> Just IIsNonEmpty
    ("fail", [msg]) -> Just (IFail (unquote msg))
    ("deref", []) -> Just IDeref
    _ -> Nothing

disassemble :: [Instr] -> String
disassemble instrs = unlines (map renderInstr instrs)

renderInstr :: Instr -> String
renderInstr i =
  case i of
    IPushInt n -> "push_int " ++ show n
    IPushFloat d -> "push_float " ++ show d
    IPushStr s -> "push_str " ++ show s
    IPushSym s -> "push_sym " ++ show s
    IPushBool b -> "push_bool " ++ show b
    IPushNil -> "push_nil"
    IPushFunc n -> "push_func " ++ show n
    IPushBuiltin n -> "push_builtin " ++ show n
    IPushClosure n k -> "push_closure " ++ show n ++ " " ++ show k
    ILoadLocal n -> "load_local " ++ show n
    ILoadLocalRef n -> "load_local_ref " ++ show n
    ILoadCapture n -> "load_capture " ++ show n
    ILoadCaptureRef n -> "load_capture_ref " ++ show n
    ILoadGlobal n -> "load_global " ++ show n
    IStoreLocal n -> "store_local " ++ show n
    IStoreCapture n -> "store_capture " ++ show n
    IStoreGlobal n -> "store_global " ++ show n
    ICall n -> "call " ++ show n
    ITailCall n -> "tail_call " ++ show n
    IReturn -> "return"
    IPop -> "pop"
    IDup -> "dup"
    ISwap -> "swap"
    IJump n -> "jump " ++ show n
    IJumpIfFalse n -> "jump_if_false " ++ show n
    IJumpIfTrue n -> "jump_if_true " ++ show n
    ILabel n -> "label " ++ show n
    IAdd -> "add"
    ISub -> "sub"
    IMul -> "mul"
    IDiv -> "div"
    IMod -> "mod"
    IPow -> "pow"
    IConcat -> "concat"
    ICons -> "cons"
    INeg -> "neg"
    INot -> "not"
    IEq -> "eq"
    INe -> "ne"
    ILt -> "lt"
    IGt -> "gt"
    ILe -> "le"
    IGe -> "ge"
    IMakeList n -> "make_list " ++ show n
    IMakeDict n -> "make_dict " ++ show n
    IIndex -> "index"
    IStoreIndex -> "store_index"
    IHead -> "head"
    ITail -> "tail"
    ILength -> "length"
    IReverseList -> "reverse_list"
    IToS -> "to_s"
    IWrite n -> "write " ++ show n
    IWrite0 n -> "write0 " ++ show n
    IMethod name n -> "method " ++ show name ++ " " ++ show n
    IRange b -> "range " ++ show b
    IBoxLocal n -> "box_local " ++ show n
    IMakeCellLocal n -> "make_cell_local " ++ show n
    IPrependLocal n -> "prepend_local " ++ show n
    IListLenEq n -> "list_len_eq " ++ show n
    IListLenAtLeast n -> "list_len_at_least " ++ show n
    ISliceFrom n -> "slice_from " ++ show n
    IIsNonEmpty -> "is_nonempty"
    IFail msg -> "fail " ++ show msg
    IDeref -> "deref"

encodeInstrs :: [Instr] -> ByteString
encodeInstrs instrs = BL.toStrict (runPut (mapM_ putInstr instrs))

decodeInstrs :: ByteString -> Either String [Instr]
decodeInstrs bytes =
  case runGetOrFail getInstrs (BL.fromStrict bytes) of
    Left (_, offset, err) -> Left ("decode error at offset " ++ show offset ++ ": " ++ err)
    Right (_, _, instrs) -> Right instrs
  where
    getInstrs = do
      empty <- isEmpty
      if empty
        then return []
        else do
          i <- getInstr
          rest <- getInstrs
          return (i : rest)

encodeHex :: [Instr] -> String
encodeHex instrs = concatMap hexByte (BS.unpack (encodeInstrs instrs))
  where
    hexByte b =
      let h = showHex b ""
      in if length h == 1 then '0' : h else h

decodeHex :: String -> Either String [Instr]
decodeHex hexStr = do
  bytes <- pairs hexStr
  decodeInstrs (BS.pack bytes)
  where
    pairs [] = Right []
    pairs (a : b : rest) =
      case (readHex [a], readHex [b]) of
        ([(x, _)], [(y, _)]) -> do
          more <- pairs rest
          return (fromIntegral ((x :: Int) * 16 + y) : more)
        _ -> Left "bad hex"
    pairs _ = Left "odd number of hex digits"

putStr32 :: String -> Put
putStr32 s = do
  putWord32le (fromIntegral (length bytes))
  mapM_ putWord8 bytes
  where
    bytes = map (fromIntegral . fromEnum) s

getStr32 :: Get String
getStr32 = do
  n <- getWord32le
  bytes <- getByteString (fromIntegral n)
  return (map (toEnum . fromIntegral) (BS.unpack bytes))

putInstr :: Instr -> Put
putInstr i =
  case i of
    IPushInt n -> tag 0 >> putI64 n
    IPushFloat d -> tag 1 >> putWord64le (castDoubleToWord64 d)
    IPushStr s -> tag 2 >> putStr32 s
    IPushSym s -> tag 3 >> putStr32 s
    IPushBool b -> tag 4 >> putWord8 (if b then 1 else 0)
    IPushNil -> tag 5
    IPushFunc n -> tag 6 >> putWord32le (fromIntegral n)
    IPushBuiltin n -> tag 7 >> putWord32le (fromIntegral n)
    IPushClosure n k -> tag 8 >> putWord32le (fromIntegral n) >> putWord32le (fromIntegral k)
    ILoadLocal n -> tag 9 >> putWord32le (fromIntegral n)
    ILoadLocalRef n -> tag 10 >> putWord32le (fromIntegral n)
    ILoadCapture n -> tag 11 >> putWord32le (fromIntegral n)
    ILoadCaptureRef n -> tag 12 >> putWord32le (fromIntegral n)
    ILoadGlobal n -> tag 13 >> putWord32le (fromIntegral n)
    IStoreLocal n -> tag 14 >> putWord32le (fromIntegral n)
    IStoreCapture n -> tag 15 >> putWord32le (fromIntegral n)
    IStoreGlobal n -> tag 16 >> putWord32le (fromIntegral n)
    ICall n -> tag 17 >> putWord32le (fromIntegral n)
    ITailCall n -> tag 18 >> putWord32le (fromIntegral n)
    IReturn -> tag 19
    IPop -> tag 20
    IDup -> tag 21
    ISwap -> tag 22
    IJump n -> tag 23 >> putWord32le (fromIntegral n)
    IJumpIfFalse n -> tag 24 >> putWord32le (fromIntegral n)
    IJumpIfTrue n -> tag 25 >> putWord32le (fromIntegral n)
    ILabel n -> tag 26 >> putWord32le (fromIntegral n)
    IAdd -> tag 27
    ISub -> tag 28
    IMul -> tag 29
    IDiv -> tag 30
    IMod -> tag 31
    IPow -> tag 32
    IConcat -> tag 33
    ICons -> tag 34
    INeg -> tag 35
    INot -> tag 36
    IEq -> tag 37
    INe -> tag 38
    ILt -> tag 39
    IGt -> tag 40
    ILe -> tag 41
    IGe -> tag 42
    IMakeList n -> tag 43 >> putWord32le (fromIntegral n)
    IMakeDict n -> tag 44 >> putWord32le (fromIntegral n)
    IIndex -> tag 45
    IStoreIndex -> tag 46
    IHead -> tag 47
    ITail -> tag 48
    ILength -> tag 49
    IReverseList -> tag 50
    IToS -> tag 51
    IWrite n -> tag 52 >> putWord32le (fromIntegral n)
    IWrite0 n -> tag 53 >> putWord32le (fromIntegral n)
    IMethod name n -> tag 54 >> putStr32 name >> putWord32le (fromIntegral n)
    IRange b -> tag 55 >> putWord8 (if b then 1 else 0)
    IBoxLocal n -> tag 56 >> putWord32le (fromIntegral n)
    IMakeCellLocal n -> tag 57 >> putWord32le (fromIntegral n)
    IPrependLocal n -> tag 58 >> putWord32le (fromIntegral n)
    IListLenEq n -> tag 59 >> putWord32le (fromIntegral n)
    IListLenAtLeast n -> tag 60 >> putWord32le (fromIntegral n)
    ISliceFrom n -> tag 61 >> putWord32le (fromIntegral n)
    IIsNonEmpty -> tag 62
    IFail msg -> tag 63 >> putStr32 msg
    IDeref -> tag 64
  where
    tag n = putWord8 n

putI64 :: Int64 -> Put
putI64 n = putWord64le (fromIntegral n)

getI64 :: Get Int64
getI64 = fromIntegral <$> getWord64le

getU32 :: Get Int
getU32 = fromIntegral <$> getWord32le

getInstr :: Get Instr
getInstr = do
  t <- getWord8
  case t of
    0 -> IPushInt <$> getI64
    1 -> IPushFloat . castWord64ToDouble <$> getWord64le
    2 -> IPushStr <$> getStr32
    3 -> IPushSym <$> getStr32
    4 -> do b <- getWord8; return (IPushBool (b /= 0))
    5 -> return IPushNil
    6 -> IPushFunc <$> getU32
    7 -> IPushBuiltin <$> getU32
    8 -> IPushClosure <$> getU32 <*> getU32
    9 -> ILoadLocal <$> getU32
    10 -> ILoadLocalRef <$> getU32
    11 -> ILoadCapture <$> getU32
    12 -> ILoadCaptureRef <$> getU32
    13 -> ILoadGlobal <$> getU32
    14 -> IStoreLocal <$> getU32
    15 -> IStoreCapture <$> getU32
    16 -> IStoreGlobal <$> getU32
    17 -> ICall <$> getU32
    18 -> ITailCall <$> getU32
    19 -> return IReturn
    20 -> return IPop
    21 -> return IDup
    22 -> return ISwap
    23 -> IJump <$> getU32
    24 -> IJumpIfFalse <$> getU32
    25 -> IJumpIfTrue <$> getU32
    26 -> ILabel <$> getU32
    27 -> return IAdd
    28 -> return ISub
    29 -> return IMul
    30 -> return IDiv
    31 -> return IMod
    32 -> return IPow
    33 -> return IConcat
    34 -> return ICons
    35 -> return INeg
    36 -> return INot
    37 -> return IEq
    38 -> return INe
    39 -> return ILt
    40 -> return IGt
    41 -> return ILe
    42 -> return IGe
    43 -> IMakeList <$> getU32
    44 -> IMakeDict <$> getU32
    45 -> return IIndex
    46 -> return IStoreIndex
    47 -> return IHead
    48 -> return ITail
    49 -> return ILength
    50 -> return IReverseList
    51 -> return IToS
    52 -> IWrite <$> getU32
    53 -> IWrite0 <$> getU32
    54 -> IMethod <$> getStr32 <*> getU32
    55 -> do b <- getWord8; return (IRange (b /= 0))
    56 -> IBoxLocal <$> getU32
    57 -> IMakeCellLocal <$> getU32
    58 -> IPrependLocal <$> getU32
    59 -> IListLenEq <$> getU32
    60 -> IListLenAtLeast <$> getU32
    61 -> ISliceFrom <$> getU32
    62 -> return IIsNonEmpty
    63 -> IFail <$> getStr32
    64 -> return IDeref
    _ -> fail ("unknown instruction tag: " ++ show t)

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

unquote :: String -> String
unquote s =
  case s of
    ('"' : rest) -> case reverse rest of
      ('"' : inner) -> reverse inner
      _ -> s
    _ -> s

readBool :: String -> Maybe Bool
readBool "true" = Just True
readBool "false" = Just False
readBool "True" = Just True
readBool "False" = Just False
readBool _ = Nothing

readInt :: String -> Maybe Int64
readInt s = case reads s of
  ((n, _) : _) -> Just n
  [] -> Nothing

readInt32 :: String -> Maybe Int
readInt32 s = case reads s of
  ((n, _) : _) -> Just n
  [] -> Nothing

readDouble :: String -> Maybe Double
readDouble s = case reads s of
  ((d, _) : _) -> Just d
  [] -> Nothing