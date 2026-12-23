module LSP.JSON where

import Data.Char (isDigit, isSpace, chr, ord, isHexDigit)
import Data.List (intercalate)

data JSON
  = JNull
  | JBool Bool
  | JNum Double
  | JStr String
  | JArr [JSON]
  | JObj [(String, JSON)]
  deriving (Show, Eq)

jLookup :: String -> JSON -> Maybe JSON
jLookup key (JObj fields) = lookup key fields
jLookup _ _ = Nothing

jLookupPath :: [String] -> JSON -> Maybe JSON
jLookupPath [] v = Just v
jLookupPath (k : ks) v = jLookup k v >>= jLookupPath ks

jStr :: JSON -> Maybe String
jStr (JStr s) = Just s
jStr _ = Nothing

jInt :: JSON -> Maybe Int
jInt (JNum d) = Just (round d)
jInt _ = Nothing

jArr :: JSON -> [JSON]
jArr (JArr xs) = xs
jArr _ = []

parseJSON :: String -> Either String JSON
parseJSON input = do
  (v, rest) <- parseValue (dropWhile isSpace input)
  let rest' = dropWhile isSpace rest
  if null rest' then Right v else Left ("trailing input: " ++ take 20 rest')

parseValue :: String -> Either String (JSON, String)
parseValue s =
  case s of
    [] -> Left "unexpected end of input"
    ('{' : rest) -> parseObject rest
    ('[' : rest) -> parseArray rest
    ('"' : rest) -> do
      (str, rest') <- parseString rest
      Right (JStr str, rest')
    ('t' : 'r' : 'u' : 'e' : rest) -> Right (JBool True, rest)
    ('f' : 'a' : 'l' : 's' : 'e' : rest) -> Right (JBool False, rest)
    ('n' : 'u' : 'l' : 'l' : rest) -> Right (JNull, rest)
    (c : _) | isDigit c || c == '-' -> parseNumber s
    _ -> Left ("unexpected character: " ++ take 1 s)

parseObject :: String -> Either String (JSON, String)
parseObject s = do
  let s1 = dropWhile isSpace s
  case s1 of
    ('}' : rest) -> Right (JObj [], rest)
    _ -> go [] s1
  where
    go acc input = do
      let input1 = dropWhile isSpace input
      case input1 of
        ('"' : rest) -> do
          (key, afterKey) <- parseString rest
          let afterKey' = dropWhile isSpace afterKey
          case afterKey' of
            (':' : afterColon) -> do
              (val, afterVal) <- parseValue (dropWhile isSpace afterColon)
              let afterVal' = dropWhile isSpace afterVal
              case afterVal' of
                (',' : more) -> go ((key, val) : acc) more
                ('}' : more) -> Right (JObj (reverse ((key, val) : acc)), more)
                _ -> Left "expected ',' or '}' in object"
            _ -> Left "expected ':' in object"
        _ -> Left "expected string key in object"

parseArray :: String -> Either String (JSON, String)
parseArray s = do
  let s1 = dropWhile isSpace s
  case s1 of
    (']' : rest) -> Right (JArr [], rest)
    _ -> go [] s1
  where
    go acc input = do
      (val, afterVal) <- parseValue input
      let afterVal' = dropWhile isSpace afterVal
      case afterVal' of
        (',' : more) -> go (val : acc) more
        (']' : more) -> Right (JArr (reverse (val : acc)), more)
        _ -> Left "expected ',' or ']' in array"

parseString :: String -> Either String (String, String)
parseString = go []
  where
    go acc [] = Left "unterminated string"
    go acc ('"' : rest) = Right (reverse acc, rest)
    go acc ('\\' : c : rest) =
      case c of
        'n' -> go ('\n' : acc) rest
        't' -> go ('\t' : acc) rest
        'r' -> go ('\r' : acc) rest
        'b' -> go ('\b' : acc) rest
        'f' -> go ('\f' : acc) rest
        '"' -> go ('"' : acc) rest
        '\\' -> go ('\\' : acc) rest
        '/' -> go ('/' : acc) rest
        'u' ->
          case rest of
            (a : b : c : d : rest') ->
              let code = foldl (\n h -> n * 16 + hexVal h) 0 [a, b, c, d]
              in go (chr code : acc) rest'
            _ -> Left "bad unicode escape"
        _ -> Left ("bad escape: \\" ++ [c])
    go acc (c : rest) = go (c : acc) rest
    hexVal h
      | isDigit h = ord h - ord '0'
      | h >= 'a' && h <= 'f' = ord h - ord 'a' + 10
      | otherwise = ord h - ord 'A' + 10

parseNumber :: String -> Either String (JSON, String)
parseNumber s =
  let (numStr, rest) = span (\ c -> isDigit c || c `elem` "-+.eE") s
  in case reads numStr of
       ((d, _) : _) -> Right (JNum d, rest)
       [] -> Left ("bad number: " ++ numStr)

renderJSON :: JSON -> String
renderJSON JNull = "null"
renderJSON (JBool True) = "true"
renderJSON (JBool False) = "false"
renderJSON (JNum d) = showNumber d
renderJSON (JStr s) = escapeString s
renderJSON (JArr xs) = "[" ++ intercalate "," (map renderJSON xs) ++ "]"
renderJSON (JObj fields) = "{" ++ intercalate "," [escapeString k ++ ":" ++ renderJSON v | (k, v) <- fields] ++ "}"

showNumber :: Double -> String
showNumber d
  | d == fromIntegral (round d :: Int) = show (round d :: Int)
  | otherwise = show d

escapeString :: String -> String
escapeString s = '"' : concatMap esc s ++ "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\t' = "\\t"
    esc '\r' = "\\r"
    esc c
      | ord c < 32 = "\\u" ++ pad (showHex (ord c))
      | otherwise = [c]
    pad h = replicate (4 - length h) '0' ++ h
    showHex 0 = "0"
    showHex n = go n ""
      where
        go 0 acc = acc
        go m acc = go (m `div` 16) (hexDigit (m `mod` 16) : acc)
    hexDigit n
      | n < 10 = chr (ord '0' + n)
      | otherwise = chr (ord 'a' + n - 10)