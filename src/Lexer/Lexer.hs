module Lexer.Lexer where

import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace, ord, isUpper)
import Data.Int (Int64)
import Data.Map (Map)
import qualified Data.Map as Map

data StrPart = SLit String | SInterp String deriving (Eq, Show)

data TokKind
  = TInt Int64
  | TFloat Double
  | TStr [StrPart]
  | TIdent String
  | TGlobal String
  | TOp String
  | TSym String
  | TPunct Char
  | TDot Bool
  | TNewline
  | TEOF
  | TUpper String
  | TEffect String
  | TLet
  | TIn
  | TWhere
  | TIf
  | TThen
  | TElse
  | TCase
  | TOf
  | TDef
  | TEnd
  | TDo
  | TWhile
  | TFor
  | TUnless
  | TBegin
  | TReturn
  | TWhen
  | TRescue
  | TEnsure
  | TElsif
  | TAnd
  | TOr
  | TNot
  | TTypeKw
  | TEffectKw
  | TForeign
  | TVar
  | TMut
  | TRef
  | TDeref
  | TRaw
  | TTry
  | TCatch
  | TThrow
  | TWith
  | TStructural
  | TAs
  deriving (Eq, Show)

data Tok = Tok
  { tKind :: TokKind
  , tLine :: Int
  , tCol :: Int
  , tSpace :: Bool
  , tSemi :: Bool
  } deriving (Show)

isIdentStart :: Char -> Bool
isIdentStart c = c == '_' || isAlpha c

isIdentChar :: Char -> Bool
isIdentChar c = c == '_' || isAlphaNum c

keywords :: Map String TokKind
keywords = Map.fromList
  [ ("let", TLet)
  , ("in", TIn)
  , ("where", TWhere)
  , ("if", TIf)
  , ("then", TThen)
  , ("else", TElse)
  , ("case", TCase)
  , ("of", TOf)
  , ("def", TDef)
  , ("end", TEnd)
  , ("do", TDo)
  , ("while", TWhile)
  , ("for", TFor)
  , ("unless", TUnless)
  , ("begin", TBegin)
  , ("return", TReturn)
  , ("when", TWhen)
  , ("rescue", TRescue)
  , ("ensure", TEnsure)
  , ("elsif", TElsif)
  , ("and", TAnd)
  , ("or", TOr)
  , ("not", TNot)
  , ("type", TTypeKw)
  , ("effect", TEffectKw)
  , ("foreign", TForeign)
  , ("var", TVar)
  , ("mut", TMut)
  , ("ref", TRef)
  , ("deref", TDeref)
  , ("raw", TRaw)
  , ("try", TTry)
  , ("catch", TCatch)
  , ("throw", TThrow)
  , ("with", TWith)
  , ("structural", TStructural)
  , ("as", TAs)
  ]

multiOps :: [String]
multiOps =
  [ "...", "..", "->", "<-", "++", "==", "/=", "!=", "<=", ">="
  , "&&", "||", "|>", "|", "=>", "+=", "-=", "*=", "%=", "**", "<<", ">>", "::", ":=", "?:"
  , "->>", "|>>", "|>"
  ]

lexAll :: String -> Either String [Tok]
lexAll src = go 1 1 False True src >>= \ts -> Right (ts ++ [Tok TEOF (countLines src) 1 True False])
  where
    countLines s = 1 + length (filter (== '\n') s)

go :: Int -> Int -> Bool -> Bool -> String -> Either String [Tok]
go _ _ _ _ [] = Right []
go line col sp atStart (c : cs)
  | c == '\r' = go line col sp atStart cs
  | c == ' ' || c == '\t' = go line (col + 1) True atStart cs
  | c == '\n' = (Tok TNewline line col sp False :) <$> go (line + 1) 1 True True cs
  | c == ';' = (Tok TNewline line col sp True :) <$> go line (col + 1) True False cs
  | atStart && startsWith cs "=begin" = skipBlockComment line col sp cs
  | startsWith (c : cs) "--" && thirdNotOp cs = go line col sp atStart (dropUntilNewline cs)
  | c == '#' = go line col sp atStart (dropUntilNewline cs)
  | otherwise = lexToken line col sp (c : cs) >>= \(tk, rest, dcol, dline) ->
      (Tok tk line col sp False :) <$> go (line + dline) (col + dcol) False False rest
  where
    thirdNotOp s =
      case s of
        [] -> True
        (x : _) -> x `notElem` "+=<>" || x == ' ' || x == '\t'

startsWith :: String -> String -> Bool
startsWith [] [] = True
startsWith _ [] = True
startsWith [] _ = False
startsWith (a : as) (b : bs) = a == b && startsWith as bs

dropUntilNewline :: String -> String
dropUntilNewline [] = []
dropUntilNewline s@('\n' : _) = s
dropUntilNewline (_ : cs) = dropUntilNewline cs

skipBlockComment :: Int -> Int -> Bool -> String -> Either String [Tok]
skipBlockComment line col sp s =
  case findBlockEnd s of
    Nothing -> Left ("line " ++ show line ++ ": unterminated =begin block")
    Just rest -> go line (col + 6 + length (takeWhile (/= '\n') rest)) sp False rest
  where
    findBlockEnd [] = Nothing
    findBlockEnd s'@('\n' : '=' : 'e' : 'n' : 'd' : rest) = Just rest
    findBlockEnd (_ : cs) = findBlockEnd cs

type LexOne = Either String (TokKind, String, Int, Int)

lexToken :: Int -> Int -> Bool -> String -> LexOne
lexToken line _ sp s =
  case s of
    [] -> Left ("line " ++ show line ++ ": unexpected end of input")
    (c : cs)
      | isDigit c -> lexNumber line s
      | c == '.' && startsDigit cs -> lexDotNumber line s
      | c == '"' -> lexDoubleStr line 0 [] cs
      | c == '\'' -> lexSingleStr line [] cs
      | c == '$' && startsIdent cs -> lexGlobal line s
      | c == '@' && startsIdent cs ->
          let (name, rest) = spanIdent cs
          in Right (TGlobal ("@" ++ name), rest, 1 + length name, 0)
      | c == ':' && sp && startsIdent cs && not (startsWith cs ":") ->
          let (name, rest) = spanIdent cs
          in Right (TSym name, rest, 1 + length name, 0)
      | c == '.' && startsIdent cs ->
          let tight = not sp && not (startsSpace cs)
          in Right (TDot tight, cs, 1, 0)
      | isIdentStart c ->
          let (name, rest) = spanIdent s
          in if isUpper (head name)
               then Right (TUpper name, rest, length name, 0)
               else Right (TIdent name, rest, length name, 0)
      | c == '`' -> lexBacktick line cs
      | c == '\\' -> Right (TOp "\\", cs, 1, 0)
      | c `elem` "()[]{},:" ->
          if c == ':' && startsWith cs ":"
            then Right (TOp "::", drop 1 cs, 2, 0)
            else if c == ':' && startsWith cs "="
              then Right (TOp ":=", drop 1 cs, 2, 0)
              else Right (TPunct c, cs, 1, 0)
      | otherwise ->
          case matchMulti s of
            Just op -> Right (TOp op, drop (length op) s, length op, 0)
            Nothing
              | c `elem` "+-*/%=<>!&|^~" -> Right (TOp [c], cs, 1, 0)
              | c == '.' -> Right (TOp ".", cs, 1, 0)
              | otherwise -> Left ("line " ++ show line ++ ": unexpected character " ++ show c)
  where
    startsDigit (x : _) = isDigit x
    startsDigit [] = False
    startsIdent (x : _) = isIdentStart x
    startsIdent [] = False
    startsSpace (x : _) = x == ' ' || x == '\t'
    startsSpace [] = False

matchMulti :: String -> Maybe String
matchMulti s = goOps multiOps
  where
    goOps [] = Nothing
    goOps (op : ops)
      | startsWith s op = Just op
      | otherwise = goOps ops

spanIdent :: String -> (String, String)
spanIdent s =
  let (name, rest) = span isIdentChar s
  in case rest of
       (x : r) | x == '?' || x == '!' -> (name ++ [x], r)
       _ -> (name, rest)

lexGlobal :: Int -> String -> LexOne
lexGlobal line ('$' : cs) =
  let (name, rest) = spanIdent cs
  in Right (TGlobal ("$" ++ name), rest, 1 + length name, 0)
lexGlobal line _ = Left ("line " ++ show line ++ ": bad global")

lexBacktick :: Int -> String -> LexOne
lexBacktick line s =
  case break (== '`') s of
    (name, '`' : rest) -> Right (TOp ("`" ++ name ++ "`"), rest, length name + 2, 0)
    _ -> Left ("line " ++ show line ++ ": unterminated backtick operator")

lexNumber :: Int -> String -> LexOne
lexNumber line s
  | startsWith s "0x" || startsWith s "0X" =
      let (ds, rest) = span isHex (drop 2 s)
      in if null ds
           then Left ("line " ++ show line ++ ": bad hex number")
           else Right (TInt (readHex ds), rest, 2 + length ds, 0)
  | startsWith s "0b" || startsWith s "0B" =
      let (ds, rest) = span (\c -> c == '0' || c == '1' || c == '_') (drop 2 s)
      in Right (TInt (readBin (filter (/= '_') ds)), rest, 2 + length ds, 0)
  | startsWith s "0o" || startsWith s "0O" =
      let (ds, rest) = span (\c -> (c >= '0' && c <= '7') || c == '_') (drop 2 s)
      in Right (TInt (readOct (filter (/= '_') ds)), rest, 2 + length ds, 0)
  | otherwise =
      let (intDs, rest1) = span (\c -> isDigit c || c == '_') s
          cleanInt = filter (/= '_') intDs
          (isFloat, fracDs, rest2) =
            case rest1 of
              ('.' : r@(y : _))
                | isDigit y && not (startsWith rest1 "..") ->
                    let (fd, r2) = span (\c -> isDigit c || c == '_') r
                    in (True, fd, r2)
              _ -> (False, "", rest1)
          (hasExp, expDs, rest3) =
            case rest2 of
              (e : r) | e == 'e' || e == 'E' ->
                  let (sgn, r1) = case r of
                                    ('+' : rr) -> ("+", rr)
                                    ('-' : rr) -> ("-", rr)
                                    rr -> ("", rr)
                      (ed, r2) = span isDigit r1
                  in if null ed then (False, "", rest2) else (True, sgn ++ ed, r2)
              _ -> (False, "", rest2)
      in if isFloat || hasExp
           then
             let txt = cleanInt ++ "." ++ (if null (filter (/= '_') fracDs) then "0" else filter (/= '_') fracDs) ++ (if hasExp then "e" ++ expDs else "")
                 consumed = length s - length rest3
             in Right (TFloat (read txt), rest3, consumed, 0)
           else Right (TInt (read cleanInt), rest3, length s - length rest3, 0)
  where
    isHex c = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
    readHex = foldl (\acc c -> acc * 16 + val c) 0
    val c
      | isDigit c = fromIntegral (ord c - ord '0')
      | c >= 'a' && c <= 'f' = fromIntegral (ord c - ord 'a' + 10)
      | otherwise = fromIntegral (ord c - ord 'A' + 10)

readBin :: String -> Int64
readBin = foldl (\acc c -> acc * 2 + fromIntegral (ord c - ord '0')) 0

readOct :: String -> Int64
readOct = foldl (\acc c -> acc * 8 + fromIntegral (ord c - ord '0')) 0

lexDotNumber :: Int -> String -> LexOne
lexDotNumber line s =
  case lexNumber line ('0' : s) of
    Right (TFloat v, rest, n, dl) -> Right (TFloat v, rest, n - 1, dl)
    Right (TInt v, rest, n, dl) -> Right (TFloat (fromIntegral v), rest, n - 1, dl)
    Left e -> Left e

lexDoubleStr :: Int -> Int -> String -> String -> LexOne
lexDoubleStr line _ _ [] = Left ("line " ++ show line ++ ": unterminated string")
lexDoubleStr line col accRev s =
  case s of
    ('"' : cs) ->
      let lit = reverse accRev
          part = if null lit then [] else [SLit lit]
          consumed = length (reverse accRev) + 2
      in Right (TStr part, cs, consumed, countNl accRev)
    ('\\' : c : cs) ->
      let c' = case c of
                 'n' -> '\n'
                 't' -> '\t'
                 'r' -> '\r'
                 '0' -> '\0'
                 x -> x
      in lexDoubleStrPartsFinish line (c' : accRev) cs
    ('#' : '{' : cs) ->
      case scanInterp cs of
        Left e -> Left ("line " ++ show line ++ ": " ++ e)
        Right (inner, rest) ->
          case lexDoubleStrInner line rest of
            Left e -> Left e
            Right (partsRest, rest2, used, dline) ->
              let lit = reverse accRev
                  pre = if null lit then [] else [SLit lit]
              in Right (TStr (pre ++ [SInterp inner] ++ partsRest), rest2, used + length inner + 2 + length lit, dline + countNl lit)
    ('\n' : cs) -> lexDoubleStrPartsFinish line ('\n' : accRev) cs
    (c : cs) -> lexDoubleStrPartsFinish line (c : accRev) cs
  where
    countNl = length . filter (== '\n')

lexDoubleStrPartsFinish :: Int -> String -> String -> LexOne
lexDoubleStrPartsFinish line accRev s =
  case lexDoubleStr line 0 accRev s of
    Right (TStr parts, rest, n, dl) -> Right (TStr parts, rest, n, dl)
    other -> other

lexDoubleStrInner :: Int -> String -> Either String ([StrPart], String, Int, Int)
lexDoubleStrInner line s = go [] s 0 0
  where
    go _ [] _ _ = Left ("line " ++ show line ++ ": unterminated string")
    go acc ('"' : cs) _ dl = Right (finishParts acc, cs, length (reverse acc) + 1, dl)
    go acc ('\\' : c : cs) n dl =
      let c' = case c of
                 'n' -> '\n'
                 't' -> '\t'
                 'r' -> '\r'
                 '0' -> '\0'
                 x -> x
      in go (c' : acc) cs (n + 2) dl
    go acc ('#' : '{' : cs) n dl =
      case scanInterp cs of
        Left e -> Left ("line " ++ show line ++ ": " ++ e)
        Right (inner, rest) ->
          case lexDoubleStrInner line rest of
            Left e -> Left e
            Right (partsRest, rest2, used, dl2) ->
              let lit = reverse acc
                  pre = if null lit then [] else [SLit lit]
              in Right (pre ++ [SInterp inner] ++ partsRest, rest2, n + length inner + 2 + length lit + used, dl + dl2 + length (filter (== '\n') lit))
    go acc ('\n' : cs) n dl = go ('\n' : acc) cs (n + 1) (dl + 1)
    go acc (c : cs) n dl = go (c : acc) cs (n + 1) dl
    finishParts acc =
      let lit = reverse acc
      in if null lit then [] else [SLit lit]

lexSingleStr :: Int -> String -> String -> LexOne
lexSingleStr line _ [] = Left ("line " ++ show line ++ ": unterminated string")
lexSingleStr line accRev s =
  case s of
    ('\'' : cs) ->
      let lit = reverse accRev
      in Right (TStr [SLit lit], cs, length lit + 2, length (filter (== '\n') lit))
    ('\\' : c : cs) ->
      let c' = if c == '\'' || c == '\\' then [c] else ['\\', c]
      in lexSingleStr line (reverse c' ++ accRev) cs
    ('\n' : cs) -> lexSingleStr line ('\n' : accRev) cs
    (c : cs) -> lexSingleStr line (c : accRev) cs

scanInterp :: String -> Either String (String, String)
scanInterp s = scanI 1 [] s
  where
    scanI _ _ [] = Left "unterminated interpolation"
    scanI depth acc ('{' : cs) = scanI (depth + 1) ('{' : acc) cs
    scanI depth acc ('}' : cs)
      | depth == 1 = Right (reverse acc, cs)
      | otherwise = scanI (depth - 1) ('}' : acc) cs
    scanI depth acc ('"' : cs) =
      case scanDQ cs of
        Left e -> Left e
        Right (raw, rest) -> scanI depth (reverse raw ++ "\"" ++ acc) rest
    scanI depth acc ('\'' : cs) =
      case scanSQ cs of
        Left e -> Left e
        Right (raw, rest) -> scanI depth (reverse raw ++ "'" ++ acc) rest
    scanI depth acc (c : cs) = scanI depth (c : acc) cs

scanDQ :: String -> Either String (String, String)
scanDQ s = go [] s
  where
    go _ [] = Left "unterminated string in interpolation"
    go acc ('"' : cs) = Right (reverse acc ++ "\"", cs)
    go acc ('\\' : c : cs) = go (c : '\\' : acc) cs
    go acc ('#' : '{' : cs) =
      case scanInterp cs of
        Left e -> Left e
        Right (inner, rest) ->
          case go [] rest of
            Left e -> Left e
            Right (tailRaw, rest2) -> Right (reverse acc ++ "#{" ++ inner ++ "}" ++ tailRaw, rest2)
    go acc (c : cs) = go (c : acc) cs

scanSQ :: String -> Either String (String, String)
scanSQ s = go [] s
  where
    go _ [] = Left "unterminated string in interpolation"
    go acc ('\'' : cs) = Right (reverse acc ++ "'", cs)
    go acc ('\\' : c : cs) = go (c : '\\' : acc) cs
    go acc (c : cs) = go (c : acc) cs
