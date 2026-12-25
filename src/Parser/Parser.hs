module Parser.Parser where

import AST.AST
import Lexer.Lexer
import Data.Int (Int64)

newtype Parser a = Parser { runP :: [Tok] -> Either String (a, [Tok]) }

instance Functor Parser where
  fmap f (Parser p) = Parser (\ts -> case p ts of Right (a, rest) -> Right (f a, rest); Left e -> Left e)

instance Applicative Parser where
  pure a = Parser (\ts -> Right (a, ts))
  Parser pf <*> Parser pa = Parser (\ts -> case pf ts of Left e -> Left e; Right (f, rest) -> case pa rest of Left e -> Left e; Right (a, rest2) -> Right (f a, rest2))

instance Monad Parser where
  Parser p >>= f = Parser (\ts -> case p ts of Left e -> Left e; Right (a, rest) -> runP (f a) rest)

getToks :: Parser [Tok]
getToks = Parser (\ts -> Right (ts, ts))

setToks :: [Tok] -> Parser ()
setToks ts = Parser (\_ -> Right ((), ts))

peekTok :: Parser Tok
peekTok = Parser (\ts -> case ts of [] -> Left "unexpected end of input"; (t : _) -> Right (t, ts))

nextTok :: Parser Tok
nextTok = Parser (\ts -> case ts of [] -> Left "unexpected end of input"; (t : rest) -> Right (t, rest))

failP :: String -> Parser a
failP msg = Parser (\ts -> Left (case ts of [] -> msg; (t : _) -> "line " ++ show (tLine t) ++ ": " ++ msg))

altP :: Parser a -> Parser a -> Parser a
altP (Parser p) q = Parser (\ts -> case p ts of Right r -> Right r; Left _ -> runP q ts)


attempt :: Parser a -> Parser (Maybe a)
attempt p = Parser (\ts -> case runP p ts of Right (a, rest) -> Right (Just a, rest); Left _ -> Right (Nothing, ts))

isSepTok :: Tok -> Bool
isSepTok t = tKind t == TNewline

skipSeps :: Parser ()
skipSeps = do
  t <- peekTok
  if isSepTok t then nextTok >> skipSeps else return ()

atEOF :: Parser Bool
atEOF = do
  t <- peekTok
  return (tKind t == TEOF)

atPunct :: Char -> Parser Bool
atPunct c = do
  t <- peekTok
  return (tKind t == TPunct c)

eatPunct :: Char -> Parser Bool
eatPunct c = do
  ok <- atPunct c
  if ok then nextTok >> return True else return False

expectPunct :: Char -> Parser ()
expectPunct c = do
  ok <- eatPunct c
  if ok then return () else failP ("expected '" ++ [c] ++ "'")

atOp :: String -> Parser Bool
atOp op = do
  t <- peekTok
  return (tKind t == TOp op)

eatOp :: String -> Parser Bool
eatOp op = do
  ok <- atOp op
  if ok then nextTok >> return True else return False

expectOp :: String -> Parser ()
expectOp op = do
  ok <- eatOp op
  if ok then return () else failP ("expected '" ++ op ++ "'")

atIdent :: String -> Parser Bool
atIdent name = do
  t <- peekTok
  case tKind t of
    TIdent n -> return (n == name)
    _ -> return False

eatIdent :: String -> Parser Bool
eatIdent name = do
  ok <- atIdent name
  if ok then nextTok >> return True else return False

expectIdent :: String -> Parser ()
expectIdent name = do
  ok <- eatIdent name
  if ok then return () else failP ("expected '" ++ name ++ "'")

identName :: Tok -> Maybe String
identName t = case tKind t of
  TIdent n -> Just n
  _ -> Nothing

stopKeywords :: [String]
stopKeywords =
  [ "then", "else", "end", "in", "of", "let", "do", "when"
  , "rescue", "ensure", "elsif", "not"
  ]

allKeywords :: [String]
allKeywords =
  [ "let", "in", "where", "if", "then", "else", "case", "of", "def", "end"
  , "do", "while", "for", "unless", "begin", "return", "when", "rescue"
  , "ensure", "elsif", "and", "or", "not"
  ]

isStopIdent :: String -> Bool
isStopIdent n = n `elem` allKeywords

parseProgram :: String -> Either String Prog
parseProgram src =
  case lexAll src of
    Left e -> Left e
    Right toks ->
      case runP progParser toks of
        Left e -> Left e
        Right (p, _) -> Right p

progParser :: Parser Prog
progParser = do
  skipSeps
  loop []
  where
    loop acc = do
      eof <- atEOF
      if eof
        then return (reverse acc)
        else do
          top <- parseTopDecl
          skipSeps
          loop (top : acc)

parseTopDecl :: Parser Top
parseTopDecl = do
  isSig <- typeSigAhead
  if isSig
    then skipTypeSigLine >> parseTopDecl
    else parseTopInner

typeSigAhead :: Parser Bool
typeSigAhead = do
  toks <- getToks
  case toks of
    (t0 : t1 : _) ->
      return $ case (tKind t0, tKind t1) of
        (TIdent _, TOp "::") -> True
        (TUpper _, TOp "::") -> True
        _ -> False
    _ -> return False

skipTypeSigLine :: Parser ()
skipTypeSigLine = do
  t <- peekTok
  case tKind t of
    TNewline -> nextTok >> return ()
    TEOF -> return ()
    _ -> nextTok >> skipTypeSigLine

parseGuardClauses :: Int -> [Pattern] -> Parser [Clause]
parseGuardClauses baseCol pats = do
  saved <- getToks
  skipSeps
  isBar <- atOp "|"
  if not isBar
    then setToks saved >> return []
    else do
      nextTok
      skipNL
      g <- parseExpr
      eq <- eatOp "="
      if not eq
        then failP "expected '=' after guard"
        else do
          body <- parseBodyAndWhere (Just baseCol)
          rest <- parseGuardClauses baseCol pats
          return (Clause pats (Just g) body : rest)

parseTopInner :: Parser Top
parseTopInner = do
  isDef <- atIdent "def"
  isClass <- atIdent "class"
  if isDef
    then do
      b <- parseDefBind
      return (TBind b)
    else if isClass
      then do
        b <- parseClassDecl
        return (TBind b)
      else do
        saved <- getToks
        mf <- attempt parseTopFuncDef
        case mf of
          Just b -> return (TBind b)
          Nothing -> do
            setToks saved
            stmt <- parseStatement
            return (TStmt stmt)

parseTopFuncDef :: Parser Bind
parseTopFuncDef = do
  t <- peekTok
  case tKind t of
    TIdent name
      | not (isStopIdent name) && name /= "true" && name /= "false" && name /= "nil" && name /= "True" && name /= "False" -> do
          nextTok
          mop <- tryInfixNameDef name
          case mop of
            Just b -> return b
            Nothing -> do
              pats <- manyPatterns
              if null pats
                then failP "not a function definition"
                else do
                  saved2 <- getToks
                  skipSeps
                  isBar <- atOp "|"
                  if isBar
                    then do
                      gcs <- parseGuardClauses (tCol t) pats
                      return (Bind name Nothing [] gcs)
                    else do
                      setToks saved2
                      cl <- parseClauseRestAt (Just (tCol t)) pats
                      more <- parseGuardClauses (tCol t) (clPats cl)
                      return (Bind name Nothing [] (cl : more))
    _ -> failP "not a function definition"

tryInfixNameDef :: String -> Parser (Maybe Bind)
tryInfixNameDef name = do
  saved <- getToks
  t <- peekTok
  case tKind t of
    TOp op
      | op `elem` infixOps -> do
          nextTok
          t2 <- peekTok
          case identName t2 of
            Just name2
              | not (isStopIdent name2) -> do
                  nextTok
                  cl <- parseClauseRest [PVar name, PVar name2]
                  return (Just (Bind op Nothing [] [cl]))
            _ -> setToks saved >> return Nothing
    TPunct '(' -> do
      nextTok
      t2 <- peekTok
      case tKind t2 of
        TOp op -> do
          nextTok
          ok <- eatPunct ')'
          if not ok
            then setToks saved >> return Nothing
            else do
              pats <- manyPatterns
              cl <- parseClauseRest pats
              return (Just (Bind op Nothing [] [cl]))
        _ -> setToks saved >> return Nothing
    _ -> setToks saved >> return Nothing

infixOps :: [String]
infixOps = ["+", "-", "*", "/", "%", "++", "**", "==", "/=", "!=", "<", ">", "<=", ">=", ":", "&&", "||", "|", "<+>", "<->"]

manyPatterns :: Parser [Pattern]
manyPatterns = go []
  where
    go acc = do
      saved <- getToks
      mp <- attempt parsePatternOnLine
      case mp of
        Just p -> go (p : acc)
        Nothing -> setToks saved >> return (reverse acc)

canStartPatternTok :: Tok -> Bool
canStartPatternTok t =
  case tKind t of
    TInt _ -> True
    TFloat _ -> True
    TStr _ -> True
    TSym _ -> True
    TPunct '[' -> True
    TPunct '(' -> True
    TOp "-" -> True
    TIdent n -> not (isStopIdent n) && n /= "where"
    _ -> False

parsePatternOnLine :: Parser Pattern
parsePatternOnLine = do
  t <- peekTok
  if tSpace t && isSepTok t
    then failP "no pattern"
    else if isSepTok t
      then failP "no pattern"
      else if canStartPatternTok t
        then parsePattern
        else failP "no pattern"

parseClauseRest :: [Pattern] -> Parser Clause
parseClauseRest = parseClauseRestAt Nothing

parseClauseRestIn :: Bool -> [Pattern] -> Parser Clause
parseClauseRestIn noIn = parseClauseRestAtIn noIn Nothing

parseClauseRestAt :: Maybe Int -> [Pattern] -> Parser Clause
parseClauseRestAt = parseClauseRestAtIn False

parseClauseRestAtIn :: Bool -> Maybe Int -> [Pattern] -> Parser Clause
parseClauseRestAtIn noIn baseCol pats = do
  mg <- ifNotBar
  eq <- eatOp "="
  if not eq
    then failP "expected '=' in definition"
    else do
      skipNL
      body <- parseBodyAndWhereIn noIn baseCol
      return (Clause pats mg body)
  where
    ifNotBar = do
      isBar <- atOp "|"
      if isBar
        then do
          nextTok
          skipNL
          g <- parseExpr
          return (Just g)
        else return Nothing

parseBodyAndWhere :: Maybe Int -> Parser Expr
parseBodyAndWhere = parseBodyAndWhereIn False

parseBodyAndWhereIn :: Bool -> Maybe Int -> Parser Expr
parseBodyAndWhereIn _ Nothing = parseExprWithWhereIn True
parseBodyAndWhereIn noIn (Just col) = do
  stmts <- parseBodySeq col
  saved <- getToks
  skipSeps
  isW <- atIdent "where"
  if isW
    then do
      wt <- peekTok
      nextTok
      binds <- parseWhereBinds (tCol wt)
      return (ELet binds (seqExpr stmts))
    else setToks saved >> return (seqExpr stmts)

parseBodySeq :: Int -> Parser [Expr]
parseBodySeq col = do
  first <- parseStatement
  more <- continueAfter
  return (first : more)
  where
    continueAfter = do
      saved <- getToks
      first <- peekTok
      if tKind first == TNewline && tSemi first
        then setToks saved >> return []
        else do
          skipSeps
          t <- peekTok
          isWhere <- atIdent "where"
          if tKind t == TEOF || isWhere || tCol t <= col || isCloser t
            then setToks saved >> return []
            else do
              rest <- parseBodySeq col
              return rest
    isCloser t = case tKind t of
      TIdent n -> n `elem` ["end", "else", "in", "of", "then", "when", "rescue", "ensure", "catch"]
      TPunct c -> c `elem` ")]}"
      TOp "|" -> True
      _ -> False

parseExprWithWhere :: Parser Expr
parseExprWithWhere = parseExprWithWhereIn False

parseExprWithWhereIn :: Bool -> Parser Expr
parseExprWithWhereIn noIn = do
  body <- parseExprIn noIn
  saved <- getToks
  skipSeps
  isW <- atIdent "where"
  if isW
    then do
      wt <- peekTok
      nextTok
      binds <- parseWhereBinds (tCol wt)
      return (ELet binds body)
    else setToks saved >> return body

parseWhereBinds :: Int -> Parser [Bind]
parseWhereBinds wc = go []
  where
    go acc = do
      skipSeps
      t <- peekTok
      eof <- atEOF
      ends <- atWhereEnd
      if eof || ends || tCol t <= wc
        then return (groupBinds (reverse acc))
        else do
          (n, c) <- parseRawBind
          go ((n, c) : acc)
    atWhereEnd = do
      a <- atIdent "end"
      b <- atIdent "in"
      c <- atPunct '}'
      d <- atPunct ')'
      e <- atPunct ']'
      return (a || b || c || d || e)

parseLetBind :: Parser (String, Clause)
parseLetBind = do
  t <- peekTok
  case tKind t of
    TIdent name
      | not (isStopIdent name) -> do
          nextTok
          minst <- tryInfixPart name
          case minst of
            Just nb -> return nb
            Nothing -> do
              pats <- manyPatterns
              cl <- parseClauseRestIn True pats
              return (name, cl)
    _ -> failP "expected binding"

parseRawBind :: Parser (String, Clause)
parseRawBind = do
  tb <- tryNamedDef
  case tb of
    Just nb -> return nb
    Nothing -> failP "expected binding"

tryNamedDef :: Parser (Maybe (String, Clause))
tryNamedDef = do
  t <- peekTok
  case tKind t of
    TIdent name
      | not (isStopIdent name) -> do
          nextTok
          minst <- tryInfixPart name
          case minst of
            Just nb -> return (Just nb)
            Nothing -> do
              pats <- manyPatterns
              cl <- parseClauseRestAt (Just (tCol t)) pats
              return (Just (name, cl))
      | otherwise -> return Nothing
    TPunct '(' -> do
      nextTok
      t2 <- peekTok
      case tKind t2 of
        TOp op -> do
          nextTok
          ok <- eatPunct ')'
          if not ok
            then return Nothing
            else do
              pats <- manyPatterns
              cl <- parseClauseRest pats
              return (Just (op, cl))
        _ -> return Nothing
    _ -> return Nothing

tryInfixPart :: String -> Parser (Maybe (String, Clause))
tryInfixPart name = do
  saved <- getToks
  t <- peekTok
  case tKind t of
    TOp op
      | op `elem` infixOps -> do
          nextTok
          t2 <- peekTok
          case identName t2 of
            Just name2
              | not (isStopIdent name2) -> do
                  nextTok
                  cl <- parseClauseRest [PVar name, PVar name2]
                  return (Just (op, cl))
            _ -> setToks saved >> return Nothing
    _ -> setToks saved >> return Nothing

parseDefBind :: Parser Bind
parseDefBind = do
  defTok <- peekTok
  expectIdent "def"
  name0 <- parseDefName
  isSetter <- setterAhead
  name <- if isSetter then nextTok >> return (name0 ++ "=") else return name0
  pats <- parseDefParams
  isEq <- eatOp "="
  if isEq
    then do
      skipNL
      body <- parseBodyAndWhere (Just (tCol defTok))
      return (Bind name Nothing [] [Clause pats Nothing body])
    else do
      skipSeps
      body <- parseSeqUntil ["end"] []
      _ <- eatIdent "end"
      return (Bind name Nothing [] [Clause pats Nothing (seqExpr body)])

parseClassDecl :: Parser Bind
parseClassDecl = do
  expectIdent "class"
  cname <- parseDefName
  parent <- do
    isLt <- eatOp "<"
    if isLt
      then Just <$> parseDefName
      else return Nothing
  skipSeps
  members <- classMembers []
  _ <- eatIdent "end"
  entries <- foldlM (combineWith parent cname) [] members
  let parentEntry = case parent of
        Just pn -> [(ELit (LSym "__parent"), EVar pn)]
        Nothing -> []
      classMeta =
        [ (ELit (LSym "__class"), ELit (LBool True))
        , (ELit (LSym "__name"), ELit (LStr cname))
        ]
      dictExpr = EDict (classMeta ++ parentEntry ++ entries)
  return (Bind cname Nothing [] [Clause [] Nothing dictExpr])
  where
    combineWith parent cname acc (MemberDef b) = do
      let methodName = bName b
          mclauses = bClauses b
          lamExpr = case mclauses of
            [Clause pats _ body] -> ELambda (PVar "self" : pats) (transformSelfCtx (methodName, parent /= Nothing, concatMap patternVars pats, cname) body)
            _ -> ELambda [PVar "self"] (ELit LNil)
      return (acc ++ [(ELit (LSym methodName), lamExpr)])
    combineWith _parent _cname acc (MemberAttr names) = do
      let getters = [(ELit (LSym n), ELambda [PVar "self"] (EMethod (EVar "self") ("__field_" ++ n) [])) | n <- names]
          setters = [(ELit (LSym (n ++ "=")), ELambda [PVar "self", PVar "v"] (EMethod (EVar "self") ("__setfield_" ++ n) [EVar "v"])) | n <- names]
      return (acc ++ getters ++ setters)
    combineWith _parent _cname acc MemberEmpty = return acc

data ClassMember
  = MemberDef Bind
  | MemberAttr [String]
  | MemberEmpty

classMembers :: [ClassMember] -> Parser [ClassMember]
classMembers acc = do
  skipSeps
  isEnd <- atIdent "end"
  eof <- atEOF
  if isEnd || eof
    then return (reverse acc)
    else do
      isDef <- atIdent "def"
      isAttr <- atIdent "attr"
      isPass <- atIdent "pass"
      if isDef
        then do
          b <- parseDefBind
          classMembers (MemberDef b : acc)
        else if isAttr
          then do
            nextTok
            names <- attrNames []
            classMembers (MemberAttr names : acc)
          else if isPass
            then nextTok >> classMembers (MemberEmpty : acc)
            else do
              _ <- parseStatement
              classMembers acc

attrNames :: [String] -> Parser [String]
attrNames acc = do
  t <- peekTok
  case tKind t of
    TSym n -> nextTok >> commaOr acc n
    TGlobal ('@' : n) -> nextTok >> commaOr acc n
    TIdent n -> nextTok >> commaOr acc n
    _ -> if null acc then failP "expected attribute name" else return (reverse acc)
  where
    commaOr acc n = do
      hasComma <- eatPunct ','
      if hasComma then attrNames (n : acc) else return (reverse (n : acc))

foldlM :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM _ z [] = return z
foldlM f z (x : xs) = f z x >>= \z' -> foldlM f z' xs

transformSelf :: Expr -> Expr
transformSelf = transformSelfCtx ("", False, [], "")

transformSelfCtx :: (String, Bool, [String], String) -> Expr -> Expr
transformSelfCtx ctx@(mname, hasParent, params, defining) expr =
  case expr of
    EGlobal ('@' : fld) -> EMethod (EVar "self") ("__field_" ++ fld) []
    EGlobalAssign ('@' : fld) v -> EMethod (EVar "self") ("__setfield_" ++ fld) [transformSelfCtx ctx v]
    EVar "super" | hasParent -> EMethod (EVar "self") ("__super_" ++ defining ++ "." ++ mname) (map EVar params)
    ECall (EVar "super") args | hasParent -> EMethod (EVar "self") ("__super_" ++ defining ++ "." ++ mname) (map (transformSelfCtx ctx) args)
    ELit l -> ELit l
    EVar n -> EVar n
    EGlobal g -> EGlobal g
    EList es -> EList (map (transformSelfCtx ctx) es)
    EDict es -> EDict [(transformSelfCtx ctx k, transformSelfCtx ctx v) | (k, v) <- es]
    ERecord fs -> ERecord [(n, transformSelfCtx ctx e) | (n, e) <- fs]
    ERange a b incl -> ERange (transformSelfCtx ctx a) (transformSelfCtx ctx b) incl
    EInterp ps -> EInterp [either Left (Right . transformSelfCtx ctx) p | p <- ps]
    ELambda pats body -> ELambda pats (transformSelfCtx (mname, False, [], defining) body)
    ELambdaEff pats effs body -> ELambdaEff pats effs (transformSelfCtx (mname, False, [], defining) body)
    ECall f args -> ECall (transformSelfCtx ctx f) (map (transformSelfCtx ctx) args)
    EInfix op a b -> EInfix op (transformSelfCtx ctx a) (transformSelfCtx ctx b)
    EMethod r n args -> EMethod (transformSelfCtx ctx r) n (map (transformSelfCtx ctx) args)
    EIndex a b -> EIndex (transformSelfCtx ctx a) (transformSelfCtx ctx b)
    EStoreIndex a b c -> EStoreIndex (transformSelfCtx ctx a) (transformSelfCtx ctx b) (transformSelfCtx ctx c)
    EIf c a b -> EIf (transformSelfCtx ctx c) (transformSelfCtx ctx a) (transformSelfCtx ctx b)
    ECase s alts -> ECase (transformSelfCtx ctx s) [(p, fmap (transformSelfCtx ctx) g, transformSelfCtx ctx b) | (p, g, b) <- alts]
    ELet binds body -> ELet [transformBindCtx ctx b | b <- binds] (transformSelfCtx ctx body)
    ELetRec binds body -> ELetRec [transformBindCtx ctx b | b <- binds] (transformSelfCtx ctx body)
    ESeq es -> ESeq (map (transformSelfCtx ctx) es)
    EBindStmt b -> EBindStmt (transformBindCtx ctx b)
    EAssign n e -> EAssign n (transformSelfCtx ctx e)
    EGlobalAssign n e -> EGlobalAssign n (transformSelfCtx ctx e)
    EOpAssign n op e -> EOpAssign n op (transformSelfCtx ctx e)
    EComp body gens -> EComp (transformSelfCtx ctx body) [transformGenCtx ctx g | g <- gens]
    EWhile c b -> EWhile (transformSelfCtx ctx c) (transformSelfCtx ctx b)
    EFor pat src body -> EFor pat (transformSelfCtx ctx src) (transformSelfCtx ctx body)
    EReturn e -> EReturn (transformSelfCtx ctx e)
    ENeg e -> ENeg (transformSelfCtx ctx e)
    ENot e -> ENot (transformSelfCtx ctx e)
    EAnd a b -> EAnd (transformSelfCtx ctx a) (transformSelfCtx ctx b)
    EOr a b -> EOr (transformSelfCtx ctx a) (transformSelfCtx ctx b)
    EEmpty -> EEmpty
    EVarDecl n mty e -> EVarDecl n mty (transformSelfCtx ctx e)
    EVarMut n mty e -> EVarMut n mty (transformSelfCtx ctx e)
    ESet n e -> ESet n (transformSelfCtx ctx e)
    ERef e -> ERef (transformSelfCtx ctx e)
    EDeref e -> EDeref (transformSelfCtx ctx e)
    ERaw s es -> ERaw s (map (transformSelfCtx ctx) es)
    ERawBlock es -> ERawBlock (map (transformSelfCtx ctx) es)
    ETypeAs e ty -> ETypeAs (transformSelfCtx ctx e) ty
    ETry e var h -> ETry (transformSelfCtx ctx e) var (transformSelfCtx ctx h)
    EThrow e -> EThrow (transformSelfCtx ctx e)
    EWith e effs -> EWith (transformSelfCtx ctx e) effs
    EStructuralAccess e fld -> EStructuralAccess (transformSelfCtx ctx e) fld
    EStructuralUpdate e fld v -> EStructuralUpdate (transformSelfCtx ctx e) fld (transformSelfCtx ctx v)
    ELazy e -> ELazy (transformSelfCtx ctx e)
    EForce e -> EForce (transformSelfCtx ctx e)
    EBreak -> EBreak
    ENext -> ENext

transformBindCtx :: (String, Bool, [String], String) -> Bind -> Bind
transformBindCtx ctx b = b { bClauses = [Clause ps (fmap (transformSelfCtx ctx) g) (transformSelfCtx ctx body) | Clause ps g body <- bClauses b] }

transformGenCtx :: (String, Bool, [String], String) -> Gen -> Gen
transformGenCtx ctx (GenBind p e) = GenBind p (transformSelfCtx ctx e)
transformGenCtx ctx (GenGuard e) = GenGuard (transformSelfCtx ctx e)

seqExpr :: [Expr] -> Expr
seqExpr [] = EEmpty
seqExpr [e] = e
seqExpr es = ESeq es

parseDefName :: Parser String
parseDefName = do
  t <- peekTok
  case tKind t of
    TIdent n -> nextTok >> return n
    TUpper n -> nextTok >> return n
    TOp op -> nextTok >> return op
    TPunct '(' -> do
      nextTok
      t2 <- nextTok
      case tKind t2 of
        TOp op -> do
          _ <- eatPunct ')'
          return op
        _ -> failP "expected operator name"
    _ -> failP "expected function name"

parseDefParams :: Parser [Pattern]
parseDefParams = do
  isParen <- atPunct '('
  if isParen
    then do
      nextTok
      skipNL
      isEmpty <- atPunct ')'
      if isEmpty
        then nextTok >> return []
        else do
          ps <- parsePatternListComma
          skipNL
          expectPunct ')'
          return ps
    else do
      saved <- getToks
      pats <- manyPatterns
      isEnd <- atEndOfParams
      if null pats || isEnd
        then setToks saved >> return []
        else return pats
  where
    atEndOfParams = do
      t <- peekTok
      return (isSepTok t || tKind t == TEOF)
    parsePatternListComma = do
      p <- parsePattern
      skipDefault
      hasComma <- eatPunct ','
      if hasComma
        then do
          skipNL
          rest <- parsePatternListComma
          return (p : rest)
        else return [p]
    skipDefault = do
      isE <- atOp "="
      if isE
        then nextTok >> parseExpr >> return ()
        else return ()

setterAhead :: Parser Bool
setterAhead = do
  toks <- getToks
  case toks of
    (t0 : t1 : _) -> return (tKind t0 == TOp "=" && tKind t1 == TPunct '(')
    _ -> return False

data AssignTarget
  = ATVar String
  | TGlobalT String
  | TIndexT Expr Expr Expr
  | TFieldT Expr String

parseStatement :: Parser Expr
parseStatement = do
  skipSeps
  isDef <- atIdent "def"
  isVar <- atIdent "var"
  isMut <- atIdent "mut"
  if isDef
    then do
      b <- parseDefBind
      return (EBindStmt b)
    else if isVar
      then parseDecl MkVar
      else if isMut
        then parseDecl MkMut
        else do
      saved <- getToks
      mdest <- attempt parseDestructure
      case mdest of
        Just (names, rhs) -> return (destructureExpr names rhs)
        Nothing -> do
          setToks saved
          mt <- attempt parseAssignTarget
          case mt of
            Just tgt -> do
              mop <- assignOpAhead
              case mop of
                Just (op, isPlain) -> do
                  nextTok
                  skipNL
                  rhs <- parseExprCmd
                  return (makeAssign tgt op isPlain rhs)
                Nothing -> do
                  setToks saved
                  parseExprStatement
            Nothing -> do
              setToks saved
              parseExprStatement

-- Destructuring assignment: [a, b, c] = expr
parseDestructure :: Parser ([String], Expr)
parseDestructure = do
  lbr <- atPunct '['
  if not lbr
    then failP "not destructuring"
    else do
      _ <- nextTok
      skipNL
      names <- destructureNames []
      skipNL
      rbr <- atPunct ']'
      if not rbr
        then failP "not destructuring"
        else do
          _ <- nextTok
          skipNL
          isEq <- atOp "="
          if not isEq
            then failP "not destructuring"
            else do
              _ <- nextTok
              skipNL
              rhs <- parseExpr
              return (names, rhs)

destructureNames :: [String] -> Parser [String]
destructureNames acc = do
  skipNL
  t <- peekTok
  case tKind t of
    TIdent n -> do
      _ <- nextTok
      skipNL
      hasComma <- eatPunct ','
      if hasComma
        then destructureNames (n : acc)
        else return (reverse (n : acc))
    _ -> failP "not destructuring"

destructureExpr :: [String] -> Expr -> Expr
destructureExpr names rhs =
  let tmp = "_dst"
      assigns = [EAssign n (EIndex (EVar tmp) (ELit (LInt (fromIntegral i)))) | (i, n) <- zip [0 :: Int ..] names]
  in ELet [Bind tmp Nothing [] [Clause [] Nothing rhs]] (ESeq (assigns ++ [EVar tmp]))

data DeclKind = MkVar | MkMut

parseDecl :: DeclKind -> Parser Expr
parseDecl kind = do
  _ <- nextTok
  name <- parseDeclName
  hasEq <- eatOp "="
  rhs <- if hasEq then parseExprCmd else return (ELit LNil)
  return $ case kind of
    MkVar -> EVarDecl name Nothing rhs
    MkMut -> EVarMut name Nothing rhs

parseDeclName :: Parser String
parseDeclName = do
  t <- peekTok
  case tKind t of
    TIdent n -> nextTok >> return n
    TGlobal n -> nextTok >> return n
    _ -> failP "expected variable name"

assignOpAhead :: Parser (Maybe (String, Bool))
assignOpAhead = do
  t <- peekTok
  case tKind t of
    TOp "=" -> return (Just ("=", True))
    TOp ":=" -> return (Just (":=", True))
    TOp "+=" -> return (Just ("+", False))
    TOp "-=" -> return (Just ("-", False))
    TOp "*=" -> return (Just ("*", False))
    TOp "%=" -> return (Just ("%", False))
    TOp "/=" -> return (Just ("/", False))
    _ -> return Nothing

makeAssign :: AssignTarget -> String -> Bool -> Expr -> Expr
makeAssign (ATVar n) op isPlain rhs
  | op == ":=" = ESet n rhs
  | isPlain = EAssign n rhs
  | otherwise = EOpAssign n op rhs
makeAssign (TGlobalT n) op isPlain rhs
  | isPlain = EGlobalAssign n rhs
  | otherwise = EGlobalAssign n (EInfix op (EGlobal n) rhs)
makeAssign (TIndexT cont idx _) op isPlain rhs
  | isPlain = EStoreIndex cont idx rhs
  | otherwise = EStoreIndex cont idx (EInfix op (EIndex cont idx) rhs)
makeAssign (TFieldT recv fld) op isPlain rhs
  | isPlain = EMethod recv (fld ++ "=") [rhs]
  | otherwise = EMethod recv (fld ++ "=") [EInfix op (EMethod recv fld []) rhs]

parseAssignTarget :: Parser AssignTarget
parseAssignTarget = do
  t <- peekTok
  case tKind t of
    TGlobal n -> nextTok >> return (TGlobalT n)
    TIdent n
      | not (isStopIdent n) && n /= "true" && n /= "false" && n /= "nil" && n /= "True" && n /= "False" && n /= "otherwise" -> do
          nextTok
          e <- postfixLoop (EVar n)
          case e of
            EVar n' -> return (ATVar n')
            EIndex c i -> return (TIndexT c i e)
            EMethod recv fld [] -> return (TFieldT recv fld)
            _ -> failP "bad assignment target"
    _ -> failP "bad assignment target"

parseExprStatement :: Parser Expr
parseExprStatement = do
  e <- parseStmtCore
  saved <- getToks
  m <- modifierAhead
  case m of
    Just (kw, invert) -> do
      nextTok
      cond <- parseExpr
      let wrapped = if invert then EIf (ENot cond) e (ELit LNil) else EIf cond e (ELit LNil)
      return (if kw == "while" then EWhile cond e else wrapped)
    Nothing -> setToks saved >> return e

parseStmtCore :: Parser Expr
parseStmtCore = do
  saved <- getToks
  mw <- attempt parseWriteCommand
  case mw of
    Just e -> return e
    Nothing -> setToks saved >> parseExprCmd

parseWriteCommand :: Parser Expr
parseWriteCommand = do
  t <- peekTok
  callee <- case tKind t of
              TGlobal n
                | n `elem` ["$write", "$stdout"] -> nextTok >> return (EGlobal n)
              TIdent n
                | n `elem` ["puts", "print", "write0"] -> nextTok >> return (EVar n)
              _ -> failP "not a write command"
  t2 <- peekTok
  if isSepTok t2 || tKind t2 == TEOF
    then return (ECall callee [])
    else do
      kwEnd <- atIdent "end"
      kwElse <- atIdent "else"
      kwIf <- atIdent "if"
      if kwEnd || kwElse || kwIf
        then return (ECall callee [])
        else do
          args <- writeArgs
          return (ECall callee args)
  where
    writeArgs = do
      a <- parseExpr
      hasComma <- eatPunct ','
      if hasComma
        then do
          skipNL
          rest <- writeArgs
          return (a : rest)
        else return [a]

modifierAhead :: Parser (Maybe (String, Bool))
modifierAhead = do
  t <- peekTok
  if isSepTok t || tKind t == TEOF || not (tSpace t)
    then return Nothing
    else case tKind t of
           TIdent "if" -> return (Just ("if", False))
           TIdent "unless" -> return (Just ("unless", True))
           TIdent "while" -> return (Just ("while", False))
           _ -> return Nothing

parseSeqUntil :: [String] -> [Char] -> Parser [Expr]
parseSeqUntil kws puncts = go []
  where
    go acc = do
      skipSepComma
      done <- atSeqEnd
      if done
        then return (reverse acc)
        else do
          stmt <- parseStatement
          go (stmt : acc)
    skipSepComma = do
      t <- peekTok
      if isSepTok t || tKind t == TPunct ','
        then nextTok >> skipSepComma
        else return ()
    atSeqEnd = do
      t <- peekTok
      eof <- atEOF
      kwEnd <- anyKw kws
      punctEnd <- anyPunct puncts
      return (eof || kwEnd || punctEnd)
    anyKw [] = return False
    anyKw (k : ks) = do
      a <- atIdent k
      if a then return True else anyKw ks
    anyPunct [] = return False
    anyPunct (c : cs) = do
      a <- atPunct c
      if a then return True else anyPunct cs

skipNL :: Parser ()
skipNL = skipSeps

parseExprCmd :: Parser Expr
parseExprCmd = parseExprMode True

parseExpr :: Parser Expr
parseExpr = parseExprMode False

parseExprIn :: Bool -> Parser Expr
parseExprIn noIn = parseExprModeIn noIn False

parseExprModeIn :: Bool -> Bool -> Parser Expr
parseExprModeIn noIn cmd = do
  isLet <- atIdent "let"
  isIf <- atIdent "if"
  isUnless <- atIdent "unless"
  isCase <- atIdent "case"
  isWhile <- atIdent "while"
  isForKw <- atIdent "for"
  isDo <- atIdent "do"
  isBegin <- atIdent "begin"
  isRet <- atIdent "return"
  isTry <- atIdent "try"
  isBreak <- atIdent "break"
  isNext <- atIdent "next"
  isThrowKw <- atIdent "throw"
  isLam <- atOp "\\"
  isLazy <- atIdent "lazy"
  isForce <- atIdent "force"
  if isLet
    then parseLetExpr
    else if isIf
      then parseIfExprIn noIn False
      else if isUnless
        then parseIfExprIn noIn True
        else if isCase
          then parseCaseExpr
          else if isWhile
            then parseWhileExpr
            else if isForKw
              then parseForExpr
              else if isDo
                then parseDoExpr
                else if isBegin
                  then parseBeginExpr
                  else if isRet
                    then parseReturnExpr
                    else if isTry
                      then parseTryExpr
                      else if isBreak
                        then nextTok >> return EBreak
                        else if isNext
                          then nextTok >> return ENext
                          else if isThrowKw
                            then do
                              nextTok
                              t <- peekTok
                              e <- if isSepTok t || tKind t == TEOF then return (ELit LNil) else parseExprIn noIn
                              return (EThrow e)
                            else if isLam
                              then parseLambdaExpr
                              else if isLazy
                                then ELazy <$> parseDollar False
                                else if isForce
                                  then (do skipNLForce; EForce <$> parseDollar False)
                                  else parsePipeIn noIn cmd
  where
    skipNLForce = return ()

parseExprNoIn :: Parser Expr
parseExprNoIn = parsePipeIn True False

parseExprMode :: Bool -> Parser Expr
parseExprMode cmd = do
  isLet <- atIdent "let"
  isIf <- atIdent "if"
  isUnless <- atIdent "unless"
  isCase <- atIdent "case"
  isWhile <- atIdent "while"
  isForKw <- atIdent "for"
  isDo <- atIdent "do"
  isBegin <- atIdent "begin"
  isRet <- atIdent "return"
  isTry <- atIdent "try"
  isBreak <- atIdent "break"
  isNext <- atIdent "next"
  isThrowKw <- atIdent "throw"
  isLam <- atOp "\\"
  isLazy <- atIdent "lazy"
  isForce <- atIdent "force"
  if isLet
    then parseLetExpr
    else if isIf
      then parseIfExpr False
      else if isUnless
        then parseIfExpr True
        else if isCase
          then parseCaseExpr
          else if isWhile
            then parseWhileExpr
            else if isForKw
              then parseForExpr
              else if isDo
                then parseDoExpr
                else if isBegin
                  then parseBeginExpr
                  else if isRet
                    then parseReturnExpr
                    else if isTry
                      then parseTryExpr
                      else if isBreak
                        then nextTok >> return EBreak
                        else if isNext
                          then nextTok >> return ENext
                          else if isThrowKw
                        then parseThrowExpr
                        else if isLam
                          then parseLambdaExpr
                          else if isLazy
                            then parseLazyExpr
                            else if isForce
                              then parseForceExpr
                              else parseDollar cmd

parseLazyExpr :: Parser Expr
parseLazyExpr = do
  expectIdent "lazy"
  t <- peekTok
  if isSepTok t
    then return (ELazy (ELit LNil))
    else ELazy <$> parseDollar False

parseForceExpr :: Parser Expr
parseForceExpr = do
  expectIdent "force"
  t <- peekTok
  if isSepTok t
    then return (EForce (ELit LNil))
    else EForce <$> parseDollar False

parseReturnExpr :: Parser Expr
parseReturnExpr = do
  expectIdent "return"
  t <- peekTok
  if isSepTok t || tKind t == TEOF || tKind t == TPunct '}' || tKind t == TPunct ')' || tKind t == TPunct ']'
    then return (EReturn (ELit LNil))
    else do
      kwEnd <- atIdent "end"
      kwElse <- atIdent "else"
      if kwEnd || kwElse
        then return (EReturn (ELit LNil))
        else do
          e <- parseExpr
          return (EReturn e)

parseLetExpr :: Parser Expr
parseLetExpr = do
  expectIdent "let"
  (binds, patternBinds) <- parseLetBinds
  expectIdent "in"
  skipNL
  body <- parseExpr
  let wrapped = foldr wrapPattern body patternBinds
  return (if null binds then wrapped else ELet binds wrapped)
  where
    wrapPattern (pat, e) acc = ECase e [(pat, Nothing, acc)]

parseLetBinds :: Parser ([Bind], [(Pattern, Expr)])
parseLetBinds = goRaw [] []
  where
    goRaw binds patBinds = do
      skipSepComma2
      isIn <- atIdent "in"
      eof <- atEOF
      if isIn || eof
        then return (groupBinds (reverse binds), reverse patBinds)
        else do
          mBind <- attempt parseLetBind
          case mBind of
            Just nb -> goRaw (nb : binds) patBinds
            Nothing -> do
              pat <- parsePattern
              _ <- eatOp "="
              e <- parseExprNoIn
              goRaw binds ((pat, e) : patBinds)
    skipSepComma2 = do
      t <- peekTok
      if isSepTok t || tKind t == TPunct ','
        then nextTok >> skipSepComma2
        else return ()

parseLambdaExpr :: Parser Expr
parseLambdaExpr = do
  expectOp "\\"
  pats <- manyPatternsToArrow
  expectOp "->"
  skipNL
  body <- parseExpr
  return (ELambda pats body)

manyPatternsToArrow :: Parser [Pattern]
manyPatternsToArrow = go []
  where
    go acc = do
      isArrow <- atOp "->"
      if isArrow
        then return (reverse acc)
        else do
          saved <- getToks
          mp <- attempt parsePattern
          case mp of
            Just p -> go (p : acc)
            Nothing -> setToks saved >> failP "expected lambda parameter"

parseIfExpr :: Bool -> Parser Expr
parseIfExpr = parseIfExprIn False

parseIfExprIn :: Bool -> Bool -> Parser Expr
parseIfExprIn noIn invert = do
  if invert then expectIdent "unless" else expectIdent "if"
  condRaw <- parseExpr
  let cond = if invert then ENot condRaw else condRaw
  saved <- getToks
  skipSeps
  hasThen <- eatIdent "then"
  if hasThen
    then do
      skipNL
      th <- parseExprIn noIn
      saved2 <- getToks
      skipSeps
      hasElse <- eatIdent "else"
      if hasElse
        then do
          skipNL
          el <- parseExprIn noIn
          return (EIf cond th el)
        else do
          setToks saved2
          return (EIf cond th (ELit LNil))
    else setToks saved >> statementIf cond
  where
    statementIf cond = do
      t <- peekTok
      if isSepTok t
        then do
          skipSeps
          thStmts <- parseSeqUntil ["else", "end"] []
          hasElse <- eatIdent "else"
          if hasElse
            then do
              skipSeps
              elStmts <- parseSeqUntil ["end"] []
              _ <- eatIdent "end"
              return (EIf cond (seqExpr thStmts) (seqExpr elStmts))
            else do
              _ <- eatIdent "end"
              return (EIf cond (seqExpr thStmts) (ELit LNil))
        else failP "expected 'then'"

parseCaseExpr :: Parser Expr
parseCaseExpr = do
  expectIdent "case"
  t <- peekTok
  hasScrut <- case tKind t of
                TIdent "of" -> return False
                TIdent "when" -> return False
                _ -> return True
  scrut <- if hasScrut then parseExpr else return (ELit (LBool True))
  hasOf <- eatIdent "of"
  if hasOf
    then do
      skipSeps
      alts <- parseCaseAlts
      _ <- eatIdent "end"
      return (ECase scrut alts)
    else do
      alts <- parseWhenAlts
      _ <- eatIdent "end"
      return (ECase scrut alts)

parseCaseAlts :: Parser [(Pattern, Maybe Expr, Expr)]
parseCaseAlts = go []
  where
    go acc = do
      skipSeps
      eof <- atEOF
      isEnd <- atIdent "end"
      isBrace <- atPunct '}'
      if eof || isEnd || isBrace
        then return (reverse acc)
        else do
          pat <- parsePattern
          mg <- parseAltGuard
          expectOp "->"
          skipNL
          body <- parseExpr
          go ((pat, mg, body) : acc)
    parseAltGuard = do
      isBar <- atOp "|"
      isIf <- atIdent "if"
      if isBar
        then do
          nextTok
          skipNL
          g <- parseExpr
          return (Just g)
        else if isIf
          then do
            nextTok
            g <- parseExpr
            return (Just g)
          else return Nothing

parseWhenAlts :: Parser [(Pattern, Maybe Expr, Expr)]
parseWhenAlts = go []
  where
    go acc = do
      skipSeps
      isWhen <- atIdent "when"
      isElse <- atIdent "else"
      isEnd <- atIdent "end"
      eof <- atEOF
      if isElse
        then do
          nextTok
          t <- peekTok
          body <- if isSepTok t
                    then do
                      skipSeps
                      stmts <- parseSeqUntil ["end"] []
                      return (seqExpr stmts)
                    else parseExpr
          return (reverse ((PWild, Nothing, body) : acc))
        else if isWhen
        then do
          nextTok
          skipNL
          pat <- parsePattern
          mg <- do
            isIf <- atIdent "if"
            if isIf
              then nextTok >> Just <$> parseExpr
              else return Nothing
          _ <- eatIdent "then"
          t <- peekTok
          body <- if isSepTok t
                    then do
                      skipSeps
                      stmts <- parseSeqUntil ["when", "end"] []
                      return (seqExpr stmts)
                    else parseExpr
          go ((pat, mg, body) : acc)
        else if isEnd || eof
          then return (reverse acc)
          else failP "expected 'when'"

parseWhileExpr :: Parser Expr
parseWhileExpr = do
  expectIdent "while"
  cond <- parseExpr
  body <- parseLoopBody
  return (EWhile cond body)

parseForExpr :: Parser Expr
parseForExpr = do
  expectIdent "for"
  skipNL
  pat <- parsePattern
  hasArrow <- eatOp "<-"
  hasIn <- if hasArrow then return False else eatIdent "in"
  if not hasArrow && not hasIn
    then failP "expected 'in' or '<-' in for"
    else do
      skipNL
      src <- parseExpr
      body <- parseLoopBody
      return (EFor pat (ECall (EVar "items") [src]) body)

parseLoopBody :: Parser Expr
parseLoopBody = do
  hasDo <- eatIdent "do"
  hasThen <- if hasDo then return False else eatIdent "then"
  t <- peekTok
  if hasDo || hasThen || isSepTok t
    then do
      skipSeps
      stmts <- parseSeqUntil ["end"] []
      _ <- eatIdent "end"
      return (seqExpr stmts)
    else parseExpr

parseDoExpr :: Parser Expr
parseDoExpr = do
  expectIdent "do"
  skipSeps
  stmts <- parseSeqUntil ["end"] []
  _ <- eatIdent "end"
  return (seqExpr stmts)

parseBeginExpr :: Parser Expr
parseBeginExpr = parseTryLike "begin"

parseTryExpr :: Parser Expr
parseTryExpr = parseTryLike "try"

parseTryLike :: String -> Parser Expr
parseTryLike opener = do
  expectIdent opener
  skipSeps
  bodyStmts <- parseSeqUntil ["rescue", "catch", "end"] []
  hasRescue <- eatIdent "rescue"
  hasCatch <- if hasRescue then return False else eatIdent "catch"
  if hasRescue || hasCatch
    then do
      skipSeps
      mvar <- tryCatchVar
      skipSeps
      handlerStmts <- parseSeqUntil ["end"] []
      _ <- eatIdent "end"
      return (ETry (seqExpr bodyStmts) (maybe "err" id mvar) (seqExpr handlerStmts))
    else do
      _ <- eatIdent "end"
      return (seqExpr bodyStmts)

tryCatchVar :: Parser (Maybe String)
tryCatchVar = do
  saved <- getToks
  t <- peekTok
  case tKind t of
    TIdent n
      | not (isStopIdent n) -> do
          nextTok
          isSep <- isSepAhead
          if isSep
            then return (Just n)
            else setToks saved >> return Nothing
    _ -> setToks saved >> return Nothing
  where
    isSepAhead = do
      t <- peekTok
      return (isSepTok t || tKind t == TEOF)

parseThrowExpr :: Parser Expr
parseThrowExpr = do
  expectIdent "throw"
  t <- peekTok
  if isSepTok t
    then return (EThrow (ELit LNil))
    else EThrow <$> parseExpr

parseDollar :: Bool -> Parser Expr
parseDollar cmd = do
  l <- parseOr cmd
  dollarRest l
  where
    dollarRest l = do
      isDollar <- atOp "$"
      isPipe <- atOp "|>"
      if isDollar
        then do
          nextTok
          skipNL
          r <- parseDollar False
          dollarRest (ECall l [r])
        else if isPipe
          then do
            nextTok
            skipNL
            r <- parseOr False
            dollarRest (EInfix "|>" l r)
          else return l

parseOr :: Bool -> Parser Expr
parseOr cmd = do
  l <- parsePipeL cmd
  orRest l
  where
    orRest l = do
      ok <- eatOp "||"
      if ok
        then do
          skipNL
          r <- parsePipeL cmd
          orRest (EOr l r)
        else do
          okDefault <- eatOp "?:"
          if okDefault
            then do
              skipNL
              r <- parsePipeL cmd
              orRest (EInfix "?:" l r)
            else return l

parseAnd :: Bool -> Parser Expr
parseAnd = parseAndIn False

parseAndIn :: Bool -> Bool -> Parser Expr
parseAndIn noIn cmd = do
  l <- parseCmpIn noIn cmd
  andRest l
  where
    andRest l = do
      ok <- eatOp "&&"
      if ok
        then do
          skipNL
          r <- parseCmp cmd
          andRest (EAnd l r)
        else return l

parsePipeL :: Bool -> Parser Expr
parsePipeL = parsePipeIn False

parsePipeIn :: Bool -> Bool -> Parser Expr
parsePipeIn noIn cmd = do
  l <- parseAndIn noIn cmd
  pipeRest l
  where
    pipeRest l = do
      ok1 <- eatOp "|>"
      if ok1
        then do
          skipNL
          r <- parseAndIn noIn cmd
          pipeRest (EInfix "|>" l r)
        else return l

cmpOps :: [String]
cmpOps = ["==", "/=", "!=", "<=", ">=", "<", ">"]

parseCmp :: Bool -> Parser Expr
parseCmp = parseCmpIn False

parseCmpIn :: Bool -> Bool -> Parser Expr
parseCmpIn noIn cmd = do
  l <- parseRangeL cmd
  cmpRest l
  where
    cmpRest l = do
      t <- peekTok
      case tKind t of
        TOp op
          | op `elem` cmpOps -> do
              nextTok
              skipNL
              r <- parseRangeL cmd
              cmpRest (EInfix op l r)
          | isBacktickOp op -> do
              nextTok
              skipNL
              r <- parseRangeL cmd
              cmpRest (EInfix (stripBackticks op) l r)
        TIdent "in"
          | not noIn -> do
              nextTok
              skipNL
              r <- parseRangeL cmd
              cmpRest (EMethod r "include?" [l])
        TIdent "not"
          | not noIn -> do
              saved <- getToks
              _ <- nextTok
              isIn <- atIdent "in"
              if isIn
                then do
                  _ <- nextTok
                  skipNL
                  r <- parseRangeL cmd
                  cmpRest (ENot (EMethod r "include?" [l]))
                else do
                  setToks saved
                  return l
        _ -> return l

isBacktickOp :: String -> Bool
isBacktickOp op = length op > 2 && head op == '`' && last op == '`'

stripBackticks :: String -> String
stripBackticks op = init (tail op)

parseRangeL :: Bool -> Parser Expr
parseRangeL cmd = do
  l <- parseConsL cmd
  isIncl <- eatOp ".."
  if isIncl
    then do
      skipNL
      r <- parseConsL cmd
      return (ERange l r True)
    else do
      isExcl <- eatOp "..."
      if isExcl
        then do
          skipNL
          r <- parseConsL cmd
          return (ERange l r False)
        else return l

parseConsL :: Bool -> Parser Expr
parseConsL cmd = do
  l <- parseConcatL cmd
  isColon <- atPunct ':'
  if isColon
    then do
      nextTok
      skipNL
      r <- parseConsL cmd
      return (EInfix ":" l r)
    else return l

parseConcatL :: Bool -> Parser Expr
parseConcatL cmd = do
  l <- parseBitL cmd
  concatRest l
  where
    concatRest l = do
      ok1 <- eatOp "++"
      if ok1
        then do
          skipNL
          r <- parseBitL cmd
          concatRest (EInfix "++" l r)
        else do
          ok2 <- eatOp "<<"
          if ok2
            then do
              skipNL
              r <- parseBitL cmd
              concatRest (EInfix "<<" l r)
            else return l

parseBitL :: Bool -> Parser Expr
parseBitL cmd = do
  l <- parseAddL cmd
  bitRest l
  where
    bitRest l = do
      t <- peekTok
      case tKind t of
        TOp op
          | op `elem` ["&", "^", ">>"] -> do
              nextTok
              skipNL
              r <- parseAddL cmd
              bitRest (EInfix op l r)
        _ -> return l

parseAddL :: Bool -> Parser Expr
parseAddL cmd = do
  l <- parseMulL cmd
  addRest l
  where
    addRest l = do
      ok1 <- atOp "+"
      ok2 <- atOp "-"
      if ok1 || ok2
        then do
          opTok <- nextTok
          let op = case tKind opTok of TOp o -> o; _ -> "+"
          skipNL
          r <- parseMulL cmd
          addRest (EInfix op l r)
        else return l

parseMulL :: Bool -> Parser Expr
parseMulL cmd = do
  l <- parseUnaryL cmd
  mulRest l
  where
    mulRest l = do
      ok1 <- atOp "*"
      ok2 <- atOp "/"
      ok3 <- atOp "%"
      if ok1 || ok2 || ok3
        then do
          opTok <- nextTok
          let op = case tKind opTok of TOp o -> o; _ -> "*"
          skipNL
          r <- parseUnaryL cmd
          mulRest (EInfix op l r)
        else return l

parseUnaryL :: Bool -> Parser Expr
parseUnaryL cmd = do
  isNeg <- atOp "-"
  isNot <- atOp "!"
  isPlus <- atOp "+"
  if isNeg
    then do
      nextTok
      e <- parseUnaryL cmd
      if isPowTarget e
        then return (ENeg e)
        else return (ENeg e)
    else if isNot
      then do
        nextTok
        e <- parseUnaryL cmd
        return (ENot e)
      else if isPlus
        then do
          nextTok
          parseUnaryL cmd
        else parsePowL cmd

isPowTarget :: Expr -> Bool
isPowTarget _ = False

parsePowL :: Bool -> Parser Expr
parsePowL cmd = do
  l <- parseAppL cmd
  ok <- eatOp "**"
  if ok
    then do
      skipNL
      r <- parseUnaryL cmd
      return (EInfix "**" l r)
    else return l

parseAppL :: Bool -> Parser Expr
parseAppL cmd = do
  fTok <- peekTok
  f <- parsePostfixExpr
  argsLoop (tLine fTok) f []
  where
    argsLoop startLine f acc = do
      canArg <- canStartArgSameLine startLine (not (null acc))
      if canArg
        then do
          tightParen <- isTightParen
          if tightParen
            then do
              args <- parseParenArgs
              argsLoop startLine (ECall f (reverse acc ++ args)) []
            else do
              arg <- parsePostfixExprNB
              hasComma <- if cmd && isCallableForm f
                            then eatPunct ','
                            else return False
              if hasComma
                then do
                  skipNL
                  arg2 <- parsePostfixExprNB
                  argsLoop startLine f (arg2 : arg : acc)
                else argsLoop startLine f (arg : acc)
        else do
          let built = if null acc then f else ECall f (reverse acc)
          trailingBlock built
    isCallableForm (EVar _) = True
    isCallableForm (EMethod _ _ _) = True
    isCallableForm (EGlobal _) = True
    isCallableForm _ = False
    isTightParen = do
      t <- peekTok
      return (tKind t == TPunct '(' && not (tSpace t))

trailingBlock :: Expr -> Parser Expr
trailingBlock e = do
  isBrace <- atPunct '{'
  if isBrace
    then do
      blk <- attempt parseBlockExpr
      case blk of
        Just b -> return (ECall e [b])
        Nothing -> return e
    else return e

canStartArgSameLine :: Int -> Bool -> Parser Bool
canStartArgSameLine startLine seenArg = do
  t <- peekTok
  if tLine t > startLine
    then return False
    else canStartAppArg seenArg

canStartAppArg :: Bool -> Parser Bool
canStartAppArg seenArg = do
  t <- peekTok
  if isSepTok t
    then return False
    else case tKind t of
           TInt _ -> return True
           TFloat _ -> return True
           TStr _ -> return True
           TSym _ -> return True
           TGlobal _ -> return True
           TPunct '(' -> return True
           TPunct '[' -> return True
           TPunct '{' -> return True
           TOp "-" -> return False
           TOp "+" -> return False
           TOp "!" -> return True
           TIdent n
             | n `elem` stopKeywords -> return False
             | n `elem` ["let", "where", "if", "case", "while", "for", "unless", "begin", "return", "def", "do"] -> return False
             | otherwise -> return True
           _ -> return False

canStartMethodArg :: Parser Bool
canStartMethodArg = do
  t <- peekTok
  if isSepTok t || tKind t == TEOF
    then return False
    else case tKind t of
           TPunct '{' -> return False
           TPunct '[' -> return (tSpace t)
           _ -> canStartAppArg False

parsePostfixExpr :: Parser Expr
parsePostfixExpr = parsePostfixExprS True

parsePostfixExprNB :: Parser Expr
parsePostfixExprNB = parsePostfixExprS False

parsePostfixExprS :: Bool -> Parser Expr
parsePostfixExprS steal = do
  isNotWord <- atIdent "not"
  if isNotWord
    then do
      nextTok
      e <- parsePostfixExprS steal
      return (ENot e)
    else parsePostfixExprGoS steal

parsePostfixExprGoS :: Bool -> Parser Expr
parsePostfixExprGoS steal = do
  isBnot <- atOp "~"
  if isBnot
    then do
      nextTok
      e <- parsePostfixExprS steal
      return (ECall (EVar "bnot") [e])
    else postfixExprTailS steal

postfixExprTailS :: Bool -> Parser Expr
postfixExprTailS steal = do
  isNeg <- atOp "-"
  isNot <- atOp "!"
  if isNeg
    then do
      nextTok
      e <- parsePostfixExprS steal
      return (ENeg e)
    else if isNot
      then do
        nextTok
        e <- parsePostfixExprS steal
        return (ENot e)
      else do
        a <- parseAtom
        postfixLoopS steal a

data IndexPart = PlainIdx Expr | SliceIdx (Maybe Expr) (Maybe Expr)

sliceCall :: Expr -> Maybe Expr -> Maybe Expr -> Expr
sliceCall e mlo mhi =
  let lo = case mlo of
             Just x -> x
             Nothing -> ELit (LInt 0)
      hi = case mhi of
             Just x -> x
             Nothing -> ELit (LInt (-1))
  in ECall (EVar "slice") [e, lo, hi]

parseIndexContent :: Parser IndexPart
parseIndexContent = do
  saved <- getToks
  mE <- attempt parseExpr
  case mE of
    Just idxE ->
      case idxE of
        ERange lo hi _ -> return (SliceIdx (Just lo) (Just hi))
        _ -> return (PlainIdx idxE)
    Nothing -> do
      setToks saved
      isLeading <- atOp ".."
      if isLeading
        then do
          _ <- nextTok
          skipNL
          done <- atPunct ']'
          if done
            then return (SliceIdx Nothing Nothing)
            else do
              hi <- parseExpr
              return (SliceIdx Nothing (Just hi))
        else do
          lo <- parseConsL False
          skipNL
          isRange <- atOp ".."
          if isRange
            then do
              _ <- nextTok
              skipNL
              done2 <- atPunct ']'
              if done2
                then return (SliceIdx (Just lo) Nothing)
                else do
                  hi <- parseExpr
                  return (SliceIdx (Just lo) (Just hi))
            else return (PlainIdx lo)

postfixLoop :: Expr -> Parser Expr
postfixLoop = postfixLoopS True

postfixLoopS :: Bool -> Expr -> Parser Expr
postfixLoopS steal e = do
  t <- peekTok
  case tKind t of
    TPunct '['
      | not (tSpace t) -> do
          nextTok
          skipNL
          midx <- parseIndexContent
          skipNL
          expectPunct ']'
          case midx of
            PlainIdx idx -> postfixLoopS steal (EIndex e idx)
            SliceIdx mlo mhi -> postfixLoopS steal (sliceCall e mlo mhi)
    TPunct '('
      | not (tSpace t) -> do
          args <- parseParenArgs
          postfixLoopS steal (ECall e args)
    TDot True -> do
      nextTok
      m <- parseMethodTail e
      postfixLoopWithTrailingBlockS steal m
    TPunct '{'
      | steal -> do
          bs <- getToks
          case bs of
            (Tok (TPunct '{') _ _ _ _ : Tok (TPunct '}') _ _ _ _ : _) -> return e
            _ -> do
              mb <- attempt parseBlockExpr
              case mb of
                Just b -> postfixLoopS steal (ECall e [b])
                Nothing -> return e
    _ -> return e

postfixLoopWithTrailingBlockS :: Bool -> Expr -> Parser Expr
postfixLoopWithTrailingBlockS steal e = do
  t <- peekTok
  case tKind t of
    TPunct '{' -> do
      mb <- attempt parseBlockExpr
      case mb of
        Just b -> case e of
                    EMethod recv name args -> postfixLoopS steal (EMethod recv name (args ++ [b]))
                    _ -> postfixLoopS steal (ECall e [b])
        Nothing -> postfixLoopS steal e
    _ -> postfixLoopS steal e

parseMethodTail :: Expr -> Parser Expr
parseMethodTail recv = do
  t <- peekTok
  name <- case tKind t of
            TIdent n -> nextTok >> return n
            TOp op -> nextTok >> return op
            _ -> failP "expected method name"
  isParen <- atPunct '('
  if isParen
    then do
      args <- parseParenArgs
      return (EMethod recv name args)
    else do
      canArg <- canStartMethodArg
      if canArg
        then do
          args <- parseMethodArgs
          return (EMethod recv name args)
        else return (EMethod recv name [])

parseMethodArgs :: Parser [Expr]
parseMethodArgs = do
  a <- parsePostfixExpr
  hasComma <- eatPunct ','
  if hasComma
    then do
      skipNL
      rest <- parseMethodArgs
      return (a : rest)
    else return [a]

parseParenArgs :: Parser [Expr]
parseParenArgs = do
  expectPunct '('
  skipNL
  isEmpty <- atPunct ')'
  if isEmpty
    then nextTok >> return []
    else do
      args <- parseArgList
      skipNL
      expectPunct ')'
      return args
  where
    parseArgList = do
      a <- parseExpr
      hasComma <- eatPunct ','
      if hasComma
        then do
          skipNL
          rest <- parseArgList
          return (a : rest)
        else return [a]

parseBlockExpr :: Parser Expr
parseBlockExpr = do
  dict <- looksLikeDict
  lab <- looksLikeLabelDict
  if dict || lab
    then failP "not a block"
    else do
      expectPunct '{'
      skipSeps
      pats <- parseBlockParams
      body <- parseSeqUntil [] ['}']
      expectPunct '}'
      return (ELambda pats (seqExpr body))

parseBlockParams :: Parser [Pattern]
parseBlockParams = do
  isBar <- atOp "|"
  if isBar
    then do
      nextTok
      pats <- goPats []
      expectOp "|"
      return pats
    else do
      saved <- getToks
      mp <- attempt (do
                       p <- parsePattern
                       isArrow <- atOp "->"
                       if isArrow then nextTok >> return p else failP "no arrow")
      case mp of
        Just p -> return [p]
        Nothing -> setToks saved >> return []
  where
    goPats acc = do
      isBar <- atOp "|"
      if isBar
        then return (reverse acc)
        else do
          p <- parsePattern
          hasComma <- eatPunct ','
          if hasComma
            then do
              skipNL
              goPats (p : acc)
            else goPats (p : acc)

looksLikeDict :: Parser Bool
looksLikeDict = do
  toks <- getToks
  case toks of
    (t0 : t1 : _) | tKind t0 == TPunct '{' -> return (scanDictTail (drop 1 toks) 0)
    _ -> return False
  where
    scanDictTail [] _ = False
    scanDictTail (t : rest) depth =
      case tKind t of
        TPunct '{' -> scanDictTail rest (depth + 1)
        TPunct '}' -> if depth == 0 then False else scanDictTail rest (depth - 1)
        TPunct ',' -> if depth == 0 then False else scanDictTail rest depth
        TPunct '[' -> scanDictTail rest (depth + 1)
        TPunct ']' -> scanDictTail rest (max 0 (depth - 1))
        TPunct '(' -> scanDictTail rest (depth + 1)
        TPunct ')' -> scanDictTail rest (max 0 (depth - 1))
        TOp "=>" -> depth == 0
        TPunct ':' -> False
        _ -> scanDictTail rest depth

labelKeyAhead :: Parser Bool
labelKeyAhead = do
  toks <- getToks
  case toks of
    (t0 : t1 : _) -> return (isLabelPair t0 t1)
    _ -> return False

looksLikeLabelDict :: Parser Bool
looksLikeLabelDict = do
  toks <- getToks
  case toks of
    (t0 : t1 : t2 : _)
      | tKind t0 == TPunct '{' -> return (isLabelPair t1 t2)
    _ -> return False

isLabelPair :: Tok -> Tok -> Bool
isLabelPair t0 t1 =
  case (tKind t0, tKind t1) of
    (TIdent _, TPunct ':') -> True
    (TStr _, TPunct ':') -> True
    _ -> False

parseAtom :: Parser Expr
parseAtom = do
  t <- peekTok
  case tKind t of
    TInt n -> nextTok >> return (ELit (LInt n))
    TFloat d -> nextTok >> return (ELit (LFloat d))
    TStr parts -> do
      nextTok
      parsedParts <- mapM partExpr parts
      return (strExpr parsedParts)
    TSym n -> nextTok >> return (ELit (LSym n))
    TGlobal n -> nextTok >> return (EGlobal n)
    TOp "\\" -> parseLambdaExpr
    TPunct '(' -> parseParenAtom
    TPunct '[' -> parseListAtom
    TPunct '{' -> parseBraceAtom
    TIdent n -> do
      nextTok
      case n of
        "true" -> return (ELit (LBool True))
        "True" -> return (ELit (LBool True))
        "false" -> return (ELit (LBool False))
        "False" -> return (ELit (LBool False))
        "nil" -> return (ELit LNil)
        "null" -> return (ELit LNil)
        "otherwise" -> return (ELit (LBool True))
        _
          | isStopIdent n -> failP ("unexpected keyword '" ++ n ++ "'")
          | otherwise -> return (EVar n)
    TUpper n -> nextTok >> return (EVar n)
    TDot _ -> failP "unexpected '.'"
    _ -> failP "expected expression"

partExpr :: StrPart -> Parser (Either String Expr)
partExpr (SLit s) = return (Left s)
partExpr (SInterp src) = do
  e <- parseInterpSource src
  return (Right e)

strExpr :: [Either String Expr] -> Expr
strExpr parts
  | all isLeft parts = ELit (LStr (concatMap eitherLeft parts))
  | otherwise = EInterp parts
  where
    isLeft (Left _) = True
    isLeft _ = False
    eitherLeft (Left s) = s
    eitherLeft _ = ""

parseInterpSource :: String -> Parser Expr
parseInterpSource src =
  case lexAll src of
    Left e -> failP e
    Right toks ->
      case runP interpParser toks of
        Left e -> failP e
        Right (e, _) -> return e
  where
    interpParser = do
      skipNL
      e <- parseExpr
      skipNL
      return e

parseParenAtom :: Parser Expr
parseParenAtom = do
  expectPunct '('
  skipNL
  t <- peekTok
  case tKind t of
    TOp op -> do
      saved <- getToks
      nextTok
      ok <- eatPunct ')'
      if ok
        then return (EVar op)
        else setToks saved >> parseParenSeq
    TPunct ')' -> nextTok >> return (ELit LNil)
    _ -> parseParenSeq
  where
    parseParenSeq = do
      stmts <- parseSeqUntil [] [')']
      expectPunct ')'
      return (seqExpr stmts)

parseListAtom :: Parser Expr
parseListAtom = do
  expectPunct '['
  skipSeps
  isEmpty <- atPunct ']'
  if isEmpty
    then nextTok >> return (EList [])
    else do
      first <- parseExpr
      isPipe <- atOp "|"
      isClose <- atPunct ']'
      if isPipe
        then do
          nextTok
          skipNL
          gens <- parseGens
          skipNL
          expectPunct ']'
          return (EComp first gens)
        else if isClose && isRangeExpr first
          then do
            nextTok
            return first
          else do
            elems <- listRest [first]
            expectPunct ']'
            return (EList elems)
  where
    isRangeExpr (ERange _ _ _) = True
    isRangeExpr _ = False
    listRest acc = do
      skipNL
      hasComma <- eatPunct ','
      if hasComma
        then do
          skipNL
          isEnd <- atPunct ']'
          if isEnd
            then return (reverse acc)
            else do
              e <- parseExpr
              listRest (e : acc)
        else return (reverse acc)
    parseGens = parseCompGens

parseCompGens :: Parser [Gen]
parseCompGens = go []
  where
    go acc = do
      skipNL
      isEnd <- compEnd
      if isEnd
        then return (reverse acc)
        else do
          saved <- getToks
          mg <- attempt parseGenBind
          gen <- case mg of
                   Just g -> return g
                   Nothing -> do
                     setToks saved
                     ge <- parseExpr
                     return (GenGuard ge)
          hasComma <- eatPunct ','
          if hasComma
            then do
              skipNL
              go (gen : acc)
            else go (gen : acc)
    compEnd = do
      a <- atPunct ']'
      b <- atPunct '}'
      return (a || b)
    parseGenBind = do
      pat <- parsePattern
      ok <- eatOp "<-"
      if not ok
        then failP "not a generator"
        else do
          skipNL
          src <- parseExpr
          return (GenBind pat (ECall (EVar "items") [src]))

parseBraceAtom :: Parser Expr
parseBraceAtom = do
  toks <- getToks
  case toks of
    (Tok (TPunct '{') _ _ _ _ : Tok (TPunct '}') _ _ _ _ : _) -> do
      _ <- nextTok
      _ <- nextTok
      return (EDict [])
    _ -> parseBraceAtomGo

parseBraceAtomGo :: Parser Expr
parseBraceAtomGo = do
  isUpdate <- looksLikeRecordUpdate
  if isUpdate
    then parseRecordUpdate
    else do
      mComp <- attempt parseDictComp
      case mComp of
        Just comp -> return comp
        Nothing -> do
          dict <- looksLikeDict
          lab <- looksLikeLabelDict
          if dict || lab
            then parseDict
            else parseBlockExpr

parseDictComp :: Parser Expr
parseDictComp = do
  expectPunct '{'
  skipNL
  k <- parseExpr
  expectOp "=>"
  skipNL
  v <- parseExpr
  expectOp "|"
  skipNL
  gens <- parseCompGens
  skipNL
  expectPunct '}'
  return (ECall (EVar "dict_from") [EComp (EList [k, v]) gens])

looksLikeRecordUpdate :: Parser Bool
looksLikeRecordUpdate = do
  toks <- getToks
  case toks of
    (t0 : t1 : _) -> return (tKind t0 == TPunct '{' && tKind t1 == TOp "..")
    _ -> return False

parseRecordUpdate :: Parser Expr
parseRecordUpdate = do
  expectPunct '{'
  skipNL
  expectOp ".."
  base <- parsePostfixExpr
  skipNL
  fields <- updateFields []
  expectPunct '}'
  return (foldl (\ acc (k, v) -> EStructuralUpdate acc k v) base (reverse fields))
  where
    updateFields acc = do
      hasComma <- eatPunct ','
      if hasComma
        then do
          skipNL
          isEnd <- atPunct '}'
          if isEnd
            then return acc
            else do
              lab <- labelKeyAhead
              if lab
                then do
                  kt <- nextTok
                  let ks = case tKind kt of
                             TIdent n -> n
                             _ -> ""
                  expectPunct ':'
                  skipNL
                  v <- parseExpr
                  updateFields ((ks, v) : acc)
                else failP "expected field label in record update"
        else return acc

parseDict :: Parser Expr
parseDict = do
  expectPunct '{'
  skipNL
  isEmpty <- atPunct '}'
  if isEmpty
    then nextTok >> return (EDict [])
    else do
      entries <- parseEntries []
      skipNL
      expectPunct '}'
      return (EDict entries)
  where
    parseEntries acc = do
      skipNL
      isEnd <- atPunct '}'
      if isEnd
        then return (reverse acc)
        else do
          entry <- parseEntry
          hasComma <- eatPunct ','
          if hasComma
            then parseEntries (entry : acc)
            else return (reverse (entry : acc))
    parseEntry = do
      labKey <- labelKeyAhead
      if labKey
        then do
          kt <- nextTok
          let ks = case tKind kt of
                     TIdent n -> n
                     TStr ps -> concatMap partText ps
                     _ -> ""
          expectPunct ':'
          skipNL
          v <- parseExpr
          return (ELit (LSym ks), v)
        else do
          k <- parseExpr
          hasArrow <- eatOp "=>"
          if hasArrow
            then do
              skipNL
              v <- parseExpr
              return (k, v)
            else do
              hasColon <- eatPunct ':'
              if hasColon
                then do
                  skipNL
                  v <- parseExpr
                  return (k, v)
                else failP "expected '=>' in dict entry"
    partText (SLit s) = s
    partText (SInterp _) = ""

parsePattern :: Parser Pattern
parsePattern = do
  p <- parsePatternPrimary
  isColon <- atPunct ':'
  if isColon
    then do
      nextTok
      rest <- parsePattern
      return (PConsPat p rest)
    else return p

parsePatternPrimary :: Parser Pattern
parsePatternPrimary = do
  t <- peekTok
  case tKind t of
    TOp "-" -> do
      nextTok
      n <- nextTok
      case tKind n of
        TInt v -> return (PLit (LInt (negate v)))
        TFloat v -> return (PLit (LFloat (negate v)))
        _ -> failP "expected number after '-' in pattern"
    TInt v -> nextTok >> return (PLit (LInt v))
    TFloat v -> nextTok >> return (PLit (LFloat v))
    TStr parts -> do
      nextTok
      case parts of
        [SLit s] -> return (PLit (LStr s))
        [] -> return (PLit (LStr ""))
        _ -> failP "interpolation not allowed in pattern"
    TSym v -> nextTok >> return (PLit (LSym v))
    TIdent n ->
      case n of
        "_" -> nextTok >> return PWild
        "true" -> nextTok >> return (PLit (LBool True))
        "True" -> nextTok >> return (PLit (LBool True))
        "false" -> nextTok >> return (PLit (LBool False))
        "False" -> nextTok >> return (PLit (LBool False))
        "nil" -> nextTok >> return (PLit LNil)
        "null" -> nextTok >> return (PLit LNil)
        _
          | isStopIdent n -> failP ("unexpected keyword '" ++ n ++ "' in pattern")
          | otherwise -> nextTok >> return (PVar n)
    TPunct '[' -> do
      nextTok
      skipNL
      isEmpty <- atPunct ']'
      if isEmpty
        then nextTok >> return (PListPat [])
        else do
          ps <- parsePatList []
          expectPunct ']'
          return (PListPat ps)
    TPunct '(' -> do
      nextTok
      skipNL
      p <- parsePattern
      skipNL
      expectPunct ')'
      return p
    TOp ".." -> do
      nextTok
      isEnd <- atPunct ']'
      if isEnd
        then return (PRestPat PWild)
        else PRestPat <$> parsePatternPrimary
    TOp "..." -> do
      nextTok
      isEnd <- atPunct ']'
      if isEnd
        then return (PRestPat PWild)
        else PRestPat <$> parsePatternPrimary
    _ -> failP "expected pattern"
  where
    parsePatList acc = do
      p <- parsePattern
      hasComma <- eatPunct ','
      if hasComma
        then do
          skipNL
          parsePatList (p : acc)
        else return (reverse (p : acc))
