module Fuzz.Gen
  ( Program(..)
  , Top(..)
  , Stmt(..)
  , Expr(..)
  , Bnd(..)
  , Ty(..)
  , FuncInfo(..)
  , generate
  , renderProgram
  , stepMix
  ) where

import Data.Bits (shiftR, xor)
import Data.List (intercalate)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Word (Word64)

data Ty = TInt | TFloat | TStr | TBool | TNil | TList | TDict | TAny
  deriving (Eq, Show)

data Bnd = Bnd String Integer
  deriving (Show)

data Expr
  = EInt Integer
  | EFloat String
  | EBool Bool
  | ENil
  | EStr String
  | EVar String
  | EBin String Expr Expr
  | ENeg Expr
  | ECall String [Expr]
  | EList [Expr]
  | EDict [(String, Expr)]
  | EIndex Expr Expr
  | EComp Expr [Bnd] (Maybe Expr)
  | EIf Expr Expr Expr
  deriving (Show)

data Stmt
  = SBind String Expr
  | SPuts Expr
  | SExpr Expr
  | SIf Expr [Stmt] [Stmt]
  deriving (Show)

data Top
  = TFun String [String] Expr
  | TDef String [String] [Stmt]
  | TStmt Stmt
  deriving (Show)

newtype Program = Program [Top]
  deriving (Show)

data FuncInfo = FuncInfo String [Ty] (Maybe Ty) (Maybe Integer)

stepMix :: Word64 -> (Word64, Word64)
stepMix s =
  let s1 = s + 0x9e3779b97f4a7c15
      a = (s1 `xor` (s1 `shiftR` 30)) * 0xbf58476d1ce4e5b9
      b = (a `xor` (a `shiftR` 27)) * 0x94d049bb133111eb
      z = b `xor` (b `shiftR` 31)
  in (z, s1)

data Ctx = Ctx
  { cSt :: Word64
  , cVar :: Int
  , cEnv :: [(String, Ty)]
  , cFuncs :: [FuncInfo]
  }

newtype G a = G { unG :: Ctx -> (a, Ctx) }

instance Functor G where
  fmap f (G g) = G $ \c -> let (a, c1) = g c in (f a, c1)

instance Applicative G where
  pure a = G $ \c -> (a, c)
  G f <*> G x = G $ \c -> let (fn, c1) = f c; (a, c2) = x c1 in (fn a, c2)

instance Monad G where
  return = pure
  G x >>= f = G $ \c -> let (a, c1) = x c in unG (f a) c1

ask :: G Ctx
ask = G $ \c -> (c, c)

asks :: (Ctx -> a) -> G a
asks f = G $ \c -> (f c, c)

localEnv :: [(String, Ty)] -> G a -> G a
localEnv env (G g) = G $ \c ->
  let old = cEnv c
      (a, c1) = g c { cEnv = env }
  in (a, c1 { cEnv = old })

addEnv :: String -> Ty -> G ()
addEnv v t = G $ \c -> ((), c { cEnv = (v, t) : cEnv c })

addFun :: FuncInfo -> G ()
addFun f = G $ \c -> ((), c { cFuncs = cFuncs c ++ [f] })

nextR :: G Word64
nextR = G $ \c -> let (w, s) = stepMix (cSt c) in (w, c { cSt = s })

randR :: Integer -> Integer -> G Integer
randR lo hi = do
  w <- nextR
  let span64 = hi - lo + 1
  return (lo + fromIntegral (w `mod` fromIntegral span64))

freshName :: String -> G String
freshName p = G $ \c -> let n = cVar c in (p ++ show n, c { cVar = n + 1 })

pickG :: a -> [a] -> G a
pickG dflt xs = do
  let n = length xs
  if n <= 0
    then return dflt
    else do
      w <- nextR
      let idx = fromIntegral (w `mod` fromIntegral (fromIntegral n :: Word64)) :: Int
      return (fromMaybe dflt (listToMaybe (drop idx xs)))

randTy :: G Ty
randTy = do
  k <- randR 0 5
  return (tyAt k)

tyAt :: Integer -> Ty
tyAt k = case k of
  0 -> TInt
  1 -> TInt
  2 -> TFloat
  3 -> TStr
  4 -> TBool
  5 -> TList
  _ -> TDict

strAlpha :: String
strAlpha =
  "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789 .,:;!?_-+=*/()[]<>"

pickChar :: G Char
pickChar = do
  w <- nextR
  let idx = fromIntegral (w `mod` fromIntegral (fromIntegral (length strAlpha) :: Word64)) :: Int
  return (fromMaybe 'a' (listToMaybe (drop idx strAlpha)))

genStrContent :: G String
genStrContent = do
  len <- randR 1 14
  chars <- mapM (const pickChar) [1 .. len]
  esc <- randR 0 6
  let extra = if esc == 0 then "\\\"x" else ""
  return (chars ++ extra)

genFloatText :: G String
genFloatText = do
  neg <- randR 0 2
  ip <- randR 0 999
  fp <- pickG "5"
    [ "5", "25", "75", "125", "375", "0625"
    , "1", "2", "3", "4", "6", "7", "8", "9"
    , "05", "15", "35", "55", "95"
    ]
  return ((if neg == 0 then "" else "-") ++ show ip ++ "." ++ fp)

genIntLit :: G Expr
genIntLit = do
  k <- randR 0 9
  neg <- randR 0 3
  mag <- case k of
    0 -> randR 0 20
    1 -> randR 0 99
    2 -> randR 0 999
    3 -> randR 0 9999
    4 -> randR 0 999999
    5 -> randR 0 999999
    6 -> randR 0 999999
    7 -> randR 0 999999
    8 -> randR 1000000 2147483647
    _ -> randR 0 20
  return (EInt (if neg == 0 then mag else negate mag))

nonZeroInts :: [Integer]
nonZeroInts =
  [ 1, 2, 3, 4, 5, 7, 8, 9, 10, 12, 16, 25, 99, 1000
  , -1, -2, -3, -5, -7, -9, -12, -99
  ]

genExpr :: Int -> G Expr
genExpr d
  | d <= 0 = genAtom
  | otherwise = do
      k <- randR 0 99
      if k < 24
        then genArith (d - 1)
        else if k < 31
          then genDiv (d - 1)
          else if k < 43
            then genCmp (d - 1)
            else if k < 49
              then genConcat (d - 1)
              else if k < 53
                then genNeg (d - 1)
                else if k < 57
                  then genIfE (d - 1)
                  else if k < 70
                    then genCallAny (d - 1)
                    else if k < 76
                      then genList (d - 1)
                      else if k < 80
                        then genDict (d - 1)
                        else if k < 86
                          then genComp (d - 1)
                          else if k < 92
                            then genIndex (d - 1)
                            else genAtom

genArith :: Int -> G Expr
genArith d = do
  op <- pickG "+" ["+", "-", "*"]
  fl <- randR 0 1
  a <- genExprT (d - 1) (if fl == 0 then TInt else TFloat)
  b <- genExprT (d - 1) (if fl == 0 then TInt else TFloat)
  return (EBin op a b)

genDiv :: Int -> G Expr
genDiv d = do
  op <- pickG "/" ["/", "%"]
  fl <- randR 0 1
  if fl == 0
    then do
      a <- genExprT (d - 1) TInt
      b <- pickG 1 nonZeroInts
      return (EBin op a (EInt b))
    else do
      a <- genExprT (d - 1) TFloat
      t <- genFloatText
      return (EBin op a (EFloat t))

genCmp :: Int -> G Expr
genCmp d = do
  op <- pickG "==" ["==", "!=", "<", ">", "<=", ">="]
  if op == "==" || op == "!="
    then do
      t <- pickG TInt [TInt, TFloat, TStr, TBool, TNil, TList]
      a <- genExprT (d - 1) t
      b <- genExprT (d - 1) t
      return (EBin op a b)
    else do
      t <- pickG TInt [TInt, TFloat]
      a <- genExprT (d - 1) t
      b <- genExprT (d - 1) t
      return (EBin op a b)

genConcat :: Int -> G Expr
genConcat d = do
  t <- pickG TInt [TStr, TList]
  a <- genExprT (d - 1) t
  b <- genExprT (d - 1) t
  return (EBin "++" a b)

genNeg :: Int -> G Expr
genNeg d = do
  t <- pickG TInt [TInt, TFloat]
  e <- genExprT (d - 1) t
  return (ENeg e)

genIfE :: Int -> G Expr
genIfE d = do
  c <- genExprT (d - 1) TBool
  t <- pickG TInt [TInt, TFloat, TStr, TBool, TList]
  a <- genExprT (d - 1) t
  b <- genExprT (d - 1) t
  return (EIf c a b)

genCallAny :: Int -> G Expr
genCallAny d = do
  fs <- asks cFuncs
  if null fs
    then genIntLit
    else do
      f <- pickG (FuncInfo "" [] Nothing Nothing) fs
      genCallWith f (max 0 (d - 1))

genCallWith :: FuncInfo -> Int -> G Expr
genCallWith (FuncInfo nm pts _ bound) d = do
  args <- case bound of
    Just m -> do
      a <- randR 0 m
      return [EInt a]
    Nothing -> mapM (const (genExprT d TAny)) pts
  return (ECall nm args)

genList :: Int -> G Expr
genList d = do
  n <- randR 0 4
  elems <- mapM (const (genExpr (max 0 (d - 1)))) [1 .. n]
  return (EList elems)

genDict :: Int -> G Expr
genDict d = do
  n <- randR 1 3
  kvs <- mapM (\j -> do
    v <- genExpr (max 0 (d - 1))
    return ("k" ++ show j, v)) [1 .. n]
  return (EDict kvs)

genComp :: Int -> G Expr
genComp d = do
  ng <- randR 1 2
  vars <- mapM (const (freshName "c")) [1 .. ng]
  ks <- mapM (const (randR 1 6)) [1 .. ng]
  outer <- asks cEnv
  body <- localEnv (zip vars (repeat TInt) ++ outer) (genExpr (max 0 (d - 1)))
  useG <- randR 0 1
  g <- case vars of
    (v:_) | useG /= 0 -> do
      kind <- randR 0 2
      return (Just (case kind of
        0 -> EBin "==" (EBin "%" (EVar v) (EInt 2)) (EInt 0)
        1 -> EBin ">" (EVar v) (EInt 1)
        _ -> EBin "<" (EVar v) (EInt 4)))
    _ -> return Nothing
  return (EComp body (zipWith Bnd vars ks) g)

genIndex :: Int -> G Expr
genIndex d = do
  k <- randR 0 2
  if k == 0
    then do
      n <- randR 1 4
      elems <- mapM (const (genExpr (max 0 (d - 1)))) [1 .. n]
      idx <- randR 0 (n - 1)
      return (EIndex (EList elems) (EInt idx))
    else if k == 1
      then do
        s <- genStrContent
        idx <- randR 0 (fromIntegral (length s) - 1)
        return (EIndex (EStr s) (EInt idx))
      else do
        n <- randR 1 3
        kvs <- mapM (\j -> do
          v <- genExpr (max 0 (d - 1))
          return ("k" ++ show j, v)) [1 .. n]
        j <- randR 1 n
        return (EIndex (EDict kvs) (EStr ("k" ++ show j)))

genAtom :: G Expr
genAtom = do
  k <- randR 0 99
  if k < 18
    then genIntLit
    else if k < 28
      then do s <- genStrContent; return (EStr s)
      else if k < 36
        then do t <- genFloatText; return (EFloat t)
        else if k < 42
          then do b <- randR 0 1; return (EBool (b == 0))
          else if k < 46
            then return ENil
            else if k < 68
              then genVarRef
              else if k < 78
                then genCallAny 0
                else if k < 84
                  then genList 0
                  else if k < 88
                    then genDict 0
                    else if k < 93
                      then genComp 0
                      else if k < 97
                        then genIndex 0
                        else genIntLit

genVarRef :: G Expr
genVarRef = do
  env <- asks cEnv
  if null env
    then genIntLit
    else do
      (v, _) <- pickG ("", TInt) env
      return (EVar v)

genExprT :: Int -> Ty -> G Expr
genExprT d ty
  | d <= 0 = fallbackLit ty
  | otherwise = do
      k <- randR 0 99
      if k < 18
        then do
          env <- asks cEnv
          let vs = [v | (v, t) <- env, t == ty]
          if null vs
            then genExprTCore (d - 1) ty
            else do v <- pickG "" vs; return (EVar v)
        else if k < 30
          then do
            fs <- asks cFuncs
            let fs2 = [f | f <- fs, funRet f == Just ty]
            if null fs2
              then genExprTCore (d - 1) ty
              else do f <- pickG (FuncInfo "" [] Nothing Nothing) fs2
                      genCallWith f (max 0 (d - 1))
          else genExprTCore (d - 1) ty

funRet :: FuncInfo -> Maybe Ty
funRet (FuncInfo _ _ r _) = r

genExprTCore :: Int -> Ty -> G Expr
genExprTCore d ty = do
  k <- randR 0 9
  if k <= 4
    then fallbackLit ty
    else if k == 5
      then case ty of
        TInt -> genArithIntRes d
        TFloat -> genArithFloatRes d
        _ -> fallbackLit ty
      else if k == 6
        then case ty of
          TInt -> genDivIntRes d
          TFloat -> genDivFloatRes d
          _ -> fallbackLit ty
        else if k == 7
          then case ty of
            TStr -> genConcatT d TStr
            TList -> genConcatT d TList
            _ -> fallbackLit ty
          else if k == 8
            then case ty of
              TBool -> genCmpT d
              _ -> fallbackLit ty
            else callOrLit d ty

genArithIntRes :: Int -> G Expr
genArithIntRes d = do
  op <- pickG "+" ["+", "-", "*"]
  a <- genExprT (d - 1) TInt
  b <- genExprT (d - 1) TInt
  return (EBin op a b)

genArithFloatRes :: Int -> G Expr
genArithFloatRes d = do
  op <- pickG "+" ["+", "-", "*"]
  a <- genExprT (d - 1) TFloat
  b <- genExprT (d - 1) TFloat
  return (EBin op a b)

genDivIntRes :: Int -> G Expr
genDivIntRes d = do
  op <- pickG "/" ["/", "%"]
  a <- genExprT (d - 1) TInt
  b <- pickG 1 nonZeroInts
  return (EBin op a (EInt b))

genDivFloatRes :: Int -> G Expr
genDivFloatRes d = do
  op <- pickG "/" ["/", "%"]
  a <- genExprT (d - 1) TFloat
  t <- genFloatText
  return (EBin op a (EFloat t))

genConcatT :: Int -> Ty -> G Expr
genConcatT d t = do
  a <- genExprT (d - 1) t
  b <- genExprT (d - 1) t
  return (EBin "++" a b)

genCmpT :: Int -> G Expr
genCmpT d = do
  op <- pickG "==" ["==", "!=", "<", ">", "<=", ">="]
  if op == "==" || op == "!="
    then do
      t <- pickG TInt [TInt, TFloat, TStr, TBool, TList]
      a <- genExprT (d - 1) t
      b <- genExprT (d - 1) t
      return (EBin op a b)
    else do
      t <- pickG TInt [TInt, TFloat]
      a <- genExprT (d - 1) t
      b <- genExprT (d - 1) t
      return (EBin op a b)

callOrLit :: Int -> Ty -> G Expr
callOrLit d ty = do
  fs <- asks cFuncs
  let fs2 = [f | f <- fs, funRet f == Just ty]
  if null fs2
    then fallbackLit ty
    else do
      f <- pickG (FuncInfo "" [] Nothing Nothing) fs2
      genCallWith f (max 0 (d - 1))

fallbackLit :: Ty -> G Expr
fallbackLit ty = case ty of
  TInt -> genIntLit
  TFloat -> do t <- genFloatText; return (EFloat t)
  TStr -> do s <- genStrContent; return (EStr s)
  TBool -> do b <- randR 0 1; return (EBool (b == 0))
  TNil -> return ENil
  TList -> return (EList [])
  TDict -> return (EDict [("k", EInt 1)])
  TAny -> genIntLit

genFunc :: Int -> G Top
genFunc i = do
  k <- randR 0 2
  if k == 0
    then genTemplate i
    else if k == 1
      then genSingle i
      else genDefForm i

genTemplate :: Int -> G Top
genTemplate i = do
  t <- pickG "fact" ["fact", "sum", "fib"]
  let nm = "rf" ++ show i
      body = case t of
        "sum" ->
          EIf (EBin "<=" (EVar "n") (EInt 0)) (EInt 0)
              (EBin "+" (EVar "n") (ECall nm [EBin "-" (EVar "n") (EInt 1)]))
        "fib" ->
          EIf (EBin "<" (EVar "n") (EInt 2)) (EVar "n")
              (EBin "+" (ECall nm [EBin "-" (EVar "n") (EInt 1)])
                      (ECall nm [EBin "-" (EVar "n") (EInt 2)]))
        _ ->
          EIf (EBin "<=" (EVar "n") (EInt 1)) (EInt 1)
              (EBin "*" (EVar "n") (ECall nm [EBin "-" (EVar "n") (EInt 1)]))
  addFun (FuncInfo nm [TInt] (Just TInt) (Just 12))
  return (TFun nm ["n"] body)

genSingle :: Int -> G Top
genSingle i = do
  let nm = "f" ++ show i
  np <- randR 1 2
  pts <- mapM (\_ -> do
    t <- randTy
    p <- freshName "p"
    return (p, t)) [1 .. np]
  rt <- randTy
  body <- localEnv pts (genExprT 3 rt)
  addFun (FuncInfo nm (map snd pts) (Just rt) Nothing)
  return (TFun nm (map fst pts) body)

genDefForm :: Int -> G Top
genDefForm i = do
  let nm = "f" ++ show i
  np <- randR 1 2
  pts <- mapM (\_ -> do
    t <- randTy
    p <- freshName "p"
    return (p, t)) [1 .. np]
  nb <- randR 1 3
  (body, locals) <- localEnv pts (genStmtsTracked nb)
  rt <- randTy
  fin <- localEnv (pts ++ locals) (genExprT 3 rt)
  addFun (FuncInfo nm (map snd pts) (Just rt) Nothing)
  return (TDef nm (map fst pts) (body ++ [SExpr fin]))

genStmts :: Integer -> G [Stmt]
genStmts n = fmap fst (genStmtsTracked n)

genStmtsTracked :: Integer -> G ([Stmt], [(String, Ty)])
genStmtsTracked n
  | n <= 0 = return ([], [])
  | otherwise = do
      k <- randR 0 99
      r <- if k < 34
        then genBindS
        else if k < 66
          then do e <- genExpr 3; return ([SPuts e], [])
          else if k < 78
            then genAssignS
            else if k < 91
              then genIfS
              else genDivZeroS
      let (s, d) = r
      (ss, dd) <- genStmtsTracked (n - 1)
      return (s ++ ss, d ++ dd)

genBindS :: G ([Stmt], [(String, Ty)])
genBindS = do
  v <- freshName "v"
  t <- randTy
  e <- genExprT 4 t
  addEnv v t
  return ([SBind v e], [(v, t)])

genAssignS :: G ([Stmt], [(String, Ty)])
genAssignS = do
  env <- asks cEnv
  if null env
    then genBindS
    else do
      (v, t) <- pickG ("", TInt) env
      e <- genExprT 3 t
      return ([SBind v e], [])

genIfS :: G ([Stmt], [(String, Ty)])
genIfS = do
  c <- genExprT 3 TBool
  b1 <- genBranch
  b2 <- genBranch
  return ([SIf c b1 b2], [])

genBranch :: G [Stmt]
genBranch = do
  outer <- asks cEnv
  nb <- randR 1 2
  localEnv outer (genStmts nb)

genDivZeroS :: G ([Stmt], [(String, Ty)])
genDivZeroS = do
  z <- freshName "z"
  e <- genExprT 2 TInt
  return ([SBind z (EInt 0), SPuts (EBin "/" e (EVar z))], [])

generate :: Word64 -> Program
generate seed = fst (unG genAll (Ctx seed 0 [] []))

genAll :: G Program
genAll = do
  nf <- randR 0 2
  fts <- mapM (genFunc . fromIntegral) [0 .. nf - 1]
  ns <- randR 3 16
  stmts <- genStmts ns
  return (Program (fts ++ map TStmt stmts))

renderProgram :: Program -> String
renderProgram (Program ts) = intercalate "\n" (map renderTop ts) ++ "\n"

renderTop :: Top -> String
renderTop (TFun f ps e) = f ++ " " ++ unwords ps ++ " = " ++ renderExpr e
renderTop (TDef f ps body) =
  "def " ++ f ++ "(" ++ intercalate ", " ps ++ ")\n"
  ++ intercalate "\n" (indentAll (concatMap renderStmtLines body)) ++ "\nend"
renderTop (TStmt s) = renderStmt s

renderStmtLines :: Stmt -> [String]
renderStmtLines (SIf c t e) =
  ("if " ++ renderExpr c)
  : indentAll (concatMap renderStmtLines t)
  ++ ["else"]
  ++ indentAll (concatMap renderStmtLines e)
  ++ ["end"]
renderStmtLines s = [renderStmtBase s]

renderStmt :: Stmt -> String
renderStmt s = intercalate "\n" (renderStmtLines s)

renderStmtBase :: Stmt -> String
renderStmtBase (SBind v e) = v ++ " = " ++ renderExpr e
renderStmtBase (SPuts e) = "puts " ++ renderExpr e
renderStmtBase (SExpr e) = renderExpr e
renderStmtBase (SIf c t e) = intercalate "\n" (renderStmtLines (SIf c t e))

indentAll :: [String] -> [String]
indentAll = map ("  " ++)

escapeStr :: String -> String
escapeStr [] = []
escapeStr ('"':r) = "\\\"" ++ escapeStr r
escapeStr ('\\':r) = "\\\\" ++ escapeStr r
escapeStr (c:r) = c : escapeStr r

renderExpr :: Expr -> String
renderExpr e = case e of
  EInt n -> if n < 0 then "(-" ++ show (negate n) ++ ")" else show n
  EFloat t -> case t of
    ('-':r) -> "(-" ++ r ++ ")"
    _ -> t
  EBool b -> if b then "true" else "false"
  ENil -> "nil"
  EStr s -> "\"" ++ escapeStr s ++ "\""
  EVar v -> v
  EBin op a b -> "(" ++ renderExpr a ++ " " ++ op ++ " " ++ renderExpr b ++ ")"
  ENeg x -> "(-" ++ renderExpr x ++ ")"
  ECall f args -> f ++ "(" ++ intercalate ", " (map renderExpr args) ++ ")"
  EList xs -> "[" ++ intercalate ", " (map renderExpr xs) ++ "]"
  EDict kvs ->
    "{" ++ intercalate ", "
      [("\"" ++ escapeStr k ++ "\"") ++ " => " ++ renderExpr v | (k, v) <- kvs]
      ++ "}"
  EIndex c i -> "(" ++ renderExpr c ++ ")[" ++ renderExpr i ++ "]"
  EComp b gs g ->
    "[" ++ renderExpr b ++ " | "
    ++ intercalate ", " [v ++ " <- 1.." ++ show k | Bnd v k <- gs]
    ++ maybe "" (\x -> ", " ++ renderExpr x) g
    ++ "]"
  EIf c a b ->
    "(if " ++ renderExpr c ++ " then " ++ renderExpr a ++ " else " ++ renderExpr b ++ ")"