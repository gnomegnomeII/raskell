module BackendLIR.BackendLIR where

import HIR.HIR
import AST.AST (Type (..), Effect (..), Lit (..))
import Data.List (intercalate, mapAccumL)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Int (Int64)
import Data.Word (Word64, Word32)
import Data.Bits (shiftR, shiftL, (.&.), (.|.))
import Data.Char (ord, chr, isAscii, isPrint, toLower, isSpace)
import Control.Monad.State (State, runState, gets, modify)

data LIRInstr
  = LIConst String Int64
  | LIFConst String Double
  | LIStr String String
  | LISym String String
  | LINil String
  | LIMove String String
  | LIAdd String String String
  | LISub String String String
  | LIMul String String String
  | LIDiv String String String
  | LIMod String String String
  | LINeg String String
  | LIEq String String String
  | LINEq String String String
  | LILt String String String
  | LIGt String String String
  | LILe String String String
  | LIGe String String String
  | LIAnd String String String
  | LIOr String String String
  | LINot String String
  | LIJmp String
  | LIJmpIf String String String
  | LILabel String
  | LICall String String [String]
  | LITailCall String [String]
  | LIRet String
  | LIAlloc String Int64
  | LIFree String
  | LILoad String String Int64
  | LIStore String Int64 String
  | LILoadIx String String String
  | LIStoreIx String String String
  | LILoadField String String String
  | LIStoreField String String String
  | LIRef String String
  | LIDeref String String
  | LIRegionEnter String
  | LIRegionExit String
  | LIStructNew String [String]
  | LIStructGet String String String
  | LIStructSet String String String
  | LIMakeClosure String String [String]
  | LIApplyClosure String String [String]
  | LIRange String String String Bool
  | LITrap String
  deriving (Show)

data LIRFunc = LIRFunc
  { lfName :: String
  , lfParams :: [String]
  , lfLocals :: [String]
  , lfBody :: [LIRInstr]
  } deriving (Show)

data LIRProg = LIRProg
  { lpFuncs :: [LIRFunc]
  , lpGlobals :: Map String Int64
  , lpStrings :: Map String String
  , lpEntry :: String
  } deriving (Show)

data AsmArch = AsmX64 | AsmAArch64 | AsmArm32 deriving (Show, Eq)

parseAsmArch :: String -> Maybe AsmArch
parseAsmArch s =
  let t = map toLower (trimSp s)
  in case t of
       "x64" -> Just AsmX64
       "x86_64" -> Just AsmX64
       "amd64" -> Just AsmX64
       "aarch64" -> Just AsmAArch64
       "arm64" -> Just AsmAArch64
       "arm" -> Just AsmArm32
       "arm32" -> Just AsmArm32
       _ -> Nothing
  where
    trimSp = dropWhile isSpace . trimEnd
    trimEnd = reverse . dropWhile isSpace . reverse

emitASM :: LIRProg -> String
emitASM = emitASMFor AsmX64

emitASMFor :: AsmArch -> LIRProg -> String
emitASMFor AsmX64 prog = emitX64 prog
emitASMFor AsmAArch64 prog = emitAArch64 prog
emitASMFor AsmArm32 prog = emitArm32 prog

unionsSet :: [Set String] -> Set String
unionsSet = foldr Set.union Set.empty

freeIn :: HIRExpr -> Set String
freeIn e = case e of
  HLit _ -> Set.empty
  HVar n _ -> Set.singleton n
  HGlobal _ _ -> Set.empty
  HList es _ -> unionsSet (map freeIn es)
  HDict kvs _ _ -> unionsSet (map (\(k, v) -> Set.union (freeIn k) (freeIn v)) kvs)
  HRecord fs _ -> unionsSet (map (freeIn . snd) fs)
  HRange a b _ _ -> Set.union (freeIn a) (freeIn b)
  HInterp ps _ -> unionsSet (map partFree ps)
  HLambda ps body _ _ -> Set.difference (freeIn body) (Set.fromList (map hpName ps))
  HCall f as _ _ -> unionsSet (map freeIn (f : as))
  HInfix _ a b _ -> Set.union (freeIn a) (freeIn b)
  HMethod r _ as _ _ -> unionsSet (map freeIn (r : as))
  HIndex a b _ -> Set.union (freeIn a) (freeIn b)
  HStoreIndex a b c _ -> unionsSet (map freeIn [a, b, c])
  HIf c a b _ -> unionsSet (map freeIn [c, a, b])
  HCase s alts _ ->
    Set.union (freeIn s)
      (unionsSet [Set.difference (unionFree g (freeIn body)) (patVars p) | (p, g, body) <- alts])
  HLet bs body _ -> letFree bs body
  HLetRec bs body _ -> letFree bs body
  HSeq es _ -> unionsSet (map freeIn es)
  HAssign n x _ -> Set.insert n (freeIn x)
  HVarDecl n _ x _ _ -> Set.insert n (freeIn x)
  HVarMut n _ x _ _ -> Set.insert n (freeIn x)
  HSet n x _ -> Set.insert n (freeIn x)
  HRef x _ -> freeIn x
  HDeref x _ -> freeIn x
  HRaw _ es _ -> unionsSet (map freeIn es)
  HRawBlock es _ -> unionsSet (map freeIn es)
  HTypeAs x _ -> freeIn x
  HTry x _ h _ -> Set.union (freeIn x) (freeIn h)
  HThrow x _ -> freeIn x
  HWith x _ _ -> freeIn x
  HStructuralAccess x _ _ -> freeIn x
  HStructuralUpdate x _ v _ -> Set.union (freeIn x) (freeIn v)
  HRegionEnter _ x _ -> freeIn x
  HRegionExit _ _ -> Set.empty
  HAlloc _ _ -> Set.empty
  HFree x _ -> freeIn x
  where
    partFree (Left _) = Set.empty
    partFree (Right x) = freeIn x
    unionFree Nothing s = s
    unionFree (Just g) s = Set.union s (freeIn g)
    letFree bs body =
      let bound = Set.fromList (map hbName bs)
          inner = unionsSet [Set.difference (bindFree b) bound | b <- bs]
      in Set.union inner (Set.difference (freeIn body) bound)
    bindFree b = Set.difference (freeIn (hbBody b)) (Set.fromList (map hpName (hbParams b)))

patVars :: HIRPat -> Set String
patVars p = case p of
  HPVar n -> Set.singleton n
  HPTypedVar n _ -> Set.singleton n
  HPWild -> Set.empty
  HPLit _ -> Set.empty
  HPListPat ps -> unionsSet (map patVars ps)
  HPConsPat a b -> Set.union (patVars a) (patVars b)
  HPRestPat a -> patVars a
  HPRecordPat fs -> unionsSet (map (patVars . snd) fs)

type LSt = (Int, Set String, Map String Int)

stCnt :: LSt -> Int
stCnt (n, _, _) = n

callSet :: LSt -> Set String
callSet (_, cs, _) = cs

arMap :: LSt -> Map String Int
arMap (_, _, am) = am

dedupNames :: [String] -> [String]
dedupNames = go Set.empty
  where
    go _ [] = []
    go seen (n : ns) =
      let (nm, seen') = freshOne n seen
      in nm : go seen' ns
    freshOne n seen
      | not (Set.member n seen) = (n, Set.insert n seen)
      | otherwise = pick 2
      where
        pick k =
          let cand = n ++ "_" ++ show k
          in if Set.member cand seen then pick (k + 1) else (cand, Set.insert cand seen)

dedupList :: [String] -> [String]
dedupList = go []
  where
    go _ [] = []
    go seen (x : xs)
      | x `elem` seen = go seen xs
      | otherwise = x : go (x : seen) xs

lowerHIR :: HIRProg -> LIRProg
lowerHIR tops =
  freshenProg (LIRProg
    { lpFuncs = bindFuncs ++ stmtFuncs ++ [mainFunc]
    , lpGlobals = Map.empty
    , lpStrings = Map.empty
    , lpEntry = "main"
    })
  where
    binds = [b | HTBind b <- tops]
    stmtEs = [e | HTStmt e <- tops]
    reserved = map (\n -> if n == "main" then "_user_main" else n) (map hbName binds)
    names = dedupNames reserved
    callables = Set.fromList names
    arityMap = foldl stepA Map.empty (zip names binds)
    stepA m (n, b)
      | Map.member n m = m
      | otherwise = Map.insert n (length (hbParams b)) m
    st0 = (0 :: Int, callables, arityMap)
    (st1, bindRes) = mapAccumL (\s (b, n) -> lowerBindTop s (b, n)) st0 (zip binds names)
    (_, stmtRes) = mapAccumL lowerStmtTop st1 stmtEs
    bindFuncs = concat bindRes
    stmtFuncs = concatMap stmtNested stmtRes
    stmtNested (f : rest) = rest
    stmtNested [] = []
    inlinedStmts = concatMap stmtInline stmtRes
    stmtInline (f : _) = stripTailRet (lfBody f)
    stmtInline [] = []
    stripTailRet b = case reverse b of
      (LIRet _ : rest) -> reverse rest
      _ -> b
    mainBody =
      inlinedStmts
        ++ [LIConst "_mz" 0, LIRet "_mz"]
    mainFunc = LIRFunc
      { lfName = "main"
      , lfParams = []
      , lfLocals = []
      , lfBody = mainBody
      }

lowerBindTop :: LSt -> (HIRBind, String) -> (LSt, [LIRFunc])
lowerBindTop st (b, fname) =
  let (bi, fbi, st1) = lowerExpr (hbBody b) "_r" st
      f = LIRFunc
        { lfName = fname
        , lfParams = map hpName (hbParams b)
        , lfLocals = []
        , lfBody = bi ++ [LIRet "_r"]
        }
  in (st1, f : fbi)

lowerStmtTop :: LSt -> HIRExpr -> (LSt, [LIRFunc])
lowerStmtTop st e =
  let n = stCnt st
      sname = "_stmt_" ++ show n
      st1 = (n + 1, callSet st, arMap st)
      (bi, fbi, st2) = lowerExpr e "_r" st1
      f = LIRFunc
        { lfName = sname
        , lfParams = []
        , lfLocals = []
        , lfBody = bi ++ [LIRet "_r"]
        }
  in (st2, f : fbi)

lowerExpr :: HIRExpr -> String -> LSt -> ([LIRInstr], [LIRFunc], LSt)
lowerExpr e dst st = case e of
  HLit (LInt n) -> ([LIConst dst n], [], st)
  HLit (LFloat d) -> ([LIFConst dst d], [], st)
  HLit (LStr s) -> ([LIStr dst s], [], st)
  HLit (LSym s) -> ([LISym dst s], [], st)
  HLit LNil -> ([LINil dst], [], st)
  HLit (LBool b) -> ([LIConst dst (if b then 1 else 0)], [], st)
  HVar n _ -> ([LIMove dst n], [], st)
  HGlobal n _ -> ([LIMove dst n], [], st)
  HList es _ ->
    let (ai, _, s1) = ([LIAlloc dst (fromIntegral (length es))], [], st)
        (bi, fbi, s2) = storeGo 0 es s1
    in (ai ++ bi, fbi, s2)
    where
      storeGo _ [] s = ([], [], s)
      storeGo i (x : xs) s =
        let (t, s1) = tmp s
            (xi, fxi, s2) = lowerExpr x t s1
            (yi, fyi, s3) = storeGo (i + 1) xs s2
        in (xi ++ [LIStore dst (fromIntegral i) t] ++ yi, fxi ++ fyi, s3)
  HDict kvs _ _ ->
    let (ai, _, s1) = ([LIAlloc dst (fromIntegral (2 * length kvs))], [], st)
        (bi, fbi, s2) = dictGo 0 kvs s1
    in (ai ++ bi, fbi, s2)
    where
      dictGo _ [] s = ([], [], s)
      dictGo i ((k, v) : rest) s =
        let (tk, s1) = tmp s
            (kv, fk, s2) = lowerExpr k tk s1
            (tv, s3) = tmp s2
            (vv, fv, s4) = lowerExpr v tv s3
            (yi, fy, s5) = dictGo (i + 1) rest s4
        in ( kv ++ [LIStore dst (fromIntegral (2 * i)) tk]
              ++ vv ++ [LIStore dst (fromIntegral (2 * i + 1)) tv] ++ yi
           , fk ++ fv ++ fy
           , s5)
  HRecord fs _ ->
    let (ai, _, s1) = ([LIStructNew dst (map fst fs)], [], st)
        (bi, fbi, s2) = recGo fs s1
    in (ai ++ bi, fbi, s2)
    where
      recGo [] s = ([], [], s)
      recGo ((f, x) : rest) s =
        let (t, s1) = tmp s
            (xi, fxi, s2) = lowerExpr x t s1
            (yi, fyi, s3) = recGo rest s2
        in (xi ++ [LIStructSet dst f t] ++ yi, fxi ++ fyi, s3)
  HRange a b incl _ ->
    let (ta, s1) = tmp st
        (tb, s2) = tmp s1
        (ai, fai, s3) = lowerExpr a ta s2
        (bi, fbi, s4) = lowerExpr b tb s3
    in (ai ++ bi ++ [LIRange dst ta tb incl], fai ++ fbi, s4)
  HInterp _ _ -> ([LITrap "HInterp-unrepresentable"], [], st)
  HLambda params body _ _ ->
    let n = stCnt st
        lname = "_lam_" ++ show n
        s1 = (n + 1, callSet st, arMap st)
        pnames = map hpName params
        caps = Set.toList (Set.difference (freeIn body) (Set.fromList pnames))
        (bi, fbi, s2) = lowerExpr body "_lret" s1
        lf = LIRFunc
          { lfName = lname
          , lfParams = caps ++ pnames
          , lfLocals = []
          , lfBody = bi ++ [LIRet "_lret"]
          }
    in ([LIMakeClosure dst lname caps], lf : fbi, s2)
  HCall f args _ _ ->
    case f of
      HVar "puts" _ | [a] <- args ->
        let (ta, s1) = tmp st
            (ai, fai, s2) = lowerExpr a ta s1
        in (ai ++ [LICall dst "lir_puts" [ta]], fai, s2)
      HVar "puts" _ | [] <- args ->
        ([LICall dst "lir_putsep" []], [], st)
      HCall (HVar f2 _) as2 _ _
        | Set.member f2 (callSet st)
        , Map.findWithDefault 0 f2 (arMap st) == 2
        , [_] <- args ->
            let (ais, fais, tas, s1) = goArgs as2 st
                (bis, fibs, tbs, s2) = goArgs args s1
            in (ais ++ bis ++ [LICall dst f2 (tas ++ tbs)], fais ++ fibs, s2)
      HVar fn _ | Set.member fn (callSet st) ->
        let (ai, fai, tas, s1) = goArgs args st
        in (ai ++ [LICall dst fn tas], fai, s1)
      _ ->
        let (tc, s1) = tmp st
            (ci, fci, s2) = lowerExpr f tc s1
            (ai, fai, tas, s3) = goArgs args s2
        in (ci ++ ai ++ [LIApplyClosure dst tc tas], fci ++ fai, s3)
    where
      goArgs [] s = ([], [], [], s)
      goArgs (x : xs) s =
        let (t, s1) = tmp s
            (xi, fxi, s2) = lowerExpr x t s1
            (yi, fi, ts, s3) = goArgs xs s2
        in (xi ++ yi, fxi ++ fi, t : ts, s3)
  HInfix op a b _
    | op == "**" ->
        let (ta, s1) = tmp st
            (tb, s2) = tmp s1
            (ai, fai, s3) = lowerExpr a ta s2
            (bi, fbi, s4) = lowerExpr b tb s3
            (pi, pf, s5) = powLoop dst ta tb s4
        in (ai ++ bi ++ pi, fai ++ fbi ++ pf, s5)
    | otherwise ->
        let (ta, s1) = tmp st
            (tb, s2) = tmp s1
            (ai, fai, s3) = lowerExpr a ta s2
            (bi, fbi, s4) = lowerExpr b tb s3
            ins = case op of
              "+" -> [LIAdd dst ta tb]
              "-" -> [LISub dst ta tb]
              "*" -> [LIMul dst ta tb]
              "/" -> [LIDiv dst ta tb]
              "%" -> [LIMod dst ta tb]
              "==" -> [LIEq dst ta tb]
              "/=" -> [LINEq dst ta tb]
              "!=" -> [LINEq dst ta tb]
              "<" -> [LILt dst ta tb]
              ">" -> [LIGt dst ta tb]
              "<=" -> [LILe dst ta tb]
              ">=" -> [LIGe dst ta tb]
              "&&" -> [LIAnd dst ta tb]
              "||" -> [LIOr dst ta tb]
              _ -> [LITrap ("unknown-infix-" ++ op)]
        in (ai ++ bi ++ ins, fai ++ fbi, s4)
  HMethod r name args _ _ ->
    let (tr, s1) = tmp st
        (ri, fri, s2) = lowerExpr r tr s1
        (ai, fai, tas, s3) = methodArgs args s2
    in (ri ++ ai ++ [LICall dst name (tr : tas)], fri ++ fai, s3)
    where
      methodArgs [] s = ([], [], [], s)
      methodArgs (x : xs) s =
        let (t, s1) = tmp s
            (xi, fxi, s2) = lowerExpr x t s1
            (yi, fi, ts, s3) = methodArgs xs s2
        in (xi ++ yi, fxi ++ fi, t : ts, s3)
  HIndex a b _ ->
    let (ta, s1) = tmp st
        (tb, s2) = tmp s1
        (ai, fai, s3) = lowerExpr a ta s2
        (bi, fbi, s4) = lowerExpr b tb s3
    in (ai ++ bi ++ [LILoadIx dst ta tb], fai ++ fbi, s4)
  HStoreIndex a b c _ ->
    let (ta, s1) = tmp st
        (tb, s2) = tmp s1
        (tc, s3) = tmp s2
        (ai, fai, s4) = lowerExpr a ta s3
        (bi, fbi, s5) = lowerExpr b tb s4
        (ci, fci, s6) = lowerExpr c tc s5
    in ( ai ++ bi ++ ci ++ [LIStoreIx ta tb tc, LIMove dst tc]
       , fai ++ fbi ++ fci
       , s6)
  HIf c a b _ ->
    let (ci, fci, s1) = lowerExpr c "_cond" st
        (ai, fai, s2) = lowerExpr a dst s1
        (bi, fbi, s3) = lowerExpr b dst s2
    in ( ci ++ [LIJmpIf "then_l" "_cond" "else_l", LILabel "then_l"]
          ++ ai ++ [LIJmp "endif_l", LILabel "else_l"]
          ++ bi ++ [LILabel "endif_l"]
       , fci ++ fai ++ fbi
       , s3)
  HCase s alts _
    | bad -> (si ++ [LITrap "case-pattern"], fsi, s2)
    | otherwise ->
        ( si ++ checks ++ [LITrap "case-no-match"] ++ bodi ++ [LILabel ce]
        , fsi ++ fodi
        , s3)
    where
      okPat (HPLit (LInt _)) = True
      okPat (HPLit (LBool _)) = True
      okPat HPWild = True
      okPat _ = False
      bad = any (\(p, g, _) -> case g of Just _ -> True; Nothing -> not (okPat p)) alts
      (si, fsi, s1) = lowerExpr s "_cs" st
      ce = "_ce" ++ show (stCnt s1)
      s2 = (stCnt s1 + 1, callSet s1, arMap s1)
      checks = concatMap checkAlt alts
      checkAlt (HPLit (LInt n), Nothing, _) =
        [LIConst "_cc" n, LIEq "_cf" "_cs" "_cc", LIJmpIf "case_b" "_cf" "case_n", LILabel "case_n"]
      checkAlt (HPLit (LBool b), Nothing, _) =
        [LIConst "_cc" (if b then 1 else 0), LIEq "_cf" "_cs" "_cc", LIJmpIf "case_b" "_cf" "case_n", LILabel "case_n"]
      checkAlt (HPWild, Nothing, _) = [LIJmp "case_b"]
      checkAlt _ = [LITrap "case-pattern"]
      (bodi, fodi, s3) = bodyGo (reverse alts) s2
      bodyGo [] s = ([], [], s)
      bodyGo ((_, _, body) : rest) s =
        let (bi, fbi, s1) = lowerExpr body dst s
            (yi, fy, s2') = bodyGo rest s1
        in ([LILabel "case_b"] ++ bi ++ [LIJmp ce] ++ yi, fbi ++ fy, s2')
  HLet bs body _ -> letRecLike bs body
  HLetRec bs body _ -> letRecLike bs body
  HSeq es _ -> seqGo es
  HAssign n x _ -> assignLike n x
  HVarDecl n _ x _ _ -> assignLike n x
  HVarMut n _ x _ _ -> assignLike n x
  HSet n x _ -> assignLike n x
  HRef x _ ->
    let (tv, s1) = tmp st
        (xi, fxi, s2) = lowerExpr x tv s1
    in (xi ++ [LIRef dst tv], fxi, s2)
  HDeref x _ ->
    let (tr, s1) = tmp st
        (xi, fxi, s2) = lowerExpr x tr s1
    in (xi ++ [LIDeref dst tr], fxi, s2)
  HRaw _ es _ -> seqGo es
  HRawBlock es _ -> seqGo es
  HTypeAs x _ -> lowerExpr x dst st
  HTry x _ _ _ -> lowerExpr x dst st
  HThrow x _ -> lowerExpr x dst st
  HWith x _ _ -> lowerExpr x dst st
  HStructuralAccess x field _ ->
    let (to, s1) = tmp st
        (xi, fxi, s2) = lowerExpr x to s1
    in (xi ++ [LIStructGet dst field to], fxi, s2)
  HStructuralUpdate x field v _ ->
    let (to, s1) = tmp st
        (tv, s2) = tmp s1
        (xi, fxi, s3) = lowerExpr x to s2
        (vi, fvi, s4) = lowerExpr v tv s3
    in (xi ++ vi ++ [LIStructSet to field tv, LIMove dst to], fxi ++ fvi, s4)
  HRegionEnter reg x _ ->
    let (xi, fxi, s1) = lowerExpr x dst st
    in ([LIRegionEnter (rName reg)] ++ xi, fxi, s1)
  HRegionExit r _ -> ([LIRegionExit r], [], st)
  HAlloc n _ -> ([LIAlloc dst (fromIntegral n)], [], st)
  HFree x _ ->
    let (tp, s1) = tmp st
        (xi, fxi, s2) = lowerExpr x tp s1
    in (xi ++ [LIFree tp], fxi, s2)
  where
    tmp (n, cs, am) = ("_t" ++ show n, (n + 1, cs, am))
    seqGo [] = ([], [], st)
    seqGo (x : xs) =
      let (i1, f1, s1) = lowerExpr x dst st
          (i2, f2, s2) = seqGo xs
      in (i1 ++ i2, f1 ++ f2, s2)
    assignLike n x =
      let (xi, fxi, s1) = lowerExpr x n st
      in (xi ++ [LIMove dst n], fxi, s1)
    letRecLike bs body =
      let (bi, fbi, s1) = bindGo bs st
          (ri, fri, s2) = lowerExpr body dst s1
      in (bi ++ ri, fbi ++ fri, s2)
    bindGo [] s = ([], [], s)
    bindGo (b : rest) s =
      let (i1, f1, s1) = lowerExpr (hbBody b) (hbName b) s
          (i2, f2, s2) = bindGo rest s1
      in (i1 ++ i2, f1 ++ f2, s2)
    powLoop d ta tb s =
      let n = stCnt s
          ls = "_pl_s" ++ show n
          lb = "_pl_b" ++ show n
          le = "_pl_e" ++ show n
          s1 = (n + 1, callSet s, arMap s)
          (tr, s2) = tmp s1
          (tz, s3) = tmp s2
          (td, s4) = tmp s3
          (tf, s5) = tmp s4
      in ( [ LIConst tr 1
           , LIConst tz 0
           , LILabel ls
           , LIEq tf tb tz
           , LIJmpIf le tf lb
           , LILabel lb
           , LIMul tr tr ta
           , LIConst td 1
           , LISub tb tb td
           , LIJmp ls
           , LILabel le
           , LIMove d tr
           ]
         , []
         , s5)

data FSt = FSt
  { fIdx :: !Int
  , fCnt :: !Int
  , fVals :: Map String String
  , fStk :: Map String [String]
  , fLast :: Map String String
  , fRefs :: Map String (String, Bool)
  }

freshenProg :: LIRProg -> LIRProg
freshenProg p = p { lpFuncs = zipWith freshenFuncWith [0 ..] (lpFuncs p) }

freshenFunc :: LIRFunc -> LIRFunc
freshenFunc = freshenFuncWith 0

freshenFuncWith :: Int -> LIRFunc -> LIRFunc
freshenFuncWith idx f =
  let st0 = FSt { fIdx = idx, fCnt = 0, fVals = Map.empty, fStk = Map.empty, fLast = Map.empty, fRefs = Map.empty }
      (st1, body1) = foldl step (st0, []) (lfBody f)
      body2 = reverse body1
      fixes =
        Map.mapMaybe
          (\(l, cl) ->
            if cl
              then Nothing
              else case Map.lookup l (fLast st1) of
                     Just m -> Just m
                     Nothing -> Nothing)
          (fRefs st1)
      (st2, params2) = mapAccumL (\s p -> fvName p s) st1 (lfParams f)
      applyFix x = Map.findWithDefault x x fixes
      rewrite (LIJmp l) = LIJmp (applyFix l)
      rewrite (LIJmpIf t c fl) = LIJmpIf (applyFix t) c (applyFix fl)
      rewrite i = i
  in f { lfParams = params2, lfBody = map rewrite body2 }
  where
    step (st, acc) i =
      let (st', i') = stepI st i
      in (st', i' : acc)
    stepI st i = case i of
      LIJmp l ->
        let (st1, m) = flRef l st in (st1, LIJmp m)
      LIJmpIf t c fl ->
        let (st1, mt) = flRef t st
            (st2, mf) = flRef fl st1
            (st3, c1) = fvName c st2
        in (st3, LIJmpIf mt c1 mf)
      LILabel l ->
        let (st1, m) = flLab l st in (st1, LILabel m)
      _ -> fvInstr st i
    fvInstr st i = case i of
      LIConst d n -> let (st1, d1) = fvName d st in (st1, LIConst d1 n)
      LIFConst d v -> let (st1, d1) = fvName d st in (st1, LIFConst d1 v)
      LIStr d s -> let (st1, d1) = fvName d st in (st1, LIStr d1 s)
      LISym d s -> let (st1, d1) = fvName d st in (st1, LISym d1 s)
      LINil d -> let (st1, d1) = fvName d st in (st1, LINil d1)
      LIMove d s -> fv2 d s LIMove st
      LIAdd d a b -> tri d a b LIAdd st
      LISub d a b -> tri d a b LISub st
      LIMul d a b -> tri d a b LIMul st
      LIDiv d a b -> tri d a b LIDiv st
      LIMod d a b -> tri d a b LIMod st
      LINeg d a -> fv2 d a LINeg st
      LIEq d a b -> tri d a b LIEq st
      LINEq d a b -> tri d a b LINEq st
      LILt d a b -> tri d a b LILt st
      LIGt d a b -> tri d a b LIGt st
      LILe d a b -> tri d a b LILe st
      LIGe d a b -> tri d a b LIGe st
      LIAnd d a b -> tri d a b LIAnd st
      LIOr d a b -> tri d a b LIOr st
      LINot d a -> fv2 d a LINot st
      LICall d fn as ->
        let (st1, d1) = fvName d st
            (st2, as1) = mapAccumL (\s a -> fvName a s) st1 as
        in (st2, LICall d1 fn as1)
      LITailCall fn as ->
        let (st1, as1) = mapAccumL (\s a -> fvName a s) st as
        in (st1, LITailCall fn as1)
      LIRet r -> let (st1, r1) = fvName r st in (st1, LIRet r1)
      LIAlloc d n -> let (st1, d1) = fvName d st in (st1, LIAlloc d1 n)
      LIFree p -> let (st1, p1) = fvName p st in (st1, LIFree p1)
      LILoad d b o -> let (st1, d1) = fvName d st in let (st2, b1) = fvName b st1 in (st2, LILoad d1 b1 o)
      LIStore b o s -> let (st1, b1) = fvName b st in let (st2, s1) = fvName s st1 in (st2, LIStore b1 o s1)
      LILoadIx d b x -> let (st1, d1) = fvName d st in let (st2, b1) = fvName b st1 in let (st3, x1) = fvName x st2 in (st3, LILoadIx d1 b1 x1)
      LIStoreIx b x s -> let (st1, b1) = fvName b st in let (st2, x1) = fvName x st1 in let (st3, s1) = fvName s st2 in (st3, LIStoreIx b1 x1 s1)
      LILoadField d o fd -> let (st1, d1) = fvName d st in let (st2, o1) = fvName o st1 in (st2, LILoadField d1 o1 fd)
      LIStoreField o fd s -> let (st1, o1) = fvName o st in let (st2, s1) = fvName s st1 in (st2, LIStoreField o1 fd s1)
      LIRef d s -> fv2 d s LIRef st
      LIDeref d s -> fv2 d s LIDeref st
      LIRegionEnter r -> (st, LIRegionEnter r)
      LIRegionExit r -> (st, LIRegionExit r)
      LIStructNew d fs -> let (st1, d1) = fvName d st in (st1, LIStructNew d1 fs)
      LIStructGet d fd o -> let (st1, d1) = fvName d st in let (st2, o1) = fvName o st1 in (st2, LIStructGet d1 fd o1)
      LIStructSet o fd s -> let (st1, o1) = fvName o st in let (st2, s1) = fvName s st1 in (st2, LIStructSet o1 fd s1)
      LIMakeClosure d nm cs ->
        let (st1, d1) = fvName d st
            (st2, cs1) = mapAccumL (\s c -> fvName c s) st1 cs
        in (st2, LIMakeClosure d1 nm cs1)
      LIApplyClosure d cl as ->
        let (st1, d1) = fvName d st
            (st2, cl1) = fvName cl st1
            (st3, as1) = mapAccumL (\s a -> fvName a s) st2 as
        in (st3, LIApplyClosure d1 cl1 as1)
      LIRange d a b inc -> let (st1, d1) = fvName d st in let (st2, a1) = fvName a st1 in let (st3, b1) = fvName b st2 in (st3, LIRange d1 a1 b1 inc)
      LITrap r -> (st, LITrap r)
    fv2 d s k st =
      let (st1, d1) = fvName d st
          (st2, s1) = fvName s st1
      in (st2, k d1 s1)
    tri d a b k st =
      let (st1, d1) = fvName d st
          (st2, a1) = fvName a st1
          (st3, b1) = fvName b st2
      in (st3, k d1 a1 b1)
    fvName n st = case Map.lookup n (fVals st) of
      Just m -> (st, m)
      Nothing ->
        let m = "f" ++ show (fIdx st) ++ "_v" ++ show (fCnt st)
        in (st { fCnt = fCnt st + 1, fVals = Map.insert n m (fVals st) }, m)
    flRef l st =
      let m = "f" ++ show (fIdx st) ++ "_L" ++ show (fCnt st)
          st1 = st
            { fCnt = fCnt st + 1
            , fStk = Map.insertWith (++) l [m] (fStk st)
            , fRefs = Map.insert m (l, False) (fRefs st)
            }
      in (st1, m)
    flLab l st = case Map.lookup l (fStk st) of
      Just (x : xs) ->
        let st1 = st
              { fStk = if null xs then Map.delete l (fStk st) else Map.insert l xs (fStk st)
              , fLast = Map.insert l x (fLast st)
              , fRefs = claimRef x l (fRefs st)
              }
        in (st1, x)
      _ ->
        let m = "f" ++ show (fIdx st) ++ "_L" ++ show (fCnt st)
            st1 = st
              { fCnt = fCnt st + 1
              , fLast = Map.insert l m (fLast st)
              }
        in (st1, m)
    claimRef x l refs = case Map.lookup x refs of
      Just (_, True) -> refs
      Just (_, False) -> Map.insert x (l, True) refs
      Nothing -> refs

emitLIR :: LIRProg -> String
emitLIR prog = unlines
  [ "; Raskell LIR Output"
  , "; Entry: " ++ lpEntry prog
  , ""
  ] ++ concatMap emitFunc (lpFuncs prog)
  where
    emitFunc f = unlines
      ([ lfName f ++ ":"
       , "  params: " ++ intercalate ", " (lfParams f)
       , "  locals: " ++ intercalate ", " (lfLocals f)
       , "  body:"
       ] ++ map ("    " ++) (map show (lfBody f)) ++ [""])

instrNames :: LIRInstr -> [String]
instrNames i = case i of
  LIConst d _ -> [d]
  LIFConst d _ -> [d]
  LIStr d _ -> [d]
  LISym d _ -> [d]
  LINil d -> [d]
  LIMove d s -> [d, s]
  LIAdd d a b -> [d, a, b]
  LISub d a b -> [d, a, b]
  LIMul d a b -> [d, a, b]
  LIDiv d a b -> [d, a, b]
  LIMod d a b -> [d, a, b]
  LINeg d a -> [d, a]
  LIEq d a b -> [d, a, b]
  LINEq d a b -> [d, a, b]
  LILt d a b -> [d, a, b]
  LIGt d a b -> [d, a, b]
  LILe d a b -> [d, a, b]
  LIGe d a b -> [d, a, b]
  LIAnd d a b -> [d, a, b]
  LIOr d a b -> [d, a, b]
  LINot d a -> [d, a]
  LIJmp _ -> []
  LIJmpIf _ c _ -> [c]
  LILabel _ -> []
  LICall d _ as -> d : as
  LITailCall _ as -> as
  LIRet r -> [r]
  LIAlloc d _ -> [d]
  LIFree p -> [p]
  LILoad d b _ -> [d, b]
  LIStore b _ s -> [b, s]
  LILoadIx d b x -> [d, b, x]
  LIStoreIx b x s -> [b, x, s]
  LILoadField d o _ -> [d, o]
  LIStoreField o _ s -> [o, s]
  LIRef d s -> [d, s]
  LIDeref d s -> [d, s]
  LIRegionEnter _ -> []
  LIRegionExit _ -> []
  LIStructNew d _ -> [d]
  LIStructGet d _ o -> [d, o]
  LIStructSet o _ s -> [o, s]
  LIMakeClosure d _ cs -> d : cs
  LIApplyClosure d cl as -> d : cl : as
  LIRange d a b _ -> [d, a, b]
  LITrap _ -> []

slotNames :: LIRFunc -> [String]
slotNames f = dedupList (lfParams f ++ concatMap instrNames (lfBody f))

slotMap :: LIRFunc -> Map String Int
slotMap f = Map.fromList (zip (slotNames f) [0 ..])

helperNames :: Set String
helperNames = Set.fromList
  [ "lir_trap", "f64_to_bits", "bits_to_f64"
  , "str_new", "sym_new", "nil_new"
  , "alloc", "dealloc", "struct_new"
  , "closure_new", "closure_apply"
  , "region_enter", "region_exit"
  , "lir_range", "lir_puts", "lir_putsep"
  , "lir_alloc", "lir_dealloc", "lir_struct_new", "lir_region"
  ]

definedNames :: LIRProg -> Set String
definedNames prog = Set.fromList (map lfName (lpFuncs prog))

collectFields :: LIRProg -> Map String Int
collectFields prog = go 0 Map.empty (concatMap lfBody (lpFuncs prog))
  where
    go cnt m [] = m
    go cnt m (i : is) = case i of
      LIStructNew _ fs ->
        let (cnt', m') = foldl stepF (cnt, m) fs
        in go cnt' m' is
      _ -> go cnt m is
    stepF (c, mm) fd
      | Map.member fd mm = (c, mm)
      | otherwise = (c + 1, Map.insert fd c mm)

collectExterns :: LIRProg -> [String]
collectExterns prog =
  Set.toList (foldl step Set.empty (concatMap lfBody (lpFuncs prog)))
  where
    def = definedNames prog
    step s i = case i of
      LICall _ fn _ -> addFn s fn
      LITailCall fn _ -> addFn s fn
      LIMakeClosure _ fn _ -> addFn s fn
      _ -> s
    addFn s fn
      | Set.member fn def = s
      | Set.member fn helperNames = s
      | otherwise = Set.insert fn s

bodyStrings :: LIRFunc -> [String]
bodyStrings f = concatMap one (lfBody f)
  where
    one (LIStr _ s) = [s]
    one (LISym _ s) = [s]
    one _ = []

poolStrings :: LIRProg -> [String]
poolStrings prog = dedupList (concatMap bodyStrings (lpFuncs prog))

poolLabels :: LIRProg -> Map String String
poolLabels prog = Map.fromList (zip ss (map (\i -> "LStr" ++ show i) [0 ..]))
  where
    ss = poolStrings prog

msbInteger :: Integer -> Int
msbInteger n = go 0 n
  where
    go acc x
      | x >= 2 = go (acc + 1) (x `shiftR` 1)
      | otherwise = acc

castDouble :: Double -> Word64
castDouble d
  | isNaN d = 0x7ff8000000000000
  | isInfinite d = if d < 0 then 0xfff0000000000000 else 0x7ff0000000000000
  | d == 0 = if negativeZero then 0x8000000000000000 else 0
  | otherwise = build
  where
    negativeZero = d == 0 && 1 / d < 0
    (m0, e0) = decodeFloat d
    neg = m0 < 0
    m = abs m0
    k = msbInteger m
    expF = e0 + 1075
    sign = if neg then 0x8000000000000000 else 0
    build
      | k == 52, expF >= 1, expF <= 0x7fe =
          sign .|. (fromIntegral expF `shiftL` 52) .|. fromIntegral (m - (1 `shiftL` 52))
      | k < 52, expF >= 1, expF <= 0x7fe,
        let sh = 52 - k
        , let e2 = expF - sh
        , e2 >= 1, e2 <= 0x7fe =
          let m2 = m `shiftL` sh
          in sign .|. (fromIntegral e2 `shiftL` 52) .|. fromIntegral (m2 - (1 `shiftL` 52))
      | otherwise =
          let sh = e0 + 1074
              fr = if sh >= 0 then m `shiftL` sh else m `shiftR` negate sh
          in sign .|. fromIntegral fr

hexDigit :: Int -> Char
hexDigit n
  | n < 10 = chr (48 + n)
  | otherwise = chr (87 + n)

hex64 :: Word64 -> String
hex64 w = "0x" ++ go w
  where
    go 0 = "0"
    go n = go (n `shiftR` 4) ++ [hexDigit (fromIntegral (n .&. 15))]

octDigit :: Int -> Char
octDigit n = chr (48 + (n .&. 7))

oct3 :: Int -> String
oct3 n = [octDigit (n `shiftR` 6), octDigit (n `shiftR` 3), octDigit n]

utf8Bytes :: Char -> [Int]
utf8Bytes c
  | o < 0x80 = [o]
  | o < 0x800 = [0xc0 + (o `shiftR` 6), 0x80 + (o .&. 0x3f)]
  | o < 0x10000 = [0xe0 + (o `shiftR` 12), 0x80 + ((o `shiftR` 6) .&. 0x3f), 0x80 + (o .&. 0x3f)]
  | otherwise =
      [ 0xf0 + (o `shiftR` 18)
      , 0x80 + ((o `shiftR` 12) .&. 0x3f)
      , 0x80 + ((o `shiftR` 6) .&. 0x3f)
      , 0x80 + (o .&. 0x3f)
      ]
  where
    o = ord c

cQuoted :: String -> String
cQuoted s = "\"" ++ concatMap esc s ++ "\""
  where
    esc c
      | c == '\\' = "\\\\"
      | c == '"' = "\\\""
      | c == '\n' = "\\n"
      | c == '\t' = "\\t"
      | c == '\r' = "\\r"
      | c == '\0' = "\\0"
      | isAscii c && isPrint c = [c]
      | otherwise = concatMap (\b -> "\\" ++ oct3 b) (utf8Bytes c)

cIntLit :: Int64 -> String
cIntLit n
  | n == minBound = "(-9223372036854775807 - 1)"
  | otherwise = show n

cFloatLit :: Double -> String
cFloatLit d
  | isNaN d = "(0.0/0.0)"
  | isInfinite d = if d < 0 then "(-1.0/0.0)" else "(1.0/0.0)"
  | all okChar (show d) = show d
  | otherwise = "(0.0/0.0)"
  where
    okChar c = c `elem` "0123456789+-.eE"

cPrelude :: [String]
cPrelude =
  [ "/* Raskell LIR C backend output."
  , ""
  , "   Value scheme (single, consistent): every LIR value lives in a C i64."
  , "   Pointers (strings, lists, structs, closures, refs) are stored as i64"
  , "   holding an (intptr_t) cast; helpers return i64 and use sites cast"
  , "   through (intptr_t). Every name used in a function body is declared at"
  , "   the top of the function as `i64 NAME = 0;`, except parameters (given"
  , "   in the signature) and callee names, which are real C functions"
  , "   (defined by this prelude, defined by the program, or extern-declared"
  , "   with an old-style prototype so any argument list links)."
  , ""
  , "   Float constants are stored bit-preserved via f64_to_bits (memcpy"
  , "   punning, no strict-aliasing UB). lir_trap prints a reason to stderr"
  , "   and exits with status 111 for constructs LIR cannot represent."
  , ""
  , "   puts calls are routed to lir_puts: values that look like pointers"
  , "   (above 65535) print as NUL-terminated strings, everything"
  , "   else prints as an integer. This heuristic is the price of an untyped"
  , "   i64 runtime. Closures support at most 4 captures and 4 arguments."
  , "   Field names map to slot indices by first appearance across the"
  , "   program. Closures are invoked through function pointers with capture"
  , "   arguments prepended; this relies on the platform ABI ignoring extra"
  , "   register arguments when the callee takes fewer parameters."
  , "*/"
  , "#include <stdint.h>"
  , "#include <stdlib.h>"
  , "#include <string.h>"
  , "#include <stdio.h>"
  , ""
  , "typedef int64_t i64;"
  , "typedef double f64;"
  , "typedef void* ptr;"
  , ""
  , "i64 lir_trap(const char* why) {"
  , "  fprintf(stderr, \"raskell LIR trap: %s\\n\", why);"
  , "  exit(111);"
  , "  return 111;"
  , "}"
  , ""
  , "i64 f64_to_bits(f64 d) { i64 b; memcpy(&b, &d, sizeof b); return b; }"
  , "f64 bits_to_f64(i64 b) { f64 d; memcpy(&d, &b, sizeof d); return d; }"
  , ""
  , "i64 str_new(const char* s) {"
  , "  size_t n = strlen(s);"
  , "  char* p = (char*)malloc(n + 1);"
  , "  if (p == NULL) return lir_trap(\"str-oom\");"
  , "  memcpy(p, s, n + 1);"
  , "  return (i64)(intptr_t)p;"
  , "}"
  , "i64 sym_new(const char* s) { return str_new(s); }"
  , "i64 nil_new(void) { return 0; }"
  , ""
  , "i64 alloc(i64 slots) {"
  , "  if (slots < 0) return lir_trap(\"alloc-neg\");"
  , "  void* p = malloc((size_t)slots * 8);"
  , "  if (p == NULL) return lir_trap(\"alloc-oom\");"
  , "  return (i64)(intptr_t)p;"
  , "}"
  , "i64 dealloc(i64 p) { free((void*)(intptr_t)p); return 0; }"
  , ""
  , "i64 struct_new(i64 slots) {"
  , "  if (slots <= 0) slots = 1;"
  , "  void* p = calloc((size_t)slots, 8);"
  , "  if (p == NULL) return lir_trap(\"struct-oom\");"
  , "  return (i64)(intptr_t)p;"
  , "}"
  , ""
  , "typedef struct LClosure { void* fn; i64 n; i64 caps[4]; } LClosure;"
  , ""
  , "i64 closure_new(i64 fn, i64 n, i64 c0, i64 c1, i64 c2, i64 c3) {"
  , "  LClosure* c = (LClosure*)malloc(sizeof(LClosure));"
  , "  if (c == NULL) return lir_trap(\"closure-oom\");"
  , "  c->fn = (void*)(intptr_t)fn;"
  , "  c->n = n;"
  , "  c->caps[0] = c0; c->caps[1] = c1; c->caps[2] = c2; c->caps[3] = c3;"
  , "  return (i64)(intptr_t)c;"
  , "}"
  , ""
  , "i64 closure_apply(i64 cl, i64 a0, i64 a1, i64 a2, i64 a3) {"
  , "  LClosure* c = (LClosure*)(intptr_t)cl;"
  , "  void* f = c->fn;"
  , "  switch (c->n) {"
  , "    case 0: return ((i64(*)(i64,i64,i64,i64))f)(a0,a1,a2,a3);"
  , "    case 1: return ((i64(*)(i64,i64,i64,i64,i64))f)(c->caps[0],a0,a1,a2,a3);"
  , "    case 2: return ((i64(*)(i64,i64,i64,i64,i64,i64))f)(c->caps[0],c->caps[1],a0,a1,a2,a3);"
  , "    case 3: return ((i64(*)(i64,i64,i64,i64,i64,i64,i64))f)(c->caps[0],c->caps[1],c->caps[2],a0,a1,a2,a3);"
  , "    case 4: return ((i64(*)(i64,i64,i64,i64,i64,i64,i64,i64))f)(c->caps[0],c->caps[1],c->caps[2],c->caps[3],a0,a1,a2,a3);"
  , "    default: return lir_trap(\"closure-arity\");"
  , "  }"
  , "}"
  , ""
  , "void region_enter(i64 r) { (void)r; }"
  , "void region_exit(i64 r) { (void)r; }"
  , ""
  , "i64 lir_range(i64 a, i64 b, i64 incl) {"
  , "  i64* r = (i64*)calloc(3, 8);"
  , "  if (r == NULL) return lir_trap(\"range-oom\");"
  , "  r[0] = a; r[1] = b; r[2] = incl;"
  , "  return (i64)(intptr_t)r;"
  , "}"
  , ""
  , "i64 lir_puts(i64 v) {"
  , "  if (v != 0 && v > 65535) {"
  , "    fputs((const char*)(intptr_t)v, stdout);"
  , "    fputc('\\n', stdout);"
  , "  } else {"
  , "    printf(\"%lld\\n\", (long long)v);"
  , "  }"
  , "  return 0;"
  , "}"
  , ""
  , "i64 lir_putsep(void) { return puts(\"\"); }"
  ]

data CCtx = CCtx
  { ccFields :: Map String Int
  }

emitC :: LIRProg -> String
emitC prog = unlines (cPrelude ++ fwdDecls ++ extDecls ++ bodyLines ++ trampoline)
  where
    ctx = CCtx { ccFields = collectFields prog }
    funcs = lpFuncs prog
    entry = lpEntry prog
    fwdDecls =
      [ "i64 " ++ lfName f ++ "(" ++ paramTypes f ++ ");"
      | f <- funcs, lfName f /= "main" ]
    paramTypes f
      | null (lfParams f) = "void"
      | otherwise = intercalate ", " (map (const "i64") (lfParams f))
    extDecls = [ "extern i64 " ++ n ++ "();" | n <- collectExterns prog ]
    bodyLines = concatMap (emitCFunc entry ctx) funcs
    trampoline
      | entry == "main" = []
      | otherwise =
          [ "int main(void) {"
          , "  " ++ entry ++ "();"
          , "  return 0;"
          , "}"
          ]

emitCFunc :: String -> CCtx -> LIRFunc -> [String]
emitCFunc entry ctx f =
  [ hdr ] ++ decls ++ body ++ [ "return 0;", "}" ]
  where
    isMain = lfName f == entry && entry == "main"
    hdr
      | isMain = "int main(void) {"
      | null (lfParams f) = "i64 " ++ lfName f ++ "(void) {"
      | otherwise =
          "i64 " ++ lfName f ++ "(" ++ intercalate ", " (map (\p -> "i64 " ++ p) (lfParams f)) ++ ") {"
    decls = [ "  i64 " ++ n ++ " = 0;" | n <- slotNames f, notElem n (lfParams f) ]
    body = concatMap (emitCInstr ctx) (lfBody f)

emitCInstr :: CCtx -> LIRInstr -> [String]
emitCInstr ctx i = case i of
  LIConst d n -> [assign d (cIntLit n)]
  LIFConst d v -> [assign d ("f64_to_bits(" ++ cFloatLit v ++ ")")]
  LIStr d s -> [assign d ("str_new(" ++ cQuoted s ++ ")")]
  LISym d s -> [assign d ("sym_new(" ++ cQuoted s ++ ")")]
  LINil d -> [assign d "nil_new()"]
  LIMove d s -> [assign d s]
  LIAdd d a b -> [assign d (a ++ " + " ++ b)]
  LISub d a b -> [assign d (a ++ " - " ++ b)]
  LIMul d a b -> [assign d (a ++ " * " ++ b)]
  LIDiv d a b -> [assign d (a ++ " / " ++ b)]
  LIMod d a b -> [assign d (a ++ " % " ++ b)]
  LINeg d a -> [assign d ("-" ++ a)]
  LIEq d a b -> [assign d ("(" ++ a ++ " == " ++ b ++ ") ? 1 : 0")]
  LINEq d a b -> [assign d ("(" ++ a ++ " != " ++ b ++ ") ? 1 : 0")]
  LILt d a b -> [assign d ("(" ++ a ++ " < " ++ b ++ ") ? 1 : 0")]
  LIGt d a b -> [assign d ("(" ++ a ++ " > " ++ b ++ ") ? 1 : 0")]
  LILe d a b -> [assign d ("(" ++ a ++ " <= " ++ b ++ ") ? 1 : 0")]
  LIGe d a b -> [assign d ("(" ++ a ++ " >= " ++ b ++ ") ? 1 : 0")]
  LIAnd d a b -> [assign d ("(" ++ a ++ " && " ++ b ++ ") ? 1 : 0")]
  LIOr d a b -> [assign d ("(" ++ a ++ " || " ++ b ++ ") ? 1 : 0")]
  LINot d a -> [assign d ("(!" ++ a ++ ") ? 1 : 0")]
  LIJmp l -> ["goto " ++ l ++ ";"]
  LIJmpIf t c fl -> ["if (" ++ c ++ ") goto " ++ t ++ "; else goto " ++ fl ++ ";"]
  LILabel l -> [l ++ ":"]
  LICall d fn as -> [assign d (fn ++ "(" ++ intercalate ", " as ++ ")")]
  LITailCall fn as -> ["return " ++ fn ++ "(" ++ intercalate ", " as ++ ");"]
  LIRet r -> ["return " ++ r ++ ";"]
  LIAlloc d n -> [assign d ("alloc(" ++ cIntLit n ++ ")")]
  LIFree p -> ["dealloc(" ++ p ++ ");"]
  LILoad d b o -> [assign d (cDeref b ++ "[" ++ show o ++ "]")]
  LIStore b o s -> [cDeref b ++ "[" ++ show o ++ "] = " ++ s ++ ";"]
  LILoadIx d b x -> [assign d (cDeref b ++ "[" ++ x ++ "]")]
  LIStoreIx b x s -> [cDeref b ++ "[" ++ x ++ "] = " ++ s ++ ";"]
  LILoadField _ _ _ -> ["lir_trap(\"LILoadField\");"]
  LIStoreField _ _ _ -> ["lir_trap(\"LIStoreField\");"]
  LIRef d s -> [assign d "alloc(1)", cDeref d ++ "[0] = " ++ s ++ ";"]
  LIDeref d s -> [assign d (cDeref s ++ "[0]")]
  LIRegionEnter _ -> ["region_enter(0);"]
  LIRegionExit _ -> ["region_exit(0);"]
  LIStructNew d fs -> [assign d ("struct_new(" ++ cIntLit (fromIntegral (length fs)) ++ ")")]
  LIStructGet d fd o -> fieldGet ctx d fd o
  LIStructSet o fd s -> fieldSet ctx o fd s
  LIMakeClosure d nm cs
    | length cs > 4 -> ["lir_trap(\"closure-captures\");"]
    | otherwise ->
        let pad = cs ++ replicate (4 - length cs) "0"
        in [assign d ("closure_new((i64)(intptr_t)" ++ nm ++ ", " ++ show (length cs) ++ ", " ++ intercalate ", " pad ++ ")")]
  LIApplyClosure d cl as
    | length as > 4 -> ["lir_trap(\"closure-arity\");"]
    | otherwise ->
        let pad = as ++ replicate (4 - length as) "0"
        in [assign d ("closure_apply(" ++ cl ++ ", " ++ intercalate ", " pad ++ ")")]
  LIRange d a b incl ->
    [assign d ("lir_range(" ++ a ++ ", " ++ b ++ ", " ++ (if incl then "1" else "0") ++ ")")]
  LITrap r -> ["lir_trap(" ++ cQuoted r ++ ");"]
  where
    assign d rhs = "  " ++ d ++ " = " ++ rhs ++ ";"
    cDeref b = "((i64*)(intptr_t)" ++ b ++ ")"
    fieldGet c d fd o = case Map.lookup fd (ccFields c) of
      Just ix -> [assign d (cDeref o ++ "[" ++ show ix ++ "]")]
      Nothing -> ["lir_trap(\"unknown-field\");"]
    fieldSet c o fd s = case Map.lookup fd (ccFields c) of
      Just ix -> [cDeref o ++ "[" ++ show ix ++ "] = " ++ s ++ ";"]
      Nothing -> ["lir_trap(\"unknown-field\");"]

int64ToMovs :: String -> Int64 -> [String]
int64ToMovs r v
  | u == 0 = ["  mov " ++ r ++ ", #0"]
  | otherwise =
      [ "  movk " ++ r ++ ", #" ++ show c0
      , "  movk " ++ r ++ ", #" ++ show c1 ++ ", lsl #16"
      , "  movk " ++ r ++ ", #" ++ show c2 ++ ", lsl #32"
      , "  movk " ++ r ++ ", #" ++ show c3 ++ ", lsl #48"
      ]
  where
    u = fromIntegral v :: Word64
    c0 = fromIntegral (u .&. 0xffff) :: Int
    c1 = fromIntegral ((u `shiftR` 16) .&. 0xffff) :: Int
    c2 = fromIntegral ((u `shiftR` 32) .&. 0xffff) :: Int
    c3 = fromIntegral ((u `shiftR` 48) .&. 0xffff) :: Int

arm32Imm :: String -> Int64 -> [String]
arm32Imm r v =
  [ "  movw " ++ r ++ ", #" ++ show lo
  , "  movt " ++ r ++ ", #" ++ show hi
  ]
  where
    w = fromIntegral v :: Word32
    lo = fromIntegral (w .&. 0xffff) :: Int
    hi = fromIntegral ((w `shiftR` 16) .&. 0xffff) :: Int

movImm64 :: String -> Int64 -> [String]
movImm64 r v
  | v >= -2147483648 && v <= 2147483647 = ["  mov " ++ r ++ ", " ++ show v]
  | otherwise = ["  movabs " ++ r ++ ", " ++ show v]

x64ArgRegs :: [String]
x64ArgRegs = ["rdi", "rsi", "rdx", "rcx", "r8", "r9"]

a64ArgRegs :: [String]
a64ArgRegs = ["x0", "x1", "x2", "x3", "x4", "x5", "x6", "x7"]

arm32ArgRegs :: [String]
arm32ArgRegs = ["r0", "r1", "r2", "r3"]

frameFor :: Int -> Int -> Int
frameFor slotBytes nSlots =
  let raw = slotBytes * nSlots
  in if raw < 16 then 16 else ((raw + 15) `div` 16) * 16

arm32Frame :: Int -> Int
arm32Frame nSlots =
  let raw = 4 * nSlots
      pad = (8 - ((raw + 4) `mod` 8)) `mod` 8
  in raw + pad

emitX64 :: LIRProg -> String
emitX64 prog = unlines (header ++ poolLines ++ [".text"] ++ concatMap func (lpFuncs prog) ++ runtime)
  where
    fields = collectFields prog
    lm = poolLabels prog
    ss = poolStrings prog
    header = [ ".intel_syntax noprefix", "", ".data" ]
    poolLines =
      concatMap (\(i, s) -> [ "LStr" ++ show i ++ ":", "  .asciz " ++ cQuoted s ]) (zip [0 ..] ss)
        ++ [ "LfmtI:", "  .asciz \"%lld\\n\""
           , "LfmtN:", "  .asciz \"\\n\""
           ]
    func f = emitX64Func lm fields f
    runtime =
      [ "lir_alloc:", "  mov rax, 8", "  imul rdi, rax", "  jmp malloc", ""
      , "lir_dealloc:", "  jmp free", ""
      , "lir_struct_new:", "  mov rsi, 8", "  jmp calloc", ""
      , "lir_region:", "  ret", ""
      , "lir_puts:", "  mov rax, 65535", "  cmp rdi, rax", "  jle .Lpint", "  jmp puts", ""
      , ".Lpint:", "  lea r10, [rip + LfmtI]", "  mov rsi, rdi", "  mov rdi, r10", "  jmp printf", ""
      , "lir_putsep:", "  lea r10, [rip + LfmtN]", "  mov rdi, r10", "  jmp puts", ""
      ]

emitX64Func :: Map String String -> Map String Int -> LIRFunc -> [String]
emitX64Func lm fields f =
  [ ".globl " ++ lfName f
  , ".type " ++ lfName f ++ ", @function"
  , lfName f ++ ":"
  , "  push rbp"
  , "  mov rbp, rsp"
  , "  sub rsp, " ++ show (frameFor 8 (length (slotNames f)))
  ]
  ++ paramCopy
  ++ body
  ++ tailCode
  ++ [""]
  where
    slot n = case Map.lookup n (slotMap f) of
      Just i -> "[rbp-" ++ show (8 * (i + 1)) ++ "]"
      Nothing -> "[rbp-8]"
    paramCopy = concat (zipWith one x64ArgRegs (lfParams f))
    one reg p = [ "  mov " ++ slot p ++ ", " ++ reg ]
    body
      | length (lfParams f) > length x64ArgRegs = ["  ud2"]
      | otherwise = concatMap (emitX64Instr lm fields (slotMap f)) (lfBody f)
    tailCode
      | endsClean = []
      | otherwise = [ "  xor eax, eax" ] ++ epilogue
    endsClean = case reverse (lfBody f) of
      (LIRet _ : _) -> True
      (LITailCall _ _ : _) -> True
      _ -> False
    epilogue = [ "  mov rsp, rbp", "  pop rbp", "  ret" ]

emitX64Instr :: Map String String -> Map String Int -> Map String Int -> LIRInstr -> [String]
emitX64Instr lm fields sm i = case i of
  LIConst d n
    | n >= -2147483648 && n <= 2147483647 -> [ "  mov qword ptr " ++ slot d ++ ", " ++ show n ]
    | otherwise -> movImm64 "r10" n ++ [ "  mov " ++ slot d ++ ", r10" ]
  LIFConst d v -> [ "  movabs r10, " ++ hex64 (castDouble v), "  mov " ++ slot d ++ ", r10" ]
  LIStr d s -> strLoad d (poolLabel lm s)
  LISym d s -> strLoad d (poolLabel lm s)
  LINil d -> [ "  mov qword ptr " ++ slot d ++ ", 0" ]
  LIMove d s -> [ "  mov r10, " ++ slot s, "  mov " ++ slot d ++ ", r10" ]
  LIAdd d a b -> binop "add" d a b
  LISub d a b -> binop "sub" d a b
  LIMul d a b -> binop "imul" d a b
  LIDiv d a b ->
    [ "  mov r10, " ++ slot a, "  cqo", "  mov r11, " ++ slot b, "  idiv r11", "  mov " ++ slot d ++ ", rax" ]
  LIMod d a b ->
    [ "  mov r10, " ++ slot a, "  cqo", "  mov r11, " ++ slot b, "  idiv r11", "  mov " ++ slot d ++ ", rdx" ]
  LINeg d a -> [ "  mov r10, " ++ slot a, "  neg r10", "  mov " ++ slot d ++ ", r10" ]
  LIEq d a b -> cmpset "sete" d a b
  LINEq d a b -> cmpset "setne" d a b
  LILt d a b -> cmpset "setl" d a b
  LIGt d a b -> cmpset "setg" d a b
  LILe d a b -> cmpset "setle" d a b
  LIGe d a b -> cmpset "setge" d a b
  LIAnd d a b -> binop "and" d a b
  LIOr d a b -> binop "or" d a b
  LINot d a ->
    [ "  mov r10, " ++ slot a, "  test r10, r10", "  sete r10b", "  movzx r10, r10b", "  mov " ++ slot d ++ ", r10" ]
  LIJmp l -> [ "  jmp " ++ l ]
  LIJmpIf t c fl -> [ "  cmp qword ptr " ++ slot c ++ ", 0", "  jne " ++ t, "  jmp " ++ fl ]
  LILabel l -> [ l ++ ":" ]
  LICall d fn as
    | length as > length x64ArgRegs -> [ "  ud2" ]
    | otherwise ->
        concat (zipWith loadArg x64ArgRegs as)
          ++ [ "  call " ++ fn, "  mov " ++ slot d ++ ", rax" ]
  LITailCall fn as
    | length as > length x64ArgRegs -> [ "  ud2" ]
    | otherwise ->
        concat (zipWith loadArg x64ArgRegs as)
          ++ [ "  mov rsp, rbp", "  pop rbp", "  jmp " ++ fn ]
  LIRet r -> [ "  mov rax, " ++ slot r ] ++ [ "  mov rsp, rbp", "  pop rbp", "  ret" ]
  LIAlloc d n -> movImm64 "rdi" n ++ [ "  call lir_alloc", "  mov " ++ slot d ++ ", rax" ]
  LIFree p -> [ "  mov rdi, " ++ slot p, "  call lir_dealloc" ]
  LILoad d b o -> memLoad d b (8 * o)
  LIStore b o s -> memStore b s (8 * o)
  LILoadIx d b x -> ixLoad d b x
  LIStoreIx b x s -> ixStore b x s
  LILoadField _ _ _ -> [ "  ud2" ]
  LIStoreField _ _ _ -> [ "  ud2" ]
  LIRef d s ->
    [ "  mov rdi, 1", "  call lir_alloc", "  mov " ++ slot d ++ ", rax", "  mov r10, " ++ slot s, "  mov [rax], r10" ]
  LIDeref d s -> [ "  mov r10, " ++ slot s, "  mov rax, [r10]", "  mov " ++ slot d ++ ", rax" ]
  LIRegionEnter _ -> [ "  call lir_region" ]
  LIRegionExit _ -> [ "  call lir_region" ]
  LIStructNew d fs -> [ "  mov rdi, " ++ show (length fs), "  call lir_struct_new", "  mov " ++ slot d ++ ", rax" ]
  LIStructGet d fd o -> fieldIx fd (\off -> memLoad d o off) [ "  ud2" ]
  LIStructSet o fd s -> fieldIx fd (\off -> memStore o s off) [ "  ud2" ]
  LIMakeClosure _ _ _ -> [ "  ud2" ]
  LIApplyClosure _ _ _ -> [ "  ud2" ]
  LIRange d a b incl ->
    [ "  mov rdi, 3", "  call lir_struct_new", "  mov " ++ slot d ++ ", rax"
    , "  mov r10, " ++ slot a, "  mov [rax], r10"
    , "  mov r10, " ++ slot b, "  mov [rax + 8], r10"
    , "  mov qword ptr [rax + 16], " ++ (if incl then "1" else "0")
    ]
  LITrap _ -> [ "  ud2" ]
  where
    slot n = case Map.lookup n sm of
      Just ix -> "[rbp-" ++ show (8 * (ix + 1)) ++ "]"
      Nothing -> "[rbp-8]"
    strLoad d lbl = [ "  lea r10, [rip + " ++ lbl ++ "]", "  mov " ++ slot d ++ ", r10" ]
    binop op d a b =
      [ "  mov r10, " ++ slot a, "  " ++ op ++ " r10, " ++ slot b, "  mov " ++ slot d ++ ", r10" ]
    cmpset cc d a b =
      [ "  mov r10, " ++ slot a, "  cmp r10, " ++ slot b
      , "  " ++ cc ++ " r10b", "  movzx r10, r10b", "  mov " ++ slot d ++ ", r10" ]
    loadArg reg a = [ "  mov " ++ reg ++ ", " ++ slot a ]
    memLoad d b off =
      [ "  mov r10, " ++ slot b
      , "  mov rax, [r10 + " ++ show off ++ "]"
      , "  mov " ++ slot d ++ ", rax"
      ]
    memStore b s off =
      [ "  mov r10, " ++ slot b
      , "  mov rax, " ++ slot s
      , "  mov [r10 + " ++ show off ++ "], rax"
      ]
    ixLoad d b x =
      [ "  mov r10, " ++ slot b
      , "  mov r11, " ++ slot x
      , "  shl r11, 3"
      , "  add r10, r11"
      , "  mov rax, [r10]"
      , "  mov " ++ slot d ++ ", rax"
      ]
    ixStore b x s =
      [ "  mov r10, " ++ slot b
      , "  mov r11, " ++ slot x
      , "  shl r11, 3"
      , "  add r10, r11"
      , "  mov rax, " ++ slot s
      , "  mov [r10], rax"
      ]
    fieldIx fd onKnown onMissing = case Map.lookup fd fields of
      Just ix -> onKnown (8 * ix)
      Nothing -> onMissing

poolLabel :: Map String String -> String -> String
poolLabel lm s = Map.findWithDefault "LStr0" s lm

emitAArch64 :: LIRProg -> String
emitAArch64 prog = unlines (header ++ poolLines ++ [".text"] ++ concatMap func (lpFuncs prog) ++ runtime)
  where
    fields = collectFields prog
    lm = poolLabels prog
    ss = poolStrings prog
    header = [ ".data" ]
    poolLines =
      concatMap (\(i, s) -> [ "LStr" ++ show i ++ ":", "  .asciz " ++ cQuoted s ]) (zip [0 ..] ss)
        ++ [ "LfmtI:", "  .asciz \"%lld\\n\""
           , "LfmtN:", "  .asciz \"\\n\""
           ]
    func f = emitA64Func lm fields f
    runtime =
      [ "lir_alloc:", "  lsl x0, x0, #3", "  b malloc", ""
      , "lir_dealloc:", "  b free", ""
      , "lir_struct_new:", "  mov w1, #8", "  b calloc", ""
      , "lir_region:", "  ret", ""
      , "lir_puts:", "  mov w1, #65535", "  cmp x0, x1", "  b.gt .Lpstr", ".Lpint:", "  mov x1, x0", "  adrp x0, LfmtI", "  add x0, x0, :lo12:LfmtI", "  b printf", ""
      , ".Lpstr:", "  b puts", ""
      , "lir_putsep:", "  adrp x0, LfmtN", "  add x0, x0, :lo12:LfmtN", "  b puts", ""
      ]

emitA64Func :: Map String String -> Map String Int -> LIRFunc -> [String]
emitA64Func lm fields f =
  [ ".globl " ++ lfName f
  , ".type " ++ lfName f ++ ", @function"
  , lfName f ++ ":"
  , "  stp x29, x30, [sp, #-16]!"
  , "  mov x29, sp"
  , "  sub sp, sp, #" ++ show (frameFor 8 (length (slotNames f)))
  ]
  ++ paramCopy
  ++ body
  ++ tailCode
  ++ [""]
  where
    slot n = case Map.lookup n (slotMap f) of
      Just i -> "[sp, #" ++ show (8 * i) ++ "]"
      Nothing -> "[sp, #0]"
    paramCopy = concat (zipWith one a64ArgRegs (lfParams f))
    one reg p = [ "  str " ++ reg ++ ", " ++ slot p ]
    body
      | length (lfParams f) > length a64ArgRegs = [ "  brk #0x1" ]
      | otherwise = concatMap (emitA64Instr lm fields (slotMap f)) (lfBody f)
    tailCode
      | endsClean = []
      | otherwise = [ "  mov x0, #0" ] ++ epilogue
    endsClean = case reverse (lfBody f) of
      (LIRet _ : _) -> True
      (LITailCall _ _ : _) -> True
      _ -> False
    epilogue = [ "  mov sp, x29", "  ldp x29, x30, [sp], #16", "  ret" ]

emitA64Instr :: Map String String -> Map String Int -> Map String Int -> LIRInstr -> [String]
emitA64Instr lm fields sm i = case i of
  LIConst d n -> int64ToMovs "x10" n ++ [ "  str x10, " ++ slot d ]
  LIFConst d v -> int64ToMovs "x10" (fromIntegral (castDouble v)) ++ [ "  str x10, " ++ slot d ]
  LIStr d s -> strLoad d (poolLabel lm s)
  LISym d s -> strLoad d (poolLabel lm s)
  LINil d -> [ "  str xzr, " ++ slot d ]
  LIMove d s -> [ "  ldr x10, " ++ slot s, "  str x10, " ++ slot d ]
  LIAdd d a b -> binop "add" d a b
  LISub d a b -> binop "sub" d a b
  LIMul d a b -> binop "mul" d a b
  LIDiv d a b -> binop "sdiv" d a b
  LIMod d a b ->
    [ "  ldr x9, " ++ slot a, "  ldr x10, " ++ slot b, "  sdiv x11, x9, x10", "  msub x9, x10, x11, x9", "  str x9, " ++ slot d ]
  LINeg d a -> [ "  ldr x10, " ++ slot a, "  neg x10, x10", "  str x10, " ++ slot d ]
  LIEq d a b -> cmpset "eq" d a b
  LINEq d a b -> cmpset "ne" d a b
  LILt d a b -> cmpset "lt" d a b
  LIGt d a b -> cmpset "gt" d a b
  LILe d a b -> cmpset "le" d a b
  LIGe d a b -> cmpset "ge" d a b
  LIAnd d a b -> binop "and" d a b
  LIOr d a b -> binop "orr" d a b
  LINot d a -> [ "  ldr x10, " ++ slot a, "  cmp x10, #0", "  cset x10, eq", "  str x10, " ++ slot d ]
  LIJmp l -> [ "  b " ++ l ]
  LIJmpIf t c fl -> [ "  ldr x10, " ++ slot c, "  cbnz x10, " ++ t, "  b " ++ fl ]
  LILabel l -> [ l ++ ":" ]
  LICall d fn as
    | length as > length a64ArgRegs -> [ "  brk #0x1" ]
    | otherwise ->
        concat (zipWith loadArg a64ArgRegs as)
          ++ [ "  bl " ++ fn, "  str x0, " ++ slot d ]
  LITailCall fn as
    | length as > length a64ArgRegs -> [ "  brk #0x1" ]
    | otherwise ->
        concat (zipWith loadArg a64ArgRegs as)
          ++ [ "  mov sp, x29", "  ldp x29, x30, [sp], #16", "  b " ++ fn ]
  LIRet r -> [ "  ldr x0, " ++ slot r ] ++ epilogue
  LIAlloc d n -> int64ToMovs "x0" n ++ [ "  bl lir_alloc", "  str x0, " ++ slot d ]
  LIFree p -> [ "  ldr x0, " ++ slot p, "  bl lir_dealloc" ]
  LILoad d b o -> offLoad d b (8 * o)
  LIStore b o s -> offStore b s (8 * o)
  LILoadIx d b x -> ixLoad d b x
  LIStoreIx b x s -> ixStore b x s
  LILoadField _ _ _ -> [ "  brk #0x1" ]
  LIStoreField _ _ _ -> [ "  brk #0x1" ]
  LIRef d s ->
    [ "  mov w0, #1", "  bl lir_alloc", "  ldr x10, " ++ slot s, "  str x10, [x0]", "  str x0, " ++ slot d ]
  LIDeref d s -> [ "  ldr x10, " ++ slot s, "  ldr x0, [x10]", "  str x0, " ++ slot d ]
  LIRegionEnter _ -> [ "  bl lir_region" ]
  LIRegionExit _ -> [ "  bl lir_region" ]
  LIStructNew d fs -> int64ToMovs "x0" (fromIntegral (length fs)) ++ [ "  bl lir_struct_new", "  str x0, " ++ slot d ]
  LIStructGet d fd o -> fieldIx fd (\off -> offLoad d o off) [ "  brk #0x1" ]
  LIStructSet o fd s -> fieldIx fd (\off -> offStore o s off) [ "  brk #0x1" ]
  LIMakeClosure _ _ _ -> [ "  brk #0x1" ]
  LIApplyClosure _ _ _ -> [ "  brk #0x1" ]
  LIRange d a b incl ->
    [ "  mov w0, #3", "  bl lir_struct_new", "  str x0, " ++ slot d
    , "  ldr x10, " ++ slot a, "  str x10, [x0]"
    , "  ldr x10, " ++ slot b, "  str x10, [x0, #8]"
    , "  mov x11, #" ++ (if incl then "1" else "0"), "  str x11, [x0, #16]"
    ]
  LITrap _ -> [ "  brk #0x1" ]
  where
    slot n = case Map.lookup n sm of
      Just ix -> "[sp, #" ++ show (8 * ix) ++ "]"
      Nothing -> "[sp, #0]"
    strLoad d lbl =
      [ "  adrp x10, " ++ lbl, "  add x10, x10, :lo12:" ++ lbl, "  str x10, " ++ slot d ]
    binop op d a b =
      [ "  ldr x10, " ++ slot a, "  ldr x11, " ++ slot b, "  " ++ op ++ " x10, x10, x11", "  str x10, " ++ slot d ]
    cmpset cc d a b =
      [ "  ldr x10, " ++ slot a, "  ldr x11, " ++ slot b
      , "  cmp x10, x11", "  cset x10, " ++ cc, "  str x10, " ++ slot d ]
    loadArg reg a = [ "  ldr " ++ reg ++ ", " ++ slot a ]
    offLoad d b off
      | off >= 0 && off <= 4095 =
          [ "  ldr x10, " ++ slot b, "  ldr x0, [x10, #" ++ show off ++ "]", "  str x0, " ++ slot d ]
      | otherwise =
          int64ToMovs "x11" (fromIntegral off)
            ++ [ "  ldr x10, " ++ slot b, "  add x10, x10, x11", "  ldr x0, [x10]", "  str x0, " ++ slot d ]
    offStore b s off
      | off >= 0 && off <= 4095 =
          [ "  ldr x10, " ++ slot b, "  ldr x11, " ++ slot s, "  str x11, [x10, #" ++ show off ++ "]" ]
      | otherwise =
          int64ToMovs "x11" (fromIntegral off)
            ++ [ "  ldr x10, " ++ slot b, "  add x10, x10, x11", "  ldr x11, " ++ slot s, "  str x11, [x10]" ]
    ixLoad d b x =
      [ "  ldr x10, " ++ slot b, "  ldr x11, " ++ slot x, "  lsl x11, x11, #3", "  add x10, x10, x11"
      , "  ldr x0, [x10]", "  str x0, " ++ slot d ]
    ixStore b x s =
      [ "  ldr x10, " ++ slot b, "  ldr x11, " ++ slot x, "  lsl x11, x11, #3", "  add x10, x10, x11"
      , "  ldr x11, " ++ slot s, "  str x11, [x10]" ]
    epilogue = [ "  mov sp, x29", "  ldp x29, x30, [sp], #16", "  ret" ]
    fieldIx fd onKnown onMissing = case Map.lookup fd fields of
      Just ix -> onKnown (8 * ix)
      Nothing -> onMissing

emitArm32 :: LIRProg -> String
emitArm32 prog = unlines (header ++ poolLines ++ [".text"] ++ concatMap func (lpFuncs prog) ++ runtime)
  where
    fields = collectFields prog
    lm = poolLabels prog
    ss = poolStrings prog
    header = [ ".syntax unified", ".data" ]
    poolLines =
      concatMap (\(i, s) -> [ "LStr" ++ show i ++ ":", "  .asciz " ++ cQuoted s ]) (zip [0 ..] ss)
        ++ [ "LfmtD:", "  .asciz \"%d\\n\""
           , "LfmtN:", "  .asciz \"\\n\""
           ]
    func f = emitArm32Func lm fields f
    runtime =
      [ "lir_alloc:", "  lsl r0, r0, #2", "  b malloc", ""
      , "lir_dealloc:", "  b free", ""
      , "lir_struct_new:", "  mov r1, #4", "  b calloc", ""
      , "lir_region:", "  bx lr", ""
      , "lir_puts:", "  cmp r0, #0", "  blt .Lpint", "  movw r1, #65535", "  cmp r0, r1", "  bhi .Lpstr", ".Lpint:", "  mov r1, r0", "  ldr r0, =LfmtD", "  b printf", ""
      , ".Lpstr:", "  b puts", ""
      , "lir_putsep:", "  ldr r0, =LfmtN", "  b puts", ""
      , "lir_sdiv:", "  push {r4, r5, r6, r7, lr}", "  sub sp, #4"
      , "  mov r4, #0", "  cmp r0, #0", "  bge .Lsd1", "  neg r0, r0", "  mov r4, #1"
      , ".Lsd1:", "  cmp r1, #0", "  bge .Lsd2", "  neg r1, r1", "  eor r4, r4, #1"
      , ".Lsd2:", "  cmp r1, #0", "  beq .Lsdz"
      , "  mov r5, #0", "  mov r6, #0", "  mov r12, #31"
      , ".Lsd3:", "  lsl r5, r5, #1", "  lsr r7, r0, r12", "  and r7, r7, #1", "  orr r5, r5, r7"
      , "  cmp r5, r1", "  blo .Lsd4", "  sub r5, r5, r1"
      , "  mov r7, #1", "  lsl r7, r7, r12", "  orr r6, r6, r7"
      , ".Lsd4:", "  subs r12, r12, #1", "  bpl .Lsd3"
      , "  mov r0, r6", "  cmp r4, #0", "  beq .Lsd5", "  neg r0, r0"
      , ".Lsd5:", "  add sp, #4", "  pop {r4, r5, r6, r7, pc}"
      , ".Lsdz:", "  mov r0, #0", "  add sp, #4", "  pop {r4, r5, r6, r7, pc}", ""
      , "lir_smod:", "  push {r4, r5, r6, r7, lr}", "  sub sp, #4"
      , "  mov r5, r0", "  mov r4, #0", "  cmp r0, #0", "  bge .Lsm1", "  neg r0, r0", "  mov r4, #1"
      , ".Lsm1:", "  cmp r1, #0", "  bge .Lsm2", "  neg r1, r1"
      , ".Lsm2:", "  cmp r1, #0", "  beq .Lsmz"
      , "  mov r5, #0", "  mov r6, #0", "  mov r12, #31"
      , ".Lsm3:", "  lsl r5, r5, #1", "  lsr r7, r0, r12", "  and r7, r7, #1", "  orr r5, r5, r7"
      , "  cmp r5, r1", "  blo .Lsm4", "  sub r5, r5, r1"
      , ".Lsm4:", "  subs r12, r12, #1", "  bpl .Lsm3"
      , "  mov r0, r5", "  cmp r4, #0", "  beq .Lsm5", "  neg r0, r0"
      , ".Lsm5:", "  add sp, #4", "  pop {r4, r5, r6, r7, pc}"
      , ".Lsmz:", "  mov r0, r5", "  add sp, #4", "  pop {r4, r5, r6, r7, pc}", ""
      ]

emitArm32Func :: Map String String -> Map String Int -> LIRFunc -> [String]
emitArm32Func lm fields f =
  [ ".globl " ++ lfName f
  , ".type " ++ lfName f ++ ", %function"
  , lfName f ++ ":"
  , "  push {lr}"
  , "  sub sp, #" ++ show (arm32Frame (length (slotNames f)))
  ]
  ++ paramCopy
  ++ body
  ++ tailCode
  ++ [""]
  where
    sm = slotMap f
    fr = arm32Frame (length (slotNames f))
    slot n = case Map.lookup n sm of
      Just i -> "[sp, #" ++ show (4 * i) ++ "]"
      Nothing -> "[sp, #0]"
    paramCopy = concat (zipWith one arm32ArgRegs (lfParams f))
    one reg p = [ "  str " ++ reg ++ ", " ++ slot p ]
    body
      | length (lfParams f) > length arm32ArgRegs = [ "  bkpt #0x1" ]
      | otherwise = concatMap (emitArm32Instr lm fields sm fr) (lfBody f)
    tailCode
      | endsClean = []
      | otherwise = [ "  movs r0, #0" ] ++ epilogue
    endsClean = case reverse (lfBody f) of
      (LIRet _ : _) -> True
      (LITailCall _ _ : _) -> True
      _ -> False
    epilogue = [ "  ldr lr, [sp, #" ++ show fr ++ "]", "  add sp, #" ++ show (fr + 4), "  bx lr" ]

emitArm32Instr :: Map String String -> Map String Int -> Map String Int -> Int -> LIRInstr -> [String]
emitArm32Instr lm fields sm fr i = case i of
  LIConst d n -> arm32Imm "r12" n ++ [ "  str r12, " ++ slot d ]
  LIFConst d v -> arm32Imm "r12" (fromIntegral (castDouble v)) ++ [ "  str r12, " ++ slot d ]
  LIStr d s -> poolLoad d s
  LISym d s -> poolLoad d s
  LINil d -> [ "  movs r12, #0", "  str r12, " ++ slot d ]
  LIMove d s -> [ "  ldr r12, " ++ slot s, "  str r12, " ++ slot d ]
  LIAdd d a b -> binop "add" d a b
  LISub d a b -> binop "sub" d a b
  LIMul d a b ->
    [ "  ldr r12, " ++ slot a, "  ldr r0, " ++ slot b, "  mul r12, r0, r12", "  str r12, " ++ slot d ]
  LIDiv d a b ->
    [ "  ldr r0, " ++ slot a, "  ldr r1, " ++ slot b, "  bl lir_sdiv", "  str r0, " ++ slot d ]
  LIMod d a b ->
    [ "  ldr r0, " ++ slot a, "  ldr r1, " ++ slot b, "  bl lir_smod", "  str r0, " ++ slot d ]
  LINeg d a -> [ "  ldr r12, " ++ slot a, "  neg r12, r12", "  str r12, " ++ slot d ]
  LIEq d a b -> cmpset "eq" "ne" d a b
  LINEq d a b -> cmpset "ne" "eq" d a b
  LILt d a b -> cmpset "lt" "ge" d a b
  LIGt d a b -> cmpset "gt" "le" d a b
  LILe d a b -> cmpset "le" "gt" d a b
  LIGe d a b -> cmpset "ge" "lt" d a b
  LIAnd d a b -> binop "and" d a b
  LIOr d a b -> binop "orr" d a b
  LINot d a ->
    [ "  ldr r12, " ++ slot a, "  cmp r12, #0", "  moveq r12, #1", "  movne r12, #0", "  str r12, " ++ slot d ]
  LIJmp l -> [ "  b " ++ l ]
  LIJmpIf t c fl -> [ "  ldr r12, " ++ slot c, "  cmp r12, #0", "  bne " ++ t, "  b " ++ fl ]
  LILabel l -> [ l ++ ":" ]
  LICall d fn as
    | length as > 4 -> [ "  bkpt #0x1" ]
    | otherwise ->
        concat (zipWith loadArg arm32ArgRegs as)
          ++ [ "  bl " ++ fn, "  str r0, " ++ slot d ]
  LITailCall fn as
    | length as > 4 -> [ "  bkpt #0x1" ]
    | otherwise ->
        concat (zipWith loadArg arm32ArgRegs as)
          ++ [ "  ldr lr, [sp, #" ++ show fr ++ "]", "  add sp, #" ++ show (fr + 4), "  b " ++ fn ]
  LIRet r ->
    [ "  ldr r0, " ++ slot r
    , "  ldr lr, [sp, #" ++ show fr ++ "]"
    , "  add sp, #" ++ show (fr + 4)
    , "  bx lr"
    ]
  LIAlloc d n -> arm32Imm "r0" n ++ [ "  bl lir_alloc", "  str r0, " ++ slot d ]
  LIFree p -> [ "  ldr r0, " ++ slot p, "  bl lir_dealloc" ]
  LILoad d b o -> offLoad d b (4 * o)
  LIStore b o s -> offStore b s (4 * o)
  LILoadIx d b x -> ixLoad d b x
  LIStoreIx b x s -> ixStore b x s
  LILoadField _ _ _ -> [ "  bkpt #0x1" ]
  LIStoreField _ _ _ -> [ "  bkpt #0x1" ]
  LIRef d s ->
    [ "  movs r0, #1", "  bl lir_alloc", "  ldr r1, " ++ slot s, "  str r1, [r0]", "  str r0, " ++ slot d ]
  LIDeref d s -> [ "  ldr r12, " ++ slot s, "  ldr r0, [r12]", "  str r0, " ++ slot d ]
  LIRegionEnter _ -> [ "  bl lir_region" ]
  LIRegionExit _ -> [ "  bl lir_region" ]
  LIStructNew d fs -> arm32Imm "r0" (fromIntegral (length fs)) ++ [ "  bl lir_struct_new", "  str r0, " ++ slot d ]
  LIStructGet d fd o -> fieldIx fd (\off -> offLoad d o off) [ "  bkpt #0x1" ]
  LIStructSet o fd s -> fieldIx fd (\off -> offStore o s off) [ "  bkpt #0x1" ]
  LIMakeClosure _ _ _ -> [ "  bkpt #0x1" ]
  LIApplyClosure _ _ _ -> [ "  bkpt #0x1" ]
  LIRange d a b incl ->
    [ "  movs r0, #3", "  bl lir_struct_new", "  str r0, " ++ slot d
    , "  ldr r12, " ++ slot a, "  str r12, [r0]"
    , "  ldr r12, " ++ slot b, "  str r12, [r0, #4]"
    , "  movs r1, #" ++ (if incl then "1" else "0"), "  str r1, [r0, #8]"
    ]
  LITrap _ -> [ "  bkpt #0x1" ]
  where
    slot n = case Map.lookup n sm of
      Just ix -> "[sp, #" ++ show (4 * ix) ++ "]"
      Nothing -> "[sp, #0]"
    poolLoad d s = [ "  ldr r12, =" ++ poolLabel lm s, "  str r12, " ++ slot d ]
    binop op d a b =
      [ "  ldr r12, " ++ slot a, "  ldr r0, " ++ slot b, "  " ++ op ++ " r12, r12, r0", "  str r12, " ++ slot d ]
    cmpset cc ncc d a b =
      [ "  ldr r12, " ++ slot a, "  ldr r0, " ++ slot b, "  cmp r12, r0"
      , "  mov" ++ cc ++ " r12, #1", "  mov" ++ ncc ++ " r12, #0", "  str r12, " ++ slot d ]
    loadArg reg a = [ "  ldr " ++ reg ++ ", " ++ slot a ]
    offLoad d b off
      | off >= 0 && off <= 4095 =
          [ "  ldr r12, " ++ slot b, "  ldr r0, [r12, #" ++ show off ++ "]", "  str r0, " ++ slot d ]
      | otherwise =
          arm32Imm "r0" (fromIntegral off)
            ++ [ "  ldr r12, " ++ slot b, "  add r12, r12, r0", "  ldr r0, [r12]", "  str r0, " ++ slot d ]
    offStore b s off
      | off >= 0 && off <= 4095 =
          [ "  ldr r12, " ++ slot b, "  ldr r0, " ++ slot s, "  str r0, [r12, #" ++ show off ++ "]" ]
      | otherwise =
          arm32Imm "r0" (fromIntegral off)
            ++ [ "  ldr r12, " ++ slot b, "  add r12, r12, r0", "  ldr r0, " ++ slot s, "  str r0, [r12]" ]
    ixLoad d b x =
      [ "  ldr r12, " ++ slot b, "  ldr r0, " ++ slot x, "  lsl r0, r0, #2", "  add r12, r12, r0"
      , "  ldr r0, [r12]", "  str r0, " ++ slot d ]
    ixStore b x s =
      [ "  ldr r12, " ++ slot b, "  ldr r0, " ++ slot x, "  lsl r0, r0, #2", "  add r12, r12, r0"
      , "  ldr r0, " ++ slot s, "  str r0, [r12]" ]
    fieldIx fd onKnown onMissing = case Map.lookup fd fields of
      Just ix -> onKnown (4 * ix)
      Nothing -> onMissing


doubleToBits :: Double -> Int64
doubleToBits d = fromIntegral (castDouble d)

llvmExternDecls :: [String]
llvmExternDecls =
  [ "declare i64 @str_new(i8*)"
  , "declare i64 @sym_new(i8*)"
  , "declare i64 @nil_new()"
  , "declare i64 @alloc(i64)"
  , "declare i64 @dealloc(i64)"
  , "declare i64 @struct_new(i64)"
  , "declare i64 @closure_new(i64, i64, i64, i64, i64, i64)"
  , "declare i64 @closure_apply(i64, i64, i64, i64, i64)"
  , "declare void @region_enter(i64)"
  , "declare void @region_exit(i64)"
  , "declare i64 @lir_trap(i8*)"
  , "declare i64 @f64_to_bits(double)"
  , "declare double @bits_to_f64(i64)"
  , "declare i64 @lir_range(i64, i64, i64)"
  , "declare i64 @lir_puts(i64)"
  , "declare i64 @lir_putsep()"
  , ""
  ]

llvmEscBytes :: String -> String
llvmEscBytes s = concatMap eb (concatMap utf8Bytes s)
  where
    eb b
      | b >= 0x20 && b <= 0x7e && b /= 0x5c && b /= 0x22 = [chr b]
      | b == 0x5c = "\\\\"
      | otherwise = '\\' : [hexDigit (b `shiftR` 4), hexDigit (b .&. 15)]

llvmStrDef :: Int -> String -> String
llvmStrDef i s =
  "@.str." ++ show i ++ " = private unnamed_addr constant [" ++ show (length (concatMap utf8Bytes s) + 1) ++ " x i8] c\"" ++ llvmEscBytes s ++ "\\00\""

data LESt = LESt
  { leStrs :: Map String Int
  , leDefs :: [String]
  , leTemp :: !Int
  , leTerm :: !Bool
  , leOut :: [String]
  }

type LEM = State LESt

emitLLVM :: LIRProg -> String
emitLLVM prog = unlines
  ([ "; Raskell LLVM IR"
   , "; portable i64 value model, memory-based lowering"
   , ""
   ] ++ llvmExternDecls ++ reverse (leDefs sF) ++ reverse (leOut sF))
  where
    known = Set.union (definedNames prog) helperNames
    s0 = LESt Map.empty [] 0 False []
    (_, sF) = runState (mapM_ (emitLLVMFunc prog known) (lpFuncs prog)) s0

emitLL :: String -> LEM ()
emitLL l = modify (\s -> s { leOut = l : leOut s })

llvmNewTemp :: LEM String
llvmNewTemp = do
  n <- gets leTemp
  modify (\s -> s { leTemp = n + 1 })
  return ("%x" ++ show n)

llvmStrRef :: String -> LEM String
llvmStrRef s = do
  existing <- gets (Map.lookup s . leStrs)
  case existing of
    Just i -> return ("@.str." ++ show i)
    Nothing -> do
      i <- gets (Map.size . leStrs)
      modify (\st -> st { leStrs = Map.insert s i (leStrs st), leDefs = llvmStrDef i s : leDefs st })
      return ("@.str." ++ show i)

llvmLoad :: String -> LEM String
llvmLoad sl = do
  t <- llvmNewTemp
  emitLL ("  " ++ t ++ " = load i64, i64* %" ++ sl)
  return t

llvmStore :: String -> String -> LEM ()
llvmStore sl v = emitLL ("  store i64 " ++ v ++ ", i64* %" ++ sl)

llvmCall :: String -> [String] -> LEM String
llvmCall fn args = do
  t <- llvmNewTemp
  emitLL ("  " ++ t ++ " = call i64 @" ++ fn ++ "(" ++ intercalate ", " args ++ ")")
  return t

llvmCallVoid :: String -> [String] -> LEM ()
llvmCallVoid fn args = emitLL ("  call void @" ++ fn ++ "(" ++ intercalate ", " args ++ ")")

emitLLVMFunc :: LIRProg -> Set String -> LIRFunc -> LEM ()
emitLLVMFunc prog known f = do
  modify (\s -> s { leTemp = 0, leTerm = False })
  let ps = lfParams f
      slots = slotNames f
      sig = "define i64 @" ++ lfName f ++ "(" ++ intercalate ", " (map (\k -> "i64 %p" ++ show k) [0 .. length ps - 1]) ++ ") {"
  emitLL sig
  emitLL "entry:"
  mapM_ (\sl -> emitLL ("  %" ++ sl ++ " = alloca i64")) slots
  mapM_ (\(k, sl) -> emitLL ("  store i64 %p" ++ show k ++ ", i64* %" ++ sl)) (zip [0 ..] ps)
  mapM_ (\sl -> emitLL ("  store i64 0, i64* %" ++ sl)) (drop (length ps) slots)
  mapM_ (emitLLVMInstr prog known) (lfBody f)
  tm <- gets leTerm
  if not tm
    then emitLL "  ret i64 0"
    else return ()
  emitLL "}"

emitLLVMInstr :: LIRProg -> Set String -> LIRInstr -> LEM ()
emitLLVMInstr prog known i = do
  tm <- gets leTerm
  if tm && not (isLbl i)
    then return ()
    else emitIt
  where
    isLbl (LILabel _) = True
    isLbl _ = False
    emitIt = case i of
      LILabel l -> do
        tm2 <- gets leTerm
        if tm2
          then return ()
          else emitLL ("  br label %" ++ l)
        modify (\s -> s { leTerm = False })
        emitLL (l ++ ":")
      LIConst d n -> llvmStore d (show n)
      LIFConst d x -> llvmStore d (show (doubleToBits x))
      LIStr d s -> do
        g <- llvmStrRef s
        t <- llvmCall "str_new" ["i8* " ++ g]
        llvmStore d t
      LISym d s -> do
        g <- llvmStrRef s
        t <- llvmCall "sym_new" ["i8* " ++ g]
        llvmStore d t
      LINil d -> do
        t <- llvmCall "nil_new" []
        llvmStore d t
      LIMove d s -> do
        v <- llvmLoad s
        llvmStore d v
      LIAdd d a b -> llvmBin "add" d a b
      LISub d a b -> llvmBin "sub" d a b
      LIMul d a b -> llvmBin "mul" d a b
      LIDiv d a b -> llvmBin "sdiv" d a b
      LIMod d a b -> llvmBin "srem" d a b
      LINeg d a -> do
        v <- llvmLoad a
        t <- llvmNewTemp
        emitLL ("  " ++ t ++ " = sub i64 0, " ++ v)
        llvmStore d t
      LIEq d a b -> llvmCmp "eq" d a b
      LINEq d a b -> llvmCmp "ne" d a b
      LILt d a b -> llvmCmp "slt" d a b
      LIGt d a b -> llvmCmp "sgt" d a b
      LILe d a b -> llvmCmp "sle" d a b
      LIGe d a b -> llvmCmp "sge" d a b
      LIAnd d a b -> llvmLogic "and" d a b
      LIOr d a b -> llvmLogic "or" d a b
      LINot d a -> do
        v <- llvmLoad a
        r <- llvmNewTemp
        emitLL ("  " ++ r ++ " = icmp eq i64 " ++ v ++ ", 0")
        w <- llvmNewTemp
        emitLL ("  " ++ w ++ " = zext i1 " ++ r ++ " to i64")
        llvmStore d w
      LIJmp l -> do
        emitLL ("  br label %" ++ l)
        terminate
      LIJmpIf t c fl -> do
        v <- llvmLoad c
        b <- llvmNewTemp
        emitLL ("  " ++ b ++ " = icmp ne i64 " ++ v ++ ", 0")
        emitLL ("  br i1 " ++ b ++ ", label %" ++ t ++ ", label %" ++ fl)
        terminate
      LICall d fn as
        | Set.member fn known -> do
            vs <- mapM llvmLoad as
            t <- llvmCall fn (map ("i64 " ++) vs)
            llvmStore d t
        | otherwise -> llvmTrapNow ("call to undefined function: " ++ fn)
      LITailCall fn as
        | Set.member fn known -> do
            vs <- mapM llvmLoad as
            t <- llvmNewTemp
            emitLL ("  " ++ t ++ " = tail call i64 @" ++ fn ++ "(" ++ intercalate ", " (map ("i64 " ++) vs) ++ ")")
            emitLL ("  ret i64 " ++ t)
            terminate
        | otherwise -> llvmTrapNow ("call to undefined function: " ++ fn)
      LIRet r -> do
        v <- llvmLoad r
        emitLL ("  ret i64 " ++ v)
        terminate
      LIAlloc d n -> do
        t <- llvmCall "alloc" ["i64 " ++ show n]
        llvmStore d t
      LIFree p -> do
        v <- llvmLoad p
        emitLL ("  call i64 @dealloc(i64 " ++ v ++ ")")
      LILoad d b o -> do
        vb <- llvmLoad b
        p <- llvmNewTemp
        emitLL ("  " ++ p ++ " = inttoptr i64 " ++ vb ++ " to i64*")
        g <- llvmNewTemp
        emitLL ("  " ++ g ++ " = getelementptr i64, i64* " ++ p ++ ", i64 " ++ show o)
        v <- llvmNewTemp
        emitLL ("  " ++ v ++ " = load i64, i64* " ++ g)
        llvmStore d v
      LIStore b o s -> do
        vb <- llvmLoad b
        vs <- llvmLoad s
        p <- llvmNewTemp
        emitLL ("  " ++ p ++ " = inttoptr i64 " ++ vb ++ " to i64*")
        g <- llvmNewTemp
        emitLL ("  " ++ g ++ " = getelementptr i64, i64* " ++ p ++ ", i64 " ++ show o)
        emitLL ("  store i64 " ++ vs ++ ", i64* " ++ g)
      LILoadIx d b x -> do
        vb <- llvmLoad b
        vx <- llvmLoad x
        p <- llvmNewTemp
        emitLL ("  " ++ p ++ " = inttoptr i64 " ++ vb ++ " to i64*")
        g <- llvmNewTemp
        emitLL ("  " ++ g ++ " = getelementptr i64, i64* " ++ p ++ ", i64 " ++ vx)
        v <- llvmNewTemp
        emitLL ("  " ++ v ++ " = load i64, i64* " ++ g)
        llvmStore d v
      LIStoreIx b x s -> do
        vb <- llvmLoad b
        vx <- llvmLoad x
        vs <- llvmLoad s
        p <- llvmNewTemp
        emitLL ("  " ++ p ++ " = inttoptr i64 " ++ vb ++ " to i64*")
        g <- llvmNewTemp
        emitLL ("  " ++ g ++ " = getelementptr i64, i64* " ++ p ++ ", i64 " ++ vx)
        emitLL ("  store i64 " ++ vs ++ ", i64* " ++ g)
      LILoadField _ _ _ -> llvmTrapNow "LILoadField"
      LIStoreField _ _ _ -> llvmTrapNow "LIStoreField"
      LIRef d s -> do
        box <- llvmCall "alloc" ["i64 1"]
        vs <- llvmLoad s
        p <- llvmNewTemp
        emitLL ("  " ++ p ++ " = inttoptr i64 " ++ box ++ " to i64*")
        emitLL ("  store i64 " ++ vs ++ ", i64* " ++ p)
        llvmStore d box
      LIDeref d s -> do
        vs <- llvmLoad s
        p <- llvmNewTemp
        emitLL ("  " ++ p ++ " = inttoptr i64 " ++ vs ++ " to i64*")
        v <- llvmNewTemp
        emitLL ("  " ++ v ++ " = load i64, i64* " ++ p)
        llvmStore d v
      LIRegionEnter _ -> emitLL "  call void @region_enter(i64 0)"
      LIRegionExit _ -> emitLL "  call void @region_exit(i64 0)"
      LIStructNew d fs -> do
        t <- llvmCall "struct_new" ["i64 " ++ show (length fs)]
        llvmStore d t
      LIStructGet d fd o -> case Map.lookup fd (collectFields prog) of
        Just ix -> do
          vo <- llvmLoad o
          p <- llvmNewTemp
          emitLL ("  " ++ p ++ " = inttoptr i64 " ++ vo ++ " to i64*")
          g <- llvmNewTemp
          emitLL ("  " ++ g ++ " = getelementptr i64, i64* " ++ p ++ ", i64 " ++ show ix)
          v <- llvmNewTemp
          emitLL ("  " ++ v ++ " = load i64, i64* " ++ g)
          llvmStore d v
        Nothing -> llvmTrapNow "unknown-field"
      LIStructSet o fd s -> case Map.lookup fd (collectFields prog) of
        Just ix -> do
          vo <- llvmLoad o
          vs <- llvmLoad s
          p <- llvmNewTemp
          emitLL ("  " ++ p ++ " = inttoptr i64 " ++ vo ++ " to i64*")
          g <- llvmNewTemp
          emitLL ("  " ++ g ++ " = getelementptr i64, i64* " ++ p ++ ", i64 " ++ show ix)
          emitLL ("  store i64 " ++ vs ++ ", i64* " ++ g)
        Nothing -> llvmTrapNow "unknown-field"
      LIMakeClosure d nm cs
        | Set.member nm (definedNames prog) -> do
            let n = length cs
            if n > 4
              then llvmTrapNow "closure-captures"
              else do
                fp <- llvmNewTemp
                emitLL ("  " ++ fp ++ " = ptrtoint ptr @" ++ nm ++ " to i64")
                cvs <- mapM llvmLoad cs
                let padded = cvs ++ replicate (4 - n) "0"
                t <- llvmCall "closure_new" (["i64 " ++ fp, "i64 " ++ show n] ++ map ("i64 " ++) padded)
                llvmStore d t
        | otherwise -> llvmTrapNow ("closure target not defined: " ++ nm)
      LIApplyClosure d cl as
        | length as > 4 -> llvmTrapNow "closure-arity"
        | otherwise -> do
            vcl <- llvmLoad cl
            avs <- mapM llvmLoad as
            let padded = avs ++ replicate (4 - length as) "0"
            t <- llvmCall "closure_apply" (("i64 " ++ vcl) : map ("i64 " ++) padded)
            llvmStore d t
      LIRange d a b incl -> do
        va <- llvmLoad a
        vb <- llvmLoad b
        t <- llvmCall "lir_range" ["i64 " ++ va, "i64 " ++ vb, "i64 " ++ (if incl then "1" else "0")]
        llvmStore d t
      LITrap m -> llvmTrapNow m
      _ -> llvmTrapNow "unrepresentable instruction"
    terminate = modify (\s -> s { leTerm = True })
    llvmTrapNow m = do
      g <- llvmStrRef m
      emitLL ("  call i64 @lir_trap(i8* " ++ g ++ ")")
      emitLL "  unreachable"
      terminate
    llvmBin op d a b = do
      va <- llvmLoad a
      vb <- llvmLoad b
      t <- llvmNewTemp
      emitLL ("  " ++ t ++ " = " ++ op ++ " i64 " ++ va ++ ", " ++ vb)
      llvmStore d t
    llvmCmp cc d a b = do
      va <- llvmLoad a
      vb <- llvmLoad b
      r <- llvmNewTemp
      emitLL ("  " ++ r ++ " = icmp " ++ cc ++ " i64 " ++ va ++ ", " ++ vb)
      w <- llvmNewTemp
      emitLL ("  " ++ w ++ " = zext i1 " ++ r ++ " to i64")
      llvmStore d w
    llvmLogic op d a b = do
      va <- llvmLoad a
      vb <- llvmLoad b
      ca <- llvmNewTemp
      emitLL ("  " ++ ca ++ " = icmp ne i64 " ++ va ++ ", 0")
      cb <- llvmNewTemp
      emitLL ("  " ++ cb ++ " = icmp ne i64 " ++ vb ++ ", 0")
      c <- llvmNewTemp
      emitLL ("  " ++ c ++ " = " ++ op ++ " i1 " ++ ca ++ ", " ++ cb)
      w <- llvmNewTemp
      emitLL ("  " ++ w ++ " = zext i1 " ++ c ++ " to i64")
      llvmStore d w
