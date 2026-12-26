module Middle.FromHIR (fromHIR) where

import AST.AST (Type (..), Lit (..))
import Data.List (foldl')
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import HIR.HIR
import Middle.IR

data OpenBlk = OpenBlk
  { obLabel :: String
  , obInstrs :: [MIRInstr]
  }

data LSt = LSt
  { stTemp :: !Int
  , stLabel :: !Int
  , stFuncs :: [MIRFunc]
  , stBlocks :: [MIRBlock]
  , stCur :: Maybe OpenBlk
  , stScope :: Map String MIRVal
  , stSlots :: [String]
  , stCallSet :: Set String
  , stArity :: Map String Int
  , stAbort :: Maybe String
  }

fromHIR :: HIRProg -> Maybe MIRProg
fromHIR tops = Just (buildProg tops)

buildProg :: HIRProg -> MIRProg
buildProg tops =
  let binds = [b | HTBind b <- tops]
      stmts = [e | HTStmt e <- tops]
      userNames = Set.fromList (map hbName binds ++ ["main"])
      names = dedupNames (map (renameMain userNames) (map hbName binds))
      callSet = Set.fromList names
      arityMap = foldl' stepA Map.empty (zip names binds)
      st0 = LSt 0 0 [] [] Nothing Map.empty [] callSet arityMap Nothing
      st1 = bindLoop binds names st0
      (st2, mainFunc) = lowerMain stmts st1
  in MIRProg
      { mpFuncs = reverse (stFuncs st2) ++ [mainFunc]
      , mpEntry = "main"
      }
  where
    stepA m (n, b)
      | Map.member n m = m
      | otherwise = Map.insert n (length (hbParams b)) m

bindLoop :: [HIRBind] -> [String] -> LSt -> LSt
bindLoop [] _ st = st
bindLoop (b : bs) (n : ns) st =
  let pvals = map paramVal (hbParams b)
      (st1, f) = nestedFn n pvals (hbBody b) st (\r -> MROpaqueBind r b)
      st2 = case mfOpaque f of
              Nothing -> st1
              Just _ -> st1 { stFuncs = f : stFuncs st1 }
  in bindLoop bs ns st2
bindLoop _ [] st = st

lowerMain :: [HIRExpr] -> LSt -> (LSt, MIRFunc)
lowerMain stmts st =
  let (entry, st1) = freshL st
      st2 = openB entry st1
      st3 = stmtLoop stmts st2
      (v, st4) = freshT TyInt st3
      st5 = emitI (MConst v 0) st4
      st6 = closeB (MRet v) st5
  in (st6, MIRFunc "main" [] (slotVals st6) (reverse (stBlocks st6)) Nothing)

stmtLoop :: [HIRExpr] -> LSt -> LSt
stmtLoop [] st = st
stmtLoop (e : es) st =
  let snap = st
      (st1, _) = lowE e st
  in case stAbort st1 of
       Nothing -> stmtLoop es st1
       Just _ ->
         let (sname, st2) = genName "_stmt" st1
             (st3, ofn) = nestedFn sname [] e st2 (\r -> MROpaqueExpr r e)
             st4 = snap { stTemp = stTemp st3
                        , stLabel = stLabel st3
                        , stFuncs = ofn : stFuncs snap
                        , stAbort = Nothing
                        }
             (v, st5) = freshTy st4
             st6 = emitI (MCall v sname []) st5
         in stmtLoop es st6

nestedFn :: String -> [MIRVal] -> HIRExpr -> LSt -> (String -> MROpaque) -> (LSt, MIRFunc)
nestedFn fname pvals body st payloadFn =
  let (entry, st1) = freshL st
      scope0 = Map.fromList [(mvName p, p) | p <- pvals]
      st2 = st1 { stBlocks = []
                , stCur = Just (OpenBlk entry [])
                , stScope = scope0
                , stSlots = []
                , stAbort = Nothing
                }
      (st3, v) = lowE body st2
      st4 = closeRet v st3
      abort = stAbort st4
      f = case abort of
            Nothing -> MIRFunc fname pvals (slotVals st4) (reverse (stBlocks st4)) Nothing
            Just r -> MIRFunc fname [] [] [] (Just (payloadFn r))
      stf = st { stTemp = stTemp st4
               , stLabel = stLabel st4
               , stFuncs = if abort == Nothing then f : stFuncs st4 else stFuncs st
               , stAbort = abort
               }
  in (stf, f)

lowLambda :: [HIRParam] -> HIRExpr -> Type -> LSt -> (LSt, MIRVal)
lowLambda params body ty st =
  let pnames = map hpName params
      capNames = Set.toList (Set.difference (freeIn body) (Set.fromList pnames))
      capVals = map (\c -> Map.findWithDefault (MIRVal c TyAny) c (stScope st)) capNames
      pvals = map paramVal params
      (fname, st1) = genName "_lam" st
      (st2, _) = nestedFn fname (capVals ++ pvals) body st1 (\r -> MROpaqueExpr r body)
      (v, st3) = freshT ty st2
      st4 = emitI (MClosure v fname capVals) st3
  in (st4, v)

dummyVal :: MIRVal
dummyVal = MIRVal "_abort" TyAny

lowE :: HIRExpr -> LSt -> (LSt, MIRVal)
lowE e st
  | stAbort st /= Nothing = (st, dummyVal)
  | otherwise = case e of
      HLit l -> lowLit l st
      HVar n ty -> (st, Map.findWithDefault (MIRVal n ty) n (stScope st))
      HGlobal n ty -> (st, MIRVal n ty)
      HList es ty ->
        let (st1, vals) = lowAll es st
            (v, st2) = freshT (pickType ty (TyList TyAny)) st1
            st3 = emitI (MList v vals) st2
        in (st3, v)
      HDict kvs _ _ ->
        let (st1, kvs1) = pairGo kvs st
            (v, st2) = freshT TyAny st1
            st3 = emitI (MDict v kvs1) st2
        in (st3, v)
      HRecord fs mfields ->
        let names = map fst fs
            (v, st1) = freshT (TyRecord [(f, Map.findWithDefault TyAny f mfields) | (f, _) <- fs]) st
            st2 = emitI (MStructNew v names) st1
            st3 = fieldGo fs st2 v
        in (st3, v)
      HRange a b incl ty ->
        let (st1, ta) = lowE a st
            (st2, tb) = lowE b st1
            (v, st3) = freshT (pickType ty (TyList TyInt)) st2
            st4 = emitI (MRange v ta tb incl) st3
        in (st4, v)
      HInterp ps _ ->
        let (v0, st1) = freshT TyStr st
            st2 = emitI (MStr v0 "") st1
            (st3, v) = interpGo ps v0 st2
        in (st3, v)
      HLambda params body _ ty -> lowLambda params body ty st
      HCall f args _ ty -> lowCall f args ty st
      HInfix op a b ty
        | op == "&&" -> lowAnd a b st
        | op == "||" -> lowOr a b st
        | otherwise ->
            let (st1, ta) = lowE a st
                (st2, tb) = lowE b st1
                (v, st3) = freshT (pickType ty (binType op ta tb)) st2
                st4 = case infixInstr op v ta tb of
                  Just i -> emitI i st3
                  Nothing -> abortSt ("unknown-infix-" ++ op) st3
            in (st4, v)
      HMethod r name args _ ty ->
        let (st1, tr) = lowE r st
            (st2, as) = lowAll args st1
            (v, st3) = freshT (pickType ty TyAny) st2
            st4 = emitI (MMethod v name tr as) st3
        in (st4, v)
      HIndex a b ty ->
        let (st1, ta) = lowE a st
            (st2, tb) = lowE b st1
            (v, st3) = freshT (pickType ty TyAny) st2
            st4 = emitI (MIndex v ta tb) st3
        in (st4, v)
      HStoreIndex a b c _ ->
        let (st1, ta) = lowE a st
            (st2, tb) = lowE b st1
            (st3, tc) = lowE c st2
            st4 = emitI (MStoreIndex ta tb tc) st3
        in (st4, tc)
      HIf c a b ty -> lowIf c a b ty st
      HCase s alts _
        | any (\(p, _, _) -> not (patSupported p)) alts ->
            (abortSt "case-pattern" st, dummyVal)
        | otherwise -> lowCase s alts st
      HLet bs body _ -> lowLet bs body st
      HLetRec bs body _
        | groupRecursive bs -> (abortSt "letrec-self-reference" st, dummyVal)
        | otherwise -> lowLet bs body st
      HSeq es _ -> seqLower es st
      HAssign n x _ -> assignLike n x st
      HVarDecl n _ x _ _ -> assignLike n x st
      HVarMut n _ x _ _ -> assignLike n x st
      HSet n x _ -> assignLike n x st
      HRef x _ ->
        let (st1, tx) = lowE x st
            (v, st2) = freshT (TyRef TyAny) st1
            st3 = emitI (MRef v tx) st2
        in (st3, v)
      HDeref x ty ->
        let (st1, tx) = lowE x st
            (v, st2) = freshT (pickType ty TyAny) st1
            st3 = emitI (MDeref v tx) st2
        in (st3, v)
      HRaw _ es _ -> seqLower es st
      HRawBlock es _ -> seqLower es st
      HTypeAs x _ -> lowE x st
      HTry body var handler _ -> lowTry body var handler st
      HThrow x _ ->
        let (st1, tx) = lowE x st
            (v, st2) = freshTy st1
            st3 = emitI (MCall v "raise" [tx]) st2
        in (st3, v)
      HWith x _ _ -> lowE x st
      HStructuralAccess x field ty ->
        let (st1, tx) = lowE x st
            (v, st2) = freshT (pickType ty TyAny) st1
            st3 = emitI (MStructGet v tx field) st2
        in (st3, v)
      HStructuralUpdate x field v0 _ ->
        let (st1, to) = lowE x st
            (st2, tv) = lowE v0 st1
            st3 = emitI (MStructSet to field tv) st2
        in (st3, to)
      HRegionEnter reg x _ ->
        let st1 = emitI (MRegionEnter (rName reg)) st
            (st2, v) = lowE x st1
        in (st2, v)
      HRegionExit r _ ->
        let st1 = emitI (MRegionExit r) st
            (v, st2) = freshT TyNil st1
            st3 = emitI (MNil v) st2
        in (st3, v)
      HAlloc n _ ->
        let (v, st1) = freshTy st
        in (emitI (MAlloc v (fromIntegral n)) st1, v)
      HFree x _ ->
        let (st1, tx) = lowE x st
            st2 = emitI (MFree tx) st1
            (v, st3) = freshT TyNil st2
            st4 = emitI (MNil v) st3
        in (st4, v)

lowLit :: Lit -> LSt -> (LSt, MIRVal)
lowLit l st = case l of
  LInt n -> mk1 TyInt (\v -> MConst v n)
  LFloat d -> mk1 TyFloat (\v -> MFloat v d)
  LStr s -> mk1 TyStr (\v -> MStr v s)
  LSym s -> mk1 TySym (\v -> MSym v s)
  LNil -> mk1 TyNil (\v -> MNil v)
  LBool b -> mk1 TyBool (\v -> MConst v (if b then 1 else 0))
  where
    mk1 t k =
      let (v, st1) = freshT t st
      in (emitI (k v) st1, v)

lowCall :: HIRExpr -> [HIRExpr] -> Type -> LSt -> (LSt, MIRVal)
lowCall f args ty st = case f of
  HVar "puts" _ ->
    let (st1, as) = lowAll args st
        (v, st2) = freshT ty st1
        st3 = emitI (MCall v "puts" as) st2
    in (st3, v)
  HCall (HVar f2 _) as2 _ _
    | Set.member f2 (stCallSet st)
    , not (Map.member f2 (stScope st))
    , Map.findWithDefault (-1) f2 (stArity st) == length as2 + length args ->
        let (st1, a1) = lowAll as2 st
            (st2, a2) = lowAll args st1
            (v, st3) = freshT ty st2
            st4 = emitI (MCall v f2 (a1 ++ a2)) st3
        in (st4, v)
  HVar fn _
    | Set.member fn (stCallSet st)
    , not (Map.member fn (stScope st)) ->
        let (st1, as) = lowAll args st
            (v, st2) = freshT ty st1
            st3 = emitI (MCall v fn as) st2
        in (st3, v)
  _ ->
    let (st1, tc) = lowE f st
        (st2, as) = lowAll args st1
        (v, st3) = freshT ty st2
        st4 = emitI (MCallClosure v tc as) st3
    in (st4, v)

infixInstr :: String -> MIRVal -> MIRVal -> MIRVal -> Maybe MIRInstr
infixInstr op v ta tb = case op of
  "+" -> Just (MAdd v ta tb)
  "-" -> Just (MSub v ta tb)
  "*" -> Just (MMul v ta tb)
  "/" -> Just (MDiv v ta tb)
  "%" -> Just (MMod v ta tb)
  "**" -> Just (MPow v ta tb)
  "==" -> Just (MEq v ta tb)
  "/=" -> Just (MNe v ta tb)
  "!=" -> Just (MNe v ta tb)
  "<" -> Just (MLt v ta tb)
  ">" -> Just (MGt v ta tb)
  "<=" -> Just (MLe v ta tb)
  ">=" -> Just (MGe v ta tb)
  "++" -> Just (MConcat v ta tb)
  _ -> Nothing

binType :: String -> MIRVal -> MIRVal -> Type
binType op ta tb
  | op == "==" || op == "/=" || op == "!=" || op == "<" || op == ">" || op == "<=" || op == ">=" = TyBool
  | mvType ta == mvType tb = mvType ta
  | otherwise = TyAny

pickType :: Type -> Type -> Type
pickType t d
  | t /= TyAny = t
  | otherwise = d

lowAnd :: HIRExpr -> HIRExpr -> LSt -> (LSt, MIRVal)
lowAnd a b st =
  let scope0 = stScope st
      (st1, ta) = lowE a st
      (lr, st2) = freshL st1
      (ls, st3) = freshL st2
      (lj, st4) = freshL st3
      st5 = emitTerm (MBrCond ta lr ls) st4
      st6 = openB lr st5
      st7 = st6 { stScope = scope0 }
      (st8, tb) = lowE b st7
      st9 = st8 { stScope = scope0 }
      st10 = closeBr lj st9
      st11 = openB ls st10
      st12 = closeBr lj st11
      st13 = openB lj st12
      (v, st14) = freshT TyBool st13
      st15 = emitI (MPhi v [(tb, lr), (ta, ls)]) st14
  in (st15 { stScope = scope0 }, v)

lowOr :: HIRExpr -> HIRExpr -> LSt -> (LSt, MIRVal)
lowOr a b st =
  let scope0 = stScope st
      (st1, ta) = lowE a st
      (lr, st2) = freshL st1
      (ls, st3) = freshL st2
      (lj, st4) = freshL st3
      st5 = emitTerm (MBrCond ta lr ls) st4
      st6 = openB lr st5
      st7 = closeBr lj st6
      st8 = openB ls st7
      st9 = st8 { stScope = scope0 }
      (st10, tb) = lowE b st9
      st11 = st10 { stScope = scope0 }
      st12 = closeBr lj st11
      st13 = openB lj st12
      (v, st14) = freshT TyBool st13
      st15 = emitI (MPhi v [(ta, lr), (tb, ls)]) st14
  in (st15 { stScope = scope0 }, v)

lowIf :: HIRExpr -> HIRExpr -> HIRExpr -> Type -> LSt -> (LSt, MIRVal)
lowIf c a b ty st =
  let scope0 = stScope st
      (st1, tc) = lowE c st
      (lt, st2) = freshL st1
      (le, st3) = freshL st2
      (lj, st4) = freshL st3
      st5 = emitTerm (MBrCond tc lt le) st4
      st6 = openB lt st5
      st7 = st6 { stScope = scope0 }
      (st8, ta) = lowE a st7
      st9 = st8 { stScope = scope0 }
      st10 = closeBr lj st9
      st11 = openB le st10
      (st12, tb) = lowE b st11
      st13 = st12 { stScope = scope0 }
      st14 = closeBr lj st13
      st15 = openB lj st14
      (v, st16) = freshT (pickType ty TyAny) st15
      st17 = emitI (MPhi v [(ta, lt), (tb, le)]) st16
  in (st17 { stScope = scope0 }, v)

lowCase :: HIRExpr -> [(HIRPat, Maybe HIRExpr, HIRExpr)] -> LSt -> (LSt, MIRVal)
lowCase s alts st =
  let scope0 = stScope st
      (st1, ts) = lowE s st
      n = length alts
      (chks, st2) = freshMany n st1
      (bods, st3) = freshMany n st2
      (lj, st4) = freshL st3
      (nml, st5) = freshL st4
      triples = altTriples alts chks bods nml
      st6 = case triples of
              ((_, _, _, c0, _, _) : _) -> closeBr c0 st5
              [] -> closeBr nml st5
      (st7, vals) = altGo triples lj st6 scope0 ts
      st8 = openB nml st7
      st9 = closeB (MTrap "case-no-match") st8
      st10 = openB lj st9
      (v, st11) = freshTy st10
      st12 = emitI (MPhi v (zip vals bods)) st11
  in (st12 { stScope = scope0 }, v)

altTriples :: [(HIRPat, Maybe HIRExpr, HIRExpr)] -> [String] -> [String] -> String
            -> [(HIRPat, Maybe HIRExpr, HIRExpr, String, String, String)]
altTriples _ [] _ _ = []
altTriples _ _ [] _ = []
altTriples ((p, mg, body) : as) (c : cs) (b : bs) nm =
  let fall = case cs of
               (c' : _) -> c'
               [] -> nm
  in (p, mg, body, c, b, fall) : altTriples as cs bs nm

altGo :: [(HIRPat, Maybe HIRExpr, HIRExpr, String, String, String)]
       -> String -> LSt -> Map String MIRVal -> MIRVal -> (LSt, [MIRVal])
altGo [] _ st _ _ = (st, [])
altGo ((p, mg, body, chkL, bodyL, fallL) : rest) lj st scope0 ts =
  let st0 = openB chkL st
      scopeP = case patBind p of
        Just n -> Map.insert n ts scope0
        Nothing -> scope0
      stA = st0 { stScope = scopeP }
      (stB, mtc) = case p of
        HPLit l -> litTest l ts stA
        _ -> (stA, Nothing)
      stC = case (mtc, mg) of
        (Just tc, Just g) ->
          let (lg, stg1) = freshL stB
              stg2 = closeBC tc lg fallL stg1
              stg3 = openB lg stg2
              (stg4, tg) = lowE g stg3
              stg5 = stg4 { stScope = scopeP }
          in closeBC tg bodyL fallL stg5
        (Just tc, Nothing) -> closeBC tc bodyL fallL stB
        (Nothing, Just g) ->
          let (stg1, tg) = lowE g stB
              stg2 = stg1 { stScope = scopeP }
          in closeBC tg bodyL fallL stg2
        (Nothing, Nothing) -> closeBr bodyL stB
      stD = openB bodyL stC
      (stE, tv) = lowE body stD
      stF = stE { stScope = scope0 }
      stG = closeBr lj stF
      (stH, restVals) = altGo rest lj stG scope0 ts
  in (stH, tv : restVals)

litTest :: Lit -> MIRVal -> LSt -> (LSt, Maybe MIRVal)
litTest l ts st =
  let (st1, lc) = lowLit l st
      (tc, st2) = freshT TyBool st1
      st3 = emitI (MEq tc ts lc) st2
  in (st3, Just tc)

patSupported :: HIRPat -> Bool
patSupported p = case p of
  HPWild -> True
  HPVar _ -> True
  HPTypedVar _ _ -> True
  HPLit _ -> True
  _ -> False

patBind :: HIRPat -> Maybe String
patBind p = case p of
  HPVar n -> Just n
  HPTypedVar n _ -> Just n
  _ -> Nothing

lowLet :: [HIRBind] -> HIRExpr -> LSt -> (LSt, MIRVal)
lowLet bs body st =
  let scope0 = stScope st
      (st1, scope1) = bindGo bs scope0 st
      st2 = st1 { stScope = scope1 }
      (st3, v) = lowE body st2
      st4 = st3 { stScope = scope0 }
  in (st4, v)

bindGo :: [HIRBind] -> Map String MIRVal -> LSt -> (LSt, Map String MIRVal)
bindGo [] scope st = (st, scope)
bindGo (b : rest) scope st =
  let st0 = st { stScope = scope }
      (st1, scope1) = bindOne b scope st0
  in bindGo rest scope1 st1

bindOne :: HIRBind -> Map String MIRVal -> LSt -> (LSt, Map String MIRVal)
bindOne b scope st
  | null (hbParams b) =
      let (st1, v) = lowE (hbBody b) st
      in (st1, Map.insert (hbName b) v scope)
  | otherwise =
      let pnames = map hpName (hbParams b)
          capNames = Set.toList (Set.difference (freeIn (hbBody b)) (Set.fromList pnames))
          capVals = map (\c -> Map.findWithDefault (MIRVal c TyAny) c scope) capNames
          pvals = map paramVal (hbParams b)
          (fname, st1) = genName "_lam" st
          (st2, _) = nestedFn fname (capVals ++ pvals) (hbBody b) st1 (\r -> MROpaqueExpr r (hbBody b))
          (v, st3) = freshT (TyFun (map hpType (hbParams b)) TyAny) st2
          st4 = emitI (MClosure v fname capVals) st3
      in (st4, Map.insert (hbName b) v scope)

groupRecursive :: [HIRBind] -> Bool
groupRecursive bs =
  let names = Set.fromList (map hbName bs)
  in any (\b -> not (Set.disjoint names (freeIn (hbBody b)))) bs

lowTry :: HIRExpr -> String -> HIRExpr -> LSt -> (LSt, MIRVal)
lowTry body var handler st =
  let bodyCaps = Set.toList (freeIn body)
      bodyCapVals = map (\c -> Map.findWithDefault (MIRVal c TyAny) c (stScope st)) bodyCaps
      handlerCaps = Set.toList (Set.difference (freeIn handler) (Set.singleton var))
      handlerCapVals = map (\c -> Map.findWithDefault (MIRVal c TyAny) c (stScope st)) handlerCaps
      (bname, st1) = genName "_lam" st
      (st2, _) = nestedFn bname bodyCapVals body st1 (\r -> MROpaqueExpr r body)
      (hname, st3) = genName "_lam" st2
      (st4, _) = nestedFn hname (handlerCapVals ++ [MIRVal var TyAny]) handler st3 (\r -> MROpaqueExpr r handler)
      (vb, st5) = freshTy st4
      st6 = emitI (MClosure vb bname bodyCapVals) st5
      (vh, st7) = freshTy st6
      st8 = emitI (MClosure vh hname handlerCapVals) st7
      (v, st9) = freshTy st8
      st10 = emitI (MCall v "try" [vb, vh]) st9
  in (st10, v)

assignLike :: String -> HIRExpr -> LSt -> (LSt, MIRVal)
assignLike n x st =
  let (st1, tx) = lowE x st
      sv = MIRVal n TyAny
      st2 = emitI (MMove sv tx) st1
      st3 = addSlot n st2
      st4 = st3 { stScope = Map.insert n sv (stScope st3) }
  in (st4, tx)

seqLower :: [HIRExpr] -> LSt -> (LSt, MIRVal)
seqLower [] st =
  let (v, st1) = freshT TyNil st
  in (emitI (MNil v) st1, v)
seqLower (x : []) st = lowE x st
seqLower (x : xs) st =
  let (st1, _) = lowE x st
  in seqLower xs st1

lowAll :: [HIRExpr] -> LSt -> (LSt, [MIRVal])
lowAll [] st = (st, [])
lowAll (x : xs) st =
  let (st1, v) = lowE x st
      (st2, vs) = lowAll xs st1
  in (st2, v : vs)

pairGo :: [(HIRExpr, HIRExpr)] -> LSt -> (LSt, [(MIRVal, MIRVal)])
pairGo [] st = (st, [])
pairGo ((k, v) : rest) st =
  let (st1, vk) = lowE k st
      (st2, vv) = lowE v st1
      (st3, rst) = pairGo rest st2
  in (st3, (vk, vv) : rst)

fieldGo :: [(String, HIRExpr)] -> LSt -> MIRVal -> LSt
fieldGo [] st _ = st
fieldGo ((f, x) : rest) st v =
  let (st1, vx) = lowE x st
      st2 = emitI (MStructSet v f vx) st1
  in fieldGo rest st2 v

interpGo :: [Either String HIRExpr] -> MIRVal -> LSt -> (LSt, MIRVal)
interpGo [] acc st = (st, acc)
interpGo (Left s : rest) acc st =
  let (v1, st1) = freshT TyStr st
      st2 = emitI (MStr v1 s) st1
      (v2, st3) = freshT TyStr st2
      st4 = emitI (MConcat v2 acc v1) st3
  in interpGo rest v2 st4
interpGo (Right x : rest) acc st =
  let (st1, vx) = lowE x st
      (v1, st2) = freshT TyStr st1
      st3 = emitI (MCall v1 "to_s" [vx]) st2
      (v2, st4) = freshT TyStr st3
      st5 = emitI (MConcat v2 acc v1) st4
  in interpGo rest v2 st5

freeIn :: HIRExpr -> Set String
freeIn e = case e of
  HLit _ -> Set.empty
  HVar n _ -> Set.singleton n
  HGlobal _ _ -> Set.empty
  HList es _ -> unionsSet (map freeIn es)
  HDict kvs _ _ -> unionsSet [Set.union (freeIn k) (freeIn v) | (k, v) <- kvs]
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
  HCase s als _ -> Set.union (freeIn s) (unionsSet (map altFree als))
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
    altFree (p, mg, body) =
      Set.difference (Set.union (freeIn body) (guardFree mg)) (patVars p)
    guardFree Nothing = Set.empty
    guardFree (Just g) = freeIn g

unionsSet :: [Set String] -> Set String
unionsSet = foldl' Set.union Set.empty

letFree :: [HIRBind] -> HIRExpr -> Set String
letFree bs body =
  let bound = Set.fromList (map hbName bs)
      inner = unionsSet (map bindFree bs)
  in Set.union inner (Set.difference (freeIn body) bound)
  where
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

paramVal :: HIRParam -> MIRVal
paramVal p = MIRVal (hpName p) (hpType p)

freshTy :: LSt -> (MIRVal, LSt)
freshTy st = freshT TyAny st

freshT :: Type -> LSt -> (MIRVal, LSt)
freshT t st =
  let n = stTemp st
  in (MIRVal ("_t" ++ show n) t, st { stTemp = n + 1 })

freshL :: LSt -> (String, LSt)
freshL st =
  let n = stLabel st
  in ("_L" ++ show n, st { stLabel = n + 1 })

freshMany :: Int -> LSt -> ([String], LSt)
freshMany 0 st = ([], st)
freshMany k st =
  let (l, st1) = freshL st
      (ls, st2) = freshMany (k - 1) st1
  in (l : ls, st2)

genName :: String -> LSt -> (String, LSt)
genName base st =
  let n = stTemp st
  in (base ++ show n, st { stTemp = n + 1 })

emitI :: MIRInstr -> LSt -> LSt
emitI i st
  | stAbort st /= Nothing = st
  | otherwise = case stCur st of
      Nothing -> st
      Just ob -> st { stCur = Just (ob { obInstrs = i : obInstrs ob }) }

openB :: String -> LSt -> LSt
openB l st = st { stCur = Just (OpenBlk l []) }

closeB :: MIRTerm -> LSt -> LSt
closeB t st
  | stAbort st /= Nothing = st
  | otherwise = case stCur st of
      Nothing -> st
      Just ob -> st { stCur = Nothing
                    , stBlocks = MIRBlock (obLabel ob) (reverse (obInstrs ob)) t : stBlocks st
                    }

closeBr :: String -> LSt -> LSt
closeBr l st = closeB (MBr l) st

closeBC :: MIRVal -> String -> String -> LSt -> LSt
closeBC c t f st = closeB (MBrCond c t f) st

emitTerm :: MIRTerm -> LSt -> LSt
emitTerm = closeB

closeRet :: MIRVal -> LSt -> LSt
closeRet v st
  | stAbort st /= Nothing = st
  | otherwise = case stCur st of
      Nothing -> st
      Just ob -> st { stCur = Nothing
                    , stBlocks = MIRBlock (obLabel ob) (reverse (obInstrs ob)) (MRet v) : stBlocks st
                    }

abortSt :: String -> LSt -> LSt
abortSt r st = st { stAbort = Just r }

addSlot :: String -> LSt -> LSt
addSlot n st
  | n `elem` stSlots st = st
  | otherwise = st { stSlots = stSlots st ++ [n] }

slotVals :: LSt -> [MIRVal]
slotVals st = map (\n -> MIRVal n TyAny) (stSlots st)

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

renameMain :: Set String -> String -> String
renameMain allNames n
  | n /= "main" = n
  | otherwise = pick 1
  where
    pick k =
      let cand = if k == 1 then "_user_main" else "_user_main_" ++ show k
      in if Set.member cand allNames then pick (k + 1) else cand
