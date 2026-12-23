module TypeCheck.TypeCheck where

import HIR.HIR
import AST.AST (Type (..), Effect (..), Lit (..))
import Control.Monad.State
import Control.Monad.Except
import Control.Monad (zipWithM_, unless)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Maybe (fromMaybe)
import Data.List (intercalate)

type TCM = ExceptT String (State TCState)

data TCState = TCState
  { tcVars :: Map String (Type, Bool, Set Effect)
  , tcGlobals :: Map String (Type, Set Effect)
  , tcRegions :: Map String Region
  , tcCurrentRegion :: Maybe String
  , tcEffectRow :: EffectRow
  , tcSubst :: Subst
  , tcErrors :: [String]
  , tcNextTemp :: Int
  } deriving (Show)

initialTCState :: TCState
initialTCState = TCState Map.empty builtinEnv Map.empty Nothing emptyEffectRow Map.empty [] 0
  where
    builtinEnv = Map.fromList
      [ (n, (TyFun [TyVar "a"] (TyVar "b"), Set.empty))
      | n <- [ "puts", "print", "$write", "write0", "map", "filter", "select", "reject"
             , "reduce", "foldl", "each", "head", "first", "tail", "rest", "last", "init"
             , "reverse", "sort", "sum", "length", "len", "to_s", "to_i", "to_f", "int"
             , "float", "str", "type_of", "type", "class_of", "abs", "min2", "max2"
             , "sqrt", "floor", "ceil", "round", "gets", "read_line", "read_all", "rand"
             , "rand_int", "srand", "exit", "error", "raise", "now_ms", "time_ms"
             , "sleep_ms", "join", "split", "upcase", "downcase", "strip", "env", "zip"
             , "flatten", "range_list", "is_nil"
             ]
      ]

runTCM :: TCM a -> Either [String] a
runTCM m = case runState (runExceptT m) initialTCState of
  (Right a, s) -> if null (tcErrors s) then Right a else Left (tcErrors s)
  (Left e, s) -> Left (e : tcErrors s)

typeCheckProg :: HIRProg -> Either [String] HIRProg
typeCheckProg prog = runTCM (mapM typeCheckTop prog)

typeCheckTop :: HIRTop -> TCM HIRTop
typeCheckTop (HTBind b) = withContext ("in definition `" ++ hbName b ++ "`") $ do
  modify $ \s -> s { tcGlobals = Map.insert (hbName b) (TyFun (map hpType (hbParams b)) TyAny, hbEffects b) (tcGlobals s) }
  HTBind <$> typeCheckBind b
typeCheckTop (HTType name ty) = do
  modify $ \s -> s { tcGlobals = Map.insert name (ty, Set.empty) (tcGlobals s) }
  return (HTType name ty)
typeCheckTop (HTEffect name effs) = return (HTEffect name effs)
typeCheckTop (HTForeign name ty) = do
  modify $ \s -> s { tcGlobals = Map.insert name (ty, Set.singleton EIO) (tcGlobals s) }
  return (HTForeign name ty)
typeCheckTop (HTStmt e) = HTStmt <$> typeCheckExpr e

typeCheckBind :: HIRBind -> TCM HIRBind
typeCheckBind b = do
  oldVars <- gets tcVars
  oldEffects <- gets tcEffectRow
  modify $ \s -> s { tcEffectRow = combineEffects (tcEffectRow s) (EffectRow (hbEffects b) Nothing) }
  params' <- mapM typeCheckParam (hbParams b)
  body' <- typeCheckExpr (hbBody b)
  modify $ \s -> s { tcEffectRow = oldEffects, tcVars = oldVars }
  finalRow <- gets tcEffectRow
  checkSubsumption (hbEffects b) finalRow
  return b { hbParams = params', hbBody = body' }

typeCheckParam :: HIRParam -> TCM HIRParam
typeCheckParam p = do
  modify $ \s -> s { tcVars = Map.insert (hpName p) (hpType p, hpMutable p, Set.empty) (tcVars s) }
  return p

withContext :: String -> TCM a -> TCM a
withContext ctx action = catchError action (\err -> throwError (ctx ++ "\n  > " ++ err))

typeCheckExpr :: HIRExpr -> TCM HIRExpr
typeCheckExpr (HLit l) = return (HLit l)
typeCheckExpr (HVar n ty) = do
  vars <- gets tcVars
  case Map.lookup n vars of
    Just (ty', mut, effs) -> do
      unifyType ty ty'
      checkSubsumption effs =<< gets tcEffectRow
      return (HVar n ty')
    Nothing -> do
      globals <- gets tcGlobals
      case Map.lookup n globals of
        Just (ty', effs) -> do
          unifyType ty ty'
          checkSubsumption effs =<< gets tcEffectRow
          return (HVar n ty')
        Nothing -> throwError ("unbound variable: " ++ n)
typeCheckExpr (HGlobal n ty) = return (HGlobal n ty)
typeCheckExpr (HList es ty) = do
  es' <- mapM typeCheckExpr es
  let elemTy = case es' of
        (HVar _ t : _) -> t
        (HLit (LInt _) : _) -> TyInt
        (HLit (LFloat _) : _) -> TyFloat
        (HLit (LBool _) : _) -> TyBool
        (HLit (LStr _) : _) -> TyStr
        (HLit (LSym _) : _) -> TySym
        (HLit LNil : _) -> TyNil
        _ -> TyAny
  unifyType ty (TyList elemTy)
  return (HList es' (TyList elemTy))
typeCheckExpr (HDict es tyK tyV) = do
  es' <- mapM (\(k, v) -> (,) <$> typeCheckExpr k <*> typeCheckExpr v) es
  return (HDict es' tyK tyV)
typeCheckExpr (HRecord fs fields) = do
  fs' <- mapM (\(n, e) -> (,) n <$> typeCheckExpr e) fs
  let fields' = Map.fromList [(n, getExprType e) | (n, e) <- fs']
  unifyType (TyRecord (Map.toList fields')) (TyRecord (Map.toList fields))
  return (HRecord fs' fields')
typeCheckExpr (HRange a b incl ty) = do
  a' <- typeCheckExpr a
  b' <- typeCheckExpr b
  unifyType (getExprType a') TyInt
  unifyType (getExprType b') TyInt
  unifyType ty (TyList TyInt)
  return (HRange a' b' incl (TyList TyInt))
typeCheckExpr (HInterp ps ty) = do
  ps' <- mapM (either (return . Left) (fmap Right . typeCheckExpr)) ps
  unifyType ty TyStr
  return (HInterp ps' TyStr)
typeCheckExpr (HLambda params body effs ty) = do
  modify $ \s -> s { tcEffectRow = combineEffects (tcEffectRow s) (EffectRow effs Nothing) }
  params' <- mapM typeCheckParam params
  body' <- typeCheckExpr body
  modify $ \s -> s { tcEffectRow = EffectRow effs Nothing }
  let paramTys = map hpType params'
      retTy = getExprType body'
  unifyType ty (TyFun paramTys retTy)
  return (HLambda params' body' effs ty)
typeCheckExpr (HCall f args effs ty) = do
  f' <- typeCheckExpr f
  args' <- mapM typeCheckExpr args
  let argTys = map getExprType args'
      funTy = getExprType f'
  case funTy of
    TyFun paramTys retTy -> withContext ("in call to " ++ describeCallee f ++ " with " ++ show (length args) ++ " argument(s)") $ do
      zipWithM_ (\pt at -> withContext ("argument " ++ show at ++ ": expected " ++ show pt) (unifyType pt at)) paramTys argTys
      unifyType ty retTy
    TyAny -> unifyType ty TyAny
    TyVar _ -> do
      unifyType funTy (TyFun argTys (TyVar "_ret"))
      unifyType ty (TyVar "_ret")
    _ -> throwError ("not a function: " ++ show funTy)
  checkSubsumption effs =<< gets tcEffectRow
  return (HCall f' args' effs ty)
typeCheckExpr (HInfix op a b ty) = withContext ("in operator `" ++ op ++ "`") $ do
  a' <- typeCheckExpr a
  b' <- typeCheckExpr b
  let ta = getExprType a'
      tb = getExprType b'
  case op of
    "+" | isNum ta, isNum tb -> unifyType ty (joinNum ta tb)
    "-" | isNum ta, isNum tb -> unifyType ty (joinNum ta tb)
    "*" | isNum ta, isNum tb -> unifyType ty (joinNum ta tb)
    "/" | isNum ta, isNum tb -> unifyType ty (joinNum ta tb)
    "%" | isNum ta, isNum tb -> unifyType ty TyInt
    "==" -> unifyType ty TyBool
    "!=" -> unifyType ty TyBool
    "<" -> do unifyType ta tb; unifyType ty TyBool
    ">" -> do unifyType ta tb; unifyType ty TyBool
    "<=" -> do unifyType ta tb; unifyType ty TyBool
    ">=" -> do unifyType ta tb; unifyType ty TyBool
    "&&" -> do unifyType ta TyBool; unifyType tb TyBool; unifyType ty TyBool
    "||" -> do unifyType ta TyBool; unifyType tb TyBool; unifyType ty TyBool
    _ -> unifyType ty TyAny
  return (HInfix op a' b' ty)
  where
    _ctx = op
typeCheckExpr (HMethod r name args effs ty) = do
  r' <- typeCheckExpr r
  args' <- mapM typeCheckExpr args
  checkSubsumption effs =<< gets tcEffectRow
  return (HMethod r' name args' effs ty)
typeCheckExpr (HIndex a b ty) = do
  a' <- typeCheckExpr a
  b' <- typeCheckExpr b
  unifyType (getExprType b') TyInt
  return (HIndex a' b' ty)
typeCheckExpr (HStoreIndex a b c ty) = do
  a' <- typeCheckExpr a
  b' <- typeCheckExpr b
  c' <- typeCheckExpr c
  unifyType (getExprType b') TyInt
  return (HStoreIndex a' b' c' ty)
typeCheckExpr (HIf c a b ty) = do
  c' <- typeCheckExpr c
  a' <- typeCheckExpr a
  b' <- typeCheckExpr b
  unifyType (getExprType c') TyBool
  unifyType (getExprType a') (getExprType b')
  unifyType ty (getExprType a')
  return (HIf c' a' b' ty)
typeCheckExpr (HCase s alts ty) = do
  s' <- typeCheckExpr s
  let sTy = getExprType s'
  alts' <- mapM (\(p, g, e) -> (,,) <$> typeCheckPat p sTy <*> mapM typeCheckExpr g <*> typeCheckExpr e) alts
  let altTys = map (\(_, _, e) -> getExprType e) alts'
  case altTys of
    (t:ts) -> mapM_ (unifyType t) ts >> unifyType ty t
    [] -> return ()
  return (HCase s' alts' ty)
typeCheckExpr (HLet binds body ty) = do
  modify $ \s -> s { tcVars = Map.empty }
  binds' <- mapM typeCheckLetBind binds
  body' <- typeCheckExpr body
  unifyType ty (getExprType body')
  return (HLet binds' body' ty)
typeCheckExpr (HLetRec binds body ty) = do
  modify $ \s -> s { tcVars = Map.empty }
  binds' <- mapM typeCheckLetBind binds
  body' <- typeCheckExpr body
  unifyType ty (getExprType body')
  return (HLetRec binds' body' ty)
typeCheckExpr (HSeq es ty) = do
  es' <- mapM typeCheckExpr es
  case es' of
    [] -> unifyType ty TyNil
    _ -> unifyType ty (getExprType (last es'))
  return (HSeq es' ty)
typeCheckExpr (HAssign n e ty) = do
  vars <- gets tcVars
  case Map.lookup n vars of
    Just (ty', mut, _) | mut -> do
      e' <- typeCheckExpr e
      unifyType ty' (getExprType e')
      return (HAssign n e' ty')
    Just (ty', False, _) -> do
      e' <- typeCheckExpr e
      modify $ \s -> s { tcVars = Map.insert n (getExprType e', False, Set.empty) (tcVars s) }
      return (HAssign n e' (getExprType e'))
    Nothing -> do
      e' <- typeCheckExpr e
      modify $ \s -> s { tcVars = Map.insert n (getExprType e', True, Set.empty) (tcVars s) }
      return (HAssign n e' (getExprType e'))
typeCheckExpr (HVarDecl n mty e mut ty) = do
  e' <- typeCheckExpr e
  let ety = getExprType e'
  case mty of
    Just ty' -> unifyType ty' ety
    Nothing -> return ()
  modify $ \s -> s { tcVars = Map.insert n (ety, mut, Set.empty) (tcVars s) }
  unifyType ty ety
  return (HVarDecl n mty e' mut ty)
typeCheckExpr (HVarMut n mty e mut ty) = do
  e' <- typeCheckExpr e
  let ety = getExprType e'
  case mty of
    Just ty' -> unifyType ty' ety
    Nothing -> return ()
  modify $ \s -> s { tcVars = Map.insert n (ety, True, Set.empty) (tcVars s) }
  unifyType ty ety
  return (HVarMut n mty e' mut ty)
typeCheckExpr (HSet n e ty) = do
  vars <- gets tcVars
  case Map.lookup n vars of
    Just (ty', mut, _) | mut -> do
      e' <- typeCheckExpr e
      unifyType ty' (getExprType e')
      return (HSet n e' ty')
    Just (ty', False, _) -> throwError ("cannot assign to immutable variable: " ++ n)
    Nothing -> throwError ("unbound variable: " ++ n)
typeCheckExpr (HRef e ty) = do
  e' <- typeCheckExpr e
  let ety = getExprType e'
  unifyType ty (TyRef ety)
  return (HRef e' ty)
typeCheckExpr (HDeref e ty) = do
  e' <- typeCheckExpr e
  let ety = getExprType e'
  case ety of
    TyRef t -> unifyType ty t
    _ -> throwError ("deref expects ref, got " ++ show ety)
  return (HDeref e' ty)
typeCheckExpr (HRaw s es ty) = do
  es' <- mapM typeCheckExpr es
  unifyType ty TyAny
  return (HRaw s es' ty)
typeCheckExpr (HRawBlock es ty) = do
  es' <- mapM typeCheckExpr es
  unifyType ty TyAny
  return (HRawBlock es' ty)
typeCheckExpr (HTypeAs e ty) = do
  e' <- typeCheckExpr e
  unifyType (getExprType e') ty
  return (HTypeAs e' ty)
typeCheckExpr (HTry e var h ty) = do
  e' <- typeCheckExpr e
  h' <- typeCheckExpr h
  unifyType (getExprType e') (getExprType h')
  unifyType ty (getExprType e')
  return (HTry e' var h' ty)
typeCheckExpr (HThrow e ty) = do
  e' <- typeCheckExpr e
  unifyType ty TyBottom
  return (HThrow e' ty)
typeCheckExpr (HWith e effs ty) = do
  modify $ \s -> s { tcEffectRow = combineEffects (tcEffectRow s) (EffectRow (Set.fromList effs) Nothing) }
  e' <- typeCheckExpr e
  modify $ \s -> s { tcEffectRow = EffectRow (Set.fromList effs) Nothing }
  unifyType ty (getExprType e')
  return (HWith e' effs ty)
typeCheckExpr (HStructuralAccess e field ty) = do
  e' <- typeCheckExpr e
  let ety = getExprType e'
  case ety of
    TyRecord fs -> case lookup field fs of
      Just ty' -> unifyType ty ty'
      Nothing -> throwError ("field not found: " ++ field)
    _ -> unifyType ty TyAny
  return (HStructuralAccess e' field ty)
typeCheckExpr (HStructuralUpdate e field v ty) = do
  e' <- typeCheckExpr e
  v' <- typeCheckExpr v
  let ety = getExprType e'
      vty = getExprType v'
  case ety of
    TyRecord fs -> case lookup field fs of
      Just ty' -> unifyType vty ty'
      Nothing -> throwError ("field not found: " ++ field)
    _ -> return ()
  unifyType ty ety
  return (HStructuralUpdate e' field v' ty)
typeCheckExpr (HRegionEnter reg e ty) = do
  let regName = rName reg
  modify $ \s -> s { tcRegions = Map.insert regName reg (tcRegions s), tcCurrentRegion = Just regName }
  e' <- typeCheckExpr e
  modify $ \s -> s { tcCurrentRegion = Nothing }
  unifyType ty (getExprType e')
  return (HRegionEnter reg e' ty)
typeCheckExpr (HRegionExit r ty) = do
  modify $ \s -> s { tcRegions = Map.delete r (tcRegions s) }
  unifyType ty TyNil
  return (HRegionExit r ty)
typeCheckExpr (HAlloc n ty) = return (HAlloc n ty)
typeCheckExpr (HFree e ty) = do
  e' <- typeCheckExpr e
  return (HFree e' ty)

typeCheckLetBind :: HIRBind -> TCM HIRBind
typeCheckLetBind b = typeCheckBind b

typeCheckPat :: HIRPat -> Type -> TCM HIRPat
typeCheckPat (HPVar n) ty = return (HPVar n)
typeCheckPat (HPTypedVar n ty') ty = do
  unifyType ty ty'
  return (HPTypedVar n ty')
typeCheckPat HPWild _ = return HPWild
typeCheckPat (HPLit l) ty = do
  let lty = case l of
        LInt _ -> TyInt
        LFloat _ -> TyFloat
        LBool _ -> TyBool
        LStr _ -> TyStr
        LSym _ -> TySym
        LNil -> TyNil
  unifyType ty lty
  return (HPLit l)
typeCheckPat (HPListPat ps) (TyList ty) = HPListPat <$> mapM (`typeCheckPat` ty) ps
typeCheckPat (HPConsPat a b) (TyList ty) = HPConsPat <$> typeCheckPat a ty <*> typeCheckPat b ty
typeCheckPat (HPRestPat p) (TyList ty) = HPRestPat <$> typeCheckPat p ty
typeCheckPat (HPRecordPat fs) (TyRecord fts) = HPRecordPat <$> mapM (\(n, p) -> (,) n <$> typeCheckPat p (fromMaybe TyAny (lookup n fts))) fs
typeCheckPat p _ = return p

unifyType :: Type -> Type -> TCM ()
unifyType a b = do
  s <- gets tcSubst
  case unify a b of
    Left err -> throwError err
    Right s' -> modify $ \st -> st { tcSubst = composeSubst s' s }

checkSubsumption :: Set Effect -> EffectRow -> TCM ()
checkSubsumption req avail = do
  unless (subsumeEffects (EffectRow req Nothing) avail) $
    throwError ("effect not permitted: " ++ intercalate ", " (map show (Set.toList req)))

describeCallee :: HIRExpr -> String
describeCallee (HVar n _) = n
describeCallee (HGlobal n _) = n
describeCallee (HMethod _ name _ _ _) = name
describeCallee _ = "<expression>"

getExprType :: HIRExpr -> Type
getExprType (HLit l) = case l of
  LInt _ -> TyInt
  LFloat _ -> TyFloat
  LBool _ -> TyBool
  LStr _ -> TyStr
  LSym _ -> TySym
  LNil -> TyNil
getExprType (HVar _ ty) = ty
getExprType (HGlobal _ ty) = ty
getExprType (HList _ ty) = ty
getExprType (HDict _ _ ty) = ty
getExprType (HRecord _ ty) = TyRecord (Map.toList ty)
getExprType (HRange _ _ _ ty) = ty
getExprType (HInterp _ ty) = ty
getExprType (HLambda _ _ _ ty) = ty
getExprType (HCall _ _ _ ty) = ty
getExprType (HInfix _ _ _ ty) = ty
getExprType (HMethod _ _ _ _ ty) = ty
getExprType (HIndex _ _ ty) = ty
getExprType (HStoreIndex _ _ _ ty) = ty
getExprType (HIf _ _ _ ty) = ty
getExprType (HCase _ _ ty) = ty
getExprType (HLet _ _ ty) = ty
getExprType (HLetRec _ _ ty) = ty
getExprType (HSeq _ ty) = ty
getExprType (HAssign _ _ ty) = ty
getExprType (HVarDecl _ _ _ _ ty) = ty
getExprType (HVarMut _ _ _ _ ty) = ty
getExprType (HSet _ _ ty) = ty
getExprType (HRef _ ty) = ty
getExprType (HDeref _ ty) = ty
getExprType (HRaw _ _ ty) = ty
getExprType (HRawBlock _ ty) = ty
getExprType (HTypeAs _ ty) = ty
getExprType (HTry _ _ _ ty) = ty
getExprType (HThrow _ ty) = ty
getExprType (HWith _ _ ty) = ty
getExprType (HStructuralAccess _ _ ty) = ty
getExprType (HStructuralUpdate _ _ _ ty) = ty
getExprType (HRegionEnter _ _ ty) = ty
getExprType (HRegionExit _ ty) = ty
getExprType (HAlloc _ ty) = ty
getExprType (HFree _ ty) = ty

isNum :: Type -> Bool
isNum TyInt = True
isNum TyFloat = True
isNum _ = False

joinNum :: Type -> Type -> Type
joinNum TyFloat _ = TyFloat
joinNum _ TyFloat = TyFloat
joinNum TyInt _ = TyInt
joinNum _ TyInt = TyInt
joinNum _ _ = TyInt