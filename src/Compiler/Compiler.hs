module Compiler.Compiler where

import AST.AST
import VM.VM
import Optimize.Optimize (optimizeInstrs)
import Optimize.Verify (verifyDetailed, verifyLabelRefs)
import Optimize.LICM (licmPass)
import Optimize.Lambda (lambdaInlinePass)
import Control.Monad.Trans.State (StateT, get, gets, modify, runStateT)
import Control.Monad.Trans (lift)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import Control.Monad (when)
import qualified Data.Map as Map
import Data.Map (Map)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.List (nub, sortBy)
import Data.Int (Int64)
import qualified Data.Array as Array

licmEnabled :: Bool
licmEnabled = unsafePerformIO (fmap (maybe True (/= "0")) (lookupEnv "RASK_LICM"))
{-# NOINLINE licmEnabled #-}

licmTraceOn :: Bool
licmTraceOn = unsafePerformIO (fmap (maybe False (== "debug")) (lookupEnv "RASK_LICM"))
{-# NOINLINE licmTraceOn #-}

compileTraceOn :: Bool
compileTraceOn = unsafePerformIO (fmap (maybe False (/= "0")) (lookupEnv "RASK_TRACE"))
{-# NOINLINE compileTraceOn #-}

data VarRef
  = VLocal Int Bool
  | VCapture Int Bool
  | VGlobalRef Int
  | VFuncRef Int
  | VBuiltinRef Int
  deriving (Show)

type Env = Map String VarRef

data CState = CState
  { csGlobals :: Map String Int
  , csNextGlobal :: Int
  , csFuncs :: Map String Int
  , csCodes :: Map Int Code
  , csNextCode :: Int
  , csInstrsRev :: [Instr]
  , csNextLabel :: Int
  , csNextSlot :: Int
  , csBoxed :: Set String
  , csInFunc :: Bool
  , csFuncName :: String
  , csBreakLabels :: [Int]
  , csNextLabels :: [Int]
  }

type CompM a = StateT CState (Either String) a

data CompResult = CompResult
  { crCodes :: Map Int Code
  , crGlobals :: Map String Int
  , crNextGlobal :: Int
  , crFuncs :: Map String Int
  , crNextCode :: Int
  , crMain :: Int
  }

initialCState :: Map String Int -> Int -> Map String Int -> Int -> CState
initialCState globals nextGlobal funcs nextCode =
  CState globals nextGlobal funcs Map.empty nextCode [] 0 0 Set.empty False "<main>" [] []

compileProgramWith :: Map String Int -> Int -> Map String Int -> Int -> Prog -> Either String CompResult
compileProgramWith seedGlobals seedNextGlobal seedFuncs seedNextCode prog =
  case runStateT (compileProg prog) (initialCState seedGlobals seedNextGlobal seedFuncs seedNextCode) of
    Left e -> Left e
    Right (mainIdx, st) ->
      Right (CompResult (csCodes st) (csGlobals st) (csNextGlobal st) (csFuncs st) (csNextCode st) mainIdx)

emit :: Instr -> CompM ()
emit i = modify (\ st -> st { csInstrsRev = i : csInstrsRev st })

freshLabel :: CompM Int
freshLabel = do
  n <- gets csNextLabel
  modify (\ st -> st { csNextLabel = n + 1 })
  return n

markLabel :: Int -> CompM ()
markLabel = emit . ILabel

freshSlot :: CompM Int
freshSlot = do
  n <- gets csNextSlot
  modify (\ st -> st { csNextSlot = n + 1 })
  return n

ensureGlobal :: String -> CompM Int
ensureGlobal name = do
  mg <- gets csGlobals
  case Map.lookup name mg of
    Just i -> return i
    Nothing -> do
      ng <- gets csNextGlobal
      modify (\ st -> st { csGlobals = Map.insert name ng (csGlobals st), csNextGlobal = ng + 1 })
      return ng

allocCodeIdx :: CompM Int
allocCodeIdx = do
  n <- gets csNextCode
  modify (\ st -> st { csNextCode = n + 1 })
  return n

boxedName :: String -> CompM Bool
boxedName name = do
  boxed <- gets csBoxed
  return (name `Set.member` boxed)

failC :: String -> CompM a
failC msg = lift (Left msg)

resolveInstrs :: [Instr] -> [Instr]
resolveInstrs instrs =
  let labels = labelMap instrs
  in map (resolveOne labels) (filter (not . isLabel) instrs)
  where
    isLabel (ILabel _) = True
    isLabel _ = False
    labelMap is = go Map.empty 0 is
      where
        go m _ [] = m
        go m pc (ILabel l : rest) = go (Map.insert l pc m) pc rest
        go m pc (_ : rest) = go m (pc + 1) rest
    resolveOne labels ins =
      case ins of
        IJump l -> IJump (labels Map.! l)
        IJumpIfFalse l -> IJumpIfFalse (labels Map.! l)
        IJumpIfTrue l -> IJumpIfTrue (labels Map.! l)
        other -> other

compileProg :: Prog -> CompM Int
compileProg prog = do
  let funcBinds = collectFuncBinds prog
  mapM_ ensureGlobal (collectTopAssigned prog)
  mapM_ registerFunc funcBinds
  grouped <- groupTopBinds funcBinds
  mapM_ (\(name, clauses) -> compileTopFunction name clauses) grouped
  compileMain prog
  where
    registerFunc (name, _) = do
      funcs <- gets csFuncs
      case Map.lookup name funcs of
        Just _ -> return ()
        Nothing -> do
          idx <- allocCodeIdx
          modify (\ st -> st { csFuncs = Map.insert name idx (csFuncs st) })

collectTopAssigned :: Prog -> [String]
collectTopAssigned prog = concatMap fromTop prog
  where
    fromTop (TStmt e) = scan e
    fromTop _ = []
    scan e =
      case e of
        ESeq es -> concatMap scan es
        EAssign n _ -> [n]
        EGlobalAssign n _ -> [n]
        EOpAssign n _ _ -> [n]
        ESet n _ -> [n]
        EVarDecl n _ _ -> [n]
        EVarMut n _ _ -> [n]
        EIf _ a b -> scan a ++ scan b
        EWhile _ body -> scan body
        EFor _ _ body -> scan body
        ECase _ alts -> concatMap (\(_, _, body) -> scan body) alts
        EBindStmt b -> concatMap (\c -> scan (clBody c)) (bClauses b)
        _ -> []

collectFuncBinds :: Prog -> [(String, [Clause])]
collectFuncBinds prog =
  [ (bName b, bClauses b)
  | TBind b <- prog
  , isTopFunctionBind b
  ]

isTopFunctionBind :: Bind -> Bool
isTopFunctionBind b =
  let (isFunc, _) = normalizeBind b
  in isFunc

groupTopBinds :: [(String, [Clause])] -> CompM [(String, [Clause])]
groupTopBinds binds = return (foldl step [] binds)
  where
    step acc (name, clauses) =
      case lookup name acc of
        Just _ -> map (\ (n, cs) -> if n == name then (n, cs ++ clauses) else (n, cs)) acc
        Nothing -> acc ++ [(name, clauses)]

normalizeBind :: Bind -> (Bool, [Clause])
normalizeBind b =
  case bClauses b of
    [Clause [] Nothing (ELambda pats body)] -> (True, [Clause pats Nothing body])
    cs -> (any (\ c -> not (null (clPats c))) cs || length cs > 1, cs)

compileTopFunction :: String -> [Clause] -> CompM ()
compileTopFunction name clauses = do
  funcs <- gets csFuncs
  case Map.lookup name funcs of
    Just idx -> compileFunctionCode (Just idx) name Map.empty 0 clauses >> return ()
    Nothing -> failC ("internal: missing function " ++ name)

compileMain :: Prog -> CompM Int
compileMain prog = do
  idx <- allocCodeIdx
  saved <- saveBuilder
  resetBuilder "<main>" Set.empty False
  compileSeq Map.empty (topSeqExprs prog) False
  emit IReturn
  harvestCode idx "<main>" 0 0
  restoreBuilder saved
  return idx

topSeqExprs :: Prog -> [Expr]
topSeqExprs prog = concatMap conv prog
  where
    conv (TStmt e) = [e]
    conv (TBind b)
      | isTopFunctionBind b = []
      | otherwise =
          case bClauses b of
            [Clause [] _ body] -> [EAssign (bName b) body]
            _ -> []

saveBuilder :: CompM (Int, Int, Int, Set String, Bool, String)
saveBuilder = do
  st <- get
  return (csNextLabel st, csNextSlot st, 0, csBoxed st, csInFunc st, csFuncName st)

saveInstrs :: CompM [Instr]
saveInstrs = gets csInstrsRev

restoreBuilder :: (Int, Int, Int, Set String, Bool, String) -> CompM ()
restoreBuilder (nl, ns, _, boxed, inFunc, fname) = do
  savedInstrs <- saveInstrsSaved
  st <- get
  putState st { csNextLabel = nl, csNextSlot = ns, csBoxed = boxed, csInFunc = inFunc, csFuncName = fname, csInstrsRev = savedInstrs }
  where
    saveInstrsSaved = return []

putState :: CState -> CompM ()
putState st = modify (\ _ -> st)

resetBuilder :: String -> Set String -> Bool -> CompM ()
resetBuilder name boxed inFunc = do
  modify (\ st -> st { csInstrsRev = [], csNextLabel = 0, csNextSlot = 0, csBoxed = boxed, csInFunc = inFunc, csFuncName = name })

harvestCode :: Int -> String -> Int -> Int -> CompM ()
harvestCode idx name arity ncap = do
  instrsRev <- gets csInstrsRev
  nlocals <- gets csNextSlot
  codesMap <- gets csCodes
  let instrs = reverse instrsRev
      optSyms = optimizeInstrs instrs
      (inlSyms, inlSlots) = lambdaInlinePass codesMap nlocals optSyms
      baseResolved = resolveInstrs instrs
      resolved
        | not (null (verifyLabelRefs inlSyms)) = baseResolved
        | otherwise = resolveInstrs inlSyms
  let licmed
        | licmEnabled && licmTraceOn = traceLicm name (licmPass resolved)
        | licmEnabled = licmPass resolved
        | otherwise = resolved
      final
        | null (verifyDetailed licmed) = tracePick name "licm" licmed
        | null (verifyDetailed resolved) = tracePick name "resolved" resolved
        | otherwise = tracePick name "base" baseResolved
      tracePick nm why act
        | compileTraceOn = unsafePerformIO (hPutStrLn stderr ("harvest: " ++ nm ++ " pick=" ++ why ++ " probsL=" ++ show (take 2 (verifyDetailed licmed)) ++ " probsR=" ++ show (take 2 (verifyDetailed resolved)) ++ " codes=" ++ show (Map.size codesMap) ++ " opt=" ++ show (length optSyms) ++ " inl=" ++ show (length inlSyms) ++ " fin=" ++ show (length act) ++ " slots=" ++ show inlSlots)) `seq` act
        | otherwise = act
      arr = Array.listArray (0, max (-1) (length final - 1)) final
      code = Code name arity arr (max inlSlots arity) ncap
  modify (\ st -> st { csCodes = Map.insert idx code (csCodes st) })

traceLicm :: String -> a -> a
traceLicm nm act = unsafePerformIO (hPutStrLn stderr ("licm-enter: " ++ nm)) `seq` act

compileFunctionCode :: Maybe Int -> String -> Env -> Int -> [Clause] -> CompM Int
compileFunctionCode midxOpt name capEnv ncap clauses = do
  idx <- case midxOpt of
           Just i -> return i
           Nothing -> allocCodeIdx
  savedInstrs <- gets csInstrsRev
  savedFields <- saveBuilder
  let boxed = collectBoxedForClauses (Map.keys capEnv) clauses
  arity <- clauseArity clauses name
  resetBuilder name boxed True
  modify (\ st -> st { csNextSlot = arity })
  compileFunctionBody name capEnv clauses
  emit IReturn
  harvestCode idx name arity ncap
  restoreAfterFunction savedInstrs savedFields
  return idx
  where
    restoreAfterFunction savedInstrs (nl, ns, _, bx, inf, fn) = do
      st <- get
      putState st { csInstrsRev = savedInstrs, csNextLabel = nl, csNextSlot = ns, csBoxed = bx, csInFunc = inf, csFuncName = fn }

clauseArity :: [Clause] -> String -> CompM Int
clauseArity [] name = failC ("function " ++ name ++ " has no clauses")
clauseArity clauses name =
  let n = length (clPats (head clauses))
  in if all (\ c -> length (clPats c) == n) clauses
       then return n
       else failC ("clauses of " ++ name ++ " have different arities")

compileFunctionBody :: String -> Env -> [Clause] -> CompM ()
compileFunctionBody name capEnv clauses =
  case clauses of
    [c]
      | all isPVar (clPats c) -> do
          let names = [n | PVar n <- clPats c]
          env0 <- paramEnv capEnv names
          forM_ (zip names [0 ..]) (\ (n, slot) -> do
                                       b <- boxedName n
                                       whenC b (emit (IBoxLocal slot)))
          mg <- case clGuard c of
                  Nothing -> return Nothing
                  Just g -> do
                    failL <- freshLabel
                    endL <- freshLabel
                    compileExpr env0 g False
                    emit (IJumpIfFalse failL)
                    compileExpr env0 (clBody c) True
                    emit (IJump endL)
                    markLabel failL
                    emit (IFail ("guard failed in " ++ name))
                    markLabel endL
                    return (Just ())
          case mg of
            Just _ -> return ()
            Nothing -> compileExpr env0 (clBody c) True
    _ -> do
      arity <- clauseArity clauses name
      let synthSlots = [0 .. arity - 1]
          alts = [ (clPats c, clGuard c, clBody c) | c <- clauses ]
      compileAlts capEnv synthSlots alts True name
  where
    isPVar (PVar _) = True
    isPVar _ = False
    whenC True act = act
    whenC False _ = return ()

paramEnv :: Env -> [String] -> CompM Env
paramEnv capEnv names = do
  entries <- mapM (\ (slot, n) -> do b <- boxedName n; return (n, VLocal slot b)) (zip [0 ..] names)
  return (Map.union (Map.fromList entries) capEnv)

compileAlts :: Env -> [Int] -> [([Pattern], Maybe Expr, Expr)] -> Bool -> String -> CompM ()
compileAlts baseEnv scrutSlots alts tailPos name = do
  endL <- freshLabel
  mapM_ (compileAlt endL) alts
  emit (IFail ("non-exhaustive match in " ++ name))
  markLabel endL
  where
    compileAlt endL (pats, mg, body) = do
      failL <- freshLabel
      varSlots <- allocPatternVarSlots pats
      compilePatsAgainst scrutSlots pats failL varSlots
      aenv <- altEnvM varSlots
      case mg of
        Just g -> do
          compileExpr aenv g False
          emit (IJumpIfFalse failL)
        Nothing -> return ()
      forM_ (Map.toList varSlots) (\ (n, slot) -> do
                                      b <- boxedName n
                                      whenC b (emit (IBoxLocal slot)))
      compileExpr aenv body tailPos
      emit (IJump endL)
      markLabel failL
    altEnvM varSlots = do
      entries <- mapM (\ (n, slot) -> do b <- boxedName n; return (n, VLocal slot b)) (Map.toList varSlots)
      return (Map.union (Map.fromList entries) baseEnv)
    whenC True act = act
    whenC False _ = return ()

allocPatternVarSlots :: [Pattern] -> CompM (Map String Int)
allocPatternVarSlots pats = do
  let names = nub (concatMap patternVars pats)
  slots <- mapM (\_ -> freshSlot) names
  return (Map.fromList (zip names slots))

compilePatsAgainst :: [Int] -> [Pattern] -> Int -> Map String Int -> CompM ()
compilePatsAgainst slots pats failL varSlots =
  mapM_ (\ (slot, pat) -> compilePatAgainst slot pat failL varSlots) (zip slots pats)

compilePatAgainst :: Int -> Pattern -> Int -> Map String Int -> CompM ()
compilePatAgainst _ PWild _ _ = return ()
compilePatAgainst slot (PVar n) _ varSlots =
  case Map.lookup n varSlots of
    Just vs -> emit (ILoadLocal slot) >> emit (IStoreLocal vs)
    Nothing -> return ()
compilePatAgainst slot (PLit lit) failL _ = do
  emit (ILoadLocal slot)
  pushLit lit
  emit IEq
  emit (IJumpIfFalse failL)
compilePatAgainst slot (PListPat pats) failL varSlots =
  case pats of
    [] -> do
      emit (ILoadLocal slot)
      emit (IListLenEq 0)
      emit (IJumpIfFalse failL)
    _ | isRest (last pats) -> do
          let prefix = init pats
              restPat = last pats
          emit (ILoadLocal slot)
          emit (IListLenAtLeast (length prefix))
          emit (IJumpIfFalse failL)
          forM_ (zip [0 ..] prefix) (\ (i, p) -> compileElement slot i p failL varSlots)
          case restPat of
            PRestPat inner -> do
              tmp <- freshSlot
              emit (ILoadLocal slot)
              emit (ISliceFrom (length prefix))
              emit (IStoreLocal tmp)
              compilePatAgainst tmp inner failL varSlots
            _ -> return ()
      | otherwise -> do
          emit (ILoadLocal slot)
          emit (IListLenEq (length pats))
          emit (IJumpIfFalse failL)
          forM_ (zip [0 ..] pats) (\ (i, p) -> compileElement slot i p failL varSlots)
  where
    isRest (PRestPat _) = True
    isRest _ = False
compilePatAgainst slot (PConsPat a b) failL varSlots = do
  emit (ILoadLocal slot)
  emit IIsNonEmpty
  emit (IJumpIfFalse failL)
  tmp1 <- freshSlot
  emit (ILoadLocal slot)
  emit IHead
  emit (IStoreLocal tmp1)
  compilePatAgainst tmp1 a failL varSlots
  tmp2 <- freshSlot
  emit (ILoadLocal slot)
  emit ITail
  emit (IStoreLocal tmp2)
  compilePatAgainst tmp2 b failL varSlots
compilePatAgainst slot (PRestPat inner) failL varSlots =
  compilePatAgainst slot inner failL varSlots

compileElement :: Int -> Int -> Pattern -> Int -> Map String Int -> CompM ()
compileElement slot i pat failL varSlots = do
  tmp <- freshSlot
  emit (ILoadLocal slot)
  emit (IPushInt (fromIntegral i))
  emit IIndex
  emit (IStoreLocal tmp)
  compilePatAgainst tmp pat failL varSlots

pushLit :: Lit -> CompM ()
pushLit (LInt n) = emit (IPushInt n)
pushLit (LFloat d) = emit (IPushFloat d)
pushLit (LStr s) = emit (IPushStr s)
pushLit (LSym s) = emit (IPushSym s)
pushLit (LBool b) = emit (IPushBool b)
pushLit LNil = emit IPushNil

isResolvable :: Env -> String -> CompM Bool
isResolvable env name = do
  st <- get
  let inEnv = Map.member name env
      inGlobal = Map.member name (csGlobals st)
  return (inEnv || inGlobal)

isLocalCapture :: Env -> String -> Bool
isLocalCapture env name =
  case Map.lookup name env of
    Just (VLocal _ _) -> True
    Just (VCapture _ _) -> True
    _ -> False

loadRef :: VarRef -> CompM ()
loadRef (VLocal slot False) = emit (ILoadLocal slot)
loadRef (VLocal slot True) = emit (ILoadLocalRef slot) >> emit IDeref
loadRef (VCapture i False) = emit (ILoadCapture i)
loadRef (VCapture i True) = emit (ILoadCaptureRef i) >> emit IDeref
loadRef (VGlobalRef i) = emit (ILoadGlobal i)
loadRef (VFuncRef i) = emit (IPushFunc i)
loadRef (VBuiltinRef i) = emit (IPushBuiltin i)

storeRef :: VarRef -> CompM ()
storeRef (VLocal slot _) = emit (IStoreLocal slot)
storeRef (VCapture i _) = emit (IStoreCapture i)
storeRef (VGlobalRef i) = emit (IStoreGlobal i)
storeRef _ = failC "cannot assign to function"

resolveVar :: Env -> String -> CompM VarRef
resolveVar env name =
  case Map.lookup name env of
    Just r -> return r
    Nothing -> do
      st <- get
      case Map.lookup name (csGlobals st) of
        Just i -> return (VGlobalRef i)
        Nothing ->
          case Map.lookup name (csFuncs st) of
            Just i -> return (VFuncRef i)
            Nothing ->
              case Map.lookup name builtinNameMap of
                Just i -> return (VBuiltinRef i)
                Nothing -> failC ("undefined variable: " ++ name)

loadVar :: Env -> String -> CompM ()
loadVar env name = do
  st <- get
  let known = Map.member name env
        || Map.member name (csGlobals st)
        || Map.member name (csFuncs st)
        || Map.member name builtinNameMap
  if known
    then do
      r <- resolveVar env name
      loadRef r
    else if Map.member "self" env
      then do
        loadVar env "self"
        emit (IMethod name 0)
      else do
        let known = Map.keys env ++ Map.keys (csGlobals st) ++ Map.keys (csFuncs st) ++ Map.keys builtinNameMap
        failC ("undefined variable: " ++ name ++ suggest name known)

suggest :: String -> [String] -> String
suggest name candidates =
  case filter (\ c -> distance name c <= max 1 (min 3 (length name `div` 2))) candidates of
    [] -> ""
    ms -> " (did you mean: " ++ head (sortBy (\ a b -> compare (distance name a) (distance name b)) ms) ++ "?)"

distance :: String -> String -> Int
distance a b = levenshtein a b

levenshtein :: String -> String -> Int
levenshtein a b = table !! length a !! length b
  where
    table = [[dist i j | j <- [0 .. length b]] | i <- [0 .. length a]]
    dist 0 j = j
    dist i 0 = i
    dist i j
      | a !! (i - 1) == b !! (j - 1) = table !! (i - 1) !! (j - 1)
      | otherwise = 1 + minimum [table !! (i - 1) !! (j - 1), table !! (i - 1) !! j, table !! i !! (j - 1)]

resolveStore :: Env -> String -> CompM VarRef
resolveStore env name =
  case Map.lookup name env of
    Just r@(VLocal _ _) -> return r
    Just r@(VCapture _ _) -> return r
    Just _ -> do
      gi <- ensureGlobal name
      return (VGlobalRef gi)
    Nothing -> do
      st <- get
      case Map.lookup name (csGlobals st) of
        Just i -> return (VGlobalRef i)
        Nothing ->
          if csInFunc st
            then do
              slot <- freshSlot
              b <- boxedName name
              return (VLocal slot b)
            else do
              gi <- ensureGlobal name
              return (VGlobalRef gi)

loadGlobalName :: String -> CompM ()
loadGlobalName name = do
  st <- get
  case Map.lookup name (csGlobals st) of
    Just i -> emit (ILoadGlobal i)
    Nothing ->
      case Map.lookup name builtinNameMap of
        Just bid -> emit (IPushBuiltin bid)
        Nothing -> do
          gi <- ensureGlobal name
          emit (ILoadGlobal gi)

storeGlobalName :: String -> CompM ()
storeGlobalName name = do
  st <- get
  case Map.lookup name builtinNameMap of
    Just _ | Map.notMember name (csGlobals st) -> do
      gi <- ensureGlobal name
      emit (IStoreGlobal gi)
    _ -> do
      gi <- ensureGlobal name
      emit (IStoreGlobal gi)

builtinIdForExpr :: Env -> Expr -> CompM (Maybe Int)
builtinIdForExpr env expr =
  case expr of
    EGlobal n -> return (Map.lookup n builtinNameMap)
    EVar n -> do
      st <- get
      let shadowed = Map.member n env || Map.member n (csGlobals st) || Map.member n (csFuncs st)
      return (if shadowed then Nothing else Map.lookup n builtinNameMap)
    _ -> return Nothing

isWriteBuiltin :: Int -> Maybe Bool
isWriteBuiltin 0 = Just True
isWriteBuiltin 1 = Just True
isWriteBuiltin 2 = Just True
isWriteBuiltin 3 = Just False
isWriteBuiltin _ = Nothing

compileExpr :: Env -> Expr -> Bool -> CompM ()
compileExpr _ EEmpty _ = emit IPushNil
compileExpr env expr tailPos =
  case expr of
    ELit lit -> pushLit lit
    EVar name -> loadVar env name
    EGlobal name -> loadGlobalName name
    EList elems -> do
      mapM_ (\ e -> compileExpr env e False) elems
      emit (IMakeList (length elems))
    EDict entries -> do
      mapM_ (\ (k, v) -> do compileExpr env k False; compileExpr env v False) entries
      emit (IMakeDict (length entries))
    ERange lo hi incl -> do
      compileExpr env lo False
      compileExpr env hi False
      emit (IRange incl)
    EInterp parts -> do
      emit (IPushStr "")
      mapM_ partCompile parts
      where
        partCompile (Left s) = emit (IPushStr s) >> emit IConcat
        partCompile (Right e) = compileExpr env e False >> emit IToS >> emit IConcat
    ELambda pats body ->
      emitClosure env [Clause pats Nothing body] "<lambda>"
    ECall f args -> do
      mbid <- builtinIdForExpr env f
      case mbid >>= isWriteBuiltin of
        Just True -> do
          mapM_ (\ a -> compileExpr env a False) args
          emit (IWrite (length args))
        Just False -> do
          mapM_ (\ a -> compileExpr env a False) args
          emit (IWrite0 (length args))
        Nothing -> do
          compileExpr env f False
          mapM_ (\ a -> compileExpr env a False) args
          emit (if tailPos then ITailCall (length args) else ICall (length args))
    EInfix op l r -> compileInfix env op l r tailPos
    EMethod recv name args -> do
      compileExpr env recv False
      mapM_ (\ a -> compileExpr env a False) args
      emit (IMethod name (length args))
    EIndex cont idx -> do
      compileExpr env cont False
      compileExpr env idx False
      emit IIndex
    EStoreIndex cont idx val -> do
      compileExpr env cont False
      compileExpr env idx False
      compileExpr env val False
      emit IStoreIndex
    EIf cond th el -> do
      compileExpr env cond False
      elseL <- freshLabel
      endL <- freshLabel
      emit (IJumpIfFalse elseL)
      compileExpr env th tailPos
      emit (IJump endL)
      markLabel elseL
      compileExpr env el tailPos
      markLabel endL
    ECase scrut alts -> do
      slot <- freshSlot
      compileExpr env scrut False
      emit (IStoreLocal slot)
      compileAlts env [slot] [([p], mg, body) | (p, mg, body) <- alts] tailPos "<case>"
    ELet binds body -> do
      env' <- compileLetBinds env binds
      compileExpr env' body tailPos
    ESeq stmts -> compileSeq env stmts tailPos
    EBindStmt b -> do
      _ <- compileLetBinds env [b]
      emit IPushNil
    EAssign name rhs -> do
      compileExpr env rhs False
      ref <- resolveStore env name
      storeRef ref
      loadRef ref
    EGlobalAssign name rhs -> do
      compileExpr env rhs False
      gi <- ensureGlobal name
      emit (IStoreGlobal gi)
      emit (ILoadGlobal gi)
    EOpAssign name op rhs -> do
      ref <- resolveStore env name
      loadRef ref
      compileExpr env rhs False
      emitOpInstr op
      storeRef ref
      loadRef ref
    EComp body gens -> compileComp env body gens
    EWhile cond body -> do
      loopL <- freshLabel
      endL <- freshLabel
      pushLoop endL loopL
      markLabel loopL
      compileExpr env cond False
      emit (IJumpIfFalse endL)
      compileExpr env body False
      emit IPop
      emit (IJump loopL)
      markLabel endL
      popLoop
      emit IPushNil
    EFor pat src body -> compileFor env pat src body
    EBreak -> do
      targets <- gets csBreakLabels
      case targets of
        (l : _) -> emit (IJump l)
        [] -> failC "break outside of a loop"
    ENext -> do
      targets <- gets csNextLabels
      case targets of
        (l : _) -> emit (IJump l)
        [] -> failC "next outside of a loop"
    EReturn e -> do
      compileExpr env e False
      emit IReturn
    ETry body var handler -> do
      case builtinIdOf "try" of
        Just bid -> emit (IPushBuiltin bid)
        Nothing -> failC "internal: missing try builtin"
      emitClosure env [Clause [] Nothing body] "<tryBody>"
      emitClosure env [Clause [PVar var] Nothing handler] "<catchHandler>"
      emit (ICall 2)
    EThrow e -> compileExpr env (ECall (EVar "raise") [e]) tailPos
    ENeg e -> do
      compileExpr env e False
      emit INeg
    ENot e -> do
      compileExpr env e False
      emit INot
    EAnd l r -> do
      endL <- freshLabel
      compileExpr env l False
      emit IDup
      emit (IJumpIfFalse endL)
      emit IPop
      compileExpr env r tailPos
      markLabel endL
    EOr l r -> do
      endL <- freshLabel
      compileExpr env l False
      emit IDup
      emit (IJumpIfTrue endL)
      emit IPop
      compileExpr env r tailPos
      markLabel endL
    ERecord entries ->
      compileExpr env (EDict [(ELit (LSym k), v) | (k, v) <- entries]) tailPos
    ELetRec binds body -> do
      env' <- compileLetBinds env binds
      compileExpr env' body tailPos
    ELambdaEff pats _ body ->
      compileExpr env (ELambda pats body) tailPos
    EVarDecl name _ rhs -> declareLocal env name rhs
    EVarMut name _ rhs -> declareLocal env name rhs
    ESet name rhs -> do
      compileExpr env rhs False
      ref <- resolveStore env name
      storeRef ref
      loadRef ref
    ERef e -> do
      slot <- freshSlot
      emit (IMakeCellLocal slot)
      compileExpr env e False
      emit (IStoreLocal slot)
      emit (ILoadLocalRef slot)
    EDeref e -> do
      compileExpr env e False
      emit IDeref
    ERaw _ es ->
      case es of
        [] -> emit IPushNil
        _ -> mapM_ (\ x -> compileExpr env x False) (init es) >> compileExpr env (last es) tailPos
    ERawBlock es -> compileSeq env es tailPos
    ETypeAs e _ -> compileExpr env e tailPos
    EWith e _ -> compileExpr env e tailPos
    EStructuralAccess e field -> do
      compileExpr env e False
      emit (IMethod field 0)
    EStructuralUpdate e field v -> do
      compileExpr env e False
      compileExpr env v False
      emit (IMethod (field ++ "=") 1)
    ELazy e -> emitClosure env [Clause [] Nothing e] "<lazy>"
    EForce e -> do
      compileExpr env e False
      emit (ICall 0)

declareLocal :: Env -> String -> Expr -> CompM ()
declareLocal env name rhs = do
  slot <- freshSlot
  b <- boxedName name
  compileExpr (Map.insert name (VLocal slot b) env) rhs False
  emit (IStoreLocal slot)
  emit (ILoadLocal slot)

emitOpInstr :: String -> CompM ()
emitOpInstr "+" = emit IAdd
emitOpInstr "-" = emit ISub
emitOpInstr "*" = emit IMul
emitOpInstr "/" = emit IDiv
emitOpInstr "%" = emit IMod
emitOpInstr "**" = emit IPow
emitOpInstr "++" = emit IConcat
emitOpInstr "<<" = emit IConcat
emitOpInstr "==" = emit IEq
emitOpInstr "!=" = emit INe
emitOpInstr "<" = emit ILt
emitOpInstr ">" = emit IGt
emitOpInstr "<=" = emit ILe
emitOpInstr ">=" = emit IGe
emitOpInstr op = failC ("unknown operator " ++ op)

compileInfix :: Env -> String -> Expr -> Expr -> Bool -> CompM ()
compileInfix env "|>" l r tailPos = compilePipe env l r tailPos
compileInfix env "|" l r tailPos = compilePipe env l r tailPos
compileInfix env "?:" l r _ = do
  endL <- freshLabel
  compileExpr env l False
  emit IDup
  emit IPushNil
  emit IEq
  emit (IJumpIfFalse endL)
  emit IPop
  compileExpr env r False
  markLabel endL
compileInfix env ":" l r _ = do
  compileExpr env l False
  compileExpr env r False
  emit ICons
compileInfix env op l r tailPos = do
  st <- get
  let userFunc = Map.member op (csFuncs st) || Map.member op (csGlobals st)
  if userFunc
    then do
      loadVar env op
      compileExpr env l False
      compileExpr env r False
      emit (if tailPos then ITailCall 2 else ICall 2)
    else if op `elem` knownOps
      then do
        compileExpr env l False
        compileExpr env r False
        emitOpInstr op
      else do
        loadVar env op
        compileExpr env l False
        compileExpr env r False
        emit (if tailPos then ITailCall 2 else ICall 2)

knownOps :: [String]
knownOps = ["+", "-", "*", "/", "%", "**", "++", "<<", "==", "!=", "<", ">", "<=", ">="]

compilePipe :: Env -> Expr -> Expr -> Bool -> CompM ()
compilePipe env l r tailPos =
  case r of
    ECall f args -> do
      slot <- freshSlot
      compileExpr env l False
      emit (IStoreLocal slot)
      compileExpr env f False
      mapM_ (\ a -> compileExpr env a False) args
      emit (ILoadLocal slot)
      emit (if tailPos then ITailCall (length args + 1) else ICall (length args + 1))
    _ -> do
      compileExpr env r False
      compileExpr env l False
      emit (if tailPos then ITailCall 1 else ICall 1)

compileSeq :: Env -> [Expr] -> Bool -> CompM ()
compileSeq _ [] _ = emit IPushNil
compileSeq env [e] tailPos =
  case e of
    EBindStmt b -> do
      _ <- compileLetBinds env [b]
      emit IPushNil
    EStoreIndex (EVar n) idx val -> compileStoreIndexToVar env n idx val True tailPos
    EStoreIndex (EGlobal n) idx val -> compileStoreIndexToGlobal env n idx val True tailPos
    _ -> compileExpr env e tailPos
compileSeq env (e : rest) tailPos =
  case e of
    EBindStmt b -> do
      env' <- compileLetBinds env [b]
      compileSeq env' rest tailPos
    EAssign name rhs -> do
      resolvable <- isResolvable env name
      inF <- gets csInFunc
      if not resolvable && inF && not (isLocalCapture env name)
        then do
          slot <- freshSlot
          b <- boxedName name
          let env' = Map.insert name (VLocal slot b) env
          compileExpr env' rhs False
          emit (IStoreLocal slot)
          emit (ILoadLocal slot)
          emit IPop
          compileSeq env' rest tailPos
        else do
          compileExpr env e False
          emit IPop
          compileSeq env rest tailPos
    EStoreIndex (EVar n) idx val -> do
      compileStoreIndexToVar env n idx val False tailPos
      compileSeq env rest tailPos
    EStoreIndex (EGlobal n) idx val -> do
      compileStoreIndexToGlobal env n idx val False tailPos
      compileSeq env rest tailPos
    EVarDecl name _ rhs -> declareAndContinue env name rhs rest tailPos
    EVarMut name _ rhs -> declareAndContinue env name rhs rest tailPos
    ESet name rhs -> do
      compileExpr env rhs False
      ref <- resolveStore env name
      storeRef ref
      loadRef ref
      emit IPop
      compileSeq env rest tailPos
    _ -> do
      compileExpr env e False
      emit IPop
      compileSeq env rest tailPos

declareAndContinue :: Env -> String -> Expr -> [Expr] -> Bool -> CompM ()
declareAndContinue env name rhs rest tailPos = do
  slot <- freshSlot
  b <- boxedName name
  let env' = Map.insert name (VLocal slot b) env
  compileExpr env' rhs False
  emit (IStoreLocal slot)
  emit (ILoadLocal slot)
  emit IPop
  compileSeq env' rest tailPos

compileStoreIndexToVar :: Env -> String -> Expr -> Expr -> Bool -> Bool -> CompM ()
compileStoreIndexToVar env name idx val isLast tailPos = do
  compileExpr env (EStoreIndex (EVar name) idx val) False
  ref <- resolveStore env name
  storeRef ref
  if isLast && tailPos
    then loadRef ref
    else do
      loadRef ref
      emit IPop

compileStoreIndexToGlobal :: Env -> String -> Expr -> Expr -> Bool -> Bool -> CompM ()
compileStoreIndexToGlobal env name idx val isLast tailPos = do
  compileExpr env (EStoreIndex (EGlobal name) idx val) False
  gi <- ensureGlobal name
  emit (IStoreGlobal gi)
  if isLast && tailPos
    then emit (ILoadGlobal gi)
    else do
      emit (ILoadGlobal gi)
      emit IPop

compileLetBinds :: Env -> [Bind] -> CompM Env
compileLetBinds env binds = do
  slotsList <- mapM (\_ -> freshSlot) binds
  let slotMap = Map.fromList (zip (map bName binds) slotsList)
  env0 <- foldlEnv env slotMap
  forM_ binds (\ b -> do
                 let (isFunc, _) = normalizeBind b
                 bFlag <- boxedName (bName b)
                 if isFunc || bFlag
                   then emit (IMakeCellLocal (slotMap Map.! bName b))
                   else return ())
  forM_ binds (\ b -> initBind env0 slotMap b)
  return env0
  where
    foldlEnv e slotMap = do
      entries <- mapM (\ b -> do
                          let (isFunc, _) = normalizeBind b
                          bFlag <- boxedName (bName b)
                          return (bName b, VLocal (slotMap Map.! bName b) (bFlag || isFunc))) binds
      return (foldl (\ acc (n, r) -> Map.insert n r acc) e entries)
    initBind env' slotMap b = do
      let (isFunc, clauses) = normalizeBind b
          slot = slotMap Map.! bName b
      if isFunc
        then do
          emitClosure env' clauses (bName b)
          emit (IStoreLocal slot)
        else do
          case clauses of
            [Clause _ _ body] -> do
              compileExpr env' body False
              emit (IStoreLocal slot)
            _ -> emit IPushNil >> emit (IStoreLocal slot)

emitClosure :: Env -> [Clause] -> String -> CompM ()
emitClosure env clauses name = do
  let freeSet = Set.unions (map clauseFree clauses)
      capNames = [n | n <- Set.toAscList freeSet, isLocalCapture env n]
  capRefs <- mapM (\ n -> captureRef env n) (zip [0 ..] capNames)
  let capEnv = Map.fromList (zip capNames capRefs)
  idx <- compileFunctionCode Nothing name capEnv (length capNames) clauses
  emit (IPushClosure idx (length capNames))
  where
    captureRef env' (ci, n) =
      case Map.lookup n env' of
        Just (VLocal slot boxed) -> do
          if boxed then emit (ILoadLocalRef slot) else emit (ILoadLocal slot)
          return (VCapture ci boxed)
        Just (VCapture old boxed) -> do
          emit (ILoadCaptureRef old)
          return (VCapture ci boxed)
        _ -> failC ("internal capture failure for " ++ n)

pushLoop :: Int -> Int -> CompM ()
pushLoop breakLabel nextLabel =
  modify (\st -> st { csBreakLabels = breakLabel : csBreakLabels st, csNextLabels = nextLabel : csNextLabels st })

popLoop :: CompM ()
popLoop =
  modify (\st -> st { csBreakLabels = drop 1 (csBreakLabels st), csNextLabels = drop 1 (csNextLabels st) })

compileFor :: Env -> Pattern -> Expr -> Expr -> CompM ()
compileFor env pat src body = do
  srcSlot <- freshSlot
  tmpSlot <- freshSlot
  compileExpr env src False
  emit (IStoreLocal srcSlot)
  loopL <- freshLabel
  nextL <- freshLabel
  doneL <- freshLabel
  pushLoop doneL nextL
  markLabel loopL
  emit (ILoadLocal srcSlot)
  emit IIsNonEmpty
  emit (IJumpIfFalse doneL)
  emit (ILoadLocal srcSlot)
  emit IHead
  emit (IStoreLocal tmpSlot)
  varSlots <- allocPatternVarSlots [pat]
  compilePatAgainst tmpSlot pat nextL varSlots
  aenv <- envWithVarSlotsM env varSlots
  compileExpr aenv body False
  emit IPop
  markLabel nextL
  emit (ILoadLocal srcSlot)
  emit ITail
  emit (IStoreLocal srcSlot)
  emit (IJump loopL)
  markLabel doneL
  popLoop
  emit IPushNil

envWithVarSlotsM :: Env -> Map String Int -> CompM Env
envWithVarSlotsM env varSlots = do
  entries <- mapM (\ (n, slot) -> do b <- boxedName n; return (n, VLocal slot b)) (Map.toList varSlots)
  return (Map.union (Map.fromList entries) env)

envWithVarSlots :: Env -> Map String Int -> Env
envWithVarSlots env varSlots =
  Map.union (Map.fromList [ (n, VLocal slot False) | (n, slot) <- Map.toList varSlots ]) env

compileComp :: Env -> Expr -> [Gen] -> CompM ()
compileComp env body gens = do
  accSlot <- freshSlot
  emit (IMakeList 0)
  emit (IStoreLocal accSlot)
  compileGens env body gens accSlot
  emit (ILoadLocal accSlot)
  emit IReverseList

compileGens :: Env -> Expr -> [Gen] -> Int -> CompM ()
compileGens env body [] accSlot = do
  compileExpr env body False
  emit (IPrependLocal accSlot)
compileGens env body (GenGuard g : rest) accSlot = do
  nextL <- freshLabel
  compileExpr env g False
  emit (IJumpIfFalse nextL)
  compileGens env body rest accSlot
  markLabel nextL
compileGens env body (GenBind pat src : rest) accSlot = do
  srcSlot <- freshSlot
  tmpSlot <- freshSlot
  compileExpr env src False
  emit (IStoreLocal srcSlot)
  loopL <- freshLabel
  nextL <- freshLabel
  doneL <- freshLabel
  markLabel loopL
  emit (ILoadLocal srcSlot)
  emit IIsNonEmpty
  emit (IJumpIfFalse doneL)
  emit (ILoadLocal srcSlot)
  emit IHead
  emit (IStoreLocal tmpSlot)
  varSlots <- allocPatternVarSlots [pat]
  compilePatAgainst tmpSlot pat nextL varSlots
  aenv <- envWithVarSlotsM env varSlots
  compileGens aenv body rest accSlot
  markLabel nextL
  emit (ILoadLocal srcSlot)
  emit ITail
  emit (IStoreLocal srcSlot)
  emit (IJump loopL)
  markLabel doneL

collectBoxedForClauses :: [String] -> [Clause] -> Set String
collectBoxedForClauses capNames clauses =
  let bound0 = Set.fromList capNames
  in Set.unions [collectBoxed (Set.union bound0 (Set.fromList (concatMap patternVars (clPats c)))) (clBody c)
                 `Set.union`
                 (case clGuard c of Nothing -> Set.empty; Just g -> collectBoxed (Set.union bound0 (Set.fromList (concatMap patternVars (clPats c)))) g)
                | c <- clauses ]

collectBoxed :: Set String -> Expr -> Set String
collectBoxed bound expr =
  case expr of
    ELambda pats body ->
      let fv = freeVarsExpr expr
          captured = Set.intersection fv bound
          bound' = Set.union bound (Set.fromList (concatMap patternVars pats))
      in Set.union captured (collectBoxed bound' body)
    ELet binds body ->
      let bound' = Set.union bound (Set.fromList (map bName binds))
          initRes = Set.unions [collectBoxed bound' (clBody c) | b <- binds, c <- bClauses b]
          initGuard = Set.unions [case clGuard c of Nothing -> Set.empty; Just g -> collectBoxed bound' g | b <- binds, c <- bClauses b]
      in Set.union initRes (Set.union initGuard (collectBoxed bound' body))
    EBindStmt b ->
      let bound' = Set.insert (bName b) bound
      in Set.unions [collectBoxed bound' (clBody c) | c <- bClauses b]
    ECase scrut alts ->
      let scrutRes = collectBoxed bound scrut
          altRes = Set.unions [let b' = Set.union bound (Set.fromList (patternVars p))
                               in Set.union (collectBoxed b' body) (case mg of Nothing -> Set.empty; Just g -> collectBoxed b' g)
                              | (p, mg, body) <- alts]
      in Set.union scrutRes altRes
    EComp body gens -> compCollect bound gens body
    EFor pat src body ->
      let b' = Set.union bound (Set.fromList (patternVars pat))
      in Set.union (collectBoxed bound src) (collectBoxed b' body)
    ESeq stmts -> seqCollect bound stmts
    _ -> Set.unions (map (collectBoxed bound) (exprChildren expr))
  where
    seqCollect _ [] = Set.empty
    seqCollect b (s : rest) =
      let here = collectBoxed b s
          b' = case s of
                 EBindStmt bb -> Set.insert (bName bb) b
                 _ -> b
      in Set.union here (seqCollect b' rest)
    compCollect _ [] body = collectBoxed Set.empty body
    compCollect b (GenGuard g : rest) body =
      Set.union (collectBoxed b g) (compCollect b rest body)
    compCollect b (GenBind pat src : rest) body =
      let b' = Set.union b (Set.fromList (patternVars pat))
      in Set.union (collectBoxed b src) (compCollect b' rest body)

exprChildren :: Expr -> [Expr]
exprChildren expr =
  case expr of
    EList es -> es
    EDict es -> concatMap (\ (k, v) -> [k, v]) es
    ERange a b _ -> [a, b]
    EInterp ps -> [e | Right e <- ps]
    ECall f args -> f : args
    EInfix _ a b -> [a, b]
    EMethod r _ args -> r : args
    EIndex a b -> [a, b]
    EStoreIndex a b c -> [a, b, c]
    EIf c a b -> [c, a, b]
    ELet binds body -> [clBody c | b <- binds, c <- bClauses b] ++ [body]
    ESeq es -> es
    EAssign _ e -> [e]
    EGlobalAssign _ e -> [e]
    EOpAssign _ _ e -> [e]
    EWhile c b -> [c, b]
    EReturn e -> [e]
    ENeg e -> [e]
    ENot e -> [e]
    EAnd a b -> [a, b]
    EOr a b -> [a, b]
    _ -> []

whenC :: Bool -> CompM () -> CompM ()
whenC True act = act
whenC False _ = return ()

forM_ :: Monad m => [a] -> (a -> m ()) -> m ()
forM_ [] _ = return ()
forM_ (x : xs) f = f x >> forM_ xs f
