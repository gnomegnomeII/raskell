module Desugar.Desugar where

import AST.AST
import HIR.HIR
import Control.Monad.State
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Maybe (fromMaybe)

type DesugarM = State DesugarState

data DesugarState = DesugarState
  { dsVarTypes :: Map String Type
  , dsVarMutable :: Set String
  , dsEffects :: Set Effect
  , dsNextTemp :: Int
  , dsInMutContext :: Bool
  } deriving (Show)

initialState :: DesugarState
initialState = DesugarState Map.empty Set.empty Set.empty 0 False

freshTemp :: DesugarM String
freshTemp = do
  n <- gets dsNextTemp
  modify $ \s -> s { dsNextTemp = n + 1 }
  return ("_tmp" ++ show n)

desugarProg :: Prog -> HIRProg
desugarProg prog = evalState (mapM desugarTop prog) initialState

desugarTop :: Top -> DesugarM HIRTop
desugarTop (TBind b) = HTBind <$> desugarBind b
desugarTop (TType name ty) = return (HTType name ty)
desugarTop (TEffectDecl name effs) = return (HTEffect name effs)
desugarTop (TForeign name ty) = return (HTForeign name ty)
desugarTop (TStmt e) = HTStmt <$> desugarExpr e

desugarBind :: Bind -> DesugarM HIRBind
desugarBind b = do
  let effects = Set.union (Set.fromList (bEffects b)) (collectEffects (bClauses b))
  modify $ \s -> s { dsEffects = Set.union (dsEffects s) effects }
  params <- case bClauses b of
    (Clause pats _ _ : _) -> mapM desugarParam pats
    _ -> return []
  body <- case bClauses b of
    [Clause _ _ body] -> desugarExpr body
    _ -> do
      alts <- mapM desugarClause (bClauses b)
      return (HCase (HVar "match" TyAny) alts TyAny)
  modify $ \s -> s { dsEffects = Set.empty }
  return (HIRBind (bName b) (fromMaybe TyAny (bType b)) effects params body)

desugarParam :: Pattern -> DesugarM HIRParam
desugarParam (PVar n) = return (HIRParam n TyAny False)
desugarParam (PTypedVar n (Just ty)) = return (HIRParam n ty False)
desugarParam (PTypedVar n Nothing) = return (HIRParam n TyAny False)
desugarParam PWild = do
  n <- freshTemp
  return (HIRParam n TyAny False)
desugarParam _ = do
  n <- freshTemp
  return (HIRParam n TyAny False)

desugarClause :: Clause -> DesugarM (HIRPat, Maybe HIRExpr, HIRExpr)
desugarClause (Clause pats guard body) = do
  hpats <- mapM desugarPat pats
  mg <- case guard of
    Nothing -> return Nothing
    Just g -> Just <$> desugarExpr g
  hb <- desugarExpr body
  let hp = case hpats of
             [p] -> p
             ps -> HPListPat ps
  return (hp, mg, hb)

desugarPat :: Pattern -> DesugarM HIRPat
desugarPat (PVar n) = return (HPVar n)
desugarPat (PTypedVar n (Just ty)) = return (HPTypedVar n ty)
desugarPat (PTypedVar n Nothing) = return (HPVar n)
desugarPat PWild = return HPWild
desugarPat (PLit l) = return (HPLit l)
desugarPat (PListPat ps) = HPListPat <$> mapM desugarPat ps
desugarPat (PConsPat a b) = HPConsPat <$> desugarPat a <*> desugarPat b
desugarPat (PRestPat p) = HPRestPat <$> desugarPat p
desugarPat (PRecordPat fs) = HPRecordPat <$> mapM (\(n, p) -> (,) n <$> desugarPat p) fs

collectEffects :: [Clause] -> Set Effect
collectEffects clauses = Set.unions (map clauseEffects clauses)

clauseEffects :: Clause -> Set Effect
clauseEffects (Clause _ guard body) =
  Set.union (maybe Set.empty exprEffects guard) (exprEffects body)

exprEffects :: Expr -> Set Effect
exprEffects (ELit _) = Set.empty
exprEffects (EVar _) = Set.empty
exprEffects (EGlobal _) = Set.empty
exprEffects (EList es) = Set.unions (map exprEffects es)
exprEffects (EDict es) = Set.unions [Set.union (exprEffects k) (exprEffects v) | (k, v) <- es]
exprEffects (ERecord fs) = Set.unions [exprEffects e | (_, e) <- fs]
exprEffects (ERange a b _) = Set.union (exprEffects a) (exprEffects b)
exprEffects (EInterp ps) = Set.unions [case p of Left _ -> Set.empty; Right e -> exprEffects e | p <- ps]
exprEffects (ELambda _ body) = exprEffects body
exprEffects (ELambdaEff _ _ body) = exprEffects body
exprEffects (ECall f args) = Set.unions (map exprEffects (f : args))
exprEffects (EInfix _ a b) = Set.union (exprEffects a) (exprEffects b)
exprEffects (EMethod r _ args) = Set.unions (map exprEffects (r : args))
exprEffects (EIndex a b) = Set.union (exprEffects a) (exprEffects b)
exprEffects (EStoreIndex a b c) = Set.unions (map exprEffects [a, b, c])
exprEffects (EIf c a b) = Set.unions (map exprEffects [c, a, b])
exprEffects (ECase s alts) = Set.union (exprEffects s) (Set.unions [Set.union (exprEffects b) (maybe Set.empty exprEffects g) | (_, g, b) <- alts])
exprEffects (ELet binds body) = Set.union (Set.unions (map bindEffects binds)) (exprEffects body)
exprEffects (ELetRec binds body) = Set.union (Set.unions (map bindEffects binds)) (exprEffects body)
exprEffects (ESeq es) = Set.unions (map exprEffects es)
exprEffects (EBindStmt b) = bindEffects b
exprEffects (EAssign _ e) = exprEffects e
exprEffects (EGlobalAssign _ e) = exprEffects e
exprEffects (EOpAssign _ _ e) = exprEffects e
exprEffects (EComp body gens) = Set.union (exprEffects body) (Set.unions (map genEffects gens))
exprEffects (EWhile c b) = Set.union (exprEffects c) (exprEffects b)
exprEffects (EFor _ src b) = Set.union (exprEffects src) (exprEffects b)
exprEffects (EReturn e) = exprEffects e
exprEffects (ENeg e) = exprEffects e
exprEffects (ENot e) = exprEffects e
exprEffects (EAnd a b) = Set.union (exprEffects a) (exprEffects b)
exprEffects (EOr a b) = Set.union (exprEffects a) (exprEffects b)
exprEffects EEmpty = Set.empty
exprEffects (EVarDecl _ _ e) = exprEffects e
exprEffects (EVarMut _ _ e) = exprEffects e
exprEffects (ESet _ e) = exprEffects e
exprEffects (ERef e) = exprEffects e
exprEffects (EDeref e) = exprEffects e
exprEffects (ERaw _ es) = Set.unions (map exprEffects es)
exprEffects (ERawBlock es) = Set.unions (map exprEffects es)
exprEffects (ETypeAs e _) = exprEffects e
exprEffects (ETry e _ h) = Set.union (exprEffects e) (exprEffects h)
exprEffects (EThrow e) = exprEffects e
exprEffects (EWith e _) = exprEffects e
exprEffects (EStructuralAccess e _) = exprEffects e
exprEffects (EStructuralUpdate e _ v) = Set.union (exprEffects e) (exprEffects v)

bindEffects :: Bind -> Set Effect
bindEffects b = Set.unions (map clauseEffects (bClauses b))

genEffects :: Gen -> Set Effect
genEffects (GenBind _ src) = exprEffects src
genEffects (GenGuard g) = exprEffects g

desugarExpr :: Expr -> DesugarM HIRExpr
desugarExpr (ELit l) = return (HLit l)
desugarExpr (EVar n) = do
  ty <- gets (Map.findWithDefault TyAny n . dsVarTypes)
  return (HVar n ty)
desugarExpr (EGlobal n) = return (HGlobal n TyAny)
desugarExpr (EList es) = do
  hes <- mapM desugarExpr es
  return (HList hes (TyList TyAny))
desugarExpr (EDict es) = do
  hes <- mapM (\(k, v) -> (,) <$> desugarExpr k <*> desugarExpr v) es
  return (HDict hes TyAny TyAny)
desugarExpr (ERecord fs) = do
  hfs <- mapM (\(n, e) -> (,) n <$> desugarExpr e) fs
  let fields = Map.fromList [(n, TyAny) | (n, _) <- hfs]
  return (HRecord hfs fields)
desugarExpr (ERange a b incl) = do
  ha <- desugarExpr a
  hb <- desugarExpr b
  return (HRange ha hb incl (TyList TyInt))
desugarExpr (EInterp ps) = do
  hps <- mapM (either (return . Left) (fmap Right . desugarExpr)) ps
  return (HInterp hps TyStr)
desugarExpr (ELambda pats body) = do
  params <- mapM desugarParam pats
  hbody <- desugarExpr body
  effs <- gets dsEffects
  return (HLambda params hbody effs (TyFun (map hpType params) TyAny))
desugarExpr (ELambdaEff pats effs body) = do
  params <- mapM desugarParam pats
  hbody <- desugarExpr body
  return (HLambda params hbody (Set.fromList effs) (TyFun (map hpType params) TyAny))
desugarExpr (ECall f args) = do
  hf <- desugarExpr f
  hargs <- mapM desugarExpr args
  effs <- gets dsEffects
  return (HCall hf hargs effs TyAny)
desugarExpr (EInfix op a b) = do
  ha <- desugarExpr a
  hb <- desugarExpr b
  return (HInfix op ha hb TyAny)
desugarExpr (EMethod r name args) = do
  hr <- desugarExpr r
  hargs <- mapM desugarExpr args
  effs <- gets dsEffects
  return (HMethod hr name hargs effs TyAny)
desugarExpr (EIndex a b) = do
  ha <- desugarExpr a
  hb <- desugarExpr b
  return (HIndex ha hb TyAny)
desugarExpr (EStoreIndex a b c) = do
  ha <- desugarExpr a
  hb <- desugarExpr b
  hc <- desugarExpr c
  return (HStoreIndex ha hb hc TyAny)
desugarExpr (EIf c a b) = do
  hc <- desugarExpr c
  ha <- desugarExpr a
  hb <- desugarExpr b
  return (HIf hc ha hb TyAny)
desugarExpr (ECase s alts) = do
  hs <- desugarExpr s
  halts <- mapM (\(p, g, b) -> (,,) <$> desugarPat p <*> mapM desugarExpr g <*> desugarExpr b) alts
  return (HCase hs halts TyAny)
desugarExpr (ELet binds body) = do
  hbinds <- mapM desugarLetBind binds
  hbody <- desugarExpr body
  return (HLet hbinds hbody TyAny)
desugarExpr (ELetRec binds body) = do
  hbinds <- mapM desugarLetBind binds
  hbody <- desugarExpr body
  return (HLetRec hbinds hbody TyAny)
desugarExpr (ESeq es) = do
  hes <- mapM desugarExpr es
  return (HSeq hes TyAny)
desugarExpr (EBindStmt b) = do
  hb <- desugarBind b
  return (HLet [hb] (HVar (bName b) TyAny) TyAny)
desugarExpr (EAssign n e) = do
  he <- desugarExpr e
  modify $ \s -> s { dsVarMutable = Set.insert n (dsVarMutable s) }
  return (HAssign n he TyAny)
desugarExpr (EGlobalAssign n e) = do
  he <- desugarExpr e
  return (HAssign n he TyAny)
desugarExpr (EOpAssign n op e) = do
  he <- desugarExpr e
  let hvar = HVar n TyAny
      hbin = HInfix op hvar he TyAny
  return (HAssign n hbin TyAny)
desugarExpr (EComp body gens) = do
  hbody <- desugarExpr body
  hgens <- mapM desugarGen gens
  effs <- gets dsEffects
  return (HLetRec [] (HCall (HVar "comp" TyAny) (hbody : hgens) effs TyAny) TyAny)
desugarExpr (EWhile c b) = do
  hc <- desugarExpr c
  hb <- desugarExpr b
  return (HLetRec [HIRBind "while_loop" TyAny (Set.singleton EIO) [] (HIf hc hb (HVar "while_loop" TyAny) TyAny)] (HVar "while_loop" TyAny) TyAny)
desugarExpr (EFor pat src body) = do
  _ <- desugarPat pat
  hsrc <- desugarExpr src
  hbody <- desugarExpr body
  effs <- gets dsEffects
  return (HCall (HVar "for" TyAny) [hsrc, HLambda [HIRParam "x" TyAny False] hbody effs TyAny] effs TyAny)
desugarExpr (EReturn e) = desugarExpr e
desugarExpr (ENeg e) = do
  he <- desugarExpr e
  return (HInfix "-" (HLit (LInt 0)) he TyAny)
desugarExpr (ENot e) = do
  he <- desugarExpr e
  return (HInfix "!=" he (HLit (LBool False)) TyAny)
desugarExpr (EAnd a b) = do
  ha <- desugarExpr a
  hb <- desugarExpr b
  return (HInfix "&&" ha hb TyBool)
desugarExpr (EOr a b) = do
  ha <- desugarExpr a
  hb <- desugarExpr b
  return (HInfix "||" ha hb TyBool)
desugarExpr EEmpty = return (HLit LNil)
desugarExpr (EVarDecl n mty e) = do
  he <- desugarExpr e
  modify $ \s -> s { dsVarTypes = Map.insert n (fromMaybe TyAny mty) (dsVarTypes s) }
  return (HVarDecl n mty he False TyAny)
desugarExpr (EVarMut n mty e) = do
  he <- desugarExpr e
  modify $ \s -> s { dsVarTypes = Map.insert n (fromMaybe TyAny mty) (dsVarTypes s), dsVarMutable = Set.insert n (dsVarMutable s) }
  return (HVarMut n mty he False TyAny)
desugarExpr (ESet n e) = do
  he <- desugarExpr e
  return (HSet n he TyAny)
desugarExpr (ERef e) = do
  he <- desugarExpr e
  return (HRef he (TyRef TyAny))
desugarExpr (EDeref e) = do
  he <- desugarExpr e
  return (HDeref he TyAny)
desugarExpr (ERaw s es) = do
  hes <- mapM desugarExpr es
  return (HRaw s hes TyAny)
desugarExpr (ERawBlock es) = do
  hes <- mapM desugarExpr es
  return (HRawBlock hes TyAny)
desugarExpr (ETypeAs e ty) = do
  he <- desugarExpr e
  return (HTypeAs he ty)
desugarExpr (ETry e var h) = do
  he <- desugarExpr e
  hh <- desugarExpr h
  return (HTry he var hh TyAny)
desugarExpr (EThrow e) = do
  he <- desugarExpr e
  return (HThrow he TyAny)
desugarExpr (EWith e effs) = do
  he <- desugarExpr e
  return (HWith he effs TyAny)
desugarExpr (EStructuralAccess e field) = do
  he <- desugarExpr e
  return (HStructuralAccess he field TyAny)
desugarExpr (EStructuralUpdate e field v) = do
  he <- desugarExpr e
  hv <- desugarExpr v
  return (HStructuralUpdate he field hv TyAny)

desugarLetBind :: Bind -> DesugarM HIRBind
desugarLetBind b = do
  let effects = Set.union (Set.fromList (bEffects b)) (collectEffects (bClauses b))
  params <- case bClauses b of
    (Clause pats _ _ : _) -> mapM desugarParam pats
    _ -> return []
  body <- case bClauses b of
    [Clause _ _ body] -> desugarExpr body
    _ -> do
      alts <- mapM desugarClause (bClauses b)
      return (HCase (HVar "match" TyAny) alts TyAny)
  return (HIRBind (bName b) (fromMaybe TyAny (bType b)) effects params body)

desugarGen :: Gen -> DesugarM HIRExpr
desugarGen (GenBind pat src) = do
  _ <- desugarPat pat
  hsrc <- desugarExpr src
  effs <- gets dsEffects
  return (HCall (HVar "bind" TyAny) [hsrc, HLambda [HIRParam "x" TyAny False] (HVar "x" TyAny) effs TyAny] effs TyAny)
desugarGen (GenGuard g) = desugarExpr g