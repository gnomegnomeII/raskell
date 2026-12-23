module AST.AST where

import Data.Int (Int64)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map (Map)
import qualified Data.Map as Map

data Lit
  = LInt !Int64
  | LFloat !Double
  | LStr String
  | LBool !Bool
  | LSym String
  | LNil
  deriving (Eq, Show)

data Type
  = TyInt
  | TyFloat
  | TyBool
  | TyStr
  | TySym
  | TyNil
  | TyAny
  | TyVar String
  | TyList Type
  | TyDict Type Type
  | TyFun [Type] Type
  | TyRecord [(String, Type)]
  | TyUnion [Type]
  | TyRef Type
  | TyEff [Effect]
  | TyBottom
  deriving (Eq, Show, Ord)

data Effect
  = EIO
  | EState String
  | EException
  | ECustom String
  | EAlloc
  | ERead
  | EWrite
  deriving (Eq, Show, Ord)

data Subtype
  = SInt
  | SFloat
  | SBool
  | SStr
  | SSym
  | SNil
  | SList Subtype
  | SDict Subtype Subtype
  | SFun [Subtype] Subtype
  | SRecord [(String, Subtype)]
  | SUnion [Subtype]
  | SVar String
  | SAny
  deriving (Eq, Show, Ord)

data Pattern
  = PVar String
  | PTypedVar String (Maybe Type)
  | PWild
  | PLit Lit
  | PListPat [Pattern]
  | PConsPat Pattern Pattern
  | PRestPat Pattern
  | PRecordPat [(String, Pattern)]
  deriving (Eq, Show)

data Gen
  = GenBind Pattern Expr
  | GenGuard Expr
  deriving (Show)

data Clause = Clause
  { clPats :: [Pattern]
  , clGuard :: Maybe Expr
  , clBody :: !Expr
  } deriving (Show)

data Bind = Bind
  { bName :: !String
  , bType :: Maybe Type
  , bEffects :: [Effect]
  , bClauses :: [Clause]
  } deriving (Show)

data Expr
  = ELit Lit
  | EVar String
  | EGlobal String
  | EList [Expr]
  | EDict [(Expr, Expr)]
  | ERecord [(String, Expr)]
  | ERange Expr Expr Bool
  | EInterp [Either String Expr]
  | ELambda [Pattern] Expr
  | ELambdaEff [Pattern] [Effect] Expr
  | ECall Expr [Expr]
  | EInfix String Expr Expr
  | EMethod Expr String [Expr]
  | EIndex Expr Expr
  | EStoreIndex Expr Expr Expr
  | EIf Expr Expr Expr
  | ECase Expr [(Pattern, Maybe Expr, Expr)]
  | ELet [Bind] Expr
  | ELetRec [Bind] Expr
  | ESeq [Expr]
  | EBindStmt Bind
  | EAssign String Expr
  | EGlobalAssign String Expr
  | EOpAssign String String Expr
  | EComp Expr [Gen]
  | EWhile Expr Expr
  | EFor Pattern Expr Expr
  | EReturn Expr
  | ENeg Expr
  | ENot Expr
  | EAnd Expr Expr
  | EOr Expr Expr
  | EEmpty
  | EVarDecl String (Maybe Type) Expr
  | EVarMut String (Maybe Type) Expr
  | ESet String Expr
  | ERef Expr
  | EDeref Expr
  | ERaw String [Expr]
  | ERawBlock [Expr]
  | ETypeAs Expr Type
  | ETry Expr String Expr
  | EThrow Expr
  | EWith Expr [Effect]
  | EStructuralAccess Expr String
  | EStructuralUpdate Expr String Expr
  | ELazy Expr
  | EForce Expr
  | EBreak
  | ENext
  deriving (Show)

data Top
  = TBind Bind
  | TType String Type
  | TEffectDecl String [Effect]
  | TForeign String Type
  | TStmt Expr
  deriving (Show)

type Prog = [Top]

patternVars :: Pattern -> [String]
patternVars (PVar n) = [n]
patternVars (PTypedVar n _) = [n]
patternVars PWild = []
patternVars (PLit _) = []
patternVars (PListPat ps) = concatMap patternVars ps
patternVars (PConsPat a b) = patternVars a ++ patternVars b
patternVars (PRestPat p) = patternVars p
patternVars (PRecordPat fs) = concatMap (patternVars . snd) fs

clauseFree :: Clause -> Set String
clauseFree c =
  let bound = Set.fromList (concatMap patternVars (clPats c))
      g = case clGuard c of
            Nothing -> Set.empty
            Just e -> freeVarsExpr e
  in Set.difference (Set.union (freeVarsExpr (clBody c)) g) bound

bindFree :: Bind -> Set String
bindFree b = Set.unions (map clauseFree (bClauses b))

freeVarsExpr :: Expr -> Set String
freeVarsExpr expr = go expr
  where
    go (ELit _) = Set.empty
    go (EVar n) = Set.singleton n
    go (EGlobal _) = Set.empty
    go (EList es) = Set.unions (map go es)
    go (EDict es) = Set.unions [Set.unions (map go [k, v]) | (k, v) <- es]
    go (ERecord fs) = Set.unions [go v | (_, v) <- fs]
    go (ERange a b _) = Set.union (go a) (go b)
    go (EInterp ps) = Set.unions [case p of Left _ -> Set.empty; Right e -> go e | p <- ps]
    go (ELambda pats body) = Set.difference (go body) (Set.fromList (concatMap patternVars pats))
    go (ELambdaEff pats _ body) = Set.difference (go body) (Set.fromList (concatMap patternVars pats))
    go (ECall f args) = Set.unions (map go (f : args))
    go (EInfix _ a b) = Set.union (go a) (go b)
    go (EMethod r _ args) = Set.unions (map go (r : args))
    go (EIndex a b) = Set.union (go a) (go b)
    go (EStoreIndex a b c) = Set.unions (map go [a, b, c])
    go (EIf c a b) = Set.unions (map go [c, a, b])
    go (ECase s alts) =
      let altFree (p, mg, body) =
            let bound = Set.fromList (patternVars p)
                g = case mg of
                      Nothing -> Set.empty
                      Just e -> go e
            in Set.difference (Set.union (go body) g) bound
      in Set.union (go s) (Set.unions (map altFree alts))
    go (ELet binds body) =
      let names = Set.fromList (map bName binds)
          initFree = Set.unions (map bindFree binds)
      in Set.difference (Set.union initFree (go body)) names
    go (ELetRec binds body) =
      let names = Set.fromList (map bName binds)
          initFree = Set.unions (map bindFree binds)
      in Set.difference (Set.union initFree (go body)) names
    go (ESeq es) = Set.unions (map go es)
    go (EBindStmt b) = Set.difference (bindFree b) (Set.singleton (bName b))
    go (EAssign n e) = Set.insert n (go e)
    go (EGlobalAssign _ e) = go e
    go (EOpAssign n _ e) = Set.insert n (go e)
    go (EComp body gens) = compGo Set.empty gens body
    go (EWhile c body) = Set.union (go c) (go body)
    go (EFor pat src body) =
      let bound = Set.fromList (patternVars pat)
      in Set.union (go src) (Set.difference (go body) bound)
    go (EReturn e) = go e
    go (ENeg e) = go e
    go (ENot e) = go e
    go (EAnd a b) = Set.union (go a) (go b)
    go (EOr a b) = Set.union (go a) (go b)
    go EEmpty = Set.empty
    go (EVarDecl _ _ e) = go e
    go (EVarMut _ _ e) = go e
    go (ESet n e) = Set.union (Set.singleton n) (go e)
    go (ERef e) = go e
    go (EDeref e) = go e
    go (ERaw _ es) = Set.unions (map go es)
    go (ERawBlock es) = Set.unions (map go es)
    go (ETypeAs e _) = go e
    go (ETry e _ h) = Set.union (go e) (go h)
    go (EThrow e) = go e
    go (EWith e _) = go e
    go (EStructuralAccess e _) = go e
    go (EStructuralUpdate e _ v) = Set.union (go e) (go v)
    go (ELazy e) = go e
    go (EForce e) = go e
    go EBreak = Set.empty
    go ENext = Set.empty
    compGo _ [] body = go body
    compGo _ (GenGuard g : rest) body = Set.union (go g) (compGo Set.empty rest body)
    compGo bound (GenBind pat src : rest) body =
      let bound' = Set.union bound (Set.fromList (patternVars pat))
          restFree = compGo bound' rest body
          srcFree = Set.difference (go src) bound
      in Set.union srcFree restFree

groupBinds :: [(String, Clause)] -> [Bind]
groupBinds [] = []
groupBinds ((n, c) : rest) =
  let (same, others) = span (\(n', _) -> n' == n) rest
  in Bind n Nothing [] (c : map snd same) : groupBinds others

subtypeCheck :: Subtype -> Subtype -> Bool
subtypeCheck SAny _ = True
subtypeCheck _ SAny = True
subtypeCheck a b = a <= b

joinTypes :: Type -> Type -> Type
joinTypes TyAny _ = TyAny
joinTypes _ TyAny = TyAny
joinTypes TyBottom b = b
joinTypes a TyBottom = a
joinTypes a b
  | a == b = a
  | otherwise = TyUnion [a, b]

meetTypes :: Type -> Type -> Type
meetTypes TyAny b = b
meetTypes a TyAny = a
meetTypes TyBottom _ = TyBottom
meetTypes _ TyBottom = TyBottom
meetTypes a b
  | a == b = a
  | otherwise = TyUnion [a, b]

typeToSubtype :: Type -> Subtype
typeToSubtype TyInt = SInt
typeToSubtype TyFloat = SFloat
typeToSubtype TyBool = SBool
typeToSubtype TyStr = SStr
typeToSubtype TySym = SSym
typeToSubtype TyNil = SNil
typeToSubtype TyAny = SAny
typeToSubtype (TyVar n) = SVar n
typeToSubtype (TyList t) = SList (typeToSubtype t)
typeToSubtype (TyDict k v) = SDict (typeToSubtype k) (typeToSubtype v)
typeToSubtype (TyFun as r) = SFun (map typeToSubtype as) (typeToSubtype r)
typeToSubtype (TyRecord fs) = SRecord [(n, typeToSubtype t) | (n, t) <- fs]
typeToSubtype (TyUnion ts) = SUnion (map typeToSubtype ts)
typeToSubtype (TyRef t) = SVar "Ref"
typeToSubtype (TyEff _) = SVar "Effect"
typeToSubtype TyBottom = SVar "Bottom"

subtypeToType :: Subtype -> Type
subtypeToType SInt = TyInt
subtypeToType SFloat = TyFloat
subtypeToType SBool = TyBool
subtypeToType SStr = TyStr
subtypeToType SSym = TySym
subtypeToType SNil = TyNil
subtypeToType SAny = TyAny
subtypeToType (SVar n) = TyVar n
subtypeToType (SList t) = TyList (subtypeToType t)
subtypeToType (SDict k v) = TyDict (subtypeToType k) (subtypeToType v)
subtypeToType (SFun as r) = TyFun (map subtypeToType as) (subtypeToType r)
subtypeToType (SRecord fs) = TyRecord [(n, subtypeToType t) | (n, t) <- fs]
subtypeToType (SUnion ts) = TyUnion (map subtypeToType ts)