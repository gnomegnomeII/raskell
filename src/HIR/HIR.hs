module HIR.HIR where

import AST.AST (Type (..), Effect (..), Lit (..))
import Data.Int (Int64)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Maybe (fromMaybe)
import Control.Applicative ((<|>))

data Region = Region
  { rName :: String
  , rVars :: Map String (Type, Bool)
  } deriving (Show)

data HIRExpr
  = HLit Lit
  | HVar String Type
  | HGlobal String Type
  | HList [HIRExpr] Type
  | HDict [(HIRExpr, HIRExpr)] Type Type
  | HRecord [(String, HIRExpr)] (Map String Type)
  | HRange HIRExpr HIRExpr Bool Type
  | HInterp [Either String HIRExpr] Type
  | HLambda [HIRParam] HIRExpr (Set Effect) Type
  | HCall HIRExpr [HIRExpr] (Set Effect) Type
  | HInfix String HIRExpr HIRExpr Type
  | HMethod HIRExpr String [HIRExpr] (Set Effect) Type
  | HIndex HIRExpr HIRExpr Type
  | HStoreIndex HIRExpr HIRExpr HIRExpr Type
  | HIf HIRExpr HIRExpr HIRExpr Type
  | HCase HIRExpr [(HIRPat, Maybe HIRExpr, HIRExpr)] Type
  | HLet [HIRBind] HIRExpr Type
  | HLetRec [HIRBind] HIRExpr Type
  | HSeq [HIRExpr] Type
  | HAssign String HIRExpr Type
  | HVarDecl String (Maybe Type) HIRExpr Bool Type
  | HVarMut String (Maybe Type) HIRExpr Bool Type
  | HSet String HIRExpr Type
  | HRef HIRExpr Type
  | HDeref HIRExpr Type
  | HRaw String [HIRExpr] Type
  | HRawBlock [HIRExpr] Type
  | HTypeAs HIRExpr Type
  | HTry HIRExpr String HIRExpr Type
  | HThrow HIRExpr Type
  | HWith HIRExpr [Effect] Type
  | HStructuralAccess HIRExpr String Type
  | HStructuralUpdate HIRExpr String HIRExpr Type
  | HRegionEnter Region HIRExpr Type
  | HRegionExit String Type
  | HAlloc Int Type
  | HFree HIRExpr Type
  deriving (Show)

data HIRParam = HIRParam
  { hpName :: String
  , hpType :: Type
  , hpMutable :: Bool
  } deriving (Show)

data HIRPat
  = HPVar String
  | HPTypedVar String Type
  | HPWild
  | HPLit Lit
  | HPListPat [HIRPat]
  | HPConsPat HIRPat HIRPat
  | HPRestPat HIRPat
  | HPRecordPat [(String, HIRPat)]
  deriving (Show)

data HIRBind = HIRBind
  { hbName :: String
  , hbType :: Type
  , hbEffects :: Set Effect
  , hbParams :: [HIRParam]
  , hbBody :: HIRExpr
  } deriving (Show)

data HIRTop
  = HTBind HIRBind
  | HTType String Type
  | HTEffect String [Effect]
  | HTForeign String Type
  | HTStmt HIRExpr
  deriving (Show)

type HIRProg = [HIRTop]

data EffectRow = EffectRow
  { erEffects :: Set Effect
  , erVariable :: Maybe String
  } deriving (Show, Eq)

emptyEffectRow :: EffectRow
emptyEffectRow = EffectRow Set.empty Nothing

combineEffects :: EffectRow -> EffectRow -> EffectRow
combineEffects (EffectRow e1 v1) (EffectRow e2 v2) =
  EffectRow (Set.union e1 e2) (v1 <|> v2)

subsumeEffects :: EffectRow -> EffectRow -> Bool
subsumeEffects (EffectRow req var) (EffectRow avail _) = req `Set.isSubsetOf` avail

type Subst = Map String Type

composeSubst :: Subst -> Subst -> Subst
composeSubst s1 s2 = Map.union (Map.map (applySubst s1) s2) s1

applySubst :: Subst -> Type -> Type
applySubst s (TyVar n) = Map.findWithDefault (TyVar n) n s
applySubst s (TyList t) = TyList (applySubst s t)
applySubst s (TyDict k v) = TyDict (applySubst s k) (applySubst s v)
applySubst s (TyFun as r) = TyFun (map (applySubst s) as) (applySubst s r)
applySubst s (TyRecord fs) = TyRecord [(n, applySubst s t) | (n, t) <- fs]
applySubst s (TyUnion ts) = TyUnion (map (applySubst s) ts)
applySubst s (TyRef t) = TyRef (applySubst s t)
applySubst s (TyEff es) = TyEff (map (applyEffectSubst s) es)
applySubst _ t = t

applyEffectSubst :: Subst -> Effect -> Effect
applyEffectSubst _ (EState n) = EState n
applyEffectSubst _ e = e

unify :: Type -> Type -> Either String Subst
unify a b = unify' Map.empty a b

unify' :: Subst -> Type -> Type -> Either String Subst
unify' s TyAny _ = Right s
unify' s _ TyAny = Right s
unify' s (TyVar n) t
  | n `Map.member` s = unify' s (s Map.! n) t
  | occursCheck n t = Left ("occurs check failed: " ++ n ++ " in " ++ show t)
  | otherwise = Right (Map.insert n t s)
unify' s t (TyVar n) = unify' s (TyVar n) t
unify' s (TyList a) (TyList b) = unify' s a b
unify' s (TyDict ka va) (TyDict kb vb) = do
  s1 <- unify' s ka kb
  unify' s1 va vb
unify' s (TyFun as ar) (TyFun bs br) = do
  s1 <- unifyLists s as bs
  unify' s1 ar br
unify' s (TyRecord fs1) (TyRecord fs2) = do
  let keys1 = Map.fromList fs1
      keys2 = Map.fromList fs2
  if Map.keysSet keys1 == Map.keysSet keys2
    then foldM (\acc k -> unify' acc (keys1 Map.! k) (keys2 Map.! k)) s (Map.keys keys1)
    else Left ("record field mismatch: " ++ show (Map.keys keys1) ++ " vs " ++ show (Map.keys keys2))
unify' s (TyUnion ts1) (TyUnion ts2) = unifyLists s ts1 ts2
unify' s (TyRef a) (TyRef b) = unify' s a b
unify' s (TyEff e1) (TyEff e2) = if e1 == e2 then Right s else Left ("effect mismatch: " ++ show e1 ++ " vs " ++ show e2)
unify' s a b
  | a == b = Right s
  | otherwise = Left ("cannot unify: " ++ show a ++ " with " ++ show b)

occursCheck :: String -> Type -> Bool
occursCheck n (TyVar m) = n == m
occursCheck n (TyList t) = occursCheck n t
occursCheck n (TyDict k v) = occursCheck n k || occursCheck n v
occursCheck n (TyFun as r) = any (occursCheck n) as || occursCheck n r
occursCheck n (TyRecord fs) = any (occursCheck n . snd) fs
occursCheck n (TyUnion ts) = any (occursCheck n) ts
occursCheck n (TyRef t) = occursCheck n t
occursCheck _ _ = False

unifyLists :: Subst -> [Type] -> [Type] -> Either String Subst
unifyLists s [] [] = Right s
unifyLists s (a:as) (b:bs) = do
  s1 <- unify' s a b
  unifyLists s1 as bs
unifyLists _ _ _ = Left "list length mismatch in unification"

foldM :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldM _ z [] = return z
foldM f z (x:xs) = f z x >>= \z' -> foldM f z' xs