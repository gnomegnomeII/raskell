module Analysis.Stats where

import AST.AST
import Data.Map (Map)
import qualified Data.Map as Map
import Data.List (intercalate)

data ProgStats = ProgStats
  { stTopLevel :: Int
  , stFunctions :: Int
  , stStatements :: Int
  , stExprs :: Int
  , stLambdas :: Int
  , stClasses :: Int
  , stMaxDepth :: Int
  , stCtorCounts :: Map String Int
  } deriving (Show)

computeStats :: Prog -> ProgStats
computeStats prog = foldl addTop base { stTopLevel = length prog } prog
  where
    base = ProgStats 0 0 0 0 0 0 0 Map.empty
    addTop acc (TStmt e) =
      let (n, counts, lam, depth) = countExpr e
      in acc { stStatements = stStatements acc + 1
             , stExprs = stExprs acc + n
             , stLambdas = stLambdas acc + lam
             , stMaxDepth = max (stMaxDepth acc) depth
             , stCtorCounts = Map.unionWith (+) (stCtorCounts acc) counts
             }
    addTop acc (TBind b) =
      let (n, counts, lam, depth) = countClauses (bClauses b)
          isClass = isClassBind b
      in acc { stFunctions = stFunctions acc + (if isClass then 0 else 1)
             , stClasses = stClasses acc + (if isClass then 1 else 0)
             , stExprs = stExprs acc + n
             , stLambdas = stLambdas acc + lam
             , stMaxDepth = max (stMaxDepth acc) depth
             , stCtorCounts = Map.unionWith (+) (stCtorCounts acc) counts
             }
    addTop acc _ = acc

isClassBind :: Bind -> Bool
isClassBind b =
  case bClauses b of
    [Clause [] _ (EDict entries)] ->
      any (\ (k, _) -> show k == show (ELit (LSym "__class"))) entries
    _ -> False

countClauses :: [Clause] -> (Int, Map String Int, Int, Int)
countClauses clauses = foldl add (0, Map.empty, 0, 0) clauses
  where
    add (n, counts, lam, depth) (Clause _ mg body) =
      let (n1, c1, l1, d1) = countExpr body
          (n2, c2, l2, d2) = maybe (0, Map.empty, 0, 0) countExpr mg
      in (n + n1 + n2, Map.unionWith (+) counts (Map.unionWith (+) c1 c2), lam + l1 + l2, max depth (max d1 d2))

countExpr :: Expr -> (Int, Map String Int, Int, Int)
countExpr e =
  let (kids, extraLam) = children e
      name = ctorName e
      (n, counts, lam, depth) = foldl addChild (0, Map.empty, 0, 0) kids
  in (n + 1, Map.insertWith (+) name 1 counts, lam + extraLam, depth + 1)
  where
    addChild (n, counts, lam, depth) child =
      let (n1, c1, l1, d1) = countExpr child
      in (n + n1, Map.unionWith (+) counts c1, lam + l1, max depth d1)

ctorName :: Expr -> String
ctorName e = case e of
  ELit _ -> "Lit"
  EVar _ -> "Var"
  EGlobal _ -> "Global"
  EList _ -> "List"
  EDict _ -> "Dict"
  ERecord _ -> "Record"
  ERange _ _ _ -> "Range"
  EInterp _ -> "Interp"
  ELambda _ _ -> "Lambda"
  ELambdaEff _ _ _ -> "LambdaEff"
  ECall _ _ -> "Call"
  EInfix _ _ _ -> "Infix"
  EMethod _ _ _ -> "Method"
  EIndex _ _ -> "Index"
  EStoreIndex _ _ _ -> "StoreIndex"
  EIf _ _ _ -> "If"
  ECase _ _ -> "Case"
  ELet _ _ -> "Let"
  ELetRec _ _ -> "LetRec"
  ESeq _ -> "Seq"
  EBindStmt _ -> "BindStmt"
  EAssign _ _ -> "Assign"
  EGlobalAssign _ _ -> "GlobalAssign"
  EOpAssign _ _ _ -> "OpAssign"
  EComp _ _ -> "Comp"
  EWhile _ _ -> "While"
  EFor _ _ _ -> "For"
  EReturn _ -> "Return"
  ENeg _ -> "Neg"
  ENot _ -> "Not"
  EAnd _ _ -> "And"
  EOr _ _ -> "Or"
  EEmpty -> "Empty"
  EVarDecl _ _ _ -> "VarDecl"
  EVarMut _ _ _ -> "VarMut"
  ESet _ _ -> "Set"
  ERef _ -> "Ref"
  EDeref _ -> "Deref"
  ERaw _ _ -> "Raw"
  ERawBlock _ -> "RawBlock"
  ETypeAs _ _ -> "TypeAs"
  ETry _ _ _ -> "Try"
  EThrow _ -> "Throw"
  EWith _ _ -> "With"
  EStructuralAccess _ _ -> "StructuralAccess"
  EStructuralUpdate _ _ _ -> "StructuralUpdate"
  ELazy _ -> "Lazy"
  EForce _ -> "Force"

children :: Expr -> ([Expr], Int)
children e = case e of
  EList es -> (es, 0)
  EDict es -> (concatMap (\ (k, v) -> [k, v]) es, 0)
  ERecord fs -> (map snd fs, 0)
  ERange a b _ -> ([a, b], 0)
  EInterp ps -> ([x | Right x <- ps], 0)
  ELambda _ body -> ([body], 1)
  ELambdaEff _ _ body -> ([body], 1)
  ECall f args -> (f : args, 0)
  EInfix _ a b -> ([a, b], 0)
  EMethod r _ args -> (r : args, 0)
  EIndex a b -> ([a, b], 0)
  EStoreIndex a b c -> ([a, b, c], 0)
  EIf c a b -> ([c, a, b], 0)
  ECase s alts -> (s : concatMap (\ (_, mg, b) -> b : maybe [] (: []) mg) alts, 0)
  ELet binds body -> (concatMap (\ b -> concatMap (\c -> [clBody c]) (bClauses b)) binds ++ [body], 0)
  ELetRec binds body -> (concatMap (\ b -> concatMap (\c -> [clBody c]) (bClauses b)) binds ++ [body], 0)
  ESeq es -> (es, 0)
  EBindStmt b -> (concatMap (\c -> [clBody c]) (bClauses b), 0)
  EAssign _ v -> ([v], 0)
  EGlobalAssign _ v -> ([v], 0)
  EOpAssign _ _ v -> ([v], 0)
  EComp body gens -> (body : concatMap genChildren gens, 0)
  EWhile c b -> ([c, b], 0)
  EFor _ src body -> ([src, body], 0)
  EReturn v -> ([v], 0)
  ENeg v -> ([v], 0)
  ENot v -> ([v], 0)
  EAnd a b -> ([a, b], 0)
  EOr a b -> ([a, b], 0)
  EVarDecl _ _ v -> ([v], 0)
  EVarMut _ _ v -> ([v], 0)
  ESet _ v -> ([v], 0)
  ERef v -> ([v], 0)
  EDeref v -> ([v], 0)
  ERaw _ es -> (es, 0)
  ERawBlock es -> (es, 0)
  ETypeAs v _ -> ([v], 0)
  ETry v _ h -> ([v, h], 0)
  EThrow v -> ([v], 0)
  EWith v _ -> ([v], 0)
  EStructuralAccess v _ -> ([v], 0)
  EStructuralUpdate v _ x -> ([v, x], 0)
  ELazy v -> ([v], 0)
  EForce v -> ([v], 0)
  _ -> ([], 0)
  where
    genChildren (GenBind _ src) = [src]
    genChildren (GenGuard g) = [g]

renderStats :: ProgStats -> String
renderStats s = unlines
  ([ "Raskell program statistics"
   , "--------------------------"
   , "top-level items : " ++ show (stTopLevel s)
   , "functions       : " ++ show (stFunctions s)
   , "classes         : " ++ show (stClasses s)
   , "statements      : " ++ show (stStatements s)
   , "expressions     : " ++ show (stExprs s)
   , "lambdas         : " ++ show (stLambdas s)
   , "max AST depth   : " ++ show (stMaxDepth s)
   , "node histogram  :"
   ] ++ concatMap (\ (k, v) -> ["  " ++ k ++ padding k ++ show v]) (Map.toDescList (stCtorCounts s)))
  where
    padding k = replicate (max 1 (16 - length k)) ' '
