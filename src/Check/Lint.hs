module Check.Lint where

import AST.AST
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.List (intercalate, nub)

data Severity = Warn | Info deriving (Eq, Show)

data Lint = Lint
  { lintSeverity :: Severity
  , lintMessage :: String
  } deriving (Show)

lintProg :: Prog -> [Lint]
lintProg prog = concatMap lintTop prog

lintTop :: Top -> [Lint]
lintTop (TStmt e) = lintExpr Set.empty e
lintTop (TBind b) = lintBind b
lintTop _ = []

lintBind :: Bind -> [Lint]
lintBind b =
  let paramNames = case bClauses b of
        (Clause pats _ _ : _) -> concatMap patternVars pats
        _ -> []
      clausePats = [pats | Clause pats _ _ <- bClauses b]
      nonExhaustive =
        if not (null clausePats) && not (any (all irrefutable) clausePats)
          then [Lint Warn ("non-exhaustive clauses for `" ++ bName b ++ "` (no catch-all pattern)")]
          else []
      bodyLints = concatMap lintClause (bClauses b)
      shadowLints =
        [ Lint Warn ("duplicate parameter `" ++ n ++ "' in definition of " ++ bName b)
        | n <- duplicates paramNames
        ]
      unusedParams =
        [ Lint Info ("unused parameter `" ++ n ++ "' in " ++ bName b)
        | n <- nub paramNames
        , n `notElem` concatMap clUse (bClauses b)
        ]
  in nonExhaustive ++ shadowLints ++ unusedParams ++ bodyLints
  where
    clUse (Clause _ mg body) = maybe [] usedVars mg ++ usedVars body

lintClause :: Clause -> [Lint]
lintClause (Clause pats mg body) =
  let bound = Set.fromList (concatMap patternVars pats)
      guardLints = maybe [] (lintExpr bound) mg
      dupLints = [ Lint Warn ("duplicate pattern variable `" ++ n ++ "'")
                 | n <- duplicates (concatMap patternVars pats) ]
      emptyCase = case body of
        ECase _ [] -> [Lint Warn "case expression with no alternatives"]
        _ -> []
  in dupLints ++ emptyCase ++ guardLints ++ lintExpr bound body

lintExpr :: Set String -> Expr -> [Lint]
lintExpr bound e =
  case e of
    EAssign n rhs ->
      let selfAssign = case rhs of
            EVar m -> m == n
            _ -> False
      in (if selfAssign then [Lint Info ("self-assignment `" ++ n ++ " = " ++ n ++ "'")] else [])
         ++ lintExpr bound rhs
    EIf (ELit (LBool True)) _ _ -> Lint Info "`if true` branch: else branch is dead" : childrenLints
    EIf (ELit (LBool False)) _ _ -> Lint Info "`if false` branch: then branch is dead" : childrenLints
    EList [] -> childrenLints
    EDict entries ->
      let dupKeys = duplicates [k | (ELit k, _) <- entries]
          keyLints = [ Lint Warn ("duplicate dict key " ++ show k) | k <- dupKeys ]
      in keyLints ++ childrenLints
    EInfix "==" a b | sameExpr a b -> Lint Info "comparison of identical expressions" : childrenLints
    ELambda pats body ->
      let unused = [ n | n <- nub (concatMap patternVars pats), n `notElem` usedVars body ]
          bound' = Set.union bound (Set.fromList (concatMap patternVars pats))
      in [ Lint Info ("unused lambda parameter `" ++ n ++ "'") | n <- unused ]
         ++ lintExpr bound' body
    ESeq stmts -> seqLints bound stmts
    ELet binds body ->
      let names = Set.fromList (map bName binds)
          unused = [ n | n <- Set.toList names, n `notElem` usedVars body, not (any (\ b -> n `elem` usedInBind b) binds) ]
          bindLints = concatMap (lintBindWith bound) binds
      in [ Lint Info ("unused let binding `" ++ n ++ "'") | n <- unused ]
         ++ bindLints ++ lintExpr (Set.union names bound) body
    ECase _ [] -> [Lint Warn "case expression with no alternatives"]
    ECase _ alts
      | not (caseExhaustive alts) ->
          Lint Warn "non-exhaustive case expression (no catch-all, not all booleans/lists covered)" : childrenLints
    _ -> childrenLints
  where
    childrenLints = concatMap (lintExpr bound) (exprChildrenPure e)

exprChildrenPure :: Expr -> [Expr]
exprChildrenPure e = case e of
  EList es -> es
  EDict es -> concatMap (\ (k, v) -> [k, v]) es
  ERecord fs -> map snd fs
  ERange a b _ -> [a, b]
  EInterp ps -> [x | Right x <- ps]
  ELambda _ body -> [body]
  ELambdaEff _ _ body -> [body]
  ECall f args -> f : args
  EInfix _ a b -> [a, b]
  EMethod r _ args -> r : args
  EIndex a b -> [a, b]
  EStoreIndex a b c -> [a, b, c]
  EIf c a b -> [c, a, b]
  ECase s alts -> s : concatMap (\ (_, mg, b) -> b : maybe [] (: []) mg) alts
  ELet binds body -> concatMap (\ b -> concatMap (\c -> [clBody c]) (bClauses b)) binds ++ [body]
  ELetRec binds body -> concatMap (\ b -> concatMap (\c -> [clBody c]) (bClauses b)) binds ++ [body]
  ESeq es -> es
  EBindStmt b -> concatMap (\c -> [clBody c]) (bClauses b)
  EAssign _ v -> [v]
  EGlobalAssign _ v -> [v]
  EOpAssign _ _ v -> [v]
  EComp body gens -> body : concatMap genChildren gens
  EWhile c b -> [c, b]
  EFor _ src body -> [src, body]
  EReturn v -> [v]
  ENeg v -> [v]
  ENot v -> [v]
  EAnd a b -> [a, b]
  EOr a b -> [a, b]
  EVarDecl _ _ v -> [v]
  EVarMut _ _ v -> [v]
  ESet _ v -> [v]
  ERef v -> [v]
  EDeref v -> [v]
  ERaw _ es -> es
  ERawBlock es -> es
  ETypeAs v _ -> [v]
  ETry v _ h -> [v, h]
  EThrow v -> [v]
  EWith v _ -> [v]
  EStructuralAccess v _ -> [v]
  EStructuralUpdate v _ x -> [v, x]
  ELazy v -> [v]
  EForce v -> [v]
  _ -> []
  where
    genChildren (GenBind _ src) = [src]
    genChildren (GenGuard g) = [g]

seqLints :: Set String -> [Expr] -> [Lint]
seqLints _ [] = []
seqLints bound (s : rest) =
  let here = lintExpr bound s
      restLints = seqLints bound rest
      deadAfterRet = case s of
        EReturn _ | not (null rest) -> [Lint Warn "unreachable statements after return"]
        _ -> []
  in here ++ deadAfterRet ++ restLints

lintBindWith :: Set String -> Bind -> [Lint]
lintBindWith bound b =
  let names = Set.fromList (map bName [b])
  in [ Lint Warn ("binding `" ++ bName b ++ "' shadows outer binding")
     | not (Set.null (Set.intersection bound names)) ]
     ++ lintBind b

usedVars :: Expr -> [String]
usedVars e = nub (go e)
  where
    go expr = case expr of
      EVar n -> [n]
      ELambda pats body ->
        let bound = Set.fromList (concatMap patternVars pats)
        in filter (`Set.notMember` bound) (go body)
      ELet binds body ->
        let bound = Set.fromList (map bName binds)
        in filter (`Set.notMember` bound) (go body ++ concatMap (\ b -> concatMap (\ c -> go (clBody c) ++ maybe [] go (clGuard c)) (bClauses b)) binds)
      _ -> concatMap go (exprChildrenPure expr)

usedInBind :: Bind -> [String]
usedInBind b = concatMap (\ c -> usedVars (clBody c) ++ maybe [] usedVars (clGuard c)) (bClauses b)

irrefutable :: Pattern -> Bool
irrefutable PWild = True
irrefutable (PVar _) = True
irrefutable _ = False

caseExhaustive :: [(Pattern, Maybe Expr, Expr)] -> Bool
caseExhaustive alts =
  any (\(p, g, _) -> isNothing g && irrefutable p) alts
  || boolComplete || listComplete
  where
    pats = [p | (p, Nothing, _) <- alts]
    isNothing Nothing = True
    isNothing _ = False
    boolComplete = PLit (LBool True) `elem` pats && PLit (LBool False) `elem` pats
    listComplete = PListPat [] `elem` pats && any consLike pats
    consLike (PConsPat _ _) = True
    consLike (PListPat (_ : _)) = True
    consLike _ = False

duplicates :: Eq a => [a] -> [a]
duplicates xs = [x | x <- nub xs, length (filter (== x) xs) > 1]

sameExpr :: Expr -> Expr -> Bool
sameExpr a b = show a == show b

renderLints :: [Lint] -> String
renderLints [] = "no warnings"
renderLints ls = unlines [ tag (lintSeverity l) ++ ": " ++ lintMessage l | l <- ls ]
  where
    tag Warn = "warning"
    tag Info = "info"
