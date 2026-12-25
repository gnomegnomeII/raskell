module Optimize.Lambda
  ( lambdaPass
  , lambdaInlinePass
  , LambdaInfo (..)
  , buildLambdaInfo
  , BodyClass (..)
  , classifyBody
  , isRecursiveCallee
  , inlineableCallSite
  , inlinedBody
  , freshLocalBase
  , calleeIndexAt
  ) where

import VM.VM
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Array as Array
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import Data.Int (Int64)

data LambdaInfo = LambdaInfo
  { liCodes :: Map.Map Int Code
  , liCallGraph :: Map.Map Int [Int]
  , liRecursive :: Set.Set Int
  , liClassOf :: Map.Map Int BodyClass
  , liMaxBody :: Int
  } deriving (Show)

data BodyClass
  = BodyNone
  | BodyTrivial Instr
  | BodyStraight [Instr]
  | BodyComplex
  deriving (Show, Eq)

buildLambdaInfo :: Map.Map Int Code -> Int -> LambdaInfo
buildLambdaInfo codes maxBody = LambdaInfo
  { liCodes = codes
  , liCallGraph = graph
  , liRecursive = recursive
  , liClassOf = classes
  , liMaxBody = maxBody
  }
  where
    ids = Map.keys codes
    graph = Map.fromList [(i, calleesOf (codes Map.! i)) | i <- ids]
    classes = Map.fromList [(i, classifyBody (codes Map.! i)) | i <- ids]
    recursive = foldl' (\a i -> if reachesSelf graph i i then Set.insert i a else a) Set.empty ids

calleesOf :: Code -> [Int]
calleesOf code = nubOrd [ idx | idx <- raw, idx >= 0 ]
  where
    instrs = elemsSafe (codeInstrs code)
    raw = mapMaybeCallee instrs
    nubOrd = foldl' (\a x -> if x `elem` a then a else a ++ [x]) []

mapMaybeCallee :: [Instr] -> [Int]
mapMaybeCallee instrs = [ idx | instr <- instrs, Just idx <- [calleeIndexAt instr] ]

calleeIndexAt :: Instr -> Maybe Int
calleeIndexAt instr = case instr of
  IPushFunc idx -> Just idx
  IPushClosure idx _ -> Just idx
  _ -> Nothing

reachesSelf :: Map.Map Int [Int] -> Int -> Int -> Bool
reachesSelf graph start target = go [start] Set.empty
  where
    go [] _ = False
    go (n : rest) visited
      | n == target = True
      | Set.member n visited = False
      | otherwise = go (rest ++ fromMaybe [] (Map.lookup n graph)) (Set.insert n visited)

elemsSafe :: Array.Array Int Instr -> [Instr]
elemsSafe arr =
  let (lo, hi) = Array.bounds arr
  in [ arr Array.! i | i <- [lo .. hi] ]

classifyBody :: Code -> BodyClass
classifyBody code =
  let allInstrs = elemsSafe (codeInstrs code)
  in case allInstrs of
       [] -> BodyNone
       _ | last allInstrs /= IReturn -> BodyComplex
         | otherwise ->
             let eff = init allInstrs
             in case eff of
                  [v] | isTrivialValue v -> BodyTrivial v
                  _ | isStraightLine eff -> BodyStraight eff
                    | otherwise -> BodyComplex

isTrivialValue :: Instr -> Bool
isTrivialValue instr = case instr of
  IPushInt _ -> True
  IPushFloat _ -> True
  IPushStr _ -> True
  IPushSym _ -> True
  IPushBool _ -> True
  IPushNil -> True
  _ -> False

isStraightLine :: [Instr] -> Bool
isStraightLine instrs = all ok instrs
  where
    ok instr = case instr of
      IJump _ -> False
      IJumpIfFalse _ -> False
      IJumpIfTrue _ -> False
      ILabel _ -> False
      ICall _ -> False
      ITailCall _ -> False
      IMethod _ _ -> False
      IStoreLocal _ -> False
      IStoreGlobal _ -> False
      IStoreCapture _ -> False
      IStoreIndex -> False
      IBoxLocal _ -> False
      IMakeCellLocal _ -> False
      IPrependLocal _ -> False
      IWrite _ -> False
      IWrite0 _ -> False
      IFail _ -> False
      IReturn -> False
      _ -> True

isRecursiveCallee :: LambdaInfo -> Int -> Bool
isRecursiveCallee info idx = Set.member idx (liRecursive info)

inlineableCallSite :: LambdaInfo -> Int -> Int -> Bool
inlineableCallSite info narg idx =
  Map.member idx (liCodes info)
  && not (isRecursiveCallee info idx)
  && sizeOk
  && classOk
  where
    sizeOk = case Map.lookup idx (liClassOf info) of
               Just (BodyStraight body) -> length body <= liMaxBody info
               Just (BodyTrivial _) -> True
               _ -> False
    classOk = case Map.lookup idx (liClassOf info) of
                Just (BodyStraight body) -> paramsOnly body narg
                Just (BodyTrivial _) -> narg == 0
                _ -> False

paramsOnly :: [Instr] -> Int -> Bool
paramsOnly body narg = all usesOnlyParams body
  where
    usesOnlyParams instr = case instr of
      ILoadLocal k -> k < narg
      ILoadLocalRef k -> k < narg
      _ -> True

freshLocalBase :: Code -> Int
freshLocalBase code = codeNLocals code

inlinedBody :: Code -> Int -> Int -> Maybe [Instr]
inlinedBody code narg baseLocal
  | narg == 0 = case classOf of
      BodyTrivial v -> Just [v]
      BodyStraight body -> Just body
      _ -> Nothing
  | narg == 1 = case classOf of
      BodyStraight body | paramsOnly body 1 -> Just [ remap i | i <- body ]
      _ -> Nothing
  | otherwise = Nothing
  where
    classOf = classifyBody code
    remap instr = case instr of
      ILoadLocal 0 -> ILoadLocal baseLocal
      ILoadLocalRef 0 -> ILoadLocalRef baseLocal
      _ -> instr

lambdaPass :: [Instr] -> [Instr]
lambdaPass = fixedPoint
  where
    fixedPoint instrs =
      let (instrs', removed) = eliminateDeadPushes instrs
      in if removed then fixedPoint instrs' else instrs'

eliminateDeadPushes :: [Instr] -> ([Instr], Bool)
eliminateDeadPushes = go
  where
    go [] = ([], False)
    go (IPushClosure _ 0 : IPop : r) = let (rs, _) = go r in (rs, True)
    go (IPushFunc _ : IPop : r) = let (rs, _) = go r in (rs, True)
    go (IPushBuiltin _ : IPop : r) = let (rs, _) = go r in (rs, True)
    go (x : r) = let (rs, b) = go r in (x : rs, b)

lambdaInlinePass :: Map.Map Int Code -> Int -> [Instr] -> [Instr]
lambdaInlinePass codes baseLocal instrs = go instrs
  where
    info = buildLambdaInfo codes 24
    go [] = []
    go xs@(first : rest) =
      case inlineAt xs of
        Just (replacement, remaining) -> go (replacement ++ remaining)
        Nothing -> first : go rest
    inlineAt xs = case xs of
      (IPushFunc idx : ICall 0 : r)
        | inlineable 0 idx -> bodyReplacement idx >>= \repl -> Just (repl, r)
      (IPushClosure idx 0 : ICall 0 : r)
        | inlineable 0 idx -> bodyReplacement idx >>= \repl -> Just (repl, r)
      _ -> Nothing
    inlineable narg idx = inlineableCallSite info narg idx
    bodyReplacement idx = case Map.lookup idx codes of
      Nothing -> Nothing
      Just code -> case inlinedBody code 0 0 of
                     Just body -> Just body
                     Nothing -> Nothing
