module Optimize.Lambda
  ( lambdaPass
  , lambdaInlinePass
  , LambdaInfo (..)
  , buildLambdaInfo
  , BodyClass (..)
  , classifyBody
  , isRecursiveCallee
  , captureFree
  , shiftInstr
  , shiftInstrs
  , inlinedBody
  , bodyStackOk
  , inlineValueInstr
  , freshLocalBase
  , calleeIndexAt
  ) where

import VM.VM
import Optimize.StackCheck (effPop, effPush)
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
reachesSelf graph start target = go (fromMaybe [] (Map.lookup start graph)) Set.empty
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

freshLocalBase :: Code -> Int
freshLocalBase code = codeNLocals code

captureFree :: Code -> Bool
captureFree code = all ok (elemsSafe (codeInstrs code))
  where
    ok instr = case instr of
      ILoadCapture _ -> False
      ILoadCaptureRef _ -> False
      IStoreCapture _ -> False
      IPushClosure _ _ -> False
      _ -> True

shiftInstr :: Int -> Instr -> Instr
shiftInstr b instr = case instr of
  ILoadLocal k -> ILoadLocal (k + b)
  ILoadLocalRef k -> ILoadLocalRef (k + b)
  IStoreLocal k -> IStoreLocal (k + b)
  IBoxLocal k -> IBoxLocal (k + b)
  IMakeCellLocal k -> IMakeCellLocal (k + b)
  IPrependLocal k -> IPrependLocal (k + b)
  IListLenEq k -> IListLenEq (k + b)
  IListLenAtLeast k -> IListLenAtLeast (k + b)
  ISliceFrom k -> ISliceFrom (k + b)
  _ -> instr

shiftInstrs :: Int -> [Instr] -> [Instr]
shiftInstrs b = map (shiftInstr b)

inlinedBody :: Code -> Int -> Int -> Maybe [Instr]
inlinedBody code _narg baseLocal
  | not (captureFree code) = Nothing
  | otherwise = case classifyBody code of
      BodyTrivial v -> Just (shiftInstrs baseLocal [v])
      BodyStraight eff -> Just (shiftInstrs baseLocal eff)
      _ -> Nothing

bodyStackOk :: [Instr] -> Bool
bodyStackOk eff = go (0 :: Int) eff
  where
    go d [] = d == 1
    go d (i : is) =
      let d' = d - effPop i + effPush i
      in d' >= 0 && go d' is

inlineValueInstr :: Instr -> Bool
inlineValueInstr instr = case instr of
  IPushInt _ -> True
  IPushFloat _ -> True
  IPushStr _ -> True
  IPushSym _ -> True
  IPushBool _ -> True
  IPushNil -> True
  ILoadLocal _ -> True
  ILoadGlobal _ -> True
  ILoadCapture _ -> True
  ILoadCaptureRef _ -> True
  IPushFunc _ -> True
  IPushBuiltin _ -> True
  _ -> False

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

lambdaInlinePass :: Map.Map Int Code -> Int -> [Instr] -> ([Instr], Int)
lambdaInlinePass codes base instrs = go instrs base
  where
    info = buildLambdaInfo codes maxInlineBody
    maxInlineBody = 24
    maxTotalSlots = 4096
    go [] acc = ([], acc)
    go xs@(first : rest) acc =
      case inlineAt xs acc of
        Just (repl, usedSlot, remaining) ->
          let (out, maxSlot) = go remaining usedSlot
          in (repl ++ out, max maxSlot acc)
        Nothing ->
          let (out, maxSlot) = go rest acc
          in (first : out, max maxSlot acc)
    inlineAt xs acc = case xs of
      (IPushFunc idx : ICall 0 : r)
        | eligible acc 0 idx -> bodyAt idx acc r
      (IPushClosure idx 0 : ICall 0 : r)
        | eligible acc 0 idx -> bodyAt idx acc r
      (IPushFunc idx : arg : ICall 1 : r)
        | inlineValueInstr arg, eligible acc 1 idx -> bodyAt1 idx arg acc r
      _ -> Nothing
    eligible acc narg idx =
      Map.member idx codes
        && not (isRecursiveCallee info idx)
        && sizeOk acc narg idx
    sizeOk acc narg idx = case Map.lookup idx codes of
      Nothing -> False
      Just code ->
        let effLen = case classifyBody code of
              BodyTrivial _ -> 1
              BodyStraight b -> length b
              _ -> maxInlineBody + 1
        in effLen <= maxInlineBody && narg <= 1 && acc + codeNLocals code <= maxTotalSlots
    bodyAt idx acc r = case Map.lookup idx codes of
      Nothing -> Nothing
      Just code
        | Just eff <- inlinedBody code 0 acc, bodyStackOk eff ->
            Just (eff, acc + codeNLocals code, r)
      _ -> Nothing
    bodyAt1 idx arg acc r = case Map.lookup idx codes of
      Nothing -> Nothing
      Just code
        | Just eff <- inlinedBody code 1 acc, bodyStackOk eff ->
            Just (arg : IStoreLocal acc : eff, acc + codeNLocals code, r)
      _ -> Nothing
