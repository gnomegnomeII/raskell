module Optimize.Peephole (peepholePass) where

import VM.VM
import Data.Int (Int64)
import qualified Data.Map as Map
import Data.List (foldl')

type Rule = [Instr] -> Maybe [Instr]

maxRounds :: Int
maxRounds = 6

firstJust :: [Maybe a] -> Maybe a
firstJust [] = Nothing
firstJust (Just value : _) = Just value
firstJust (Nothing : more) = firstJust more

applyRules :: [Rule] -> Rule
applyRules rules xs = firstJust (map ($ xs) rules)

windowAt2 :: [Instr] -> Maybe (Instr, Instr, [Instr])
windowAt2 (first : second : rest) = Just (first, second, rest)
windowAt2 _ = Nothing

stackEffect :: Instr -> Int
stackEffect (IPushInt _) = 1
stackEffect (IPushFloat _) = 1
stackEffect (IPushStr _) = 1
stackEffect (IPushSym _) = 1
stackEffect (IPushBool _) = 1
stackEffect IPushNil = 1
stackEffect (ILoadLocal _) = 1
stackEffect (ILoadLocalRef _) = 1
stackEffect (ILoadCapture _) = 1
stackEffect (ILoadCaptureRef _) = 1
stackEffect (ILoadGlobal _) = 1
stackEffect (IStoreLocal _) = -1
stackEffect (IStoreCapture _) = -1
stackEffect (IStoreGlobal _) = -1
stackEffect (IPushFunc _) = 1
stackEffect (IPushBuiltin _) = 1
stackEffect (IPushClosure _ _) = 1
stackEffect (ICall n) = 1 - n
stackEffect (ITailCall n) = 1 - n
stackEffect IReturn = 0
stackEffect IPop = -1
stackEffect IDup = 1
stackEffect ISwap = 0
stackEffect (IJump _) = 0
stackEffect (IJumpIfFalse _) = -1
stackEffect (IJumpIfTrue _) = -1
stackEffect (ILabel _) = 0
stackEffect IAdd = -1
stackEffect ISub = -1
stackEffect IMul = -1
stackEffect IDiv = -1
stackEffect IMod = -1
stackEffect IPow = -1
stackEffect IConcat = -1
stackEffect ICons = -1
stackEffect INot = 0
stackEffect INeg = 0
stackEffect IEq = -1
stackEffect INe = -1
stackEffect ILt = -1
stackEffect IGt = -1
stackEffect ILe = -1
stackEffect IGe = -1
stackEffect (IMakeList n) = 1 - n
stackEffect (IMakeDict n) = 1 - n
stackEffect IIndex = -1
stackEffect IStoreIndex = -2
stackEffect IHead = -1
stackEffect ITail = -1
stackEffect ILength = -1
stackEffect IReverseList = -1
stackEffect IToS = -1
stackEffect (IWrite n) = -n
stackEffect (IWrite0 n) = -n
stackEffect (IMethod _ n) = 1 - n
stackEffect (IRange _) = 0
stackEffect (IBoxLocal _) = 0
stackEffect (IMakeCellLocal _) = 0
stackEffect (IPrependLocal _) = 0
stackEffect (IListLenEq _) = 0
stackEffect (IListLenAtLeast _) = 0
stackEffect (ISliceFrom _) = 0
stackEffect IIsNonEmpty = 0
stackEffect (IFail _) = 0
stackEffect IDeref = 0

deltaOf :: [Instr] -> Int
deltaOf = sum . map stackEffect

stackPreserved :: [Instr] -> [Instr] -> Bool
stackPreserved before after = deltaOf before == deltaOf after

sameTarget :: Int -> Int -> Bool
sameTarget a b = a == b

isJumpInstruction :: Instr -> Bool
isJumpInstruction (IJump _) = True
isJumpInstruction (IJumpIfFalse _) = True
isJumpInstruction (IJumpIfTrue _) = True
isJumpInstruction _ = False

isLabelInstruction :: Instr -> Bool
isLabelInstruction (ILabel _) = True
isLabelInstruction _ = False

isJumpIfFalseInstruction :: Instr -> Bool
isJumpIfFalseInstruction (IJumpIfFalse _) = True
isJumpIfFalseInstruction _ = False

isJumpIfTrueInstruction :: Instr -> Bool
isJumpIfTrueInstruction (IJumpIfTrue _) = True
isJumpIfTrueInstruction _ = False

invertCondJump :: Instr -> Instr
invertCondJump (IJumpIfFalse l) = IJumpIfTrue l
invertCondJump (IJumpIfTrue l) = IJumpIfFalse l
invertCondJump other = other

jumpDestination :: Instr -> Maybe Int
jumpDestination (IJump l) = Just l
jumpDestination _ = Nothing

jumpIfFalseDestination :: Instr -> Maybe Int
jumpIfFalseDestination (IJumpIfFalse l) = Just l
jumpIfFalseDestination _ = Nothing

jumpIfTrueDestination :: Instr -> Maybe Int
jumpIfTrueDestination (IJumpIfTrue l) = Just l
jumpIfTrueDestination _ = Nothing

labelDestination :: Instr -> Maybe Int
labelDestination (ILabel l) = Just l
labelDestination _ = Nothing

-- label dropped only when no other jump refs it, else resolveInstrs Map.! fails
dropToLabel :: Map.Map Int Int -> (Instr -> Maybe Int) -> Rule
dropToLabel counts targetOf xs =
  case xs of
    (jump : label : rest)
      | isJumpInstruction jump
      , isLabelInstruction label
      , Just dest <- targetOf jump
      , Just target <- labelDestination label
      , sameTarget dest target
      , Map.findWithDefault 0 target counts <= 1 ->
          Just rest
    _ ->
      Nothing

jumpToLabel :: Map.Map Int Int -> Rule
jumpToLabel counts = dropToLabel counts jumpDestination

jumpIfFalseToLabel :: Map.Map Int Int -> Rule
jumpIfFalseToLabel counts = dropToLabel counts jumpIfFalseDestination

jumpIfTrueToLabel :: Map.Map Int Int -> Rule
jumpIfTrueToLabel counts = dropToLabel counts jumpIfTrueDestination

countLabelRefs :: [Instr] -> Map.Map Int Int
countLabelRefs = foldl' bump Map.empty
  where
    bump m instr = case instr of
      IJump t -> Map.insertWith (+) t 1 m
      IJumpIfFalse t -> Map.insertWith (+) t 1 m
      IJumpIfTrue t -> Map.insertWith (+) t 1 m
      _ -> m

pushTrueJumpIfFalse :: Rule
pushTrueJumpIfFalse xs =
  case windowAt2 xs of
    Just (IPushBool True, IJumpIfFalse _, rest) ->
      Just rest
    _ ->
      Nothing

pushFalseJumpIfFalse :: Rule
pushFalseJumpIfFalse xs =
  case windowAt2 xs of
    Just (IPushBool False, IJumpIfFalse l, rest) ->
      Just (IJump l : rest)
    _ ->
      Nothing

pushFalseJumpIfTrue :: Rule
pushFalseJumpIfTrue xs =
  case windowAt2 xs of
    Just (IPushBool False, IJumpIfTrue _, rest) ->
      Just rest
    _ ->
      Nothing

pushTrueJumpIfTrue :: Rule
pushTrueJumpIfTrue xs =
  case windowAt2 xs of
    Just (IPushBool True, IJumpIfTrue l, rest) ->
      Just (IJump l : rest)
    _ ->
      Nothing

notJumpIfFalse :: Rule
notJumpIfFalse xs =
  case windowAt2 xs of
    Just (INot, jump, rest)
      | isJumpIfFalseInstruction jump ->
          Just (invertCondJump jump : rest)
    _ ->
      Nothing

notJumpIfTrue :: Rule
notJumpIfTrue xs =
  case windowAt2 xs of
    Just (INot, jump, rest)
      | isJumpIfTrueInstruction jump ->
          Just (invertCondJump jump : rest)
    _ ->
      Nothing

jumpLabelRules :: Map.Map Int Int -> Rule
jumpLabelRules counts =
  applyRules
    [ jumpToLabel counts
    , jumpIfFalseToLabel counts
    , jumpIfTrueToLabel counts
    ]

boolJumpRules :: Rule
boolJumpRules =
  applyRules
    [ pushTrueJumpIfFalse
    , pushFalseJumpIfFalse
    , pushFalseJumpIfTrue
    , pushTrueJumpIfTrue
    ]

notJumpRules :: Rule
notJumpRules =
  applyRules
    [ notJumpIfFalse
    , notJumpIfTrue
    ]

peepholeStep :: Map.Map Int Int -> Rule
peepholeStep counts = applyRules
  [ jumpLabelRules counts
  , boolJumpRules
  , notJumpRules
  ]

sweepTracked :: Map.Map Int Int -> [Instr] -> ([Instr], Bool)
sweepTracked _ [] = ([], False)
sweepTracked counts xs@(x : rest) =
  case peepholeStep counts xs of
    Just rewritten
      | stackPreserved xs rewritten ->
          let (ys, _) = sweepTracked counts rewritten
          in (ys, True)
    _ ->
      let (ys, changed) = sweepTracked counts rest
      in (x : ys, changed)

iterateRounds :: Int -> [Instr] -> [Instr]
iterateRounds 0 xs = xs
iterateRounds rounds xs =
  let counts = countLabelRefs xs
      (swept, changed) = sweepTracked counts xs
  in if changed
       then iterateRounds (rounds - 1) swept
       else swept

peepholePass :: [Instr] -> [Instr]
peepholePass = iterateRounds maxRounds