module Optimize.Algebraic (algebraicPass) where

import VM.VM
import Data.Int (Int64)

type Rule = [Instr] -> Maybe [Instr]

maxRounds :: Int
maxRounds = 6

firstJust :: [Maybe a] -> Maybe a
firstJust [] = Nothing
firstJust (Just value : _) = Just value
firstJust (Nothing : more) = firstJust more

applyRules :: [Rule] -> Rule
applyRules rules xs = firstJust (map ($ xs) rules)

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
stackEffect (IJumpIfFalse _) = 0
stackEffect (IJumpIfTrue _) = 0
stackEffect (ILabel _) = 0
stackEffect IAdd = -1
stackEffect ISub = -1
stackEffect IMul = -1
stackEffect IDiv = -1
stackEffect IMod = -1
stackEffect IPow = -1
stackEffect IConcat = -1
stackEffect ICons = -1
stackEffect INeg = 0
stackEffect INot = 0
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

floatZeroRightFoldable :: Double -> Double -> Bool
floatZeroRightFoldable a b = b == 0 && a /= 0

addIntZeroRight :: Rule
addIntZeroRight xs =
  case xs of
    (IPushInt a : IPushInt 0 : IAdd : rest) ->
      Just (IPushInt a : rest)
    _ ->
      Nothing

addIntZeroLeft :: Rule
addIntZeroLeft xs =
  case xs of
    (IPushInt 0 : IPushInt b : IAdd : rest) ->
      Just (IPushInt b : rest)
    _ ->
      Nothing

-- constant-operand rules only: locals carry unknown runtime types
addFloatZeroRight :: Rule
addFloatZeroRight xs =
  case xs of
    (IPushFloat a : IPushFloat b : IAdd : rest)
      | floatZeroRightFoldable a b ->
          Just (IPushFloat a : rest)
    _ ->
      Nothing

subIntZeroRight :: Rule
subIntZeroRight xs =
  case xs of
    (IPushInt a : IPushInt 0 : ISub : rest) ->
      Just (IPushInt a : rest)
    _ ->
      Nothing

mulIntOneRight :: Rule
mulIntOneRight xs =
  case xs of
    (IPushInt a : IPushInt 1 : IMul : rest) ->
      Just (IPushInt a : rest)
    _ ->
      Nothing

mulIntOneLeft :: Rule
mulIntOneLeft xs =
  case xs of
    (IPushInt 1 : IPushInt b : IMul : rest) ->
      Just (IPushInt b : rest)
    _ ->
      Nothing

mulIntZeroLeft :: Rule
mulIntZeroLeft xs =
  case xs of
    (IPushInt 0 : IPushInt _ : IMul : rest) ->
      Just (IPushInt 0 : rest)
    _ ->
      Nothing

mulIntZeroRight :: Rule
mulIntZeroRight xs =
  case xs of
    (IPushInt _ : IPushInt 0 : IMul : rest) ->
      Just (IPushInt 0 : rest)
    _ ->
      Nothing

divIntOneRight :: Rule
divIntOneRight xs =
  case xs of
    (IPushInt a : IPushInt 1 : IDiv : rest) ->
      Just (IPushInt a : rest)
    _ ->
      Nothing

modIntOneRight :: Rule
modIntOneRight xs =
  case xs of
    (IPushInt a : IPushInt 1 : IMod : rest) ->
      Just (IPushInt 0 : rest)
    _ ->
      Nothing

powIntOneRight :: Rule
powIntOneRight xs =
  case xs of
    (IPushInt a : IPushInt 1 : IPow : rest) ->
      Just (IPushInt a : rest)
    _ ->
      Nothing

powIntZeroRight :: Rule
powIntZeroRight xs =
  case xs of
    (IPushInt _ : IPushInt 0 : IPow : rest) ->
      Just (IPushInt 1 : rest)
    _ ->
      Nothing

powIntOneLeft :: Rule
powIntOneLeft xs =
  case xs of
    (IPushInt 1 : IPushInt b : IPow : rest)
      | b >= 0 ->
          Just (IPushInt 1 : rest)
    _ ->
      Nothing

negDoubleNeg :: Rule
negDoubleNeg xs =
  case xs of
    (INeg : INeg : rest) ->
      Just rest
    _ ->
      Nothing

notDoubleNot :: Rule
notDoubleNot xs =
  case xs of
    (INot : INot : rest) ->
      Just rest
    _ ->
      Nothing

concatStrEmptyRight :: Rule
concatStrEmptyRight xs =
  case xs of
    (IPushStr a : IPushStr "" : IConcat : rest) ->
      Just (IPushStr a : rest)
    _ ->
      Nothing

concatEmptyStrLeft :: Rule
concatEmptyStrLeft xs =
  case xs of
    (IPushStr "" : IPushStr b : IConcat : rest) ->
      Just (IPushStr b : rest)
    _ ->
      Nothing

addIntRules :: [Rule]
addIntRules =
  [ addIntZeroRight
  , addIntZeroLeft
  ]

addFloatRules :: [Rule]
addFloatRules =
  [ addFloatZeroRight
  ]

subIntRules :: [Rule]
subIntRules =
  [ subIntZeroRight
  ]

mulIntRules :: [Rule]
mulIntRules =
  [ mulIntOneRight
  , mulIntOneLeft
  , mulIntZeroLeft
  , mulIntZeroRight
  ]

divRules :: [Rule]
divRules =
  [ divIntOneRight
  ]

modRules :: [Rule]
modRules =
  [ modIntOneRight
  ]

powIntRules :: [Rule]
powIntRules =
  [ powIntOneRight
  , powIntZeroRight
  , powIntOneLeft
  ]

negRules :: [Rule]
negRules =
  [ negDoubleNeg
  , notDoubleNot
  ]

concatRules :: [Rule]
concatRules =
  [ concatStrEmptyRight
  , concatEmptyStrLeft
  ]

addIdentities :: Rule
addIdentities =
  applyRules (addIntRules ++ addFloatRules)

subIdentities :: Rule
subIdentities =
  applyRules subIntRules

mulIdentities :: Rule
mulIdentities =
  applyRules mulIntRules

divIdentities :: Rule
divIdentities =
  applyRules divRules

modIdentities :: Rule
modIdentities =
  applyRules modRules

powIdentities :: Rule
powIdentities =
  applyRules powIntRules

negIdentities :: Rule
negIdentities =
  applyRules negRules

concatIdentities :: Rule
concatIdentities =
  applyRules concatRules

foldStep :: Rule
foldStep =
  applyRules
    [ addIdentities
    , subIdentities
    , mulIdentities
    , divIdentities
    , modIdentities
    , powIdentities
    , negIdentities
    , concatIdentities
    ]

sweepTracked :: [Instr] -> ([Instr], Bool)
sweepTracked [] = ([], False)
sweepTracked xs@(x : rest) =
  case foldStep xs of
    Just rewritten
      | stackPreserved xs rewritten ->
          let (ys, _) = sweepTracked rewritten
          in (ys, True)
    _ ->
      let (ys, changed) = sweepTracked rest
      in (x : ys, changed)

iterateRounds :: Int -> [Instr] -> [Instr]
iterateRounds 0 xs = xs
iterateRounds rounds xs =
  let (swept, changed) = sweepTracked xs
  in if changed
       then iterateRounds (rounds - 1) swept
       else swept

algebraicPass :: [Instr] -> [Instr]
algebraicPass = iterateRounds maxRounds