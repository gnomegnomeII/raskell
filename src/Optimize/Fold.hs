module Optimize.Fold (foldPass) where

import VM.VM
import Data.Int (Int64)
import Data.Bits (shiftL)
import Data.Ord (Ordering (LT, GT))

foldPass :: [Instr] -> [Instr]
foldPass prog = runRounds maxFoldRounds prog

runRounds :: Int -> [Instr] -> [Instr]
runRounds budget prog
  | budget <= 0 = prog
  | otherwise =
      let (next, changed) = foldRound prog
      in if changed
           then runRounds (budget - 1) next
           else prog

maxFoldRounds :: Int
maxFoldRounds = 8

foldRound :: [Instr] -> ([Instr], Bool)
foldRound instrs = go instrs
  where
    go :: [Instr] -> ([Instr], Bool)
    go [] = ([], False)
    go (instr : rest) =
      case foldAt instr rest of
        Just (folded, tailAfter) ->
          let (afterFolded, _) = go (folded ++ tailAfter)
          in (afterFolded, True)
        Nothing ->
          let (afterRest, changed) = go rest
          in (instr : afterRest, changed)

foldAt :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldAt instr rest =
  firstJust (applyFamily instr rest foldFamilies)

foldFamilies :: [Instr -> [Instr] -> Maybe ([Instr], [Instr])]
foldFamilies =
  [ foldIntArith
  , foldFloatArith
  , foldIntCompare
  , foldFloatCompare
  , foldStrCompare
  , foldBoolCompare
  , foldNilCompare
  , foldSymCompare
  , foldNeg
  , foldNot
  , foldToS
  , foldString
  , foldRange
  ]

applyFamily :: Instr -> [Instr] -> [Instr -> [Instr] -> Maybe ([Instr], [Instr])] -> [Maybe ([Instr], [Instr])]
applyFamily _ _ [] = []
applyFamily instr rest (family : families) =
  family instr rest : applyFamily instr rest families

firstJust :: [Maybe a] -> Maybe a
firstJust [] = Nothing
firstJust (candidate : candidates) =
  case candidate of
    Just result -> Just result
    Nothing -> firstJust candidates

withInt :: Int64 -> [Instr] -> ([Instr], [Instr])
withInt value rest = ([IPushInt value], rest)

withFloat :: Double -> [Instr] -> ([Instr], [Instr])
withFloat value rest = ([IPushFloat value], rest)

withStr :: String -> [Instr] -> ([Instr], [Instr])
withStr value rest = ([IPushStr value], rest)

withBool :: Bool -> [Instr] -> ([Instr], [Instr])
withBool value rest = ([IPushBool value], rest)

intArithFamilies :: [Instr -> [Instr] -> Maybe ([Instr], [Instr])]
intArithFamilies =
  [ foldIntAdd
  , foldIntSub
  , foldIntMul
  , foldIntQuo
  , foldIntRem
  , foldIntExp
  ]

foldIntArith :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldIntArith instr rest =
  firstJust (applyFamily instr rest intArithFamilies)

foldIntAdd :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldIntAdd instr rest =
  case (instr, rest) of
    (IPushInt a, IPushInt b : IAdd : rest2) ->
      case checkedAdd a b of
        Just value -> Just (withInt value rest2)
        Nothing -> Nothing
    _ -> Nothing

foldIntSub :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldIntSub instr rest =
  case (instr, rest) of
    (IPushInt a, IPushInt b : ISub : rest2) ->
      case checkedSub a b of
        Just value -> Just (withInt value rest2)
        Nothing -> Nothing
    _ -> Nothing

foldIntMul :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldIntMul instr rest =
  case (instr, rest) of
    (IPushInt a, IPushInt b : IMul : rest2) ->
      case checkedMul a b of
        Just value -> Just (withInt value rest2)
        Nothing -> Nothing
    _ -> Nothing

foldIntQuo :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldIntQuo instr rest =
  case (instr, rest) of
    (IPushInt a, IPushInt b : IDiv : rest2) ->
      case checkedDiv a b of
        Just value -> Just (withInt value rest2)
        Nothing -> Nothing
    _ -> Nothing

foldIntRem :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldIntRem instr rest =
  case (instr, rest) of
    (IPushInt a, IPushInt b : IMod : rest2) ->
      case checkedMod a b of
        Just value -> Just (withInt value rest2)
        Nothing -> Nothing
    _ -> Nothing

foldIntExp :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldIntExp instr rest =
  case (instr, rest) of
    (IPushInt a, IPushInt b : IPow : rest2) ->
      case checkedPow a b of
        Just value -> Just (withInt value rest2)
        Nothing -> Nothing
    _ -> Nothing

floatArithFamilies :: [Instr -> [Instr] -> Maybe ([Instr], [Instr])]
floatArithFamilies =
  [ foldFloatAdd
  , foldFloatSub
  , foldFloatMul
  , foldFloatQuo
  ]

foldFloatArith :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldFloatArith instr rest =
  firstJust (applyFamily instr rest floatArithFamilies)

foldFloatAdd :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldFloatAdd instr rest =
  case (instr, rest) of
    (IPushFloat a, IPushFloat b : IAdd : rest2) ->
      let sum = a + b
      in Just (withFloat sum rest2)
    _ -> Nothing

foldFloatSub :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldFloatSub instr rest =
  case (instr, rest) of
    (IPushFloat a, IPushFloat b : ISub : rest2) ->
      let difference = a - b
      in Just (withFloat difference rest2)
    _ -> Nothing

foldFloatMul :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldFloatMul instr rest =
  case (instr, rest) of
    (IPushFloat a, IPushFloat b : IMul : rest2) ->
      let product = a * b
      in Just (withFloat product rest2)
    _ -> Nothing

foldFloatQuo :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldFloatQuo instr rest =
  case (instr, rest) of
    (IPushFloat a, IPushFloat b : IDiv : rest2) ->
      let quotient = a / b
      in Just (withFloat quotient rest2)
    _ -> Nothing

intCompareFamilies :: [Instr -> [Instr] -> Maybe ([Instr], [Instr])]
intCompareFamilies =
  [ foldIntEq
  , foldIntNe
  , foldIntLt
  , foldIntGt
  , foldIntLe
  , foldIntGe
  ]

foldIntCompare :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldIntCompare instr rest =
  firstJust (applyFamily instr rest intCompareFamilies)

foldIntEq :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldIntEq instr rest =
  case (instr, rest) of
    (IPushInt a, IPushInt b : IEq : rest2) ->
      let equal = a == b
      in Just (withBool equal rest2)
    _ -> Nothing

foldIntNe :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldIntNe instr rest =
  case (instr, rest) of
    (IPushInt a, IPushInt b : INe : rest2) ->
      let unequal = a /= b
      in Just (withBool unequal rest2)
    _ -> Nothing

foldIntLt :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldIntLt instr rest =
  case (instr, rest) of
    (IPushInt a, IPushInt b : ILt : rest2) ->
      let below = a < b
      in Just (withBool below rest2)
    _ -> Nothing

foldIntGt :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldIntGt instr rest =
  case (instr, rest) of
    (IPushInt a, IPushInt b : IGt : rest2) ->
      let above = a > b
      in Just (withBool above rest2)
    _ -> Nothing

foldIntLe :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldIntLe instr rest =
  case (instr, rest) of
    (IPushInt a, IPushInt b : ILe : rest2) ->
      let notAbove = a <= b
      in Just (withBool notAbove rest2)
    _ -> Nothing

foldIntGe :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldIntGe instr rest =
  case (instr, rest) of
    (IPushInt a, IPushInt b : IGe : rest2) ->
      let notBelow = a >= b
      in Just (withBool notBelow rest2)
    _ -> Nothing

floatCompareFamilies :: [Instr -> [Instr] -> Maybe ([Instr], [Instr])]
floatCompareFamilies =
  [ foldFloatEq
  , foldFloatNe
  , foldFloatLt
  , foldFloatGt
  , foldFloatLe
  , foldFloatGe
  ]

foldFloatCompare :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldFloatCompare instr rest =
  firstJust (applyFamily instr rest floatCompareFamilies)

foldFloatEq :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldFloatEq instr rest =
  case (instr, rest) of
    (IPushFloat a, IPushFloat b : IEq : rest2) ->
      let equal = a == b
      in Just (withBool equal rest2)
    _ -> Nothing

foldFloatNe :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldFloatNe instr rest =
  case (instr, rest) of
    (IPushFloat a, IPushFloat b : INe : rest2) ->
      let unequal = a /= b
      in Just (withBool unequal rest2)
    _ -> Nothing

-- order folds mirror VM valueOrd (GHC compare total order, not IEEE)
foldFloatLt :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldFloatLt instr rest =
  case (instr, rest) of
    (IPushFloat a, IPushFloat b : ILt : rest2) ->
      let below = compare a b == LT
      in Just (withBool below rest2)
    _ -> Nothing

foldFloatGt :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldFloatGt instr rest =
  case (instr, rest) of
    (IPushFloat a, IPushFloat b : IGt : rest2) ->
      let above = compare a b == GT
      in Just (withBool above rest2)
    _ -> Nothing

foldFloatLe :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldFloatLe instr rest =
  case (instr, rest) of
    (IPushFloat a, IPushFloat b : ILe : rest2) ->
      let notAbove = compare a b /= GT
      in Just (withBool notAbove rest2)
    _ -> Nothing

foldFloatGe :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldFloatGe instr rest =
  case (instr, rest) of
    (IPushFloat a, IPushFloat b : IGe : rest2) ->
      let notBelow = compare a b /= LT
      in Just (withBool notBelow rest2)
    _ -> Nothing

strCompareFamilies :: [Instr -> [Instr] -> Maybe ([Instr], [Instr])]
strCompareFamilies =
  [ foldStrEq
  , foldStrNe
  ]

foldStrCompare :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldStrCompare instr rest =
  firstJust (applyFamily instr rest strCompareFamilies)

foldStrEq :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldStrEq instr rest =
  case (instr, rest) of
    (IPushStr a, IPushStr b : IEq : rest2) ->
      let equal = a == b
      in Just (withBool equal rest2)
    _ -> Nothing

foldStrNe :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldStrNe instr rest =
  case (instr, rest) of
    (IPushStr a, IPushStr b : INe : rest2) ->
      let unequal = a /= b
      in Just (withBool unequal rest2)
    _ -> Nothing

boolCompareFamilies :: [Instr -> [Instr] -> Maybe ([Instr], [Instr])]
boolCompareFamilies =
  [ foldBoolEq
  , foldBoolNe
  ]

foldBoolCompare :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldBoolCompare instr rest =
  firstJust (applyFamily instr rest boolCompareFamilies)

foldBoolEq :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldBoolEq instr rest =
  case (instr, rest) of
    (IPushBool a, IPushBool b : IEq : rest2) ->
      let equal = a == b
      in Just (withBool equal rest2)
    _ -> Nothing

foldBoolNe :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldBoolNe instr rest =
  case (instr, rest) of
    (IPushBool a, IPushBool b : INe : rest2) ->
      let unequal = a /= b
      in Just (withBool unequal rest2)
    _ -> Nothing

nilCompareFamilies :: [Instr -> [Instr] -> Maybe ([Instr], [Instr])]
nilCompareFamilies =
  [ foldNilEq
  , foldNilNe
  ]

foldNilCompare :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldNilCompare instr rest =
  firstJust (applyFamily instr rest nilCompareFamilies)

foldNilEq :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldNilEq instr rest =
  case (instr, rest) of
    (IPushNil, IPushNil : IEq : rest2) ->
      Just (withBool True rest2)
    _ -> Nothing

foldNilNe :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldNilNe instr rest =
  case (instr, rest) of
    (IPushNil, IPushNil : INe : rest2) ->
      Just (withBool False rest2)
    _ -> Nothing

symCompareFamilies :: [Instr -> [Instr] -> Maybe ([Instr], [Instr])]
symCompareFamilies =
  [ foldSymEq
  , foldSymNe
  ]

foldSymCompare :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldSymCompare instr rest =
  firstJust (applyFamily instr rest symCompareFamilies)

foldSymEq :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldSymEq instr rest =
  case (instr, rest) of
    (IPushSym a, IPushSym b : IEq : rest2) ->
      let equal = a == b
      in Just (withBool equal rest2)
    _ -> Nothing

foldSymNe :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldSymNe instr rest =
  case (instr, rest) of
    (IPushSym a, IPushSym b : INe : rest2) ->
      let unequal = a /= b
      in Just (withBool unequal rest2)
    _ -> Nothing

negFamilies :: [Instr -> [Instr] -> Maybe ([Instr], [Instr])]
negFamilies =
  [ foldNegInt
  , foldNegFloat
  ]

foldNeg :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldNeg instr rest =
  firstJust (applyFamily instr rest negFamilies)

foldNegInt :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldNegInt instr rest =
  case (instr, rest) of
    (IPushInt a, INeg : rest2) ->
      case checkedNegate a of
        Just value -> Just (withInt value rest2)
        Nothing -> Nothing
    _ -> Nothing

foldNegFloat :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldNegFloat instr rest =
  case (instr, rest) of
    (IPushFloat a, INeg : rest2) ->
      let negated = negate a
      in Just (withFloat negated rest2)
    _ -> Nothing

foldNot :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldNot instr rest =
  case (instr, rest) of
    (IPushBool a, INot : rest2) ->
      let flipped = not a
      in Just (withBool flipped rest2)
    _ -> Nothing

toSFamilies :: [Instr -> [Instr] -> Maybe ([Instr], [Instr])]
toSFamilies =
  [ foldToSInt
  , foldToSFloat
  , foldToSBool
  , foldToStr
  , foldToSNil
  , foldToSSym
  ]

foldToS :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldToS instr rest =
  firstJust (applyFamily instr rest toSFamilies)

foldToSInt :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldToSInt instr rest =
  case (instr, rest) of
    (IPushInt a, IToS : rest2) ->
      let text = show a
      in Just (withStr text rest2)
    _ -> Nothing

foldToSFloat :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldToSFloat instr rest =
  case (instr, rest) of
    (IPushFloat a, IToS : rest2) ->
      let text = renderFloat a
      in Just (withStr text rest2)
    _ -> Nothing

foldToSBool :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldToSBool instr rest =
  case (instr, rest) of
    (IPushBool a, IToS : rest2) ->
      let text = boolToStr a
      in Just (withStr text rest2)
    _ -> Nothing

foldToStr :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldToStr instr rest =
  case (instr, rest) of
    (IPushStr a, IToS : rest2) ->
      Just (withStr a rest2)
    _ -> Nothing

foldToSNil :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldToSNil instr rest =
  case (instr, rest) of
    (IPushNil, IToS : rest2) ->
      Just (withStr "nil" rest2)
    _ -> Nothing

foldToSSym :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldToSSym instr rest =
  case (instr, rest) of
    (IPushSym a, IToS : rest2) ->
      Just (withStr a rest2)
    _ -> Nothing

boolToStr :: Bool -> String
boolToStr flag
  | flag = "true"
  | otherwise = "false"

renderFloat :: Double -> String
renderFloat value
  | integralBounded value =
      ensureDecimal (show (round value))
  | otherwise =
      show value

integralBounded :: Double -> Bool
integralBounded value =
  abs value < floatIntegralBound && value == fromIntegral (round value)

floatIntegralBound :: Double
floatIntegralBound = 1e17

ensureDecimal :: String -> String
ensureDecimal text
  | hasDot = text
  | hasLowerExp = text
  | hasUpperExp = text
  | otherwise = text ++ ".0"
  where
    hasDot = '.' `elem` text
    hasLowerExp = 'e' `elem` text
    hasUpperExp = 'E' `elem` text

foldString :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldString instr rest =
  case (instr, rest) of
    (IPushStr a, IPushStr b : IConcat : rest2) ->
      let joined = a ++ b
      in Just (withStr joined rest2)
    _ -> Nothing

foldRange :: Instr -> [Instr] -> Maybe ([Instr], [Instr])
foldRange instr rest =
  case (instr, rest) of
    (IPushInt a, IPushInt b : IRange incl : rest2) ->
      foldRangeVals a b incl rest2
    _ -> Nothing

foldRangeVals :: Int64 -> Int64 -> Bool -> [Instr] -> Maybe ([Instr], [Instr])
foldRangeVals a b incl rest2
  | not incl && b == minBound = Just (emptyRange, rest2)
  | a > rangeEnd incl b = Just (emptyRange, rest2)
  | otherwise =
      case checkedSub b a of
        Nothing -> Nothing
        Just diff ->
          let count = rangeCount incl diff
          in if count < 0 || count > maxRangeLen
               then Nothing
               else Just (rangeResult a count rest2)

rangeEnd :: Bool -> Int64 -> Int64
rangeEnd incl b
  | incl = b
  | otherwise = b - 1

rangeCount :: Bool -> Int64 -> Int
rangeCount incl diff
  | incl = fromIntegral diff + 1
  | otherwise = fromIntegral diff

maxRangeLen :: Int
maxRangeLen = 64

emptyRange :: [Instr]
emptyRange = [IMakeList 0]

rangeResult :: Int64 -> Int -> [Instr] -> ([Instr], [Instr])
rangeResult start count rest2 =
  (rangePushes start count ++ [IMakeList count], rest2)

rangePushes :: Int64 -> Int -> [Instr]
rangePushes start count = go start count
  where
    go :: Int64 -> Int -> [Instr]
    go _ 0 = []
    go x k = IPushInt x : go (x + 1) (k - 1)

checkedAdd :: Int64 -> Int64 -> Maybe Int64
checkedAdd a b
  | additionOverflows a b = Nothing
  | otherwise = Just (a + b)

additionOverflows :: Int64 -> Int64 -> Bool
additionOverflows a b
  | b > 0 = a > maxBound - b
  | b < 0 = a < minBound - b
  | otherwise = False

checkedSub :: Int64 -> Int64 -> Maybe Int64
checkedSub a b
  | subtractionOverflows a b = Nothing
  | otherwise = Just (a - b)

subtractionOverflows :: Int64 -> Int64 -> Bool
subtractionOverflows a b
  | b < 0 = a > maxBound + b
  | b > 0 = a < minBound + b
  | otherwise = False

checkedMul :: Int64 -> Int64 -> Maybe Int64
checkedMul a b
  | a == 0 || b == 0 = Just 0
  | a == 1 = Just b
  | b == 1 = Just a
  | a == minBound || b == minBound = Nothing
  | a > 0 && b > 0 = mulBothPositive a b
  | a > 0 && b < 0 = mulLeftPositiveRightNegative a b
  | a < 0 && b > 0 = mulLeftNegativeRightPositive a b
  | otherwise = checkedMul (negate a) (negate b)

mulBothPositive :: Int64 -> Int64 -> Maybe Int64
mulBothPositive a b
  | b <= maxBound `div` a = Just (a * b)
  | otherwise = Nothing

mulLeftPositiveRightNegative :: Int64 -> Int64 -> Maybe Int64
mulLeftPositiveRightNegative a b
  | negate b <= floorTwoPow63Div a = Just (a * b)
  | otherwise = Nothing

mulLeftNegativeRightPositive :: Int64 -> Int64 -> Maybe Int64
mulLeftNegativeRightPositive a b
  | negate a <= floorTwoPow63Div b = Just (a * b)
  | otherwise = Nothing

floorTwoPow63Div :: Int64 -> Int64
floorTwoPow63Div a
  | a <= 0 = 0
  | a == 1 = maxBound
  | s == a - 1 = q + 1
  | otherwise = q
  where
    q = maxBound `div` a
    s = maxBound - q * a

checkedNegate :: Int64 -> Maybe Int64
checkedNegate a
  | a == minBound = Nothing
  | otherwise = Just (negate a)

checkedDiv :: Int64 -> Int64 -> Maybe Int64
checkedDiv a b
  | b == 0 = Nothing
  | a == minBound && b == -1 = Nothing
  | otherwise = floorQuotientAdjusted (a `div` b) (a `mod` b) b

floorQuotientAdjusted :: Int64 -> Int64 -> Int64 -> Maybe Int64
floorQuotientAdjusted q0 r b
  | r /= 0 && (r < 0) /= (b < 0) =
      if q0 == minBound
        then Nothing
        else Just (q0 - 1)
  | otherwise = Just q0

checkedMod :: Int64 -> Int64 -> Maybe Int64
checkedMod a b
  | b == 0 = Nothing
  | a == minBound && b == -1 = Nothing
  | otherwise = Just (a `mod` b)

checkedPow :: Int64 -> Int64 -> Maybe Int64
checkedPow base expnt
  | expnt < 0 = Nothing
  | expnt > maxPowExp = Nothing
  | otherwise = powIterate (fromIntegral expnt) base 1

powIterate :: Int -> Int64 -> Int64 -> Maybe Int64
powIterate k base acc
  | k <= 0 = Just acc
  | otherwise =
      case checkedMul acc base of
        Just acc' -> powIterate (k - 1) base acc'
        Nothing -> Nothing

maxPowExp :: Int64
maxPowExp = 16
