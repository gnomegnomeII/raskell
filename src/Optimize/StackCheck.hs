module Optimize.StackCheck (stackCheckPass, checkStackBalance, effPop, effPush) where

import VM.VM
import Data.Int (Int64)
import qualified Data.Map as Map
import qualified Data.Array as Array
import Data.List (foldl')

effPop :: Instr -> Int
effPop i = case i of
  IPushInt _ -> 0
  IPushFloat _ -> 0
  IPushStr _ -> 0
  IPushSym _ -> 0
  IPushBool _ -> 0
  IPushNil -> 0
  ILoadLocal _ -> 0
  ILoadLocalRef _ -> 0
  ILoadCapture _ -> 0
  ILoadCaptureRef _ -> 0
  ILoadGlobal _ -> 0
  IStoreLocal _ -> 1
  IStoreCapture _ -> 1
  IStoreGlobal _ -> 1
  IPushFunc _ -> 0
  IPushBuiltin _ -> 0
  IPushClosure n _ -> n
  ICall n -> n + 1
  ITailCall n -> n + 1
  IReturn -> 1
  IPop -> 1
  IDup -> 1
  ISwap -> 2
  IJump _ -> 0
  IJumpIfFalse _ -> 1
  IJumpIfTrue _ -> 1
  ILabel _ -> 0
  IAdd -> 2
  ISub -> 2
  IMul -> 2
  IDiv -> 2
  IMod -> 2
  IPow -> 2
  IConcat -> 2
  ICons -> 2
  INeg -> 1
  INot -> 1
  IEq -> 2
  INe -> 2
  ILt -> 2
  IGt -> 2
  ILe -> 2
  IGe -> 2
  IMakeList n -> n
  IMakeDict n -> 2 * n
  IIndex -> 2
  IStoreIndex -> 3
  IHead -> 1
  ITail -> 1
  ILength -> 1
  IReverseList -> 1
  IToS -> 1
  IWrite n -> n
  IWrite0 n -> n
  IMethod _ n -> n + 1
  IRange _ -> 2
  IBoxLocal _ -> 0
  IMakeCellLocal _ -> 0
  IPrependLocal _ -> 1
  IListLenEq _ -> 1
  IListLenAtLeast _ -> 1
  ISliceFrom _ -> 1
  IIsNonEmpty -> 1
  IFail _ -> 0
  IDeref -> 1

effPush :: Instr -> Int
effPush i = case i of
  IPushInt _ -> 1
  IPushFloat _ -> 1
  IPushStr _ -> 1
  IPushSym _ -> 1
  IPushBool _ -> 1
  IPushNil -> 1
  ILoadLocal _ -> 1
  ILoadLocalRef _ -> 1
  ILoadCapture _ -> 1
  ILoadCaptureRef _ -> 1
  ILoadGlobal _ -> 1
  IStoreLocal _ -> 0
  IStoreCapture _ -> 0
  IStoreGlobal _ -> 0
  IPushFunc _ -> 1
  IPushBuiltin _ -> 1
  IPushClosure _ _ -> 1
  ICall _ -> 1
  ITailCall _ -> 0
  IReturn -> 1
  IPop -> 0
  IDup -> 2
  ISwap -> 2
  IJump _ -> 0
  IJumpIfFalse _ -> 0
  IJumpIfTrue _ -> 0
  ILabel _ -> 0
  IAdd -> 1
  ISub -> 1
  IMul -> 1
  IDiv -> 1
  IMod -> 1
  IPow -> 1
  IConcat -> 1
  ICons -> 1
  INeg -> 1
  INot -> 1
  IEq -> 1
  INe -> 1
  ILt -> 1
  IGt -> 1
  ILe -> 1
  IGe -> 1
  IMakeList _ -> 1
  IMakeDict _ -> 1
  IIndex -> 1
  IStoreIndex -> 0
  IHead -> 1
  ITail -> 1
  ILength -> 1
  IReverseList -> 1
  IToS -> 1
  IWrite _ -> 1
  IWrite0 _ -> 1
  IMethod _ _ -> 1
  IRange _ -> 1
  IBoxLocal _ -> 0
  IMakeCellLocal _ -> 0
  IPrependLocal _ -> 0
  IListLenEq _ -> 1
  IListLenAtLeast _ -> 1
  ISliceFrom _ -> 1
  IIsNonEmpty -> 1
  IFail _ -> 0
  IDeref -> 1

stackDelta :: Instr -> Int
stackDelta i = effPush i - effPop i

netStackEffect :: [Instr] -> Int
netStackEffect = foldl' (\acc i -> acc + stackDelta i) 0

totalPopCount :: [Instr] -> Int
totalPopCount = foldl' (\acc i -> acc + effPop i) 0

totalPushCount :: [Instr] -> Int
totalPushCount = foldl' (\acc i -> acc + effPush i) 0

pushIntOperand :: Instr -> Maybe Int64
pushIntOperand i = case i of
  IPushInt v -> Just v
  _ -> Nothing

instrsFromArray :: Array.Array Int Instr -> [Instr]
instrsFromArray = Array.elems

data SCKind
  = KPushValue
  | KLoadLocal
  | KLoadCapture
  | KLoadGlobal
  | KStoreLocal
  | KStoreCapture
  | KStoreGlobal
  | KPushFunc
  | KPushClosure
  | KPushBuiltin
  | KCall
  | KTailCall
  | KReturn
  | KFail
  | KPop
  | KDup
  | KSwap
  | KJump
  | KCondJump
  | KLabel
  | KBinary
  | KUnary
  | KCompare
  | KMakeList
  | KMakeDict
  | KIndex
  | KStoreIndex
  | KWrite
  | KMethod
  | KRange
  | KCell
  | KOther
  deriving (Show, Eq)

instrCategoryOf :: Instr -> SCKind
instrCategoryOf i = case i of
  IPushInt _ -> KPushValue
  IPushFloat _ -> KPushValue
  IPushStr _ -> KPushValue
  IPushSym _ -> KPushValue
  IPushBool _ -> KPushValue
  IPushNil -> KPushValue
  ILoadLocal _ -> KLoadLocal
  ILoadLocalRef _ -> KLoadLocal
  ILoadCapture _ -> KLoadCapture
  ILoadCaptureRef _ -> KLoadCapture
  ILoadGlobal _ -> KLoadGlobal
  IStoreLocal _ -> KStoreLocal
  IStoreCapture _ -> KStoreCapture
  IStoreGlobal _ -> KStoreGlobal
  IPushFunc _ -> KPushFunc
  IPushBuiltin _ -> KPushBuiltin
  IPushClosure _ _ -> KPushClosure
  ICall _ -> KCall
  ITailCall _ -> KTailCall
  IReturn -> KReturn
  IFail _ -> KFail
  IPop -> KPop
  IDup -> KDup
  ISwap -> KSwap
  IJump _ -> KJump
  IJumpIfFalse _ -> KCondJump
  IJumpIfTrue _ -> KCondJump
  ILabel _ -> KLabel
  IAdd -> KBinary
  ISub -> KBinary
  IMul -> KBinary
  IDiv -> KBinary
  IMod -> KBinary
  IPow -> KBinary
  IConcat -> KBinary
  ICons -> KBinary
  IIndex -> KIndex
  IRange _ -> KRange
  IEq -> KCompare
  INe -> KCompare
  ILt -> KCompare
  IGt -> KCompare
  ILe -> KCompare
  IGe -> KCompare
  INeg -> KUnary
  INot -> KUnary
  IHead -> KUnary
  ITail -> KUnary
  ILength -> KUnary
  IReverseList -> KUnary
  IToS -> KUnary
  IDeref -> KUnary
  IIsNonEmpty -> KUnary
  ISliceFrom _ -> KUnary
  IListLenEq _ -> KUnary
  IListLenAtLeast _ -> KUnary
  IPrependLocal _ -> KUnary
  IMakeList _ -> KMakeList
  IMakeDict _ -> KMakeDict
  IStoreIndex -> KStoreIndex
  IWrite _ -> KWrite
  IWrite0 _ -> KWrite
  IMethod _ _ -> KMethod
  IBoxLocal _ -> KCell
  IMakeCellLocal _ -> KCell
  _ -> KOther

isPureInstruction :: Instr -> Bool
isPureInstruction i = case instrCategoryOf i of
  KPushValue -> True
  KLoadLocal -> True
  KLoadCapture -> True
  KLoadGlobal -> True
  KPushFunc -> True
  KPushBuiltin -> True
  KBinary -> True
  KUnary -> True
  KCompare -> True
  KMakeList -> True
  KMakeDict -> True
  KIndex -> True
  KRange -> True
  KPop -> True
  KDup -> True
  KSwap -> True
  _ -> False

isSideEffectFree :: Instr -> Bool
isSideEffectFree i = case instrCategoryOf i of
  KStoreLocal -> False
  KStoreCapture -> False
  KStoreGlobal -> False
  KStoreIndex -> False
  KCall -> False
  KTailCall -> False
  KMethod -> False
  KWrite -> False
  KCell -> False
  KPushClosure -> False
  _ -> True

isArithmeticInstr :: Instr -> Bool
isArithmeticInstr i = case i of
  IAdd -> True
  ISub -> True
  IMul -> True
  IDiv -> True
  IMod -> True
  IPow -> True
  INeg -> True
  _ -> False

isComparisonInstr :: Instr -> Bool
isComparisonInstr i = case i of
  IEq -> True
  INe -> True
  ILt -> True
  IGt -> True
  ILe -> True
  IGe -> True
  _ -> False

isListInstr :: Instr -> Bool
isListInstr i = case i of
  ICons -> True
  IConcat -> True
  IMakeList _ -> True
  IHead -> True
  ITail -> True
  ILength -> True
  IReverseList -> True
  IIsNonEmpty -> True
  ISliceFrom _ -> True
  IListLenEq _ -> True
  IListLenAtLeast _ -> True
  IPrependLocal _ -> True
  _ -> False

isControlInstr :: Instr -> Bool
isControlInstr i = case i of
  IJump _ -> True
  IJumpIfFalse _ -> True
  IJumpIfTrue _ -> True
  ILabel _ -> True
  IReturn -> True
  IFail _ -> True
  _ -> False

isTerminatorInstr :: Instr -> Bool
isTerminatorInstr i = case i of
  IReturn -> True
  ITailCall _ -> True
  IFail _ -> True
  _ -> False

isJumpInstr :: Instr -> Bool
isJumpInstr i = case i of
  IJump _ -> True
  IJumpIfFalse _ -> True
  IJumpIfTrue _ -> True
  _ -> False

isCondJumpInstr :: Instr -> Bool
isCondJumpInstr i = case i of
  IJumpIfFalse _ -> True
  IJumpIfTrue _ -> True
  _ -> False

isUncondJumpInstr :: Instr -> Bool
isUncondJumpInstr i = case i of
  IJump _ -> True
  _ -> False

isLabelInstr :: Instr -> Bool
isLabelInstr i = case i of
  ILabel _ -> True
  _ -> False

isReturnInstr :: Instr -> Bool
isReturnInstr i = case i of
  IReturn -> True
  _ -> False

isTailCallInstr :: Instr -> Bool
isTailCallInstr i = case i of
  ITailCall _ -> True
  _ -> False

isCallInstr :: Instr -> Bool
isCallInstr i = case i of
  ICall _ -> True
  ITailCall _ -> True
  _ -> False

isStoreInstr :: Instr -> Bool
isStoreInstr i = case i of
  IStoreLocal _ -> True
  IStoreCapture _ -> True
  IStoreGlobal _ -> True
  IStoreIndex -> True
  _ -> False

isLoadInstr :: Instr -> Bool
isLoadInstr i = case i of
  ILoadLocal _ -> True
  ILoadLocalRef _ -> True
  ILoadCapture _ -> True
  ILoadCaptureRef _ -> True
  ILoadGlobal _ -> True
  _ -> False

isWriteInstr :: Instr -> Bool
isWriteInstr i = case i of
  IWrite _ -> True
  IWrite0 _ -> True
  _ -> False

isPopInstr :: Instr -> Bool
isPopInstr i = case i of
  IPop -> True
  _ -> False

jumpTargetOf :: Instr -> Maybe Int
jumpTargetOf i = case i of
  IJump t -> Just t
  IJumpIfFalse t -> Just t
  IJumpIfTrue t -> Just t
  _ -> Nothing

labelIndices :: [Instr] -> [Int]
labelIndices = go 0 []
  where
    go _ acc [] = reverse acc
    go i acc (x : xs) = case x of
      ILabel _ -> go (i + 1) (i : acc) xs
      _ -> go (i + 1) acc xs

linearDepths :: [Instr] -> [Int]
linearDepths = go 0
  where
    go _ [] = []
    go d (i : is) =
      let d' = d + stackDelta i
      in d' : go d' is

maxStackDepth :: [Instr] -> Int
maxStackDepth is = go 0 0 is
  where
    go best _ [] = best
    go best d (i : rest) =
      let d' = d + stackDelta i
      in go (max best d') d' rest

minStackDepth :: [Instr] -> Int
minStackDepth is = go 0 0 is
  where
    go best _ [] = best
    go best d (i : rest) =
      let d' = d + stackDelta i
      in go (min best d') d' rest

firstUnderflow :: [Instr] -> Maybe Int
firstUnderflow = go 0 0
  where
    go _ _ [] = Nothing
    go i d (x : xs) =
      let pop = effPop x
      in if d < pop
           then Just i
           else go (i + 1) (d - pop + effPush x) xs

hasUnderflow :: [Instr] -> Bool
hasUnderflow is = case firstUnderflow is of
  Nothing -> False
  Just _ -> True

collectReturnDepths :: [Instr] -> [Int]
collectReturnDepths is = go 0 [] is
  where
    go _ acc [] = reverse acc
    go d acc (x : xs)
      | isReturnInstr x = go d (d : acc) xs
      | otherwise = go (d + stackDelta x) acc xs

allReturnsBalanced :: [Instr] -> Bool
allReturnsBalanced is = all (== 1) (collectReturnDepths is)

isDictInstr :: Instr -> Bool
isDictInstr i = case i of
  IMakeDict _ -> True
  _ -> False

isCellInstr :: Instr -> Bool
isCellInstr i = case i of
  IBoxLocal _ -> True
  IMakeCellLocal _ -> True
  IDeref -> True
  _ -> False

isConversionInstr :: Instr -> Bool
isConversionInstr i = case i of
  IToS -> True
  _ -> False

isMethodInstr :: Instr -> Bool
isMethodInstr i = case i of
  IMethod _ _ -> True
  _ -> False

isRangeInstr :: Instr -> Bool
isRangeInstr i = case i of
  IRange _ -> True
  _ -> False

isBuiltinRef :: Instr -> Bool
isBuiltinRef i = case i of
  IPushBuiltin _ -> True
  _ -> False

isFuncRef :: Instr -> Bool
isFuncRef i = case i of
  IPushFunc _ -> True
  IPushClosure _ _ -> True
  _ -> False

usesLocalOf :: Instr -> Maybe Int
usesLocalOf i = case i of
  ILoadLocal k -> Just k
  ILoadLocalRef k -> Just k
  _ -> Nothing

storesLocalOf :: Instr -> Maybe Int
storesLocalOf i = case i of
  IStoreLocal k -> Just k
  _ -> Nothing

usesGlobalOf :: Instr -> Maybe Int
usesGlobalOf i = case i of
  ILoadGlobal k -> Just k
  IStoreGlobal k -> Just k
  _ -> Nothing

usesCaptureOf :: Instr -> Maybe Int
usesCaptureOf i = case i of
  ILoadCapture k -> Just k
  ILoadCaptureRef k -> Just k
  IStoreCapture k -> Just k
  _ -> Nothing

localReads :: [Instr] -> [Int]
localReads = go []
  where
    go acc [] = reverse acc
    go acc (x : xs) = case usesLocalOf x of
      Just k -> go (k : acc) xs
      Nothing -> go acc xs

localWrites :: [Instr] -> [Int]
localWrites = go []
  where
    go acc [] = reverse acc
    go acc (x : xs) = case storesLocalOf x of
      Just k -> go (k : acc) xs
      Nothing -> go acc xs

globalRefs :: [Instr] -> [Int]
globalRefs = go []
  where
    go acc [] = reverse acc
    go acc (x : xs) = case usesGlobalOf x of
      Just k -> go (k : acc) xs
      Nothing -> go acc xs

captureRefs :: [Instr] -> [Int]
captureRefs = go []
  where
    go acc [] = reverse acc
    go acc (x : xs) = case usesCaptureOf x of
      Just k -> go (k : acc) xs
      Nothing -> go acc xs

depthAfter :: [Instr] -> Int -> Int
depthAfter is count = go 0 (take count is)
  where
    go d [] = d
    go d (x : xs) = go (d + stackDelta x) xs

isStackNeutral :: [Instr] -> Bool
isStackNeutral is = netStackEffect is == 0 && not (hasUnderflow is)

balancedPrefix :: [Instr] -> Bool
balancedPrefix is = netStackEffect is == 0 && minStackDepth is >= 0

effectSummary :: [Instr] -> (Int, Int, Int)
effectSummary is = (totalPopCount is, totalPushCount is, netStackEffect is)

checkNoUnderflowFrom :: [Instr] -> Int -> Bool
checkNoUnderflowFrom is start = go start is
  where
    go _ [] = True
    go d (x : xs) =
      let pop = effPop x
      in if d < pop
           then False
           else go (d - pop + effPush x) xs

segmentsBetweenLabels :: [Instr] -> [[Instr]]
segmentsBetweenLabels is = go [] [] is
  where
    go cur acc [] = reverse (reverse cur : acc)
    go cur acc (x : xs) = case x of
      ILabel _ -> go [] (reverse cur : acc) xs
      _ -> go (x : cur) acc xs

segmentBalanced :: [Instr] -> Bool
segmentBalanced seg = not (hasUnderflow seg)

verifySegment :: [Instr] -> Bool
verifySegment seg = netStackEffect seg == 0 && not (hasUnderflow seg)

maxDepthAtReturns :: [Instr] -> Int
maxDepthAtReturns is = case collectReturnDepths is of
  [] -> 0
  (d : ds) -> go d ds
  where
    go acc [] = acc
    go acc (x : xs) = go (max acc x) xs

minDepthAtReturns :: [Instr] -> Int
minDepthAtReturns is = case collectReturnDepths is of
  [] -> 0
  (d : ds) -> go d ds
  where
    go acc [] = acc
    go acc (x : xs) = go (min acc x) xs

jumpTo :: Int -> Int -> Int -> [(Int, Int)]
jumpTo n t d
  | t >= 0 && t < n = [(t, d)]
  | otherwise = []

checkStackBalance :: [Instr] -> Bool
checkStackBalance is
  | null is = False
  | otherwise = go [(0, 0)] Map.empty False
  where
    n = length is
    go [] _ sawRet = sawRet
    go ((i, d) : rest) seen sawRet
      | i < 0 || i >= n = go rest seen sawRet
      | otherwise =
          let instr = is !! i
              pop = effPop instr
          in if d < pop
               then False
               else
                 let dNew = d - pop + effPush instr
                 in case Map.lookup i seen of
                      Just sd | sd >= d -> go rest seen sawRet
                      _ ->
                        let seen' = Map.insert i d seen
                        in case instr of
                             IReturn
                               | d == 1 -> go rest seen' True
                               | otherwise -> False
                             ITailCall _ -> go rest seen' sawRet
                             IJump t -> go (jumpTo n t dNew ++ rest) seen' sawRet
                             IJumpIfFalse t -> go (((i + 1), dNew) : jumpTo n t dNew ++ rest) seen' sawRet
                             IJumpIfTrue t -> go (((i + 1), dNew) : jumpTo n t dNew ++ rest) seen' sawRet
                             _ -> go ((i + 1, dNew) : rest) seen' sawRet

checkStackBalanceLinear :: [Instr] -> Bool
checkStackBalanceLinear is = not (hasUnderflow is) && allReturnsBalanced is

stackCheckPass :: [Instr] -> [Instr]
stackCheckPass = fixpoint
  where
    fixpoint is = case stepOnce is of
                    Just is' -> fixpoint is'
                    Nothing -> is

stepOnce :: [Instr] -> Maybe [Instr]
stepOnce [] = Nothing
stepOnce (a : b : rest)
  | isRemovablePush a && isPopInstr b && netZeroPair a b = Just rest
  | otherwise = fmap (a :) (stepOnce (b : rest))
stepOnce _ = Nothing

isRemovablePush :: Instr -> Bool
isRemovablePush i = case i of
  IPushInt _ -> True
  IPushFloat _ -> True
  IPushStr _ -> True
  IPushSym _ -> True
  IPushBool _ -> True
  IPushNil -> True
  ILoadLocal _ -> True
  ILoadGlobal _ -> True
  ILoadCapture _ -> True
  _ -> False

netZeroPair :: Instr -> Instr -> Bool
netZeroPair a b = (effPop a + effPop b) == (effPush a + effPush b)

countRemovablePairs :: [Instr] -> Int
countRemovablePairs = go 0
  where
    go acc [] = acc
    go acc (a : b : rest)
      | isRemovablePush a && isPopInstr b = go (acc + 1) rest
      | otherwise = go acc (b : rest)

removedByStackCheck :: [Instr] -> [Instr] -> Int
removedByStackCheck before after = length before - length after

stackCheckPreservesBalance :: [Instr] -> Bool
stackCheckPreservesBalance is =
  netStackEffect (stackCheckPass is) == netStackEffect is
