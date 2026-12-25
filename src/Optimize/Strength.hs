module Optimize.Strength (strengthPass) where

import VM.VM
import Data.Int (Int64)
import qualified Data.Map as Map
import Data.List (foldl')

stMaxRounds :: Int
stMaxRounds = 6

stCoerceInt :: Int -> Int64
stCoerceInt = fromIntegral

data StRule = MkStRule
  { stRuleId :: String
  , stRuleConsumes :: Int
  , stRuleMatch :: [Instr] -> Maybe [Instr]
  }

stIsSingleValue :: Instr -> Bool
stIsSingleValue (IPushInt _) = True
stIsSingleValue (IPushFloat _) = True
stIsSingleValue (IPushBool _) = True
stIsSingleValue (IPushStr _) = True
stIsSingleValue IPushNil = True
stIsSingleValue (ILoadLocal _) = True
stIsSingleValue _ = False

stIsLiteral :: Instr -> Bool
stIsLiteral (IPushInt _) = True
stIsLiteral (IPushFloat _) = True
stIsLiteral (IPushStr _) = True
stIsLiteral (IPushSym _) = True
stIsLiteral (IPushBool _) = True
stIsLiteral IPushNil = True
stIsLiteral _ = False

stIsPushInstr :: Instr -> Bool
stIsPushInstr (IPushInt _) = True
stIsPushInstr (IPushFloat _) = True
stIsPushInstr (IPushStr _) = True
stIsPushInstr (IPushSym _) = True
stIsPushInstr (IPushBool _) = True
stIsPushInstr IPushNil = True
stIsPushInstr (IPushFunc _) = True
stIsPushInstr (IPushBuiltin _) = True
stIsPushInstr (IPushClosure _ _) = True
stIsPushInstr _ = False

stIsLoadInstr :: Instr -> Bool
stIsLoadInstr (ILoadLocal _) = True
stIsLoadInstr (ILoadLocalRef _) = True
stIsLoadInstr (ILoadCapture _) = True
stIsLoadInstr (ILoadCaptureRef _) = True
stIsLoadInstr (ILoadGlobal _) = True
stIsLoadInstr _ = False

stIsStoreInstr :: Instr -> Bool
stIsStoreInstr (IStoreLocal _) = True
stIsStoreInstr (IStoreCapture _) = True
stIsStoreInstr (IStoreGlobal _) = True
stIsStoreInstr _ = False

stIsCallInstr :: Instr -> Bool
stIsCallInstr (ICall _) = True
stIsCallInstr (ITailCall _) = True
stIsCallInstr _ = False

stIsBranchInstr :: Instr -> Bool
stIsBranchInstr (IJump _) = True
stIsBranchInstr (IJumpIfFalse _) = True
stIsBranchInstr (IJumpIfTrue _) = True
stIsBranchInstr IReturn = True
stIsBranchInstr (ILabel _) = True
stIsBranchInstr _ = False

stIsArithOp :: Instr -> Bool
stIsArithOp IAdd = True
stIsArithOp ISub = True
stIsArithOp IMul = True
stIsArithOp IDiv = True
stIsArithOp IMod = True
stIsArithOp IPow = True
stIsArithOp IConcat = True
stIsArithOp ICons = True
stIsArithOp _ = False

stIsUnaryOp :: Instr -> Bool
stIsUnaryOp INeg = True
stIsUnaryOp INot = True
stIsUnaryOp _ = False

stIsCmpOp :: Instr -> Bool
stIsCmpOp IEq = True
stIsCmpOp INe = True
stIsCmpOp ILt = True
stIsCmpOp IGt = True
stIsCmpOp ILe = True
stIsCmpOp IGe = True
stIsCmpOp _ = False

stIsListOp :: Instr -> Bool
stIsListOp (IMakeList _) = True
stIsListOp (IMakeDict _) = True
stIsListOp IIndex = True
stIsListOp IStoreIndex = True
stIsListOp IHead = True
stIsListOp ITail = True
stIsListOp ILength = True
stIsListOp IReverseList = True
stIsListOp IIsNonEmpty = True
stIsListOp _ = False

stIsIntOne :: Instr -> Bool
stIsIntOne (IPushInt n) = n == 1
stIsIntOne _ = False

stIsIntZero :: Instr -> Bool
stIsIntZero (IPushInt n) = n == 0
stIsIntZero _ = False

stIsEmptyStr :: Instr -> Bool
stIsEmptyStr (IPushStr s) = null s
stIsEmptyStr _ = False

stStackDeltaInstr :: Instr -> Int
stStackDeltaInstr (IPushInt _) = 1
stStackDeltaInstr (IPushFloat _) = 1
stStackDeltaInstr (IPushStr _) = 1
stStackDeltaInstr (IPushSym _) = 1
stStackDeltaInstr (IPushBool _) = 1
stStackDeltaInstr IPushNil = 1
stStackDeltaInstr (ILoadLocal _) = 1
stStackDeltaInstr (ILoadLocalRef _) = 1
stStackDeltaInstr (ILoadCapture _) = 1
stStackDeltaInstr (ILoadCaptureRef _) = 1
stStackDeltaInstr (ILoadGlobal _) = 1
stStackDeltaInstr (IPushFunc _) = 1
stStackDeltaInstr (IPushBuiltin _) = 1
stStackDeltaInstr (IPushClosure _ _) = 1
stStackDeltaInstr (IStoreLocal _) = -1
stStackDeltaInstr (IStoreCapture _) = -1
stStackDeltaInstr (IStoreGlobal _) = -1
stStackDeltaInstr IPop = -1
stStackDeltaInstr IDup = 1
stStackDeltaInstr ISwap = 0
stStackDeltaInstr IAdd = -1
stStackDeltaInstr ISub = -1
stStackDeltaInstr IMul = -1
stStackDeltaInstr IDiv = -1
stStackDeltaInstr IMod = -1
stStackDeltaInstr IPow = -1
stStackDeltaInstr IConcat = -1
stStackDeltaInstr ICons = -1
stStackDeltaInstr INeg = 0
stStackDeltaInstr INot = 0
stStackDeltaInstr IEq = -1
stStackDeltaInstr INe = -1
stStackDeltaInstr ILt = -1
stStackDeltaInstr IGt = -1
stStackDeltaInstr ILe = -1
stStackDeltaInstr IGe = -1
stStackDeltaInstr (IMakeList n) = 1 - n
stStackDeltaInstr (IMakeDict n) = 1 - 2 * n
stStackDeltaInstr IIndex = -1
stStackDeltaInstr IStoreIndex = -2
stStackDeltaInstr IHead = 0
stStackDeltaInstr ITail = 0
stStackDeltaInstr ILength = 0
stStackDeltaInstr IReverseList = 0
stStackDeltaInstr IToS = 0
stStackDeltaInstr (IWrite _) = 0
stStackDeltaInstr (IWrite0 _) = 0
stStackDeltaInstr (IMethod _ _) = 0
stStackDeltaInstr (IRange _) = 1
stStackDeltaInstr (IBoxLocal _) = 1
stStackDeltaInstr (IMakeCellLocal _) = 1
stStackDeltaInstr (IPrependLocal _) = 1
stStackDeltaInstr (IListLenEq _) = 0
stStackDeltaInstr (IListLenAtLeast _) = 0
stStackDeltaInstr (ISliceFrom _) = 0
stStackDeltaInstr IIsNonEmpty = 1
stStackDeltaInstr (IFail _) = 0
stStackDeltaInstr IDeref = 1
stStackDeltaInstr _ = 0

stDeltaOf :: [Instr] -> Int
stDeltaOf = foldl' (\acc i -> acc + stStackDeltaInstr i) 0

stWindowBalanced :: [Instr] -> [Instr] -> Bool
stWindowBalanced window repl = stDeltaOf window == stDeltaOf repl

stStackProfile :: [Instr] -> [Int]
stStackProfile prog = go prog [0] (0 :: Int)
  where
    go [] acc _ = reverse acc
    go (i : is) acc h =
      let h' = max (0 :: Int) (h + stStackDeltaInstr i)
      in go is (h' : acc) h'

stMaxStackHeight :: [Instr] -> Int
stMaxStackHeight prog = maximum (0 : stStackProfile prog)

stMinStackHeight :: [Instr] -> Int
stMinStackHeight prog = minimum (0 : stStackProfile prog)

stHasUnderflowRisk :: [Instr] -> Bool
stHasUnderflowRisk prog = any (== 0) (tail (stStackProfile prog)) && not (null prog)

stNetStackEffect :: [Instr] -> Int
stNetStackEffect = stDeltaOf

-- literal-only guards keep rewrites type-exact (no NaN/-0.0/string traps)
stIsIntLit :: Instr -> Bool
stIsIntLit (IPushInt _) = True
stIsIntLit _ = False

stIsNumLit :: Instr -> Bool
stIsNumLit (IPushInt _) = True
stIsNumLit (IPushFloat _) = True
stIsNumLit _ = False

stMatchMulIdRight :: [Instr] -> Maybe [Instr]
stMatchMulIdRight (x : IPushInt 1 : IMul : _)
  | stIsNumLit x = Just [x]
stMatchMulIdRight _ = Nothing

stMatchMulIdLeft :: [Instr] -> Maybe [Instr]
stMatchMulIdLeft (IPushInt 1 : x : IMul : _)
  | stIsNumLit x = Just [x]
stMatchMulIdLeft _ = Nothing

stMatchDivOne :: [Instr] -> Maybe [Instr]
stMatchDivOne (x : IPushInt 1 : IDiv : _)
  | stIsNumLit x = Just [x]
stMatchDivOne _ = Nothing

stMatchModOne :: [Instr] -> Maybe [Instr]
stMatchModOne (x : IPushInt 1 : IMod : _)
  | stIsIntLit x = Just [IPushInt 0]
stMatchModOne _ = Nothing

stMatchPowOne :: [Instr] -> Maybe [Instr]
stMatchPowOne (x : IPushInt 1 : IPow : _)
  | stIsNumLit x = Just [x]
stMatchPowOne _ = Nothing

stMatchPowZero :: [Instr] -> Maybe [Instr]
stMatchPowZero (x : IPushInt 0 : IPow : _)
  | stIsIntLit x = Just [IPushInt 1]
stMatchPowZero _ = Nothing

stMatchPowBaseOne :: [Instr] -> Maybe [Instr]
stMatchPowBaseOne (IPushInt 1 : IPushInt n : IPow : _)
  | n >= (0 :: Int64) = Just [IPushInt 1]
stMatchPowBaseOne _ = Nothing

stMatchNegNeg :: [Instr] -> Maybe [Instr]
stMatchNegNeg (INeg : INeg : _) = Just []
stMatchNegNeg _ = Nothing

stMatchConcatEmptyRight :: [Instr] -> Maybe [Instr]
stMatchConcatEmptyRight (IPushStr a : IPushStr "" : IConcat : _) = Just [IPushStr a]
stMatchConcatEmptyRight _ = Nothing

stMatchConcatEmptyLeft :: [Instr] -> Maybe [Instr]
stMatchConcatEmptyLeft (IPushStr "" : IPushStr b : IConcat : _) = Just [IPushStr b]
stMatchConcatEmptyLeft _ = Nothing

stMatchAddZero :: [Instr] -> Maybe [Instr]
stMatchAddZero (x : IPushInt 0 : IAdd : _)
  | stIsIntLit x = Just [x]
stMatchAddZero _ = Nothing

stMatchSubZero :: [Instr] -> Maybe [Instr]
stMatchSubZero (x : IPushInt 0 : ISub : _)
  | stIsNumLit x = Just [x]
stMatchSubZero _ = Nothing

stMatchHeadSingleton :: [Instr] -> Maybe [Instr]
stMatchHeadSingleton (IPushInt a : IMakeList 1 : IHead : _) = Just [IPushInt a]
stMatchHeadSingleton _ = Nothing

stMatchTailSingleton :: [Instr] -> Maybe [Instr]
stMatchTailSingleton (IPushInt a : IMakeList 1 : ITail : _) = Just [IMakeList 0]
stMatchTailSingleton _ = Nothing

stMatchIndexZeroSingleton :: [Instr] -> Maybe [Instr]
stMatchIndexZeroSingleton (IPushInt a : IMakeList 1 : IPushInt 0 : IIndex : _) =
  Just [IPushInt a]
stMatchIndexZeroSingleton _ = Nothing

stRuleDefs :: [StRule]
stRuleDefs =
  [ MkStRule "indexZeroSingleton" 4 stMatchIndexZeroSingleton
  , MkStRule "headSingleton" 3 stMatchHeadSingleton
  , MkStRule "tailSingleton" 3 stMatchTailSingleton
  , MkStRule "mulIdRight" 3 stMatchMulIdRight
  , MkStRule "mulIdLeft" 3 stMatchMulIdLeft
  , MkStRule "divOne" 3 stMatchDivOne
  , MkStRule "modOne" 3 stMatchModOne
  , MkStRule "powOne" 3 stMatchPowOne
  , MkStRule "powZero" 3 stMatchPowZero
  , MkStRule "powBaseOne" 3 stMatchPowBaseOne
  , MkStRule "concatEmptyRight" 3 stMatchConcatEmptyRight
  , MkStRule "concatEmptyLeft" 3 stMatchConcatEmptyLeft
  , MkStRule "addZero" 3 stMatchAddZero
  , MkStRule "subZero" 3 stMatchSubZero
  , MkStRule "negNeg" 2 stMatchNegNeg
  ]

stRuleNames :: [StRule] -> [String]
stRuleNames = map stRuleId

stRuleArities :: [StRule] -> [(String, Int)]
stRuleArities rs = [ (stRuleId r, stRuleConsumes r) | r <- rs ]

stRuleArityCount :: [StRule] -> Int
stRuleArityCount = length

stFirstMatch :: [StRule] -> [Instr] -> Maybe (StRule, [Instr])
stFirstMatch [] _ = Nothing
stFirstMatch (r : rs) xs
  | length xs < stRuleConsumes r = stFirstMatch rs xs
  | otherwise = case stRuleMatch r xs of
      Just repl
        | stWindowBalanced (take (stRuleConsumes r) xs) repl -> Just (r, repl)
      _ -> stFirstMatch rs xs

stSweep :: [StRule] -> [Instr] -> [Instr]
stSweep rules prog = go prog
  where
    go [] = []
    go xs = case stFirstMatch rules xs of
      Just (r, repl) -> repl ++ go (drop (stRuleConsumes r) xs)
      Nothing -> case xs of
        (y : ys) -> y : go ys
        [] -> []

stCountSweepMatches :: [StRule] -> [Instr] -> Int
stCountSweepMatches rules prog = go prog (0 :: Int)
  where
    go [] acc = acc
    go xs acc = case stFirstMatch rules xs of
      Just (r, _) -> go (drop (stRuleConsumes r) xs) (acc + 1)
      Nothing -> case xs of
        (y : ys) -> go ys acc
        [] -> acc

stFuseLengthLiteral :: [Instr] -> [Instr]
stFuseLengthLiteral prog = go [] prog
  where
    go emitted [] = reverse emitted
    go emitted (IMakeList n : ILength : rest)
      | n >= (0 :: Int)
      , let pre = take n (reverse emitted)
      , length pre == n
      , all stIsSingleValue pre
      = go (IPushInt (stCoerceInt n) : drop n emitted) rest
    go emitted (i : is) = go (i : emitted) is

stCountLengthFusions :: [Instr] -> Int
stCountLengthFusions prog =
  length [ () | (IMakeList _, ILength) <- zip prog (drop 1 prog) ]

stRewritePass :: [Instr] -> [Instr]
stRewritePass prog = stFuseLengthLiteral (stSweep stRuleDefs prog)

stRewriteShrank :: [Instr] -> [Instr] -> Bool
stRewriteShrank a b = length b < length a

stPreservesDelta :: [Instr] -> [Instr] -> Bool
stPreservesDelta a b = stDeltaOf a == stDeltaOf b

stIterate :: Int -> [Instr] -> [Instr]
stIterate rounds prog
  | rounds <= (0 :: Int) = prog
  | otherwise =
      let next = stRewritePass prog
      in if stInstrListEqual next prog then prog else stIterate (rounds - 1) next

stInstrListEqual :: [Instr] -> [Instr] -> Bool
stInstrListEqual a b =
  length a == length b && and (zipWith stInstrEqual a b)

stInstrEqual :: Instr -> Instr -> Bool
stInstrEqual a b = show a == show b

stRoundsUsed :: [Instr] -> Int
stRoundsUsed prog = go (0 :: Int) prog
  where
    go n p
      | n >= stMaxRounds = n
      | otherwise =
          let next = stRewritePass p
          in if stInstrListEqual next p then n else go (n + 1) next

strengthPass :: [Instr] -> [Instr]
strengthPass prog = stIterate stMaxRounds prog

stInstrCategory :: Instr -> String
stInstrCategory i
  | stIsPushInstr i = "push"
  | stIsLoadInstr i = "load"
  | stIsStoreInstr i = "store"
  | stIsCallInstr i = "call"
  | stIsBranchInstr i = "branch"
  | stIsUnaryOp i = "unary"
  | stIsCmpOp i = "cmp"
  | stIsArithOp i = "arith"
  | stIsListOp i = "list"
  | otherwise = "other"

stCountByCategory :: [Instr] -> Map.Map String Int
stCountByCategory = foldl' step Map.empty
  where
    step m i = Map.insertWith (+) (stInstrCategory i) (1 :: Int) m

stCategoryHistogram :: [Instr] -> [(String, Int)]
stCategoryHistogram = Map.toList . stCountByCategory

stCountArith :: [Instr] -> Int
stCountArith = foldl' (\acc i -> if stIsArithOp i then acc + 1 else acc) 0

stCountListOps :: [Instr] -> Int
stCountListOps = foldl' (\acc i -> if stIsListOp i then acc + 1 else acc) 0

stCountIntPushes :: [Instr] -> Int64
stCountIntPushes = foldl' step 0
  where
    step acc (IPushInt _) = acc + 1
    step acc _ = acc

stCountLiteralPushes :: [Instr] -> Int
stCountLiteralPushes = foldl' (\acc i -> if stIsLiteral i then acc + 1 else acc) 0

stLiteralRunLengths :: [Instr] -> [Int]
stLiteralRunLengths prog = reverse (go prog (0 :: Int) [])
  where
    go [] run acc = run : acc
    go (i : is) run acc
      | stIsLiteral i = go is (run + 1) acc
      | otherwise = go is (0 :: Int) (run : acc)

stProgramShape :: [Instr] -> (Int, Int, Int)
stProgramShape prog =
  ( length prog
  , stMaxStackHeight prog
  , stNetStackEffect prog
  )

stReductionPotential :: [Instr] -> Int
stReductionPotential prog = stCountSweepMatches stRuleDefs prog + stCountLengthFusions prog

stIsReduced :: [Instr] -> Bool
stIsReduced prog = length (stRewritePass prog) == length prog

stSafeIdentityOps :: [String]
stSafeIdentityOps =
  [ "mulIdRight"
  , "mulIdLeft"
  , "divOne"
  , "modOne"
  , "powOne"
  , "powZero"
  , "powBaseOne"
  , "negNeg"
  , "concatEmptyRight"
  , "concatEmptyLeft"
  , "addZero"
  , "subZero"
  , "headSingleton"
  , "tailSingleton"
  , "indexZeroSingleton"
  , "lengthLiteral"
  ]

stRuleIsDocumented :: StRule -> Bool
stRuleIsDocumented r = stRuleId r `elem` stSafeIdentityOps

stAllRulesDocumented :: [StRule] -> Bool
stAllRulesDocumented = all stRuleIsDocumented

stInstrAt :: [Instr] -> Int -> Maybe Instr
stInstrAt prog i
  | i < 0 = Nothing
  | otherwise = case drop i prog of
      (x : _) -> Just x
      [] -> Nothing

stWindowAt :: [Instr] -> Int -> Int -> [Instr]
stWindowAt prog start len = take len (drop start prog)

stReplaceWindow :: [Instr] -> Int -> Int -> [Instr] -> [Instr]
stReplaceWindow prog start oldLen repl =
  take start prog ++ repl ++ drop (start + oldLen) prog

stFindFirstMatch :: [StRule] -> [Instr] -> Maybe (Int, StRule, [Instr])
stFindFirstMatch rules prog = go (0 :: Int) prog
  where
    go _ [] = Nothing
    go pos xs = case stFirstMatch rules xs of
      Just (r, repl) -> Just (pos, r, repl)
      Nothing -> case xs of
        (_ : ys) -> go (pos + 1) ys
        [] -> Nothing

stApplyMatchAt :: [Instr] -> Int -> Int -> [Instr] -> [Instr]
stApplyMatchAt prog pos consumed repl =
  stReplaceWindow prog pos consumed repl

stSweepWithTrace :: [StRule] -> [Instr] -> ([Instr], [String])
stSweepWithTrace rules prog = go prog [] []
  where
    go [] traces acc = (reverse acc, reverse traces)
    go xs traces acc = case stFirstMatch rules xs of
      Just (r, repl) ->
        go (drop (stRuleConsumes r) xs)
           (stRuleId r : traces)
           (reverse repl ++ acc)
      Nothing -> case xs of
        (y : ys) -> go ys traces (y : acc)
        [] -> go [] traces acc

stRewriteStats :: [Instr] -> (Int, Int, Int)
stRewriteStats prog =
  let out = stRewritePass prog
  in (length prog, length out, length prog - length out)

stCountBranches :: [Instr] -> Int
stCountBranches = foldl' (\acc i -> if stIsBranchInstr i then acc + 1 else acc) 0

stCountCalls :: [Instr] -> Int
stCountCalls = foldl' (\acc i -> if stIsCallInstr i then acc + 1 else acc) 0

stCountStores :: [Instr] -> Int
stCountStores = foldl' (\acc i -> if stIsStoreInstr i then acc + 1 else acc) 0

stCountLoads :: [Instr] -> Int
stCountLoads = foldl' (\acc i -> if stIsLoadInstr i then acc + 1 else acc) 0

stCountPops :: [Instr] -> Int
stCountPops = foldl' step 0
  where
    step acc IPop = acc + 1
    step acc _ = acc

stCountDups :: [Instr] -> Int
stCountDups = foldl' step 0
  where
    step acc IDup = acc + 1
    step acc _ = acc

stCountSwaps :: [Instr] -> Int
stCountSwaps = foldl' step 0
  where
    step acc ISwap = acc + 1
    step acc _ = acc

stCountLabels :: [Instr] -> Int
stCountLabels = foldl' step 0
  where
    step acc (ILabel _) = acc + 1
    step acc _ = acc

stCountReturns :: [Instr] -> Int
stCountReturns = foldl' step 0
  where
    step acc IReturn = acc + 1
    step acc _ = acc

stListLiteralSites :: [Instr] -> [Int]
stListLiteralSites prog = [ i | (i, IMakeList _) <- zip [0 ..] prog ]

stHeadTailSites :: [Instr] -> [Int]
stHeadTailSites prog =
  [ i | (i, ins) <- zip [0 ..] prog, stIsHeadOrTail ins ]
  where
    stIsHeadOrTail IHead = True
    stIsHeadOrTail ITail = True
    stIsHeadOrTail _ = False

stUnaryOpSites :: [Instr] -> [Int]
stUnaryOpSites prog =
  [ i | (i, ins) <- zip [0 ..] prog, stIsUnaryOp ins ]

stAdjacentNegPairs :: [Instr] -> [Int]
stAdjacentNegPairs prog =
  [ i | (i, (INeg, INeg)) <- zip [0 ..] (zip prog (drop 1 prog)) ]

stReductionDensity :: [Instr] -> Double
stReductionDensity prog =
  let n = length prog
  in if n == (0 :: Int)
       then 0
       else fromIntegral (length (stRewritePass prog)) / fromIntegral n

stIsIdentityHeavy :: [Instr] -> Bool
stIsIdentityHeavy prog = stCountArith prog > 0 && stRewriteShrank prog (stRewritePass prog)

stProfileSummary :: [Instr] -> (Int, Int, Int, Int)
stProfileSummary prog =
  ( stMaxStackHeight prog
  , stMinStackHeight prog
  , stNetStackEffect prog
  , length prog
  )

stWindowsOf :: Int -> [Instr] -> [([Instr], Int)]
stWindowsOf len prog = go (0 :: Int) prog
  where
    go _ [] = []
    go pos xs = case take len xs of
      w@(_ : _) | length w == len -> (w, pos) : go (pos + 1) (drop 1 xs)
      _ -> []

stCountWindows :: Int -> [Instr] -> Int
stCountWindows len = length . stWindowsOf len

stStackNeutralInstr :: Instr -> Bool
stStackNeutralInstr i = stStackDeltaInstr i == (0 :: Int)

stPureInstr :: Instr -> Bool
stPureInstr i = stIsPushInstr i || stIsLoadInstr i || stIsUnaryOp i || stIsCmpOp i || stStackNeutralInstr i

stIsImpureInstr :: Instr -> Bool
stIsImpureInstr = not . stPureInstr

stLongestPurePrefix :: [Instr] -> [Instr]
stLongestPurePrefix = foldr step []
  where
    step i acc
      | stPureInstr i && okPrefix acc = i : acc
      | otherwise = []
    okPrefix [] = True
    okPrefix (_ : _) = True

stNegNegChainStarts :: [Instr] -> [Int]
stNegNegChainStarts prog =
  [ i | (i, (INeg, INeg)) <- zip [0 ..] (zip prog (drop 1 prog)) ]

stMaxNegChainLen :: [Instr] -> Int
stMaxNegChainLen prog = maximum (0 : go prog (0 :: Int))
  where
    go [] run = [run]
    go (i : is) run
      | stIsNeg i = go is (run + 1)
      | otherwise = go is 0
    stIsNeg INeg = True
    stIsNeg _ = False

stDescribeWindow :: [Instr] -> String
stDescribeWindow = show

stExpandRuleCoverage :: [StRule] -> [(String, Int)]
stExpandRuleCoverage rules = [ (stRuleId r, stRuleConsumes r) | r <- rules ]

stRuleCoverageTotal :: [StRule] -> Int
stRuleCoverageTotal = foldl' (\acc r -> acc + stRuleConsumes r) 0

stAverageRuleArity :: [StRule] -> Double
stAverageRuleArity rules =
  let n = length rules
  in if n == (0 :: Int)
       then 0
       else fromIntegral (stRuleCoverageTotal rules) / fromIntegral n

stHasArithmetic :: [Instr] -> Bool
stHasArithmetic prog = any stIsArithOp prog

stHasListConstruction :: [Instr] -> Bool
stHasListConstruction prog = any (\i -> case i of IMakeList _ -> True; _ -> False) prog

stConcatSites :: [Instr] -> [Int]
stConcatSites prog =
  [ i | (i, ins) <- zip [0 ..] prog, stIsConcat ins ]
  where
    stIsConcat IConcat = True
    stIsConcat _ = False

stPowSites :: [Instr] -> [Int]
stPowSites prog =
  [ i | (i, ins) <- zip [0 ..] prog, stIsPow ins ]
  where
    stIsPow IPow = True
    stIsPow _ = False

stDivModSites :: [Instr] -> [Int]
stDivModSites prog =
  [ i | (i, ins) <- zip [0 ..] prog, stIsDivMod ins ]
  where
    stIsDivMod IDiv = True
    stIsDivMod IMod = True
    stIsDivMod _ = False

stZeroOperandCount :: [Instr] -> Int
stZeroOperandCount = foldl' step 0
  where
    step acc (IPushInt n)
      | n == 0 = acc + 1
      | otherwise = acc
    step acc _ = acc

stOneOperandCount :: [Instr] -> Int
stOneOperandCount = foldl' step 0
  where
    step acc (IPushInt n)
      | n == 1 = acc + 1
      | otherwise = acc
    step acc _ = acc

stEmptyStrCount :: [Instr] -> Int
stEmptyStrCount = foldl' step 0
  where
    step acc (IPushStr s)
      | null s = acc + 1
      | otherwise = acc
    step acc _ = acc
