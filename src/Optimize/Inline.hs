module Optimize.Inline (inlinePass, InlineEnv (..), emptyInlineEnv) where

import VM.VM
import Data.Int (Int64)
import qualified Data.Map as Map
import qualified Data.Array as Array
import Data.List (foldl')

data InlineEnv = InlineEnv
  { ieCodes :: Map.Map Int Code
  , ieMaxInlineSize :: Int
  , ieMaxCalls :: Int
  }

emptyInlineEnv :: InlineEnv
emptyInlineEnv = InlineEnv
  { ieCodes = Map.empty
  , ieMaxInlineSize = 12
  , ieMaxCalls = 64
  }

data BodyClass
  = TrivialValue Instr
  | StraightLine [Instr]
  | Complex

data CallSite = CallSite
  { csPosition :: Int
  , csArity :: Int
  , csCallee :: Maybe Int
  }

data InlineOutcome
  = InlineWith [Instr]
  | SkipInline

inlineEnvFromList :: [(Int, Code)] -> InlineEnv
inlineEnvFromList xs = InlineEnv
  { ieCodes = Map.fromList xs
  , ieMaxInlineSize = 12
  , ieMaxCalls = 64
  }

withMaxInlineSize :: InlineEnv -> Int -> InlineEnv
withMaxInlineSize env n = env { ieMaxInlineSize = n }

withMaxCalls :: InlineEnv -> Int -> InlineEnv
withMaxCalls env n = env { ieMaxCalls = n }

lookupCode :: InlineEnv -> Int -> Maybe Code
lookupCode env idx = Map.lookup idx (ieCodes env)

hasCode :: InlineEnv -> Int -> Bool
hasCode env idx = Map.notMember idx (ieCodes env)

withCode :: InlineEnv -> Int -> Code -> InlineEnv
withCode env idx c = env { ieCodes = Map.insert idx c (ieCodes env) }

addCodes :: InlineEnv -> Map.Map Int Code -> InlineEnv
addCodes env m = env { ieCodes = Map.union m (ieCodes env) }

removeCode :: InlineEnv -> Int -> InlineEnv
removeCode env idx = env { ieCodes = Map.delete idx (ieCodes env) }

codeCount :: InlineEnv -> Int
codeCount env = Map.size (ieCodes env)

codeKeys :: InlineEnv -> [Int]
codeKeys env = Map.keys (ieCodes env)

codeInstrList :: Code -> [Instr]
codeInstrList c = Array.elems (codeInstrs c)

codeSize :: Code -> Int
codeSize c = length (codeInstrList c)

codeArityOf :: Code -> Int
codeArityOf c = codeArity c

codeLocalsOf :: Code -> Int
codeLocalsOf c = codeNLocals c

codeCapturesOf :: Code -> Int
codeCapturesOf c = codeNCaptures c

isSmallCode :: InlineEnv -> Code -> Bool
isSmallCode env c = codeSize c <= ieMaxInlineSize env

isSmallCodeAt :: InlineEnv -> Int -> Bool
isSmallCodeAt env idx = case lookupCode env idx of
  Nothing -> False
  Just c -> isSmallCode env c

pushIntValue :: Instr -> Maybe Int64
pushIntValue i = case i of
  IPushInt v -> Just v
  _ -> Nothing

pushFloatValue :: Instr -> Maybe Double
pushFloatValue i = case i of
  IPushFloat v -> Just v
  _ -> Nothing

pushStrValue :: Instr -> Maybe String
pushStrValue i = case i of
  IPushStr v -> Just v
  _ -> Nothing

pushSymValue :: Instr -> Maybe String
pushSymValue i = case i of
  IPushSym v -> Just v
  _ -> Nothing

pushBoolValue :: Instr -> Maybe Bool
pushBoolValue i = case i of
  IPushBool v -> Just v
  _ -> Nothing

samePushInt :: Instr -> Instr -> Bool
samePushInt a b = case (pushIntValue a, pushIntValue b) of
  (Just x, Just y) -> x == y
  _ -> False

samePushStr :: Instr -> Instr -> Bool
samePushStr a b = case (pushStrValue a, pushStrValue b) of
  (Just x, Just y) -> x == y
  _ -> False

isPurePushInstr :: Instr -> Bool
isPurePushInstr i = case i of
  IPushInt _ -> True
  IPushFloat _ -> True
  IPushStr _ -> True
  IPushSym _ -> True
  IPushBool _ -> True
  IPushNil -> True
  ILoadLocal _ -> True
  ILoadLocalRef _ -> True
  ILoadCapture _ -> True
  ILoadCaptureRef _ -> True
  ILoadGlobal _ -> True
  IPushFunc _ -> True
  IPushBuiltin _ -> True
  _ -> False

isValuePush :: Instr -> Bool
isValuePush i = case i of
  IPushClosure _ _ -> True
  _ -> isPurePushInstr i

isConstantPush :: Instr -> Bool
isConstantPush i = case i of
  IPushInt _ -> True
  IPushFloat _ -> True
  IPushStr _ -> True
  IPushSym _ -> True
  IPushBool _ -> True
  IPushNil -> True
  _ -> False

isCallInstr :: Instr -> Bool
isCallInstr i = case i of
  ICall _ -> True
  ITailCall _ -> True
  _ -> False

isDirectCallInstr :: Instr -> Bool
isDirectCallInstr i = case i of
  ICall _ -> True
  _ -> False

isTailCallInstr :: Instr -> Bool
isTailCallInstr i = case i of
  ITailCall _ -> True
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

isFailInstr :: Instr -> Bool
isFailInstr i = case i of
  IFail _ -> True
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

isLocalAccess :: Instr -> Bool
isLocalAccess i = case i of
  ILoadLocal _ -> True
  ILoadLocalRef _ -> True
  IStoreLocal _ -> True
  IBoxLocal _ -> True
  IMakeCellLocal _ -> True
  IPrependLocal _ -> True
  _ -> False

isBinaryInstr :: Instr -> Bool
isBinaryInstr i = case i of
  IAdd -> True
  ISub -> True
  IMul -> True
  IDiv -> True
  IMod -> True
  IPow -> True
  IConcat -> True
  ICons -> True
  IEq -> True
  INe -> True
  ILt -> True
  IGt -> True
  ILe -> True
  IGe -> True
  IIndex -> True
  IRange _ -> True
  _ -> False

isUnaryInstr :: Instr -> Bool
isUnaryInstr i = case i of
  INeg -> True
  INot -> True
  IHead -> True
  ITail -> True
  ILength -> True
  IReverseList -> True
  IToS -> True
  IDeref -> True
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

isStackShuffleInstr :: Instr -> Bool
isStackShuffleInstr i = case i of
  IPop -> True
  IDup -> True
  ISwap -> True
  _ -> False

calleeIndexOf :: Instr -> Maybe Int
calleeIndexOf i = case i of
  IPushFunc idx -> Just idx
  IPushClosure idx _ -> Just idx
  _ -> Nothing

calleeArityHint :: Instr -> Maybe Int
calleeArityHint i = case i of
  IPushFunc _ -> Just 0
  IPushClosure _ n -> Just n
  _ -> Nothing

scanCallees :: [Instr] -> [Int]
scanCallees = go Nothing
  where
    go _ [] = []
    go lastFn (i : is) = case i of
      IPushFunc idx -> go (Just idx) is
      IPushClosure idx _ -> go (Just idx) is
      ICall _ -> record lastFn is
      ITailCall _ -> record lastFn is
      _ -> go lastFn is
    record Nothing is = go Nothing is
    record (Just idx) is = idx : go Nothing is

edgeTargets :: Code -> [Int]
edgeTargets c = scanCallees (codeInstrList c)

buildCallGraph :: InlineEnv -> Map.Map Int [Int]
buildCallGraph env = foldl' addEdge Map.empty (Map.keys (ieCodes env))
  where
    codes = ieCodes env
    addEdge m k = case Map.lookup k codes of
      Nothing -> m
      Just c -> Map.insert k (scanCallees (codeInstrList c)) m

calleesOf :: Map.Map Int [Int] -> Int -> [Int]
calleesOf cg k = Map.findWithDefault [] k cg

allCallers :: Map.Map Int [Int] -> Int -> [Int]
allCallers cg target = Map.keys (Map.filter hasTarget cg)
  where
    hasTarget vs = go vs
      where
        go [] = False
        go (x : xs)
          | x == target = True
          | otherwise = go xs

callGraphSize :: Map.Map Int [Int] -> Int
callGraphSize cg = Map.size cg

totalEdges :: Map.Map Int [Int] -> Int
totalEdges cg = go 0 (Map.elems cg)
  where
    go acc [] = acc
    go acc (vs : rest) = go (acc + length vs) rest

distinctCallees :: Map.Map Int [Int] -> [Int]
distinctCallees cg = go [] (Map.elems cg)
  where
    go acc [] = acc
    go acc (vs : rest) = go (unionList acc vs) rest
    unionList acc [] = acc
    unionList acc (x : xs)
      | x `elem` acc = unionList acc xs
      | otherwise = unionList (x : acc) xs

reachableFrom :: (Ord k) => (k -> [k]) -> k -> [k]
reachableFrom next start = go (next start) []
  where
    go [] _ = []
    go (x : xs) seen
      | x `elem` seen = go xs seen
      | otherwise = x : go (next x ++ xs) (x : seen)

isRecursiveInGraph :: Map.Map Int [Int] -> Int -> Bool
isRecursiveInGraph cg idx =
  idx `elem` reachableFrom (\k -> calleesOf cg k) idx

isRecursiveCode :: InlineEnv -> Int -> Bool
isRecursiveCode env idx = isRecursiveInGraph (buildCallGraph env) idx

callsTransitively :: Map.Map Int [Int] -> Int -> Int -> Bool
callsTransitively cg from to = to `elem` reachableFrom (\k -> calleesOf cg k) from

isSelfRecursiveInGraph :: Map.Map Int [Int] -> Int -> Bool
isSelfRecursiveInGraph cg idx = idx `elem` calleesOf cg idx

findCallSites :: [Instr] -> [CallSite]
findCallSites = go 0 Nothing
  where
    go _ _ [] = []
    go i lastFn (x : xs) = case x of
      IPushFunc idx -> go (i + 1) (Just idx) xs
      IPushClosure idx _ -> go (i + 1) (Just idx) xs
      ICall n -> CallSite i n lastFn : go (i + 1) Nothing xs
      ITailCall n -> CallSite i n lastFn : go (i + 1) Nothing xs
      _ -> go (i + 1) lastFn xs

callSitePositions :: [CallSite] -> [Int]
callSitePositions = go
  where
    go [] = []
    go (cs : rest) = csPosition cs : go rest

callSiteArities :: [CallSite] -> [Int]
callSiteArities = go
  where
    go [] = []
    go (cs : rest) = csArity cs : go rest

bodyLocalRefs :: [Instr] -> [Int]
bodyLocalRefs is = go is []
  where
    go [] acc = acc
    go (x : xs) acc = case x of
      ILoadLocal k -> go xs (k : acc)
      IStoreLocal k -> go xs (k : acc)
      _ -> go xs acc

bodyParamRefs :: [Instr] -> Int -> [Int]
bodyParamRefs is n = filter (< n) (bodyLocalRefs is)

bodyFreeLocals :: [Instr] -> Int -> [Int]
bodyFreeLocals is n = filter (>= n) (bodyLocalRefs is)

bodyCaptures :: [Instr] -> [Int]
bodyCaptures is = go is []
  where
    go [] acc = acc
    go (x : xs) acc = case x of
      ILoadCapture k -> go xs (k : acc)
      ILoadCaptureRef k -> go xs (k : acc)
      IStoreCapture k -> go xs (k : acc)
      _ -> go xs acc

bodyGlobals :: [Instr] -> [Int]
bodyGlobals is = go is []
  where
    go [] acc = acc
    go (x : xs) acc = case x of
      ILoadGlobal k -> go xs (k : acc)
      IStoreGlobal k -> go xs (k : acc)
      _ -> go xs acc

bodyUsesControl :: [Instr] -> Bool
bodyUsesControl = any isControlInstr

bodyHasCall :: [Instr] -> Bool
bodyHasCall = any isCallInstr

bodyHasJump :: [Instr] -> Bool
bodyHasJump = any isJumpInstr

bodyHasLabel :: [Instr] -> Bool
bodyHasLabel = any isLabelInstr

bodyHasReturnMid :: [Instr] -> Bool
bodyHasReturnMid is = go (butLast is)
  where
    go [] = False
    go (x : xs) = isReturnInstr x || go xs
    butLast [] = []
    butLast [_] = []
    butLast (x : xs) = x : butLast xs

bodySize :: [Instr] -> Int
bodySize = length

isStraightLine :: [Instr] -> Bool
isStraightLine is = all ok is
  where
    ok i = not (isCallInstr i)
             && not (isJumpInstr i)
             && not (isLabelInstr i)
             && not (isReturnInstr i)

isStraightLineCode :: Code -> Bool
isStraightLineCode c = isStraightLine (codeInstrList c)

bodyAvoidsParamStore :: [Instr] -> Int -> Bool
bodyAvoidsParamStore is n = all ok is
  where
    ok i = case i of
      IStoreLocal k -> not (k < n)
      _ -> True

bodyAvoidsParamStoreCode :: Code -> Int -> Bool
bodyAvoidsParamStoreCode c n = bodyAvoidsParamStore (codeInstrList c) n

isIdentityBody :: [Instr] -> Bool
isIdentityBody is = case is of
  [ILoadLocal 0] -> True
  _ -> False

isConstantBody :: [Instr] -> Bool
isConstantBody is = case is of
  [p] | isConstantPush p -> True
  _ -> False

bodyLocalsBounded :: [Instr] -> Int -> Bool
bodyLocalsBounded is n = all ok is
  where
    ok i = case i of
      ILoadLocal k -> k < n
      _ -> True

classifyBody :: Code -> BodyClass
classifyBody c =
  let is = codeInstrList c
      n = length is
  in if n < 2
       then Complex
       else if not (isReturnInstr (last is))
              then Complex
              else
                let body = init is
                in if null body
                     then Complex
                     else case body of
                            [p] | isValuePush p -> TrivialValue p
                            _ | isStraightLine body -> StraightLine body
                              | otherwise -> Complex

trivialValueOf :: Code -> Maybe Instr
trivialValueOf c = case classifyBody c of
  TrivialValue p -> Just p
  _ -> Nothing

straightLineBodyOf :: Code -> Maybe [Instr]
straightLineBodyOf c = case classifyBody c of
  StraightLine body -> Just body
  _ -> Nothing

codeIsTrivial :: Code -> Bool
codeIsTrivial c = case classifyBody c of
  TrivialValue _ -> True
  _ -> False

codeIsConstant :: Code -> Bool
codeIsConstant c = case classifyBody c of
  TrivialValue p -> isConstantPush p
  _ -> False

codeIsIdentity :: Code -> Bool
codeIsIdentity c = case classifyBody c of
  TrivialValue (ILoadLocal 0) -> True
  StraightLine body -> isIdentityBody body
  _ -> False

codeIsStraight :: Code -> Bool
codeIsStraight c = case classifyBody c of
  StraightLine _ -> True
  _ -> False

codeIsComplex :: Code -> Bool
codeIsComplex c = case classifyBody c of
  Complex -> True
  _ -> False

isLeafCode :: Code -> Bool
isLeafCode c = not (bodyHasCall (codeInstrList c))

argFetchPlan :: Int -> Int -> Maybe [Instr]
argFetchPlan n k
  | k < 0 || k >= n = Nothing
  | k == n - 1 = Just []
  | otherwise = Nothing

argFetchCost :: Int -> Int -> Maybe Int
argFetchCost n k = case argFetchPlan n k of
  Nothing -> Nothing
  Just plan -> Just (length plan)

canPassThrough :: [Instr] -> Int -> Bool
canPassThrough body n = case body of
  [ILoadLocal 0] -> n == 1
  _ -> False

simulateInline :: Int -> [Instr] -> Maybe [Instr]
simulateInline n body
  | n < 1 = Nothing
  | not (isStraightLine body) = Nothing
  | not (bodyLocalsBounded body n) = Nothing
  | canPassThrough body n = Just []
  | otherwise = Nothing

simulateInlineArity :: Int -> Code -> Maybe [Instr]
simulateInlineArity n c = simulateInline n (stripReturn (codeInstrList c))

stripReturn :: [Instr] -> [Instr]
stripReturn is = case reverse is of
  (IReturn : rest) -> reverse rest
  _ -> is

straightReplacement :: Int -> [Instr] -> Maybe [Instr]
straightReplacement n body = simulateInline n body

inlineableCallee :: InlineEnv -> Map.Map Int [Int] -> Int -> Maybe Code
inlineableCallee env cg idx
  | Map.notMember idx (ieCodes env) = Nothing
  | otherwise = case Map.lookup idx (ieCodes env) of
      Nothing -> Nothing
      Just c
        | not (isSmallCode env c) -> Nothing
        | isRecursiveInGraph cg idx -> Nothing
        | otherwise -> Just c

trivialZeroInline :: InlineEnv -> Map.Map Int [Int] -> Int -> Maybe (Int, [Instr])
trivialZeroInline env cg idx =
  case inlineableCallee env cg idx of
    Nothing -> Nothing
    Just c -> case classifyBody c of
      TrivialValue p | isConstantPush p -> Just (2, [p])
      _ -> Nothing

straightOneInline :: InlineEnv -> Map.Map Int [Int] -> Int -> Instr -> Maybe (Int, [Instr])
straightOneInline env cg idx arg
  | not (isPurePushInstr arg) = Nothing
  | otherwise = case inlineableCallee env cg idx of
      Nothing -> Nothing
      Just c -> case classifyBody c of
        TrivialValue (ILoadLocal 0) -> Just (3, [arg])
        StraightLine body
          | isIdentityBody body ->
              case simulateInline 1 body of
                Just _ -> Just (3, [arg])
                Nothing -> Nothing
        _ -> Nothing

tryInlineAt :: InlineEnv -> Map.Map Int [Int] -> [Instr] -> Maybe (Int, [Instr])
tryInlineAt env cg ins = case ins of
  (IPushFunc idx : ICall 0 : _) -> trivialZeroInline env cg idx
  (IPushClosure idx 0 : ICall 0 : _) -> trivialZeroInline env cg idx
  (IPushFunc idx : arg : ICall 1 : _) -> straightOneInline env cg idx arg
  (IPushClosure idx 0 : arg : ICall 1 : _) -> straightOneInline env cg idx arg
  _ -> Nothing

decideInlineAt :: InlineEnv -> Map.Map Int [Int] -> [Instr] -> InlineOutcome
decideInlineAt env cg ins = case tryInlineAt env cg ins of
  Just (_, repl) -> InlineWith repl
  Nothing -> SkipInline

inlineableSite :: InlineEnv -> Map.Map Int [Int] -> CallSite -> Bool
inlineableSite env cg cs = case csCallee cs of
  Nothing -> False
  Just idx -> case inlineableCallee env cg idx of
    Nothing -> False
    Just c -> case (classifyBody c, csArity cs) of
      (TrivialValue p, 0) | isConstantPush p -> True
      (TrivialValue (ILoadLocal 0), 1) -> True
      (StraightLine body, 1) | isIdentityBody body -> True
      _ -> False

countInlineCandidates :: InlineEnv -> [Instr] -> Int
countInlineCandidates env is =
  length (filter (inlineableSite env (buildCallGraph env)) (findCallSites is))

countCallSites :: [Instr] -> Int
countCallSites is = length (findCallSites is)

inlineSummary :: InlineEnv -> [Instr] -> (Int, Int)
inlineSummary env is =
  let sites = findCallSites is
      cg = buildCallGraph env
  in (length sites, length (filter (inlineableSite env cg) sites))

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

isDictInstr :: Instr -> Bool
isDictInstr i = case i of
  IMakeDict _ -> True
  _ -> False

isWriteInstr :: Instr -> Bool
isWriteInstr i = case i of
  IWrite _ -> True
  IWrite0 _ -> True
  _ -> False

isMethodInstr :: Instr -> Bool
isMethodInstr i = case i of
  IMethod _ _ -> True
  _ -> False

isRangeInstr :: Instr -> Bool
isRangeInstr i = case i of
  IRange _ -> True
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

isBuiltinRef :: Instr -> Bool
isBuiltinRef i = case i of
  IPushBuiltin _ -> True
  _ -> False

isFuncRef :: Instr -> Bool
isFuncRef i = case i of
  IPushFunc _ -> True
  IPushClosure _ _ -> True
  _ -> False

closureCaptureCount :: Instr -> Maybe Int
closureCaptureCount i = case i of
  IPushClosure _ n -> Just n
  _ -> Nothing

funcRefIndex :: Instr -> Maybe Int
funcRefIndex i = case i of
  IPushFunc idx -> Just idx
  IPushClosure idx _ -> Just idx
  IPushBuiltin idx -> Just idx
  _ -> Nothing

data CodeProfile = CodeProfile
  { cpSize :: Int
  , cpArity :: Int
  , cpLocals :: Int
  , cpCaptures :: Int
  , cpTrivial :: Bool
  , cpConstant :: Bool
  , cpIdentity :: Bool
  , cpStraight :: Bool
  , cpLeaf :: Bool
  , cpRecursive :: Bool
  }

codeProfile :: InlineEnv -> Map.Map Int [Int] -> Int -> Code -> CodeProfile
codeProfile env cg idx c = CodeProfile
  { cpSize = codeSize c
  , cpArity = codeArityOf c
  , cpLocals = codeLocalsOf c
  , cpCaptures = codeCapturesOf c
  , cpTrivial = codeIsTrivial c
  , cpConstant = codeIsConstant c
  , cpIdentity = codeIsIdentity c
  , cpStraight = codeIsStraight c
  , cpLeaf = isLeafCode c
  , cpRecursive = isRecursiveInGraph cg idx
  }

isProfileInlineable :: CodeProfile -> Bool
isProfileInlineable p = cpTrivial p || cpStraight p

isProfileSafe :: CodeProfile -> Bool
isProfileSafe p = not (cpRecursive p) && cpSize p <= 12

inlineEnvToList :: InlineEnv -> [(Int, Code)]
inlineEnvToList env = Map.toList (ieCodes env)

mergeInlineEnvs :: [InlineEnv] -> InlineEnv
mergeInlineEnvs envs = foldl' merge emptyInlineEnv envs
  where
    merge acc e = addCodes acc (ieCodes e)

countByArity :: [CallSite] -> Map.Map Int Int
countByArity = foldl' bump Map.empty
  where
    bump m cs = Map.insertWith (+) (csArity cs) 1 m

calleeHistogram :: [Instr] -> Map.Map Int Int
calleeHistogram is = foldl' bump Map.empty (findCallSites is)
  where
    bump m cs = case csCallee cs of
      Nothing -> m
      Just idx -> Map.insertWith (+) idx 1 m

maxCallees :: Map.Map Int [Int] -> Int
maxCallees cg = go 0 (Map.elems cg)
  where
    go acc [] = acc
    go acc (vs : rest) = go (max acc (length vs)) rest

hasSelfEdge :: Map.Map Int [Int] -> Int -> Bool
hasSelfEdge cg idx = idx `elem` (calleesOf cg idx)

nodesWithSelfEdges :: Map.Map Int [Int] -> [Int]
nodesWithSelfEdges cg = filter (\i -> hasSelfEdge cg i) (Map.keys cg)

inlineStep :: InlineEnv -> Map.Map Int [Int] -> Int -> [Instr] -> [Instr]
inlineStep env cg budget ins = case ins of
  [] -> []
  (a : rest)
    | budget <= 0 -> a : inlineStep env cg budget rest
    | otherwise ->
        case tryInlineAt env cg ins of
          Just (consumed, repl) -> repl ++ inlineStep env cg (budget - 1) (drop consumed ins)
          Nothing -> a : inlineStep env cg budget rest

inlinePass :: InlineEnv -> [Instr] -> [Instr]
inlinePass env is = inlineStep env (buildCallGraph env) (ieMaxCalls env) is
