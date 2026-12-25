module Optimize.Branch (branchPass) where

import VM.VM
import Data.Int (Int64)
import qualified Data.Map as Map
import Data.List (foldl')

brMaxRounds :: Int
brMaxRounds = 6

data BrBlockKind
  = BrSeq
  | BrCond
  | BrUncond
  | BrTerm
  | BrEmpty
  deriving (Show, Eq, Ord)

data BrBlock = BrBlock
  { brBlockId :: Int
  , brBlockLabel :: Maybe Int
  , brBlockStart :: Int64
  , brBlockInstrs :: [Instr]
  , brBlockKind :: BrBlockKind
  } deriving (Show)

data BrEdge = BrEdge
  { brEdgeFrom :: Int64
  , brEdgeTo :: Int64
  , brEdgeCond :: Bool
  } deriving (Show, Eq)

brIsLabelDef :: Instr -> Bool
brIsLabelDef (ILabel _) = True
brIsLabelDef _ = False

brIsJump :: Instr -> Bool
brIsJump (IJump _) = True
brIsJump _ = False

brIsCondJump :: Instr -> Bool
brIsCondJump (IJumpIfFalse _) = True
brIsCondJump (IJumpIfTrue _) = True
brIsCondJump _ = False

brIsReturnLike :: Instr -> Bool
brIsReturnLike IReturn = True
brIsReturnLike (ITailCall _) = True
brIsReturnLike (IFail _) = True
brIsReturnLike _ = False

brIsTransfer :: Instr -> Bool
brIsTransfer i = brIsJump i || brIsCondJump i || brIsReturnLike i

brIsControlFlow :: Instr -> Bool
brIsControlFlow i = brIsTransfer i || brIsLabelDef i

brIsFallthroughInstr :: Instr -> Bool
brIsFallthroughInstr i = not (brIsTransfer i)

brFallthroughPrefix :: [Instr] -> Bool
brFallthroughPrefix = all brIsFallthroughInstr

brTargetOf :: Instr -> Maybe Int
brTargetOf (IJump l) = Just l
brTargetOf (IJumpIfFalse l) = Just l
brTargetOf (IJumpIfTrue l) = Just l
brTargetOf _ = Nothing

brLabelOf :: Instr -> Maybe Int
brLabelOf (ILabel l) = Just l
brLabelOf _ = Nothing

brIsUncondTarget :: Instr -> Maybe Int
brIsUncondTarget (IJump l) = Just l
brIsUncondTarget _ = Nothing

brCondTargetOf :: Instr -> Maybe Int
brCondTargetOf (IJumpIfFalse l) = Just l
brCondTargetOf (IJumpIfTrue l) = Just l
brCondTargetOf _ = Nothing

brStackDelta :: Instr -> Int
brStackDelta (IPushInt _) = 1
brStackDelta (IPushFloat _) = 1
brStackDelta (IPushStr _) = 1
brStackDelta (IPushSym _) = 1
brStackDelta (IPushBool _) = 1
brStackDelta IPushNil = 1
brStackDelta (ILoadLocal _) = 1
brStackDelta (ILoadLocalRef _) = 1
brStackDelta (ILoadCapture _) = 1
brStackDelta (ILoadCaptureRef _) = 1
brStackDelta (ILoadGlobal _) = 1
brStackDelta (IPushFunc _) = 1
brStackDelta (IPushBuiltin _) = 1
brStackDelta (IPushClosure _ _) = 1
brStackDelta (IStoreLocal _) = -1
brStackDelta (IStoreCapture _) = -1
brStackDelta (IStoreGlobal _) = -1
brStackDelta IPop = -1
brStackDelta IDup = 1
brStackDelta ISwap = 0
brStackDelta (IAdd) = -1
brStackDelta (ISub) = -1
brStackDelta (IMul) = -1
brStackDelta (IDiv) = -1
brStackDelta (IMod) = -1
brStackDelta (IPow) = -1
brStackDelta (IConcat) = -1
brStackDelta (ICons) = -1
brStackDelta INeg = 0
brStackDelta INot = 0
brStackDelta IEq = -1
brStackDelta INe = -1
brStackDelta ILt = -1
brStackDelta IGt = -1
brStackDelta ILe = -1
brStackDelta IGe = -1
brStackDelta (IMakeList n) = 1 - n
brStackDelta (IMakeDict n) = 1 - 2 * n
brStackDelta IIndex = -1
brStackDelta IStoreIndex = -2
brStackDelta IHead = 0
brStackDelta ITail = 0
brStackDelta ILength = 0
brStackDelta IReverseList = 0
brStackDelta IToS = 0
brStackDelta (IWrite _) = 0
brStackDelta (IWrite0 _) = 0
brStackDelta (IMethod _ _) = 0
brStackDelta (IRange _) = 1
brStackDelta (IBoxLocal _) = 1
brStackDelta (IMakeCellLocal _) = 1
brStackDelta (IPrependLocal _) = 1
brStackDelta (IListLenEq _) = 0
brStackDelta (IListLenAtLeast _) = 0
brStackDelta (ISliceFrom _) = 0
brStackDelta IIsNonEmpty = 1
brStackDelta (IFail _) = 0
brStackDelta IDeref = 1
brStackDelta _ = 0

brInstrDelta :: [Instr] -> Int
brInstrDelta = foldl' (\acc i -> acc + brStackDelta i) 0

brBlockDelta :: BrBlock -> Int
brBlockDelta = brInstrDelta . brBlockInstrs

brIsPureInstr :: Instr -> Bool
brIsPureInstr (IPushInt _) = True
brIsPureInstr (IPushFloat _) = True
brIsPureInstr (IPushStr _) = True
brIsPureInstr (IPushSym _) = True
brIsPureInstr (IPushBool _) = True
brIsPureInstr IPushNil = True
brIsPureInstr (ILoadLocal _) = True
brIsPureInstr (ILoadLocalRef _) = True
brIsPureInstr (ILoadCapture _) = True
brIsPureInstr (ILoadCaptureRef _) = True
brIsPureInstr (ILoadGlobal _) = True
brIsPureInstr (IPushFunc _) = True
brIsPureInstr (IPushBuiltin _) = True
brIsPureInstr (IPushClosure _ _) = True
brIsPureInstr INeg = True
brIsPureInstr INot = True
brIsPureInstr IEq = True
brIsPureInstr INe = True
brIsPureInstr ILt = True
brIsPureInstr IGt = True
brIsPureInstr ILe = True
brIsPureInstr IGe = True
brIsPureInstr ILength = True
brIsPureInstr IToS = True
brIsPureInstr IIsNonEmpty = True
brIsPureInstr IDeref = True
brIsPureInstr IDup = True
brIsPureInstr ISwap = True
brIsPureInstr (ILabel _) = True
brIsPureInstr _ = False

brIsSideEffecting :: Instr -> Bool
brIsSideEffecting = not . brIsPureInstr

brBlockPurity :: BrBlock -> Bool
brBlockPurity b = all brIsPureInstr (brBlockInstrs b)

brCountLabelRefs :: [Instr] -> Map.Map Int Int
brCountLabelRefs = foldl' step Map.empty
  where
    step m i = case brTargetOf i of
      Just l -> Map.insertWith (+) l (1 :: Int) m
      Nothing -> m

brJumpOnlyRefs :: [Instr] -> Map.Map Int Int
brJumpOnlyRefs = foldl' step Map.empty
  where
    step m (IJump l) = Map.insertWith (+) l (1 :: Int) m
    step m _ = m

brCondJumpOnlyRefs :: [Instr] -> Map.Map Int Int
brCondJumpOnlyRefs = foldl' step Map.empty
  where
    step m i = case brCondTargetOf i of
      Just l -> Map.insertWith (+) l (1 :: Int) m
      Nothing -> m

brCollectLabelDefs :: [Instr] -> [Int]
brCollectLabelDefs = foldr step []
  where
    step i acc = case brLabelOf i of
      Just l -> l : acc
      Nothing -> acc

brLabelDefCounts :: [Instr] -> Map.Map Int Int
brLabelDefCounts = foldl' step Map.empty
  where
    step m (ILabel l) = Map.insertWith (+) l (1 :: Int) m
    step m _ = m

brDuplicateLabelDefs :: [Instr] -> [Int]
brDuplicateLabelDefs prog =
  [ l | (l, c) <- Map.toList (brLabelDefCounts prog), c > (1 :: Int) ]

brUndefinedLabelRefs :: [Instr] -> [Int]
brUndefinedLabelRefs prog =
  filter (`notElem` brCollectLabelDefs prog) (Map.keys (brCountLabelRefs prog))

brReferencedLabels :: [Instr] -> [Int]
brReferencedLabels = Map.keys . brCountLabelRefs

brUnreferencedLabelDefs :: [Instr] -> [Int]
brUnreferencedLabelDefs prog =
  filter (`notElem` brReferencedLabels prog) (brCollectLabelDefs prog)

brRefHistogram :: [Instr] -> [(Int, Int)]
brRefHistogram = Map.toList . brCountLabelRefs

brLabelPositions :: [Instr] -> [Int]
brLabelPositions prog =
  [ i | (i, ins) <- zip [0 ..] prog, brIsLabelDef ins ]

brJumpPositions :: [Instr] -> [Int]
brJumpPositions prog =
  [ i | (i, ins) <- zip [0 ..] prog, brIsTransfer ins ]

brMaxLabel :: [Instr] -> Maybe Int
brMaxLabel prog = case brCollectLabelDefs prog of
  [] -> Nothing
  ls -> Just (maximum ls)

brMinLabel :: [Instr] -> Maybe Int
brMinLabel prog = case brCollectLabelDefs prog of
  [] -> Nothing
  ls -> Just (minimum ls)

brLabelSpan :: [Instr] -> Maybe (Int, Int)
brLabelSpan prog = do
  lo <- brMinLabel prog
  hi <- brMaxLabel prog
  Just (lo, hi)

brInstrsEqual :: Instr -> Instr -> Bool
brInstrsEqual a b = show a == show b

brInstrEqual :: Instr -> Instr -> Bool
brInstrEqual a b = a == b

brInstrListEqual :: [Instr] -> [Instr] -> Bool
brInstrListEqual a b =
  length a == length b && and (zipWith brInstrEqual a b)

brRawSplit :: [Instr] -> Maybe Int -> [Instr] -> [BrBlock] -> [BrBlock]
brRawSplit [] pend cur acc = brPrepend acc pend cur
brRawSplit (i : is) pend cur acc
  | brIsLabelDef i =
      brRawSplit is (brLabelOf i) [i] (brPrepend acc pend cur)
  | brIsTransfer i =
      let acc' = brPrepend acc pend cur
          acc'' = brMakeBlock pend (cur ++ [i]) : acc'
      in brRawSplit is Nothing [] acc''
  | otherwise =
      brRawSplit is pend (cur ++ [i]) acc

brPrepend :: [BrBlock] -> Maybe Int -> [Instr] -> [BrBlock]
brPrepend acc _ [] = acc
brPrepend acc pend cur = brMakeBlock pend cur : acc

brMakeBlock :: Maybe Int -> [Instr] -> BrBlock
brMakeBlock pend cur = BrBlock 0 pend 0 cur (brClassifyKind cur)

brClassifyKind :: [Instr] -> BrBlockKind
brClassifyKind [] = BrEmpty
brClassifyKind ins
  | brIsJump (last ins) = BrUncond
  | brIsCondJump (last ins) = BrCond
  | brIsReturnLike (last ins) = BrTerm
  | otherwise = BrSeq

brSplitBlocks :: [Instr] -> [BrBlock]
brSplitBlocks instrs =
  brNumber (0 :: Int) (0 :: Int64) (reverse (brRawSplit instrs Nothing [] []))
  where
    brNumber _ _ [] = []
    brNumber idx off (b : bs) =
      b { brBlockId = idx, brBlockStart = off }
        : brNumber (idx + 1) (off + fromIntegral (length (brBlockInstrs b))) bs

brBlocksToInstrs :: [BrBlock] -> [Instr]
brBlocksToInstrs = concatMap brBlockInstrs

brRoundTripOk :: [Instr] -> Bool
brRoundTripOk prog = brInstrListEqual prog (brBlocksToInstrs (brSplitBlocks prog))

brLabelMap :: [BrBlock] -> Map.Map Int Int
brLabelMap blocks =
  Map.fromList [ (l, brBlockId b) | b <- blocks, Just l <- [brBlockLabel b] ]

brBlockIds :: [BrBlock] -> [Int]
brBlockIds = map brBlockId

brEntryBlock :: [BrBlock] -> Maybe BrBlock
brEntryBlock [] = Nothing
brEntryBlock (b : _) = Just b

brBlockAt :: [BrBlock] -> Int -> Maybe BrBlock
brBlockAt blocks i = case filter ((== i) . brBlockId) blocks of
  (b : _) -> Just b
  [] -> Nothing

brIsFallthroughBlock :: BrBlock -> Bool
brIsFallthroughBlock b = case brBlockInstrs b of
  [] -> False
  ins -> not (brIsTransfer (last ins))

brBlockSuccessorLabels :: BrBlock -> [Int]
brBlockSuccessorLabels b =
  [ l | i <- brBlockInstrs b, Just l <- [brTargetOf i] ]

brBlockSuccessorIds :: [BrBlock] -> BrBlock -> [Int]
brBlockSuccessorIds blocks b =
  let n = length blocks
      lm = brLabelMap blocks
      ins = brBlockInstrs b
      lastI = last ins
      t = brTargetOf lastI
      jumpSucc = case t of
        Just l -> case Map.lookup l lm of
          Just i -> [i]
          Nothing -> []
        Nothing -> []
      fallSucc
        | (brIsCondJump lastI || not (brIsTransfer lastI))
        , brBlockId b + 1 < n = [brBlockId b + 1]
        | otherwise = []
  in if brIsCondJump lastI then jumpSucc ++ fallSucc else jumpSucc

brBuildCfg :: [BrBlock] -> Map.Map Int [Int]
brBuildCfg blocks =
  Map.fromList [ (brBlockId b, brBlockSuccessorIds blocks b) | b <- blocks ]

brBuildEdges :: [BrBlock] -> [BrEdge]
brBuildEdges blocks =
  let lm = brLabelMap blocks
  in [ BrEdge (fromIntegral (brBlockId b)) (fromIntegral i) (brIsCondJump (last (brBlockInstrs b)))
     | b <- blocks
     , Just l <- [brTargetOf (last (brBlockInstrs b))]
     , Just i <- [Map.lookup l lm] ]

brBuildFallEdges :: [BrBlock] -> [BrEdge]
brBuildFallEdges blocks =
  let n = length blocks
  in [ BrEdge (fromIntegral (brBlockId b)) (fromIntegral (brBlockId b + 1)) False
     | b <- blocks
     , brIsFallthroughBlock b
     , brBlockId b + 1 < n ]

brBuildAllEdges :: [BrBlock] -> [BrEdge]
brBuildAllEdges blocks = brBuildEdges blocks ++ brBuildFallEdges blocks

brReachable :: Map.Map Int [Int] -> Int -> [Int]
brReachable cfg start = go [start] []
  where
    go [] seen = seen
    go (x : xs) seen
      | x `elem` seen = go xs seen
      | otherwise = go (xs ++ maybe [] id (Map.lookup x cfg)) (x : seen)

brPredMap :: Map.Map Int [Int] -> Map.Map Int [Int]
brPredMap cfg = foldl' addSources Map.empty (Map.toList cfg)
  where
    addSources m (s, ds) = foldl' (addSource s) m ds
    addSource s m d = Map.insertWith (++) d [s] m

brInDegreeMap :: Map.Map Int [Int] -> Map.Map Int Int
brInDegreeMap cfg =
  foldl' countEdges zeroed (Map.toList cfg)
  where
    zeroed = Map.map (const (0 :: Int)) cfg
    countEdges m (_, ds) = foldl' bump m ds
    bump m d = Map.insertWith (+) d (1 :: Int) m

brTopoOrder :: Map.Map Int [Int] -> Maybe [Int]
brTopoOrder cfg0 = go (brInDegreeMap cfg0) [] (0 :: Int)
  where
    total = Map.size cfg0
    go indeg acc n
      | null ready = if n == total then Just (reverse acc) else Nothing
      | otherwise = go indeg2 (ready ++ acc) (n + length ready)
      where
        ready =
          [ k
          | k <- Map.keys indeg
          , Map.findWithDefault 0 k indeg == (0 :: Int)
          ]
        indeg1 = foldl' decSuccs indeg ready
        indeg2 = foldl' dropNode indeg1 ready
        decSuccs m v =
          foldl'
            (\m2 s -> Map.adjust (\x -> x - (1 :: Int)) s m2)
            m
            (maybe [] id (Map.lookup v cfg0))
        dropNode m v = Map.delete v m

brHasCycle :: Map.Map Int [Int] -> Bool
brHasCycle cfg = case brTopoOrder cfg of
  Just _ -> False
  Nothing -> True

brAcyclicBlockList :: [BrBlock] -> Bool
brAcyclicBlockList blocks = brHasCycle (brBuildCfg blocks)

brOutDegree :: Map.Map Int [Int] -> Int -> Int
brOutDegree cfg v = length (maybe [] id (Map.lookup v cfg))

brInDegree :: Map.Map Int Int -> Int -> Int
brInDegree indeg v = Map.findWithDefault 0 v indeg

brIsIsolatedNode :: Map.Map Int [Int] -> Map.Map Int Int -> Int -> Bool
brIsIsolatedNode cfg indeg v =
  brOutDegree cfg v == (0 :: Int) && brInDegree indeg v == (0 :: Int)

brUnreachableBlocks :: [BrBlock] -> [BrBlock]
brUnreachableBlocks blocks =
  case brEntryBlock blocks of
    Nothing -> blocks
    Just e ->
      let reach = brReachable (brBuildCfg blocks) (brBlockId e)
      in filter (\b -> brBlockId b `notElem` reach) blocks

brTerminalBlocks :: [BrBlock] -> [BrBlock]
brTerminalBlocks =
  filter (\b -> brBlockKind b == BrUncond || brBlockKind b == BrTerm)

brCondBlocks :: [BrBlock] -> [BrBlock]
brCondBlocks = filter ((== BrCond) . brBlockKind)

brSeqBlocks :: [BrBlock] -> [BrBlock]
brSeqBlocks = filter ((== BrSeq) . brBlockKind)

brKindHistogram :: [BrBlock] -> [(BrBlockKind, Int)]
brKindHistogram blocks =
  [ (k, length [ b | b <- blocks, brBlockKind b == k ])
  | k <- [BrSeq, BrCond, BrUncond, BrTerm, BrEmpty]
  ]

brBlockCount :: [BrBlock] -> Int
brBlockCount = length

brTotalInstrs :: [BrBlock] -> Int
brTotalInstrs = foldl' (\acc b -> acc + length (brBlockInstrs b)) 0

brJumpCount :: [Instr] -> Int
brJumpCount = foldl' (\acc i -> if brIsTransfer i then acc + 1 else acc) 0

brCondJumpCount :: [Instr] -> Int
brCondJumpCount = foldl' (\acc i -> if brIsCondJump i then acc + 1 else acc) 0

brUncondJumpCount :: [Instr] -> Int
brUncondJumpCount = foldl' (\acc i -> if brIsJump i then acc + 1 else acc) 0

brLabelCount :: [Instr] -> Int
brLabelCount = foldl' (\acc i -> if brIsLabelDef i then acc + 1 else acc) 0

brEdgeCount :: [BrEdge] -> Int
brEdgeCount = length

brCondEdgeCount :: [BrEdge] -> Int
brCondEdgeCount = foldl' (\acc e -> if brEdgeCond e then acc + 1 else acc) 0

brAvgOutDegree :: [BrBlock] -> Double
brAvgOutDegree blocks =
  let cfg = brBuildCfg blocks
      n = length blocks
  in if n == 0
       then 0
       else
         fromIntegral (foldl' (\acc b -> acc + brOutDegree cfg (brBlockId b)) 0 blocks)
           / fromIntegral n

brProgramStats :: [Instr] -> (Int, Int, Int, Int)
brProgramStats prog =
  let blocks = brSplitBlocks prog
      cfg = brBuildCfg blocks
  in ( length blocks
     , length prog
     , brJumpCount prog
     , case brEntryBlock blocks of
         Just e -> length (brReachable cfg (brBlockId e))
         Nothing -> 0
     )

brBlockSummary :: BrBlock -> (Int, Maybe Int, BrBlockKind, Int)
brBlockSummary b =
  ( brBlockId b
  , brBlockLabel b
  , brBlockKind b
  , length (brBlockInstrs b)
  )

brSummaries :: [BrBlock] -> [(Int, Maybe Int, BrBlockKind, Int)]
brSummaries = map brBlockSummary

brDropSoleRefJumpLabel :: [Instr] -> [Instr]
brDropSoleRefJumpLabel prog = go prog (brCountLabelRefs prog)
  where
    go [] _ = []
    go (IJump l : ILabel l' : rest) refs
      | l == l' && Map.findWithDefault 0 l refs == (1 :: Int) = go rest refs
    go (x : xs) refs = x : go xs refs

brDropOwnLabelJump :: [Instr] -> [Instr]
brDropOwnLabelJump = go
  where
    go [] = []
    go (x : ILabel l : rest)
      | brTargetOf x == Just l = ILabel l : go rest
    go (x : xs) = x : go xs

brDropCondToOwnLabel :: [Instr] -> [Instr]
brDropCondToOwnLabel = go
  where
    go [] = []
    go (x : ILabel l : rest)
      | brIsCondJump x
      , brTargetOf x == Just l = ILabel l : go rest
    go (x : xs) = x : go xs

brInvertNotJump :: [Instr] -> [Instr]
brInvertNotJump = go
  where
    go [] = []
    go (INot : IJumpIfFalse l : rest) = IJumpIfTrue l : go rest
    go (INot : IJumpIfTrue l : rest) = IJumpIfFalse l : go rest
    go (x : xs) = x : go xs

brRules :: [([Instr] -> [Instr])]
brRules =
  [ brDropSoleRefJumpLabel
  , brDropOwnLabelJump
  , brDropCondToOwnLabel
  , brInvertNotJump
  ]

brRuleNames :: [String]
brRuleNames =
  [ "soleRefJumpLabel"
  , "ownLabelJump"
  , "condToOwnLabel"
  , "notJumpInversion"
  ]

brRewritePass :: [Instr] -> [Instr]
brRewritePass prog = foldl' (\p f -> f p) prog brRules

brRewriteShrank :: [Instr] -> [Instr] -> Bool
brRewriteShrank a b = length b < length a

brIterate :: Int -> [Instr] -> [Instr]
brIterate rounds prog
  | rounds <= (0 :: Int) = prog
  | otherwise =
      let next = brRewritePass prog
      in if brInstrListEqual next prog then prog else brIterate (rounds - 1) next

brRoundsUsed :: [Instr] -> Int
brRoundsUsed prog = go (0 :: Int) prog
  where
    go n p
      | n >= brMaxRounds = n
      | otherwise =
          let next = brRewritePass p
          in if brInstrListEqual next p then n else go (n + 1) next

branchPass :: [Instr] -> [Instr]
branchPass prog = brIterate brMaxRounds prog

brSplitOnLabels :: [Instr] -> [[Instr]]
brSplitOnLabels prog = go prog [] []
  where
    go [] cur acc = reverse (brFlushSeg cur acc)
    go (i : is) cur acc
      | brIsLabelDef i = go is [i] (brFlushSeg cur acc)
      | otherwise = go is (i : cur) acc
    brFlushSeg [] acc = acc
    brFlushSeg cur acc = reverse cur : acc

brSegmentCount :: [Instr] -> Int
brSegmentCount = length . brSplitOnLabels

brIsWellFormedBranches :: [Instr] -> Bool
brIsWellFormedBranches prog = null (brUndefinedLabelRefs prog)

brHasSelfJump :: [Instr] -> Bool
brHasSelfJump (IJump l : ILabel l' : _)
  | l == l' = True
brHasSelfJump (_ : xs) = brHasSelfJump xs
brHasSelfJump [] = False

brJumpToNextInstr :: [Instr] -> Bool
brJumpToNextInstr (IJump _ : ILabel _ : _) = True
brJumpToNextInstr (_ : IJump _ : ILabel _ : _) = True
brJumpToNextInstr _ = False

brCondJumpToNextLabel :: [Instr] -> Bool
brCondJumpToNextLabel (IJumpIfFalse _ : ILabel _ : _) = True
brCondJumpToNextLabel (IJumpIfTrue _ : ILabel _ : _) = True
brCondJumpToNextLabel (_ : IJumpIfFalse _ : ILabel _ : _) = True
brCondJumpToNextLabel (_ : IJumpIfTrue _ : ILabel _ : _) = True
brCondJumpToNextLabel _ = False

brCountRedundantPatterns :: [Instr] -> Int
brCountRedundantPatterns prog =
  length [ () | (IJump l, ILabel l') <- zip prog (drop 1 prog), l == l' ]
    + length [ () | (IJumpIfFalse l, ILabel l') <- zip prog (drop 1 prog), l == l' ]
    + length [ () | (IJumpIfTrue l, ILabel l') <- zip prog (drop 1 prog), l == l' ]

brNotJumpPairs :: [Instr] -> Int
brNotJumpPairs prog =
  length [ () | (INot, IJumpIfFalse _) <- zip prog (drop 1 prog) ]
    + length [ () | (INot, IJumpIfTrue _) <- zip prog (drop 1 prog) ]

brSafeToInlineLabel :: BrBlock -> Bool
brSafeToInlineLabel b =
  brBlockKind b == BrSeq && brBlockPurity b && length (brBlockInstrs b) <= 4

brBlockEntryLabel :: BrBlock -> Maybe Int
brBlockEntryLabel = brBlockLabel

brBlockIsLeaf :: Map.Map Int [Int] -> BrBlock -> Bool
brBlockIsLeaf cfg b = brOutDegree cfg (brBlockId b) == (0 :: Int)

brNormalizeBlocks :: [BrBlock] -> [BrBlock]
brNormalizeBlocks blocks =
  [ b { brBlockKind = brClassifyKind (brBlockInstrs b) } | b <- blocks ]

brRebuildKinds :: [Instr] -> [BrBlock]
brRebuildKinds = brNormalizeBlocks . brSplitBlocks

brPredCount :: Map.Map Int [Int] -> Int -> Int
brPredCount pm v = length (maybe [] id (Map.lookup v pm))

brHasSinglePred :: Map.Map Int [Int] -> Int -> Bool
brHasSinglePred pm v = brPredCount pm v == (1 :: Int)

brChainBlocks :: [BrBlock] -> [[BrBlock]]
brChainBlocks = go
  where
    go [] = []
    go (b : bs) =
      let (chain, rest) = spanChain b bs
      in (b : chain) : go rest
    spanChain b [] = ([], [])
    spanChain b (x : xs)
      | brIsFallthroughBlock b && brBlockId x == brBlockId b + 1 =
          let (c, r) = spanChain x xs in (x : c, r)
      | otherwise = ([], x : xs)

brLongestChainLen :: [BrBlock] -> Int
brLongestChainLen blocks =
  case brChainBlocks blocks of
    [] -> 0
    cs -> maximum (map length cs)

brInstrAt :: [Instr] -> Int -> Maybe Instr
brInstrAt prog i
  | i < 0 = Nothing
  | otherwise = case drop i prog of
      (x : _) -> Just x
      [] -> Nothing

brWindowAt :: [Instr] -> Int -> Int -> [Instr]
brWindowAt prog start len = take len (drop start prog)

brReplaceWindow :: [Instr] -> Int -> Int -> [Instr] -> [Instr]
brReplaceWindow prog start oldLen repl =
  take start prog ++ repl ++ drop (start + oldLen) prog

brBlockRange :: BrBlock -> (Int64, Int64)
brBlockRange b =
  ( brBlockStart b
  , brBlockStart b + fromIntegral (length (brBlockInstrs b))
  )

brContainsLabel :: BrBlock -> Bool
brContainsLabel b = case brBlockLabel b of
  Nothing -> False
  Just _ -> True

brCountJumpsTo :: [Instr] -> Int -> Int
brCountJumpsTo prog l = Map.findWithDefault 0 l (brCountLabelRefs prog)

brJumpSpread :: [Instr] -> Int
brJumpSpread = length . Map.keys . brCountLabelRefs

brLabelCoverage :: [Instr] -> Double
brLabelCoverage prog =
  let defs = brCollectLabelDefs prog
      n = length defs
  in if n == (0 :: Int)
       then 0
       else
         fromIntegral (n - length (brUnreferencedLabelDefs prog))
           / fromIntegral n

brHasCondJumpPair :: [Instr] -> Bool
brHasCondJumpPair (IJumpIfFalse _ : IJumpIfTrue _ : _) = True
brHasCondJumpPair (IJumpIfTrue _ : IJumpIfFalse _ : _) = True
brHasCondJumpPair (_ : xs) = brHasCondJumpPair xs
brHasCondJumpPair [] = False

brNotFollowedByBranch :: [Instr] -> [Int]
brNotFollowedByBranch prog =
  [ i | (i, ins) <- zip [0 ..] prog, brIsUnaryBranchTarget ins ]
  where
    brIsUnaryBranchTarget INot = True
    brIsUnaryBranchTarget _ = False

brSuccessorLabelCount :: [BrBlock] -> Int
brSuccessorLabelCount blocks =
  foldl' (\acc b -> acc + length (brBlockSuccessorLabels b)) 0 blocks

brAvgBlockLen :: [BrBlock] -> Double
brAvgBlockLen blocks =
  let n = length blocks
  in if n == (0 :: Int)
       then 0
       else fromIntegral (brTotalInstrs blocks) / fromIntegral n

brLargestBlockLen :: [BrBlock] -> Int
brLargestBlockLen [] = 0
brLargestBlockLen blocks =
  maximum (map (\b -> length (brBlockInstrs b)) blocks)

brTerminalsPerBlock :: [BrBlock] -> Double
brTerminalsPerBlock blocks =
  let n = length blocks
  in if n == (0 :: Int)
       then 0
       else fromIntegral (length (brTerminalBlocks blocks)) / fromIntegral n
