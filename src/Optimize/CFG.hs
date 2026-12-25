module Optimize.CFG
  ( CFG (..)
  , Block (..)
  , buildCFG
  , labelPositions
  , blockAt
  , blockContaining
  , successorsOf
  , predecessorsOf
  , entryBlock
  , exitBlocks
  , isEntry
  , isExit
  , computeDoms
  , idomOf
  , domTreeChildren
  , dominatorFrontier
  , backEdges
  , naturalLoop
  , loopNesting
  , loopBodyBlocks
  , loopBodyInstructions
  , isLoopHeader
  , reachableFromEntry
  , dominates
  , strictlyDominates
  , hottestBlock
  , BlockProfile (..)
  , profileBlocks
  ) where

import VM.VM
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.List (foldl', sortOn, nub)
import Data.Maybe (fromMaybe)

data Block = Block
  { blockId :: !Int
  , blockStart :: !Int
  , blockEnd :: !Int
  , blockInstrs :: [Instr]
  , blockLabel :: Maybe Int
  } deriving (Show, Eq)

data CFG = CFG
  { cfgInstrs :: [Instr]
  , cfgBlocks :: [Block]
  , cfgEntry :: Int
  , cfgExit :: [Int]
  , cfgSucc :: Map.Map Int [Int]
  , cfgPred :: Map.Map Int [Int]
  , cfgLabelPos :: Map.Map Int Int
  } deriving (Show)

data BlockProfile = BlockProfile
  { bpBlock :: Int
  , bpExecCount :: Int64
  , bpInstrCount :: Int
  } deriving (Show, Eq)

labelPositions :: [Instr] -> Map.Map Int Int
labelPositions instrs = go 0 Map.empty instrs
  where
    go _ acc [] = acc
    go i acc (instr : rest) = case instr of
      ILabel l -> go (i + 1) (Map.insert l i acc) rest
      _ -> go (i + 1) acc rest

terminatorAt :: [Instr] -> Int -> Maybe Instr
terminatorAt instrs i
  | i >= 0 && i < length instrs = Just (instrs !! i)
  | otherwise = Nothing

isTerminatorInstr :: Instr -> Bool
isTerminatorInstr instr = case instr of
  IReturn -> True
  IFail _ -> True
  IJump _ -> True
  ITailCall _ -> True
  _ -> False

isLabelInstr :: Instr -> Bool
isLabelInstr (ILabel _) = True
isLabelInstr _ = False

jumpTargetOf :: Instr -> Maybe Int
jumpTargetOf instr = case instr of
  IJump l -> Just l
  IJumpIfFalse l -> Just l
  IJumpIfTrue l -> Just l
  _ -> Nothing

buildCFG :: [Instr] -> CFG
buildCFG instrs
  | null instrs = emptyCFG
  | otherwise =
      let n = length instrs
          lpos = labelPositions instrs
          leaderPos = Set.fromList (0 : leaderIndices instrs lpos n)
          starts = Set.toList (Set.filter (<= n - 1) leaderPos)
          bounds = toBounds starts n
          blocks = zipWith (makeBlock instrs) bounds [0 ..]
          idToBlock = Map.fromList [(blockId b, b) | b <- blocks]
          succMap = Map.fromList [(blockId b, successorsOfBlock instrs lpos idToBlock b) | b <- blocks]
          predMap = invert succMap
          exits = [blockId b | b <- blocks, null (fromMaybe [] (Map.lookup (blockId b) succMap))]
      in CFG
         { cfgInstrs = instrs
         , cfgBlocks = blocks
         , cfgEntry = 0
         , cfgExit = exits
         , cfgSucc = succMap
         , cfgPred = predMap
         , cfgLabelPos = lpos
         }
  where
    emptyCFG = CFG [] [] 0 [] Map.empty Map.empty Map.empty

leaderIndices :: [Instr] -> Map.Map Int Int -> Int -> [Int]
leaderIndices instrs lpos n = concat
  [ [i | (i, instr) <- zip [0 ..] instrs, isLabelInstr instr ]
  , [ i + 1 | (i, instr) <- zip [0 ..] instrs, isTerminatorInstr instr, i + 1 < n ]
  , [ fromMaybe (-1) (Map.lookup l lpos)
    | instr <- instrs
    , Just l <- [jumpTargetOf instr]
    , Map.member l lpos
    ]
  ]

toBounds :: [Int] -> Int -> [(Int, Int)]
toBounds [] _ = []
toBounds (s : ss) n
  | s >= n = []
  | otherwise =
      let e = case ss of
                (s' : _) -> s' - 1
                [] -> n - 1
      in (s, max s e) : toBounds ss n

makeBlock :: [Instr] -> (Int, Int) -> Int -> Block
makeBlock instrs (start, end) idx = Block
  { blockId = idx
  , blockStart = start
  , blockEnd = end
  , blockInstrs = take (end - start + 1) (drop start instrs)
  , blockLabel = labelAt instrs start
  }

labelAt :: [Instr] -> Int -> Maybe Int
labelAt instrs i
  | i >= 0 && i < length instrs = case instrs !! i of
      ILabel l -> Just l
      _ -> Nothing
  | otherwise = Nothing

successorsOfBlock :: [Instr] -> Map.Map Int Int -> Map.Map Int Block -> Block -> [Int]
successorsOfBlock instrs lpos idToBlock block =
  case lastInstr of
    Just (IJump l) -> [blockForLabel l]
    Just (IJumpIfFalse l) -> [blockForLabel l, fallthrough]
    Just (IJumpIfTrue l) -> [blockForLabel l, fallthrough]
    Just IReturn -> []
    Just (IFail _) -> []
    Just (ITailCall _) -> []
    _ -> [fallthrough]
  where
    lastInstr = case blockInstrs block of
                  [] -> Nothing
                  xs -> Just (last xs)
    fallthrough = blockIdOfPos (blockEnd block + 1)
    blockForLabel l = case Map.lookup l lpos of
                        Just p -> blockIdOfPos p
                        Nothing -> blockIdOfPos (blockEnd block + 1)
    blockIdOfPos p = case Map.lookup p posToId of
                       Just bid -> bid
                       Nothing -> blockId block
    posToId = Map.fromList [(blockStart b, blockId b) | b <- Map.elems idToBlock]

invert :: Map.Map Int [Int] -> Map.Map Int [Int]
invert m = foldl' add Map.empty (Map.toList m)
  where
    add acc (from, tos) = foldl' (\a to -> Map.insertWith (++) to [from] a) acc tos

blockAt :: CFG -> Int -> Maybe Block
blockAt cfg idx = case filter ((== idx) . blockId) (cfgBlocks cfg) of
  (b : _) -> Just b
  [] -> Nothing

blockContaining :: CFG -> Int -> Maybe Block
blockContaining cfg pos = case filter (\b -> blockStart b <= pos && pos <= blockEnd b) (cfgBlocks cfg) of
  (b : _) -> Just b
  [] -> Nothing

successorsOf :: CFG -> Int -> [Int]
successorsOf cfg b = nub (fromMaybe [] (Map.lookup b (cfgSucc cfg)))

predecessorsOf :: CFG -> Int -> [Int]
predecessorsOf cfg b = nub (fromMaybe [] (Map.lookup b (cfgPred cfg)))

entryBlock :: CFG -> Int
entryBlock cfg = cfgEntry cfg

exitBlocks :: CFG -> [Int]
exitBlocks cfg = cfgExit cfg

isEntry :: CFG -> Int -> Bool
isEntry cfg b = b == cfgEntry cfg

isExit :: CFG -> Int -> Bool
isExit cfg b = b `elem` cfgExit cfg

allBlockIds :: CFG -> [Int]
allBlockIds cfg = [blockId b | b <- cfgBlocks cfg]

computeDoms :: CFG -> Map.Map Int (Set.Set Int)
computeDoms cfg = iterateToFixpoint nodes initial
  where
    nodes = allBlockIds cfg
    initial = Map.fromList [(n, if n == cfgEntry cfg then Set.singleton n else Set.empty) | n <- nodes]
    iterateToFixpoint ns doms =
      let doms' = refine ns doms
      in if doms' == doms then doms' else iterateToFixpoint ns doms'
    refine ns doms = foldl' (\a n -> refineNode ns doms a n) doms nodes
    refineNode ns doms acc n =
      let preds = predecessorsOf cfg n
          intersected = case preds of
                          [] -> Set.singleton n
                          (p : ps) -> foldl' (\a' q -> a' `Set.intersection` domsAt q) (domsAt p) ps
          domsAt q = fromMaybe Set.empty (Map.lookup q doms)
          result = case Set.toList intersected of
                     [] -> Set.singleton n
                     _ -> Set.insert n intersected
      in Map.insert n result acc

idomOf :: Map.Map Int (Set.Set Int) -> Int -> Maybe Int
idomOf doms n =
  let d = fromMaybe Set.empty (Map.lookup n doms)
      candidates = Set.toList (Set.delete n d)
  in case candidates of
       [only] -> Just only
       _ -> Nothing

domTreeChildren :: CFG -> Map.Map Int (Set.Set Int) -> Map.Map Int [Int]
domTreeChildren cfg doms =
  Map.fromList [(n, [c | c <- nodes, idomOf doms c == Just n]) | n <- nodes]
  where
    nodes = allBlockIds cfg

dominatorFrontier :: CFG -> Map.Map Int (Set.Set Int) -> Map.Map Int (Set.Set Int)
dominatorFrontier cfg doms = Map.fromList [(n, frontierFor n) | n <- nodes]
  where
    nodes = allBlockIds cfg
    frontierFor n =
      let succs = successorsOf cfg n
          ancestorSet s = Set.delete s (fromMaybe Set.empty (Map.lookup s doms))
          computed = foldl' step Set.empty succs
          step a s = a `Set.union` foldl' Set.union Set.empty (map ancestorSet (successorsOf cfg s))
      in Set.delete n computed

backEdges :: CFG -> [(Int, Int)]
backEdges cfg =
  [ (n, h) | n <- nodes, h <- successorsOf cfg n, h `Set.member` domsAt n, n /= h ]
  where
    nodes = allBlockIds cfg
    doms = computeDoms cfg
    domsAt n = fromMaybe Set.empty (Map.lookup n doms)

naturalLoop :: CFG -> (Int, Int) -> Set.Set Int
naturalLoop cfg (n, h) = grow (Set.singleton h) [h]
  where
    doms = computeDoms cfg
    domsAt p = fromMaybe Set.empty (Map.lookup p doms)
    grow visited [] = visited
    grow visited (b : rest) =
      let preds = predecessorsOf cfg b
          fresh = [p | p <- preds, not (Set.member p visited), reachesHeader p]
          visited' = foldl' (flip Set.insert) visited fresh
      in grow visited' (rest ++ fresh)
    reachesHeader p = h `Set.member` domsAt p || p == h || p == n

loopNesting :: CFG -> [Set.Set Int]
loopNesting cfg = sortOn (negate . Set.size) (map (naturalLoop cfg) (backEdges cfg))

loopBodyBlocks :: CFG -> Set.Set Int -> [Int]
loopBodyBlocks cfg loop = Set.toList loop

loopBodyInstructions :: CFG -> Set.Set Int -> [Instr]
loopBodyInstructions cfg loop =
  concat [ blockInstrs b | b <- cfgBlocks cfg, blockId b `Set.member` loop ]

isLoopHeader :: CFG -> Int -> Bool
isLoopHeader cfg n = any (\(_, h) -> h == n) (backEdges cfg)

reachableFromEntry :: CFG -> Set.Set Int
reachableFromEntry cfg = grow (Set.singleton (cfgEntry cfg)) [cfgEntry cfg]
  where
    grow visited [] = visited
    grow visited (b : rest) =
      let fresh = [s | s <- successorsOf cfg b, not (Set.member s visited)]
          visited' = foldl' (flip Set.insert) visited fresh
      in grow visited' (rest ++ fresh)

dominates :: Map.Map Int (Set.Set Int) -> Int -> Int -> Bool
dominates doms a b = b `Set.member` fromMaybe Set.empty (Map.lookup a doms)

strictlyDominates :: Map.Map Int (Set.Set Int) -> Int -> Int -> Bool
strictlyDominates doms a b = a /= b && dominates doms a b

profileBlocks :: CFG -> Map.Map Int Int64 -> [BlockProfile]
profileBlocks cfg execCounts =
  [ BlockProfile (blockId b) (fromMaybe 0 (Map.lookup (blockId b) execCounts)) (length (blockInstrs b))
  | b <- cfgBlocks cfg
  ]

hottestBlock :: [BlockProfile] -> Maybe Int
hottestBlock profiles = case sortOn (negate . bpExecCount) profiles of
  (p : _) | bpExecCount p > 0 -> Just (bpBlock p)
  _ -> Nothing
