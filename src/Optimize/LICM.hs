module Optimize.LICM
  ( licmPass
  , buildLoops
  , Loop (..)
  , loopInvariantUnits
  , hoistableUnit
  , isPureOperator
  , canThrowInstr
  , naturalLoopsFromBackEdges
  ) where

import VM.VM
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.List (foldl')
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import System.IO (hPutStrLn, stderr)

data LicmBlock = LicmBlock
  { licmBlockStart :: !Int
  , licmBlockEnd :: !Int
  , licmBlockInstrs :: [Instr]
  } deriving (Show, Eq)

data Loop = Loop
  { loopHeader :: !Int
  , loopBackEdges :: [Int]
  , loopBodyStart :: !Int
  , loopBodyEnd :: !Int
  , loopMembers :: [Int]
  , loopEntryBlocks :: [Int]
  } deriving (Show, Eq)

licmMaxRounds :: Int
licmMaxRounds = 4

licmTracePhase :: Bool
licmTracePhase = unsafePerformIO (fmap (maybe False (== "debug")) (lookupEnv "RASK_LICM"))
{-# NOINLINE licmTracePhase #-}

licmTrace :: String -> a -> a
licmTrace ph act
  | licmTracePhase = unsafePerformIO (hPutStrLn stderr ("  licm-phase: " ++ ph)) `seq` act
  | otherwise = act

licmPass :: [Instr] -> [Instr]
licmPass instrs
  | null instrs = []
  | otherwise =
      let blocks = licmTrace "blocks" (licmBlocks instrs)
      in if not (licmCfgOk instrs blocks)
           then instrs
           else licmIterate licmMaxRounds instrs

licmIterate :: Int -> [Instr] -> [Instr]
licmIterate rounds instrs
  | rounds <= 0 = instrs
  | otherwise =
      let next = licmOnce instrs
      in if next == instrs
           then instrs
           else licmIterate (rounds - 1) next

licmOnce :: [Instr] -> [Instr]
licmOnce instrs
  | null instrs = []
  | otherwise =
      let blocks = licmTrace "blocks" (licmBlocks instrs)
      in if not (licmCfgOk instrs blocks)
           then instrs
           else
             let loops = licmTrace "loops" (buildLoopsFrom instrs blocks)
                 plans = licmTrace "plans" (licmHoistPlans instrs blocks loops)
                 insertions = licmGatherInsertions plans
                 removals = licmGatherRemovals plans
             in licmTrace "rebuild" (licmRebuild instrs insertions removals)

buildLoops :: [Instr] -> [Loop]
buildLoops instrs
  | null instrs = []
  | otherwise = buildLoopsFrom instrs (licmBlocks instrs)

buildLoopsFrom :: [Instr] -> [LicmBlock] -> [Loop]
buildLoopsFrom instrs blocks =
  let succMap = licmSuccMap instrs blocks
      predMap = licmInvert succMap
      edges = licmBackEdgePairs blocks succMap
  in map (licmCompleteLoop blocks predMap) (naturalLoopsFromBackEdges edges)

naturalLoopsFromBackEdges :: [(Int, Int)] -> [Loop]
naturalLoopsFromBackEdges edges = Map.elems (foldl' licmSkeletonStep Map.empty edges)
  where
    licmSkeletonStep m (n, h) = case Map.lookup h m of
      Just sk -> Map.insert h (sk { loopBackEdges = loopBackEdges sk ++ [n] }) m
      Nothing -> Map.insert h (Loop h [n] (min h n) (max h n + 1) [] []) m

licmCompleteLoop :: [LicmBlock] -> Map.Map Int [Int] -> Loop -> Loop
licmCompleteLoop blocks predMap sk =
  sk
    { loopMembers = ms
    , loopBodyStart = licmMinList ms
    , loopBodyEnd = licmBodyEndOf blocks ms
    , loopEntryBlocks = entries
    }
  where
    members = licmUnionMembers sk predMap
    ms = Set.toList members
    entries =
      [ m
      | m <- ms
      , any (\p -> Set.notMember p members) (Map.findWithDefault [] m predMap)
      ]

licmUnionMembers :: Loop -> Map.Map Int [Int] -> Set.Set Int
licmUnionMembers sk predMap =
  foldl'
    (\acc n -> Set.union acc (licmNaturalMembers (loopHeader sk) n predMap))
    Set.empty
    (loopBackEdges sk)

licmNaturalMembers :: Int -> Int -> Map.Map Int [Int] -> Set.Set Int
licmNaturalMembers h n predMap = licmGrow [n] (Set.insert n (Set.singleton h))
  where
    licmGrow [] acc = acc
    licmGrow (b : rest) acc =
      let ps = Map.findWithDefault [] b predMap
          fresh = [p | p <- ps, p /= h, not (Set.member p acc)]
          acc' = foldl' (flip Set.insert) acc fresh
      in licmGrow (fresh ++ rest) acc'

licmBackEdgePairs :: [LicmBlock] -> Map.Map Int [Int] -> [(Int, Int)]
licmBackEdgePairs blocks succMap = case blocks of
  [] -> []
  (b0 : _) -> licmDfsBackEdges (licmBlockStart b0) succMap

licmDfsBackEdges :: Int -> Map.Map Int [Int] -> [(Int, Int)]
licmDfsBackEdges entry succMap = licmFst (licmDfsGo entry succMap Set.empty Set.empty)

licmDfsGo :: Int -> Map.Map Int [Int] -> Set.Set Int -> Set.Set Int -> ([(Int, Int)], Set.Set Int)
licmDfsGo b succMap path visited0
  | Set.member b visited0 = ([], visited0)
  | otherwise =
      let path1 = Set.insert b path
          visited1 = Set.insert b visited0
          succs = Map.findWithDefault [] b succMap
          step (accEdges, accVis, accPath) s
            | Set.member s accPath = ((b, s) : accEdges, accVis, accPath)
            | Set.member s accVis = (accEdges, accVis, accPath)
            | otherwise =
                let (subEdges, subVis) = licmDfsGo s succMap accPath accVis
                in (subEdges ++ accEdges, subVis, accPath)
          (edges, visitedFinal, _) = foldl' step ([], visited1, path1) succs
      in (edges, visitedFinal)

licmBlocks :: [Instr] -> [LicmBlock]
licmBlocks instrs
  | null instrs = []
  | otherwise =
      let n = length instrs
          leaders = filter (\p -> p >= 0 && p < n) (Set.toList (licmLeaderSet instrs))
      in licmMakeBlocks leaders n instrs

licmMakeBlocks :: [Int] -> Int -> [Instr] -> [LicmBlock]
licmMakeBlocks leaders n instrs = go leaders
  where
    go [] = []
    go (s : ss) =
      let e = case ss of
                (s2 : _) -> s2 - 1
                [] -> n - 1
      in if e < s
           then go ss
           else licmMkBlock s e instrs : go ss
    licmMkBlock s e is = LicmBlock s e (take (e - s + 1) (drop s is))

licmLeaderSet :: [Instr] -> Set.Set Int
licmLeaderSet instrs = foldl' licmLeaderStep Set.empty (zip [0 ..] instrs)
  where
    licmLeaderStep acc (i, x) =
      let a0 = if i == (0 :: Int) then Set.insert 0 acc else acc
          a1 = case x of
            ILabel _ -> Set.insert i a0
            _ -> a0
          a2 = case licmJumpTargetOf x of
            Just t -> Set.insert t a1
            Nothing -> a1
          a3 = case x of
            IJump _ -> Set.insert (i + 1) a2
            IJumpIfFalse _ -> Set.insert (i + 1) a2
            IJumpIfTrue _ -> Set.insert (i + 1) a2
            IReturn -> Set.insert (i + 1) a2
            IFail _ -> Set.insert (i + 1) a2
            ITailCall _ -> Set.insert (i + 1) a2
            _ -> a2
      in a3

licmJumpTargetOf :: Instr -> Maybe Int
licmJumpTargetOf x = case x of
  IJump t -> Just t
  IJumpIfFalse t -> Just t
  IJumpIfTrue t -> Just t
  _ -> Nothing

licmJumpTargetSet :: [Instr] -> Set.Set Int
licmJumpTargetSet instrs = foldl' licmAddTarget Set.empty instrs
  where
    licmAddTarget acc x = case licmJumpTargetOf x of
      Just t -> Set.insert t acc
      Nothing -> acc

licmLastOf :: [a] -> Maybe a
licmLastOf [] = Nothing
licmLastOf (x : xs) = Just (licmLastGo x xs)
  where
    licmLastGo acc [] = acc
    licmLastGo _ (y : ys) = licmLastGo y ys

licmStartSet :: [LicmBlock] -> Set.Set Int
licmStartSet blocks = Set.fromList (map licmBlockStart blocks)

licmSuccMap :: [Instr] -> [LicmBlock] -> Map.Map Int [Int]
licmSuccMap instrs blocks =
  Map.fromList [(licmBlockStart b, licmBlockSuccs instrs starts b) | b <- blocks]
  where
    starts = licmStartSet blocks

licmBlockSuccs :: [Instr] -> Set.Set Int -> LicmBlock -> [Int]
licmBlockSuccs instrs starts b = case licmLastOf (licmBlockInstrs b) of
  Nothing -> licmFallthrough instrs starts b
  Just x -> case x of
    IJump t -> if Set.member t starts then [t] else []
    IJumpIfFalse t -> licmCondSucc instrs starts b t
    IJumpIfTrue t -> licmCondSucc instrs starts b t
    IReturn -> []
    IFail _ -> []
    ITailCall _ -> []
    _ -> licmFallthrough instrs starts b

licmCondSucc :: [Instr] -> Set.Set Int -> LicmBlock -> Int -> [Int]
licmCondSucc instrs starts b t =
  (if Set.member t starts then [t] else []) ++ licmFallthrough instrs starts b

licmFallthrough :: [Instr] -> Set.Set Int -> LicmBlock -> [Int]
licmFallthrough instrs starts b =
  let nxt = licmBlockEnd b + 1
  in if nxt < length instrs && Set.member nxt starts then [nxt] else []

licmInvert :: Map.Map Int [Int] -> Map.Map Int [Int]
licmInvert m = foldl' licmAddEdge Map.empty (Map.toList m)
  where
    licmAddEdge acc (s, ts) = foldl' (\a t -> Map.insertWith (++) t [s] a) acc ts

licmCfgOk :: [Instr] -> [LicmBlock] -> Bool
licmCfgOk instrs blocks = all licmTargetOk (zip [0 ..] instrs)
  where
    starts = licmStartSet blocks
    n = length instrs
    licmTargetOk (i, x) = case licmJumpTargetOf x of
      Nothing -> True
      Just t -> i >= 0 && t >= 0 && t < n && Set.member t starts

licmDomsSafe :: [LicmBlock] -> Map.Map Int [Int] -> Maybe (Map.Map Int (Set.Set Int))
licmDomsSafe blocks predMap = case blocks of
  [] -> Just Map.empty
  (b0 : _) ->
    let entry = licmBlockStart b0
    in licmDomsLoop entry blocks predMap (0 :: Int) (licmDomsInit entry blocks)
  where
    licmDomsLoop entry blocks predMap rounds doms =
      let cap = 8 * (length blocks + 2) + 16
          doms' = licmDomsStep entry blocks predMap doms
      in if rounds > cap
           then Nothing
           else if doms' == doms
                  then Just doms'
                  else licmDomsLoop entry blocks predMap (rounds + 1) doms'

licmDomsInit :: Int -> [LicmBlock] -> Map.Map Int (Set.Set Int)
licmDomsInit entry blocks =
  Map.fromList [(n, if n == entry then Set.singleton n else allNodes) | n <- nodes]
  where
    nodes = map licmBlockStart blocks
    allNodes = Set.fromList nodes

licmDomsStep :: Int -> [LicmBlock] -> Map.Map Int [Int] -> Map.Map Int (Set.Set Int) -> Map.Map Int (Set.Set Int)
licmDomsStep entry blocks predMap doms =
  foldl' (\acc n -> Map.insert n (licmDomsNode entry n predMap doms) acc) doms nodes
  where
    nodes = map licmBlockStart blocks

licmDomsNode :: Int -> Int -> Map.Map Int [Int] -> Map.Map Int (Set.Set Int) -> Set.Set Int
licmDomsNode entry n predMap doms
  | n == entry = Set.singleton n
  | otherwise = case Map.findWithDefault [] n predMap of
      [] -> Set.singleton n
      (p : ps) ->
        let inter =
              foldl'
                (\a q -> a `Set.intersection` Map.findWithDefault Set.empty q doms)
                (Map.findWithDefault Set.empty p doms)
                ps
        in Set.insert n inter

licmLoopHoistable :: Map.Map Int (Set.Set Int) -> Loop -> Bool
licmLoopHoistable doms loop =
  loopEntryBlocks loop == [loopHeader loop] && all licmMemberDom (loopMembers loop)
  where
    h = loopHeader loop
    licmMemberDom m = m == h || Set.member h (Map.findWithDefault Set.empty m doms)

licmOrderLoops :: [Loop] -> [Loop]
licmOrderLoops loops = Map.elems (Map.fromList keys)
  where
    keys = [((licmLoopWeight l, loopHeader l), l) | l <- loops]
    licmLoopWeight l = length (loopMembers l)

licmHoistPlans :: [Instr] -> [LicmBlock] -> [Loop] -> [(Int, Int, Int, [Instr])]
licmHoistPlans instrs blocks loops = case licmDomsSafe blocks predMap of
  Nothing -> []
  Just doms ->
    licmFst
      (foldl' (licmPlanStep doms) ([], Set.empty) (licmOrderLoops (filter (licmLoopHoistable doms) loops)))
  where
    succMap = licmSuccMap instrs blocks
    predMap = licmInvert succMap
    targets = licmJumpTargetSet instrs
    licmPlanStep doms (plans, claimed) loop =
      let cands = licmCandidateUnits blocks claimed loop
          valid = licmFilterValid instrs blocks doms targets loop cands
          fresh = licmDedupUnits valid
          freshOk = [u | u <- fresh, not (licmPcsClash claimed u)]
          plans' = plans ++ [(loopHeader loop, s, e, is) | (s, e, is) <- freshOk]
          claimed' = foldl' (\c (s, e, _) -> licmAddRange c s e) claimed freshOk
      in (plans', claimed')

licmGatherInsertions :: [(Int, Int, Int, [Instr])] -> Map.Map Int [Instr]
licmGatherInsertions plans = foldl' licmAddPlan Map.empty plans
  where
    licmAddPlan acc (h, _, _, is) = Map.insertWith (++) h is acc

licmGatherRemovals :: [(Int, Int, Int, [Instr])] -> Set.Set Int
licmGatherRemovals plans =
  foldl' (\acc (_, s, e, _) -> licmAddRange acc s e) Set.empty plans

licmRebuild :: [Instr] -> Map.Map Int [Instr] -> Set.Set Int -> [Instr]
licmRebuild instrs insertions removals = go (0 :: Int) (zip [0 ..] instrs)
  where
    n = length instrs
    remPrefix = licmRemPrefix removals n
    insPrefix = licmInsPrefix insertions n
    licmNewPos q = q - Map.findWithDefault 0 q remPrefix + Map.findWithDefault 0 q insPrefix
    licmRetarget x = case x of
      IJump t -> IJump (licmNewPos t)
      IJumpIfFalse t -> IJumpIfFalse (licmNewPos t)
      IJumpIfTrue t -> IJumpIfTrue (licmNewPos t)
      _ -> x
    go _ [] = []
    go pc ((_, x) : xs) =
      let pre = Map.findWithDefault [] pc insertions
          keep = not (Set.member pc removals)
      in pre ++ (if keep then [licmRetarget x] else []) ++ go (pc + 1) xs

licmRemPrefix :: Set.Set Int -> Int -> Map.Map Int Int
licmRemPrefix rem n = Map.fromList (go (0 :: Int) 0)
  where
    go q acc
      | q > n = []
      | otherwise = (q, acc) : go (q + 1) (acc + (if Set.member q rem then 1 else 0))

licmInsPrefix :: Map.Map Int [Instr] -> Int -> Map.Map Int Int
licmInsPrefix ins n = Map.fromList (go (0 :: Int) 0)
  where
    go q acc =
      let acc' = acc + length (Map.findWithDefault [] q ins)
      in if q > n
           then []
           else (q, acc') : go (q + 1) acc'

licmCandidateUnits :: [LicmBlock] -> Set.Set Int -> Loop -> [(Int, Int, [Instr])]
licmCandidateUnits blocks claimed loop =
  concatMap (licmScanBlock claimed) memberBlocks
  where
    memberBlocks = [b | b <- blocks, licmBlockStart b `elem` loopMembers loop]

licmScanBlock :: Set.Set Int -> LicmBlock -> [(Int, Int, [Instr])]
licmScanBlock claimed blk = go (licmBlockStart blk) [] [] (licmBlockInstrs blk)
  where
    go _ _ out [] = reverse out
    go pc buf out (x : xs)
      | Set.member pc claimed = go (pc + 1) [] out xs
      | otherwise = case x of
          IStoreLocal _ ->
            let cand = reverse (map snd buf) ++ [x]
            in if hoistableUnit cand
                 then go (pc + 1) [] ((licmFirstPc buf, pc + 1, cand) : out) xs
                 else go (pc + 1) [] out xs
          _
            | licmUnitAllowed x -> go (pc + 1) ((pc, x) : buf) out xs
            | otherwise -> go (pc + 1) [] out xs
    licmFirstPc [] = 0
    licmFirstPc ((p, _) : _) = p

loopInvariantUnits :: [Instr] -> [Loop] -> [(Int, Int, [Instr])]
loopInvariantUnits instrs loops =
  [(s, e, is) | (_, s, e, is) <- licmHoistPlans instrs (licmBlocks instrs) loops]

licmFilterValid ::
  [Instr] ->
  [LicmBlock] ->
  Map.Map Int (Set.Set Int) ->
  Set.Set Int ->
  Loop ->
  [(Int, Int, [Instr])] ->
  [(Int, Int, [Instr])]
licmFilterValid instrs blocks doms targets loop cands = [u | u <- cands, licmUnitOk u]
  where
    bodyPcs = licmBodyPcs blocks loop
    written = licmWrittenBodyLocals instrs bodyPcs
    readsOutside = licmReadsOutsideBody instrs bodyPcs
    licmUnitOk (s, e, is) =
      case licmLastOf is of
        Just (IStoreLocal t) ->
          t >= 0
            && hoistableUnit is
            && not (Set.member s targets)
            && licmOperandsInvariant is written t
            && licmWritesUnique instrs bodyPcs t (e - 1)
            && not (Set.member t readsOutside)
            && licmReadsDomination instrs blocks doms bodyPcs s e t
            && licmNoOtherOperand cands s t
        _ -> False

licmBodyPcs :: [LicmBlock] -> Loop -> Set.Set Int
licmBodyPcs blocks loop =
  foldl'
    (\acc b -> foldl' (flip Set.insert) acc [licmBlockStart b .. licmBlockEnd b])
    Set.empty
    (filter (\b -> licmBlockStart b `elem` loopMembers loop) blocks)

licmWrittenBodyLocals :: [Instr] -> Set.Set Int -> Set.Set Int
licmWrittenBodyLocals instrs bodyPcs = foldl' licmAddWrite Set.empty (zip [0 ..] instrs)
  where
    licmAddWrite acc (p, x)
      | Set.member p bodyPcs = case x of
          IStoreLocal k -> Set.insert k acc
          IBoxLocal k -> Set.insert k acc
          IMakeCellLocal k -> Set.insert k acc
          IPrependLocal k -> Set.insert k acc
          _ -> acc
      | otherwise = acc

licmReadsOutsideBody :: [Instr] -> Set.Set Int -> Set.Set Int
licmReadsOutsideBody instrs bodyPcs = foldl' licmAddRead Set.empty (zip [0 ..] instrs)
  where
    licmAddRead acc (p, x)
      | Set.member p bodyPcs = acc
      | otherwise = case x of
          ILoadLocal k -> Set.insert k acc
          ILoadLocalRef k -> Set.insert k acc
          _ -> acc

licmReadPcsOf :: [Instr] -> Set.Set Int -> Int -> [Int]
licmReadPcsOf instrs bodyPcs t =
  [p | (p, x) <- zip [0 ..] instrs, Set.member p bodyPcs, licmReadsT x t]

licmReadsT :: Instr -> Int -> Bool
licmReadsT x t = case x of
  ILoadLocal k -> k == t
  ILoadLocalRef k -> k == t
  _ -> False

licmReadsDomination ::
  [Instr] ->
  [LicmBlock] ->
  Map.Map Int (Set.Set Int) ->
  Set.Set Int ->
  Int ->
  Int ->
  Int ->
  Bool
licmReadsDomination instrs blocks doms bodyPcs unitStart unitEnd t =
  all licmReadOk (licmReadPcsOf instrs bodyPcs t)
  where
    unitBlock = licmBlockAtPc blocks unitStart
    licmReadOk p = case unitBlock of
      Nothing -> False
      Just ub -> case licmBlockAtPc blocks p of
        Nothing -> False
        Just rb
          | licmBlockStart rb == licmBlockStart ub -> p >= unitEnd
          | otherwise ->
              Set.member (licmBlockStart ub) (Map.findWithDefault Set.empty (licmBlockStart rb) doms)

licmBlockAtPc :: [LicmBlock] -> Int -> Maybe LicmBlock
licmBlockAtPc blocks p = case filter (\b -> licmBlockStart b <= p && p <= licmBlockEnd b) blocks of
  (b : _) -> Just b
  [] -> Nothing

licmWritesUnique :: [Instr] -> Set.Set Int -> Int -> Int -> Bool
licmWritesUnique instrs bodyPcs t storePc =
  length stores == 1
    && (case stores of
          (p : _) -> p == storePc
          [] -> False)
    && null cells
  where
    hits = [(p, x) | (p, x) <- zip [0 ..] instrs, Set.member p bodyPcs, licmTouchesT x t]
    stores = [p | (p, x) <- hits, case x of IStoreLocal k -> k == t; _ -> False]
    cells =
      [ p
      | (p, x) <- hits
      , case x of
          IBoxLocal k -> k == t
          IMakeCellLocal k -> k == t
          IPrependLocal k -> k == t
          _ -> False
      ]

licmTouchesT :: Instr -> Int -> Bool
licmTouchesT x t = case x of
  IStoreLocal k -> k == t
  IBoxLocal k -> k == t
  IMakeCellLocal k -> k == t
  IPrependLocal k -> k == t
  _ -> False

licmOperandsInvariant :: [Instr] -> Set.Set Int -> Int -> Bool
licmOperandsInvariant xs written t = all licmOpOk xs
  where
    licmOpOk x = case x of
      ILoadLocal k -> k >= 0 && Set.notMember k written && k /= t
      _ -> True

licmNoOtherOperand :: [(Int, Int, [Instr])] -> Int -> Int -> Bool
licmNoOtherOperand cands s t = all licmOtherOk cands
  where
    licmOtherOk (s2, _, is2) = s2 /= s && not (licmLoadsT is2 t)

licmLoadsT :: [Instr] -> Int -> Bool
licmLoadsT xs t = any (\x -> case x of ILoadLocal k -> k == t; _ -> False) xs

licmDedupUnits :: [(Int, Int, [Instr])] -> [(Int, Int, [Instr])]
licmDedupUnits [] = []
licmDedupUnits ((s, e, is) : us) =
  (s, e, is) : licmDedupUnits (filter (\(_, _, vs) -> vs /= is) us)

licmPcsClash :: Set.Set Int -> (Int, Int, [Instr]) -> Bool
licmPcsClash claimed (s, e, _) = any (\p -> Set.member p claimed) [s .. e - 1]

licmAddRange :: Set.Set Int -> Int -> Int -> Set.Set Int
licmAddRange c s e = foldl' (flip Set.insert) c [s .. e - 1]

licmFst :: (a, b) -> a
licmFst (a, _) = a

licmMinList :: [Int] -> Int
licmMinList [] = 0
licmMinList (x : xs) = foldl' min x xs

licmBodyEndOf :: [LicmBlock] -> [Int] -> Int
licmBodyEndOf blocks ms =
  foldl' (\acc b -> max acc (licmBlockEnd b + 1)) 0 (filter (\b -> licmBlockStart b `elem` ms) blocks)

hoistableUnit :: [Instr] -> Bool
hoistableUnit xs =
  not (null xs)
    && licmLastIsStore xs
    && licmAllButLastAllowed xs
    && licmUnitStackOk xs
    && not (any canThrowInstr xs)

licmLastIsStore :: [Instr] -> Bool
licmLastIsStore xs = case licmLastOf xs of
  Just (IStoreLocal t) -> t >= 0
  _ -> False

licmAllButLastAllowed :: [Instr] -> Bool
licmAllButLastAllowed [] = True
licmAllButLastAllowed [x] = True
licmAllButLastAllowed (x : xs) = licmUnitAllowed x && licmAllButLastAllowed xs

licmUnitAllowed :: Instr -> Bool
licmUnitAllowed x = case x of
  IPushInt _ -> True
  IPushFloat _ -> True
  IPushStr _ -> True
  IPushSym _ -> True
  IPushBool _ -> True
  IPushNil -> True
  ILoadLocal _ -> True
  _ -> isPureOperator x

licmUnitStackOk :: [Instr] -> Bool
licmUnitStackOk xs = licmInstrsDelta xs == 0 && licmNoUnderflow xs

licmNoUnderflow :: [Instr] -> Bool
licmNoUnderflow = go (0 :: Int)
  where
    go _ [] = True
    go d (x : rest) = d >= licmInstrPop x && go (d - licmInstrPop x + licmInstrPush x) rest

isPureOperator :: Instr -> Bool
isPureOperator x = case x of
  IAdd -> True
  ISub -> True
  IMul -> True
  IPow -> True
  IConcat -> True
  ICons -> True
  IEq -> True
  INe -> True
  ILt -> True
  IGt -> True
  ILe -> True
  IGe -> True
  INeg -> True
  INot -> True
  IToS -> True
  IReverseList -> True
  _ -> False

canThrowInstr :: Instr -> Bool
canThrowInstr x = case x of
  IDiv -> True
  IMod -> True
  IHead -> True
  ITail -> True
  IIndex -> True
  ILength -> True
  _ -> False

licmInstrPop :: Instr -> Int
licmInstrPop i = case i of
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

licmInstrPush :: Instr -> Int
licmInstrPush i = case i of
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
  IWrite _ -> 0
  IWrite0 _ -> 0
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

licmInstrDelta :: Instr -> Int
licmInstrDelta x = licmInstrPush x - licmInstrPop x

licmInstrsDelta :: [Instr] -> Int
licmInstrsDelta = foldl' (\acc x -> acc + licmInstrDelta x) 0
