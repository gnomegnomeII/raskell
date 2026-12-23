module Compiler.RegLower where

import VM.VM
import Data.Int (Int64)
import Data.Array (elems)
import Data.List (foldl', sortOn)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet

data RegInstr
  = RConst Int Int64
  | RLoadLocal Int Int
  | RStoreLocal Int Int
  | RAdd Int Int Int
  | RSub Int Int Int
  | RMul Int Int Int
  | RNeg Int Int
  | REq Int Int Int
  | RLt Int Int Int
  | RLe Int Int Int
  | RReturn Int
  | RLabel Int
  | RJump Int
  | RJumpIfFalse Int Int
  | RJumpIfTrue Int Int
  | RPop Int
  | RFunc Int Int
  | RCall Int Int [Int]
  | RTailCall Int [Int]
  | RUnsupported Instr
  deriving (Show)

data LowerResult = LowerResult
  { lrInstrs :: [RegInstr]
  , lrRegs :: Int
  , lrPhysRegs :: Int
  } deriving (Show)

lowerCode :: Code -> LowerResult
lowerCode code =
  let (instrs, regs) = lowerInstrs code
      (allocated, physRegs) = allocateRegisters instrs
  in LowerResult allocated regs physRegs

lowerInstrs :: Code -> ([RegInstr], Int)
lowerInstrs code = go [] 0 [] (elems (codeInstrs code))
  where
    go regs nextReg acc [] = (reverse acc, nextReg)
    go regs nextReg acc (i : rest) =
      case i of
        IPushFunc idx -> push regs nextReg acc (RFunc nextReg idx) rest
        IPushClosure idx ncap ->
          let caps = take ncap regs
              kept = drop ncap regs
          in go (nextReg : kept) (nextReg + 1) (RFunc nextReg idx : acc) rest
        ICall n ->
          case regs of
            _ | length regs >= n + 1 ->
                  let (argRegs, calleeReg : restRegs) = splitAt n regs
                  in go (nextReg : restRegs) (nextReg + 1) (RCall nextReg calleeReg (reverse argRegs) : acc) rest
                | otherwise -> unsupported regs nextReg acc i rest
        ITailCall n ->
          case regs of
            _ | length regs >= n + 1 ->
                  let (argRegs, calleeReg : _) = splitAt n regs
                  in go [] nextReg (RTailCall calleeReg (reverse argRegs) : acc) rest
                | otherwise -> unsupported regs nextReg acc i rest
        IPushInt n -> push regs nextReg acc (RConst nextReg n) rest
        ILoadLocal idx -> push regs nextReg acc (RLoadLocal nextReg idx) rest
        IStoreLocal idx ->
          case regs of
            (r : rs) -> go rs nextReg (RStoreLocal idx r : acc) rest
            [] -> unsupported regs nextReg acc i rest
        IAdd -> bin regs nextReg acc rest (\d a b -> RAdd d a b)
        ISub -> bin regs nextReg acc rest (\d a b -> RSub d a b)
        IMul -> bin regs nextReg acc rest (\d a b -> RMul d a b)
        IEq -> bin regs nextReg acc rest (\d a b -> REq d a b)
        ILt -> bin regs nextReg acc rest (\d a b -> RLt d a b)
        ILe -> bin regs nextReg acc rest (\d a b -> RLe d a b)
        INeg ->
          case regs of
            (a : _) -> push regs nextReg acc (RNeg nextReg a) rest
            [] -> unsupported regs nextReg acc i rest
        IReturn ->
          case regs of
            (r : _) -> go [] nextReg (RReturn r : acc) rest
            [] -> unsupported regs nextReg acc i rest
        ILabel l -> go regs nextReg (RLabel l : acc) rest
        IJump l -> go [] nextReg (RJump l : acc) rest
        IJumpIfFalse l ->
          case regs of
            (c : rs) -> go rs nextReg (RJumpIfFalse l c : acc) rest
            [] -> unsupported regs nextReg acc i rest
        IJumpIfTrue l ->
          case regs of
            (c : rs) -> go rs nextReg (RJumpIfTrue l c : acc) rest
            [] -> unsupported regs nextReg acc i rest
        IPop ->
          case regs of
            (_ : rs) -> go rs nextReg acc rest
            [] -> unsupported regs nextReg acc i rest
        _ -> unsupported regs nextReg acc i rest

    push regs nextReg acc instr rest =
      go (nextReg : regs) (nextReg + 1) (instr : acc) rest

    bin regs nextReg acc rest mk =
      case regs of
        (b : a : rs) -> go (nextReg : rs) (nextReg + 1) (mk nextReg a b : acc) rest
        _ -> unsupported regs nextReg acc IAdd rest

    unsupported regs nextReg acc i rest =
      go regs nextReg (RUnsupported i : acc) rest

type Interval = (Int, Int)

instrDef :: RegInstr -> Maybe Int
instrDef instr = case instr of
  RConst d _ -> Just d
  RLoadLocal d _ -> Just d
  RAdd d _ _ -> Just d
  RSub d _ _ -> Just d
  RMul d _ _ -> Just d
  RNeg d _ -> Just d
  REq d _ _ -> Just d
  RLt d _ _ -> Just d
  RLe d _ _ -> Just d
  RFunc d _ -> Just d
  RCall d _ _ -> Just d
  _ -> Nothing

instrUses :: RegInstr -> [Int]
instrUses instr = case instr of
  RStoreLocal _ r -> [r]
  RAdd _ a b -> [a, b]
  RSub _ a b -> [a, b]
  RMul _ a b -> [a, b]
  RNeg _ a -> [a]
  REq _ a b -> [a, b]
  RLt _ a b -> [a, b]
  RLe _ a b -> [a, b]
  RReturn r -> [r]
  RJumpIfFalse _ r -> [r]
  RJumpIfTrue _ r -> [r]
  RPop r -> [r]
  RCall _ c args -> c : args
  RTailCall c args -> c : args
  _ -> []

liveIntervals :: [RegInstr] -> IntMap.IntMap Interval
liveIntervals instrs = snd (foldl' step (0, IntMap.empty) instrs)
  where
    step (pos, ivs) instr =
      let withDef = case instrDef instr of
            Just d -> IntMap.insertWith widen d (pos, pos) ivs
            Nothing -> ivs
          withUses = foldl' (\m r -> IntMap.insertWith widen r (pos, pos) m) withDef (instrUses instr)
      in (pos + 1, withUses)
    widen (a, b) (c, d) = (min a c, max b d)

extendAcrossBackJumps :: [RegInstr] -> IntMap.IntMap Interval -> IntMap.IntMap Interval
extendAcrossBackJumps instrs ivs = IntMap.mapWithKey extend ivs
  where
    n = length instrs
    indexed = zip [0 ..] instrs
    jumps = concat [ [(p, t) | (p, RJump t) <- indexed]
                   , [(p, t) | (p, RJumpIfFalse t _) <- indexed]
                   , [(p, t) | (p, RJumpIfTrue t _) <- indexed]
                   ]
    headers = [ t | (p, t) <- jumps, t <= p ]
    extend _ (d, e)
      | any (\l -> d < l && e > l) headers = (d, n)
      | otherwise = (d, e)

allocate :: IntMap.IntMap Interval -> (IntMap.IntMap Int, Int)
allocate ivs = go IntSet.empty IntMap.empty IntMap.empty 0 ordered
  where
    ordered = sortOn (\(_, (s, _)) -> s) (IntMap.toList ivs)
    go _ _ assign next [] = (assign, next)
    go free active assign next ((r, (s, e)) : rest) =
      let (done, active') = IntMap.partition (\(ae, _) -> ae < s) active
          free' = IntSet.union free (IntSet.fromList (map snd (IntMap.elems done)))
          (p, free'', next') = case IntSet.minView free' of
            Just (q, f) -> (q, f, next)
            Nothing -> (next, free', next + 1)
      in go free'' (IntMap.insert r (e, p) active') (IntMap.insert r p assign) next' rest

allocateRegisters :: [RegInstr] -> ([RegInstr], Int)
allocateRegisters instrs =
  let ivs = extendAcrossBackJumps instrs (liveIntervals instrs)
      (assign, phys) = allocate ivs
      rename r = IntMap.findWithDefault r r assign
  in (map (mapInstrRegs rename) instrs, phys)

mapInstrRegs :: (Int -> Int) -> RegInstr -> RegInstr
mapInstrRegs f instr = case instr of
  RConst d n -> RConst (f d) n
  RLoadLocal d i -> RLoadLocal (f d) i
  RStoreLocal i r -> RStoreLocal i (f r)
  RAdd d a b -> RAdd (f d) (f a) (f b)
  RSub d a b -> RSub (f d) (f a) (f b)
  RMul d a b -> RMul (f d) (f a) (f b)
  RNeg d a -> RNeg (f d) (f a)
  REq d a b -> REq (f d) (f a) (f b)
  RLt d a b -> RLt (f d) (f a) (f b)
  RLe d a b -> RLe (f d) (f a) (f b)
  RReturn r -> RReturn (f r)
  RLabel l -> RLabel l
  RJump l -> RJump l
  RJumpIfFalse l r -> RJumpIfFalse l (f r)
  RJumpIfTrue l r -> RJumpIfTrue l (f r)
  RPop r -> RPop (f r)
  RFunc d i -> RFunc (f d) i
  RCall d c args -> RCall (f d) (f c) (map f args)
  RTailCall c args -> RTailCall (f c) (map f args)
  RUnsupported i -> RUnsupported i

renderLowered :: String -> LowerResult -> String
renderLowered name (LowerResult instrs regs physRegs) =
  unlines ([ "-- function " ++ name ++ " (" ++ show regs ++ " virtual registers, "
             ++ show physRegs ++ " physical registers)" ]
           ++ map (("  " ++) . show) instrs)
