module Optimize.Verify
  ( verifyInstrs
  , verifyDetailed
  , verifyLabelRefs
  , optimizeVerified
  , verifyJumpTargets
  , verifyReturnBalance
  , verifyLocalSanity
  , verifyNoNegativeIndices
  , passKeepsStructure
  ) where

import VM.VM
import qualified Data.Map as Map
import qualified Data.Set as Set

verifyInstrs :: [Instr] -> Bool
verifyInstrs instrs = null (verifyDetailed instrs)

verifyDetailed :: [Instr] -> [String]
verifyDetailed instrs =
  verifyJumpTargets instrs
    ++ verifyReturnBalance instrs
    ++ verifyLocalSanity instrs
    ++ verifyNoNegativeIndices instrs

optimizeVerified :: ([Instr] -> [Instr]) -> ([Instr] -> [Instr])
optimizeVerified pass instrs =
  let candidate = pass instrs
  in if null (verifyDetailed candidate)
       then candidate
       else instrs

verifyLabelRefs :: [Instr] -> [String]
verifyLabelRefs instrs =
  [ "jump to undefined label " ++ show t ++ " at pc " ++ show pc
  | (pc, x) <- zip [0 ..] instrs
  , t <- vfyJumpTargetsOf x
  , Set.notMember t vfyLabelIds
  ]
  where
    vfyLabelIds = Set.fromList [ l | ILabel l <- instrs ]
    vfyJumpTargetsOf (IJump t) = [t]
    vfyJumpTargetsOf (IJumpIfFalse t) = [t]
    vfyJumpTargetsOf (IJumpIfTrue t) = [t]
    vfyJumpTargetsOf _ = []

verifyJumpTargets :: [Instr] -> [String]
verifyJumpTargets instrs = go (0 :: Int) instrs
  where
    n = length instrs
    go _ [] = []
    go pc (x : xs) = case x of
      IJump t -> vfyRangeCheck pc t n ++ go (pc + 1) xs
      IJumpIfFalse t -> vfyRangeCheck pc t n ++ go (pc + 1) xs
      IJumpIfTrue t -> vfyRangeCheck pc t n ++ go (pc + 1) xs
      _ -> go (pc + 1) xs
    vfyRangeCheck pc t nn =
      if t >= 0 && t < nn
        then []
        else
          [ "pc "
              ++ show pc
              ++ ": jump target "
              ++ show t
              ++ " out of range (valid 0.."
              ++ show (nn - 1)
              ++ ")"
          ]

verifyReturnBalance :: [Instr] -> [String]
verifyReturnBalance instrs
  | null instrs = []
  | otherwise = go [(0, 0)] Map.empty Set.empty Set.empty (0 :: Int) []
  where
    n = length instrs
    idx = Map.fromList (zip [0 ..] instrs)
    stepBudget = 200000
    depthCap = 10000
    go [] _ _ _ _ acc = reverse acc
    go _ _ _ _ steps acc
      | steps > stepBudget = reverse acc
    go ((pc, d) : rest) best underAcc fallAcc steps acc =
      case Map.lookup pc idx of
        Nothing -> go rest best underAcc fallAcc (steps + 1) acc
        Just x
          | d > depthCap -> go rest best underAcc fallAcc (steps + 1) acc
          | Map.findWithDefault (-1) pc best >= d -> go rest best underAcc fallAcc (steps + 1) acc
          | d < vfyPop x ->
              if Set.member pc underAcc
                then go rest best underAcc fallAcc (steps + 1) acc
                else
                  go
                    rest
                    best
                    (Set.insert pc underAcc)
                    fallAcc
                    (steps + 1)
                    (vfyUnderflowMsg pc d (vfyPop x) : acc)
          | otherwise ->
              let best' = Map.insert pc d best
                  dNew = d - vfyPop x + vfyPush x
                  fallOff = pc + 1 >= n && not (vfyJumpish x) && not (Set.member pc fallAcc)
                  fallAcc' = if fallOff then Set.insert pc fallAcc else fallAcc
                  acc' = if fallOff then vfyFallOffMsg pc : acc else acc
              in case x of
                   IReturn ->
                     if d == 1 || d == 0
                       then go rest best' underAcc fallAcc' (steps + 1) acc'
                       else go rest best' underAcc fallAcc' (steps + 1) (vfyReturnMsg pc d : acc')
                   IFail _ -> go rest best' underAcc fallAcc' (steps + 1) acc'
                   ITailCall _ -> go rest best' underAcc fallAcc' (steps + 1) acc'
                   IJump t -> go (vfyEdge t dNew rest) best' underAcc fallAcc' (steps + 1) acc'
                   IJumpIfFalse t ->
                     go (vfyEdge t dNew (vfyFall pc dNew rest)) best' underAcc fallAcc' (steps + 1) acc'
                   IJumpIfTrue t ->
                     go (vfyEdge t dNew (vfyFall pc dNew rest)) best' underAcc fallAcc' (steps + 1) acc'
                   _ -> go (vfyFall pc dNew rest) best' underAcc fallAcc' (steps + 1) acc'
    vfyEdge t dd acc = if t >= 0 && t < n then (t, dd) : acc else acc
    vfyFall pc dd acc = if pc + 1 < n then (pc + 1, dd) : acc else acc

vfyJumpish :: Instr -> Bool
vfyJumpish x = case x of
  IJump _ -> True
  IJumpIfFalse _ -> True
  IJumpIfTrue _ -> True
  IReturn -> True
  IFail _ -> True
  ITailCall _ -> True
  _ -> False

vfyUnderflowMsg :: Int -> Int -> Int -> String
vfyUnderflowMsg pc d pop =
  "pc " ++ show pc ++ ": stack underflow, instruction pops " ++ show pop ++ " but depth is " ++ show d

vfyReturnMsg :: Int -> Int -> String
vfyReturnMsg pc d =
  "pc " ++ show pc ++ ": IReturn reached at stack depth " ++ show d ++ ", expected 0 or 1"

vfyFallOffMsg :: Int -> String
vfyFallOffMsg pc =
  "pc " ++ show pc ++ ": execution falls off the end without a terminator"

verifyLocalSanity :: [Instr] -> [String]
verifyLocalSanity instrs = go (0 :: Int) instrs
  where
    go _ [] = []
    go pc (x : xs) = vfyLocalCheck pc x ++ go (pc + 1) xs
    vfyLocalCheck pc x = case x of
      IStoreLocal k -> vfyLocalAt pc "IStoreLocal" k
      ILoadLocal k -> vfyLocalAt pc "ILoadLocal" k
      ILoadLocalRef k -> vfyLocalAt pc "ILoadLocalRef" k
      IBoxLocal k -> vfyLocalAt pc "IBoxLocal" k
      IMakeCellLocal k -> vfyLocalAt pc "IMakeCellLocal" k
      IPrependLocal k -> vfyLocalAt pc "IPrependLocal" k
      IStoreCapture k -> vfyLocalAt pc "IStoreCapture" k
      ILoadCapture k -> vfyLocalAt pc "ILoadCapture" k
      ILoadCaptureRef k -> vfyLocalAt pc "ILoadCaptureRef" k
      IPushClosure _ c -> vfyLocalAt pc "IPushClosure captures" c
      ICall k -> vfyLocalAt pc "ICall arity" k
      ITailCall k -> vfyLocalAt pc "ITailCall arity" k
      _ -> []
    vfyLocalAt pc name k =
      if k >= 0
        then []
        else ["pc " ++ show pc ++ ": " ++ name ++ " index " ++ show k ++ " is negative"]

verifyNoNegativeIndices :: [Instr] -> [String]
verifyNoNegativeIndices instrs = go (0 :: Int) instrs
  where
    go _ [] = []
    go pc (x : xs) = vfyNegCheck pc x ++ go (pc + 1) xs
    vfyNegCheck pc x = case x of
      ILoadLocal k -> vfyNegAt pc "ILoadLocal" k
      ILoadLocalRef k -> vfyNegAt pc "ILoadLocalRef" k
      ILoadCapture k -> vfyNegAt pc "ILoadCapture" k
      ILoadCaptureRef k -> vfyNegAt pc "ILoadCaptureRef" k
      ILoadGlobal k -> vfyNegAt pc "ILoadGlobal" k
      IStoreLocal k -> vfyNegAt pc "IStoreLocal" k
      IStoreCapture k -> vfyNegAt pc "IStoreCapture" k
      IStoreGlobal k -> vfyNegAt pc "IStoreGlobal" k
      IPushFunc k -> vfyNegAt pc "IPushFunc" k
      IPushBuiltin k -> vfyNegAt pc "IPushBuiltin" k
      IPushClosure k c -> vfyNegAt pc "IPushClosure code" k ++ vfyNegAt pc "IPushClosure captures" c
      ICall k -> vfyNegAt pc "ICall" k
      ITailCall k -> vfyNegAt pc "ITailCall" k
      IMakeList k -> vfyNegAt pc "IMakeList" k
      IMakeDict k -> vfyNegAt pc "IMakeDict" k
      IWrite k -> vfyNegAt pc "IWrite" k
      IWrite0 k -> vfyNegAt pc "IWrite0" k
      IMethod _ k -> vfyNegAt pc "IMethod" k
      IBoxLocal k -> vfyNegAt pc "IBoxLocal" k
      IMakeCellLocal k -> vfyNegAt pc "IMakeCellLocal" k
      IPrependLocal k -> vfyNegAt pc "IPrependLocal" k
      IListLenEq k -> vfyNegAt pc "IListLenEq" k
      IListLenAtLeast k -> vfyNegAt pc "IListLenAtLeast" k
      ISliceFrom k -> vfyNegAt pc "ISliceFrom" k
      _ -> []
    vfyNegAt pc name k =
      if k >= 0
        then []
        else ["pc " ++ show pc ++ ": " ++ name ++ " index " ++ show k ++ " is negative"]

passKeepsStructure :: [Instr] -> [Instr] -> Bool
passKeepsStructure before after =
  null (verifyJumpTargets after)
    && vfySame before after vfyIsLabel
    && vfySame before after vfyIsUncondJump
    && vfySame before after vfyIsCondJump
    && vfySame before after vfyIsReturn
    && vfySame before after vfyIsTailCall
    && vfySame before after vfyIsFail
  where
    vfySame b a p = vfyCount p b == vfyCount p a
    vfyCount p xs = length (filter p xs)

vfyIsLabel :: Instr -> Bool
vfyIsLabel (ILabel _) = True
vfyIsLabel _ = False

vfyIsUncondJump :: Instr -> Bool
vfyIsUncondJump (IJump _) = True
vfyIsUncondJump _ = False

vfyIsCondJump :: Instr -> Bool
vfyIsCondJump (IJumpIfFalse _) = True
vfyIsCondJump (IJumpIfTrue _) = True
vfyIsCondJump _ = False

vfyIsReturn :: Instr -> Bool
vfyIsReturn IReturn = True
vfyIsReturn _ = False

vfyIsTailCall :: Instr -> Bool
vfyIsTailCall (ITailCall _) = True
vfyIsTailCall _ = False

vfyIsFail :: Instr -> Bool
vfyIsFail (IFail _) = True
vfyIsFail _ = False

vfyPop :: Instr -> Int
vfyPop i = case i of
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

vfyPush :: Instr -> Int
vfyPush i = case i of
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
