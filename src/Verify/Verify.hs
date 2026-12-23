module Verify.Verify where

import VM.VM
import Data.Array (Array, elems, (!), bounds)
import Data.List (intercalate)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

data VerifyError = VerifyError
  { veFunction :: Int
  , vePc :: Int
  , veMessage :: String
  } deriving (Eq, Show)

verifyCode :: Int -> Int -> Code -> [VerifyError]
verifyCode funcIdx nFuncs code =
  concat
    [ checkJumpTargets
    , checkLocalIndices
    , checkCaptureIndices
    , checkFunctionIndices
    , checkStackHeights
    , checkTermination
    ]
  where
    instrs = elems (codeInstrs code)
    nInstrs = length instrs
    report pc msg = VerifyError funcIdx pc msg

    checkJumpTargets =
      [ report pc ("jump target out of range: " ++ show target)
      | (pc, ins) <- zip [0 ..] instrs
      , target <- jumpTargets ins
      , target < 0 || target >= nInstrs
      ]

    checkLocalIndices =
      [ report pc ("local index out of range: " ++ show n ++ " >= " ++ show nLocals)
      | (pc, ins) <- zip [0 ..] instrs
      , n <- localOperands ins
      , n >= nLocals
      ]
      where
        nLocals = codeNLocals code

    checkCaptureIndices =
      [ report pc ("capture index out of range: " ++ show n ++ " >= " ++ show nCaps)
      | (pc, ins) <- zip [0 ..] instrs
      , n <- captureOperands ins
      , n >= nCaps
      ]
      where
        nCaps = codeNCaptures code

    checkFunctionIndices =
      [ report pc ("function index out of range: " ++ show n)
      | (pc, ins) <- zip [0 ..] instrs
      , n <- funcOperands ins
      , n < 0 || n >= nFuncs
      ]

    checkStackHeights =
      case abstractStack instrs of
        Left (pc, msg) -> [report pc msg]
        Right _ -> []

    checkTermination =
      case instrs of
        [] -> [report 0 "empty function body"]
        _ ->
          let lastIns = last instrs
          in if terminates lastIns
               then []
               else [report (nInstrs - 1) ("function does not end with return/fail/jump, ends with " ++ show lastIns)]

jumpTargets :: Instr -> [Int]
jumpTargets (IJump t) = [t]
jumpTargets (IJumpIfFalse t) = [t]
jumpTargets (IJumpIfTrue t) = [t]
jumpTargets _ = []

localOperands :: Instr -> [Int]
localOperands (ILoadLocal n) = [n]
localOperands (ILoadLocalRef n) = [n]
localOperands (IStoreLocal n) = [n]
localOperands (IBoxLocal n) = [n]
localOperands (IMakeCellLocal n) = [n]
localOperands (IPrependLocal n) = [n]
localOperands _ = []

captureOperands :: Instr -> [Int]
captureOperands (ILoadCapture n) = [n]
captureOperands (ILoadCaptureRef n) = [n]
captureOperands (IStoreCapture n) = [n]
captureOperands _ = []

funcOperands :: Instr -> [Int]
funcOperands (IPushFunc n) = [n]
funcOperands (IPushClosure n _) = [n]
funcOperands _ = []

terminates :: Instr -> Bool
terminates IReturn = True
terminates (IFail _) = True
terminates (IJump _) = True
terminates _ = False

stackDelta :: Instr -> Int
stackDelta i =
  case i of
    IPushInt _ -> 1
    IPushFloat _ -> 1
    IPushStr _ -> 1
    IPushSym _ -> 1
    IPushBool _ -> 1
    IPushNil -> 1
    IPushFunc _ -> 1
    IPushBuiltin _ -> 1
    IPushClosure _ k -> 1 - k
    ILoadLocal _ -> 1
    ILoadLocalRef _ -> 1
    ILoadCapture _ -> 1
    ILoadCaptureRef _ -> 1
    ILoadGlobal _ -> 1
    IStoreLocal _ -> -1
    IStoreCapture _ -> -1
    IStoreGlobal _ -> -1
    ICall n -> -n
    ITailCall n -> -(n + 1)
    IReturn -> -1
    IPop -> -1
    IDup -> 1
    ISwap -> 0
    IJump _ -> 0
    IJumpIfFalse _ -> -1
    IJumpIfTrue _ -> -1
    ILabel _ -> 0
    IAdd -> -1
    ISub -> -1
    IMul -> -1
    IDiv -> -1
    IMod -> -1
    IPow -> -1
    IConcat -> -1
    ICons -> -1
    INeg -> 0
    INot -> 0
    IEq -> -1
    INe -> -1
    ILt -> -1
    IGt -> -1
    ILe -> -1
    IGe -> -1
    IMakeList n -> 1 - n
    IMakeDict n -> 1 - 2 * n
    IIndex -> -1
    IStoreIndex -> -2
    IHead -> 0
    ITail -> 0
    ILength -> 0
    IReverseList -> 0
    IToS -> 0
    IWrite n -> 1 - n
    IWrite0 n -> 1 - n
    IMethod _ n -> -n
    IRange _ -> -1
    IBoxLocal _ -> 0
    IMakeCellLocal _ -> 1
    IPrependLocal _ -> -1
    IListLenEq _ -> 0
    IListLenAtLeast _ -> 0
    ISliceFrom _ -> 0
    IIsNonEmpty -> 0
    IFail _ -> 0
    IDeref -> 0

minStackNeeded :: Instr -> Int
minStackNeeded i = max 0 (negate (stackDelta i))

abstractStack :: [Instr] -> Either (Int, String) (Map Int Int)
abstractStack instrs = run Map.empty [(0, 0)]
  where
    indexed = zip [0 ..] instrs
    n = length instrs
    run heights [] = Right heights
    run heights ((pc, h) : work)
      | pc < 0 || pc >= n = Left (pc, "program counter out of range")
      | otherwise =
          case Map.lookup pc heights of
            Just existing
              | existing == h -> run heights work
              | otherwise -> Left (pc, "inconsistent stack height: " ++ show existing ++ " vs " ++ show h)
            Nothing ->
              let ins = instrs !! pc
              in if h < minStackNeeded ins
                   then Left (pc, "stack underflow: need " ++ show (minStackNeeded ins) ++ ", have " ++ show h ++ " at " ++ show ins)
                   else
                     let h' = h + stackDelta ins
                         heights' = Map.insert pc h heights
                         successors =
                           case ins of
                             IReturn -> []
                             IFail _ -> []
                             IJump t -> [(t, h')]
                             IJumpIfFalse t -> [(t, h'), (pc + 1, h')]
                             IJumpIfTrue t -> [(t, h'), (pc + 1, h')]
                             _ -> if pc + 1 < n then [(pc + 1, h')] else []
                     in run heights' (successors ++ work)

verifyProgram :: Array Int Code -> [VerifyError]
verifyProgram codes =
  concat
    [ verifyCode idx nFuncs (codes ! idx)
    | idx <- [lo .. hi]
    ]
  where
    (lo, hi) = bounds codes
    nFuncs = hi - lo + 1

renderVerifyErrors :: [VerifyError] -> String
renderVerifyErrors [] = "bytecode verification passed"
renderVerifyErrors errs = unlines
  [ "verification failed (" ++ show (length errs) ++ " error(s)):"
  ] ++ concatMap render errs
  where
    render (VerifyError f pc msg) =
      "  function #" ++ show f ++ " at pc " ++ show pc ++ ": " ++ msg