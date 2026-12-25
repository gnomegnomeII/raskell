module Optimize.Classify
  ( StackEffect (..)
  , stackEffectOf
  , stackEffect
  , Purity (..)
  , purityOf
  , isPure
  , hasSideEffects
  , SideEffect (..)
  , sideEffectsOf
  , instrKind
  , InstrKind (..)
  , isJump
  , isConditionalJump
  , isUnconditionalJump
  , isLabel
  , isPush
  , isLoad
  , isStore
  , isCall
  , isBinaryOp
  , isUnaryOp
  , isComparison
  , isArithmetic
  , popCount
  , pushCount
  , netStack
  , instructionCost
  , isTerminator
  , definesLocal
  , readsLocal
  , readsGlobal
  , writesGlobal
  , capturesVariable
  , usesLabel
  , labelTargets
  , jumpTargets
  , referencedLabels
  , purePushInstructions
  , deadLoadEliminable
  , commutativeOp
  , associativeOp
  , identityElement
  , absorbingElement
  , opPrecedenceClass
  , PrecedenceClass (..)
  ) where

import VM.VM

data StackEffect = StackEffect
  { sePop :: Int
  , sePush :: Int
  } deriving (Show, Eq)

stackEffectOf :: Instr -> StackEffect
stackEffectOf instr = case instr of
  IPushInt _ -> StackEffect 0 1
  IPushFloat _ -> StackEffect 0 1
  IPushStr _ -> StackEffect 0 1
  IPushSym _ -> StackEffect 0 1
  IPushBool _ -> StackEffect 0 1
  IPushNil -> StackEffect 0 1
  ILoadLocal _ -> StackEffect 0 1
  ILoadLocalRef _ -> StackEffect 0 1
  ILoadCapture _ -> StackEffect 0 1
  ILoadCaptureRef _ -> StackEffect 0 1
  ILoadGlobal _ -> StackEffect 0 1
  IStoreLocal _ -> StackEffect 1 0
  IStoreCapture _ -> StackEffect 1 0
  IStoreGlobal _ -> StackEffect 1 0
  IPushFunc _ -> StackEffect 0 1
  IPushBuiltin _ -> StackEffect 0 1
  IPushClosure _ n -> StackEffect n 1
  ICall n -> StackEffect (n + 1) 1
  ITailCall n -> StackEffect (n + 1) 1
  IReturn -> StackEffect 1 1
  IPop -> StackEffect 1 0
  IDup -> StackEffect 1 2
  ISwap -> StackEffect 2 2
  IJump _ -> StackEffect 0 0
  IJumpIfFalse _ -> StackEffect 1 0
  IJumpIfTrue _ -> StackEffect 1 0
  ILabel _ -> StackEffect 0 0
  IAdd -> StackEffect 2 1
  ISub -> StackEffect 2 1
  IMul -> StackEffect 2 1
  IDiv -> StackEffect 2 1
  IMod -> StackEffect 2 1
  IPow -> StackEffect 2 1
  IConcat -> StackEffect 2 1
  ICons -> StackEffect 2 1
  INeg -> StackEffect 1 1
  INot -> StackEffect 1 1
  IEq -> StackEffect 2 1
  INe -> StackEffect 2 1
  ILt -> StackEffect 2 1
  IGt -> StackEffect 2 1
  ILe -> StackEffect 2 1
  IGe -> StackEffect 2 1
  IMakeList n -> StackEffect n 1
  IMakeDict n -> StackEffect (2 * n) 1
  IIndex -> StackEffect 2 1
  IStoreIndex -> StackEffect 3 0
  IHead -> StackEffect 1 1
  ITail -> StackEffect 1 1
  ILength -> StackEffect 1 1
  IReverseList -> StackEffect 1 1
  IToS -> StackEffect 1 1
  IWrite n -> StackEffect n 0
  IWrite0 n -> StackEffect n 0
  IMethod _ n -> StackEffect (n + 1) 1
  IRange _ -> StackEffect 2 1
  IBoxLocal _ -> StackEffect 0 0
  IMakeCellLocal _ -> StackEffect 0 0
  IPrependLocal _ -> StackEffect 1 0
  IListLenEq n -> StackEffect 1 1
  IListLenAtLeast n -> StackEffect 1 1
  ISliceFrom n -> StackEffect 1 1
  IIsNonEmpty -> StackEffect 1 1
  IFail _ -> StackEffect 0 0
  IDeref -> StackEffect 1 1

stackEffect :: Instr -> (Int, Int)
stackEffect instr = let StackEffect p s = stackEffectOf instr in (p, s)

data Purity = Pure | SideEffecting
  deriving (Show, Eq)

purityOf :: Instr -> Purity
purityOf instr = case sideEffectsOf instr of
  [] -> Pure
  _ -> SideEffecting

isPure :: Instr -> Bool
isPure instr = null (sideEffectsOf instr)

hasSideEffects :: Instr -> Bool
hasSideEffects instr = not (null (sideEffectsOf instr))

data SideEffect
  = WritesLocal Int
  | WritesGlobal Int
  | WritesCapture Int
  | CallsFunction
  | CallsMethod String
  | PerformsIO
  | MayThrow
  | MutatesIndex
  | BoxesLocal Int
  | AllocatesClosure
  deriving (Show, Eq)

sideEffectsOf :: Instr -> [SideEffect]
sideEffectsOf instr = case instr of
  IStoreLocal i -> [WritesLocal i]
  IStoreGlobal i -> [WritesGlobal i]
  IStoreCapture i -> [WritesCapture i]
  ICall _ -> [CallsFunction]
  ITailCall _ -> [CallsFunction]
  IMethod name _ -> [CallsMethod name]
  IWrite _ -> [PerformsIO]
  IWrite0 _ -> [PerformsIO]
  IStoreIndex -> [MutatesIndex]
  IBoxLocal i -> [BoxesLocal i]
  IMakeCellLocal i -> [BoxesLocal i]
  IPushClosure _ _ -> [AllocatesClosure]
  IPop -> []
  IDup -> []
  ISwap -> []
  _ -> []

data InstrKind
  = KPush
  | KLoad
  | KStore
  | KCall
  | KJump
  | KCondJump
  | KUncondJump
  | KLabel
  | KBinary
  | KUnary
  | KCompare
  | KControl
  | KOther
  deriving (Show, Eq)

instrKind :: Instr -> InstrKind
instrKind instr = case instr of
  IPushInt _ -> KPush
  IPushFloat _ -> KPush
  IPushStr _ -> KPush
  IPushSym _ -> KPush
  IPushBool _ -> KPush
  IPushNil -> KPush
  IPushFunc _ -> KPush
  IPushBuiltin _ -> KPush
  IPushClosure _ _ -> KPush
  ILoadLocal _ -> KLoad
  ILoadLocalRef _ -> KLoad
  ILoadCapture _ -> KLoad
  ILoadCaptureRef _ -> KLoad
  ILoadGlobal _ -> KLoad
  IStoreLocal _ -> KStore
  IStoreCapture _ -> KStore
  IStoreGlobal _ -> KStore
  IStoreIndex -> KStore
  ICall _ -> KCall
  ITailCall _ -> KCall
  IMethod _ _ -> KCall
  IJump _ -> KUncondJump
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
  IRange _ -> KBinary
  INeg -> KUnary
  INot -> KUnary
  IToS -> KUnary
  IHead -> KUnary
  ITail -> KUnary
  ILength -> KUnary
  IReverseList -> KUnary
  IDeref -> KUnary
  IIsNonEmpty -> KUnary
  IEq -> KCompare
  INe -> KCompare
  ILt -> KCompare
  IGt -> KCompare
  ILe -> KCompare
  IGe -> KCompare
  IReturn -> KControl
  IFail _ -> KControl
  IJump _ -> KControl
  _ -> KOther

isJump :: Instr -> Bool
isJump instr = case instrKind instr of
  KJump -> True
  KCondJump -> True
  KUncondJump -> True
  _ -> False

isConditionalJump :: Instr -> Bool
isConditionalJump (IJumpIfFalse _) = True
isConditionalJump (IJumpIfTrue _) = True
isConditionalJump _ = False

isUnconditionalJump :: Instr -> Bool
isUnconditionalJump (IJump _) = True
isUnconditionalJump _ = False

isLabel :: Instr -> Bool
isLabel (ILabel _) = True
isLabel _ = False

isPush :: Instr -> Bool
isPush instr = instrKind instr == KPush

isLoad :: Instr -> Bool
isLoad instr = instrKind instr == KLoad

isStore :: Instr -> Bool
isStore instr = instrKind instr == KStore

isCall :: Instr -> Bool
isCall instr = case instrKind instr of
  KCall -> True
  _ -> False

isBinaryOp :: Instr -> Bool
isBinaryOp instr = case instrKind instr of
  KBinary -> True
  _ -> False

isUnaryOp :: Instr -> Bool
isUnaryOp instr = case instrKind instr of
  KUnary -> True
  _ -> False

isComparison :: Instr -> Bool
isComparison instr = instrKind instr == KCompare

isArithmetic :: Instr -> Bool
isArithmetic instr = case instr of
  IAdd -> True
  ISub -> True
  IMul -> True
  IDiv -> True
  IMod -> True
  IPow -> True
  INeg -> True
  _ -> False

popCount :: Instr -> Int
popCount instr = sePop (stackEffectOf instr)

pushCount :: Instr -> Int
pushCount instr = sePush (stackEffectOf instr)

netStack :: Instr -> Int
netStack instr = sePush (stackEffectOf instr) - sePop (stackEffectOf instr)

isTerminator :: Instr -> Bool
isTerminator (IReturn) = True
isTerminator (IFail _) = True
isTerminator (IJump _) = True
isTerminator (ITailCall _) = True
isTerminator _ = False

definesLocal :: Instr -> Maybe Int
definesLocal (IStoreLocal i) = Just i
definesLocal (IMakeCellLocal i) = Just i
definesLocal (IBoxLocal i) = Just i
definesLocal _ = Nothing

readsLocal :: Instr -> Maybe Int
readsLocal (ILoadLocal i) = Just i
readsLocal (ILoadLocalRef i) = Just i
readsLocal _ = Nothing

readsGlobal :: Instr -> Maybe Int
readsGlobal (ILoadGlobal i) = Just i
readsGlobal _ = Nothing

writesGlobal :: Instr -> Maybe Int
writesGlobal (IStoreGlobal i) = Just i
writesGlobal _ = Nothing

capturesVariable :: Instr -> Maybe Int
capturesVariable (ILoadCapture i) = Just i
capturesVariable (ILoadCaptureRef i) = Just i
capturesVariable (IStoreCapture i) = Just i
capturesVariable _ = Nothing

usesLabel :: Instr -> Maybe Int
usesLabel (IJump l) = Just l
usesLabel (IJumpIfFalse l) = Just l
usesLabel (IJumpIfTrue l) = Just l
usesLabel _ = Nothing

labelTargets :: [Instr] -> [Int]
labelTargets instrs = [ l | ILabel l <- instrs ]

jumpTargets :: [Instr] -> [Int]
jumpTargets instrs = [ l | Just l <- map usesLabel instrs ]

referencedLabels :: [Instr] -> [Int]
referencedLabels instrs = jumpTargets instrs

purePushInstructions :: [Instr -> Bool]
purePushInstructions =
  [ \i -> case i of IPushInt _ -> True; _ -> False
  , \i -> case i of IPushFloat _ -> True; _ -> False
  , \i -> case i of IPushStr _ -> True; _ -> False
  , \i -> case i of IPushSym _ -> True; _ -> False
  , \i -> case i of IPushBool _ -> True; _ -> False
  , \i -> case i of IPushNil -> True; _ -> False
  , \i -> case i of ILoadLocal _ -> True; _ -> False
  , \i -> case i of ILoadGlobal _ -> True; _ -> False
  , \i -> case i of ILoadCapture _ -> True; _ -> False
  , \i -> case i of IToS -> True; _ -> False
  ]

deadLoadEliminable :: Instr -> Bool
deadLoadEliminable instr = case instr of
  IPushInt _ -> True
  IPushFloat _ -> True
  IPushStr _ -> True
  IPushSym _ -> True
  IPushBool _ -> True
  IPushNil -> True
  ILoadLocal _ -> True
  ILoadGlobal _ -> True
  ILoadCapture _ -> True
  IToS -> True
  _ -> False

commutativeOp :: String -> Bool
commutativeOp op = op `elem` ["+", "*", "==", "!="]

associativeOp :: String -> Bool
associativeOp op = op `elem` ["+", "*"]

identityElement :: String -> Maybe Integer
identityElement op = case op of
  "+" -> Just 0
  "*" -> Just 1
  _ -> Nothing

absorbingElement :: String -> Maybe Integer
absorbingElement op = case op of
  "*" -> Just 0
  _ -> Nothing

data PrecedenceClass
  = PWeak
  | PMultiplicative
  | PAdditive
  | PShift
  | PComparison
  | PEquality
  | PLogical
  deriving (Show, Eq, Ord)

opPrecedenceClass :: String -> PrecedenceClass
opPrecedenceClass op = case op of
  "*" -> PMultiplicative
  "/" -> PMultiplicative
  "%" -> PMultiplicative
  "+" -> PAdditive
  "-" -> PAdditive
  "<<" -> PShift
  ">>" -> PShift
  "<" -> PComparison
  ">" -> PComparison
  "<=" -> PComparison
  ">=" -> PComparison
  "==" -> PEquality
  "/=" -> PEquality
  "!=" -> PEquality
  "&&" -> PLogical
  "||" -> PLogical
  _ -> PWeak

instructionCost :: Instr -> Int
instructionCost instr = case instrKind instr of
  KPush -> 1
  KLoad -> 1
  KStore -> 2
  KCall -> 8
  KJump -> 1
  KCondJump -> 2
  KUncondJump -> 1
  KLabel -> 0
  KBinary -> 2
  KUnary -> 1
  KCompare -> 2
  KControl -> 1
  KOther -> 2
