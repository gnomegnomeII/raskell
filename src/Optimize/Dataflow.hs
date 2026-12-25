module Optimize.Dataflow
  ( liveAtEntry
  , liveVariablesBackward
  , usedBeforeDef
  , definedLocals
  , readLocals
  , writtenLocals
  , killedBy
  , genedBy
  , ConstProp (..)
  , constPropEq
  , constPropJoin
  , constantPropagation
  , constantLoadSites
  , applyConstantLoads
  , availableExpressions
  , expressionKey
  , reachDefinitions
  , DefPoint (..)
  , useSites
  , defSites
  , livenessOfInstruction
  , blockLiveOut
  , blockLiveIn
  , buildBlockEdges
  , BlockEdge (..)
  ) where

import VM.VM
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import Data.Int (Int64)

liveAtEntry :: [Instr] -> Set.Set Int
liveAtEntry instrs = go Set.empty (reverse instrs) Set.empty
  where
    go _ [] _ = Set.empty
    go acc (instr : rest) written = case instr of
      ILoadLocal n
        | Set.member n written -> go acc rest written
        | otherwise -> Set.insert n (go acc rest written)
      IStoreLocal n -> go acc rest (Set.insert n written)
      IStoreCapture _ -> go acc rest written
      ICall _ -> go acc rest written
      ITailCall _ -> go acc rest written
      IMethod _ _ -> go acc rest written
      IStoreIndex -> go acc rest written
      _ -> go acc rest written

liveVariablesBackward :: [Instr] -> Set.Set Int
liveVariablesBackward instrs = fst (go Set.empty (reverse instrs) Set.empty)
  where
    go written [] acc = (acc, written)
    go written (instr : rest) acc = case instr of
      ILoadLocal n -> go written rest (if Set.member n written then acc else Set.insert n acc)
      IStoreLocal n -> go (Set.insert n written) rest acc
      _ -> go written rest acc

usedBeforeDef :: [Instr] -> Int -> Bool
usedBeforeDef instrs local = go Set.empty instrs
  where
    go _ [] = False
    go defined (instr : rest) = case instr of
      ILoadLocal n | n == local && not (Set.member n defined) -> True
      IStoreLocal n -> go (Set.insert n defined) rest
      _ -> go defined rest

definedLocals :: [Instr] -> Set.Set Int
definedLocals instrs =
  Set.fromList ([ n | IStoreLocal n <- instrs ] ++ [ n | IMakeCellLocal n <- instrs ] ++ [ n | IBoxLocal n <- instrs ])

readLocals :: [Instr] -> Set.Set Int
readLocals instrs =
  Set.fromList ([ n | ILoadLocal n <- instrs ] ++ [ n | ILoadLocalRef n <- instrs ])

writtenLocals :: [Instr] -> Set.Set Int
writtenLocals = definedLocals

killedBy :: Instr -> Set.Set Int
killedBy instr = case instr of
  IStoreLocal n -> Set.singleton n
  IStoreGlobal _ -> Set.empty
  IStoreCapture _ -> Set.empty
  IStoreIndex -> Set.empty
  IBoxLocal n -> Set.singleton n
  IMakeCellLocal n -> Set.singleton n
  IPrependLocal _ -> Set.empty
  _ -> Set.empty

genedBy :: Instr -> Set.Set Int
genedBy instr = case instr of
  ILoadLocal n -> Set.singleton n
  ILoadLocalRef n -> Set.singleton n
  _ -> Set.empty

data ConstProp
  = ConstInt Int64
  | ConstFloat Double
  | ConstBool Bool
  | ConstStr String
  | ConstNil
  | NotConst
  deriving (Show, Eq)

constPropEq :: ConstProp -> ConstProp -> Bool
constPropEq (ConstInt a) (ConstInt b) = a == b
constPropEq (ConstFloat a) (ConstFloat b) = a == b
constPropEq (ConstBool a) (ConstBool b) = a == b
constPropEq (ConstStr a) (ConstStr b) = a == b
constPropEq ConstNil ConstNil = True
constPropEq NotConst _ = True
constPropEq _ NotConst = True
constPropEq _ _ = False

constPropJoin :: ConstProp -> ConstProp -> ConstProp
constPropJoin a b
  | constPropEq a b = a
  | otherwise = NotConst

constantPropagation :: [Instr] -> Map.Map Int ConstProp
constantPropagation instrs = faLocals (fst (simulateFacts instrs))

data Facts = Facts
  { faLocals :: Map.Map Int ConstProp
  , faStack :: [Maybe ConstProp]
  , faSites :: [(Int, ConstProp)]
  }

simulateFacts :: [Instr] -> (Facts, Bool)
simulateFacts instrs = go (Facts Map.empty [] []) instrs
  where
    go acc [] = (acc, False)
    go acc (instr : rest) = case instr of
      IPushInt n -> go (pushFact (Just (ConstInt n)) acc) rest
      IPushFloat d -> go (pushFact (Just (ConstFloat d)) acc) rest
      IPushBool b -> go (pushFact (Just (ConstBool b)) acc) rest
      IPushStr s -> go (pushFact (Just (ConstStr s)) acc) rest
      IPushNil -> go (pushFact (Just ConstNil) acc) rest
      ILoadLocal k ->
        let v = Map.lookup k (faLocals acc)
        in go (pushFact v acc) rest
      IStoreLocal k ->
        let (v, acc') = popFact acc
            locals' = case v of
              Just c -> Map.insert k c (faLocals acc')
              Nothing -> Map.insert k NotConst (faLocals acc')
            acc'' = acc' { faLocals = locals' }
        in go acc'' rest
      IJump _ -> go (clearFacts acc) rest
      IJumpIfFalse _ -> go (clearFacts acc) rest
      IJumpIfTrue _ -> go (clearFacts acc) rest
      ILabel _ -> go (clearFacts acc) rest
      IReturn -> go (clearFacts acc) rest
      _ -> go (clearFacts acc) rest
    pushFact v acc = acc { faStack = v : faStack acc }
    popFact acc = case faStack acc of
      (v : rest) -> (v, acc { faStack = rest })
      [] -> (Nothing, acc)
    clearFacts acc = acc { faStack = [] }

constantLoadSites :: [Instr] -> [(Int, ConstProp)]
constantLoadSites instrs = go 0 (faLocals (fst (simulateFacts instrs))) instrs
  where
    go _ _ [] = []
    go i locals (instr : rest) = case instr of
      ILoadLocal k
        | Just (ConstInt n) <- Map.lookup k locals -> (i, ConstInt n) : go (i + 1) locals rest
        | Just (ConstFloat d) <- Map.lookup k locals -> (i, ConstFloat d) : go (i + 1) locals rest
        | Just (ConstBool b) <- Map.lookup k locals -> (i, ConstBool b) : go (i + 1) locals rest
        | Just (ConstStr s) <- Map.lookup k locals -> (i, ConstStr s) : go (i + 1) locals rest
        | otherwise -> go (i + 1) locals rest
      IStoreLocal k -> go (i + 1) (Map.delete k locals) rest
      IJump _ -> go (i + 1) Map.empty rest
      IJumpIfFalse _ -> go (i + 1) Map.empty rest
      IJumpIfTrue _ -> go (i + 1) Map.empty rest
      ILabel _ -> go (i + 1) Map.empty rest
      IReturn -> go (i + 1) Map.empty rest
      _ -> go (i + 1) locals rest

applyConstantLoads :: [Instr] -> [Instr]
applyConstantLoads instrs = zipWith replace [0 :: Int ..] instrs
  where
    sites = Map.fromList (constantLoadSites instrs)
    replace i instr
      | i `Map.member` sites = case Map.lookup i sites of
          Just (ConstInt n) -> IPushInt n
          Just (ConstFloat d) -> IPushFloat d
          Just (ConstBool b) -> IPushBool b
          Just (ConstStr s) -> IPushStr s
          _ -> instr
      | otherwise = instr

expressionKey :: Instr -> Maybe String
expressionKey instr = case instr of
  IAdd -> Just "+"
  ISub -> Just "-"
  IMul -> Just "*"
  IDiv -> Just "/"
  IMod -> Just "%"
  IPow -> Just "**"
  IEq -> Just "=="
  INe -> Just "/="
  ILt -> Just "<"
  IGt -> Just ">"
  ILe -> Just "<="
  IGe -> Just ">="
  IConcat -> Just "++"
  ICons -> Just ":"
  _ -> Nothing

availableExpressions :: [Instr] -> Set.Set String
availableExpressions instrs =
  foldl' add Set.empty [ k | instr <- instrs, Just k <- [expressionKey instr] ]
  where
    add s k = Set.insert k s

data DefPoint = DefPoint
  { dpLocal :: Int
  , dpIndex :: Int
  } deriving (Show, Eq, Ord)

reachDefinitions :: [Instr] -> Map.Map Int [DefPoint]
reachDefinitions instrs = go Map.empty 0 instrs
  where
    go acc _ [] = acc
    go acc i (instr : rest) = case instr of
      IStoreLocal n -> go (Map.insertWith (++) n [DefPoint n i] acc) (i + 1) rest
      _ -> go acc (i + 1) rest

defSites :: [Instr] -> Map.Map Int [Int]
defSites instrs = go Map.empty 0 instrs
  where
    go acc _ [] = acc
    go acc i (instr : rest) = case instr of
      IStoreLocal n -> go (Map.insertWith (++) n [i] acc) (i + 1) rest
      _ -> go acc (i + 1) rest

useSites :: [Instr] -> Map.Map Int [Int]
useSites instrs = go Map.empty 0 instrs
  where
    go acc _ [] = acc
    go acc i (instr : rest) = case instr of
      ILoadLocal n -> go (Map.insertWith (++) n [i] acc) (i + 1) rest
      ILoadLocalRef n -> go (Map.insertWith (++) n [i] acc) (i + 1) rest
      _ -> go acc (i + 1) rest

livenessOfInstruction :: Instr -> (Set.Set Int, Set.Set Int)
livenessOfInstruction instr = (gen, kill)
  where
    gen = genedBy instr
    kill = killedBy instr

data BlockEdge = BlockEdge
  { beFrom :: Int
  , beTo :: Int
  , beConditional :: Bool
  } deriving (Show, Eq)

buildBlockEdges :: [(Int, [Instr])] -> [BlockEdge]
buildBlockEdges blocks = concatMap edgesFor blocks
  where
    edgesFor (bid, instrs) = case lastInstrOf instrs of
      Just (IJump l) -> [BlockEdge bid (targetOf l) False]
      Just (IJumpIfFalse l) -> [BlockEdge bid (targetOf l) True, BlockEdge bid (fallthroughOf bid) True]
      Just (IJumpIfTrue l) -> [BlockEdge bid (targetOf l) True, BlockEdge bid (fallthroughOf bid) True]
      _ -> [BlockEdge bid (fallthroughOf bid) False]
    targetOf l = case lookupLabel l of
      (x : _) -> x
      [] -> -1
    fallthroughOf bid = fromMaybe (-1) (nextBlockId bid)
    lookupLabel l = fst <$> [ b | b <- blocks, hasLabel b l ]
    hasLabel (_, instrs) l = case instrs of
      (ILabel l' : _) -> l' == l
      _ -> False
    nextBlockId bid =
      let ids = [ b | (b, _) <- blocks ]
      in case [ x | x <- ids, x > bid ] of
           (x : _) -> Just x
           [] -> Nothing

lastInstrOf :: [Instr] -> Maybe Instr
lastInstrOf xs
  | null xs = Nothing
  | otherwise = Just (last xs)

blockLiveOut :: [(Int, [Instr])] -> Int -> Map.Map Int (Set.Set Int) -> Set.Set Int
blockLiveOut blocks bid outMap =
  let succs = [ beTo e | e <- buildBlockEdges blocks, beFrom e == bid ]
  in foldl' (\a s -> Set.union a (fromMaybe Set.empty (Map.lookup s outMap))) Set.empty succs

blockLiveIn :: [(Int, [Instr])] -> Int -> Map.Map Int (Set.Set Int) -> Set.Set Int
blockLiveIn blocks bid inMap =
  case lookup bid blocks of
    Just instrs ->
      let out = fromMaybe Set.empty (Map.lookup bid inMap)
          uses = readLocals instrs
          kills = foldl' (\a i -> Set.union a (killedBy i)) Set.empty instrs
      in Set.union uses (Set.difference out kills)
    Nothing -> Set.empty
