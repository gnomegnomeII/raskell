module Debug.Disasm
  ( disassemble
  , disassembleProg
  , callGraph
  , compileTrace
  ) where

import VM.VM (Code (..), Instr (..))
import Optimize.StackCheck (effPop, effPush)
import qualified Data.Map as Map
import qualified Data.Array as Array
import Data.List (foldl')
import Data.Maybe (fromMaybe)

disassemble :: Map.Map Int Code -> Int -> Code -> String
disassemble codes _idx code = unlines (rows ++ [footer])
  where
    instrs = codeInstrsList code
    depths = simulateDepths instrs
    leadPcs = leaderPcs instrs
    paired = zip3 [0 :: Int ..] instrs depths
    bodyOf (pc, i, _) = blockIndent (elem pc leadPcs) ++ show pc ++ ": " ++ show i
    annOf (_, i, d) = annString d (stackDeltaOf i)
    maxBody = foldl' max 0 (map (length . bodyOf) paired)
    maxAnn = foldl' max 0 (map (length . annOf) paired)
    rows =
      [ rstrip (padTo maxBody (bodyOf t) ++ "  " ++ padTo maxAnn (annOf t) ++ noteSep notePart ++ backEdgeMark t)
      | t <- paired
      , let notePart = fromMaybe "" (noteFor codes instrs (snd3 t))
      ]
    noteSep s = if null s then "" else "  " ++ s
    backEdgeMark (pc, i, _) = if isBackEdgeAt pc i then " [back-edge]" else ""
    footer =
      "; blocks=" ++ show (length leadPcs)
        ++ " backedges=" ++ show (countBackEdges instrs)
        ++ " callsites=" ++ show (countCalls instrs)

disassembleProg :: Map.Map Int Code -> String
disassembleProg codes = concatMap one (Map.toList codes)
  where
    one (i, code) = headerLine i code ++ "\n" ++ disassemble codes i code
    headerLine i code =
      "-- func " ++ show i ++ " " ++ codeName code
        ++ " arity=" ++ show (codeArity code)
        ++ " locals=" ++ show (codeNLocals code)
        ++ " captures=" ++ show (codeNCaptures code)

callGraph :: Map.Map Int Code -> Map.Map Int [Int]
callGraph codes = Map.map calleesOf codes
  where
    calleesOf code = sortNub (concatMap calleeOf (codeInstrsList code))
    calleeOf i = case i of
      IPushFunc k -> [k]
      IPushClosure k _ -> [k]
      _ -> []

compileTrace :: Map.Map Int Code -> String
compileTrace codes = concatMap one (Map.toList codes)
  where
    one (i, code) =
      show i ++ ": " ++ codeName code
        ++ " arity=" ++ show (codeArity code)
        ++ " locals=" ++ show (codeNLocals code)
        ++ " captures=" ++ show (codeNCaptures code)
        ++ " instrs=" ++ show (length (codeInstrsList code)) ++ "\n"

codeInstrsList :: Code -> [Instr]
codeInstrsList code = elemsHelper (codeInstrs code)

elemsHelper :: Array.Array Int Instr -> [Instr]
elemsHelper a = map snd (Array.assocs a)

simulateDepths :: [Instr] -> [Int]
simulateDepths = go 0
  where
    go _ [] = []
    go d (i : rest) = d : go (d + effPush i - effPop i) rest

stackDeltaOf :: Instr -> Int
stackDeltaOf i = effPush i - effPop i

annString :: Int -> Int -> String
annString d delta = "[" ++ show d ++ ":" ++ signed delta ++ "]"
  where
    signed x = if x >= 0 then '+' : show x else show x

jumpTargetOf :: Instr -> Maybe Int
jumpTargetOf i = case i of
  IJump t -> Just t
  IJumpIfFalse t -> Just t
  IJumpIfTrue t -> Just t
  _ -> Nothing

isCondJump :: Instr -> Bool
isCondJump i = case i of
  IJumpIfFalse _ -> True
  IJumpIfTrue _ -> True
  _ -> False

isCallInstr :: Instr -> Bool
isCallInstr i = case i of
  ICall _ -> True
  ITailCall _ -> True
  _ -> False

leaderPcs :: [Instr] -> [Int]
leaderPcs instrs = nubOrd (inRangeTargets ++ condFalls)
  where
    count = length instrs
    inRange t = t >= 0 && t < count
    inRangeTargets = [t | i <- instrs, Just t <- [jumpTargetOf i], inRange t]
    condFalls = [pc + 1 | (pc, i) <- zip [0 ..] instrs, isCondJump i, pc + 1 < count]

isBackEdgeAt :: Int -> Instr -> Bool
isBackEdgeAt pc i = case jumpTargetOf i of
  Just t -> t <= pc
  Nothing -> False

countBackEdges :: [Instr] -> Int
countBackEdges instrs =
  foldl' (\acc (pc, i) -> if isBackEdgeAt pc i then acc + 1 else acc) 0 (zip [0 ..] instrs)

countCalls :: [Instr] -> Int
countCalls instrs =
  foldl' (\acc i -> if isCallInstr i then acc + 1 else acc) 0 instrs

instrAt :: [Instr] -> Int -> Maybe Instr
instrAt instrs k
  | k < 0 = Nothing
  | otherwise = case drop k instrs of
      (x : _) -> Just x
      [] -> Nothing

noteFor :: Map.Map Int Code -> [Instr] -> Instr -> Maybe String
noteFor codes instrs i = case i of
  IJump t -> jumpNote t
  IJumpIfFalse t -> jumpNote t
  IJumpIfTrue t -> jumpNote t
  IPushFunc k -> Just (funcNote k)
  IPushClosure k _ -> Just (funcNote k)
  ICall k -> Just ("; call arity " ++ show k)
  ITailCall k -> Just ("; call arity " ++ show k)
  _ -> Nothing
  where
    jumpNote t = case instrAt instrs t of
      Just target -> Just ("; -> " ++ show t ++ ": " ++ show target)
      Nothing -> Just "; -> DELETED-PC"
    funcNote k = case Map.lookup k codes of
      Just c -> "; " ++ codeName c ++ " idx=" ++ show k
      Nothing -> "; <func-unknown> idx=" ++ show k

blockIndent :: Bool -> String
blockIndent True = "> "
blockIndent False = "  "

padTo :: Int -> String -> String
padTo w s = s ++ replicate (w - length s) ' '

rstrip :: String -> String
rstrip s = foldr step "" s
  where
    step c acc
      | c == ' ' && null acc = ""
      | otherwise = c : acc

nubOrd :: [Int] -> [Int]
nubOrd xs = go [] xs
  where
    go _ [] = []
    go acc (x : rest)
      | elem x acc = go acc rest
      | otherwise = x : go (x : acc) rest

sortNub :: [Int] -> [Int]
sortNub xs = go [] xs
  where
    go acc [] = acc
    go acc (x : rest) = go (insertSorted x acc) rest
    insertSorted x [] = [x]
    insertSorted x (y : ys)
      | x == y = y : ys
      | x < y = x : y : ys
      | otherwise = y : insertSorted x ys

snd3 :: (a, b, c) -> b
snd3 (_, b, _) = b
