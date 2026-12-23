module Optimize.Optimize where

import VM.VM
import Data.List (foldl')
import qualified Data.Map as Map

optimizeInstrs :: [Instr] -> [Instr]
optimizeInstrs = deadCode . jumpThreads . constantFold

constantFold :: [Instr] -> [Instr]
constantFold instrs =
  let folded = foldOnce instrs
  in if length folded == length instrs then folded else constantFold folded

foldOnce :: [Instr] -> [Instr]
foldOnce (IPushInt a : IPushInt b : IAdd : rest) = IPushInt (a + b) : foldOnce rest
foldOnce (IPushInt a : IPushInt b : ISub : rest) = IPushInt (a - b) : foldOnce rest
foldOnce (IPushInt a : IPushInt b : IMul : rest) = IPushInt (a * b) : foldOnce rest
foldOnce (IPushInt a : IPushInt b : IDiv : rest)
  | b /= 0 = IPushInt (a `div` b) : foldOnce rest
foldOnce (IPushInt a : IPushInt b : IMod : rest)
  | b /= 0 = IPushInt (a `mod` b) : foldOnce rest
foldOnce (IPushInt a : IPushInt b : IEq : rest) = IPushBool (a == b) : foldOnce rest
foldOnce (IPushInt a : IPushInt b : INe : rest) = IPushBool (a /= b) : foldOnce rest
foldOnce (IPushInt a : IPushInt b : ILt : rest) = IPushBool (a < b) : foldOnce rest
foldOnce (IPushInt a : IPushInt b : IGt : rest) = IPushBool (a > b) : foldOnce rest
foldOnce (IPushInt a : IPushInt b : ILe : rest) = IPushBool (a <= b) : foldOnce rest
foldOnce (IPushInt a : IPushInt b : IGe : rest) = IPushBool (a >= b) : foldOnce rest
foldOnce (IPushInt a : INeg : rest) = IPushInt (negate a) : foldOnce rest
foldOnce (IPushBool a : INot : rest) = IPushBool (not a) : foldOnce rest
foldOnce (IPushStr a : IPushStr b : IConcat : rest) = IPushStr (a ++ b) : foldOnce rest
foldOnce (IJump l1 : ILabel l2 : rest)
  | l1 == l2 = foldOnce (ILabel l2 : rest)
foldOnce (x : rest) = x : foldOnce rest
foldOnce [] = []

jumpThreads :: [Instr] -> [Instr]
jumpThreads instrs =
  let labelJumps = foldl' collect Map.empty (pairs instrs)
      chase l = case Map.lookup l labelJumps of
        Just l2 | l2 /= l -> chase l2
        _ -> l
  in map (thread chase) instrs
  where
    pairs xs = zip xs (drop 1 xs)
    collect m (ILabel l, IJump l2) = Map.insert l l2 m
    collect m _ = m
    thread chase (IJump l) = IJump (chase l)
    thread chase (IJumpIfFalse l) = IJumpIfFalse (chase l)
    thread chase (IJumpIfTrue l) = IJumpIfTrue (chase l)
    thread _ other = other

deadCode :: [Instr] -> [Instr]
deadCode instrs = go True instrs
  where
    go _ [] = []
    go live (i : rest) =
      case i of
        ILabel _ -> i : go True rest
        _ | not live -> go False rest
          | otherwise ->
              case i of
                IReturn -> i : go False rest
                IFail _ -> i : go False rest
                IJump _ -> i : go False rest
                _ -> i : go live rest

mapLabels :: (Int -> Int) -> Instr -> Instr
mapLabels f (IJump l) = IJump (f l)
mapLabels f (IJumpIfFalse l) = IJumpIfFalse (f l)
mapLabels f (IJumpIfTrue l) = IJumpIfTrue (f l)
mapLabels _ other = other