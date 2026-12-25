module Optimize.Optimize (optimizeInstrs, copyPropagate, selectedPasses, pipeline, optSpec, commaSplit) where

import VM.VM
import Optimize.Fold (foldPass)
import Optimize.Algebraic (algebraicPass)
import Optimize.Peephole (peepholePass)
import Optimize.Strength (strengthPass)
import Optimize.Lambda (lambdaPass)
import Optimize.CSE (csePass)
import Data.List (foldl', nub)
import qualified Data.Map as Map
import qualified Data.Set as Set
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Data.Int (Int64)

optimizeInstrs :: [Instr] -> [Instr]
optimizeInstrs instrs = go (6 :: Int) instrs
  where
    go 0 xs = xs
    go k xs =
      let xs' = pipeline xs
      in if xs' == xs then xs else go (k - 1 :: Int) xs'

pipeline :: [Instr] -> [Instr]
pipeline = seqPasses (map snd selectedPasses)

seqPasses :: [([Instr] -> [Instr])] -> ([Instr] -> [Instr])
seqPasses ps xs = foldl (\acc f -> f acc) xs ps

allPasses :: [(String, [Instr] -> [Instr])]
allPasses =
  [ ("fold", foldPass)
  , ("algebraic", algebraicPass)
  , ("strength", strengthPass)
  , ("peephole", peepholePass)
  , ("copyprop", copyPropagate)
  , ("cse", csePass)
  , ("deadloads", eliminateDeadLoads)
  , ("lambda", lambdaPass)
  , ("jumpthreads", jumpThreads)
  , ("deadcode", deadCode)
  ]

selectedPasses :: [(String, [Instr] -> [Instr])]
selectedPasses = case optSpec of
  Nothing -> allPasses
  Just s
    | s == "off" -> []
    | s == "full" -> allPasses
    | otherwise -> [ np | np@(name, _) <- allPasses, name `elem` commaSplit s ]

commaSplit :: String -> [String]
commaSplit s = case break (== ',') s of
  (a, []) -> [a]
  (a, _:r) -> a : commaSplit r

optSpec :: Maybe String
optSpec = unsafePerformIO (lookupEnv "RASK_OPT")
{-# NOINLINE optSpec #-}



-- runs on symbolic label ids; resolveInstrs maps them to absolute pcs later
copyPropagate :: [Instr] -> [Instr]
copyPropagate = go Map.empty Set.empty
  where
    go aliases boxed [] = []
    go aliases boxed xs@(i : rest) = case xs of
      (ILoadLocal src : IStoreLocal dst : r)
        | src /= dst
        , not (Set.member dst boxed) ->
            let filtered = Map.filter (/= dst) aliases
                cleaned = Map.delete dst filtered
                aliases' = Map.insert dst src cleaned
            in i : IStoreLocal dst : go aliases' boxed r
      _ -> case i of
        ILoadLocal n
          | Just src <- Map.lookup n aliases ->
              ILoadLocal src : go (Map.update (const Nothing) n aliases) boxed rest
        IMakeCellLocal n -> i : go Map.empty (Set.insert n boxed) rest
        IBoxLocal n -> i : go Map.empty (Set.insert n boxed) rest
        IStoreLocal _ -> i : go Map.empty boxed rest
        IStoreGlobal _ -> i : go Map.empty boxed rest
        IStoreCapture _ -> i : go Map.empty boxed rest
        IStoreIndex -> i : go Map.empty boxed rest
        IPrependLocal _ -> i : go Map.empty boxed rest
        ICall _ -> i : go Map.empty boxed rest
        ITailCall _ -> i : go Map.empty boxed rest
        IMethod _ _ -> i : go Map.empty boxed rest
        IJump _ -> i : go Map.empty boxed rest
        IJumpIfFalse _ -> i : go Map.empty boxed rest
        IJumpIfTrue _ -> i : go Map.empty boxed rest
        ILabel _ -> i : go Map.empty boxed rest
        IReturn -> i : go Map.empty boxed rest
        _ -> i : go aliases boxed rest

eliminateDeadLoads :: [Instr] -> [Instr]
eliminateDeadLoads = foldStep
  where
    foldStep [] = []
    foldStep xs@(i : rest) = case (i, rest) of
      (push, IPop : r)
        | isPurePush push -> foldStep r
      _ -> i : foldStep rest
    isPurePush instr = case instr of
      IPushInt _ -> True
      IPushFloat _ -> True
      IPushStr _ -> True
      IPushSym _ -> True
      IPushBool _ -> True
      IPushNil -> True
      ILoadLocal _ -> True
      ILoadGlobal _ -> True
      ILoadCapture _ -> True
      _ -> False

jumpThreads :: [Instr] -> [Instr]
jumpThreads instrs = map thread instrs
  where
    labelJumps = foldl' collect Map.empty (pairs instrs)
    pairs xs = zip xs (drop 1 xs)
    collect m (ILabel l, IJump l2) = Map.insert l l2 m
    collect m _ = m
    chase = go Set.empty
    go visited cur
      | Set.member cur visited = cur
      | otherwise = case Map.lookup cur labelJumps of
          Just nxt | nxt /= cur -> go (Set.insert cur visited) nxt
          _ -> cur
    thread (IJump l) = IJump (chase l)
    thread (IJumpIfFalse l) = IJumpIfFalse (chase l)
    thread (IJumpIfTrue l) = IJumpIfTrue (chase l)
    thread other = other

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
                ITailCall _ -> i : go False rest
                _ -> i : go live rest

cleanupUnreferencedLabels :: [Instr] -> [Instr]
cleanupUnreferencedLabels instrs = filter keep instrs
  where
    targets =
      nub [ l | IJump l <- instrs ]
        ++ nub [ l | IJumpIfFalse l <- instrs ]
        ++ nub [ l | IJumpIfTrue l <- instrs ]
    keep (ILabel l) = l `elem` targets
    keep _ = True
