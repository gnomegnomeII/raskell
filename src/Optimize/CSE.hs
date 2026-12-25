module Optimize.CSE (csePass, CseKey (..), Operand (..)) where

import VM.VM
import qualified Data.Map as Map
import Data.List (foldl')
import Data.Int (Int64)

data Operand
  = OInt Int64
  | OFloat Double
  | OStr String
  | OSym String
  | OBool Bool
  | ONil
  | OLoc Int
  deriving (Show, Eq, Ord)

data CseKey = CseKey [Operand] String
  deriving (Show, Eq, Ord)

csePass :: [Instr] -> [Instr]
csePass = go Map.empty Map.empty
  where
    go _ _ [] = []
    go avail deps xs@(x : rest)
      | isResetInstr x = x : go Map.empty Map.empty rest
      | IStoreLocal t <- x =
          let avail' = invalidateStore t avail deps
              deps' = Map.delete t deps
          in x : go avail' deps' rest
      | otherwise = case xs of
          (x1 : x2 : op : more)
            | Just o1 <- operandOf x1
            , Just o2 <- operandOf x2
            , Just opName <- binOpName op
            -> let key = CseKey [o1, o2] opName
               in case more of
                    (IStoreLocal t : afterStore) ->
                      let avail' = recordAt key t avail deps
                      in x1 : x2 : op : IStoreLocal t : go avail' (addKeyDeps key deps) afterStore
                    _ -> case Map.lookup key avail of
                      Just t -> ILoadLocal t : go avail deps more
                      Nothing -> x1 : x2 : op : go avail deps more
          (x1 : op : more)
            | Just o1 <- operandOf x1
            , Just opName <- unOpName op
            -> let key = CseKey [o1] opName
               in case more of
                    (IStoreLocal t : afterStore) ->
                      let avail' = recordAt key t avail deps
                      in x1 : op : IStoreLocal t : go avail' (addKeyDeps key deps) afterStore
                    _ -> case Map.lookup key avail of
                      Just t -> ILoadLocal t : go avail deps more
                      Nothing -> x1 : op : go avail deps more
          _ -> x : go avail deps rest

operandOf :: Instr -> Maybe Operand
operandOf instr = case instr of
  IPushInt n -> Just (OInt n)
  IPushFloat d -> Just (OFloat d)
  IPushStr s -> Just (OStr s)
  IPushSym s -> Just (OSym s)
  IPushBool b -> Just (OBool b)
  IPushNil -> Just ONil
  ILoadLocal n -> Just (OLoc n)
  _ -> Nothing

binOpName :: Instr -> Maybe String
binOpName instr = case instr of
  IAdd -> Just "+"
  ISub -> Just "-"
  IMul -> Just "*"
  IDiv -> Just "/"
  IMod -> Just "%"
  IPow -> Just "**"
  IConcat -> Just "++"
  ICons -> Just ":"
  IEq -> Just "=="
  INe -> Just "/="
  ILt -> Just "<"
  IGt -> Just ">"
  ILe -> Just "<="
  IGe -> Just ">="
  IIndex -> Just "[]"
  _ -> Nothing

unOpName :: Instr -> Maybe String
unOpName instr = case instr of
  INeg -> Just "neg"
  INot -> Just "not"
  IToS -> Just "tos"
  IHead -> Just "head"
  ITail -> Just "tail"
  ILength -> Just "len"
  IReverseList -> Just "rev"
  _ -> Nothing

isResetInstr :: Instr -> Bool
isResetInstr instr = case instr of
  ILabel _ -> True
  IJump _ -> True
  IJumpIfFalse _ -> True
  IJumpIfTrue _ -> True
  IReturn -> True
  IFail _ -> True
  ICall _ -> True
  ITailCall _ -> True
  IMethod _ _ -> True
  IStoreGlobal _ -> True
  IStoreCapture _ -> True
  IStoreIndex -> True
  IWrite _ -> True
  IWrite0 _ -> True
  IBoxLocal _ -> True
  IMakeCellLocal _ -> True
  IPrependLocal _ -> True
  IListLenEq _ -> True
  IListLenAtLeast _ -> True
  IDeref -> True
  _ -> False

invalidateStore :: Int -> Map.Map CseKey Int -> Map.Map Int [CseKey] -> Map.Map CseKey Int
invalidateStore t avail deps =
  let avail1 = Map.filter (/= t) avail
      badKeys = Map.findWithDefault [] t deps
      avail2 = foldl' (\m k -> Map.delete k m) avail1 badKeys
  in avail2

recordAt :: CseKey -> Int -> Map.Map CseKey Int -> Map.Map Int [CseKey] -> Map.Map CseKey Int
recordAt key t avail deps =
  let avail1 = invalidateStore t avail deps
  in Map.insert key t avail1

addKeyDeps :: CseKey -> Map.Map Int [CseKey] -> Map.Map Int [CseKey]
addKeyDeps key deps = foldl' (addDep key) deps (operandsOf key)

addDep :: CseKey -> Map.Map Int [CseKey] -> Operand -> Map.Map Int [CseKey]
addDep key deps operand = case operand of
  OLoc n -> Map.insertWith mergeKeys n [key] deps
  _ -> deps
  where
    mergeKeys new old
      | key `elem` old = old
      | otherwise = new ++ old

operandsOf :: CseKey -> [Operand]
operandsOf (CseKey ops _) = ops

cseCandidateCount :: [Instr] -> Int
cseCandidateCount instrs = length (distinctKeys instrs)

distinctKeys :: [Instr] -> [CseKey]
distinctKeys instrs = go Map.empty instrs
  where
    go seen [] = Map.keys seen
    go seen (x : rest) = case xs of
      (x1 : x2 : op : more)
        | Just o1 <- operandOf x1
        , Just o2 <- operandOf x2
        , Just opName <- binOpName op
        -> let key = CseKey [o1, o2] opName
           in go (Map.insert key () seen) more
      (x1 : op : more)
        | Just o1 <- operandOf x1
        , Just opName <- unOpName op
        -> let key = CseKey [o1] opName
           in go (Map.insert key () seen) more
      _ -> go seen rest
      where xs = x : rest

cseMaxKeyLength :: Int
cseMaxKeyLength = 4

cseSummaryLine :: Int -> Int -> String
cseSummaryLine replaced total
  | total == 0 = "cse: no candidates"
  | otherwise = "cse: " ++ show replaced ++ "/" ++ show total ++ " expressions reused"