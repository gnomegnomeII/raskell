module IRVerify.IRVerify where

import BackendLIR.BackendLIR
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.List (foldl')

verifyLIR :: LIRProg -> [String]
verifyLIR prog = entryChecks prog ++ concatMap functionChecks (lpFuncs prog)

entryChecks :: LIRProg -> [String]
entryChecks prog
  | any (\fn -> lfName fn == lpEntry prog) (lpFuncs prog) = []
  | otherwise =
      [ "program: entry function " ++ lpEntry prog ++ " is not defined among: " ++ show (map lfName (lpFuncs prog)) ]

functionChecks :: LIRFunc -> [String]
functionChecks f = labelChecks f ++ nameChecks f ++ offsetChecks f ++ calleeChecks f

labelChecks :: LIRFunc -> [String]
labelChecks f = dupErrs ++ danglingErrs
  where
    fname = lfName f
    body = lfBody f
    labelCounts = foldl' countOne Map.empty body
    countOne m ins = case ins of
      LILabel l -> Map.insertWith (+) l (1 :: Int) m
      _ -> m
    dupErrs =
      [ fname ++ ": label " ++ l ++ " is defined " ++ show c ++ " times (each label must be defined exactly once)"
      | (l, c) <- Map.toList labelCounts
      , c > 1
      ]
    jumpTargets =
      [ t | LIJmp t <- body ] ++ [ t | LIJmpIf t _ _ <- body ] ++ [ t | LIJmpIf _ _ t <- body ]
    danglingErrs =
      [ fname ++ ": jump target " ++ t ++ " is not defined by any LILabel in this function"
      | t <- jumpTargets
      , not (Map.member t labelCounts)
      ]

nameChecks :: LIRFunc -> [String]
nameChecks f = reverse (snd (foldl' step (Set.fromList (lfParams f), []) (zip [0 :: Int ..] (lfBody f))))
  where
    fname = lfName f
    step (defined, acc) (i, ins) =
      let bad = filter (\n -> not (n `Set.member` defined)) (instrUses ins)
          errs = [ fname ++ ": instruction #" ++ show i ++ " " ++ show ins ++ " uses undefined name " ++ n | n <- bad ]
          defined' = case instrDst ins of
            Just d -> Set.insert d defined
            Nothing -> defined
      in (defined', reverse errs ++ acc)

offsetChecks :: LIRFunc -> [String]
offsetChecks f = reverse (snd (foldl' step (Map.empty, []) (zip [0 :: Int ..] (lfBody f))))
  where
    fname = lfName f
    step (sizes, acc) (i, ins) = case ins of
      LIAlloc b n
        | n < 0 ->
            ( Map.insert b n sizes
            , [ fname ++ ": instruction #" ++ show i ++ " LIAlloc " ++ b ++ " has negative size " ++ show n ] ++ acc
            )
        | otherwise -> (Map.insert b n sizes, acc)
      LILoad _ b o -> (sizes, boundsErrs i b o sizes ++ acc)
      LIStore b o _ -> (sizes, boundsErrs i b o sizes ++ acc)
      _ -> (sizes, acc)
    boundsErrs i b o sizes = case Map.lookup b sizes of
      Just sz
        | o < 0 || o >= sz ->
            [ fname ++ ": instruction #" ++ show i ++ " accesses " ++ b ++ "[" ++ show o ++ "] outside allocation of size " ++ show sz ]
      _ -> []

calleeChecks :: LIRFunc -> [String]
calleeChecks f = concat (zipWith one [0 :: Int ..] (lfBody f))
  where
    fname = lfName f
    one i ins = case ins of
      LICall _ fn _
        | null fn -> [ fname ++ ": instruction #" ++ show i ++ " LICall has an empty callee name" ]
      LITailCall fn _
        | null fn -> [ fname ++ ": instruction #" ++ show i ++ " LITailCall has an empty callee name" ]
      _ -> []

instrDst :: LIRInstr -> Maybe String
instrDst i = case i of
  LIConst d _ -> Just d
  LIFConst d _ -> Just d
  LIStr d _ -> Just d
  LISym d _ -> Just d
  LINil d -> Just d
  LIMove d _ -> Just d
  LIAdd d _ _ -> Just d
  LISub d _ _ -> Just d
  LIMul d _ _ -> Just d
  LIDiv d _ _ -> Just d
  LIMod d _ _ -> Just d
  LINeg d _ -> Just d
  LIEq d _ _ -> Just d
  LINEq d _ _ -> Just d
  LILt d _ _ -> Just d
  LIGt d _ _ -> Just d
  LILe d _ _ -> Just d
  LIGe d _ _ -> Just d
  LIAnd d _ _ -> Just d
  LIOr d _ _ -> Just d
  LINot d _ -> Just d
  LICall d _ _ -> Just d
  LIApplyClosure d _ _ -> Just d
  LIRef d _ -> Just d
  LIDeref d _ -> Just d
  LIAlloc d _ -> Just d
  LILoad d _ _ -> Just d
  LILoadIx d _ _ -> Just d
  LILoadField d _ _ -> Just d
  LIStructNew d _ -> Just d
  LIStructGet d _ _ -> Just d
  LIMakeClosure d _ _ -> Just d
  LIRange d _ _ _ -> Just d
  _ -> Nothing

instrUses :: LIRInstr -> [String]
instrUses i = case i of
  LIMove _ s -> [s]
  LIAdd _ a b -> [a, b]
  LISub _ a b -> [a, b]
  LIMul _ a b -> [a, b]
  LIDiv _ a b -> [a, b]
  LIMod _ a b -> [a, b]
  LINeg _ a -> [a]
  LIEq _ a b -> [a, b]
  LINEq _ a b -> [a, b]
  LILt _ a b -> [a, b]
  LIGt _ a b -> [a, b]
  LILe _ a b -> [a, b]
  LIGe _ a b -> [a, b]
  LIAnd _ a b -> [a, b]
  LIOr _ a b -> [a, b]
  LINot _ a -> [a]
  LIJmpIf _ c _ -> [c]
  LICall _ _ as -> as
  LITailCall _ as -> as
  LIRet r -> [r]
  LIFree p -> [p]
  LILoad _ b _ -> [b]
  LIStore b _ s -> [b, s]
  LILoadIx _ b x -> [b, x]
  LIStoreIx b x s -> [b, x, s]
  LILoadField _ o _ -> [o]
  LIStoreField o _ s -> [o, s]
  LIRef _ s -> [s]
  LIDeref _ s -> [s]
  LIStructGet _ _ o -> [o]
  LIStructSet o _ s -> [o, s]
  LIMakeClosure _ _ cs -> cs
  LIApplyClosure _ cl as -> cl : as
  LIRange _ a b _ -> [a, b]
  _ -> []
