module Middle.Verify (verifyMiddle) where

import Data.List (foldl')
import Data.Set (Set)
import qualified Data.Set as Set
import Middle.IR

verifyMiddle :: MIRProg -> [String]
verifyMiddle p
  | null (mpFuncs p) = ["program has no functions"]
  | otherwise = dupErrs ++ entryErrs ++ concatMap checkFunc (mpFuncs p)
  where
    names = map mfName (mpFuncs p)
    dupErrs = goDup Set.empty names
    entryErrs
      | any (== mpEntry p) names = []
      | otherwise = ["entry function not found: " ++ mpEntry p]
    goDup _ [] = []
    goDup seen (n : ns)
      | Set.member n seen = ("duplicate function name: " ++ n) : goDup seen ns
      | otherwise = goDup (Set.insert n seen) ns

checkFunc :: MIRFunc -> [String]
checkFunc f = case mfOpaque f of
  Just _ -> []
  Nothing -> blockErrs ++ labelErrs ++ trapErrs ++ singleErrs ++ useErrs
  where
    pre = "function " ++ mfName f ++ ": "
    blocks = mfBlocks f
    lbls = map mbLabel blocks
    lblSet = Set.fromList lbls
    allInstrs = concatMap mbInstrs blocks
    allTerms = map mbTerm blocks
    localNames = Set.fromList (map mvName (mfLocals f))
    paramSet = Set.fromList (map mvName (mfParams f))
    defNames = map mvName (mfParams f) ++ concatMap (map mvName . instrDefs) allInstrs
    anyDefSet = Set.fromList defNames
    blockErrs
      | null blocks = [pre ++ "no blocks"]
      | otherwise = []
    labelErrs = dupLabelErrs ++ targetErrs
    dupLabelErrs = goDupL Set.empty lbls
    targetErrs = concatMap checkTarget blocks
    checkTarget b =
      let targets = termTargets (mbTerm b) ++ concatMap phiTargets (mbInstrs b)
      in [pre ++ "undefined label " ++ t | t <- targets, not (Set.member t lblSet)]
    trapErrs =
      [pre ++ "empty trap reason" | t <- allTerms, termIsEmptyTrap t]
    singleErrs =
      [pre ++ "value defined twice: " ++ n
       | n <- dupList (filter (`Set.notMember` localNames) defNames)]
    useErrs = scanBlocks Set.empty blocks
    goDupL _ [] = []
    goDupL seen (l : ls)
      | Set.member l seen = (pre ++ "duplicate block label: " ++ l) : goDupL seen ls
      | otherwise = goDupL (Set.insert l seen) ls
    dupList xs = goD Set.empty xs
    goD _ [] = []
    goD seen (x : xs)
      | Set.member x seen = x : goD seen xs
      | otherwise = goD (Set.insert x seen) xs
    termTargets t = case t of
      MBr l -> [l]
      MBrCond _ a b -> [a, b]
      _ -> []
    phiTargets i = case i of
      MPhi _ edges -> map snd edges
      _ -> []
    termIsEmptyTrap t = case t of
      MTrap r -> null r
      _ -> False
    scanBlocks _ [] = []
    scanBlocks defined (b : bs) =
      let (defined1, ie1) = scanInstrs defined (mbInstrs b)
          te1 = concatMap (\u -> useErr1 u defined1) (termUses (mbTerm b))
          ie2 = scanBlocks defined1 bs
      in ie1 ++ te1 ++ ie2
    scanInstrs defined [] = (defined, [])
    scanInstrs defined (i : is) =
      let ue = concatMap (\u -> useErr1 u defined) (instrUses i)
          defined' = foldl' (\s d -> Set.insert d s) defined (map mvName (instrDefs i))
          (defined'', ie) = scanInstrs defined' is
      in (defined'', ue ++ ie)
    useErr1 u defined
      | Set.member (mvName u) defined = []
      | Set.member (mvName u) paramSet = []
      | not (Set.member (mvName u) anyDefSet) = []
      | otherwise = [pre ++ "use of " ++ mvName u ++ " before definition"]
