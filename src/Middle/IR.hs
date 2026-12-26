module Middle.IR
  ( MIRVal (..)
  , MIRInstr (..)
  , MIRTerm (..)
  , MIRBlock (..)
  , MROpaque (..)
  , MIRFunc (..)
  , MIRProg (..)
  , mkVal
  , instrDefs
  , instrUses
  , termUses
  , renderMiddle
  ) where

import AST.AST (Type (..))
import Data.Int (Int64)
import Data.List (intercalate)
import HIR.HIR (HIRExpr, HIRBind)

data MIRVal = MIRVal
  { mvName :: String
  , mvType :: Type
  } deriving (Show, Eq)

mkVal :: String -> Type -> MIRVal
mkVal n t = MIRVal n t

data MROpaque
  = MROpaqueBind String HIRBind
  | MROpaqueExpr String HIRExpr
  deriving (Show)

data MIRTerm
  = MBr String
  | MBrCond MIRVal String String
  | MRet MIRVal
  | MTailCall String [MIRVal]
  | MTrap String
  deriving (Show)

data MIRInstr
  = MConst MIRVal Int64
  | MFloat MIRVal Double
  | MStr MIRVal String
  | MSym MIRVal String
  | MNil MIRVal
  | MMove MIRVal MIRVal
  | MAdd MIRVal MIRVal MIRVal
  | MSub MIRVal MIRVal MIRVal
  | MMul MIRVal MIRVal MIRVal
  | MDiv MIRVal MIRVal MIRVal
  | MMod MIRVal MIRVal MIRVal
  | MPow MIRVal MIRVal MIRVal
  | MNeg MIRVal MIRVal
  | MNot MIRVal MIRVal
  | MEq MIRVal MIRVal MIRVal
  | MNe MIRVal MIRVal MIRVal
  | MLt MIRVal MIRVal MIRVal
  | MGt MIRVal MIRVal MIRVal
  | MLe MIRVal MIRVal MIRVal
  | MGe MIRVal MIRVal MIRVal
  | MAnd MIRVal MIRVal MIRVal
  | MOr MIRVal MIRVal MIRVal
  | MConcat MIRVal MIRVal MIRVal
  | MList MIRVal [MIRVal]
  | MDict MIRVal [(MIRVal, MIRVal)]
  | MStructNew MIRVal [String]
  | MStructSet MIRVal String MIRVal
  | MStructGet MIRVal MIRVal String
  | MRange MIRVal MIRVal MIRVal Bool
  | MIndex MIRVal MIRVal MIRVal
  | MStoreIndex MIRVal MIRVal MIRVal
  | MCall MIRVal String [MIRVal]
  | MCallClosure MIRVal MIRVal [MIRVal]
  | MMethod MIRVal String MIRVal [MIRVal]
  | MClosure MIRVal String [MIRVal]
  | MPhi MIRVal [(MIRVal, String)]
  | MRef MIRVal MIRVal
  | MDeref MIRVal MIRVal
  | MAlloc MIRVal Int64
  | MFree MIRVal
  | MRegionEnter String
  | MRegionExit String
  deriving (Show)

data MIRBlock = MIRBlock
  { mbLabel :: String
  , mbInstrs :: [MIRInstr]
  , mbTerm :: MIRTerm
  } deriving (Show)

data MIRFunc = MIRFunc
  { mfName :: String
  , mfParams :: [MIRVal]
  , mfLocals :: [MIRVal]
  , mfBlocks :: [MIRBlock]
  , mfOpaque :: Maybe MROpaque
  } deriving (Show)

data MIRProg = MIRProg
  { mpFuncs :: [MIRFunc]
  , mpEntry :: String
  } deriving (Show)

instrDefs :: MIRInstr -> [MIRVal]
instrDefs i = case i of
  MConst d _ -> [d]
  MFloat d _ -> [d]
  MStr d _ -> [d]
  MSym d _ -> [d]
  MNil d -> [d]
  MMove d _ -> [d]
  MAdd d _ _ -> [d]
  MSub d _ _ -> [d]
  MMul d _ _ -> [d]
  MDiv d _ _ -> [d]
  MMod d _ _ -> [d]
  MPow d _ _ -> [d]
  MNeg d _ -> [d]
  MNot d _ -> [d]
  MEq d _ _ -> [d]
  MNe d _ _ -> [d]
  MLt d _ _ -> [d]
  MGt d _ _ -> [d]
  MLe d _ _ -> [d]
  MGe d _ _ -> [d]
  MAnd d _ _ -> [d]
  MOr d _ _ -> [d]
  MConcat d _ _ -> [d]
  MList d _ -> [d]
  MDict d _ -> [d]
  MStructNew d _ -> [d]
  MStructSet _ _ _ -> []
  MStructGet d _ _ -> [d]
  MRange d _ _ _ -> [d]
  MIndex d _ _ -> [d]
  MStoreIndex _ _ _ -> []
  MCall d _ _ -> [d]
  MCallClosure d _ _ -> [d]
  MMethod d _ _ _ -> [d]
  MClosure d _ _ -> [d]
  MPhi d _ -> [d]
  MRef d _ -> [d]
  MDeref d _ -> [d]
  MAlloc d _ -> [d]
  MFree _ -> []
  MRegionEnter _ -> []
  MRegionExit _ -> []

instrUses :: MIRInstr -> [MIRVal]
instrUses i = case i of
  MConst _ _ -> []
  MFloat _ _ -> []
  MStr _ _ -> []
  MSym _ _ -> []
  MNil _ -> []
  MMove _ s -> [s]
  MAdd _ a b -> [a, b]
  MSub _ a b -> [a, b]
  MMul _ a b -> [a, b]
  MDiv _ a b -> [a, b]
  MMod _ a b -> [a, b]
  MPow _ a b -> [a, b]
  MNeg _ a -> [a]
  MNot _ a -> [a]
  MEq _ a b -> [a, b]
  MNe _ a b -> [a, b]
  MLt _ a b -> [a, b]
  MGt _ a b -> [a, b]
  MLe _ a b -> [a, b]
  MGe _ a b -> [a, b]
  MAnd _ a b -> [a, b]
  MOr _ a b -> [a, b]
  MConcat _ a b -> [a, b]
  MList _ vs -> vs
  MDict _ kvs -> concatMap (\(k, v) -> [k, v]) kvs
  MStructNew _ _ -> []
  MStructSet o _ v -> [o, v]
  MStructGet _ o _ -> [o]
  MRange _ a b _ -> [a, b]
  MIndex _ a b -> [a, b]
  MStoreIndex a b v -> [a, b, v]
  MCall _ _ as -> as
  MCallClosure _ c as -> c : as
  MMethod _ _ r as -> r : as
  MClosure _ _ cs -> cs
  MPhi _ edges -> map fst edges
  MRef _ s -> [s]
  MDeref _ s -> [s]
  MAlloc _ _ -> []
  MFree p -> [p]
  MRegionEnter _ -> []
  MRegionExit _ -> []

termUses :: MIRTerm -> [MIRVal]
termUses t = case t of
  MBr _ -> []
  MBrCond c _ _ -> [c]
  MRet v -> [v]
  MTailCall _ as -> as
  MTrap _ -> []

renderMiddle :: MIRProg -> String
renderMiddle p =
  "program entry=" ++ mpEntry p ++ "\n" ++ concatMap renderFunc (mpFuncs p)

renderFunc :: MIRFunc -> String
renderFunc f = case mfOpaque f of
  Just op ->
    "func " ++ mfName f ++ " [opaque: " ++ renderOpaque op ++ "]\n"
  Nothing ->
    "func " ++ mfName f ++ "\n" ++
    "  params: " ++ orDash (map mvName (mfParams f)) ++ "\n" ++
    "  locals: " ++ orDash (map mvName (mfLocals f)) ++ "\n" ++
    concatMap renderBlock (mfBlocks f)

renderOpaque :: MROpaque -> String
renderOpaque op = case op of
  MROpaqueBind r _ -> r
  MROpaqueExpr r _ -> r

renderBlock :: MIRBlock -> String
renderBlock b =
  "  block " ++ mbLabel b ++ "\n" ++
  concatMap (\i -> "    " ++ show i ++ "\n") (mbInstrs b) ++
  "    " ++ show (mbTerm b) ++ "\n"

orDash :: [String] -> String
orDash [] = "-"
orDash xs = intercalate ", " xs
