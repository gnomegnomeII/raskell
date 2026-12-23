module BackendGHC.BackendGHC where

import HIR.HIR
import AST.AST (Type (..), Effect (..), Lit (..))
import qualified Data.Text as T
import Data.List (intercalate)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

emitGHC :: HIRProg -> String
emitGHC prog = unlines
  [ "{-# LANGUAGE Strict #-}"
  , "{-# LANGUAGE OverloadedRecordDot #-}"
  , "{-# LANGUAGE OverloadedStrings #-}"
  , "{-# LANGUAGE TypeApplications #-}"
  , "{-# LANGUAGE ScopedTypeVariables #-}"
  , "{-# LANGUAGE GADTs #-}"
  , "{-# LANGUAGE DataKinds #-}"
  , "{-# LANGUAGE KindSignatures #-}"
  , "{-# LANGUAGE FlexibleContexts #-}"
  , "{-# LANGUAGE FlexibleInstances #-}"
  , "{-# LANGUAGE MultiParamTypeClasses #-}"
  , "{-# LANGUAGE FunctionalDependencies #-}"
  , "{-# LANGUAGE UndecidableInstances #-}"
  , "{-# LANGUAGE AllowAmbiguousTypes #-}"
  , "{-# LANGUAGE ConstraintKinds #-}"
  , "{-# LANGUAGE PolyKinds #-}"
  , "{-# LANGUAGE RankNTypes #-}"
  , "{-# LANGUAGE TypeFamilies #-}"
  , "{-# LANGUAGE LambdaCase #-}"
  , "{-# LANGUAGE BlockArguments #-}"
  , "{-# LANGUAGE OverloadedLabels #-}"
  , "{-# LANGUAGE DuplicateRecordFields #-}"
  , "{-# LANGUAGE RecordWildCards #-}"
  , ""
  , "module RaskellGenerated where"
  , ""
  , "import qualified Data.Text as T"
  , "import qualified Data.ByteString as BS"
  , "import qualified Data.Map.Strict as Map"
  , "import qualified Data.Set as Set"
  , "import Control.Monad.ST"
  , "import Control.Monad.IO.Class"
  , "import Data.IORef"
  , "import Data.STRef"
  , "import Data.Functor.Identity"
  , "import GHC.Exts (IsList(..))"
  , ""
  , "type String = T.Text"
  , "type Bytes = BS.ByteString"
  , "type List a = [a]"
  , "type Dict k v = Map.Map k v"
  , ""
  , "data Result e a = Ok a | Err e"
  , "  deriving (Show, Eq)"
  , ""
  , "pattern (?) :: Result e a -> a"
  , "pattern x ?= Ok x"
  , ""
  , "runResult :: Result e a -> Either e a"
  , "runResult (Ok x) = Right x"
  , "runResult (Err e) = Left e"
  , ""
  , concatMap emitTop prog
  ]

emitTop :: HIRTop -> String
emitTop (HTBind b) = emitBind b
emitTop (HTType name ty) = emitTypeDef name ty
emitTop (HTEffect name effs) = emitEffectDef name effs
emitTop (HTForeign name ty) = emitForeign name ty
emitTop (HTStmt e) = emitExpr e

emitTypeDef :: String -> Type -> String
emitTypeDef name ty = unlines
  [ "type " ++ name ++ " = " ++ emitType ty
  , ""
  ]

emitEffectDef :: String -> [Effect] -> String
emitEffectDef name effs = unlines
  [ "type " ++ name ++ " = " ++ intercalate " | " (map emitEffect effs)
  , ""
  ]

emitForeign :: String -> Type -> String
emitForeign name ty = unlines
  [ "foreign import ccall \"" ++ name ++ "\" " ++ name ++ " :: " ++ emitType ty
  , ""
  ]

emitBind :: HIRBind -> String
emitBind b = unlines
  [ hbName b ++ " :: " ++ emitType (TyFun (map hpType (hbParams b)) (TyAny))
  , hbName b ++ " " ++ unwords (map hpName (hbParams b)) ++ " = " ++ emitExpr (hbBody b)
  , ""
  ]

emitParam :: HIRParam -> String
emitParam p = hpName p ++ " :: " ++ emitType (hpType p)

emitExpr :: HIRExpr -> String
emitExpr (HLit l) = emitLit l
emitExpr (HVar n _) = n
emitExpr (HGlobal n _) = n
emitExpr (HList es _) = "[" ++ intercalate ", " (map emitExpr es) ++ "]"
emitExpr (HDict es _ _) = "Map.fromList [" ++ intercalate ", " [ "(" ++ emitExpr k ++ ", " ++ emitExpr v ++ ")" | (k, v) <- es ] ++ "]"
emitExpr (HRecord fs _) = "Record { " ++ intercalate ", " [ n ++ " = " ++ emitExpr e | (n, e) <- fs ] ++ " }"
emitExpr (HRange a b incl _) = "[" ++ emitExpr a ++ " .." ++ (if incl then "" else " " ) ++ emitExpr b ++ "]"
emitExpr (HInterp ps _) = "T.concat [" ++ intercalate ", " [ either (show) emitExpr p | p <- ps ] ++ "]"
emitExpr (HLambda params body _ _) = "\\" ++ unwords (map hpName params) ++ " -> " ++ emitExpr body
emitExpr (HCall f args _ _) = emitExpr f ++ " " ++ unwords (map emitArg args)
emitExpr (HInfix op a b _) = "(" ++ emitExpr a ++ " " ++ ghcOp op ++ " " ++ emitExpr b ++ ")"
emitExpr (HMethod r name args _ _) = "(" ++ emitExpr r ++ ")." ++ name ++ (if null args then "" else " " ++ unwords (map emitArg args))
emitExpr (HIndex a b _) = "(" ++ emitExpr a ++ " !! " ++ emitExpr b ++ ")"
emitExpr (HStoreIndex a b c _) = emitExpr a ++ " // [(" ++ emitExpr b ++ ", " ++ emitExpr c ++ ")]"
emitExpr (HIf c a b _) = "(if " ++ emitExpr c ++ " then " ++ emitExpr a ++ " else " ++ emitExpr b ++ ")"
emitExpr (HCase s alts _) = "case " ++ emitExpr s ++ " of\n" ++ unlines [ "  " ++ emitPat p ++ " -> " ++ emitExpr b | (p, _, b) <- alts ]
emitExpr (HLet binds body _) = "let\n" ++ unlines (map ("  " ++) (map emitBind binds)) ++ "in " ++ emitExpr body
emitExpr (HLetRec binds body _) = "let rec\n" ++ unlines (map ("  " ++) (map emitBind binds)) ++ "in " ++ emitExpr body
emitExpr (HSeq es _) = "do\n" ++ unlines (map ("  " ++) (map emitExpr es))
emitExpr (HAssign n e _) = n ++ " := " ++ emitExpr e
emitExpr (HVarDecl n _ e mut _) = (if mut then "mut " else "") ++ "let " ++ n ++ " = " ++ emitExpr e
emitExpr (HVarMut n _ e mut _) = "mut let " ++ n ++ " = " ++ emitExpr e
emitExpr (HSet n e _) = n ++ " := " ++ emitExpr e
emitExpr (HRef e _) = "ref " ++ emitExpr e
emitExpr (HDeref e _) = "!" ++ emitExpr e
emitExpr (HRaw s es _) = "{-# RAW " ++ s ++ " #-} (" ++ unwords (map emitExpr es) ++ ")"
emitExpr (HRawBlock es _) = "{-# RAW_BLOCK #-} do\n" ++ unlines (map ("  " ++) (map emitExpr es))
emitExpr (HTypeAs e ty) = "(" ++ emitExpr e ++ " :: " ++ emitType ty ++ ")"
emitExpr (HTry e var h _) = "catch (" ++ emitExpr e ++ ") \\" ++ var ++ " -> " ++ emitExpr h
emitExpr (HThrow e _) = "throw " ++ emitExpr e
emitExpr (HWith e effs _) = "withEffects [" ++ intercalate ", " (map emitEffect effs) ++ "] " ++ emitExpr e
emitExpr (HStructuralAccess e field _) = emitExpr e ++ "." ++ field
emitExpr (HStructuralUpdate e field v _) = emitExpr e ++ " { " ++ field ++ " = " ++ emitExpr v ++ " }"
emitExpr (HRegionEnter reg e _) = "region " ++ rName reg ++ " $ " ++ emitExpr e
emitExpr (HRegionExit r _) = "endRegion " ++ r
emitExpr (HAlloc n _) = "allocBytes " ++ show n
emitExpr (HFree e _) = "freeBytes " ++ emitExpr e

emitPat :: HIRPat -> String
emitPat (HPVar n) = n
emitPat (HPTypedVar n _) = n
emitPat HPWild = "_"
emitPat (HPLit l) = emitLit l
emitPat (HPListPat ps) = "[" ++ intercalate ", " (map emitPat ps) ++ "]"
emitPat (HPConsPat a b) = emitPat a ++ " : " ++ emitPat b
emitPat (HPRestPat p) = "..." ++ emitPat p
emitPat (HPRecordPat fs) = "Record { " ++ intercalate ", " [ n ++ " = " ++ emitPat p | (n, p) <- fs ] ++ " }"

emitLit :: Lit -> String
emitLit (LInt n) = show n
emitLit (LFloat d) = show d
emitLit (LStr s) = "T.pack " ++ show s
emitLit (LBool b) = if b then "True" else "False"
emitLit (LSym s) = ":" ++ s
emitLit LNil = "[]"

emitType :: Type -> String
emitType TyInt = "Int"
emitType TyFloat = "Double"
emitType TyBool = "Bool"
emitType TyStr = "String"
emitType TySym = "Symbol"
emitType TyNil = "()"
emitType TyAny = "Any"
emitType (TyVar n) = n
emitType (TyList t) = "[" ++ emitType t ++ "]"
emitType (TyDict k v) = "Dict " ++ emitType k ++ " " ++ emitType v
emitType (TyFun as r) = "(" ++ intercalate " -> " (map emitType as) ++ " -> " ++ emitType r ++ ")"
emitType (TyRecord fs) = "Record { " ++ intercalate ", " [ n ++ " :: " ++ emitType t | (n, t) <- fs ] ++ " }"
emitType (TyUnion ts) = intercalate " | " (map emitType ts)
emitType (TyRef t) = "Ref " ++ emitType t
emitType (TyEff es) = "Effect (" ++ intercalate ", " (map emitEffect es) ++ ")"
emitType TyBottom = "Void"

emitEffect :: Effect -> String
emitEffect EIO = "IO"
emitEffect (EState n) = "State " ++ n
emitEffect EException = "Exception"
emitEffect (ECustom n) = n
emitEffect EAlloc = "Alloc"
emitEffect ERead = "Read"
emitEffect EWrite = "Write"

emitArg :: HIRExpr -> String
emitArg e@(HLit _) = emitExpr e
emitArg e@(HVar _ _) = emitExpr e
emitArg e@(HGlobal _ _) = emitExpr e
emitArg e = "(" ++ emitExpr e ++ ")"

ghcOp :: String -> String
ghcOp "!=" = "/="
ghcOp "/=" = "/="
ghcOp "%" = "`mod`"
ghcOp "++" = "<>"
ghcOp op = op
