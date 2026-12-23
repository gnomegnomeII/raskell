module BackendLIR.BackendLIR where

import HIR.HIR
import AST.AST (Type (..), Effect (..), Lit (..))
import Data.List (intercalate)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Int (Int64)
import Data.Word (Word64)

data LIRInstr
  = LIConst Int64
  | LIFConst Double
  | LIStr String
  | LISym String
  | LINil
  | LIMove String String
  | LIAdd String String String
  | LISub String String String
  | LIMul String String String
  | LIDiv String String String
  | LIMod String String String
  | LINeg String String
  | LIEq String String String
  | LINEq String String String
  | LILt String String String
  | LIGt String String String
  | LILe String String String
  | LIGe String String String
  | LIAnd String String String
  | LIOr String String String
  | LINot String String
  | LIJmp String
  | LIJmpIf String String String
  | LILabel String
  | LICall String [String] String
  | LITailCall String [String]
  | LIRet String
  | LIAlloc String Int64
  | LIFree String
  | LILoad String String Int64
  | LIStore String Int64 String
  | LILoadField String String String
  | LIStoreField String String String
  | LIRef String String
  | LIDeref String String
  | LIRegionEnter String
  | LIRegionExit String
  | LIStructNew String [String]
  | LIStructGet String String String
  | LIStructSet String String String
  | LIMakeClosure String String [String]
  | LIApplyClosure String String [String]
  deriving (Show)

data LIRFunc = LIRFunc
  { lfName :: String
  , lfParams :: [String]
  , lfLocals :: [String]
  , lfBody :: [LIRInstr]
  } deriving (Show)

data LIRProg = LIRProg
  { lpFuncs :: [LIRFunc]
  , lpGlobals :: Map String Int64
  , lpStrings :: Map String String
  , lpEntry :: String
  } deriving (Show)

lowerHIR :: HIRProg -> LIRProg
lowerHIR prog = LIRProg
  { lpFuncs = concatMap lowerTop prog
  , lpGlobals = Map.empty
  , lpStrings = Map.empty
  , lpEntry = "main"
  }

lowerTop :: HIRTop -> [LIRFunc]
lowerTop (HTBind b) = [lowerBind b]
lowerTop (HTType _ _) = []
lowerTop (HTEffect _ _) = []
lowerTop (HTForeign _ _) = []
lowerTop (HTStmt e) = [lowerStmt e]

lowerBind :: HIRBind -> LIRFunc
lowerBind b = LIRFunc
  { lfName = hbName b
  , lfParams = map hpName (hbParams b)
  , lfLocals = []
  , lfBody = lowerExpr (hbBody b) "ret"
  }

lowerStmt :: HIRExpr -> LIRFunc
lowerStmt e = LIRFunc
  { lfName = "_stmt_" ++ show (hashExpr e)
  , lfParams = []
  , lfLocals = []
  , lfBody = lowerExpr e "ret"
  }

hashExpr :: HIRExpr -> Int
hashExpr = length . show

lowerExpr :: HIRExpr -> String -> [LIRInstr]
lowerExpr (HLit (LInt n)) dst = [LIConst n, LIMove dst "_tmp0"]
lowerExpr (HLit (LFloat d)) dst = [LIFConst d, LIMove dst "_tmp0"]
lowerExpr (HLit (LStr s)) dst = [LIStr s, LIMove dst "_tmp0"]
lowerExpr (HLit (LSym s)) dst = [LISym s, LIMove dst "_tmp0"]
lowerExpr (HLit LNil) dst = [LINil, LIMove dst "_tmp0"]
lowerExpr (HVar n _) dst = [LIMove dst n]
lowerExpr (HGlobal n _) dst = [LIMove dst n]
lowerExpr (HList es _) dst = [LIAlloc dst (fromIntegral (length es)), LILabel (dst ++ "_list_init")] ++ concatMap (\(i, e) -> lowerExpr e ("_tmp" ++ show i) ++ [LIStore ("_tmp" ++ show i) (fromIntegral i) dst]) (zip [0..] es)
lowerExpr (HDict es _ _) dst = [LIAlloc dst (fromIntegral (length es * 2)), LILabel (dst ++ "_dict_init")] ++ concatMap (\(i, (k, v)) -> lowerExpr k ("_tmpk" ++ show i) ++ lowerExpr v ("_tmpv" ++ show i) ++ [LIStore ("_tmpk" ++ show i) (fromIntegral (i * 2)) dst, LIStore ("_tmpv" ++ show i) (fromIntegral (i * 2 + 1)) dst]) (zip [0..] es)
lowerExpr (HRecord fs _) dst = [LIStructNew dst (map fst fs)] ++ concatMap (\(i, (n, e)) -> lowerExpr e ("_tmp" ++ show i) ++ [LIStoreField ("_tmp" ++ show i) n dst]) (zip [0..] fs)
lowerExpr (HRange a b incl _) dst = lowerExpr a "_start" ++ lowerExpr b "_end" ++ [LILabel (dst ++ "_range"), LIConst (if incl then 0 else 1), LIAdd dst "_start" "_end"]
lowerExpr (HInterp ps _) dst = [LIStr "", LILabel (dst ++ "_interp")] ++ concatMap (\p -> case p of Left s -> [LIStr s, LIAdd dst dst "_tmp"]; Right e -> lowerExpr e "_tmp" ++ [LIStructGet "_tmp" "toString" "_tmp", LIAdd dst dst "_tmp"]) ps
lowerExpr (HLambda params body _ _) dst = [LIMakeClosure dst (hbName $ HIRBind "" TyAny Set.empty params body) (map hpName params)]
lowerExpr (HCall f args _ _) dst = lowerExpr f "_fun" ++ concatMap (\(i, a) -> lowerExpr a ("_arg" ++ show i)) (zip [0..] args) ++ [LIApplyClosure dst "_fun" (map ("_arg" ++) (map show [0..length args - 1]))]
lowerExpr (HInfix op a b _) dst = lowerExpr a "_a" ++ lowerExpr b "_b" ++ [case op of "+" -> LIAdd dst "_a" "_b"; "-" -> LISub dst "_a" "_b"; "*" -> LIMul dst "_a" "_b"; "/" -> LIDiv dst "_a" "_b"; "%" -> LIMod dst "_a" "_b"; "==" -> LIEq dst "_a" "_b"; "!=" -> LINEq dst "_a" "_b"; "<" -> LILt dst "_a" "_b"; ">" -> LIGt dst "_a" "_b"; "<=" -> LILe dst "_a" "_b"; ">=" -> LIGe dst "_a" "_b"; "&&" -> LIAnd dst "_a" "_b"; "||" -> LIOr dst "_a" "_b"; _ -> LIConst 0]
lowerExpr (HMethod r name args _ _) dst = lowerExpr r "_recv" ++ concatMap (\(i, a) -> lowerExpr a ("_arg" ++ show i)) (zip [0..] args) ++ [LICall dst (name : map ("_arg" ++) (map show [0..length args - 1])) "_recv"]
lowerExpr (HIndex a b _) dst = lowerExpr a "_arr" ++ lowerExpr b "_idx" ++ [LILoad dst "_arr" 0]
lowerExpr (HStoreIndex a b c _) dst = lowerExpr a "_arr" ++ lowerExpr b "_idx" ++ lowerExpr c "_val" ++ [LIStore "_arr" 0 "_val"]
lowerExpr (HIf c a b _) dst = lowerExpr c "_cond" ++ [LIJmpIf "then_l" "_cond" "else_l"] ++ [LILabel "then_l"] ++ lowerExpr a dst ++ [LIJmp "endif_l"] ++ [LILabel "else_l"] ++ lowerExpr b dst ++ [LILabel "endif_l"]
lowerExpr (HCase s alts _) dst = lowerExpr s "_scrut" ++ [LILabel "case_l"] ++ concatMap (\(p, _, e) -> lowerExpr e dst ++ [LIJmp "case_l"]) alts
lowerExpr (HLet binds body _) dst = concatMap (lowerBindToInstrs dst) binds ++ lowerExpr body dst
lowerExpr (HLetRec binds body _) dst = concatMap (lowerBindToInstrs dst) binds ++ lowerExpr body dst
lowerExpr (HSeq es _) dst = concatMap (\e -> lowerExpr e dst) es
lowerExpr (HAssign n e _) dst = lowerExpr e n ++ [LIMove dst n]
lowerExpr (HVarDecl n _ e mut _) dst = lowerExpr e n ++ [LIMove dst n]
lowerExpr (HVarMut n _ e mut _) dst = lowerExpr e n ++ [LIMove dst n]
lowerExpr (HSet n e _) dst = lowerExpr e n ++ [LIMove dst n]
lowerExpr (HRef e _) dst = lowerExpr e "_val" ++ [LIRef dst "_val"]
lowerExpr (HDeref e _) dst = lowerExpr e "_ref" ++ [LIDeref dst "_ref"]
lowerExpr (HRaw s es _) dst = concatMap (\e -> lowerExpr e dst) es
lowerExpr (HRawBlock es _) dst = concatMap (\e -> lowerExpr e dst) es
lowerExpr (HTypeAs e ty) dst = lowerExpr e dst
lowerExpr (HTry e var h _) dst = lowerExpr e dst ++ lowerExpr h dst
lowerExpr (HThrow e _) dst = lowerExpr e dst
lowerExpr (HWith e effs _) dst = lowerExpr e dst
lowerExpr (HStructuralAccess e field _) dst = lowerExpr e "_obj" ++ [LIStructGet dst field "_obj"]
lowerExpr (HStructuralUpdate e field v _) dst = lowerExpr e "_obj" ++ lowerExpr v "_val" ++ [LIStructSet "_obj" field "_val"]
lowerExpr (HRegionEnter reg e _) dst = [LIRegionEnter (rName reg)] ++ lowerExpr e dst
lowerExpr (HRegionExit r _) dst = [LIRegionExit r]
lowerExpr (HAlloc n _) dst = [LIAlloc dst (fromIntegral n)]
lowerExpr (HFree e _) dst = lowerExpr e "_ptr" ++ [LIFree "_ptr"]

lowerBindToInstrs :: String -> HIRBind -> [LIRInstr]
lowerBindToInstrs _ b = lowerExpr (hbBody b) (hbName b)

freshLabel :: String -> [LIRInstr] -> String
freshLabel p _ = p ++ "_" ++ show (length p)

emitLIR :: LIRProg -> String
emitLIR prog = unlines
  [ "; Raskell LIR Output"
  , "; Entry: " ++ lpEntry prog
  , ""
  ] ++ concatMap emitFunc (lpFuncs prog)

emitFunc :: LIRFunc -> String
emitFunc f = unlines
  ([ lfName f ++ ":"
   , "  params: " ++ intercalate ", " (lfParams f)
   , "  locals: " ++ intercalate ", " (lfLocals f)
   , "  body:"
   ] ++ map ("    " ++) (map show (lfBody f)) ++ [""])

emitC :: LIRProg -> String
emitC prog = unlines
  [ "#include <stdint.h>"
  , "#include <stdlib.h>"
  , "#include <string.h>"
  , ""
  , "typedef int64_t i64;"
  , "typedef double f64;"
  , "typedef void* ptr;"
  , ""
  ] ++ concatMap emitCFunc (lpFuncs prog)

emitCFunc :: LIRFunc -> String
emitCFunc f = unlines
  ([ "void " ++ lfName f ++ "(" ++ intercalate ", " (map (\p -> "i64 " ++ p) (lfParams f)) ++ ") {"
   ] ++ map ("  " ++) (map emitCInstr (lfBody f)) ++ ["}"])

emitCInstr :: LIRInstr -> String
emitCInstr (LIConst n) = "i64 _tmp = " ++ show n ++ ";"
emitCInstr (LIFConst d) = "f64 _tmp = " ++ show d ++ ";"
emitCInstr (LIStr s) = "ptr _tmp = str_new(" ++ show s ++ ");"
emitCInstr (LISym s) = "ptr _tmp = sym_new(" ++ show s ++ ");"
emitCInstr LINil = "ptr _tmp = nil_new();"
emitCInstr (LIMove dst src) = dst ++ " = " ++ src ++ ";"
emitCInstr (LIAdd dst a b) = dst ++ " = " ++ a ++ " + " ++ b ++ ";"
emitCInstr (LISub dst a b) = dst ++ " = " ++ a ++ " - " ++ b ++ ";"
emitCInstr (LIMul dst a b) = dst ++ " = " ++ a ++ " * " ++ b ++ ";"
emitCInstr (LIDiv dst a b) = dst ++ " = " ++ a ++ " / " ++ b ++ ";"
emitCInstr (LIMod dst a b) = dst ++ " = " ++ a ++ " % " ++ b ++ ";"
emitCInstr (LINeg dst a) = dst ++ " = -" ++ a ++ ";"
emitCInstr (LIEq dst a b) = dst ++ " = (" ++ a ++ " == " ++ b ++ ") ? 1 : 0;"
emitCInstr (LINEq dst a b) = dst ++ " = (" ++ a ++ " != " ++ b ++ ") ? 1 : 0;"
emitCInstr (LILt dst a b) = dst ++ " = (" ++ a ++ " < " ++ b ++ ") ? 1 : 0;"
emitCInstr (LIGt dst a b) = dst ++ " = (" ++ a ++ " > " ++ b ++ ") ? 1 : 0;"
emitCInstr (LILe dst a b) = dst ++ " = (" ++ a ++ " <= " ++ b ++ ") ? 1 : 0;"
emitCInstr (LIGe dst a b) = dst ++ " = (" ++ a ++ " >= " ++ b ++ ") ? 1 : 0;"
emitCInstr (LIAnd dst a b) = dst ++ " = (" ++ a ++ " && " ++ b ++ ") ? 1 : 0;"
emitCInstr (LIOr dst a b) = dst ++ " = (" ++ a ++ " || " ++ b ++ ") ? 1 : 0;"
emitCInstr (LINot dst a) = dst ++ " = (!" ++ a ++ ") ? 1 : 0;"
emitCInstr (LIJmp l) = "goto " ++ l ++ ";"
emitCInstr (LIJmpIf t c f) = "if (" ++ c ++ ") goto " ++ t ++ "; else goto " ++ f ++ ";"
emitCInstr (LILabel l) = l ++ ":"
emitCInstr (LICall dst args _) = dst ++ " = " ++ head args ++ "(" ++ intercalate ", " (tail args) ++ ");"
emitCInstr (LITailCall f args) = "return " ++ f ++ "(" ++ intercalate ", " args ++ ");"
emitCInstr (LIRet r) = "return " ++ r ++ ";"
emitCInstr (LIAlloc dst n) = dst ++ " = alloc(" ++ show n ++ ");"
emitCInstr (LIFree p) = "dealloc(" ++ p ++ ");"
emitCInstr (LILoad dst base off) = dst ++ " = *" ++ base ++ "+" ++ show off ++ ";"
emitCInstr (LIStore base off src) = "*" ++ base ++ "+" ++ show off ++ " = " ++ src ++ ";"
emitCInstr (LILoadField dst obj field) = dst ++ " = " ++ obj ++ "." ++ field ++ ";"
emitCInstr (LIStoreField obj field src) = obj ++ "." ++ field ++ " = " ++ src ++ ";"
emitCInstr (LIRef dst src) = dst ++ " = &" ++ src ++ ";"
emitCInstr (LIDeref dst src) = dst ++ " = *" ++ src ++ ";"
emitCInstr (LIRegionEnter r) = "region_enter(" ++ show r ++ ");"
emitCInstr (LIRegionExit r) = "region_exit(" ++ show r ++ ");"
emitCInstr (LIStructNew dst fields) = dst ++ " = struct_new(" ++ show (length fields) ++ ");"
emitCInstr (LIStructGet dst obj field) = dst ++ " = " ++ obj ++ "." ++ field ++ ";"
emitCInstr (LIStructSet obj field src) = obj ++ "." ++ field ++ " = " ++ src ++ ";"
emitCInstr (LIMakeClosure dst name captures) = dst ++ " = closure_new(" ++ show (map (const ()) captures) ++ ", " ++ intercalate ", " captures ++ ");"
emitCInstr (LIApplyClosure dst fun args) = dst ++ " = closure_apply(" ++ fun ++ ", " ++ intercalate ", " args ++ ");"

emitASM :: LIRProg -> String
emitASM prog = unlines
  [ "; Raskell ASM Output (x86-64)"
  , "section .data"
  ] ++ concatMap emitASMFunc (lpFuncs prog)

emitASMFunc :: LIRFunc -> String
emitASMFunc f = unlines
  ([ "global " ++ lfName f
   , lfName f ++ ":"
   ] ++ map ("  " ++) (map emitASMInstr (lfBody f)) ++ ["  ret"])

emitASMInstr :: LIRInstr -> String
emitASMInstr (LIConst n) = "mov rax, " ++ show n
emitASMInstr (LIFConst d) = "; f64 const " ++ show d
emitASMInstr (LIStr s) = "; string " ++ show s
emitASMInstr (LISym s) = "; symbol " ++ show s
emitASMInstr LINil = "xor rax, rax"
emitASMInstr (LIMove dst src) = "mov " ++ dst ++ ", " ++ src
emitASMInstr (LIAdd dst a b) = "mov rax, " ++ a ++ "\nadd rax, " ++ b ++ "\nmov " ++ dst ++ ", rax"
emitASMInstr (LISub dst a b) = "mov rax, " ++ a ++ "\nsub rax, " ++ b ++ "\nmov " ++ dst ++ ", rax"
emitASMInstr (LIMul dst a b) = "mov rax, " ++ a ++ "\nimul rax, " ++ b ++ "\nmov " ++ dst ++ ", rax"
emitASMInstr (LIDiv dst a b) = "mov rax, " ++ a ++ "\ncqo\nidiv " ++ b ++ "\nmov " ++ dst ++ ", rax"
emitASMInstr (LIMod dst a b) = "mov rax, " ++ a ++ "\ncqo\nidiv " ++ b ++ "\nmov " ++ dst ++ ", rdx"
emitASMInstr (LINeg dst a) = "mov rax, " ++ a ++ "\nneg rax\nmov " ++ dst ++ ", rax"
emitASMInstr (LIEq dst a b) = "mov rax, " ++ a ++ "\ncmp rax, " ++ b ++ "\nsete al\nmovzx rax, al\nmov " ++ dst ++ ", rax"
emitASMInstr (LINEq dst a b) = "mov rax, " ++ a ++ "\ncmp rax, " ++ b ++ "\nsetne al\nmovzx rax, al\nmov " ++ dst ++ ", rax"
emitASMInstr (LILt dst a b) = "mov rax, " ++ a ++ "\ncmp rax, " ++ b ++ "\nsetl al\nmovzx rax, al\nmov " ++ dst ++ ", rax"
emitASMInstr (LIGt dst a b) = "mov rax, " ++ a ++ "\ncmp rax, " ++ b ++ "\nsetg al\nmovzx rax, al\nmov " ++ dst ++ ", rax"
emitASMInstr (LILe dst a b) = "mov rax, " ++ a ++ "\ncmp rax, " ++ b ++ "\nsetle al\nmovzx rax, al\nmov " ++ dst ++ ", rax"
emitASMInstr (LIGe dst a b) = "mov rax, " ++ a ++ "\ncmp rax, " ++ b ++ "\nsetge al\nmovzx rax, al\nmov " ++ dst ++ ", rax"
emitASMInstr (LIAnd dst a b) = "mov rax, " ++ a ++ "\nand rax, " ++ b ++ "\nmov " ++ dst ++ ", rax"
emitASMInstr (LIOr dst a b) = "mov rax, " ++ a ++ "\nor rax, " ++ b ++ "\nmov " ++ dst ++ ", rax"
emitASMInstr (LINot dst a) = "mov rax, " ++ a ++ "\nnot rax\nmov " ++ dst ++ ", rax"
emitASMInstr (LIJmp l) = "jmp " ++ l
emitASMInstr (LIJmpIf t c f) = "test " ++ c ++ ", " ++ c ++ "\njnz " ++ t ++ "\njmp " ++ f
emitASMInstr (LILabel l) = l ++ ":"
emitASMInstr (LICall dst args _) = "call " ++ head args
emitASMInstr (LITailCall f args) = "jmp " ++ f
emitASMInstr (LIRet r) = "mov rax, " ++ r ++ "\nret"
emitASMInstr (LIAlloc dst n) = "mov rdi, " ++ show n ++ "\ncall alloc\nmov " ++ dst ++ ", rax"
emitASMInstr (LIFree p) = "mov rdi, " ++ p ++ "\ncall dealloc"
emitASMInstr (LILoad dst base off) = "mov rax, [" ++ base ++ " + " ++ show off ++ "]\nmov " ++ dst ++ ", rax"
emitASMInstr (LIStore base off src) = "mov rax, " ++ src ++ "\nmov [" ++ base ++ " + " ++ show off ++ "], rax"
emitASMInstr (LILoadField dst obj field) = "; load field " ++ field ++ " from " ++ obj
emitASMInstr (LIStoreField obj field src) = "; store field " ++ field ++ " to " ++ obj
emitASMInstr (LIRef dst src) = "lea rax, [" ++ src ++ "]\nmov " ++ dst ++ ", rax"
emitASMInstr (LIDeref dst src) = "mov rax, [" ++ src ++ "]\nmov " ++ dst ++ ", rax"
emitASMInstr (LIRegionEnter r) = "; region enter " ++ show r
emitASMInstr (LIRegionExit r) = "; region exit " ++ show r
emitASMInstr (LIStructNew dst fields) = "; struct new with " ++ show (length fields)
emitASMInstr (LIStructGet dst obj field) = "; get field " ++ field
emitASMInstr (LIStructSet obj field src) = "; set field " ++ field
emitASMInstr (LIMakeClosure dst name captures) = "; closure " ++ name
emitASMInstr (LIApplyClosure dst fun args) = "; apply closure " ++ fun