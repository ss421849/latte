{-# LANGUAGE OverloadedStrings #-}

module LLVMCodeGen where

import Data.List (intercalate)
import qualified Data.Map as M

import AbsLatte

import Control.Monad.Trans
import Control.Monad
import Control.Monad.Trans.State.Strict

import BackendTypes (
  BinOp (..), 
  UnaryOp (..), 
  Function (..), 
  Operand (..), 
  Quad (..),
  Phi (..),
  GlobConst (..),
  FnDefB, 
  BasicBlock (..),
  op2type
  )

type SymbolTable = M.Map Ident Operand

-- | Typ reprezentujący stan generatora kodu LLVM.
data LLVMState = LLVMState { 
    instructions :: String, -- ^ Lista wygenerowanych instrukcji
    functions :: FnDefB,
    currentFunction :: String
}

-- | Początkowy stan generatora kodu LLVM.
initialLLVMState :: LLVMState
initialLLVMState = LLVMState {
    instructions = "",
    functions = M.empty,
    currentFunction = ""
}

type GlobalLLVM a = StateT LLVMState IO a 

-- | Funkcja pomocnicza do tworzenia nowego tymczasowego rejestru.

-- | Funkcja pomocnicza do dodawania nowej instrukcji do listy instrukcji.
emitLLVM :: String -> GlobalLLVM ()
emitLLVM instr = modify $ \st -> st { instructions = (instructions st) ++ instr }

-- | Funkcja pomocnicza do mapowania naszych Operandów na LLVM Operand. 
op2Str :: Operand -> String
op2Str (Reg str n _) = "%" ++ str ++ show n
op2Str (ConstInt n) = show n
op2Str (ConstStr _ n) = "@str" ++ (show n)
op2Str (ConstBool b) = if b then "1" else "0"
op2Str (Dummy n) = "#Dummy" ++ show n

op2StrWithType :: Operand -> String
op2StrWithType (Reg str n t) = (type2str t) ++ " %" ++ str ++ show n
op2StrWithType (ConstInt n) = "i32 " ++ (show n)
op2StrWithType (ConstStr _ n) = "i8* @str" ++ (show n) 
op2StrWithType (ConstBool b) = "i1 " ++ (if b then "1" else "0")
op2StrWithType (Dummy n) = "#Dummy" ++ show n

type2str :: Type -> String
type2str (Int _) = "i32"
type2str (Bool _) = "i1"
type2str (Str _) = "i8*"
type2str (Void _) = "void"

opType2Str :: Operand -> String
opType2Str op = (type2str . op2type) op

-- | Funkcja generująca kod LLVM dla jednej instrukcji czwórkowej.
genQuad :: Quad -> GlobalLLVM ()
genQuad (BinOp op x y z) = do
  let x' = op2Str x
      y' = op2Str y
      z' = op2Str z
      operation = case op of
        Add -> "add i32"
        Sub -> "sub i32"
        Mul -> "mul i32"
        QDiv -> "sdiv i32"
        QMod -> "srem i32"
        And -> "and i1"
        Or  -> "or i1"
        Lt  -> "icmp slt i32"
        Le  -> "icmp sle i32"
        Gt  -> "icmp sgt i32"
        Ge  -> "icmp sge i32"
        Eq  -> "icmp eq " ++ (opType2Str y)
        Ne  -> "icmp ne i32"
      in emitLLVM ("\t" ++ x' ++ " = " ++ operation ++ " " ++ y' ++ ", " ++ z' ++ "\n")

genQuad (UnaryOp op x y) =
  let x' = op2Str x
      y' = op2Str y
      operation = case op of
        UNeg -> "sub i32 0, "
        UNot -> "xor i1 1, "
  in emitLLVM ("\t" ++ x' ++ " = " ++ operation ++ y' ++ "\n")

-- genQuad (Jump label) = emitLLVM ("\tbr label %" ++ label ++ "\n")

-- genQuad (CondJump x label1 label2) =
--   let x' = op2Str x
--   in emitLLVM ("\tbr i1 " ++ x' ++ ", label %" ++ label1 ++ ", label %" ++ label2 ++ "\n")

-- genQuad (Label label) = emitLLVM (label ++ ":\n")

genQuad (Call x t fname args) =
  let args' = intercalate ", " (map (\arg -> op2StrWithType arg) args)
      x' = op2Str x
      t' = type2str t
      assign = case t of
          (Void _) -> ""
          _ -> x' ++ " = "
  in emitLLVM ("\t" ++ assign ++ "call " ++ t' ++ " @" ++ fname ++ "(" ++ args' ++ ")\n")

genQuad (Return (Just x)) =
  let x' = op2StrWithType x
  in emitLLVM ("\tret " ++ x' ++ "\n")

genQuad (Return Nothing) =
  emitLLVM "\tret void\n"

genQuad (GetPtr x n t y) =
  let x' = op2Str x
      y' = op2Str y
      t' = "i8"
  in emitLLVM ("\t" ++ x' ++ " = getelementptr inbounds [" ++ (show n) ++ " x " ++ t' ++ "], [" ++ show n ++ " x " ++ t' ++ "]* " ++ y' ++ ", i32 0, i32 0\n")

genQuad (DummyAdd x y z) =
  let x' = op2Str x
      y' = op2Str y
      z' = op2Str z
      t = opType2Str x
  in emitLLVM $ "\t" ++ x' ++ " = add " ++ t ++ " " ++ y' ++ ", " ++ z' ++ "\n"
-- genQuad (Phi reg pairs) = do
--   let reg' = op2Str reg
--       pairs' = intercalate ", " (map (\(op, label) -> "[" ++ op2Str op ++ ", %" ++ label ++ "]") pairs)
--   emitLLVM ("\t" ++ reg' ++ " = phi " ++ (opType2Str reg) ++ "  " ++ pairs' ++ "\n")

genQuads :: [Quad] -> GlobalLLVM ()
genQuads [] = return ()
genQuads (q:qs) = do
  genQuad q
  genQuads qs

genLabel :: String -> GlobalLLVM ()
genLabel label = emitLLVM (label ++ ":\n")

genPhi :: [Phi] -> GlobalLLVM ()
genPhi [] = return ()
genPhi ((Phi op pairs):phis) = do
    let reg = op2Str op
    let t = opType2Str op
    let vals = intercalate ", " (map val2Str pairs) 
    emitLLVM $ "\t" ++ reg ++ " = phi " ++ t ++ vals ++ "\n"
    genPhi phis
    where
      val2Str :: (Operand, String) -> String
      val2Str (op, label) = "[" ++ (op2Str op) ++ ", %" ++ label ++ "]"
    

genJump :: Maybe Operand -> [String] -> GlobalLLVM ()
genJump _ [] = return ()
genJump Nothing (label:_) = emitLLVM ("\tbr label %" ++ label ++ "\n")
genJump (Just cond) (label1:label2:_) = do
  let cond' = op2Str cond
  emitLLVM ("\tbr i1 " ++ cond' ++ ", label %" ++ label1 ++ ", label %" ++ label2 ++ "\n")
  
genBlock :: BasicBlock -> GlobalLLVM ()
genBlock bb = do
  genLabel (label bb)
  genPhi phis
  genQuads (quads bb)

  case (hasRetMet bb) of
    True -> return ()
    False -> genJump (condition bb) (jumps bb)
  where
    phis = M.elems (phi bb)

-- | Funkcja generująca cały program LLVM z listy instrukcji czwórkowych.
genProgram :: [BasicBlock] -> GlobalLLVM ()
genProgram [] = return ()
genProgram (bb:bbs) = do
   genBlock bb
   genProgram bbs

declarations :: String
declarations = "declare void @printString(i8*)\n" ++ 
    "declare void @printInt(i32)\n" ++ 
    "declare i8* @concat(i8*, i8*)\n" ++ 
    "declare i8* @readString()\n" ++
    "declare i32 @readInt()\n\n"

genGlobals :: [GlobConst] -> GlobalLLVM ()
genGlobals [] = return ()
genGlobals (op : gs) = do
  let (ConstStr s _) = op
  let line = (op2Str op) ++ " = private unnamed_addr constant [" ++ show (length s + 1) ++ " x i8] c\"" ++ s ++ "\\00\"\n"
  emitLLVM line
  genGlobals gs

genFnDefs :: [String] -> FnDefB -> GlobalLLVM ()
genFnDefs [] _ = return ()
-- genFnDefs (FnDefB t (Ident name) args quads : fs) = do
genFnDefs (fn:fns) fnDef = do
  let f = fnDef M.! fn 
  let args' = intercalate ", " (map op2StrWithType (args f)) 
  let t' = type2str (retType f)
  let bbs = map (\bName -> (blocks f) M.! bName) (blockList f)
  emitLLVM $ "define " ++ t' ++ " @" ++ (name f) ++ "(" ++ args' ++ ") {\n"
  genProgram bbs
  emitLLVM $ "}\n\n"
  instructions' <- gets instructions
  genFnDefs fns fnDef


-- | Funkcja główna generująca program LLVM.
generateLLVM :: [GlobConst] -> FnDefB -> GlobalLLVM String
generateLLVM globals fnDefs = do
  genGlobals globals
  emitLLVM "\n"
  genFnDefs (M.keys fnDefs) fnDefs
  prog <- gets instructions
  return $ declarations ++ prog
  -- return $ show fnDefs



  
