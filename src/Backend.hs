module Backend where

-- import Exceptions
-- import FrontendTypes
-- import Frontend

import BackendTypes

import AbsLatte
import PrintLatte
import Control.Exception
import Control.Monad.Trans
import Control.Monad
import Control.Monad.Trans.State.Strict
import Control.Monad.Trans.Reader
import qualified Data.Map as M
import qualified Data.Set as S
import Data.Maybe
import Data.List

import System.IO (stderr, hPutStrLn)



runCompileProg :: GlobalStateB -> GlobalEnvB -> Program -> IO ([GlobConst], FnDefB)
runCompileProg initState initReader prog = evalStateT (runReaderT (compileProg prog) initReader) initState

compileProg :: Program -> GlobalB ([GlobConst], FnDefB)
compileProg (Program _ topDefs) = do
    fnTypes_ <- compileFunctionDescs topDefs
    local (\env -> env { fnTypes = fnTypes_ }) (compileFunctions topDefs)
    globs <- lift $ gets globals
    fns <- lift $ gets functions
    return (globs, fns)
    where
        compileFunctionDescs :: [TopDef] -> GlobalB FnTypes
        compileFunctionDescs [] = asks fnTypes
        compileFunctionDescs ((FnDef _ typ id _ _):topDefs) = do
            f <- asks fnTypes
            local (\env -> env { fnTypes = M.insert id typ f }) (compileFunctionDescs topDefs)

compileFunctions :: [TopDef] -> GlobalB ()
compileFunctions [] = return ()
compileFunctions (topDef:topDefs) = do
    compileFunction topDef
    compileFunctions topDefs
    where
        compileFunction :: TopDef -> GlobalB ()
        compileFunction (FnDef _ typ id args (Block _ stmts)) = do
            newFunction (fromIdent id) typ
            (args', syms) <- argsToEnv args
            insertArgs args'
            local (setSymbols syms) (compileBlock stmts)
            sanityVRet
            
        argsToEnv :: [Arg] -> GlobalB ([Operand], Symbols)
        argsToEnv [] = do
            syms <- asks symbols
            return ([], syms)
        argsToEnv ((Arg _ typ id):args) = do
            r <- getNextReg
            l <- getNextLoc
            let a = (Reg (fromIdent id) r typ)
            emitOutStore l a
            (args', syms) <- local (insertSymbol id l) (argsToEnv args)
            return ((a:args'), syms)

        sanityVRet :: GlobalB ()
        sanityVRet = do
            bb <- getCurBlock
            case (not $ null $ jumps bb) || (hasRetMet bb) of
                True -> return ()
                False -> do
                    emit (Return Nothing)
                    emitHasRetMet True

fromIdent :: Ident -> String
fromIdent (Ident s) = s

compileBlock :: [Stmt] -> GlobalB ()
compileBlock [] = return ()
compileBlock (stmt:stmts) = do
    syms <- compileStmt stmt
    bb <- getCurBlock
    case (hasRetMet bb) of
        True -> return ()
        False -> local (setSymbols syms) (compileBlock stmts)

compileStmt :: Stmt -> GlobalB Symbols 
compileStmt (Empty _) = asks symbols
compileStmt (BStmt _ (Block _ stmts)) = do
    compileBlock stmts
    asks symbols
compileStmt (Decl _ typ items) = compileDecl typ items
    where
        compileDecl :: Type -> [Item] -> GlobalB Symbols
        compileDecl typ [] = asks symbols
        compileDecl typ ((NoInit p id):items) = compileDecl typ ((Init p id const):items)
            where
                const = case typ of
                    (Int _) -> ELitInt p 0
                    (Bool _) -> ELitFalse p
                    (Str _) -> EString p ""
                    _ -> error "Unsupported type"   
        compileDecl typ ((Init _ id expr):items) = do
            op <- compileExpr expr
            l <- getNextLoc
            emitOutStore l op
            local (insertSymbol id l) (compileDecl typ items)       

compileStmt (Ass _ id expr) = do
    op <- compileExpr expr
    syms <- asks symbols
    let l = syms M.! id
    emitOutStore l op
    asks symbols

compileStmt (Incr pos id) = compileStmt assign
    where
        assign = Ass pos id expr
        expr = EAdd pos expr1 (Plus pos) expr2
        expr1 = EVar pos id
        expr2 = ELitInt pos 1

compileStmt (Decr pos id) = compileStmt assign
    where
        assign = Ass pos id expr
        expr = EAdd pos expr1 (Minus pos) expr2
        expr1 = EVar pos id
        expr2 = ELitInt pos 1

compileStmt (Ret _ expr) = do
    t <- compileExpr expr
    emit (Return (Just t))
    emitHasRetMet True
    setJumps (Nothing, [])
    asks symbols

compileStmt (VRet _) = do
    emit (Return Nothing)
    emitHasRetMet True
    setJumps (Nothing, [])
    asks symbols

compileStmt (Cond _ bexpr stmt) = case bexpr of
    (ELitTrue _) -> compileStmt stmt
    (ELitFalse _) -> asks symbols
    otherwise -> do
        -- 1. Stwórz etykiety dla bloku wewnątrz if i poza nim
        i <- getNextLabel
        let body = "if" ++ (show i)
        let end = "if" ++ (show i) ++ ".end"

        -- 2. Zapamiętaj jumps_ z currentBlock_
        jumps <- getJumps

        -- 3. Zrób obsługę bezpr ze skakaniem w docelowe miejsca
        compileCond bexpr body end

        -- 4. Ustaw jumps_ na .if.end i compileStmt stmt 
        newBlock body
        setJumps (Nothing, [end])
        compileStmt stmt

        -- 5. Ustaw nowy blok z etykietą .if.end i pierwotnym jumps_
        newBlock end
        setJumps jumps
        
        asks symbols
        
compileStmt (CondElse _ bexpr stmt1 stmt2) = case bexpr of
    (ELitTrue _) -> compileStmt stmt1
    (ELitFalse _) -> compileStmt stmt2
    otherwise -> do
        -- 1. Stwórz etykiety dla bloku wewnątrz if i poza nim
        i <- getNextLabel
        let body = "if" ++ (show i)
        let els = "if" ++ (show i) ++ ".else"
        let end = "if" ++ (show i) ++ ".end"

        -- 2. Zapamiętaj jumps_ z currentBlock_
        jumps <- getJumps

        -- 3. Zrób obsługę bezpr ze skakaniem w docelowe miejsca
        compileCond bexpr body els

        -- 4. Ustaw jumps_ na .if.end i compileStmt stmt 
        newBlock body
        setJumps (Nothing, [end])
        compileStmt stmt1

        newBlock els
        setJumps (Nothing, [end])
        compileStmt stmt2

        -- 5. Ustaw nowy blok z etykietą .if.end i pierwotnym jumps_
        newBlock end
        setJumps jumps
        
        asks symbols

-- While to taki if tylko, że wracasz do sprawdzania warunku i na początku musisz robić phi
compileStmt (While _ bexpr stmt) = case bexpr of
    (ELitTrue _) -> error "While with true condition"
    (ELitFalse _) -> asks symbols
    otherwise -> do
        i <- getNextLabel
        let cond = "while" ++ (show i) ++ ".cond"
        let body = "while" ++ (show i) ++ ".body"
        let end = "while" ++ (show i) ++ ".end"

        -- 2. Zapamiętaj jumps_ z currentBlock_
        jumps <- getJumps
        setJumps (Nothing, [cond])

        -- 3. Zrób obsługę bezpr ze skakaniem w docelowe miejsca
        newBlock cond
        compileCond bexpr body end

        -- 4. Ustaw jumps_ na .if.end i compileStmt stmt 
        newBlock body
        setJumps (Nothing, [cond])
        compileStmt stmt

        -- 5. Ustaw nowy blok z etykietą .if.end i pierwotnym jumps_
        newBlock end
        setJumps jumps
        
        asks symbols

compileStmt (SExp _ expr) = do
    compileExpr expr
    asks symbols

-- Kompiluje wyrażenie i ustawia etykiety, do których skoczyć w zależności od wyniku
compileCond :: Expr -> String -> String -> GlobalB ()
compileCond bexpr ltrue lfalse = case bexpr of
    (EAnd _ expr1 expr2) -> do
        i <- getNextLabel
        let l1 = "and.cond" ++ (show i)
        compileCond expr1 l1 lfalse
        newBlock l1
        compileCond expr2 ltrue lfalse
    (EOr _ expr1 expr2) -> do
        i <- getNextLabel
        let l1 = "or.cond" ++ (show i)
        compileCond expr1 ltrue l1
        newBlock l1
        compileCond expr2 ltrue lfalse
    otherwise -> do
        op <- compileExpr bexpr
        setJumps ((Just op), [ltrue, lfalse])

compileExpr :: Expr -> GlobalB Operand
compileExpr (EVar _ id) = do
    symbols_ <- asks symbols
    let l = symbols_ M.! id
    op <- outStoreLookup l
    return op
compileExpr (ELitInt _ int) = return (ConstInt int)
compileExpr (ELitTrue _) = return (ConstBool True)
compileExpr (ELitFalse _) = return (ConstBool False)
compileExpr (EString _ str) = do
    reg <- newReg "str" (Str BNFC'NoPosition)
    cs <- constStrFromReg str reg
    emitGlobal cs
    emit $ GetPtr reg (1 + (toInteger $ length str)) (Str BNFC'NoPosition) cs
    return reg
compileExpr (EApp _ (Ident id) exprs) = do
    operands <- mapM compileExpr exprs
    f <- asks fnTypes
    let typ = f M.! (Ident id)
    op <- newReg id typ
    emit (Call op typ id operands)
    return op
compileExpr (Neg _ expr) = genUnaryOp UNeg expr (Int BNFC'NoPosition)
compileExpr (Not _ expr) = genUnaryOp UNot expr (Bool BNFC'NoPosition)
compileExpr (EMul pos expr1 mulOp expr2) = genBinOp binOp expr1 expr2 (Int BNFC'NoPosition)
    where
        binOp = case mulOp of
            Times _ -> Mul
            Div _ -> QDiv
            Mod _ -> QMod
compileExpr (EAdd pos expr1 (Minus p) expr2) = genBinOp Sub expr1 expr2 (Int BNFC'NoPosition)
compileExpr (EAdd pos expr1 (Plus p) expr2) = do
    op1 <- compileExpr expr1
    op2 <- compileExpr expr2
    let typ = op2type op1
    case typ of
        (Int _) -> do
            reg <- newReg "add" typ
            emit $ BinOp Add reg op1 op2
            return reg
        (Str _) -> do
            reg <- newReg "add" typ
            -- liftIO $ hPutStrLn stderr $ "concat type: " ++ (show typ)
            emit (Call reg typ "concat" [op1, op2])
            return reg
        otherwise -> do
            reg <- newDummy
            emit $ DummyAdd reg op1 op2
            return reg 

            
compileExpr (ERel _ expr1 relOp expr2) = genBinOp binOp expr1 expr2 (Bool BNFC'NoPosition)
    where
        binOp = case relOp of
            LTH _ -> Lt
            LE _ -> Le
            GTH _ -> Gt
            GE _ -> Ge
            EQU _ -> Eq
            NE _ -> Ne

compileExpr (EAnd _ expr1 expr2) = do
    i <- getNextLabel
    cb <- getCurBlock
    fn <- getCurFunction
    let startLabel = label cb
    let l1 = "and.cond" ++ show i
    let lEnd = "and.end" ++ show i
    let lFalse = "and.false" ++ show i
    let lTrue = "and.true" ++ show i
    dummyLoc <- getNextDummy
    compileCond expr1 l1 lFalse
    newBlock l1
    compileCond expr2 lTrue lFalse
    newBlock lFalse
    setJumps (Nothing, [lEnd])
    newBlock lTrue
    setJumps (Nothing, [lEnd])
    newBlock lEnd
    reg <- newReg "and" (Bool BNFC'NoPosition)
    bb <- getCurBlock
    let phi_ = phi bb
    insertBlock (name fn) $ bb {phi = M.insert dummyLoc (Phi reg [(ConstBool False, lFalse), (ConstBool True, lTrue)]) phi_}
    return reg

compileExpr (EOr _ expr1 expr2) = do
    i <- getNextLabel
    cb <- getCurBlock
    fn <- getCurFunction
    let startLabel = label cb
    let l1 = "or.cond" ++ show i
    let lEnd = "or.end" ++ show i
    let lFalse = "or.false" ++ show i
    let lTrue = "or.true" ++ show i
    dummyLoc <- getNextDummy
    compileCond expr1 lTrue l1
    newBlock l1
    compileCond expr2 lTrue lFalse
    newBlock lFalse
    setJumps (Nothing, [lEnd])
    newBlock lTrue
    setJumps (Nothing, [lEnd])
    newBlock lEnd
    reg <- newReg "or" (Bool BNFC'NoPosition)
    bb <- getCurBlock
    let phi_ = phi bb
    insertBlock (name fn) $ bb {phi = M.insert dummyLoc (Phi reg [(ConstBool False, lFalse), (ConstBool True, lTrue)]) phi_}
    return reg

genUnaryOp :: UnaryOp -> Expr -> Type -> GlobalB Operand
genUnaryOp uop expr typ = do
    operand <- compileExpr expr
    reg <- newReg "u" typ
    emit $ UnaryOp uop reg operand
    return reg

genBinOp :: BinOp -> Expr -> Expr -> Type -> GlobalB Operand
genBinOp binOp expr1 expr2 typ = do
    op1 <- compileExpr expr1
    op2 <- compileExpr expr2
    reg <- newReg "b" typ
    emit $ BinOp binOp reg op1 op2
    return reg
