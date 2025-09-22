module Frontend where

import Exceptions
import FrontendTypes

import AbsLatte
import PrintLatte
import Control.Exception
import Control.Monad.Trans
import Control.Monad
import Control.Monad.Trans.State.Strict
import Control.Monad.Trans.Reader
import qualified Data.Map as M
import Data.Maybe
import Data.List

-- runValidProg :: GlobalState -> GlobalEnv -> 
runValidProg initState initReader prog = evalStateT (runReaderT (validProg prog) initReader) initState
-- runValidProg initState initReader prog = runReaderT (evalStateT (validProg prog) initState) initReader


validProg :: Program -> Global ()
validProg (Program _ topDefs) = do
    globalEnv <- validFunctionDescs topDefs
    local (setFunEnv globalEnv) (validFunctions topDefs)
    -- validFunctions 
    return ()

validFunctionDescs :: [TopDef' BNFC'Position] -> Global FunEnv
validFunctionDescs [] = asks funEnv_
validFunctionDescs (topDef:topDefs) = do
    functionEnv <- validFunctionDesc topDef
    local (setFunEnv functionEnv) (validFunctionDescs topDefs)
    where
        validFunctionDesc :: TopDef' BNFC'Position -> Global FunEnv
        validFunctionDesc (FnDef _ typ id args block) = do
            validArgs args []
            f <- asks funEnv_
            let fd = FunDesc { fdType_ = typ, args_ = args, block_ = block }
            return $ M.insert id fd f -- Wstawienie nowej deskryptora nowej funkcji do f

        validArgs :: [Arg] -> [Ident] -> Global ()
        validArgs [] _ = return ()
        validArgs ((Arg pos typ id):args) usedIds = do
            case elem id usedIds of
                True -> liftIO (throwIO $ RepeatedArgumentName pos)
                -- True -> liftIO (throwIO $ R RepeatedArgumentName (Just pos))
                False -> validArgs args (id:usedIds)
            -- Sprawdź, czy podany id już się wcześniej pojawiał

validFunctions :: [TopDef' BNFC'Position] -> Global ()
validFunctions [] = return ()
validFunctions (topDef:topDefs) = do
    validFunction topDef
    validFunctions topDefs
    where
        validFunction :: TopDef -> Global ()
        validFunction (FnDef pos typ _ args (Block _ stmts)) = do
            lift $ modify (setHasRetMet_ False)
            varEnv <- argsToEnv args
            local (setVarEnv varEnv . setRetType typ) (validBlock stmts)
            h <- lift $ gets hasRetMet_
            case h || (compareTypes typ (Void BNFC'NoPosition)) of
                False -> liftIO (throwIO $ MissedRet pos)
                True -> return ()
            -- TODO Sprawdź, czy hasRetMet zostało ustawione na true

        argsToEnv :: [Arg] -> Global VarEnv
        argsToEnv [] = asks varEnv_
        argsToEnv ((Arg _ typ id):args) = do
            d <- asks depth_
            vd <- newVarDesc typ d
            v <- asks varEnv_
            let newVarEnv = M.insert id vd v
            local (setVarEnv newVarEnv) (argsToEnv args)

        validBlock :: [Stmt] -> Global ()
        validBlock [] = return ()
        validBlock (stmt:stmts) = do
            v <- validStmt stmt
            local (setVarEnv v) (validBlock stmts)

        validStmt :: Stmt -> Global VarEnv
        validStmt (Empty _) = asks varEnv_
        validStmt (BStmt _ (Block _ stmts)) = do
            local incrEnvDepth (validBlock stmts)
            asks varEnv_
        validStmt (Decl pos typ items) = validDecl typ items
            where
                validDecl :: Type -> [Item] -> Global VarEnv
                validDecl typ [] = asks varEnv_
                validDecl typ ((NoInit pos id):items) = do
                    v <- asks varEnv_
                    d <- asks depth_
                    let vd = M.lookup id v
                    case (vd /= Nothing) && (declDepth_ (fromJust vd) == d) of
                        True -> liftIO (throwIO $ RepeatedDeclName pos)
                        False -> do
                            nvd <- newVarDesc typ d
                            let newVarEnv = M.insert id nvd v
                            local (setVarEnv newVarEnv) (validDecl typ items)    
                validDecl typ ((Init pos id expr):items) = do
                    t <- validExpr expr
                    case compareTypes t typ of
                        True -> validDecl typ ((NoInit pos id):items)
                        False -> liftIO (throwIO $ AssTypeMissmatch pos)    
        validStmt (Ass pos id expr) = do
            v <- asks varEnv_
            t <- validExpr expr
            case M.lookup id v of
                Nothing -> liftIO (throwIO $ UndeclaredVariable pos)
                (Just vd) -> case compareTypes (varType_ vd) t of
                    True -> return v
                    False -> liftIO (throwIO $ AssTypeMissmatch pos)

        validStmt (Incr pos id) = do
            v <- asks varEnv_
            case M.lookup id v of
                Nothing -> liftIO (throwIO $ UndeclaredVariable pos)
                (Just vd) -> case checkInt (varType_ vd) of
                    True -> return v
                    False -> liftIO (throwIO $ VarTypeMissmatch pos)

        validStmt (Decr pos id) = validStmt (Incr pos id)
        validStmt (Ret pos expr) = do
            t <- validExpr expr
            rt <- asks retType_
            case compareTypes t rt of
                True  -> do
                    lift $ modify (setHasRetMet_ True)
                    asks varEnv_
                False -> liftIO (throwIO $ WrongRetType pos)
        validStmt (VRet pos) = do
            rt <- asks retType_
            case rt of
                (Void _)  -> do
                    lift $ modify (setHasRetMet_ True)
                    asks varEnv_
                otherwise -> liftIO (throwIO $ WrongRetType pos)
        validStmt (Cond pos bexpr stmt) = validStmt (CondElse pos bexpr stmt (Empty BNFC'NoPosition))
        validStmt (CondElse pos bexpr stmt1 stmt2) = 
            case bexpr of
                (ELitTrue _) -> validStmt stmt1
                (ELitFalse _) -> validStmt stmt2
                otherwise -> do
                    t <- validExpr bexpr
                    case t of
                        (Bool _)  -> do
                            hrm <- lift $ gets hasRetMet_
                            validStmt stmt1
                            hrm1 <- lift $ gets hasRetMet_
                            lift $ modify (setHasRetMet_ hrm) 
                            validStmt stmt2
                            hrm2 <- lift $ gets hasRetMet_
                            -- hasRetMet_ will be set on True IFF 
                            -- it will be encountered regardless of the path traveled
                            lift $ modify (setHasRetMet_ (hrm1 && hrm2)) 
                            asks varEnv_
                        otherwise -> liftIO (throwIO $ ExprTypeMissmatch pos)
        validStmt (While _ _ _) = asks varEnv_ 
        validStmt (SExp _ expr) = do
            validExpr expr
            asks varEnv_
        
validExpr :: Expr -> Global Type
validExpr (EVar pos id) = do
    v <- asks varEnv_
    case M.lookup id v of
        Nothing -> liftIO (throwIO $ UndeclaredVariable pos)
        (Just vd) -> return (varType_ vd)
validExpr (ELitInt pos _) = return (Int pos)
validExpr (ELitTrue pos) = return (Bool pos)
validExpr (ELitFalse pos) = return (Bool pos)
validExpr (EString pos _) = return (Str pos)
-- TODO
validExpr (EApp pos id exprs) = do
    f <- asks funEnv_
    case M.lookup id f of
        Nothing   -> liftIO (throwIO $ UndeclaredFunction pos)
        (Just fd) -> do
            validArgs pos (args_ fd) exprs
            -- TODO Zmień BNFC'Position w zwracanym typie
            return $ fdType_ fd
    where
        validArgs :: BNFC'Position -> [Arg] -> [Expr] -> Global ()
        validArgs pos [] [] = return ()
        validArgs pos [] (e:exprs) = liftIO (throwIO $ ToManyParams pos)
        validArgs pos (a:args) [] = liftIO (throwIO $ ToFewParams pos)
        validArgs pos ((Arg _ atyp _):args) (e:exprs) = do
            etyp <- validExpr e
            case (compareTypes atyp etyp) of
                True -> validArgs pos args exprs
                False -> liftIO (throwIO $ ArgTypeMissmatch pos)
validExpr (Neg pos expr) = do
    typ <- validExpr expr
    case typ of
        (Int _) -> return (Int pos)
        otherwise -> liftIO (throwIO $ ExprTypeMissmatch pos)
validExpr (Not pos expr) = do
    typ <- validExpr expr
    case typ of
        (Bool _) -> return (Bool pos)
        otherwise -> liftIO (throwIO $ ExprTypeMissmatch pos)
validExpr (EMul pos expr1 _ expr2) = do
    typ1 <- validExpr expr1
    typ2 <- validExpr expr2
    case (checkInt typ1) && (checkInt typ2) of
        True -> return (Int pos)
        False -> liftIO (throwIO $ ExprTypeMissmatch pos)
validExpr (EAdd pos expr1 (Minus p) expr2) = validExpr (EMul pos expr1 (Times p) expr2)
validExpr (EAdd pos expr1 (Plus p) expr2) = do
    typ1 <- validExpr expr1
    typ2 <- validExpr expr2
    case compareTypes typ1 typ2 of
        False -> liftIO (throwIO $ ExprTypeMissmatch pos)
        True -> case checkInt typ1 of
            True -> return (Int pos)
            False -> return (Str pos)
validExpr (ERel pos expr1 rel expr2) = do
    typ1 <- validExpr expr1
    typ2 <- validExpr expr2
    case compareTypes typ1 typ2 of
        False -> liftIO (throwIO $ ExprTypeMissmatch pos)
        True -> case typ1 of  
            (Int _)   -> return (Bool pos)
            otherwise -> case rel of
                EQU _     ->  return (Bool pos)
                NE _      ->  return (Bool pos)
                otherwise ->  liftIO (throwIO $ ExprTypeMissmatch pos)
    -- case (checkInt typ1) && (checkInt typ2) of
    --     True -> return (Bool pos)
    --     False -> liftIO (throwIO $ ExprTypeMissmatch pos)
validExpr (EAnd pos expr1 expr2) = do
    typ1 <- validExpr expr1
    typ2 <- validExpr expr2
    case (checkBool typ1) && (checkBool typ2) of
        True -> return (Bool pos)
        False -> liftIO (throwIO $ ExprTypeMissmatch pos)
validExpr (EOr pos expr1 expr2) = validExpr (EAnd pos expr1 expr2)
-- validExpr _ = return (Int BNFC'NoPosition)







-- initGlobalState :: GlobalState 
-- initGlobalState = GlobalState {
--     locsNum = 0
-- }

-- -- Wstawia predefiniowane funkcje:
--     -- void printInt(int)
--     -- void printString(string)
--     -- void error()
--     -- int readInt()
--     -- string readString()
-- initFunEnv :: FunEnv
-- initFunEnv = funEnv 
--   where
--     -- TODO

-- -- Wstawia do GlobalEnv deskryptor nowej funkcji
-- insertFunDesc :: Ident -> Type -> [Arg] -> GlobalEnv
-- insertFunDesc = 

-- -- Wstawia do GlobalEnv deskryptor nowej zmiennej
-- insertVarDesc :: Ident -> Type -> Loc -> GlobalEnv
-- insertVarDesc = 
-- -- TODO

-- -- Przepisuje wszystkie deklaracje zmiennych z curVarEnv do varEnv 
-- -- i ustawia curVarEnv na pustą listę
-- curToVarEnv :: GlobalEnv -> GlobalEnv
-- curToVarEnv globEnv = 


-- validProg :: Program -> Global ()
-- validProg (Program _ topDefs) = 
--    preparedFunEnv <- validTopDefs topDefs
--    -- TODO Zaktualizuj GlobalEnv (o nowe FunEnv)
--    local (const globalEnv)
--    return $ validFunDefs topDefs


-- validTopDefs :: [TopDef] -> Global FunEnv
-- validTopDefs [] = return (ask funEnv)
-- validTopDefs (topDef:topDefs) = do
--     -- TODO Sprawdź czy deklaracja funkcji się nie powtarza i zwróć 
--     -- Wstaw nową deklarację
--     return $ validTopDefs topDefs

-- validTopDef :: TopDef -> Global FunEnv
-- validTopDef (FnDef type id args pos block) = do
--     -- TODO Wyprintfuj kolejne argumenty (pewnie trzeba się pozbyć pozycji w każdym z nich)

-- validFunDefs :: [TopDef] -> Global ()
-- validFunDefs [] = return ()
-- validFunDefs (funDef:funDefs) =
--     retval <- validFunDef funDef    -- TODO Czy tu nie powinno być local? (GloablEnv powinno pozostać bez zmian)
--     return $ validFunDefs funDefs 

-- validFunDef :: TopDef -> Global FunEnv
-- validFunDef (FnDef type id args pos block) = do
--     -- Ustaw argumenty jako zmienne w GlobalEnv
--     -- Ustaw retType
--     -- Wykonaj block  



-- type Context = (M.Map Ident RawType, Maybe RawType)


-- varType :: Ident -> Position -> Global RawType
-- varType id pos = do
--     (env, _) <- get
--     case M.lookup id env of
--         Just t -> return t
--         Nothing -> liftIO $ throwIO $ R (UndeclaredVariableErr id) pos

-- exprType :: Expr -> StateT Context IO RawType
-- exprType (EVar pos id) = do
--     idType <- varType id pos
--     return idType
-- exprType (ELitInt _ e) = return RInt
-- exprType (ELitTrue _) = return RBool
-- exprType (ELitFalse _) = return RBool
-- exprType (EApp pos id args) = do
--     idType <- varType id pos
--     case idType of
--         RFun retType argsType -> do
--             case length(argsType) == length(args) of
--               True -> return ()
--               False -> liftIO $ throwIO $ R (WrongVarTypeErr id args (length args) argsType (length argsType)) pos
--             mapM_ (\(pT, arg) -> do
--                     argT <- exprType arg
--                     case argT == pT of
--                       True -> return ()
--                       False -> liftIO $ throwIO $ R (ArgumentTypesErr id args arg argT pT argsType) pos
--                 ) (zip argsType args)
--             return retType

--         otherwise -> liftIO $ throwIO $ R (FunctionIdErr id) pos
-- exprType (EString _ _) = return RString
-- exprType (ELambFun pos t args stmts) = do
--     (env, retType) <- get
--     validStmt (FnDef pos t (Ident "_lambda") args stmts)
--     lamType <- varType (Ident "_lambda") pos
--     put(env, retType)
--     return lamType
-- exprType (EMul pos expr1 _ expr2) = do
--     validExprsSameAndAllowedType [RInt] [expr1, expr2] pos
--     return RInt
-- exprType (EAdd pos expr1 _ expr2) = do
--     validExprsSameAndAllowedType [RInt] [expr1, expr2] pos
--     return RInt
-- exprType (ERel pos expr1 (EQU _) expr2) = do
--     validExprsSameAndAllowedType [RInt, RBool, RString] [expr1, expr2] pos
--     return RBool
-- exprType (ERel pos expr1 (NE _) expr2) = do
--     validExprsSameAndAllowedType [RInt, RBool, RString] [expr1, expr2] pos
--     return RBool
-- exprType (ERel pos expr1 _ expr2) = do
--     validExprsSameAndAllowedType [RInt, RString] [expr1, expr2] pos
--     return RBool
-- exprType (EAnd pos expr1 expr2) = do
--     validExprsSameAndAllowedType [RBool] [expr1, expr2] pos
--     return RBool
-- exprType (EOr pos expr1 expr2) = do
--     validExprsSameAndAllowedType [RBool] [expr1, expr2] pos
--     return RBool
-- exprType (Neg pos e) = do
--     validExprsAllowedType [RInt] [e] pos
--     return RInt
-- exprType (Not pos expr1) = do
--     validExprsAllowedType [RBool] [expr1] pos
--     return RBool

-- checkExprsSameType :: [Expr] -> Position -> StateT Context IO ()
-- checkExprsSameType exprs pos = do
--     exprTypes <- mapM exprType exprs
--     case length(nub exprTypes) < 2 of
--       True -> return ()
--       False -> liftIO $ throwIO $ R (DiffTypesErr exprs) pos

-- validExprsAllowedType :: [RawType] -> [Expr] -> Position -> StateT Context IO ()
-- validExprsAllowedType allowed exprs pos = do
--     exprTypes <- mapM exprType exprs
--     case all (\t -> t `elem` allowed) exprTypes of
--       True -> return ()
--       False -> liftIO $ throwIO $ R (ExprTypeErr allowed exprs) pos

-- validVarType :: Ident -> RawType -> Position -> StateT Context IO ()
-- validVarType id vt pos = do
--     idType <- varType id pos
--     case (idType == vt) of
--       True -> return ()
--       False -> liftIO $ throwIO $ R (VarTypeErr id idType vt) pos

-- validExprsSameAndAllowedType :: [RawType] -> [Expr] -> Position -> StateT Context IO ()
-- validExprsSameAndAllowedType allowed exprs pos = do
--     checkExprsSameType exprs pos
--     validExprsAllowedType allowed exprs pos

-- validItem :: Type -> Item -> StateT Context IO ()
-- validItem t (Init pos id expr) = do
--     validItem t (NoInit pos id)
--     validStmt (Ass pos id expr)

-- -- TODO Sprawdź, czy na tym poziomie nie było już deklaracji takiej zmiennej
-- validItem t (NoInit _ id) = do
--     (env, retType) <- get
--     put(M.insert id (changeToRawType t) env, retType)

-- validLoc :: [Stmt] -> StateT Context IO ()
-- validLoc stmts = do
--     (env, retType) <- get
--     validStmts stmts
--     put(env, retType)

-- validLocFromBlock :: Block -> StateT Context IO ()
-- validLocFromBlock (Block _ stmts) = validLoc stmts

-- validStmts :: [Stmt] -> StateT Context IO ()
-- validStmts [] = return ()
-- validStmts (stmt:stmts) = do
--     validStmt stmt
--     validStmts stmts

-- validStmt :: Stmt -> StateT Context IO ()
-- validStmt (Empty _) = return ()
-- validStmt (BStmt _ (Block _ stmts)) = validLoc stmts
-- validStmt (Decl _ t items) = mapM_ (validItem t) items
-- validStmt (Incr pos id) = validVarType id RInt pos
-- validStmt (Decr pos id) = validVarType id RInt pos
-- validStmt (Ass pos id expr) = do
--     idType <- varType id pos
--     exprType <- exprType expr
--     case (exprType == idType)  of
--       True -> return ()
--       False -> liftIO $ throwIO $ R (AssigmentErr id idType expr exprType) pos
-- validStmt (Ret pos expr) = do
--     (_, retType) <- get
--     case retType of
--         Nothing -> liftIO $ throwIO $ R ReturnOutsideFunErr pos
--         Just t -> validExprsAllowedType [t] [expr] pos
-- validStmt (CondElse pos expr block1 block2) = do
--     validExprsAllowedType [RBool] [expr] pos
--     validLocFromBlock block1
--     validLocFromBlock block2
-- validStmt (While pos expr block) = do
--     validExprsAllowedType [RBool] [expr] pos
--     validLocFromBlock block
-- validStmt (Cond pos expr block) = do
--     validExprsAllowedType [RBool] [expr] pos
--     validLocFromBlock block
-- validStmt (SPrint pos expr) = validExprsAllowedType [RBool, RInt, RString] [expr] pos
-- validStmt (FnDef pos t id args (Block _ stmts)) = do
--     (envStart, retTypeStart) <- get
--     let
--         retType = changeToRawType t
--         vt = changeToRawType $ Fun pos t $ map argT args
--         idList = foldl (\acc arg -> (argId arg):acc) [id] args

--     case (length(idList) == length(nub(idList))) of
--         False -> liftIO $ throwIO $ R (DoubledInFunErr id args) pos
--         True -> return ()

--     forM_ args (\arg -> do
--             (env, retT) <- get
--             put(M.insert (argId arg) (changeToRawType (argT arg)) env, retT)
--         )

--     (env, _) <- get
--     put(M.insert id vt env, Just retType)

--     validStmts stmts

--     put(M.insert id vt envStart, retTypeStart)
