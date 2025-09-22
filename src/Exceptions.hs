module Exceptions where

import AbsLatte
import PrintLatte
import Control.Exception
import Control.Monad.Trans
import Control.Monad
import Control.Monad.Trans.State.Strict
import qualified Data.Map as M
import Data.Maybe
import Data.List

import System.IO (hPutStrLn, stderr)
import System.Exit

type Position = BNFC'Position
data RuntimeError 
    = NoMainFunction 
    | RepeatedArgumentName BNFC'Position
    | RepeatedDeclName BNFC'Position
    | UndeclaredVariable BNFC'Position
    | UndeclaredFunction BNFC'Position
    | VarTypeMissmatch BNFC'Position
    | ExprTypeMissmatch BNFC'Position
    | WrongRetType BNFC'Position
    | MissedRet BNFC'Position
    | ToManyParams BNFC'Position
    | ToFewParams BNFC'Position
    | ArgTypeMissmatch BNFC'Position
    | AssTypeMissmatch BNFC'Position
    deriving(Show)

instance Exception RuntimeError ;

handleRuntimeError :: RuntimeError -> IO ()
handleRuntimeError err = do
        hPutStrLn stderr $ handleRuntimeError' err
        exitFailure
-- handleRuntimeError (R err (Just pos)) = error $ showString ("Error at " ++ (show $ fromJust pos) ++ ": ") $ handleRuntimeError' err 
-- handleRuntimeError (R err (Nothing)) = error $ showString ("Error: ") $ handleRuntimeError' err 

handleRuntimeError' :: RuntimeError -> String
handleRuntimeError' err = case err of
-- handleRuntimeError err = case err of
    NoMainFunction ->
            "ERROR\n The program is missing a main function.\n"
    RepeatedArgumentName pos ->
            "ERROR\n at " ++ (show $ fromJust pos) ++ ": Two function arguments with same name"
    RepeatedDeclName pos ->
            "ERROR\n at " ++ (show $ fromJust pos) ++ ": Repeated variable declaration"
    UndeclaredVariable pos ->
            "ERROR\n at " ++ (show $ fromJust pos) ++ ": Reference to undeclared variable"
    UndeclaredFunction pos ->
            "ERROR\n at " ++ (show $ fromJust pos) ++ ": Calling an undeclared function"
    VarTypeMissmatch pos ->
            "ERROR\n at " ++ (show $ fromJust pos) ++ ": Wrong variable type"
    ExprTypeMissmatch pos ->
            "ERROR\n at " ++ (show $ fromJust pos) ++ ": Wrong expression type"
    WrongRetType pos ->
            "ERROR\n at " ++ (show $ fromJust pos) ++ ": Expected different return type"
    MissedRet pos ->
            "ERROR\n at " ++ (show $ fromJust pos) ++ ": Missing return in the function"
    ToManyParams pos ->
            "ERROR\n at " ++ (show $ fromJust pos) ++ ": Too many parameters passed to function"
    ToFewParams pos ->
            "ERROR\n at " ++ (show $ fromJust pos) ++ ": Too few parameters passed to function"
    ArgTypeMissmatch pos ->
            "ERROR\n at " ++ (show $ fromJust pos) ++ ": Wrong argument type"
    AssTypeMissmatch pos ->
            "ERROR\n at " ++ (show $ fromJust pos) ++ ": Trying to assign wrong type value"


-- data RuntimeError = R RuntimeError' Position deriving(Show)
-- data RuntimeError' = NoMainFunction 
--                     | RepeatedArgumentName
--                     | RepeatedDeclName
                    -- | FunWithoutReturnError
--                     VariableNotInitializedError Ident |
--                     DividingByZeroErr Expr |
--                     AssigmentErr Ident MockType Expr MockType |
--                     ArgumentTypesErr Ident [Expr] Expr MockType MockType [MockType] |
--                     ExprTypeErr [MockType] [Expr] |
--                     FunctionIdErr Ident |
--                     DiffTypesErr [Expr] |
--                     ReturnOutsideFunErr |
--                     DoubledInFunErr Ident [Arg] |
--                     UndeclaredVariableErr Ident |
--                     WrongVarTypeErr Ident [Expr] Int [MockType] Int |
--                     VarTypeErr Ident MockType MockType
                    -- deriving(Show)

--     FunWithoutReturnError ->
--             "Error: The function is missing a return statement.\n"
--     VariableNotInitializedError id ->
--              "Error: Not initialized variable " ++ (printTree id)
--     DividingByZeroErr expr ->
--             "Error: In expression " ++ (printTree expr) ++ " there is 0 can't divide by it."
--     AssigmentErr id idType expr exprType -> do
--             "Cannot assign " ++ (printTree expr) ++ " to " ++ (printTree id)
--                 ++ " because of conflicting types: " ++ (show idType) ++ " and " ++ show(exprType)
--     ArgumentTypesErr funId args arg argT paramType paramTypes ->
--             "Wrong type of the argument passed to function " ++
--                 (printTree funId) ++ " with arguments: " ++ (printTree args) ++
--                 ". Allowed arguments are of types: " ++ (show paramTypes) ++
--                 " but the argument " ++ (printTree arg) ++
--                 " is of type " ++ (show argT) ++ " while it should be " ++ (show paramType)
--     ExprTypeErr vtypes exprs ->
--             "This expression should be one of the types " ++ (show vtypes) ++ " , but is not: " ++ (printTree exprs)
--     FunctionIdErr id ->
--             "This is not a function: " ++ (printTree id)
--     DiffTypesErr exprs ->
--             "These expressions should be of the same type, but are not: \n" ++
--                 (printTree exprs)
--     ReturnOutsideFunErr -> "Return statement is outside a function body"
--     DoubledInFunErr id params ->
--             "In function " ++ (printTree id) ++
--                 " there are at least two arguments of the same id: " ++ (printTree params)
--     UndeclaredVariableErr id ->
--             "Variable was not declared: " ++ (printTree id)
--     WrongVarTypeErr id exprs exprsLen argTs argLen ->
--             "The function " ++ (printTree id) ++ " expected " ++ (show argLen) ++
--              " arguments of types " ++ (show argTs) ++
--              " but received " ++ (show exprsLen) ++ " arguments: of types " ++ (printTree exprs)
--     VarTypeErr id idType expectedType->
--             "Variable " ++ show(id) ++ " is not of the expected type " ++ show(expectedType) ++ " but instead of type " ++ show(idType)
