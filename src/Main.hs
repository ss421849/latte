module Main where

import AbsLatte
import ParLatte
import Control.Monad.Trans.State.Strict
import qualified Data.Map as M
import ErrM
import Control.Exception
import System.IO.Error
import System.IO (hPutStrLn, stderr)
import System.Environment
import System.Exit

import Frontend
import FrontendTypes
import Exceptions

import Backend
import BackendTypes
import LLVMCodeGen
import Flow
import Optims


main :: IO ()
main = catch loadProgram handler

loadProgram :: IO ()
loadProgram = do
    args <- getArgs
    case args of
        [] -> do
            program <- getContents
            compileProgram program
        [file] -> do
            program <- readFile file
            compileProgram program
        otherwise -> error "Wrong number of arguments. Usage: ./Main filename"

compileProgram :: String -> IO ()
compileProgram program = do
    case pProgram $ myLexer program of
        Ok prog -> catches (do
            runValidProg initGlobalState initGlobalEnv prog
            progWithDummies <- runCompileProg initGlobalStateB initGlobalEnvB prog
            compiledProg <- runFlowAnalize initGlobalStateB initGlobalEnvB progWithDummies
            (globals, fnDefs) <- runOptimize compiledProg
            code <- evalStateT (generateLLVM globals fnDefs) initialLLVMState
            putStrLn code
            hPutStrLn stderr "OK"
            return ()) [Handler handleRuntimeError]
        Bad err -> do
            hPutStrLn stderr $ "ERROR\n" ++ err
            exitFailure

handler :: IOError -> IO ()
handler e
    | isDoesNotExistError e = error "Could not find the file"
    | otherwise = ioError e
