module Main where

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
import System.IO (hPutStrLn, stderr)

import qualified Data.Map as Map
import qualified Data.List as List

import BackendTypes as BT
import Backend
import Flow
import LLVMCodeGen


testGetFunction :: IO ()
testGetFunction = evalStateT (runReaderT test initGlobalEnvB) initGlobalStateB
    where
        test = do
            newFunction "test" (Int BNFC'NoPosition)
            f <- getCurFunction
            case ((name f) == "test") of
                True -> liftIO $ putStrLn "testGetFunction: OK"
                False -> liftIO $ putStrLn "testGetFunction: FAIL"
            return ()

testGetBlock :: IO ()
testGetBlock = evalStateT (runReaderT test initGlobalEnvB) initGlobalStateB
    where
        bb = initBasicBlock "entry"
        test = do
            newFunction "test" (Int BNFC'NoPosition)
            insertCurBlock bb
            cb <- getCurBlock
            case ((label cb) == "entry") of
                True -> liftIO $ putStrLn "testGetBlock: OK"
                False -> liftIO $ putStrLn "testGetBlock: FAIL"
            return ()

-- 1. Zainicjalizuj Stan 
-- 2. Wstaw nową funkcję
-- 3. Wstaw do funkcji nowy blok
-- 4. Wstaw do bloku nowe quad dwa razy
-- 5. Wyjmij quads i sprawdź, czy są takie jak wstawione
-- testEmit :: 
testEmitQuad :: IO ()
testEmitQuad = evalStateT (runReaderT test initGlobalEnvB) initGlobalStateB
    where
        bb = initBasicBlock "entry"
        quad1 = BinOp Add (Reg "a" 0 (Int BNFC'NoPosition)) (ConstInt 1) (Reg "b" 1 (Int BNFC'NoPosition))
        quad2 = BinOp Sub (Reg "a" 0 (Int BNFC'NoPosition)) (ConstInt 1) (Reg "b" 1 (Int BNFC'NoPosition))
        test = do
            newFunction "test" (Int BNFC'NoPosition)
            insertCurBlock bb
            emit quad1
            emit quad2
            cb <- getCurBlock
            let quads_ = quads cb
            case (quads_ == [quad1, quad2]) of
                True -> liftIO $ putStrLn "testEmitQuad: OK"
                False -> liftIO $ putStrLn $ "testEmitQuad: FAIL"
            return ()

testFillSuccPred :: IO ()
testFillSuccPred = evalStateT (runReaderT test initGlobalEnvB) initGlobalStateB
    where
        test = do
            prepare
            check

        prepare = do
            newFunction "test" (Int BNFC'NoPosition)
            newBlock "block1"
            newBlock "block2"
            newBlock "block3"
            b1 <- getBlock "test" "block1"
            insertBlock "test" $ b1 {jumps = ["block2", "block3"]}
            b2 <- getBlock "test" "block2"
            insertBlock "test" $ b2 {jumps = ["block3"]}
            b3 <- getBlock "test" "block3"
            insertBlock "test" $ b3 {jumps = []}

        check = do
            f <- getFunction "test"
            fillSuccPred f
            f' <- getFunction "test"
            let succs = successors f'
            let preds = predecessors f'

            case (succs == expectedSuccs) of
                True -> case (preds == expectedPreds) of
                    True -> liftIO $ putStrLn "testFillSuccPred: OK"
                    False -> liftIO $ putStrLn $ "testFillSuccPred: FAIL\nExpected: " ++ (show expectedPreds) ++ "\nGot: " ++ (show preds)
                False -> liftIO $ putStrLn $ "testFillSuccPred: FAIL\nExpected: " ++ (show expectedSuccs) ++ "\nGot: " ++ (show succs)
            return ()

        expectedSuccs = Map.fromList [("block1", ["block2", "block3"]), ("block2", ["block3"]), ("block3",[]),("entry",[])]
        expectedPreds = Map.fromList [("block1", []), ("block2", ["block1"]), ("block3", ["block2", "block1"]), ("entry",[])]

testPropagateInLocs :: IO ()
testPropagateInLocs = evalStateT (runReaderT test initGlobalEnvB) initGlobalStateB
    where
        test = do
            prepare
            check

        prepare = do
            newFunction "test" (Int BNFC'NoPosition)
            newBlock "block1"
            newBlock "block2"
            newBlock "block3"
            newBlock "block4"
            b1 <- getBlock "test" "block1"
            insertBlock "test" $ b1 {jumps = ["block2", "block3"], outStore = M.fromList [(2,ConstInt 2)] }
            b2 <- getBlock "test" "block2"
            insertBlock "test" $ b2 {jumps = ["block3"], inLocs = S.fromList [2], outStore = M.fromList [(4,ConstInt 4)]}
            b3 <- getBlock "test" "block3"
            insertBlock "test" $ b3 {jumps = ["block4"], inLocs = S.fromList [3]}
            b4 <- getBlock "test" "block4"
            insertBlock "test" $ b4 {jumps = [], inLocs = S.fromList [4]}

        check = do
            f <- getFunction "test"
            fillSuccPred f
            f_ <- getFunction "test"
            propagateInLocs f_
            
            b1 <- getBlock "test" "block1"
            b2 <- getBlock "test" "block2"
            b3 <- getBlock "test" "block3"

            case expectedInLocs1 == (inLocs b1) of
                True -> case expectedInLocs2 == (inLocs b2) of
                    True -> case expectedInLocs3 == (inLocs b3) of
                        True -> liftIO $ putStrLn "testPropagateInLocs: OK"
                        False -> liftIO $ putStrLn $ "testPropagateInLocs: FAIL\nExpected: " ++ (show expectedInLocs3) ++ "\nGot: " ++ (show (inLocs b3))
                    False -> liftIO $ putStrLn $ "testPropagateInLocs: FAIL\nExpected: " ++ (show expectedInLocs2) ++ "\nGot: " ++ (show (inLocs b2))
                False -> liftIO $ putStrLn $ "testPropagateInLocs: FAIL\nExpected: " ++ (show expectedInLocs3) ++ "\nGot: " ++ (show (inLocs b3))
                
            return ()

        expectedInLocs1 = S.fromList [3,4]
        expectedInLocs2 = S.fromList [2,3]
        expectedInLocs3 = S.fromList [3,4]

testPropagateStore :: IO ()
testPropagateStore = test
    where
        test = do
            fnDefs <- evalStateT (runReaderT prepare initGlobalEnvB) initGlobalStateB
            check fnDefs

        prepare = do
            newFunction "test" (Int BNFC'NoPosition)
            newBlock "block1"
            newBlock "block2"
            newBlock "block3"
            newBlock "block4"
            b1 <- getBlock "test" "block1"
            insertBlock "test" $ b1 {condition = (Just $ ConstBool True), jumps = ["block2", "block3"], outStore = M.fromList [(2,ConstInt 2), (3,ConstInt 3), (4,ConstInt 4)] }
            b2 <- getBlock "test" "block2"
            insertBlock "test" $ b2 {jumps = ["block3"], inLocs = S.fromList [2], outStore = M.fromList [(4,ConstInt 4)]}
            b3 <- getBlock "test" "block3"
            insertBlock "test" $ b3 {jumps = ["block4"], inLocs = S.fromList [3]}
            b4 <- getBlock "test" "block4"
            insertBlock "test" $ b4 {jumps = [], inLocs = S.fromList [4]}

            f <- getFunction "test"
            fillSuccPred f
            f_ <- getFunction "test"
            propagateInLocs f_
            f' <- getFunction "test"
            propagateStore f'
            
            b1 <- getBlock "test" "block1"
            b2 <- getBlock "test" "block2"
            b3 <- getBlock "test" "block3"

            case expectedInLocs1 == (inLocs b1) of
                True -> case expectedInLocs2 == (inLocs b2) of
                    True -> case expectedInLocs3 == (inLocs b3) of
                        True -> liftIO $ putStrLn "testPropagateStore: OK"
                        False -> liftIO $ putStrLn $ "testPropagateStore: FAIL\nExpected b1 = " ++ (show expectedInLocs3) ++ "\nGot: " ++ (show (inLocs b3))
                    False -> liftIO $ putStrLn $ "testPropagateStore: FAIL\nExpected b2 = " ++ (show expectedInLocs2) ++ "\nGot: " ++ (show (inLocs b2))
                False -> liftIO $ putStrLn $ "testPropagateStore: FAIL\nExpected b3 = " ++ (show expectedInLocs3) ++ "\nGot: " ++ (show (inLocs b3))
                
            return ()

            lift $ gets $ BT.functions

        check fnDef = do


            code <- evalStateT (generateLLVM [] fnDef) initialLLVMState 
            hPutStrLn stderr code

        


        expectedInLocs1 = S.fromList [3,4]
        expectedInLocs2 = S.fromList [2,3]
        expectedInLocs3 = S.fromList [3,4]

testRemoveDeadBlocks :: IO ()
testRemoveDeadBlocks = evalStateT (runReaderT test initGlobalEnvB) initGlobalStateB
    where
        test = do
            prepare
            check
    
        prepare = do
            newFunction "test" (Int BNFC'NoPosition)
            newBlock "block1"
            newBlock "block2"
            newBlock "block3"
            newBlock "block4"
            b1 <- getBlock "test" "entry"
            insertBlock "test" $ b1 {jumps = ["block2", "block3"], outStore = M.fromList [(2,ConstInt 2)] }
            b2 <- getBlock "test" "block2"
            insertBlock "test" $ b2 {jumps = ["block3"], inLocs = S.fromList [2], outStore = M.fromList [(4,ConstInt 4)]}
            b3 <- getBlock "test" "block3"
            insertBlock "test" $ b3 {jumps = [], inLocs = S.fromList [3]}
            b4 <- getBlock "test" "block4"
            insertBlock "test" $ b4 {jumps = [], inLocs = S.fromList [4]}

        check = do
            f <- getFunction "test"
            fillSuccPred f
            f_ <- getFunction "test"
            propagateInLocs f_
            f' <- getFunction "test"
            propagateStore f'
            f'' <- getFunction "test"
            removeDeadBlocks f''
            f''' <- getFunction "test"
            let blockList_ = blockList f'''
            let blocks_ = blocks f'''
            case (blockList_ == expectedBlocks) of
                True -> case ((M.keys blocks_) == expectedBlockKyes) of
                    True -> liftIO $ putStrLn "testRemoveDeadBlocks: OK"
                    False -> liftIO $ putStrLn $ "testRemoveDeadBlocks: FAIL\nExpected: " ++ (show expectedBlockKyes) ++ "\nGot: " ++ (show $ M.keys blocks_)
                False -> liftIO $ putStrLn $ "testRemoveDeadBlocks: FAIL\nExpected:  " ++ (show expectedBlocks) ++ "\nGot: " ++ (show blockList_)
            return ()

        expectedBlocks = ["entry", "block2", "block3"]
        expectedBlockKyes = ["block2", "block3", "entry"]




testAll :: IO ()
testAll = do
    testGetFunction
    testGetBlock
    testEmitQuad
    testFillSuccPred
    testPropagateInLocs
    -- testPropagateStore
    testRemoveDeadBlocks

main :: IO ()
main = testAll