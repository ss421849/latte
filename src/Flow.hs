module Flow where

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


runFlowAnalize :: GlobalStateB -> GlobalEnvB -> ([GlobConst], FnDefB) -> IO ([GlobConst], FnDefB)
runFlowAnalize initState initReader prog = evalStateT (runReaderT (flowAnalise prog) initReader) initState

flowAnalise :: ([GlobConst], FnDefB) -> GlobalB ([GlobConst], FnDefB)
flowAnalise (globs, fns) = do
    lift $ modify $ \s -> s {functions = fns}
    fns' <- mapM flowAnaliseFn (M.elems fns)
    let newFns = M.fromList $ map (\fn -> (name fn, fn)) fns'
    return (globs, newFns)

flowAnaliseFn :: Function -> GlobalB Function
flowAnaliseFn fn = do
    lift $ modify $ \s -> s {currentFunction = (name fn)}
    -- Uzupełnij successorów i predecessorów
    fillSuccPred fn
    
    -- Uzupełnij inLocs w blokach 
    -- (dodaję elementy z inLocs z succesorów każdego bloku do jego inLocs, o ile nie ma tego Loca w jego outStore)
    fn2 <- getCurFunction
    removeDeadBlocks fn2

    -- Przekazuj outStore z poprzedniego bloku do inStore następnego i uzupełnij phi (dla kluczy z inLocs następnego)
    -- Zastąp Dummy w quads i outStore wartościami z inStore 
    fn3 <- getCurFunction
    propagateInLocs fn3

    fn4 <- getCurFunction
    propagateStore fn4

    -- bb <- getBlock (name fn) "if0.end"
    -- case M.lookup (label bb) (predecessors fn4) of 
    --     Nothing -> liftIO $ hPutStrLn stderr "No preds for if0.end"
    --     Just preds -> liftIO $ hPutStrLn stderr $ "if0.end preds: " ++ show preds
    -- liftIO $ hPutStrLn stderr $ (label bb) ++ " preds: " ++ show (predecessors fn4 M.! (label bb))

    getFunction (name fn)
    
fillSuccPred :: Function -> GlobalB ()
fillSuccPred fn = do
    let blocks_ = blocks fn
    let succs = M.fromList $ map (\b -> (label b, jumps b)) $ M.elems blocks_
    insertFunction (name fn) $ fn {successors = succs}
    mapM_ fillPred $ M.elems blocks_
    fn' <- getFunction (name fn)
    let newPreds = foldl' insertIfMissing (predecessors fn') (blockList fn')
    insertFunction (name fn) $ fn' {predecessors = newPreds}
    where
        fillPred :: BasicBlock -> GlobalB ()
        fillPred bb = add2pred (jumps bb) (label bb)
            
        add2pred :: [String] -> String -> GlobalB ()
        add2pred [] _ = return ()
        add2pred (x:xs) pred = do
            fn <- getCurFunction
            let succ = M.lookup x (predecessors fn)
            let newPred = helpAdd2pred succ pred
            insertFunction (name fn) $ fn {predecessors = M.insert x newPred (predecessors fn)}
            add2pred xs pred

        helpAdd2pred :: Maybe [String] -> String -> [String]
        helpAdd2pred Nothing pred = [pred]
        helpAdd2pred (Just preds) pred = (pred : preds)

        insertIfMissing acc key = M.insertWith (\_ old -> old) key [] acc

propagateInLocs :: Function -> GlobalB ()
propagateInLocs fn = do
    lift $ modify $ \s -> s {hasChangeMet = False}
    propagateInLocs_ (blockList fn)
    hcm <- lift $ gets hasChangeMet
    case hcm of
        True -> do
            fn' <- getFunction (name fn)
            propagateInLocs fn'
        otherwise -> return ()
    where
        propagateInLocs_ :: [String] -> GlobalB ()
        propagateInLocs_ [] = return ()
        propagateInLocs_ (bName:bList) = do
            propagateInLocs_ bList
            block <- getBlock (name fn) bName
            passInLocs block $ (predecessors fn) M.! bName

        passInLocs :: BasicBlock -> [String] -> GlobalB ()
        passInLocs _ [] = return ()
        passInLocs bb (pred:preds) = do
            -- Dla każdego predecessora sprawdź, czy coś z mojego inLocs 
            -- brakuje w jego inLocs lub w kluczach jego outStore 
            -- jeśli tak, to dodaj to, do jego inLocs
            cf <- getCurFunction
            let predBlock = (blocks cf) M.! pred
            let outLocs = M.keysSet (outStore predBlock)
            let allPredLocs = S.union outLocs (inLocs predBlock)
            let missingLocs = S.difference (inLocs bb) allPredLocs
            case missingLocs == S.empty of
                True -> return ()
                otherwise -> do
                    insertBlock (name cf) $ predBlock { inLocs = S.union (inLocs predBlock) missingLocs }
                    lift $ modify $ \s -> s {hasChangeMet = True}

            passInLocs bb preds

propagateStore :: Function -> GlobalB ()
propagateStore fn = do
    lift $ modify $ \s -> s {hasChangeMet = False}
    propagateStore_ (blockList fn)
    hcm <- lift $ gets hasChangeMet
    case hcm of
        True -> do
            fn' <- getFunction (name fn)
            propagateStore fn'
        otherwise -> return ()
    where
        propagateStore_ :: [String] -> GlobalB ()
        propagateStore_ [] = return ()
        propagateStore_ (bName:bList) = do
            bb <- getBlock (name fn) bName
            let (newQuads, inStore_) = overrideQuads (inStore bb) (quads bb)
            let newOutStore = overrideOutStore inStore_ (outStore bb) (M.keys inStore_)
            let bb' = bb { quads = newQuads, outStore = newOutStore }
            insertBlock (name fn) bb'
            passInStore bb' $ (successors fn) M.! bName
            propagateStore_ bList

        passInStore :: BasicBlock -> [String] -> GlobalB ()
        passInStore _ [] = return ()
        passInStore bb (succ:succs) = do
            cf <- getCurFunction
            let succBlock = (blocks cf) M.! succ
            propagateValues succ (S.toList $ inLocs succBlock) (outStore bb) (label bb)
            passInStore bb succs

        overrideOutStore :: Store -> Store -> [Loc] -> Store
        overrideOutStore _ outStore [] = outStore
        overrideOutStore inStore outStore (l:locs) = case M.lookup l outStore of
            Nothing -> overrideOutStore inStore (M.insert l (inStore M.! l) outStore) locs
            Just (Dummy i) -> overrideOutStore inStore (M.insert l (inStore M.! i) outStore) locs
            otherwise -> overrideOutStore inStore outStore locs

        overrideQuads :: Store -> [Quad] -> ([Quad], Store)
        overrideQuads inStore_ [] = ([], inStore_)
        overrideQuads inStore_ (q:quads) = (q':quads', inStore'')
            where
                (q', inStore') = overrideQuad inStore_ q
                (quads', inStore'') = overrideQuads inStore' quads

                overrideQuad :: Store -> Quad -> (Quad, Store)
                overrideQuad inStore_ (BinOp binOp op1 op2 op3) = (BinOp binOp op1 (overrideOperand op2) (overrideOperand op3), inStore_)
                overrideQuad inStore_ (UnaryOp unOp op1 op2) = (UnaryOp unOp op1 (overrideOperand op2), inStore_)
                overrideQuad inStore_ (Call op1 t str opList) = (Call op1 t str $ map overrideOperand opList, inStore_)
                overrideQuad inStore_ (Return maybeOp) = (Return (fmap overrideOperand maybeOp), inStore_)
                overrideQuad inStore_ (GetPtr op1 i t op2) = (GetPtr op1 i t (overrideOperand op2), inStore_)
                overrideQuad inStore_ (DummyAdd op1 op2 op3) = case typ of
                    (Int _) -> (BinOp Add reg op2' op3', inStore_')
                    otherwise -> (Call reg typ "concat" [op2', op3'], inStore_')
                    where
                        op2' = overrideOperand op2
                        op3' = overrideOperand op3
                        typ = op2type op2'
                        reg = Reg "add_" (- fromDummy op1) typ
                        inStore_' = M.insert (fromDummy op1) reg inStore_

                fromDummy :: Operand -> Integer
                fromDummy (Dummy i) = i
                fromDummy _ = error "Not a dummy"

            
                overrideOperand :: Operand -> Operand
                overrideOperand (Dummy loc) = inStore_ M.! loc
                overrideOperand op = op

        propagateValues :: String -> [Loc] -> Store -> String -> GlobalB ()
        propagateValues _ [] _ _ = return ()
        propagateValues targetBName (loc:locs) srcOutStore source = do
            propagateValue targetBName loc srcOutStore source    
            propagateValues targetBName locs srcOutStore source    

        propagateValue :: String -> Loc -> Store -> String -> GlobalB ()
        propagateValue targetBName loc srcOutStore source = do
            -- Bierzesz loci z inLocs succBlocku i outStore bb
            -- I dorzucasz do list z phi parę ([wartość z outStore], (label bb))
            -- Jeśli nie ma tego klucza w phi to go stwórz i dodaj nowy operand do inStore
            let op = srcOutStore M.! loc
            bb <- getBlock (name fn) targetBName
            let phi_ = phi bb
            -- Jeśli nie ma loc w inStore to stwórz:
            -- * nowy rejestr reg
            -- * wrzuć loc reg do inStore
            -- * wrzuc loc Phi reg [] do phi
            -- Dodaj (op, sourceBName) do phi loc
            case M.lookup loc phi_ of
                Just (Phi reg phiList) -> do
                    insertBlock (name fn) $ bb { phi = M.insert loc (Phi reg ((op, source):phiList)) phi_}
                Nothing -> do
                    reg <- newReg "p" (op2type op)
                    let inStore_ = inStore bb
                    insertBlock (name fn) $ bb { 
                        inStore = M.insert loc reg inStore_,
                        phi = M.insert loc (Phi reg [(op, source)]) phi_
                        }
            return ()

removeDeadBlocks :: Function -> GlobalB ()
removeDeadBlocks fn = do
    lift $ modify $ \s -> s {hasChangeMet = False}
    removeDeadBlocks_ (blockList fn)
    hcm <- lift $ gets hasChangeMet
    case hcm of
        True -> do
            fn' <- getFunction (name fn)
            removeDeadBlocks fn'
        otherwise -> return ()
    where
        -- Jeśli natrafisz na blok inny niż "entry", 
        -- który nie ma żadnych poprzedników, to go usuń
        removeDeadBlocks_ :: [String] -> GlobalB ()
        removeDeadBlocks_ [] = return ()
        removeDeadBlocks_ ("entry":bList) = removeDeadBlocks_ bList
        removeDeadBlocks_ (bName:bList) = do
            bb <- getBlock (name fn) bName
            let preds = (predecessors fn) M.! bName
            case preds of
                [] -> do
                    removeBlock (name fn) bName
                    removeDeadBlocks_ bList
                otherwise -> removeDeadBlocks_ bList
        
        removeBlock :: String -> String -> GlobalB ()
        removeBlock fName bName = do
            lift $ modify $ \s -> s {hasChangeMet = True}
            cf <- getCurFunction
            let blocks_ = blocks cf
            let preds = (predecessors cf) M.! bName
            let succs = (successors cf) M.! bName
            let newPreds = M.map (filter (/= bName)) $ M.delete bName (predecessors cf)
            let newSuccs = M.map (filter (/= bName)) $ M.delete bName (successors cf)
            let newBlocks = M.delete bName blocks_
            let newBlockList = delete bName (blockList cf)
            insertFunction fName $ cf { predecessors = newPreds, successors = newSuccs, blocks = newBlocks, blockList = newBlockList }
