module Optims where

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
import LLVMCodeGen (op2Str)
import System.IO (stderr, hPutStrLn)

runOptimize :: ([GlobConst], FnDefB) -> IO ([GlobConst], FnDefB)
runOptimize prog = evalStateT (runReaderT (optimize prog) initGlobalEnvB) initGlobalStateB

optimize :: ([GlobConst], FnDefB) -> GlobalB ([GlobConst], FnDefB)
optimize (globs, fns) = do
    lift $ modify $ \s -> s {functions = fns}
    fns' <- mapM optimizeFn (M.elems fns)
    let newFns = M.fromList $ map (\fn -> (name fn, fn)) fns'
    
    return (globs, newFns)

optimizeFn :: Function -> GlobalB Function
optimizeFn fn = do
    lift $ modify $ \s -> s {currentFunction = (name fn), hasChangeMet = False}
    -- Remove unnecessary Phi nodes
    mapM_ (removeUnnecessaryPhi fn) (blockList fn)
    -- Apply overrides throughout the function
    fn' <- getCurFunction
    mapM_ (applyOverrides fn') (blockList fn')
    -- Perform GCSE
    -- fn'' <- getCurFunction
    -- mapM_ (performGCSE fn'') (blockList fn'')
    -- Perform tail recursion optimization
    -- fn_ <- getCurFunction
    -- tailRecursion fn_
    s <- lift get
    
    if hasChangeMet s
        then optimizeFn =<< getFunction (name fn)
        else getFunction (name fn)

removeUnnecessaryPhi :: Function -> String -> GlobalB ()
removeUnnecessaryPhi fn bName = do
    bb <- getBlock (name fn) bName
    let phi_ = phi bb
    ov <- lift $ gets overrides
    let newPhi = M.filterWithKey (\loc (Phi reg pairs) -> not $ isUnnecessaryPhi reg (map (applyOperandOverride ov . fst) pairs)) phi_
    let overrides_ = M.foldlWithKey (addToOverrides ov) M.empty phi_
    lift $ modify $ \s -> s {overrides = M.union (overrides s) overrides_}
    insertBlock (name fn) $ bb {phi = newPhi}
    let hasPhiChanged = M.size   newPhi /= M.size phi_
    when hasPhiChanged $ lift $ modify $ \s -> s {hasChangeMet = True}
  where
    addToOverrides ov acc loc (Phi reg pairs) =
        let pairs' = (map (applyOperandOverride ov . fst) pairs) in
        if isUnnecessaryPhi reg pairs'
        then let uniqueOps = S.delete reg (S.fromList pairs')
             in M.insert reg (S.elemAt 0 uniqueOps) acc
        else acc
    
    isUnnecessaryPhi reg pairs =
        let uniqueOps = S.delete reg (S.fromList pairs)
        in S.size uniqueOps == 1

applyOverrides :: Function -> String -> GlobalB ()
applyOverrides fn bName = do
    bb <- getBlock (name fn) bName
    ov <- lift $ gets overrides
    let newQuads = map (applyQuadOverrides ov) (quads bb)
    insertBlock (name fn) $ bb {quads = newQuads}
    
applyQuadOverrides :: M.Map Operand Operand -> Quad -> Quad
applyQuadOverrides ov (BinOp binOp op1 op2 op3) = BinOp binOp (applyOperandOverride ov op1) (applyOperandOverride ov op2) (applyOperandOverride ov op3)
applyQuadOverrides ov (UnaryOp unOp op1 op2) = UnaryOp unOp (applyOperandOverride ov op1) (applyOperandOverride ov op2)
applyQuadOverrides ov (Call op1 t str opList) = Call (applyOperandOverride ov op1) t str (map (applyOperandOverride ov) opList)
applyQuadOverrides ov (Return maybeOp) = Return (fmap (applyOperandOverride ov) maybeOp)
applyQuadOverrides ov (GetPtr op1 i t op2) = GetPtr (applyOperandOverride ov op1) i t (applyOperandOverride ov op2)
applyQuadOverrides ov (DummyAdd op1 op2 op3) = DummyAdd (applyOperandOverride ov op1) (applyOperandOverride ov op2) (applyOperandOverride ov op3)

applyOperandOverride :: M.Map Operand Operand -> Operand -> Operand
applyOperandOverride ov op = M.findWithDefault op op ov

quad2se :: Quad -> String
quad2se (BinOp binOp _ op2 op3) = (show binOp) ++ " " ++ (op2Str op2) ++ " " ++ (op2Str op3)
quad2se (UnaryOp unOp _ op2) = (show unOp) ++ " " ++ (op2Str op2)
quad2se (Call _ _ str a) = "Call " ++ str ++ " " ++ (intercalate "," (map op2Str a))
quad2se (Return Nothing) = "Return"
quad2se (Return (Just op)) = "Return " ++ (op2Str op)
quad2se (GetPtr _ _ _ op) = "GetPtr " ++ (op2Str op)
quad2se (DummyAdd _ _ _) = "DummyAdd"

-- performGCSE :: Function -> String -> GlobalB ()
-- performGCSE fn bName = do
--     bb <- getBlock (name fn) bName
--     -- Collect CSE from predecessors
--     let preds = (predecessors fn) M.! bName
--     predCSEs <- mapM (getBlock (name fn) >=> return . cse) preds
--     let combinedCSE = if null preds
--                       then M.empty
--                       else let newCSE = foldl1' (M.intersectionWith (\a b -> if a == b then a else Nothing)) (map (M.map Just) predCSEs)
--                                filteredCSE = M.map fromJust $ M.filter isJust newCSE
--                            in filteredCSE --M.union (cse bb) filteredCSE


--     -- Process quads to remove redundant computations
--     ov <- lift $ gets overrides
--     let (newQuads, newCSE, newOverrides) = foldl processQuad ([], combinedCSE, ov) (quads bb)
--     lift $ modify $ \s -> s {overrides = newOverrides, hasChangeMet = hasChangeMet s || (length newQuads /= length (quads bb))}
--     insertBlock (name fn) $ bb {quads = reverse newQuads, cse = newCSE}
--   where
--     processQuad (accQuads, accCSE, accOverrides) quad =
--         let 
--             neqQuad = applyQuadOverrides accOverrides quad
--             se = quad2se neqQuad
--         in case neqQuad of
--             Return _ -> (neqQuad : accQuads, accCSE, accOverrides)
--             Call _ _ _ _ -> (neqQuad : accQuads, accCSE, accOverrides)
--             otherwise -> if M.member se accCSE 
--                 then (accQuads, accCSE, M.insert (quadResult neqQuad) (accCSE M.! se) accOverrides)
--                 else (neqQuad : accQuads, M.insert se (quadResult neqQuad) accCSE, accOverrides)
    
--     quadResult (BinOp _ op1 _ _) = op1
--     quadResult (UnaryOp _ op1 _) = op1
--     quadResult (Call op1 _ _ _) = op1
--     quadResult (Return _) = error "Return has no result"
--     quadResult (GetPtr op1 _ _ _) = op1
--     quadResult (DummyAdd op1 _ _) = op1

-- tailRecursion :: Function -> GlobalB ()
-- tailRecursion fn = do
--     let blockNames = blockList fn
--     mapM_ processBlock blockNames
--   where
--     processBlock bName = do
--         bb <- getBlock (name fn) bName
--         let quads' = quads bb
--         case reverse quads' of
--             (Return (Just r):Call r' _ fName params:rest) | r == r' && fName == name fn -> do
--                 -- Remove tail call and return
--                 let newQuads = reverse rest
--                 insertBlock (name fn) $ bb {quads = newQuads, jumps = ["entry"], hasRetMet = False}
--                 fn' <- getCurFunction
                
--                 -- Create "entry.start" block if it doesn't exist
--                 let entryStartExists = M.member "entry.start" (blocks fn')
--                 unless entryStartExists $ do
--                     let entryStartBb = (initBasicBlock "entry.start") { jumps = ["entry"] }
--                     insertFunction (name fn) $ fn' {
--                         blocks = M.insert "entry.start" entryStartBb (blocks fn'), 
--                         blockList = "entry.start" : blockList fn', 
--                         predecessors = M.insert "entry" ["entry.start"] $ M.insert "entry.start" [] (predecessors fn'), 
--                         successors = M.insert "entry.start" ["entry"] (successors fn')
--                     }
--                     entryBb <- getBlock (name fn) "entry"
--                     dummyLocs <- mapM (const getNextDummy) params
--                     newRegs <- mapM (\(Reg str _ t) -> newReg str t) params
--                     let newPhi = M.fromList $ zipWith3 (\r r' l -> (l, Phi r [(r', "entry.start")])) newRegs (args fn) dummyLocs
--                     insertBlock (name fn) entryBb {phi = newPhi}
                
--                 -- Create new registers for each argument
--                 -- Update phi in "entry"
--                 entryBb <- getBlock (name fn) "entry"
--                 let newPhi = M.fromList $ zipWith (\(l, Phi op pairs) op2 -> (l, Phi op ((op2, bName):pairs))) (M.toList $ phi entryBb) params 
--                 insertBlock (name fn) $ entryBb {phi = newPhi}

--                 -- Connect bb and entry in predecessors and successors
--                 let preds = predecessors fn
--                 let succs = successors fn
--                 let preds' = M.insert "entry" (nub $ bName : (M.findWithDefault [] "entry" preds)) preds
--                 let succs' = M.insert bName (nub $ "entry" : (M.findWithDefault [] bName succs)) succs
--                 let preds'' = M.insert bName (nub $ "entry" : (M.findWithDefault [] bName preds)) preds
--                 let succs'' = M.insert "entry" (nub $ bName : (M.findWithDefault [] "entry" succs)) succs
--                 insertFunction (name fn) $ fn' {predecessors = preds'', successors = succs''}
                
--             _ -> return ()