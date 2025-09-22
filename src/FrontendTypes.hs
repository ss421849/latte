module FrontendTypes where

import Exceptions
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

-- type Global a = StateT GlobalState (ReaderT GlobalEnv IO) a 
type Global a = ReaderT GlobalEnv (StateT GlobalState IO) a 

data GlobalState = GlobalState {
    locsNum_ :: Loc,
    hasRetMet_ :: Bool
    -- varCount :: Integer
}

initGlobalState :: GlobalState
initGlobalState = GlobalState {
    locsNum_ = 0,
    hasRetMet_ = False
    -- varCount = 0
}

setHasRetMet_ :: Bool -> GlobalState -> GlobalState
setHasRetMet_ b g = g { hasRetMet_ = b }

data GlobalEnv = GlobalEnv {
    varEnv_ :: VarEnv,
    -- curVarEnv :: VarEnv,    -- Deklaracje zmiennych w obrębie obecnego bloku
    retType_ :: Type,    -- type of value to be returned from current function
    funEnv_ :: FunEnv,
    depth_ :: Int
}

type VarEnv = M.Map Ident VarDesc

data VarDesc = VarDesc {
    varType_ :: Type,
    varLoc_ :: Loc,
    declDepth_ :: Int
} deriving(Eq)

newVarDesc :: Type -> Int -> Global VarDesc
newVarDesc typ depth = return VarDesc { varType_ = typ, varLoc_ = 0, declDepth_ = depth } -- TODO Zrób sensowniejsze ustawianie varLoc_

type Loc = Int

type FunEnv = M.Map Ident FunDesc

data FunDesc = FunDesc {
    fdType_ :: Type,
    args_ :: [Arg],
    block_ :: Block
}

initGlobalEnv :: GlobalEnv 
initGlobalEnv = g
    where 
        g = GlobalEnv {
            varEnv_ = M.empty,
            retType_ = Void BNFC'NoPosition,
            funEnv_ = fe,
            depth_ = 1 
        }
        fe :: FunEnv
        fe = M.fromList [((Ident "printInt"), printInt), ((Ident "printString"),printString), ((Ident "readInt"), readInt), ((Ident "readString"),readString)]
        printInt :: FunDesc
        printInt = FunDesc {
            fdType_ = (Void BNFC'NoPosition),
            args_ = [(Arg BNFC'NoPosition (Int BNFC'NoPosition) (Ident "x"))],
            block_ = (Block BNFC'NoPosition [])
        }
        printString :: FunDesc
        printString = FunDesc {
            fdType_ = (Void BNFC'NoPosition),
            args_ = [(Arg BNFC'NoPosition (Str BNFC'NoPosition) (Ident "s"))],
            block_ = (Block BNFC'NoPosition [])
        }
        readInt :: FunDesc
        readInt = FunDesc {
            fdType_ = (Int BNFC'NoPosition),
            args_ = [],
            block_ = (Block BNFC'NoPosition [])
        }
        readString :: FunDesc
        readString = FunDesc {
            fdType_ = (Str BNFC'NoPosition),
            args_ = [],
            block_ = (Block BNFC'NoPosition [])
        }


setVarEnv :: VarEnv -> GlobalEnv -> GlobalEnv
setVarEnv v g = g { varEnv_ = v }

setFunEnv :: FunEnv -> GlobalEnv -> GlobalEnv
setFunEnv f g = g { funEnv_ = f }

setRetType :: Type -> GlobalEnv -> GlobalEnv
setRetType t g = g { retType_ = t }

incrEnvDepth :: GlobalEnv -> GlobalEnv
incrEnvDepth g = g { depth_ = (depth_ g) + 1 }


compareTypes :: Type -> Type -> Bool
compareTypes (Int _) (Int _) = True
compareTypes (Str _) (Str _) = True
compareTypes (Bool _) (Bool _) = True
compareTypes (Void _) (Void _) = True
compareTypes _ _ = False

checkInt :: Type -> Bool
checkInt (Int _) = True
checkInt _ = False

checkBool :: Type -> Bool
checkBool (Bool _) = True
checkBool _ = False

checkString :: Type -> Bool
checkString (Str _) = True
checkString _ = False
