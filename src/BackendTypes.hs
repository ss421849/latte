module BackendTypes where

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

import qualified Data.Map as Map
import qualified Data.List as List

data Operand
  = Reg String Integer Type        -- ^ rejestr
  | ConstInt Integer    -- ^ Stała liczbowa
  | ConstStr String Integer     -- ^ Stała liczba oznacza numer rejestru ze stałą
  | ConstBool Bool      -- ^ Stała logiczna
  | Dummy Loc           -- Designed for blocks 
  deriving (Eq, Ord, Show)

op2type :: Operand -> Type
op2type (Reg _ _ t) = t
op2type (ConstInt _) = Int BNFC'NoPosition
op2type (ConstStr _ _) = Str BNFC'NoPosition
op2type (ConstBool _) = Bool BNFC'NoPosition
op2type (Dummy _) = Void BNFC'NoPosition
-- op2type (Dummy _) = error "Dummy operand has no type"

data BinOp
  = Add | Sub | Mul | QDiv | QMod      -- ^ Operatory arytmetyczne
  | And | Or                         -- ^ Operatory logiczne
  | Lt | Le | Gt | Ge | Eq | Ne      -- ^ Operatory relacyjne
  deriving (Eq, Show)

data UnaryOp
  = UNeg | UNot
  deriving (Eq, Show)

-- | Typ reprezentujący instrukcje w kodzie czwórkowym.
data Quad
  = BinOp BinOp Operand Operand Operand  -- ^ Operacja binarna: x = y op z
  | UnaryOp UnaryOp Operand Operand      -- ^ Operacja unarna: x = op y
  | Call Operand Type String [Operand]        -- ^ Wywołanie funkcji: call f(args)
  | Return (Maybe Operand)               -- ^ Zwracanie wartości z funkcji: return x
  | GetPtr Operand Integer Type Operand               -- ^ Pobranie wskaźnika na zmienną: x = &y
  | DummyAdd Operand Operand Operand
  deriving (Eq, Show)

data Phi = Phi Operand [(Operand, String)] deriving (Eq, Show)

type Loc = Integer

type Store = M.Map Loc Operand

type LocSet = S.Set Loc

data BasicBlock = BasicBlock {
    label :: String,
    phi :: M.Map Loc Phi,
    inLocs :: LocSet,
    inStore :: Store,
    outStore :: Store,
    quads :: [Quad],
    jumps :: [String],
    hasRetMet :: Bool,
    condition :: Maybe Operand,
    cse :: M.Map String Operand
} deriving Show

data Function = Function {
    name :: String,
    retType :: Type,
    args :: [Operand],
    blocks :: M.Map String BasicBlock,
    blockList :: [String],
    currentBlock :: String,
    successors :: M.Map String [String],    -- For optimizations
    predecessors :: M.Map String [String]  -- For optimizations
} deriving Show

type GlobConst = Operand

type FnDefB = M.Map String Function

data GlobalStateB = GlobalStateB {
    functions :: FnDefB,
    currentFunction :: String,
    nextLoc :: Loc,
    nextReg :: Integer,
    nextLabel :: Integer,
    nextDummy :: Integer,
    globals :: [GlobConst],
    -- For optimizations
    hasChangeMet :: Bool,
    overrides :: M.Map Operand Operand
} deriving Show

type Symbols = Map.Map Ident Loc

type FnTypes = Map.Map Ident Type

data GlobalEnvB = GlobalEnvB {
    symbols :: Symbols,
    fnTypes :: FnTypes
}

initBasicBlock :: String -> BasicBlock
initBasicBlock l = BasicBlock {
    label = l,
    phi = M.empty,
    inLocs = S.empty,
    inStore = M.empty,
    outStore = M.empty,
    quads = [],
    jumps = [],
    hasRetMet = False,
    condition = Nothing,
    cse = M.empty
}

initFunction :: String -> Type -> Function
initFunction n t = Function {
    name = n,
    retType = t,
    args = [],
    blocks = M.empty,
    blockList = [],
    currentBlock = "",
    successors = M.empty,
    predecessors = M.empty
}

initGlobalStateB :: GlobalStateB
initGlobalStateB = GlobalStateB {
    functions = M.empty,
    currentFunction = "",
    nextLoc = 0,
    nextReg = 0,
    nextLabel = 0,
    nextDummy = -1,
    globals = [],
    hasChangeMet = False,
    overrides = M.empty
}

initGlobalEnvB :: GlobalEnvB
initGlobalEnvB = g
  where
    g = GlobalEnvB {
        symbols = Map.empty,
        fnTypes = ft
    }
    ft :: FnTypes
    printInt = ((Ident "printInt"), (Void BNFC'NoPosition))
    printString = ((Ident "printString"), (Void BNFC'NoPosition))
    readInt = ((Ident "readInt"), (Int BNFC'NoPosition))
    readString = ((Ident "readString"), (Str BNFC'NoPosition))
    concat = ((Ident "concat"), (Str BNFC'NoPosition))
    ft = Map.fromList [printInt, printString, readInt, readString, concat]
    
type GlobalB a = ReaderT GlobalEnvB (StateT GlobalStateB IO) a 

getFunction :: String -> GlobalB Function
getFunction fName = do
    fs <- lift $ gets functions
    return $ fs M.! fName

getCurFunction :: GlobalB Function
getCurFunction = do
    cf <- lift $ gets currentFunction
    getFunction cf

getBlock :: String -> String -> GlobalB BasicBlock
getBlock fName bName = do
    f <- getFunction fName
    return $ (blocks f) M.! bName

getCurBlock :: GlobalB BasicBlock
getCurBlock = do
    cf <- getCurFunction
    let cb = currentBlock cf
    return $ (blocks cf) M.! cb

setCurrentBlock :: String -> GlobalB ()
setCurrentBlock bName = do
    cf <- getCurFunction
    let f' = cf {currentBlock = bName}
    lift $ modify $ \s -> s {functions = M.insert (name cf) f' (functions s)}

insertBlock :: String -> BasicBlock -> GlobalB ()
insertBlock fName bb = do
    f <- getFunction fName
    let b = blocks f
    let b' = M.insert (label bb) bb b
    let f' = f {blocks = b'}
    lift $ modify $ \s -> s {functions = M.insert (name f) f' (functions s)}

insertCurBlock :: BasicBlock -> GlobalB ()
insertCurBlock bb = do
    cf <- lift $ gets currentFunction
    insertBlock cf bb
    setCurrentBlock (label bb)

newBlock :: String -> GlobalB ()
newBlock l = do
    let bb = initBasicBlock l
    cf <- getCurFunction
    let f' = cf {blockList = (blockList cf) ++ [(label bb)]}
    lift $ modify $ \s -> s {functions = M.insert (name cf) f' (functions s)}
    insertCurBlock bb

insertArgs :: [Operand] -> GlobalB ()
insertArgs args = do
    cf <- getCurFunction
    let f' = cf {args = args}
    lift $ modify $ \s -> s {functions = M.insert (name cf) f' (functions s)}

emit :: Quad -> GlobalB ()
emit q = do
    bb <- getCurBlock
    insertCurBlock $ bb {quads = (quads bb) ++ [q]}

emitGlobal :: GlobConst -> GlobalB ()
emitGlobal g = do
    gs <- lift $ gets globals
    lift $ modify $ \s -> s {globals = g : gs}

emitHasRetMet :: Bool -> GlobalB ()
emitHasRetMet bool = do
    bb <- getCurBlock
    insertCurBlock $ bb {hasRetMet = bool}

getJumps :: GlobalB (Maybe Operand, [String])
getJumps = do
    bb <- getCurBlock
    return (condition bb, jumps bb)

setJumps :: (Maybe Operand, [String]) -> GlobalB ()
setJumps (c, js) = do
    bb <- getCurBlock
    insertCurBlock $ bb {condition = c, jumps = js}

emitInLoc :: Loc -> GlobalB ()
emitInLoc l = do
    bb <- getCurBlock
    insertCurBlock $ bb {inLocs = S.insert l (inLocs bb)}

emitOutStore :: Loc -> Operand -> GlobalB ()
emitOutStore l o = do
    bb <- getCurBlock
    insertCurBlock $ bb {outStore = M.insert l o (outStore bb)}

outStoreLookup :: Loc -> GlobalB Operand
outStoreLookup l = do
    bb <- getCurBlock
    let op = M.lookup l (outStore bb)
    case op of
        Just o -> return o
        Nothing -> do
          emitInLoc l
          return $ Dummy l

getNextLoc :: GlobalB Loc
getNextLoc = do
    l <- lift $ gets nextLoc
    lift $ modify $ \s -> s {nextLoc = l + 1}
    return l

getNextReg :: GlobalB Integer
getNextReg = do
    r <- lift $ gets nextReg
    lift $ modify $ \s -> s {nextReg = r + 1}
    return r

newReg :: String -> Type -> GlobalB Operand
newReg str t = do
    r <- getNextReg
    return $ Reg str r t

constStrFromReg :: String -> Operand -> GlobalB Operand
constStrFromReg str (Reg _ r _) = return $ ConstStr str r

getNextLabel :: GlobalB Integer
getNextLabel = do
    l <- lift $ gets nextLabel
    lift $ modify $ \s -> s { nextLabel = l + 1 }
    return l

getNextDummy :: GlobalB Integer
getNextDummy = do
    d <- lift $ gets nextDummy
    lift $ modify $ \s -> s { nextDummy = d - 1 }
    return d

newDummy :: GlobalB Operand
newDummy = do
    d <- getNextDummy
    return $ Dummy d

insertFunction :: String -> Function -> GlobalB ()
insertFunction fName f = lift $ modify $ \s -> s {functions = M.insert fName f (functions s), currentFunction = fName}

newFunction :: String -> Type ->  GlobalB ()
newFunction fName t = do
    let f = initFunction fName t
    insertFunction fName f
    newBlock "entry"
    -- insertCurBlock (initBasicBlock "entry")


setSymbols :: Symbols -> GlobalEnvB -> GlobalEnvB
setSymbols syms env = env { symbols = syms }

insertSymbol :: Ident -> Loc -> GlobalEnvB -> GlobalEnvB
insertSymbol id loc env = env { symbols = Map.insert id loc (symbols env) }
