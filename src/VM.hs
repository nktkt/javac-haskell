-- | Stack-VM interpreter for the bytecode produced by 'Compile'.
--
-- Uses only 'base' (no containers/array/vector).  Locals are stored
-- in an 'IORef [Value]' and the evaluation stack is threaded through
-- another 'IORef [Value]' (top of stack at the head of the list).
module VM (run) where

import Bytecode
import Ast (Ty(..))
import Data.IORef
import Data.List (find)

-- ---- Runtime values -------------------------------------------------

data Value = VInt !Int | VBool !Bool | VString !String deriving Show

renderValue :: Value -> String
renderValue v = case v of
  VInt n    -> show n
  VBool b   -> if b then "true" else "false"
  VString s -> s

-- ---- Entry point ----------------------------------------------------

run :: Program -> IO ()
run prog = case find miIsMain (prMethods prog) of
  Nothing -> error "no main method"
  Just m  -> do
    _ <- execMethod prog m []
    return ()

-- ---- Method execution -----------------------------------------------

-- Run a method with the given argument values (in parameter order)
-- and return its return value, if any.
execMethod :: Program -> MethodInfo -> [Value] -> IO (Maybe Value)
execMethod prog mi args = do
  -- Initialize locals: the first N slots hold the params, the rest are
  -- placeholders (VInt 0 -- typed writes overwrite them before any
  -- legal read because the typechecker enforces definite assignment).
  let nl    = max (miNLocals mi) (length args)
      param = args
      rest  = replicate (nl - length args) (VInt 0)
  localsRef <- newIORef (param ++ rest)
  stackRef  <- newIORef ([] :: [Value])
  let code = miCode mi
      -- O(n) indexing is fine; method bodies are small in our tests.
      fetch pc = code !! pc
      end      = length code
  let loop pc
        | pc >= end = return Nothing   -- fell off the end (void method)
        | otherwise = do
            let instr = fetch pc
            r <- step prog localsRef stackRef instr pc
            case r of
              Continue pc' -> loop pc'
              Return mv    -> return mv
  loop 0

-- ---- Stepper --------------------------------------------------------

data StepResult = Continue !Int | Return !(Maybe Value)

-- Stack helpers
push :: IORef [Value] -> Value -> IO ()
push r v = modifyIORef' r (v :)

pop :: IORef [Value] -> IO Value
pop r = do
  xs <- readIORef r
  case xs of
    (v:rest) -> do writeIORef r rest; return v
    []       -> error "internal: stack underflow"

-- Pop N values; the result is in reverse-push order (first-popped is
-- the top of the stack).  To recover the original argument order, the
-- caller reverses.
popN :: IORef [Value] -> Int -> IO [Value]
popN _ 0 = return []
popN r n = do v <- pop r; vs <- popN r (n-1); return (v:vs)

readLocal :: IORef [Value] -> Int -> IO Value
readLocal r i = do xs <- readIORef r; return (xs !! i)

writeLocal :: IORef [Value] -> Int -> Value -> IO ()
writeLocal r i v = modifyIORef' r (\xs -> take i xs ++ [v] ++ drop (i+1) xs)

step :: Program -> IORef [Value] -> IORef [Value] -> Instr -> Int -> IO StepResult
step prog locals stk instr pc = case instr of
  PUSH_INT n  -> push stk (VInt n)    >> return (Continue (pc+1))
  PUSH_BOOL b -> push stk (VBool b)   >> return (Continue (pc+1))
  PUSH_STR s  -> push stk (VString s) >> return (Continue (pc+1))

  POP         -> do _ <- pop stk; return (Continue (pc+1))

  LOAD i -> do
    v <- readLocal locals i
    push stk v
    return (Continue (pc+1))
  STORE i -> do
    v <- pop stk
    writeLocal locals i v
    return (Continue (pc+1))

  ADD_I -> binI (+)  stk >> return (Continue (pc+1))
  SUB_I -> binI (-)  stk >> return (Continue (pc+1))
  MUL_I -> binI (*)  stk >> return (Continue (pc+1))
  DIV_I -> do
    b <- pop stk; a <- pop stk
    case (a,b) of
      (VInt _, VInt 0) -> error "division by zero"
      (VInt x, VInt y) -> push stk (VInt (x `quot` y)) >> return (Continue (pc+1))
      _                -> error "internal: DIV_I non-int"
  MOD_I -> do
    b <- pop stk; a <- pop stk
    case (a,b) of
      (VInt _, VInt 0) -> error "division by zero"
      (VInt x, VInt y) -> push stk (VInt (x `rem` y)) >> return (Continue (pc+1))
      _                -> error "internal: MOD_I non-int"
  NEG_I -> do
    v <- pop stk
    case v of
      VInt n -> push stk (VInt (negate n)) >> return (Continue (pc+1))
      _      -> error "internal: NEG_I non-int"

  CONCAT -> do
    b <- pop stk; a <- pop stk
    push stk (VString (renderValue a ++ renderValue b))
    return (Continue (pc+1))

  EQ_V -> do
    b <- pop stk; a <- pop stk
    push stk (VBool (valueEq a b)); return (Continue (pc+1))
  NEQ_V -> do
    b <- pop stk; a <- pop stk
    push stk (VBool (not (valueEq a b))); return (Continue (pc+1))

  LT_I -> cmpI (<)  stk >> return (Continue (pc+1))
  GT_I -> cmpI (>)  stk >> return (Continue (pc+1))
  LE_I -> cmpI (<=) stk >> return (Continue (pc+1))
  GE_I -> cmpI (>=) stk >> return (Continue (pc+1))

  NOT_B -> do
    v <- pop stk
    case v of
      VBool b -> push stk (VBool (not b)) >> return (Continue (pc+1))
      _       -> error "internal: NOT_B non-bool"

  JMP t -> return (Continue t)
  JMP_IF_FALSE t -> do
    v <- pop stk
    case v of
      VBool False -> return (Continue t)
      VBool True  -> return (Continue (pc+1))
      _           -> error "internal: JMP_IF_FALSE non-bool"
  JMP_IF_TRUE t -> do
    v <- pop stk
    case v of
      VBool True  -> return (Continue t)
      VBool False -> return (Continue (pc+1))
      _           -> error "internal: JMP_IF_TRUE non-bool"

  CALL name n -> do
    vs <- popN stk n
    let argsInOrder = reverse vs  -- popN yields reversed
    case find ((== name) . miName) (prMethods prog) of
      Nothing -> error ("internal: unknown method " ++ name)
      Just callee -> do
        r <- execMethod prog callee argsInOrder
        case r of
          Just v  -> push stk v
          Nothing -> return ()
        return (Continue (pc+1))

  RET -> do
    v <- pop stk
    return (Return (Just v))
  RET_VOID -> return (Return Nothing)

  PRINTLN_I -> do
    v <- pop stk
    case v of
      VInt n -> putStrLn (show n) >> return (Continue (pc+1))
      _      -> error "internal: PRINTLN_I non-int"
  PRINTLN_B -> do
    v <- pop stk
    case v of
      VBool b -> putStrLn (if b then "true" else "false") >> return (Continue (pc+1))
      _       -> error "internal: PRINTLN_B non-bool"
  PRINTLN_S -> do
    v <- pop stk
    case v of
      VString s -> putStrLn s >> return (Continue (pc+1))
      _         -> error "internal: PRINTLN_S non-string"

-- ---- Binary op helpers ---------------------------------------------

binI :: (Int -> Int -> Int) -> IORef [Value] -> IO ()
binI op stk = do
  b <- pop stk; a <- pop stk
  case (a, b) of
    (VInt x, VInt y) -> push stk (VInt (op x y))
    _                -> error "internal: int op on non-int"

cmpI :: (Int -> Int -> Bool) -> IORef [Value] -> IO ()
cmpI op stk = do
  b <- pop stk; a <- pop stk
  case (a, b) of
    (VInt x, VInt y) -> push stk (VBool (op x y))
    _                -> error "internal: int cmp on non-int"

valueEq :: Value -> Value -> Bool
valueEq (VInt a)    (VInt b)    = a == b
valueEq (VBool a)   (VBool b)   = a == b
valueEq (VString a) (VString b) = a == b
valueEq _ _ = error "internal: EQ_V on mismatched types"
