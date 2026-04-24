-- | Tree-walking interpreter for the Java subset.
--
-- Assumes the program has been type-checked already.  Variable cells
-- are held in 'IORef's; the environment is a stack of frames kept in
-- a single IORef so we can push/pop scopes easily.
module Interp (run) where

import Ast
import Control.Exception (Exception, catch, throwIO, evaluate)
import Control.Monad (when, foldM_)
import Data.IORef
import Data.List (find)

-- Runtime values --------------------------------------------------------

data Value
  = VInt    !Int
  | VBool   !Bool
  | VString !String
  | VUnit
  deriving (Show)

-- Return carried as an exception so we can unwind out of nested loops.
data RetExn = RetExn Value deriving Show
instance Exception RetExn

-- Environment: a stack of frames.  Head is the innermost scope.
type Frame = [(String, IORef Value)]
type EnvRef = IORef [Frame]

-- Entry point -----------------------------------------------------------

run :: Program -> IO ()
run cls = case find mIsMain (cMethods cls) of
  Nothing -> error "no main method"
  Just m  -> do
    -- main may have been parsed as either no params or a single
    -- String[] args param; neither is usable from the subset, so
    -- we just run the body with an empty environment.
    envRef <- newIORef [[]]
    _ <- (do execBlock cls envRef (mBody m)
             return VUnit)
         `catch` (\(RetExn v) -> return v)
    return ()

-- Call a method ---------------------------------------------------------

callMethod :: ClassDecl -> MethodDecl -> [Value] -> IO Value
callMethod cls m args = do
  when (length args /= length (mParams m)) $
    error ("internal: bad arity calling " ++ mName m)
  -- Fresh env: a single frame with the parameters bound to fresh cells.
  paramCells <- mapM (\(p, v) -> do r <- newIORef v; return (pName p, r))
                     (zip (mParams m) args)
  envRef <- newIORef [paramCells]
  r <- (do execBlock cls envRef (mBody m)
           return VUnit)
       `catch` (\(RetExn v) -> return v)
  return r

-- Statement execution ---------------------------------------------------

execBlock :: ClassDecl -> EnvRef -> [Stmt] -> IO ()
execBlock cls envRef ss = do
  pushFrame envRef
  foldM_ (\() s -> execStmt cls envRef s) () ss
  popFrame envRef

execStmt :: ClassDecl -> EnvRef -> Stmt -> IO ()
execStmt cls envRef s = case s of
  SVarDecl _ty name mInit -> do
    v0 <- case mInit of
            Nothing -> return (defaultValue _ty)
            Just e  -> evalExpr cls envRef e
    cell <- newIORef v0
    addToInnermost envRef name cell

  SAssign name e -> do
    v <- evalExpr cls envRef e
    cell <- lookupCell envRef name
    writeIORef cell v

  SIf cond tBranch mElse -> do
    vb <- evalExpr cls envRef cond
    case vb of
      VBool True  -> execStmt cls envRef tBranch
      VBool False -> maybe (return ()) (execStmt cls envRef) mElse
      _           -> error "internal: non-bool if condition"

  SWhile cond body -> loop
    where
      loop = do
        vb <- evalExpr cls envRef cond
        case vb of
          VBool True  -> execStmt cls envRef body >> loop
          VBool False -> return ()
          _           -> error "internal: non-bool while condition"

  SReturn Nothing  -> throwIO (RetExn VUnit)
  SReturn (Just e) -> do
    v <- evalExpr cls envRef e
    throwIO (RetExn v)

  SExpr e -> do
    _ <- evalExpr cls envRef e
    return ()

  SBlock ss -> execBlock cls envRef ss

defaultValue :: Ty -> Value
defaultValue TInt    = VInt 0
defaultValue TBool   = VBool False
defaultValue TString = VString ""
defaultValue TVoid   = VUnit

-- Expression evaluation -------------------------------------------------

evalExpr :: ClassDecl -> EnvRef -> Expr -> IO Value
evalExpr cls envRef e = case e of
  EInt n    -> return (VInt n)
  EBool b   -> return (VBool b)
  EString s -> return (VString s)

  EVar v -> do
    cell <- lookupCell envRef v
    readIORef cell

  EBin op l r -> evalBin cls envRef op l r

  EUn Neg x -> do
    v <- evalExpr cls envRef x
    case v of
      VInt n -> return (VInt (negate n))
      _      -> error "internal: unary - non-int"
  EUn Not x -> do
    v <- evalExpr cls envRef x
    case v of
      VBool b -> return (VBool (not b))
      _       -> error "internal: unary ! non-bool"

  ECall name args -> do
    argVs <- mapM (evalExpr cls envRef) args
    case find ((== name) . mName) (cMethods cls) of
      Nothing -> error ("internal: unknown method " ++ name)
      Just m  -> callMethod cls m argVs

  EPrintln x -> do
    v <- evalExpr cls envRef x
    putStrLn (renderPrint v)
    return VUnit

renderPrint :: Value -> String
renderPrint v = case v of
  VInt n    -> show n
  VBool b   -> if b then "true" else "false"
  VString s -> s
  VUnit     -> "" -- should not happen after typecheck

evalBin :: ClassDecl -> EnvRef -> BOp -> Expr -> Expr -> IO Value
evalBin cls envRef op l r = case op of
  OpAnd -> do
    vl <- evalExpr cls envRef l
    case vl of
      VBool False -> return (VBool False)
      VBool True  -> evalExpr cls envRef r
      _           -> error "internal: && non-bool"
  OpOr -> do
    vl <- evalExpr cls envRef l
    case vl of
      VBool True  -> return (VBool True)
      VBool False -> evalExpr cls envRef r
      _           -> error "internal: || non-bool"
  _ -> do
    vl <- evalExpr cls envRef l
    vr <- evalExpr cls envRef r
    -- Force so that errors such as division-by-zero surface here,
    -- not lazily inside an IORef cell.
    evaluate (applyBin op vl vr)

applyBin :: BOp -> Value -> Value -> Value
applyBin op a b = case (op, a, b) of
  (Add, VInt x, VInt y)       -> VInt (x + y)
  (Add, VString x, VString y) -> VString (x ++ y)
  (Add, VString x, VInt y)    -> VString (x ++ show y)
  (Add, VInt x, VString y)    -> VString (show x ++ y)
  (Sub, VInt x, VInt y)       -> VInt (x - y)
  (Mul, VInt x, VInt y)       -> VInt (x * y)
  (Div, VInt _, VInt 0)       -> error "division by zero"
  (Div, VInt x, VInt y)       -> VInt (x `quot` y)
  (Mod, VInt _, VInt 0)       -> error "division by zero"
  (Mod, VInt x, VInt y)       -> VInt (x `rem` y)

  (OpEq, VInt x, VInt y)         -> VBool (x == y)
  (OpEq, VBool x, VBool y)       -> VBool (x == y)
  (OpEq, VString x, VString y)   -> VBool (x == y)
  (OpNeq, VInt x, VInt y)        -> VBool (x /= y)
  (OpNeq, VBool x, VBool y)      -> VBool (x /= y)
  (OpNeq, VString x, VString y)  -> VBool (x /= y)

  (OpLt, VInt x, VInt y) -> VBool (x <  y)
  (OpGt, VInt x, VInt y) -> VBool (x >  y)
  (OpLe, VInt x, VInt y) -> VBool (x <= y)
  (OpGe, VInt x, VInt y) -> VBool (x >= y)

  _ -> error "internal: bad binary op combination"

-- Env helpers -----------------------------------------------------------

pushFrame :: EnvRef -> IO ()
pushFrame r = modifyIORef' r ([] :)

popFrame :: EnvRef -> IO ()
popFrame r = modifyIORef' r drop1
  where
    drop1 (_:xs) = xs
    drop1 []     = []

addToInnermost :: EnvRef -> String -> IORef Value -> IO ()
addToInnermost r name cell = modifyIORef' r go
  where
    go (f:rest) = ((name, cell) : f) : rest
    go []       = [[(name, cell)]]

lookupCell :: EnvRef -> String -> IO (IORef Value)
lookupCell r name = do
  frames <- readIORef r
  case lookupInFrames frames name of
    Just c  -> return c
    Nothing -> error ("internal: unknown variable " ++ name)

lookupInFrames :: [Frame] -> String -> Maybe (IORef Value)
lookupInFrames [] _ = Nothing
lookupInFrames (f:rest) n = case lookup n f of
  Just c  -> Just c
  Nothing -> lookupInFrames rest n
