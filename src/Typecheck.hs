-- | Static type-checker for the Java subset.
--
-- Throws via 'error' on type errors so that the driver's 'try' can
-- catch them as 'SomeException'.
module Typecheck (check) where

import Ast
import Control.Monad (when, unless, foldM, foldM_)
import Data.List (find)

-- | Scoped environment: a stack of frames.  The head is the innermost
-- (most recently pushed) scope.  Each frame maps variable name -> type.
type Env = [[(String, Ty)]]

-- | Table of method signatures for the current class.
-- Each entry: method name -> (return type, parameter types).
type SigTable = [(String, (Ty, [Ty]))]

-- Entry point -----------------------------------------------------------

check :: Program -> IO ()
check cls = do
  let sigs = buildSigs (cMethods cls)
  -- Check for duplicate method names.
  checkUniqueMethods (cMethods cls)
  mapM_ (checkMethod sigs) (cMethods cls)

buildSigs :: [MethodDecl] -> SigTable
buildSigs = map (\m -> (mName m, (mRet m, map pTy (mParams m))))

checkUniqueMethods :: [MethodDecl] -> IO ()
checkUniqueMethods = go []
  where
    go _ [] = return ()
    go seen (m:rest)
      | mName m `elem` seen =
          errorT ("duplicate method name: " ++ mName m)
      | otherwise = go (mName m : seen) rest

checkMethod :: SigTable -> MethodDecl -> IO ()
checkMethod sigs m = do
  -- Parameters form the outermost frame.
  let paramFrame = map (\p -> (pName p, pTy p)) (mParams m)
  -- No duplicate parameter names.
  checkUniqueParams (mParams m)
  -- Check the body as a block.
  let initialEnv = [paramFrame]
  returnsValue <- checkStmts sigs (mRet m) initialEnv (mBody m)
  -- Non-void methods must return along every path.
  when (mRet m /= TVoid && not returnsValue) $
    errorT ("method " ++ mName m ++ " must return a value of type "
            ++ prettyTy (mRet m))

checkUniqueParams :: [Param] -> IO ()
checkUniqueParams = go []
  where
    go _ [] = return ()
    go seen (p:rest)
      | pName p `elem` seen =
          errorT ("duplicate parameter name: " ++ pName p)
      | otherwise = go (pName p : seen) rest

-- Statement checking ---------------------------------------------------
--
-- Returns True if the statement/block is guaranteed to return along
-- every execution path.  This is used for "missing return" diagnosis.

checkStmts :: SigTable -> Ty -> Env -> [Stmt] -> IO Bool
checkStmts sigs ret env0 stmts = do
  -- Push a fresh frame for the block scope.
  let env = [] : env0
  snd `fmap` foldM step (env, False) stmts
  where
    step (env, rSoFar) s = do
      (env', r) <- checkStmt sigs ret env s
      return (env', rSoFar || r)

-- | Check one statement; return the (possibly updated) env and whether
-- it unconditionally returns.
checkStmt :: SigTable -> Ty -> Env -> Stmt -> IO (Env, Bool)
checkStmt sigs ret env s = case s of
  SVarDecl ty name mInit -> do
    when (ty == TVoid) $
      errorT ("variable " ++ name ++ " cannot have type void")
    -- No redeclaration in the innermost scope.
    case env of
      (frame:_)
        | any ((== name) . fst) frame ->
            errorT ("variable " ++ name ++ " redeclared in the same scope")
      _ -> return ()
    case mInit of
      Nothing -> return ()
      Just e  -> do
        tE <- inferExpr sigs env e
        unless (compatibleInit ty tE) $
          errorT ("cannot initialize " ++ name ++ " : "
                  ++ prettyTy ty ++ " from expression of type "
                  ++ prettyTy tE)
    let env' = case env of
          (frame:rest) -> ((name, ty) : frame) : rest
          []           -> [[(name, ty)]]
    return (env', False)

  SAssign name e -> do
    vTy <- lookupVar env name
    eTy <- inferExpr sigs env e
    unless (compatibleInit vTy eTy) $
      errorT ("cannot assign expression of type " ++ prettyTy eTy
              ++ " to variable " ++ name ++ " : " ++ prettyTy vTy)
    return (env, False)

  SIf cond tBranch mElse -> do
    cTy <- inferExpr sigs env cond
    unless (cTy == TBool) $
      errorT ("if-condition must be boolean, got " ++ prettyTy cTy)
    (_, rT) <- checkStmt sigs ret env tBranch
    case mElse of
      Nothing -> return (env, False)
      Just e  -> do
        (_, rE) <- checkStmt sigs ret env e
        return (env, rT && rE)

  SWhile cond body -> do
    cTy <- inferExpr sigs env cond
    unless (cTy == TBool) $
      errorT ("while-condition must be boolean, got " ++ prettyTy cTy)
    _ <- checkStmt sigs ret env body
    -- We do not attempt to prove the loop always executes at least once.
    return (env, False)

  SReturn Nothing -> do
    unless (ret == TVoid) $
      errorT ("return; used in non-void method (expected "
              ++ prettyTy ret ++ ")")
    return (env, True)

  SReturn (Just e) -> do
    eTy <- inferExpr sigs env e
    when (ret == TVoid) $
      errorT "return with a value used in void method"
    unless (compatibleInit ret eTy) $
      errorT ("return expression has type " ++ prettyTy eTy
              ++ "; expected " ++ prettyTy ret)
    return (env, True)

  SExpr e -> do
    _ <- inferExpr sigs env e
    return (env, False)

  SBlock ss -> do
    r <- checkStmts sigs ret env ss
    return (env, r)

-- Expression typing ----------------------------------------------------

inferExpr :: SigTable -> Env -> Expr -> IO Ty
inferExpr sigs env e = case e of
  EInt _    -> return TInt
  EBool _   -> return TBool
  EString _ -> return TString
  EVar v    -> lookupVar env v

  EBin op l r -> do
    lT <- inferExpr sigs env l
    rT <- inferExpr sigs env r
    inferBin op lT rT

  EUn op x -> do
    xT <- inferExpr sigs env x
    case op of
      Neg -> do
        unless (xT == TInt) $
          errorT ("unary - requires int, got " ++ prettyTy xT)
        return TInt
      Not -> do
        unless (xT == TBool) $
          errorT ("unary ! requires boolean, got " ++ prettyTy xT)
        return TBool

  ECall name args -> do
    case lookup name sigs of
      Nothing -> errorT ("unknown method: " ++ name)
      Just (retTy, paramTys) -> do
        when (length args /= length paramTys) $
          errorT ("method " ++ name ++ " expects "
                  ++ show (length paramTys) ++ " argument(s), got "
                  ++ show (length args))
        argTys <- mapM (inferExpr sigs env) args
        mapM_ (checkArg name) (zip3 [1 :: Int ..] paramTys argTys)
        return retTy

  EPrintln x -> do
    xT <- inferExpr sigs env x
    unless (xT `elem` [TInt, TBool, TString]) $
      errorT ("System.out.println requires int/boolean/String, got "
              ++ prettyTy xT)
    return TVoid

checkArg :: String -> (Int, Ty, Ty) -> IO ()
checkArg mname (i, expected, actual) =
  unless (compatibleInit expected actual) $
    errorT ("argument " ++ show i ++ " of " ++ mname
            ++ " expects " ++ prettyTy expected
            ++ ", got " ++ prettyTy actual)

inferBin :: BOp -> Ty -> Ty -> IO Ty
inferBin op lT rT = case op of
  Add -> case (lT, rT) of
    (TInt, TInt)       -> return TInt
    (TString, TString) -> return TString
    (TString, TInt)    -> return TString
    (TInt, TString)    -> return TString
    _ -> errorT ("+ requires (int,int) or String concat, got "
                 ++ prettyTy lT ++ " and " ++ prettyTy rT)
  Sub -> intInt op lT rT
  Mul -> intInt op lT rT
  Div -> intInt op lT rT
  Mod -> intInt op lT rT
  OpEq  -> equality op lT rT
  OpNeq -> equality op lT rT
  OpLt  -> intIntBool op lT rT
  OpGt  -> intIntBool op lT rT
  OpLe  -> intIntBool op lT rT
  OpGe  -> intIntBool op lT rT
  OpAnd -> boolBool op lT rT
  OpOr  -> boolBool op lT rT
  where
    intInt o a b = do
      unless (a == TInt && b == TInt) $
        errorT (prettyBOp o ++ " requires (int,int), got "
                ++ prettyTy a ++ " and " ++ prettyTy b)
      return TInt
    intIntBool o a b = do
      unless (a == TInt && b == TInt) $
        errorT (prettyBOp o ++ " requires (int,int), got "
                ++ prettyTy a ++ " and " ++ prettyTy b)
      return TBool
    boolBool o a b = do
      unless (a == TBool && b == TBool) $
        errorT (prettyBOp o ++ " requires (boolean,boolean), got "
                ++ prettyTy a ++ " and " ++ prettyTy b)
      return TBool
    equality o a b = do
      unless (a == b && a `elem` [TInt, TBool, TString]) $
        errorT (prettyBOp o ++ " requires matching primitive types, got "
                ++ prettyTy a ++ " and " ++ prettyTy b)
      return TBool

-- Env helpers ----------------------------------------------------------

lookupVar :: Env -> String -> IO Ty
lookupVar [] v = errorT ("unknown variable: " ++ v)
lookupVar (frame:rest) v = case lookup v frame of
  Just t  -> return t
  Nothing -> lookupVar rest v

compatibleInit :: Ty -> Ty -> Bool
compatibleInit t u = t == u

-- | Raise a type error.
errorT :: String -> IO a
errorT msg = error ("type error: " ++ msg)
