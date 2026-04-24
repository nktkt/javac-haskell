-- | AST -> bytecode translation.
--
-- The compiler is two-pass: an emission pass produces a list of
-- abstract instructions (including named labels and label-targeted
-- jumps), and a resolution pass rewrites those into concrete 'Instr'
-- values with absolute PC targets.
module Compile (compile) where

import Ast
import qualified Bytecode as B

-- ---- Method signatures (for typing of calls) -------------------------

type SigTable = [(String, (Ty, [Ty]))]

buildSigs :: [MethodDecl] -> SigTable
buildSigs = map (\m -> (mName m, (mRet m, map pTy (mParams m))))

-- ---- Local scopes ----------------------------------------------------
--
-- A frame is a list of (name, (slot, ty)).  The env is a stack of
-- frames with the innermost scope at the head.

type Frame = [(String, (Int, Ty))]
type Env   = [Frame]

lookupLocal :: Env -> String -> (Int, Ty)
lookupLocal [] v = error ("internal: unknown local " ++ v)
lookupLocal (f:rest) v = case lookup v f of
  Just ix -> ix
  Nothing -> lookupLocal rest v

-- ---- Abstract instructions -------------------------------------------

data AI
  = AI_Instr !B.Instr
  | AI_Label !Int
  | AI_Jmp !Int
  | AI_JmpF !Int
  | AI_JmpT !Int
  deriving (Show)

-- ---- Compile-state ---------------------------------------------------

data CS = CS
  { csCode     :: ![AI]       -- emitted in reverse order
  , csNextSlot :: !Int
  , csMaxSlot  :: !Int
  , csNextLbl  :: !Int
  }

initCS :: Int -> CS
initCS startSlot = CS
  { csCode = []
  , csNextSlot = startSlot
  , csMaxSlot  = startSlot
  , csNextLbl  = 0
  }

emit :: AI -> CS -> CS
emit a s = s { csCode = a : csCode s }

emitI :: B.Instr -> CS -> CS
emitI i = emit (AI_Instr i)

freshLabel :: CS -> (Int, CS)
freshLabel s = (csNextLbl s, s { csNextLbl = csNextLbl s + 1 })

-- Reserve a fresh slot within the current frame.  The updated frame
-- plus the new CS (with possibly bumped maxSlot) are returned.
allocSlot :: Env -> String -> Ty -> CS -> (Env, Int, CS)
allocSlot env name ty s =
  let slot = csNextSlot s
      ns   = slot + 1
      mx   = max ns (csMaxSlot s)
      s'   = s { csNextSlot = ns, csMaxSlot = mx }
      env' = case env of
        (f:rest) -> ((name, (slot, ty)) : f) : rest
        []       -> [[(name, (slot, ty))]]
  in (env', slot, s')

-- Push / pop a scope frame for block-local bindings.  Popping a frame
-- drops the slots associated with it (they become reusable).
pushFrame :: Env -> CS -> (Env, CS)
pushFrame env s = ([] : env, s)

popFrame :: Env -> CS -> (Env, CS)
popFrame env s = case env of
  (f:rest) ->
    -- Return the slot counter to the value it had before this frame
    -- was pushed (i.e. the lowest slot used inside it).  If the frame
    -- is empty, leave csNextSlot alone.
    let newNext = case minSlot f of
          Just m  -> m
          Nothing -> csNextSlot s
    in (rest, s { csNextSlot = newNext })
  [] -> (env, s)
  where
    minSlot []              = Nothing
    minSlot ((_,(k,_)):xs)  = case minSlot xs of
      Nothing -> Just k
      Just k' -> Just (min k k')

-- ---- Expression typing (signatures + env) ----------------------------

typeOfExpr :: SigTable -> Env -> Expr -> Ty
typeOfExpr sigs env e = case e of
  EInt _      -> TInt
  EBool _     -> TBool
  EString _   -> TString
  EVar v      -> snd (lookupLocal env v)
  EBin op l r -> typeOfBin sigs env op l r
  EUn Neg _   -> TInt
  EUn Not _   -> TBool
  ECall n _   -> case lookup n sigs of
    Just (rt,_) -> rt
    Nothing     -> error ("internal: unknown method " ++ n)
  EPrintln _  -> TVoid

typeOfBin :: SigTable -> Env -> BOp -> Expr -> Expr -> Ty
typeOfBin sigs env op l r = case op of
  Add -> let lt = typeOfExpr sigs env l
             rt = typeOfExpr sigs env r
         in if lt == TString || rt == TString then TString else TInt
  Sub -> TInt
  Mul -> TInt
  Div -> TInt
  Mod -> TInt
  OpEq  -> TBool
  OpNeq -> TBool
  OpLt  -> TBool
  OpGt  -> TBool
  OpLe  -> TBool
  OpGe  -> TBool
  OpAnd -> TBool
  OpOr  -> TBool

-- ---- Compiling expressions ------------------------------------------

compExpr :: SigTable -> Env -> Expr -> CS -> CS
compExpr sigs env e s = case e of
  EInt n    -> emitI (B.PUSH_INT n) s
  EBool b   -> emitI (B.PUSH_BOOL b) s
  EString t -> emitI (B.PUSH_STR t) s

  EVar v ->
    let (slot, _) = lookupLocal env v
    in emitI (B.LOAD slot) s

  EBin Add l r ->
    let lt = typeOfExpr sigs env l
        rt = typeOfExpr sigs env r
        s1 = compExpr sigs env l s
        s2 = compExpr sigs env r s1
    in if lt == TString || rt == TString
         then emitI B.CONCAT s2
         else emitI B.ADD_I s2

  EBin Sub l r ->
    emitI B.SUB_I (compExpr sigs env r (compExpr sigs env l s))
  EBin Mul l r ->
    emitI B.MUL_I (compExpr sigs env r (compExpr sigs env l s))
  EBin Div l r ->
    emitI B.DIV_I (compExpr sigs env r (compExpr sigs env l s))
  EBin Mod l r ->
    emitI B.MOD_I (compExpr sigs env r (compExpr sigs env l s))

  EBin OpEq l r ->
    emitI B.EQ_V (compExpr sigs env r (compExpr sigs env l s))
  EBin OpNeq l r ->
    emitI B.NEQ_V (compExpr sigs env r (compExpr sigs env l s))
  EBin OpLt l r ->
    emitI B.LT_I (compExpr sigs env r (compExpr sigs env l s))
  EBin OpGt l r ->
    emitI B.GT_I (compExpr sigs env r (compExpr sigs env l s))
  EBin OpLe l r ->
    emitI B.LE_I (compExpr sigs env r (compExpr sigs env l s))
  EBin OpGe l r ->
    emitI B.GE_I (compExpr sigs env r (compExpr sigs env l s))

  EBin OpAnd l r ->
    -- <a>; JMP_IF_FALSE Lfalse; <b>; JMP Lend; Lfalse: PUSH_BOOL False; Lend:
    let (lFalse, s0) = freshLabel s
        (lEnd,   s1) = freshLabel s0
        s2 = compExpr sigs env l s1
        s3 = emit (AI_JmpF lFalse) s2
        s4 = compExpr sigs env r s3
        s5 = emit (AI_Jmp lEnd) s4
        s6 = emit (AI_Label lFalse) s5
        s7 = emitI (B.PUSH_BOOL False) s6
        s8 = emit (AI_Label lEnd) s7
    in s8

  EBin OpOr l r ->
    -- <a>; JMP_IF_TRUE Ltrue; <b>; JMP Lend; Ltrue: PUSH_BOOL True; Lend:
    let (lTrue, s0) = freshLabel s
        (lEnd,  s1) = freshLabel s0
        s2 = compExpr sigs env l s1
        s3 = emit (AI_JmpT lTrue) s2
        s4 = compExpr sigs env r s3
        s5 = emit (AI_Jmp lEnd) s4
        s6 = emit (AI_Label lTrue) s5
        s7 = emitI (B.PUSH_BOOL True) s6
        s8 = emit (AI_Label lEnd) s7
    in s8

  EUn Neg x ->
    emitI B.NEG_I (compExpr sigs env x s)
  EUn Not x ->
    emitI B.NOT_B (compExpr sigs env x s)

  ECall name args ->
    let s' = foldl (\st a -> compExpr sigs env a st) s args
    in emitI (B.CALL name (length args)) s'

  EPrintln x ->
    let xt = typeOfExpr sigs env x
        s' = compExpr sigs env x s
    in emitI (printlnFor xt) s'

printlnFor :: Ty -> B.Instr
printlnFor t = case t of
  TInt    -> B.PRINTLN_I
  TBool   -> B.PRINTLN_B
  TString -> B.PRINTLN_S
  TVoid   -> error "internal: println(void)"

-- ---- Compiling statements -------------------------------------------

-- Returns (env', s', endsInReturn).
compStmt :: SigTable -> Env -> Stmt -> CS -> (Env, CS, Bool)
compStmt sigs env stmt s = case stmt of
  SVarDecl ty name mInit ->
    let (env1, slot, s0) = allocSlot env name ty s
        s1 = case mInit of
          Nothing -> emitI (defaultPush ty) s0
          Just e  -> compExpr sigs env1 e s0
        s2 = emitI (B.STORE slot) s1
    in (env1, s2, False)

  SAssign name e ->
    let (slot, _) = lookupLocal env name
        s1 = compExpr sigs env e s
        s2 = emitI (B.STORE slot) s1
    in (env, s2, False)

  SIf cond tBr mElse -> case mElse of
    Just eBr ->
      let (lElse, s0) = freshLabel s
          (lEnd,  s1) = freshLabel s0
          s2 = compExpr sigs env cond s1
          s3 = emit (AI_JmpF lElse) s2
          (_, s4, rT) = compStmt sigs env tBr s3
          s5 = emit (AI_Jmp lEnd) s4
          s6 = emit (AI_Label lElse) s5
          (_, s7, rE) = compStmt sigs env eBr s6
          s8 = emit (AI_Label lEnd) s7
      in (env, s8, rT && rE)
    Nothing ->
      let (lEnd, s0) = freshLabel s
          s1 = compExpr sigs env cond s0
          s2 = emit (AI_JmpF lEnd) s1
          (_, s3, _) = compStmt sigs env tBr s2
          s4 = emit (AI_Label lEnd) s3
      in (env, s4, False)

  SWhile cond body ->
    let (lLoop, s0) = freshLabel s
        (lEnd,  s1) = freshLabel s0
        s2 = emit (AI_Label lLoop) s1
        s3 = compExpr sigs env cond s2
        s4 = emit (AI_JmpF lEnd) s3
        (_, s5, _) = compStmt sigs env body s4
        s6 = emit (AI_Jmp lLoop) s5
        s7 = emit (AI_Label lEnd) s6
    in (env, s7, False)

  SReturn Nothing ->
    (env, emitI B.RET_VOID s, True)
  SReturn (Just e) ->
    (env, emitI B.RET (compExpr sigs env e s), True)

  SExpr (ECall name args) ->
    let s0 = foldl (\st a -> compExpr sigs env a st) s args
        s1 = emitI (B.CALL name (length args)) s0
        s2 = case lookup name sigs of
          Just (TVoid, _) -> s1
          Just _          -> emitI B.POP s1
          Nothing         -> error ("internal: unknown method " ++ name)
    in (env, s2, False)

  SExpr (EPrintln x) ->
    -- println returns "void"; no result to POP.
    let s1 = compExpr sigs env (EPrintln x) s
    in (env, s1, False)

  SExpr e ->
    -- Other expression statements: evaluate and discard.  Typecheck
    -- wouldn't normally allow these but be safe about it.
    let s1 = compExpr sigs env e s
        t  = typeOfExpr sigs env e
        s2 = if t == TVoid then s1 else emitI B.POP s1
    in (env, s2, False)

  SBlock ss ->
    let (env1, s0)  = pushFrame env s
        (s1, rAny)  = compStmts sigs env1 ss s0
        (_env2, s2) = popFrame env1 s1
    in (env, s2, rAny)

-- Compile a list of statements inside the given env, returning the
-- final CS and whether any top-level return was emitted.  Does NOT
-- push/pop a scope frame of its own (the caller controls that).
compStmts :: SigTable -> Env -> [Stmt] -> CS -> (CS, Bool)
compStmts _    _   []     s = (s, False)
compStmts sigs env (x:xs) s =
  let (env', s', r1) = compStmt sigs env x s
      (s'', r2)      = compStmts sigs env' xs s'
  in (s'', r1 || r2)

defaultPush :: Ty -> B.Instr
defaultPush t = case t of
  TInt    -> B.PUSH_INT 0
  TBool   -> B.PUSH_BOOL False
  TString -> B.PUSH_STR ""
  TVoid   -> error "internal: void default"

-- ---- Label resolution ------------------------------------------------

-- Given a reverse-order AI list, produce the forward-order concrete
-- [Instr] with absolute targets.
resolve :: [AI] -> [B.Instr]
resolve reversed =
  let ais = reverse reversed
      -- Phase 1: build label -> concrete-PC map by scanning.  Labels
      -- disappear; every other AI consumes one concrete slot.
      (tbl, _) = buildTbl ais 0 []
      -- Phase 2: emit concrete instructions, substituting label ids.
  in finalize ais tbl
  where
    buildTbl []                 pc acc = (acc, pc)
    buildTbl (AI_Label l : rest) pc acc = buildTbl rest pc     ((l, pc) : acc)
    buildTbl (_          : rest) pc acc = buildTbl rest (pc+1) acc

    labelPC tbl l = case lookup l tbl of
      Just pc -> pc
      Nothing -> error ("internal: unresolved label " ++ show l)

    finalize []                  _   = []
    finalize (AI_Label _ : rest) tbl = finalize rest tbl
    finalize (AI_Instr i : rest) tbl = i : finalize rest tbl
    finalize (AI_Jmp l   : rest) tbl = B.JMP (labelPC tbl l) : finalize rest tbl
    finalize (AI_JmpF l  : rest) tbl = B.JMP_IF_FALSE (labelPC tbl l) : finalize rest tbl
    finalize (AI_JmpT l  : rest) tbl = B.JMP_IF_TRUE  (labelPC tbl l) : finalize rest tbl

-- ---- Top-level ------------------------------------------------------

compileMethod :: SigTable -> MethodDecl -> B.MethodInfo
compileMethod sigs m =
  let paramFrame = zipWith (\i p -> (pName p, (i, pTy p))) [0..] (mParams m)
      startSlot  = length (mParams m)
      env0       = [paramFrame]
      s0         = initCS startSlot
      -- Wrap body in a fresh block scope.
      (env1, s1) = pushFrame env0 s0
      (s2, bodyReturns) = compStmts sigs env1 (mBody m) s1
      (_,   s3)  = popFrame env1 s2
      -- For void methods whose body doesn't definitely return, append
      -- a RET_VOID.  For non-void methods, the typechecker guarantees
      -- a returning path, so we never need a synthetic RET here.
      s4 = if mRet m == TVoid && not bodyReturns
             then emitI B.RET_VOID s3
             else s3
      code   = resolve (csCode s4)
  in B.MethodInfo
       { B.miName    = mName m
       , B.miRet     = mRet m
       , B.miParams  = map pTy (mParams m)
       , B.miNLocals = csMaxSlot s4
       , B.miCode    = code
       , B.miIsMain  = mIsMain m
       }

compile :: Ast.Program -> B.Program
compile cls =
  let sigs = buildSigs (cMethods cls)
      ms   = map (compileMethod sigs) (cMethods cls)
  in B.Program { B.prMethods = ms }
