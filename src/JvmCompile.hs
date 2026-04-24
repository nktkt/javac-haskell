-- | AST -> JVM ClassFile (major=52).
--
-- Strategy: per method, emit raw bytes into an IORef while tracking:
--   * current pc,
--   * symbolic state (locals + operand stack) as VerificationType,
--   * max_stack / max_locals,
--   * pending forward-branch fixups,
--   * snapshot of the symbolic state at each label (for StackMapTable).
-- After the body is emitted we patch every branch fixup and materialise
-- a full_frame entry at every branch target.
module JvmCompile (compile) where

import Ast
import JvmClass

import Data.Word (Word8)
import Data.IORef
import Data.Bits ((.&.), shiftR)

-- ---------------------------------------------------------------------------
-- Opcodes
-- ---------------------------------------------------------------------------

opIconstM1, opIconst0, opIconst1, opIconst2, opIconst3, opIconst4, opIconst5 :: Int
opIconstM1 = 0x02
opIconst0  = 0x03
opIconst1  = 0x04
opIconst2  = 0x05
opIconst3  = 0x06
opIconst4  = 0x07
opIconst5  = 0x08

opBipush, opSipush, opLdc, opLdcW :: Int
opBipush = 0x10
opSipush = 0x11
opLdc    = 0x12
opLdcW   = 0x13

opIload, opIload0, opIload1, opIload2, opIload3 :: Int
opIload  = 0x15
opIload0 = 0x1a
opIload1 = 0x1b
opIload2 = 0x1c
opIload3 = 0x1d

opAload, opAload0, opAload1, opAload2, opAload3 :: Int
opAload  = 0x19
opAload0 = 0x2a
opAload1 = 0x2b
opAload2 = 0x2c
opAload3 = 0x2d

opIstore, opIstore0, opIstore1, opIstore2, opIstore3 :: Int
opIstore  = 0x36
opIstore0 = 0x3b
opIstore1 = 0x3c
opIstore2 = 0x3d
opIstore3 = 0x3e

opAstore, opAstore0, opAstore1, opAstore2, opAstore3 :: Int
opAstore  = 0x3a
opAstore0 = 0x4b
opAstore1 = 0x4c
opAstore2 = 0x4d
opAstore3 = 0x4e

opPop, opDup :: Int
opPop = 0x57
opDup = 0x59

opIadd, opIsub, opImul, opIdiv, opIrem, opIneg, opIxor :: Int
opIadd = 0x60
opIsub = 0x64
opImul = 0x68
opIdiv = 0x6c
opIrem = 0x70
opIneg = 0x74
opIxor = 0x82

-- Branch opcodes.  All followed by a 2-byte signed offset relative to the
-- opcode byte position.
opIfeq, opIfne, opIfIcmpeq, opIfIcmpne, opIfIcmplt, opIfIcmpge,
  opIfIcmpgt, opIfIcmple, opGoto :: Int
opIfeq      = 0x99
opIfne      = 0x9a
opIfIcmpeq  = 0x9f
opIfIcmpne  = 0xa0
opIfIcmplt  = 0xa1
opIfIcmpge  = 0xa2
opIfIcmpgt  = 0xa3
opIfIcmple  = 0xa4
opGoto      = 0xa7

opIreturn, opAreturn, opReturn :: Int
opIreturn = 0xac
opAreturn = 0xb0
opReturn  = 0xb1

opGetstatic, opInvokevirtual, opInvokespecial, opInvokestatic, opNew :: Int
opGetstatic     = 0xb2
opInvokevirtual = 0xb6
opInvokespecial = 0xb7
opInvokestatic  = 0xb8
opNew           = 0xbb

-- ---------------------------------------------------------------------------
-- Emission state
-- ---------------------------------------------------------------------------

data Slot = Slot !Int !Ty deriving (Eq, Show)

-- | A pending frame to emit in StackMapTable, keyed by label name.  Final
-- offset is looked up after label resolution.
data FrameStub = FrameStub
  { fsLabel  :: !String
  , fsStack  :: ![VerificationType]   -- bottom first (JVM order)
  , fsLocals :: ![VerificationType]   -- slot 0 first
  } deriving Show

-- | Per-method mutable emitter state.
data MSt = MSt
  { msCode       :: !(IORef [Word8])               -- reversed
  , msPc         :: !(IORef Int)
  , msStack      :: !(IORef [VerificationType])    -- head = top of stack
  , msMaxStack   :: !(IORef Int)
  , msLocals     :: !(IORef [(String, Slot)])      -- name -> slot+type
  , msLocalsVT   :: !(IORef [VerificationType])    -- slot-indexed
  , msMaxLocals  :: !(IORef Int)
  , msFixups     :: !(IORef [(Int, Int, String)])  -- (opPc, slotPc, label)
  , msLabels     :: !(IORef [(String, Int)])       -- label -> pc
  , msStubs      :: !(IORef [FrameStub])           -- frames to emit
  , msDead       :: !(IORef Bool)                  -- True after unconditional jump until next label
  , msSigs       :: ![(String, (Ty, [Ty]))]        -- method sig table
  , msClassName  :: !String
  , msCp         :: !CpBuilder
  , msLabelCtr   :: !(IORef Int)
  }

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

compile :: Program -> IO ClassFile
compile cls = do
  cp <- emptyCp
  let sigs = map (\m -> (mName m, (mRet m, map pTy (mParams m))))
                 (cMethods cls)
  methods <- mapM (compileMethod cp (cName cls) sigs) (cMethods cls)
  return ClassFile
    { cfAccess     = accPublic + accSuper
    , cfThisClass  = cName cls
    , cfSuperClass = "java/lang/Object"
    , cfMethods    = methods
    , cfCp         = cp
    }

compileMethod :: CpBuilder
              -> String
              -> [(String, (Ty, [Ty]))]
              -> MethodDecl
              -> IO MethodEntry
compileMethod cp clsName sigs m = do
  codeRef     <- newIORef []
  pcRef       <- newIORef 0
  stackRef    <- newIORef []
  maxStackRef <- newIORef 0
  localsRef   <- newIORef []
  localsVtRef <- newIORef []
  maxLocRef   <- newIORef 0
  fixRef      <- newIORef []
  labRef      <- newIORef []
  stubRef     <- newIORef []
  lcRef       <- newIORef 0
  deadRef     <- newIORef False
  let st = MSt codeRef pcRef stackRef maxStackRef localsRef localsVtRef
               maxLocRef fixRef labRef stubRef deadRef sigs clsName cp lcRef

  installParams st m
  mapM_ (emitStmt st) (mBody m)

  -- Implicit trailing return if control flow can fall off (void only).
  lastStmt <- return (lastMay (mBody m))
  let alwaysReturns = endsWithReturn (mBody m)
  if not alwaysReturns
    then case mRet m of
           TVoid -> emitOp1 st opReturn
           _     -> return ()   -- typechecker guarantees we don't reach here
    else return ()
  _ <- return lastStmt

  patchFixups st

  revBytes <- readIORef codeRef
  let codeBytes = reverse revBytes
  maxStack  <- readIORef maxStackRef
  maxLoc    <- readIORef maxLocRef

  -- Resolve frame stubs into StackMapFrames (ordered by offset, deduped).
  stubs  <- readIORef stubRef
  labels <- readIORef labRef
  let frames = resolveFrames labels stubs

  let desc
        | mIsMain m = "([Ljava/lang/String;)V"
        | otherwise = buildDesc (map pTy (mParams m)) (mRet m)
  return MethodEntry
    { meAccess     = accPublic + accStatic
    , meName       = mName m
    , meDescriptor = desc
    , meMaxStack   = maxStack
    , meMaxLocals  = maxLoc
    , meCode       = codeBytes
    , meFrames     = frames
    }

buildDesc :: [Ty] -> Ty -> String
buildDesc ps r = "(" ++ concatMap tyDesc ps ++ ")" ++ tyDesc r

tyDesc :: Ty -> String
tyDesc TInt    = "I"
tyDesc TBool   = "Z"
tyDesc TString = "Ljava/lang/String;"
tyDesc TVoid   = "V"

-- | Conservative check: does every path through this stmt list end in a
-- return?  Only need to be right for simple cases; otherwise we append an
-- extra 'return' for void methods (harmless dead byte for non-void).
endsWithReturn :: [Stmt] -> Bool
endsWithReturn xs = case lastMay xs of
  Just (SReturn _) -> True
  Just (SBlock ss) -> endsWithReturn ss
  Just (SIf _ a (Just b)) ->
    endsWithReturn [a] && endsWithReturn [b]
  _ -> False

lastMay :: [a] -> Maybe a
lastMay [] = Nothing
lastMay [x] = Just x
lastMay (_:xs) = lastMay xs

-- ---------------------------------------------------------------------------
-- Frame stub resolution
-- ---------------------------------------------------------------------------

-- Each label must have been placed; stubs refer to labels.  Dedup stubs by
-- label (keep the first), then resolve offsets, then dedup by offset (two
-- distinct labels can resolve to the same pc when an empty block falls
-- through to a join), sort by offset.
resolveFrames :: [(String, Int)] -> [FrameStub] -> [StackMapFrame]
resolveFrames labels stubs =
  let uniq = dedupLabels (reverse stubs)
      resolved = [ StackMapFrame (lookup2 lbl labels) locs stk
                 | FrameStub lbl stk locs <- uniq ]
      sorted = sortByOffset resolved
  in  dedupOffset sorted
  where
    dedupLabels = goD []
      where
        goD _   [] = []
        goD seen (s:ss)
          | fsLabel s `elem` seen = goD seen ss
          | otherwise             = s : goD (fsLabel s : seen) ss
    lookup2 lbl ls = case lookup lbl ls of
      Just v  -> v
      Nothing -> error ("JvmCompile: unresolved label " ++ lbl)
    dedupOffset []  = []
    dedupOffset [x] = [x]
    dedupOffset (x:y:rest)
      | smfOffset x == smfOffset y = dedupOffset (x : rest)
      | otherwise                  = x : dedupOffset (y : rest)

sortByOffset :: [StackMapFrame] -> [StackMapFrame]
sortByOffset = sortByKey smfOffset
  where
    sortByKey :: Ord b => (a -> b) -> [a] -> [a]
    sortByKey _ []     = []
    sortByKey f (x:xs) =
      let lt = [y | y <- xs, f y <  f x]
          ge = [y | y <- xs, f y >= f x]
      in sortByKey f lt ++ [x] ++ sortByKey f ge

-- ---------------------------------------------------------------------------
-- Param & local install
-- ---------------------------------------------------------------------------

installParams :: MSt -> MethodDecl -> IO ()
installParams st m
  | mIsMain m = do
      writeIORef (msLocals st) []                  -- args is unnamed in our subset
      writeIORef (msLocalsVT st) [VTObject "[Ljava/lang/String;"]
      writeIORef (msMaxLocals st) 1
  | otherwise = do
      let go (slot, p) = do
            ls  <- readIORef (msLocals st)
            vts <- readIORef (msLocalsVT st)
            writeIORef (msLocals st) ((pName p, Slot slot (pTy p)) : ls)
            writeIORef (msLocalsVT st) (vts ++ [tyToVT (pTy p)])
            writeIORef (msMaxLocals st) (slot + 1)
      mapM_ go (zip [0..] (mParams m))

tyToVT :: Ty -> VerificationType
tyToVT TInt    = VTInteger
tyToVT TBool   = VTInteger
tyToVT TString = VTObject "java/lang/String"
tyToVT TVoid   = VTTop

allocLocal :: MSt -> String -> Ty -> IO Int
allocLocal st name ty = do
  ls  <- readIORef (msLocals st)
  vts <- readIORef (msLocalsVT st)
  let slot = length vts
  writeIORef (msLocals st) ((name, Slot slot ty) : ls)
  writeIORef (msLocalsVT st) (vts ++ [tyToVT ty])
  ml <- readIORef (msMaxLocals st)
  writeIORef (msMaxLocals st) (max ml (slot + 1))
  return slot

lookupLocal :: MSt -> String -> IO Slot
lookupLocal st name = do
  ls <- readIORef (msLocals st)
  case lookup name ls of
    Just s  -> return s
    Nothing -> error ("JvmCompile: unknown variable " ++ name)

-- ---------------------------------------------------------------------------
-- Byte emission primitives
-- ---------------------------------------------------------------------------

emitByte :: MSt -> Int -> IO ()
emitByte st b = do
  bs <- readIORef (msCode st)
  writeIORef (msCode st) (fromIntegral (b .&. 0xff) : bs)
  modifyIORef' (msPc st) (+1)

emitU2 :: MSt -> Int -> IO ()
emitU2 st n = do
  emitByte st ((n `shiftR` 8) .&. 0xff)
  emitByte st (n .&. 0xff)

currentPc :: MSt -> IO Int
currentPc st = readIORef (msPc st)

push :: MSt -> VerificationType -> IO ()
push st vt = do
  s <- readIORef (msStack st)
  let s' = vt : s
  writeIORef (msStack st) s'
  ms <- readIORef (msMaxStack st)
  writeIORef (msMaxStack st) (max ms (length s'))

pop1 :: MSt -> IO ()
pop1 st = modifyIORef' (msStack st) (drop 1)

popN :: MSt -> Int -> IO ()
popN st n = modifyIORef' (msStack st) (drop n)

emitOp1 :: MSt -> Int -> IO ()
emitOp1 = emitByte

-- ---------------------------------------------------------------------------
-- Labels and branches
-- ---------------------------------------------------------------------------

newLabel :: MSt -> IO String
newLabel st = do
  n <- readIORef (msLabelCtr st)
  writeIORef (msLabelCtr st) (n + 1)
  return ("L" ++ show n)

-- | Snapshot current (locals, stack) under @lbl@ if we haven't already.
recordStub :: MSt -> String -> IO ()
recordStub st lbl = do
  stubs <- readIORef (msStubs st)
  if any ((== lbl) . fsLabel) stubs
    then return ()
    else do
      stk   <- readIORef (msStack st)
      locs  <- readIORef (msLocalsVT st)
      let stub = FrameStub lbl (reverse stk) locs
      writeIORef (msStubs st) (stub : stubs)

-- | Place a label at the current pc.
placeLabel :: MSt -> String -> IO ()
placeLabel st lbl = do
  pc <- currentPc st
  modifyIORef' (msLabels st) ((lbl, pc) :)
  dead <- readIORef (msDead st)
  if dead
    then do
      -- Restore symbolic state from the recorded stub for this label.
      stubs <- readIORef (msStubs st)
      case lookup lbl [(fsLabel s, s) | s <- stubs] of
        Just s  -> do
          -- stub's stack is bottom-first, symbolic stack is head=top
          writeIORef (msStack st) (reverse (fsStack s))
          writeIORef (msLocalsVT st) (fsLocals s)
          writeIORef (msDead st) False
        Nothing -> error ("JvmCompile: placeLabel dead with no stub for " ++ lbl)
    else recordStub st lbl

-- | Emit @op@ followed by two placeholder bytes; record a fixup.  The caller
-- is responsible for any stack effect before calling (so that the snapshot
-- captures the post-branch state).  If the branch is unconditional (goto),
-- mark subsequent code as dead until the next label.
emitBranch :: MSt -> Int -> String -> IO ()
emitBranch st op lbl = do
  opPc <- currentPc st
  emitByte st op
  slotPc <- currentPc st
  emitByte st 0
  emitByte st 0
  modifyIORef' (msFixups st) ((opPc, slotPc, lbl) :)
  recordStub st lbl
  if op == opGoto
    then writeIORef (msDead st) True
    else return ()

patchFixups :: MSt -> IO ()
patchFixups st = do
  fixes  <- readIORef (msFixups st)
  labels <- readIORef (msLabels st)
  bs     <- readIORef (msCode st)
  let len = length bs
      bytes = reverse bs        -- forward-indexed mutable array, logically
  -- Build a patched forward-indexed list.
  let patched = foldr (applyFix labels len) bytes fixes
  writeIORef (msCode st) (reverse patched)

applyFix :: [(String, Int)] -> Int -> (Int, Int, String) -> [Word8] -> [Word8]
applyFix labels _len (opPc, slotPc, lbl) arr =
  case lookup lbl labels of
    Nothing -> error ("JvmCompile: undefined label " ++ lbl)
    Just tgt ->
      let off = tgt - opPc
          hi  = fromIntegral (((off .&. 0xffff) `shiftR` 8) .&. 0xff)
          lo  = fromIntegral (off .&. 0xff)
      in  replaceAt slotPc hi (replaceAt (slotPc + 1) lo arr)

replaceAt :: Int -> Word8 -> [Word8] -> [Word8]
replaceAt _ _ [] = []
replaceAt 0 v (_:xs) = v : xs
replaceAt n v (x:xs) = x : replaceAt (n-1) v xs

-- ---------------------------------------------------------------------------
-- Statement emission
-- ---------------------------------------------------------------------------

emitStmt :: MSt -> Stmt -> IO ()
emitStmt st s = case s of
  SVarDecl ty name mInit -> do
    slot <- allocLocal st name ty
    case mInit of
      Nothing -> return ()
      Just e  -> do
        _ <- emitExpr st e
        emitStoreSlot st slot ty

  SAssign name e -> do
    Slot slot ty <- lookupLocal st name
    _ <- emitExpr st e
    emitStoreSlot st slot ty

  SIf cond s1 mElse -> emitIf st cond s1 mElse
  SWhile cond body  -> emitWhile st cond body

  SReturn Nothing -> do
    emitOp1 st opReturn
    writeIORef (msDead st) True
  SReturn (Just e) -> do
    ty <- emitExpr st e
    case ty of
      TString -> emitOp1 st opAreturn
      _       -> emitOp1 st opIreturn
    popN st 1
    writeIORef (msDead st) True

  SExpr e -> do
    ty <- emitExpr st e
    -- Discard non-void result.
    case ty of
      TVoid -> return ()
      _     -> do
        emitOp1 st opPop
        popN st 1

  SBlock ss -> mapM_ (emitStmt st) ss

emitStoreSlot :: MSt -> Int -> Ty -> IO ()
emitStoreSlot st slot ty = do
  let isRef = ty == TString
  let op0 | isRef = case slot of
                      0 -> opAstore0; 1 -> opAstore1
                      2 -> opAstore2; 3 -> opAstore3
                      _ -> -1
          | otherwise = case slot of
                      0 -> opIstore0; 1 -> opIstore1
                      2 -> opIstore2; 3 -> opIstore3
                      _ -> -1
  if op0 >= 0
    then emitByte st op0
    else do
      emitByte st (if isRef then opAstore else opIstore)
      emitByte st slot
  pop1 st

emitLoadSlot :: MSt -> Int -> Ty -> IO ()
emitLoadSlot st slot ty = do
  let isRef = ty == TString
  let op0 | isRef = case slot of
                      0 -> opAload0; 1 -> opAload1
                      2 -> opAload2; 3 -> opAload3
                      _ -> -1
          | otherwise = case slot of
                      0 -> opIload0; 1 -> opIload1
                      2 -> opIload2; 3 -> opIload3
                      _ -> -1
  if op0 >= 0
    then emitByte st op0
    else do
      emitByte st (if isRef then opAload else opIload)
      emitByte st slot
  push st (tyToVT ty)

-- ---------------------------------------------------------------------------
-- If / While
-- ---------------------------------------------------------------------------

-- @cond@ always produces a TBool 0/1 on the stack; we consume it with an
-- ifeq/ifne as appropriate.

emitIf :: MSt -> Expr -> Stmt -> Maybe Stmt -> IO ()
emitIf st cond s1 mElse = case mElse of
  Nothing -> do
    lend <- newLabel st
    _ <- emitExpr st cond           -- leaves bool on stack
    pop1 st                         -- ifeq consumes it
    emitBranch st opIfeq lend
    emitStmt st s1
    placeLabel st lend

  Just s2 -> do
    lelse <- newLabel st
    lend  <- newLabel st
    _ <- emitExpr st cond
    pop1 st
    emitBranch st opIfeq lelse
    emitStmt st s1
    emitBranch st opGoto lend
    placeLabel st lelse
    emitStmt st s2
    placeLabel st lend

emitWhile :: MSt -> Expr -> Stmt -> IO ()
emitWhile st cond body = do
  lloop <- newLabel st
  lend  <- newLabel st
  placeLabel st lloop
  _ <- emitExpr st cond
  pop1 st
  emitBranch st opIfeq lend
  emitStmt st body
  emitBranch st opGoto lloop
  placeLabel st lend

-- ---------------------------------------------------------------------------
-- Expression emission
-- ---------------------------------------------------------------------------
--
-- 'emitExpr' leaves the expression's value on the operand stack and returns
-- its static Ty.  We also update the symbolic stack accordingly.

emitExpr :: MSt -> Expr -> IO Ty
emitExpr st e = case e of
  EInt n    -> emitIntConst st n >> return TInt
  EBool b   -> emitIntConst st (if b then 1 else 0) >> return TBool
  EString s -> emitStringConst st s >> return TString

  EVar v -> do
    Slot slot ty <- lookupLocal st v
    emitLoadSlot st slot ty
    return ty

  EBin op a b -> emitBin st op a b

  EUn Neg x -> do
    _ <- emitExpr st x
    emitOp1 st opIneg
    return TInt

  EUn Not x -> do
    _ <- emitExpr st x
    emitIntConst st 1
    emitOp1 st opIxor
    popN st 1
    return TBool

  ECall name args -> emitCall st name args

  EPrintln x -> do
    getStatic st "java/lang/System" "out" "Ljava/io/PrintStream;"
    ty <- emitExpr st x
    let argDesc = case ty of
          TInt    -> "(I)V"
          TBool   -> "(Z)V"
          TString -> "(Ljava/lang/String;)V"
          TVoid   -> error "println of void"
    invokevirtual st "java/io/PrintStream" "println" argDesc
    -- invokevirtual on (PrintStream)(arg) returns void; pops 2 pushes 0.
    popN st 2
    return TVoid

-- ---------------------------------------------------------------------------
-- Constant helpers
-- ---------------------------------------------------------------------------

emitIntConst :: MSt -> Int -> IO ()
emitIntConst st n = do
  case n of
    -1 -> emitOp1 st opIconstM1
    0  -> emitOp1 st opIconst0
    1  -> emitOp1 st opIconst1
    2  -> emitOp1 st opIconst2
    3  -> emitOp1 st opIconst3
    4  -> emitOp1 st opIconst4
    5  -> emitOp1 st opIconst5
    _  | n >= -128 && n <= 127 -> do
         emitByte st opBipush
         emitByte st (n .&. 0xff)
       | n >= -32768 && n <= 32767 -> do
         emitByte st opSipush
         emitU2 st (n .&. 0xffff)
       | otherwise -> do
         idx <- cpInteger (msCp st) n
         if idx <= 255
           then do emitByte st opLdc; emitByte st idx
           else do emitByte st opLdcW; emitU2 st idx
  push st VTInteger

emitStringConst :: MSt -> String -> IO ()
emitStringConst st s = do
  idx <- cpString (msCp st) s
  if idx <= 255
    then do emitByte st opLdc;  emitByte st idx
    else do emitByte st opLdcW; emitU2 st idx
  push st (VTObject "java/lang/String")

-- ---------------------------------------------------------------------------
-- Static field / method helpers
-- ---------------------------------------------------------------------------

getStatic :: MSt -> String -> String -> String -> IO ()
getStatic st cls name desc = do
  idx <- cpFieldref (msCp st) cls name desc
  emitByte st opGetstatic
  emitU2 st idx
  push st (fieldVT desc)

fieldVT :: String -> VerificationType
fieldVT ('L':rest) = VTObject (takeWhile (/= ';') rest)
fieldVT "I" = VTInteger
fieldVT "Z" = VTInteger
fieldVT ('[':_) = VTObject "java/lang/Object"
fieldVT _ = VTTop

invokevirtual :: MSt -> String -> String -> String -> IO ()
invokevirtual st cls name desc = do
  idx <- cpMethodref (msCp st) cls name desc
  emitByte st opInvokevirtual
  emitU2 st idx
  -- Stack effect handled by caller.

invokespecial :: MSt -> String -> String -> String -> IO ()
invokespecial st cls name desc = do
  idx <- cpMethodref (msCp st) cls name desc
  emitByte st opInvokespecial
  emitU2 st idx

invokestatic :: MSt -> String -> String -> String -> IO ()
invokestatic st cls name desc = do
  idx <- cpMethodref (msCp st) cls name desc
  emitByte st opInvokestatic
  emitU2 st idx

-- ---------------------------------------------------------------------------
-- Binary ops
-- ---------------------------------------------------------------------------

emitBin :: MSt -> BOp -> Expr -> Expr -> IO Ty
emitBin st op a b = case op of
  Add -> emitAdd st a b
  Sub -> emitArith st opIsub a b
  Mul -> emitArith st opImul a b
  Div -> emitArith st opIdiv a b
  Mod -> emitArith st opIrem a b
  OpEq  -> emitCmp st Eq_ a b
  OpNeq -> emitCmp st Ne_ a b
  OpLt  -> emitICmp st opIfIcmplt a b
  OpGt  -> emitICmp st opIfIcmpgt a b
  OpLe  -> emitICmp st opIfIcmple a b
  OpGe  -> emitICmp st opIfIcmpge a b
  OpAnd -> emitAnd st a b
  OpOr  -> emitOr  st a b

emitArith :: MSt -> Int -> Expr -> Expr -> IO Ty
emitArith st op a b = do
  _ <- emitExpr st a
  _ <- emitExpr st b
  emitOp1 st op
  popN st 2
  push st VTInteger
  return TInt

emitAdd :: MSt -> Expr -> Expr -> IO Ty
emitAdd st a b = do
  -- Peek types via Typecheck-style inference: we trust the typechecker.
  tA <- peekType st a
  tB <- peekType st b
  if tA == TString || tB == TString
    then emitStringConcat st a b tA tB
    else emitArith st opIadd a b

-- Very small local type inference — we re-walk the expression to decide
-- "is this a String?" without a full type env at codegen time.  The real
-- types live in our local variable table; for constants/vars we can read
-- them directly.  For sub-expressions we recurse.
peekType :: MSt -> Expr -> IO Ty
peekType st e = case e of
  EInt _    -> return TInt
  EBool _   -> return TBool
  EString _ -> return TString
  EVar v    -> do
    Slot _ ty <- lookupLocal st v
    return ty
  EBin Add a b -> do
    tA <- peekType st a
    tB <- peekType st b
    if tA == TString || tB == TString then return TString else return TInt
  EBin op _ _ | op `elem` [Sub, Mul, Div, Mod] -> return TInt
              | op `elem` [OpEq, OpNeq, OpLt, OpGt, OpLe, OpGe, OpAnd, OpOr]
                -> return TBool
  EBin _ _ _ -> return TInt
  EUn Neg _  -> return TInt
  EUn Not _  -> return TBool
  ECall name _ -> case lookup name (msSigs st) of
    Just (rt, _) -> return rt
    Nothing      -> return TInt
  EPrintln _   -> return TVoid

emitStringConcat :: MSt -> Expr -> Expr -> Ty -> Ty -> IO Ty
emitStringConcat st a b tA tB = do
  -- new StringBuilder
  clsIdx <- cpClass (msCp st) "java/lang/StringBuilder"
  emitByte st opNew
  emitU2 st clsIdx
  push st (VTObject "java/lang/StringBuilder")
  -- dup
  emitByte st opDup
  push st (VTObject "java/lang/StringBuilder")
  -- <init>()V
  invokespecial st "java/lang/StringBuilder" "<init>" "()V"
  popN st 1
  -- a
  _ <- emitExpr st a
  invokevirtual st "java/lang/StringBuilder" "append" (appendDesc tA)
  popN st 2; push st (VTObject "java/lang/StringBuilder")
  -- b
  _ <- emitExpr st b
  invokevirtual st "java/lang/StringBuilder" "append" (appendDesc tB)
  popN st 2; push st (VTObject "java/lang/StringBuilder")
  -- toString
  invokevirtual st "java/lang/StringBuilder" "toString" "()Ljava/lang/String;"
  popN st 1; push st (VTObject "java/lang/String")
  return TString

appendDesc :: Ty -> String
appendDesc TInt    = "(I)Ljava/lang/StringBuilder;"
appendDesc TBool   = "(Z)Ljava/lang/StringBuilder;"
appendDesc TString = "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
appendDesc TVoid   = error "cannot concat void"

-- ---------------------------------------------------------------------------
-- Comparisons
-- ---------------------------------------------------------------------------

data EqKind = Eq_ | Ne_

-- Equality for ints/bools uses if_icmpeq/if_icmpne; for Strings uses
-- String.equals(Object)Z.
emitCmp :: MSt -> EqKind -> Expr -> Expr -> IO Ty
emitCmp st ek a b = do
  tA <- peekType st a
  if tA == TString
    then do
      _ <- emitExpr st a
      _ <- emitExpr st b
      invokevirtual st "java/lang/String" "equals" "(Ljava/lang/Object;)Z"
      popN st 2; push st VTInteger
      case ek of
        Eq_ -> return TBool
        Ne_ -> do
          emitIntConst st 1
          emitOp1 st opIxor
          popN st 1
          return TBool
    else case ek of
      Eq_ -> emitICmp st opIfIcmpeq a b
      Ne_ -> emitICmp st opIfIcmpne a b

-- Materialise a boolean from an int-comparison branch.
emitICmp :: MSt -> Int -> Expr -> Expr -> IO Ty
emitICmp st op a b = do
  ltrue <- newLabel st
  lend  <- newLabel st
  _ <- emitExpr st a
  _ <- emitExpr st b
  popN st 2                      -- branch pops two ints
  emitBranch st op ltrue
  emitIntConst st 0              -- fall-through: push 0; state [int]
  emitBranch st opGoto lend      -- snapshot lend with [int]; dead=True
  placeLabel st ltrue            -- restore from stub (state [])
  emitIntConst st 1              -- state [int]
  placeLabel st lend             -- already stubbed with [int]
  return TBool

-- ---------------------------------------------------------------------------
-- Short-circuit && / ||
-- ---------------------------------------------------------------------------

emitAnd :: MSt -> Expr -> Expr -> IO Ty
emitAnd st a b = do
  lfalse <- newLabel st
  lend   <- newLabel st
  _ <- emitExpr st a
  popN st 1
  emitBranch st opIfeq lfalse    -- lfalse stub: []
  _ <- emitExpr st b             -- state [int]
  emitBranch st opGoto lend      -- lend stub: [int]; dead
  placeLabel st lfalse           -- restore []
  emitIntConst st 0              -- state [int]
  placeLabel st lend
  return TBool

emitOr :: MSt -> Expr -> Expr -> IO Ty
emitOr st a b = do
  ltrue <- newLabel st
  lend  <- newLabel st
  _ <- emitExpr st a
  popN st 1
  emitBranch st opIfne ltrue
  _ <- emitExpr st b
  emitBranch st opGoto lend
  placeLabel st ltrue
  emitIntConst st 1
  placeLabel st lend
  return TBool

-- ---------------------------------------------------------------------------
-- Calls
-- ---------------------------------------------------------------------------

emitCall :: MSt -> String -> [Expr] -> IO Ty
emitCall st name args = do
  case lookup name (msSigs st) of
    Nothing -> error ("JvmCompile: unknown method " ++ name)
    Just (retTy, paramTys) -> do
      mapM_ (\(ety, e) -> do _ <- emitExpr st e; _ <- return ety; return ()) (zip paramTys args)
      let desc = buildDesc paramTys retTy
      invokestatic st (msClassName st) name desc
      popN st (length paramTys)
      case retTy of
        TVoid   -> return ()
        TString -> push st (VTObject "java/lang/String")
        _       -> push st VTInteger
      return retTy
