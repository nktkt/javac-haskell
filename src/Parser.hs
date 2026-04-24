-- | Hand-written recursive-descent parser for the Java subset.
--
-- Consumes a stream of @[Located]@ tokens produced by the lexer and
-- produces an AST (@Program@). On any syntax error, calls 'error' with a
-- @"line:col: <message>"@ prefix for reporting.
module Parser (parse) where

import Token
import Ast

-- ---------------------------------------------------------------------------
-- Parser monad: hand-rolled state over [Located] with no MTL dependency.
-- ---------------------------------------------------------------------------

newtype P a = P { runP :: [Located] -> (a, [Located]) }

instance Functor P where
  fmap f (P g) = P (\s -> let (a, s') = g s in (f a, s'))

instance Applicative P where
  pure x = P (\s -> (x, s))
  P f <*> P g = P (\s -> let (h, s1) = f s
                             (a, s2) = g s1
                         in (h a, s2))

instance Monad P where
  return = pure
  P g >>= k = P (\s -> let (a, s') = g s in runP (k a) s')

-- ---------------------------------------------------------------------------
-- Low-level helpers
-- ---------------------------------------------------------------------------

peek :: P Located
peek = P $ \s -> case s of
  []     -> errorAtEOF "unexpected empty token stream"
  (x:_)  -> (x, s)

peekTok :: P Token
peekTok = fmap locTok peek

peekAt :: Int -> P (Maybe Located)
peekAt n = P $ \s -> (safeIdx n s, s)
  where
    safeIdx _ []     = Nothing
    safeIdx 0 (x:_)  = Just x
    safeIdx k (_:xs) = safeIdx (k - 1) xs

peekTokAt :: Int -> P (Maybe Token)
peekTokAt n = fmap (fmap locTok) (peekAt n)

advance :: P Located
advance = P $ \s -> case s of
  []     -> errorAtEOF "unexpected end of input"
  (x:xs) -> (x, xs)

-- | Consume a specific token or die.
expect :: Token -> P Located
expect t = do
  l <- peek
  if locTok l == t
    then advance
    else errorAt (locLine l) (locCol l)
           ("expected " ++ prettyTok t ++ " but got " ++ prettyTok (locTok l))

-- | Consume a token if it matches; return whether we did.
accept :: Token -> P Bool
accept t = do
  l <- peek
  if locTok l == t
    then advance >> return True
    else return False

-- | Error helpers.
errorAt :: Int -> Int -> String -> a
errorAt line col msg = error (show line ++ ":" ++ show col ++ ": " ++ msg)

errorAtEOF :: String -> a
errorAtEOF msg = error ("0:0: " ++ msg)

errorHere :: String -> P a
errorHere msg = do
  l <- peek
  return (errorAt (locLine l) (locCol l) msg)

-- ---------------------------------------------------------------------------
-- Public entry point
-- ---------------------------------------------------------------------------

parse :: [Located] -> Program
parse toks = fst (runP parseProgram toks)

parseProgram :: P Program
parseProgram = do
  cls <- parseClass
  -- Require EOF at the end.
  l <- peek
  case locTok l of
    TkEOF -> return cls
    other -> errorAt (locLine l) (locCol l)
               ("expected end of file but got " ++ prettyTok other)

-- ---------------------------------------------------------------------------
-- Top-level: class declaration
-- ---------------------------------------------------------------------------

parseClass :: P ClassDecl
parseClass = do
  _ <- expect KwClass
  name <- parseIdent
  _ <- expect LBrace
  methods <- parseMethodsUntilRBrace
  _ <- expect RBrace
  return (ClassDecl { cName = name, cMethods = methods })

parseMethodsUntilRBrace :: P [MethodDecl]
parseMethodsUntilRBrace = do
  t <- peekTok
  case t of
    RBrace -> return []
    TkEOF  -> errorHere "unexpected end of input inside class body" >>= \a -> return a
    _      -> do
      m <- parseMethod
      rest <- parseMethodsUntilRBrace
      return (m : rest)

-- ---------------------------------------------------------------------------
-- Method declarations
-- ---------------------------------------------------------------------------

parseMethod :: P MethodDecl
parseMethod = do
  -- optional "public"
  sawPublic <- accept KwPublic
  _ <- expect KwStatic
  -- Peek to detect main: "void main(String[] <ident>)"
  t1 <- peekTok
  t2 <- peekTokAt 1
  t3 <- peekTokAt 2
  t4 <- peekTokAt 3
  t5 <- peekTokAt 4
  case (t1, t2, t3, t4, t5) of
    (KwVoid, Just (TkIdent "main"), Just LParen, Just KwString, Just LBrack) ->
      parseMainTail sawPublic
    _ -> parseRegularMethodTail

parseMainTail :: Bool -> P MethodDecl
parseMainTail _sawPublic = do
  _ <- expect KwVoid
  _ <- expect (TkIdent "main")
  _ <- expect LParen
  _ <- expect KwString
  _ <- expect LBrack
  _ <- expect RBrack
  argName <- parseIdent
  _ <- expect RParen
  body <- parseBlockStmts
  return MethodDecl
    { mName   = "main"
    , mRet    = TVoid
    , mParams = [Param TString argName]
    , mBody   = body
    , mIsMain = True
    }

parseRegularMethodTail :: P MethodDecl
parseRegularMethodTail = do
  retTy <- parseReturnType
  name <- parseIdent
  _ <- expect LParen
  params <- parseParamsOpt
  _ <- expect RParen
  body <- parseBlockStmts
  return MethodDecl
    { mName   = name
    , mRet    = retTy
    , mParams = params
    , mBody   = body
    , mIsMain = False
    }

parseReturnType :: P Ty
parseReturnType = do
  l <- peek
  case locTok l of
    KwVoid    -> advance >> return TVoid
    KwInt     -> advance >> return TInt
    KwBoolean -> advance >> return TBool
    KwString  -> advance >> return TString
    other     -> errorAt (locLine l) (locCol l)
                   ("expected return type but got " ++ prettyTok other)

parseTy :: P Ty
parseTy = do
  l <- peek
  case locTok l of
    KwInt     -> advance >> return TInt
    KwBoolean -> advance >> return TBool
    KwString  -> advance >> return TString
    other     -> errorAt (locLine l) (locCol l)
                   ("expected type but got " ++ prettyTok other)

parseParamsOpt :: P [Param]
parseParamsOpt = do
  t <- peekTok
  case t of
    RParen -> return []
    _      -> parseParams

parseParams :: P [Param]
parseParams = do
  p <- parseParam
  rest <- parseParamsTail
  return (p : rest)

parseParamsTail :: P [Param]
parseParamsTail = do
  t <- peekTok
  case t of
    Comma -> do
      _ <- advance
      p <- parseParam
      rest <- parseParamsTail
      return (p : rest)
    _ -> return []

parseParam :: P Param
parseParam = do
  ty <- parseTy
  name <- parseIdent
  return (Param ty name)

parseIdent :: P String
parseIdent = do
  l <- peek
  case locTok l of
    TkIdent s -> advance >> return s
    other     -> errorAt (locLine l) (locCol l)
                   ("expected identifier but got " ++ prettyTok other)

-- ---------------------------------------------------------------------------
-- Blocks & statements
-- ---------------------------------------------------------------------------

parseBlockStmts :: P [Stmt]
parseBlockStmts = do
  _ <- expect LBrace
  ss <- parseStmtsUntilRBrace
  _ <- expect RBrace
  return ss

-- | Parse a block as a single SBlock statement.
parseBlockStmt :: P Stmt
parseBlockStmt = do
  ss <- parseBlockStmts
  return (SBlock ss)

parseStmtsUntilRBrace :: P [Stmt]
parseStmtsUntilRBrace = do
  t <- peekTok
  case t of
    RBrace -> return []
    TkEOF  -> errorHere "unexpected end of input inside block" >>= \a -> return a
    _      -> do
      s <- parseStmt
      rest <- parseStmtsUntilRBrace
      return (s : rest)

parseStmt :: P Stmt
parseStmt = do
  l <- peek
  case locTok l of
    KwIf     -> parseIf
    KwWhile  -> parseWhile
    KwFor    -> parseFor
    KwReturn -> parseReturn
    LBrace   -> parseBlockStmt
    -- Type-starting tokens mean variable declaration.
    KwInt     -> parseVarDecl
    KwBoolean -> parseVarDecl
    KwString  -> parseVarDecl
    TkIdent _ -> parseIdentStartedStmt
    _         -> parseExprStmtStrict

-- | When a statement starts with an identifier, it's either an assignment
-- ('IDENT = ...') or an expression statement (must be a call).
parseIdentStartedStmt :: P Stmt
parseIdentStartedStmt = do
  t2 <- peekTokAt 1
  case t2 of
    Just Assign -> parseAssign
    _           -> parseExprStmtStrict

parseVarDecl :: P Stmt
parseVarDecl = do
  ty <- parseTy
  name <- parseIdent
  hasInit <- accept Assign
  initE <- if hasInit
             then do
               e <- parseExpr
               return (Just e)
             else return Nothing
  _ <- expect Semi
  return (SVarDecl ty name initE)

parseAssign :: P Stmt
parseAssign = do
  name <- parseIdent
  _ <- expect Assign
  e <- parseExpr
  _ <- expect Semi
  return (SAssign name e)

parseIf :: P Stmt
parseIf = do
  _ <- expect KwIf
  _ <- expect LParen
  cond <- parseExpr
  _ <- expect RParen
  thenS <- parseStmt
  hasElse <- accept KwElse
  elseS <- if hasElse
             then do
               s <- parseStmt
               return (Just s)
             else return Nothing
  return (SIf cond thenS elseS)

parseWhile :: P Stmt
parseWhile = do
  _ <- expect KwWhile
  _ <- expect LParen
  cond <- parseExpr
  _ <- expect RParen
  body <- parseStmt
  return (SWhile cond body)

-- | For-loop: desugars to SBlock [init?, SWhile cond (SBlock [body, step?])]
parseFor :: P Stmt
parseFor = do
  _ <- expect KwFor
  _ <- expect LParen
  -- init clause: varDecl | assign | ";"
  mInit <- parseForInit
  -- optional condition expression, then ;
  mCond <- parseForCond
  _ <- expect Semi
  -- optional step: IDENT "=" expr
  mStep <- parseForStep
  _ <- expect RParen
  body <- parseStmt
  -- Desugar.
  let condExpr = case mCond of
        Just e  -> e
        Nothing -> EBool True
      innerBlock = case mStep of
        Just s  -> SBlock [body, s]
        Nothing -> SBlock [body]
      whileS = SWhile condExpr innerBlock
      outer = case mInit of
        Just s  -> SBlock [s, whileS]
        Nothing -> SBlock [whileS]
  return outer

parseForInit :: P (Maybe Stmt)
parseForInit = do
  t <- peekTok
  case t of
    Semi -> do
      _ <- advance
      return Nothing
    KwInt     -> fmap Just parseVarDecl
    KwBoolean -> fmap Just parseVarDecl
    KwString  -> fmap Just parseVarDecl
    TkIdent _ -> do
      t2 <- peekTokAt 1
      case t2 of
        Just Assign -> fmap Just parseAssign
        _           -> do
          l <- peek
          errorAt (locLine l) (locCol l)
            "expected variable declaration, assignment, or ';' in for-init"
    _ -> do
      l <- peek
      errorAt (locLine l) (locCol l)
        ("expected variable declaration, assignment, or ';' in for-init but got " ++ prettyTok (locTok l))

parseForCond :: P (Maybe Expr)
parseForCond = do
  t <- peekTok
  case t of
    Semi -> return Nothing
    _    -> fmap Just parseExpr

parseForStep :: P (Maybe Stmt)
parseForStep = do
  t <- peekTok
  case t of
    RParen -> return Nothing
    TkIdent _ -> do
      name <- parseIdent
      _ <- expect Assign
      e <- parseExpr
      return (Just (SAssign name e))
    _ -> do
      l <- peek
      errorAt (locLine l) (locCol l)
        ("expected assignment or ')' in for-step but got " ++ prettyTok (locTok l))

parseReturn :: P Stmt
parseReturn = do
  _ <- expect KwReturn
  t <- peekTok
  case t of
    Semi -> do
      _ <- advance
      return (SReturn Nothing)
    _ -> do
      e <- parseExpr
      _ <- expect Semi
      return (SReturn (Just e))

-- | Expression statement; only call or println are allowed.
parseExprStmtStrict :: P Stmt
parseExprStmtStrict = do
  l <- peek
  e <- parseExpr
  _ <- expect Semi
  case e of
    ECall _ _  -> return (SExpr e)
    EPrintln _ -> return (SExpr e)
    _          -> errorAt (locLine l) (locCol l)
                    "expression statement must be a method call"

-- ---------------------------------------------------------------------------
-- Expressions (precedence climbing by level)
-- ---------------------------------------------------------------------------

parseExpr :: P Expr
parseExpr = parseLogicalOr

parseLogicalOr :: P Expr
parseLogicalOr = do
  left <- parseLogicalAnd
  parseLogicalOrTail left

parseLogicalOrTail :: Expr -> P Expr
parseLogicalOrTail left = do
  t <- peekTok
  case t of
    TkOr -> do
      _ <- advance
      right <- parseLogicalAnd
      parseLogicalOrTail (EBin OpOr left right)
    _ -> return left

parseLogicalAnd :: P Expr
parseLogicalAnd = do
  left <- parseEquality
  parseLogicalAndTail left

parseLogicalAndTail :: Expr -> P Expr
parseLogicalAndTail left = do
  t <- peekTok
  case t of
    TkAnd -> do
      _ <- advance
      right <- parseEquality
      parseLogicalAndTail (EBin OpAnd left right)
    _ -> return left

parseEquality :: P Expr
parseEquality = do
  left <- parseRelational
  parseEqualityTail left

parseEqualityTail :: Expr -> P Expr
parseEqualityTail left = do
  t <- peekTok
  case t of
    TkEq -> do
      _ <- advance
      right <- parseRelational
      parseEqualityTail (EBin OpEq left right)
    TkNeq -> do
      _ <- advance
      right <- parseRelational
      parseEqualityTail (EBin OpNeq left right)
    _ -> return left

parseRelational :: P Expr
parseRelational = do
  left <- parseAdditive
  parseRelationalTail left

parseRelationalTail :: Expr -> P Expr
parseRelationalTail left = do
  t <- peekTok
  case t of
    TkLt -> do
      _ <- advance
      right <- parseAdditive
      parseRelationalTail (EBin OpLt left right)
    TkGt -> do
      _ <- advance
      right <- parseAdditive
      parseRelationalTail (EBin OpGt left right)
    TkLe -> do
      _ <- advance
      right <- parseAdditive
      parseRelationalTail (EBin OpLe left right)
    TkGe -> do
      _ <- advance
      right <- parseAdditive
      parseRelationalTail (EBin OpGe left right)
    _ -> return left

parseAdditive :: P Expr
parseAdditive = do
  left <- parseMultiplicative
  parseAdditiveTail left

parseAdditiveTail :: Expr -> P Expr
parseAdditiveTail left = do
  t <- peekTok
  case t of
    Plus -> do
      _ <- advance
      right <- parseMultiplicative
      parseAdditiveTail (EBin Add left right)
    Minus -> do
      _ <- advance
      right <- parseMultiplicative
      parseAdditiveTail (EBin Sub left right)
    _ -> return left

parseMultiplicative :: P Expr
parseMultiplicative = do
  left <- parseUnary
  parseMultiplicativeTail left

parseMultiplicativeTail :: Expr -> P Expr
parseMultiplicativeTail left = do
  t <- peekTok
  case t of
    Star -> do
      _ <- advance
      right <- parseUnary
      parseMultiplicativeTail (EBin Mul left right)
    Slash -> do
      _ <- advance
      right <- parseUnary
      parseMultiplicativeTail (EBin Div left right)
    Percent -> do
      _ <- advance
      right <- parseUnary
      parseMultiplicativeTail (EBin Mod left right)
    _ -> return left

parseUnary :: P Expr
parseUnary = do
  t <- peekTok
  case t of
    Minus -> do
      _ <- advance
      e <- parseUnary
      return (EUn Neg e)
    TkNot -> do
      _ <- advance
      e <- parseUnary
      return (EUn Not e)
    _ -> parsePrimary

parsePrimary :: P Expr
parsePrimary = do
  l <- peek
  case locTok l of
    TkInt n    -> advance >> return (EInt n)
    TkString s -> advance >> return (EString s)
    TkTrue     -> advance >> return (EBool True)
    TkFalse    -> advance >> return (EBool False)
    LParen     -> do
      _ <- advance
      e <- parseExpr
      _ <- expect RParen
      return e
    TkIdent "System" -> parseSystemOutPrintln
    TkIdent name     -> do
      _ <- advance
      t2 <- peekTok
      case t2 of
        LParen -> do
          _ <- advance
          args <- parseArgsOpt
          _ <- expect RParen
          return (ECall name args)
        _ -> return (EVar name)
    other -> errorAt (locLine l) (locCol l)
               ("expected expression but got " ++ prettyTok other)

parseSystemOutPrintln :: P Expr
parseSystemOutPrintln = do
  _ <- expect (TkIdent "System")
  _ <- expect Dot
  _ <- expect (TkIdent "out")
  _ <- expect Dot
  _ <- expect (TkIdent "println")
  _ <- expect LParen
  e <- parseExpr
  _ <- expect RParen
  return (EPrintln e)

parseArgsOpt :: P [Expr]
parseArgsOpt = do
  t <- peekTok
  case t of
    RParen -> return []
    _      -> parseArgs

parseArgs :: P [Expr]
parseArgs = do
  e <- parseExpr
  rest <- parseArgsTail
  return (e : rest)

parseArgsTail :: P [Expr]
parseArgsTail = do
  t <- peekTok
  case t of
    Comma -> do
      _ <- advance
      e <- parseExpr
      rest <- parseArgsTail
      return (e : rest)
    _ -> return []
