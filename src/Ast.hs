-- | Abstract syntax tree for the supported Java subset.
--
-- Subset supported:
--   * Single top-level class with static methods.
--   * Types: int, boolean, String, void (return type only).
--   * Statements: local var decl, assignment, if/else, while, return, block,
--     expression statement (used for method-call side effects).
--   * Expressions: int/bool/string literals, variables, binary arithmetic
--     (+ - * / %), comparison (== != < > <= >=), logical (&& || !),
--     unary minus, method call.
--   * Built-in: System.out.println(...) (int, bool, or String).
module Ast
  ( Ty(..)
  , BOp(..)
  , UOp(..)
  , Expr(..)
  , Stmt(..)
  , Param(..)
  , MethodDecl(..)
  , ClassDecl(..)
  , Program
  , prettyTy
  , prettyBOp
  , prettyUOp
  , prettyExpr
  ) where

data Ty
  = TInt
  | TBool
  | TString
  | TVoid
  deriving (Eq, Show)

data BOp
  = Add | Sub | Mul | Div | Mod
  | OpEq | OpNeq | OpLt | OpGt | OpLe | OpGe
  | OpAnd | OpOr
  deriving (Eq, Show)

data UOp
  = Neg  -- unary -
  | Not  -- logical !
  deriving (Eq, Show)

data Expr
  = EInt    !Int
  | EBool   !Bool
  | EString !String
  | EVar    !String
  | EBin    !BOp !Expr !Expr
  | EUn     !UOp !Expr
  | ECall   !String ![Expr]     -- ^ call to a static method on this class
  | EPrintln !Expr               -- ^ System.out.println(e) — desugared here
  deriving (Eq, Show)

data Stmt
  = SVarDecl !Ty !String !(Maybe Expr)
  | SAssign  !String !Expr
  | SIf      !Expr !Stmt !(Maybe Stmt)
  | SWhile   !Expr !Stmt
  | SReturn  !(Maybe Expr)
  | SExpr    !Expr
  | SBlock   ![Stmt]
  deriving (Eq, Show)

data Param = Param { pTy :: !Ty, pName :: !String } deriving (Eq, Show)

data MethodDecl = MethodDecl
  { mName    :: !String
  , mRet     :: !Ty
  , mParams  :: ![Param]
  , mBody    :: ![Stmt]
  , mIsMain  :: !Bool   -- ^ true for public static void main(String[] args)
  } deriving (Eq, Show)

data ClassDecl = ClassDecl
  { cName    :: !String
  , cMethods :: ![MethodDecl]
  } deriving (Eq, Show)

type Program = ClassDecl

-- ---- Pretty-printers ---------------------------------------------------

prettyTy :: Ty -> String
prettyTy t = case t of
  TInt -> "int"; TBool -> "boolean"; TString -> "String"; TVoid -> "void"

prettyBOp :: BOp -> String
prettyBOp o = case o of
  Add -> "+"; Sub -> "-"; Mul -> "*"; Div -> "/"; Mod -> "%"
  OpEq -> "=="; OpNeq -> "!="; OpLt -> "<"; OpGt -> ">"; OpLe -> "<="; OpGe -> ">="
  OpAnd -> "&&"; OpOr -> "||"

prettyUOp :: UOp -> String
prettyUOp u = case u of Neg -> "-"; Not -> "!"

prettyExpr :: Expr -> String
prettyExpr e = case e of
  EInt n      -> show n
  EBool b     -> if b then "true" else "false"
  EString s   -> show s
  EVar v      -> v
  EBin o a b  -> "(" ++ prettyExpr a ++ " " ++ prettyBOp o ++ " " ++ prettyExpr b ++ ")"
  EUn o a     -> "(" ++ prettyUOp o ++ prettyExpr a ++ ")"
  ECall f as  -> f ++ "(" ++ joinComma (map prettyExpr as) ++ ")"
  EPrintln x  -> "println(" ++ prettyExpr x ++ ")"
  where
    joinComma = go
      where
        go []     = ""
        go [x]    = x
        go (x:xs) = x ++ ", " ++ go xs
