-- | Bytecode format for the stack-VM backend.
module Bytecode
  ( Instr(..)
  , MethodInfo(..)
  , Program(..)
  , prettyInstr
  , dumpProgram
  ) where

import Ast (Ty, prettyTy)

data Instr
  = PUSH_INT !Int
  | PUSH_BOOL !Bool
  | PUSH_STR !String
  | POP
  | LOAD !Int         -- local slot index
  | STORE !Int
  | ADD_I | SUB_I | MUL_I | DIV_I | MOD_I
  | NEG_I
  | CONCAT            -- string concat; coerces int to string as needed
  | EQ_V | NEQ_V      -- generic equality (ints, bools, strings)
  | LT_I | GT_I | LE_I | GE_I
  | NOT_B
  | JMP !Int
  | JMP_IF_FALSE !Int
  | JMP_IF_TRUE !Int
  | CALL !String !Int   -- method name, arg count
  | RET
  | RET_VOID
  | PRINTLN_I | PRINTLN_B | PRINTLN_S
  deriving (Eq, Show)

data MethodInfo = MethodInfo
  { miName    :: !String
  , miRet     :: !Ty
  , miParams  :: ![Ty]
  , miNLocals :: !Int
  , miCode    :: ![Instr]
  , miIsMain  :: !Bool
  } deriving (Eq, Show)

data Program = Program
  { prMethods :: ![MethodInfo]
  } deriving (Eq, Show)

-- ---- Pretty printing -------------------------------------------------

prettyInstr :: Instr -> String
prettyInstr i = case i of
  PUSH_INT n       -> "PUSH_INT " ++ show n
  PUSH_BOOL b      -> "PUSH_BOOL " ++ (if b then "true" else "false")
  PUSH_STR s       -> "PUSH_STR " ++ show s
  POP              -> "POP"
  LOAD k           -> "LOAD " ++ show k
  STORE k          -> "STORE " ++ show k
  ADD_I            -> "ADD_I"
  SUB_I            -> "SUB_I"
  MUL_I            -> "MUL_I"
  DIV_I            -> "DIV_I"
  MOD_I            -> "MOD_I"
  NEG_I            -> "NEG_I"
  CONCAT           -> "CONCAT"
  EQ_V             -> "EQ_V"
  NEQ_V            -> "NEQ_V"
  LT_I             -> "LT_I"
  GT_I             -> "GT_I"
  LE_I             -> "LE_I"
  GE_I             -> "GE_I"
  NOT_B            -> "NOT_B"
  JMP t            -> "JMP " ++ show t
  JMP_IF_FALSE t   -> "JMP_IF_FALSE " ++ show t
  JMP_IF_TRUE t    -> "JMP_IF_TRUE " ++ show t
  CALL nm n        -> "CALL " ++ nm ++ " " ++ show n
  RET              -> "RET"
  RET_VOID         -> "RET_VOID"
  PRINTLN_I        -> "PRINTLN_I"
  PRINTLN_B        -> "PRINTLN_B"
  PRINTLN_S        -> "PRINTLN_S"

dumpProgram :: Program -> String
dumpProgram (Program ms) = concatMap dumpMethod ms
  where
    dumpMethod mi =
      let header = (if miIsMain mi then "main " else "") ++
                   prettyTy (miRet mi) ++ " " ++ miName mi ++
                   "(" ++ joinComma (map prettyTy (miParams mi)) ++ ") " ++
                   "[locals=" ++ show (miNLocals mi) ++ "]\n"
          body   = concat (zipWith (\k c -> pad6 k ++ ": " ++ prettyInstr c ++ "\n")
                                   [0 :: Int ..] (miCode mi))
      in header ++ body ++ "\n"

    pad6 n =
      let s = show n
      in replicate (max 0 (4 - length s)) ' ' ++ s

    joinComma []     = ""
    joinComma [x]    = x
    joinComma (x:xs) = x ++ ", " ++ joinComma xs
