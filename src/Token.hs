-- | Token types produced by the lexer, consumed by the parser.
module Token
  ( Token(..)
  , Located(..)
  , prettyTok
  ) where

data Token
  -- Literals
  = TkInt !Int
  | TkString !String
  | TkTrue
  | TkFalse
  | TkIdent !String
  -- Keywords
  | KwClass | KwStatic | KwVoid
  | KwInt | KwBoolean | KwString
  | KwIf | KwElse | KwWhile | KwFor
  | KwReturn | KwPublic | KwNew
  -- Punctuation
  | LBrace | RBrace | LParen | RParen | LBrack | RBrack
  | Semi | Comma | Dot | Assign
  -- Operators
  | Plus | Minus | Star | Slash | Percent
  | TkEq | TkNeq | TkLt | TkGt | TkLe | TkGe
  | TkAnd | TkOr | TkNot
  -- EOF
  | TkEOF
  deriving (Eq, Show)

-- | A token with source position (1-based line and column) for error reporting.
data Located = Located
  { locTok  :: !Token
  , locLine :: !Int
  , locCol  :: !Int
  } deriving (Eq, Show)

prettyTok :: Token -> String
prettyTok t = case t of
  TkInt n    -> "INT(" ++ show n ++ ")"
  TkString s -> "STRING(" ++ show s ++ ")"
  TkTrue     -> "TRUE"
  TkFalse    -> "FALSE"
  TkIdent s  -> "IDENT(" ++ s ++ ")"
  KwClass    -> "class"
  KwStatic   -> "static"
  KwVoid     -> "void"
  KwInt      -> "int"
  KwBoolean  -> "boolean"
  KwString   -> "String"
  KwIf       -> "if"
  KwElse     -> "else"
  KwWhile    -> "while"
  KwFor      -> "for"
  KwReturn   -> "return"
  KwPublic   -> "public"
  KwNew      -> "new"
  LBrace     -> "{"
  RBrace     -> "}"
  LParen     -> "("
  RParen     -> ")"
  LBrack     -> "["
  RBrack     -> "]"
  Semi       -> ";"
  Comma      -> ","
  Dot        -> "."
  Assign     -> "="
  Plus       -> "+"
  Minus      -> "-"
  Star       -> "*"
  Slash      -> "/"
  Percent    -> "%"
  TkEq       -> "=="
  TkNeq      -> "!="
  TkLt       -> "<"
  TkGt       -> ">"
  TkLe       -> "<="
  TkGe       -> ">="
  TkAnd      -> "&&"
  TkOr       -> "||"
  TkNot      -> "!"
  TkEOF      -> "EOF"
