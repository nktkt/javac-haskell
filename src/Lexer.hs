-- | Hand-written lexer for a Java subset. Produces a stream of
-- 'Located' tokens terminated by 'TkEOF'. Uses only 'base'.
module Lexer (tokenize) where

import Data.Char (isDigit, isAlpha, isAlphaNum)
import Token

-- | Tokenize a source string into a list of located tokens, ending with TkEOF.
-- Calls 'error' with a "line:col" message on a lex error.
tokenize :: String -> [Located]
tokenize = go 1 1
  where
    -- End of input: emit EOF at current position.
    go :: Int -> Int -> String -> [Located]
    go l c [] = [Located TkEOF l c]

    -- Whitespace
    go l c (' '  : xs) = go l (c + 1) xs
    go l c ('\t' : xs) = go l (c + 1) xs
    go l c ('\r' : xs) = go l c xs
    go l _ ('\n' : xs) = go (l + 1) 1 xs

    -- Comments: must be checked before the single '/' operator case.
    go l c ('/' : '/' : xs) = skipLine l (c + 2) xs
    go l c ('/' : '*' : xs) = skipBlock l c l (c + 2) xs
      -- start line/col captured for error messaging if unterminated.

    -- Two-char operators (greedy)
    go l c ('=' : '=' : xs) = Located TkEq  l c : go l (c + 2) xs
    go l c ('!' : '=' : xs) = Located TkNeq l c : go l (c + 2) xs
    go l c ('<' : '=' : xs) = Located TkLe  l c : go l (c + 2) xs
    go l c ('>' : '=' : xs) = Located TkGe  l c : go l (c + 2) xs
    go l c ('&' : '&' : xs) = Located TkAnd l c : go l (c + 2) xs
    go l c ('|' : '|' : xs) = Located TkOr  l c : go l (c + 2) xs

    -- Single-char operators / punctuation
    go l c ('=' : xs) = Located Assign  l c : go l (c + 1) xs
    go l c ('!' : xs) = Located TkNot   l c : go l (c + 1) xs
    go l c ('<' : xs) = Located TkLt    l c : go l (c + 1) xs
    go l c ('>' : xs) = Located TkGt    l c : go l (c + 1) xs
    go l c ('+' : xs) = Located Plus    l c : go l (c + 1) xs
    go l c ('-' : xs) = Located Minus   l c : go l (c + 1) xs
    go l c ('*' : xs) = Located Star    l c : go l (c + 1) xs
    go l c ('/' : xs) = Located Slash   l c : go l (c + 1) xs
    go l c ('%' : xs) = Located Percent l c : go l (c + 1) xs
    go l c ('{' : xs) = Located LBrace  l c : go l (c + 1) xs
    go l c ('}' : xs) = Located RBrace  l c : go l (c + 1) xs
    go l c ('(' : xs) = Located LParen  l c : go l (c + 1) xs
    go l c (')' : xs) = Located RParen  l c : go l (c + 1) xs
    go l c ('[' : xs) = Located LBrack  l c : go l (c + 1) xs
    go l c (']' : xs) = Located RBrack  l c : go l (c + 1) xs
    go l c (';' : xs) = Located Semi    l c : go l (c + 1) xs
    go l c (',' : xs) = Located Comma   l c : go l (c + 1) xs
    go l c ('.' : xs) = Located Dot     l c : go l (c + 1) xs

    -- String literal
    go l c ('"' : xs) = lexString l c l (c + 1) [] xs

    -- Integer literal
    go l c (x : xs)
      | isDigit x =
          let (digs, rest) = span isDigit (x : xs)
              n = read digs :: Int
              len = length digs
          in Located (TkInt n) l c : go l (c + len) rest

    -- Identifier / keyword
    go l c (x : xs)
      | isIdentStart x =
          let (ident, rest) = spanIdent (x : xs)
              len = length ident
              tok = keywordOrIdent ident
          in Located tok l c : go l (c + len) rest

    -- Unknown character
    go l c (x : _) =
      error ("Lexer error at " ++ show l ++ ":" ++ show c
             ++ ": unexpected character " ++ show x)

    -- Skip to end of line (consumes the newline).
    skipLine :: Int -> Int -> String -> [Located]
    skipLine l _ ('\n' : xs) = go (l + 1) 1 xs
    skipLine l c (_    : xs) = skipLine l (c + 1) xs
    skipLine l c []          = go l c []

    -- Skip a non-nested block comment. (sl, sc) is the start position
    -- used in the error message if the comment is unterminated.
    skipBlock :: Int -> Int -> Int -> Int -> String -> [Located]
    skipBlock sl sc = loop
      where
        loop _ _ [] =
          error ("Lexer error at " ++ show sl ++ ":" ++ show sc
                 ++ ": unterminated block comment")
        loop l _ ('\n' : xs)       = loop (l + 1) 1 xs
        loop l c ('*' : '/' : xs)  = go l (c + 2) xs
        loop l c (_ : xs)          = loop l (c + 1) xs

    -- Lex a string literal. (sl, sc) is the opening-quote position for
    -- error messages. 'acc' accumulates characters in reverse.
    lexString :: Int -> Int -> Int -> Int -> String -> String -> [Located]
    lexString sl sc _ _ _ [] =
      error ("Lexer error at " ++ show sl ++ ":" ++ show sc
             ++ ": unterminated string literal")
    lexString sl sc l c acc ('"' : xs) =
      Located (TkString (reverse acc)) sl sc : go l (c + 1) xs
    lexString sl sc _ _ _ ('\n' : _) =
      error ("Lexer error at " ++ show sl ++ ":" ++ show sc
             ++ ": unterminated string literal (newline in string)")
    lexString sl sc l c acc ('\\' : e : xs) =
      case e of
        'n'  -> lexString sl sc l (c + 2) ('\n' : acc) xs
        't'  -> lexString sl sc l (c + 2) ('\t' : acc) xs
        '\\' -> lexString sl sc l (c + 2) ('\\' : acc) xs
        '"'  -> lexString sl sc l (c + 2) ('"'  : acc) xs
        _    -> error ("Lexer error at " ++ show l ++ ":" ++ show c
                       ++ ": unknown escape \\" ++ [e])
    lexString sl _ _ c _ ['\\'] =
      error ("Lexer error at " ++ show sl ++ ":" ++ show c
             ++ ": unterminated string literal (trailing backslash)")
    lexString sl sc l c acc (x : xs) =
      lexString sl sc l (c + 1) (x : acc) xs

    -- Identifier helpers.
    isIdentStart :: Char -> Bool
    isIdentStart x = isAlpha x || x == '_'

    isIdentCont :: Char -> Bool
    isIdentCont x = isAlphaNum x || x == '_'

    spanIdent :: String -> (String, String)
    spanIdent = span isIdentCont

    keywordOrIdent :: String -> Token
    keywordOrIdent s = case s of
      "class"   -> KwClass
      "static"  -> KwStatic
      "void"    -> KwVoid
      "int"     -> KwInt
      "boolean" -> KwBoolean
      "String"  -> KwString
      "if"      -> KwIf
      "else"    -> KwElse
      "while"   -> KwWhile
      "for"     -> KwFor
      "return"  -> KwReturn
      "public"  -> KwPublic
      "new"     -> KwNew
      "true"    -> TkTrue
      "false"   -> TkFalse
      _         -> TkIdent s
