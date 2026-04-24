-- | Test suite for Typecheck + Interp.
--
-- Does NOT depend on Lexer / Parser: all programs are hand-built ASTs.
module Main where

import Ast
import qualified Typecheck
import qualified Interp
import qualified Compile
import qualified VM

import Control.Exception (try, SomeException, evaluate)
import System.Exit (exitWith, ExitCode(..))

-- Harness ---------------------------------------------------------------

test :: String -> IO () -> IO ()
test n act = do
  r <- try act
  case (r :: Either SomeException ()) of
    Right () -> putStrLn ("ok   " ++ n)
    Left e   -> do
      putStrLn ("FAIL " ++ n ++ ": " ++ show e)
      exitWith (ExitFailure 1)

expectFail :: String -> IO () -> IO ()
expectFail n act = do
  r <- try act
  case (r :: Either SomeException ()) of
    Left _   -> putStrLn ("ok   " ++ n ++ " (expected failure)")
    Right _  -> do
      putStrLn ("FAIL " ++ n ++ ": expected failure but succeeded")
      exitWith (ExitFailure 1)

-- Helpers for building ASTs --------------------------------------------

mkClass :: String -> [MethodDecl] -> Program
mkClass n ms = ClassDecl { cName = n, cMethods = ms }

mainMethod :: [Stmt] -> MethodDecl
mainMethod body = MethodDecl
  { mName = "main", mRet = TVoid, mParams = []
  , mBody = body, mIsMain = True }

-- Fixtures --------------------------------------------------------------

-- class Ok { static int plus(int a,int b){return a+b;} void main(){println(plus(2,3));} }
progOk1 :: Program
progOk1 = mkClass "Ok"
  [ MethodDecl
      { mName = "plus", mRet = TInt
      , mParams = [Param TInt "a", Param TInt "b"]
      , mBody =
          [ SReturn (Just (EBin Add (EVar "a") (EVar "b"))) ]
      , mIsMain = False }
  , mainMethod
      [ SExpr (EPrintln (ECall "plus" [EInt 2, EInt 3])) ]
  ]

-- int x = true;  (type mismatch)
progBadInit :: Program
progBadInit = mkClass "Bad"
  [ mainMethod
      [ SVarDecl TInt "x" (Just (EBool True)) ]
  ]

-- int == bool (mismatched equality)
progBadEq :: Program
progBadEq = mkClass "Bad2"
  [ mainMethod
      [ SExpr (EBin OpEq (EInt 1) (EBool True)) ]
  ]

-- Works fine: evaluate 1 + 2 * 3 as an expression statement.
progRun1 :: Program
progRun1 = mkClass "Run1"
  [ mainMethod
      [ SVarDecl TInt "x"
          (Just (EBin Add (EInt 1) (EBin Mul (EInt 2) (EInt 3))))
      , SExpr (EPrintln (EVar "x"))
      ]
  ]

-- int x = 10 / 0;  (runtime: division by zero)
progDivZero :: Program
progDivZero = mkClass "DivZero"
  [ mainMethod
      [ SVarDecl TInt "x" (Just (EBin Div (EInt 10) (EInt 0))) ]
  ]

-- int f(){ return true; }  (wrong return type)
progBadReturn :: Program
progBadReturn = mkClass "BadRet"
  [ MethodDecl
      { mName = "f", mRet = TInt, mParams = []
      , mBody = [ SReturn (Just (EBool True)) ], mIsMain = False }
  , mainMethod []
  ]

-- f(int a, int b); called with one arg.
progBadArity :: Program
progBadArity = mkClass "BadArity"
  [ MethodDecl
      { mName = "f", mRet = TInt
      , mParams = [Param TInt "a", Param TInt "b"]
      , mBody = [ SReturn (Just (EVar "a")) ], mIsMain = False }
  , mainMethod
      [ SExpr (ECall "f" [EInt 1]) ]
  ]

-- A richer interpreter-level program: while + if + string concat.
progRunFact :: Program
progRunFact = mkClass "Fact"
  [ MethodDecl
      { mName = "fact", mRet = TInt, mParams = [Param TInt "n"]
      , mBody =
          [ SIf (EBin OpLe (EVar "n") (EInt 1))
              (SReturn (Just (EInt 1)))
              Nothing
          , SReturn (Just (EBin Mul (EVar "n")
                          (ECall "fact"
                             [EBin Sub (EVar "n") (EInt 1)])))
          ]
      , mIsMain = False }
  , mainMethod
      [ SVarDecl TInt "x" (Just (ECall "fact" [EInt 5]))
      , SExpr (EPrintln (EBin Add (EString "5! = ") (EVar "x")))
      ]
  ]

-- Missing return on non-void method.
progMissingReturn :: Program
progMissingReturn = mkClass "NoRet"
  [ MethodDecl
      { mName = "f", mRet = TInt, mParams = []
      , mBody = [ SExpr (EInt 1) ], mIsMain = False }
  , mainMethod []
  ]

-- Duplicate variable declaration in the same scope.
progDupDecl :: Program
progDupDecl = mkClass "Dup"
  [ mainMethod
      [ SVarDecl TInt "x" (Just (EInt 1))
      , SVarDecl TInt "x" (Just (EInt 2))
      ]
  ]

-- Unknown variable.
progUnknownVar :: Program
progUnknownVar = mkClass "UnkVar"
  [ mainMethod
      [ SExpr (EPrintln (EVar "zzz")) ]
  ]

-- Unknown method.
progUnknownCall :: Program
progUnknownCall = mkClass "UnkCall"
  [ mainMethod
      [ SExpr (ECall "ghost" [EInt 1]) ]
  ]

-- if-condition must be bool.
progBadIf :: Program
progBadIf = mkClass "BadIf"
  [ mainMethod
      [ SIf (EInt 1) (SExpr (EPrintln (EInt 0))) Nothing ]
  ]

-- Short-circuit: evaluating the RHS of `&&` would divide by zero,
-- but short-circuit means we never evaluate it.
progShortCircuit :: Program
progShortCircuit = mkClass "Sc"
  [ mainMethod
      [ SVarDecl TBool "b"
          (Just (EBin OpAnd (EBool False)
                  (EBin OpEq (EBin Div (EInt 1) (EInt 0)) (EInt 0))))
      , SExpr (EPrintln (EVar "b"))
      ]
  ]

-- String + int concat.
progStrConcat :: Program
progStrConcat = mkClass "Sc2"
  [ mainMethod
      [ SExpr (EPrintln (EBin Add (EString "n=") (EInt 42))) ]
  ]

-- Entry point -----------------------------------------------------------

main :: IO ()
main = do
  test        "tc_ok_1"         (Typecheck.check progOk1 >> Interp.run progOk1)
  expectFail  "tc_fail_1"       (Typecheck.check progBadInit)
  expectFail  "tc_fail_2"       (Typecheck.check progBadEq)
  test        "run_1"           (Typecheck.check progRun1 >> Interp.run progRun1)
  expectFail  "run_div_zero"    (Typecheck.check progDivZero >> Interp.run progDivZero)
  expectFail  "tc_fail_return"  (Typecheck.check progBadReturn)
  expectFail  "tc_fail_arity"   (Typecheck.check progBadArity)
  test        "run_fact"        (Typecheck.check progRunFact >> Interp.run progRunFact)
  expectFail  "tc_missing_ret"  (Typecheck.check progMissingReturn)
  expectFail  "tc_dup_decl"     (Typecheck.check progDupDecl)
  expectFail  "tc_unknown_var"  (Typecheck.check progUnknownVar)
  expectFail  "tc_unknown_call" (Typecheck.check progUnknownCall)
  expectFail  "tc_bad_if"       (Typecheck.check progBadIf)
  test        "run_shortcircuit" (Typecheck.check progShortCircuit >> Interp.run progShortCircuit)
  test        "run_str_concat"   (Typecheck.check progStrConcat  >> Interp.run progStrConcat)
  test        "compile_runs"     (Typecheck.check progRun1
                                  >> VM.run (Compile.compile progRun1))
  test        "compile_fact"     (Typecheck.check progRunFact
                                  >> VM.run (Compile.compile progRunFact))
  putStrLn "all tests passed"
