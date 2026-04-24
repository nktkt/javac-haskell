-- | Driver: compile and run a single .java file.
module Main where

import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode(..))
import System.IO (hPutStrLn, stderr)
import Control.Exception (try, SomeException)

import qualified Lexer
import qualified Parser
import qualified Typecheck
import qualified Interp
import qualified Compile
import qualified VM
import qualified JvmClass
import qualified JvmCompile
import Ast (cName)

data Mode = Interp | VMMode | JvmMode deriving (Eq, Show)

main :: IO ()
main = do
  args <- getArgs
  let (mode, fileArg) = parseArgs args
  case fileArg of
    Nothing -> do
      hPutStrLn stderr "usage: javac [-vm|-jvm] <file.java>"
      exitWith (ExitFailure 2)
    Just f -> do
      src <- readFile f
      r <- try $ do
        let toks = Lexer.tokenize src
        let prog = Parser.parse toks
        Typecheck.check prog
        case mode of
          VMMode  -> VM.run (Compile.compile prog)
          Interp  -> Interp.run prog
          JvmMode -> do
            classFile <- JvmCompile.compile prog
            bytes     <- JvmClass.serialize classFile
            JvmClass.writeClassFile (cName prog ++ ".class") bytes
      case (r :: Either SomeException ()) of
        Left e -> do
          hPutStrLn stderr ("error: " ++ show e)
          exitWith (ExitFailure 1)
        Right () -> return ()

parseArgs :: [String] -> (Mode, Maybe String)
parseArgs = go Interp Nothing
  where
    go mode f [] = (mode, f)
    go mode f (a:as)
      | a == "-vm"  || a == "--vm"  = go VMMode  f as
      | a == "-jvm" || a == "--jvm" = go JvmMode f as
      | otherwise = case f of
          Nothing | not (isPrefixOf "-" a) -> go mode (Just a) as
          _                                -> go mode f as

    isPrefixOf p s = take (length p) s == p
