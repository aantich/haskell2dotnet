module Main where

import Calc.Types
import Calc.Eval
import Calc.Parser.Lexer
import Calc.Parser.Parser
import Calc.Pretty
import Data.IORef
import System.IO (hFlush, stdout)

processLine :: IORef Env -> String -> IO ()
processLine envRef line = do
    let tokens = tokenize line
    case Calc.Parser.Parser.parse tokens of
        Left err -> putStrLn (prettyError err)
        Right (Assign name expr) -> do
            env <- readIORef envRef
            case eval env expr of
                Left err -> putStrLn (prettyError err)
                Right val -> do
                    modifyIORef envRef (extendEnv name val)
                    putStrLn (name ++ " = " ++ prettyResult val)
        Right (ExprStmt expr) -> do
            env <- readIORef envRef
            case eval env expr of
                Left err  -> putStrLn (prettyError err)
                Right val -> putStrLn (prettyResult val)

main :: IO ()
main = do
    envRef <- newIORef emptyEnv

    -- Automated tests
    putStrLn "=== Calculator Tests ==="
    let tests =
            [ "2 + 3"
            , "2 + 3 * 4"
            , "(2 + 3) * 4"
            , "2 ^ 10"
            , "sqrt(144)"
            , "abs(-42)"
            , "-5 + 3"
            , "10 / 0"
            , "x = 5"
            , "y = 10"
            , "x + y"
            , "x * y + 1"
            , "r = sqrt(x^2 + y^2)"
            , "r"
            ]
    mapM_ (\t -> do
        putStr (t ++ " => ")
        hFlush stdout
        processLine envRef t
        ) tests
