-- Experimental parser driver. Stage 1 replaces this entry point with the GHC
-- frontend and per-module HsNet capture pipeline.
module Main (main) where

import System.Environment (getArgs)
import qualified Data.Text.IO as TIO
import Parser (parseModule)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [file] -> do
      src <- TIO.readFile file
      case parseModule file src of
        Left err  -> putStrLn (show err)  -- megaparsec error bundle
        Right mod' -> do
          putStrLn "=== Parse successful ==="
          print mod'
    _ -> putStrLn "Usage: haskell2net-exe <file.hs>"
