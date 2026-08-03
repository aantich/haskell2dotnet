module Main where

import Game.World.Types
import Game.World.Builder
import Game.Engine.Commands
import Game.Engine.Runner
import System.IO (hFlush, stdout)

-- Run a scripted playthrough for testing
scriptedPlay :: World -> GameState -> [String] -> IO ()
scriptedPlay _ gs [] = putStrLn ("\nGame ended in " ++ show (turnCount gs) ++ " turns.")
scriptedPlay _ gs _ | gameOver gs = putStrLn ("\nGame over in " ++ show (turnCount gs) ++ " turns!")
scriptedPlay world gs (cmd:cmds) = do
    putStrLn ("> " ++ cmd)
    let command = parseCommand cmd
    let GameResult msg gs' = runCommand world command gs
    putStrLn msg
    scriptedPlay world gs' cmds

main :: IO ()
main = do
    let world = buildDemoWorld
    let gs = initialState

    putStrLn "=== Text Adventure: The Mysterious Manor ==="
    putStrLn (describeRoom world gs)

    -- Scripted playthrough that explores and wins
    scriptedPlay world gs
        [ "look"
        , "take note"
        , "use note"
        , "inventory"
        , "north"
        , "take key"
        , "east"
        , "look"
        , "take chest"
        , "inventory"
        , "use chest"
        ]
