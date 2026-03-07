module Game.Engine.Commands
    ( Command(..)
    , parseCommand
    , parseDirection
    ) where

import Game.World.Types
import Data.Char (toLower)

data Command
    = Go Direction
    | Look
    | Take ItemId
    | Drop ItemId
    | Use ItemId
    | Inventory
    | Help
    | Quit
    | Unknown String
    deriving (Show)

parseCommand :: String -> Command
parseCommand input =
    let ws = words (map toLower input)
    in case ws of
        []             -> Unknown ""
        ["look"]       -> Look
        ["l"]          -> Look
        ["inventory"]  -> Inventory
        ["inv"]        -> Inventory
        ["i"]          -> Inventory
        ["help"]       -> Help
        ["h"]          -> Help
        ["quit"]       -> Quit
        ["q"]          -> Quit
        ["go", dir]    -> maybe (Unknown input) Go (parseDirection dir)
        ["n"]          -> Go North
        ["s"]          -> Go South
        ["e"]          -> Go East
        ["w"]          -> Go West
        ["north"]      -> Go North
        ["south"]      -> Go South
        ["east"]       -> Go East
        ["west"]       -> Go West
        ("take":rest)  -> Take (unwords rest)
        ("get":rest)   -> Take (unwords rest)
        ("drop":rest)  -> Drop (unwords rest)
        ("use":rest)   -> Use (unwords rest)
        _              -> Unknown input

parseDirection :: String -> Maybe Direction
parseDirection "north" = Just North
parseDirection "south" = Just South
parseDirection "east"  = Just East
parseDirection "west"  = Just West
parseDirection "n"     = Just North
parseDirection "s"     = Just South
parseDirection "e"     = Just East
parseDirection "w"     = Just West
parseDirection _       = Nothing
