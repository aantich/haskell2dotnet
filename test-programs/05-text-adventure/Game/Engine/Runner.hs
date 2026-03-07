module Game.Engine.Runner
    ( runCommand
    , describeRoom
    , showHelp
    ) where

import qualified Data.Map.Strict as Map
import Data.List (intercalate, find)
import Game.World.Types
import Game.Engine.Commands

describeRoom :: World -> GameState -> String
describeRoom world gs =
    case Map.lookup (currentRoom gs) (worldRooms world) of
        Nothing -> "You are nowhere. This shouldn't happen."
        Just room -> unlines
            [ ""
            , "== " ++ roomName room ++ " =="
            , roomDesc room
            , ""
            , exitsStr room
            , itemsStr world room
            ]

exitsStr :: Room -> String
exitsStr room =
    let exits = Map.keys (roomExits room)
    in if null exits
       then "There are no exits."
       else "Exits: " ++ intercalate ", " (map show exits)

itemsStr :: World -> Room -> String
itemsStr world room =
    let items = [itemName it | iid <- roomItems room, Just it <- [Map.lookup iid (worldItems world)]]
    in if null items
       then ""
       else "You see: " ++ intercalate ", " items

runCommand :: World -> Command -> GameState -> GameResult
runCommand world Look gs = GameResult (describeRoom world gs) gs

runCommand world (Go dir) gs =
    case Map.lookup (currentRoom gs) (worldRooms world) of
        Nothing -> GameResult "Error: room not found" gs
        Just room -> case Map.lookup dir (roomExits room) of
            Nothing -> GameResult ("You can't go " ++ show dir ++ ".") gs
            Just nextId ->
                let gs' = gs { currentRoom = nextId
                             , visited = nextId : visited gs
                             , turnCount = turnCount gs + 1 }
                in GameResult (describeRoom world gs') gs'

runCommand world (Take name) gs =
    case Map.lookup (currentRoom gs) (worldRooms world) of
        Nothing -> GameResult "Error: room not found" gs
        Just room ->
            case find (\iid -> matchItem world iid name) (roomItems room) of
                Nothing -> GameResult ("There's no '" ++ name ++ "' here.") gs
                Just iid ->
                    let room' = room { roomItems = filter (/= iid) (roomItems room) }
                        world' = world { worldRooms = Map.insert (roomId room') room' (worldRooms world) }
                        gs' = gs { inventory = iid : inventory gs, turnCount = turnCount gs + 1 }
                    in GameResult ("Taken: " ++ name) gs'  -- Note: world mutation not persistent without IORef

runCommand _ (Drop _) gs = GameResult "You drop it on the ground." gs { turnCount = turnCount gs + 1 }

runCommand world (Use name) gs =
    case find (\iid -> matchItem world iid name) (inventory gs) of
        Nothing -> GameResult ("You don't have '" ++ name ++ "'.") gs
        Just iid ->
            case Map.lookup iid (worldItems world) >>= itemUse of
                Nothing -> GameResult "You can't use that." gs
                Just msg ->
                    let gs' = gs { turnCount = turnCount gs + 1 }
                        gs'' = if iid == "chest" && "key" `elem` inventory gs
                               then gs' { gameOver = True }
                               else gs'
                    in GameResult msg gs''

runCommand _ Inventory gs =
    if null (inventory gs)
    then GameResult "Your inventory is empty." gs
    else GameResult ("Inventory: " ++ intercalate ", " (inventory gs)) gs

runCommand _ Help gs = GameResult showHelp gs
runCommand _ Quit gs = GameResult "Goodbye!" gs { gameOver = True }
runCommand _ (Unknown s) gs = GameResult ("Unknown command: " ++ s ++ ". Type 'help' for commands.") gs

matchItem :: World -> ItemId -> String -> Bool
matchItem world iid name =
    case Map.lookup iid (worldItems world) of
        Just item -> name == iid || name == itemName item
        Nothing   -> name == iid

showHelp :: String
showHelp = unlines
    [ "Commands:"
    , "  look (l)          - Look around"
    , "  go <direction>    - Move (north/south/east/west or n/s/e/w)"
    , "  take <item>       - Pick up an item"
    , "  use <item>        - Use an item from inventory"
    , "  inventory (i)     - Check inventory"
    , "  help (h)          - Show this help"
    , "  quit (q)          - Quit"
    ]
