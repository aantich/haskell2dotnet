module Game.World.Types
    ( RoomId
    , ItemId
    , Direction(..)
    , Item(..)
    , Room(..)
    , World(..)
    , GameState(..)
    , GameResult(..)
    ) where

import qualified Data.Map.Strict as Map

type RoomId = String
type ItemId = String

data Direction = North | South | East | West
    deriving (Show, Eq, Ord)

data Item = Item
    { itemId    :: ItemId
    , itemName  :: String
    , itemDesc  :: String
    , itemUse   :: Maybe String   -- message when used
    } deriving (Show)

data Room = Room
    { roomId    :: RoomId
    , roomName  :: String
    , roomDesc  :: String
    , roomExits :: Map.Map Direction RoomId
    , roomItems :: [ItemId]
    } deriving (Show)

data World = World
    { worldRooms :: Map.Map RoomId Room
    , worldItems :: Map.Map ItemId Item
    } deriving (Show)

data GameState = GameState
    { currentRoom :: RoomId
    , inventory   :: [ItemId]
    , visited     :: [RoomId]
    , turnCount   :: Int
    , gameOver    :: Bool
    } deriving (Show)

data GameResult = GameResult
    { resultMessage :: String
    , resultState   :: GameState
    }
