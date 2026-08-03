module Game.World.Builder
    ( buildDemoWorld
    , initialState
    ) where

import qualified Data.Map.Strict as Map
import Game.World.Types

buildDemoWorld :: World
buildDemoWorld = World
    { worldRooms = Map.fromList
        [ ("entrance", Room "entrance" "Entrance Hall"
            "A grand entrance hall with marble floors. A chandelier hangs above."
            (Map.fromList [(North, "library"), (East, "garden")])
            ["note"])
        , ("library", Room "library" "Library"
            "Walls of books stretch to the ceiling. A reading desk sits in the corner."
            (Map.fromList [(South, "entrance"), (East, "study")])
            ["key"])
        , ("garden", Room "garden" "Garden"
            "A beautiful garden with a stone fountain. Roses climb the walls."
            (Map.fromList [(West, "entrance"), (North, "study")])
            ["flower"])
        , ("study", Room "study" "Private Study"
            "A small room with a locked chest and a window overlooking the garden."
            (Map.fromList [(West, "library"), (South, "garden"), (North, "tower")])
            ["chest"])
        , ("tower", Room "tower" "Tower Top"
            "You can see for miles. The wind blows fiercely."
            (Map.fromList [(South, "study")])
            ["telescope"])
        ]
    , worldItems = Map.fromList
        [ ("note", Item "note" "a crumpled note" "It reads: 'The key is in the library.'" (Just "You read the note carefully."))
        , ("key", Item "key" "a brass key" "An old brass key with ornate engravings." (Just "The key might open something..."))
        , ("flower", Item "flower" "a red rose" "A beautiful red rose from the garden." Nothing)
        , ("chest", Item "chest" "a locked chest" "A heavy wooden chest with a brass lock." (Just "You unlock the chest with the key! Inside you find a golden crown. You win!"))
        , ("telescope", Item "telescope" "a telescope" "A brass telescope mounted on a tripod." (Just "You look through the telescope and see a ship on the horizon."))
        ]
    }

initialState :: GameState
initialState = GameState
    { currentRoom = "entrance"
    , inventory   = []
    , visited     = ["entrance"]
    , turnCount   = 0
    , gameOver    = False
    }
