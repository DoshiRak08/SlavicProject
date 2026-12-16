module Game.Initialization
    ( initialWorld
    ) where

import Game.World
import Game.Player.Types (initialPlayer)
import System.Random (StdGen)
import Game.Hazards.LevelOne (levelOneHazardEvents)

initialWorld :: StdGen -> World
initialWorld generator =
    World
        { player = initialPlayer
        , pressedKeys = []
        , projectiles = []
        , pendingProjectileWaves = []
        , lasers = []
        , pendingHazardEvents = levelOneHazardEvents
        , activeHazards = []
        , pendingHazardAttacks = []
        , enemies = []
        , scheduledSpawnIndex = 0
        , levelElapsed = 0
        , backgroundOffset = 0
        , droppedItems = []
        , usedDropWindows = []
        , elixirsCollected = 0
        , gameStatus = MainMenu
        , worldRandomGen = generator
        , soundEvents = []
        }
