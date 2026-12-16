module Game.World
    ( GameStatus(..)
    , Enemy(..)
    , World(..)
    , SoundEvent(..)
    , module Game.Combat.Types
    , module Game.Projectiles.Types
    , module Game.Lasers.Types
    , module Game.Attacks.Types
    , module Game.Items.Types
    , module Game.Player.Types
    , module Game.Hazards.Types
    ) where

import Game.Combat.Types
import Game.Projectiles.Types
import Game.Lasers.Types
import Game.Attacks.Types
import Game.Items.Types
import Game.Player.Types
import Game.EnemySystem.Types (Enemy(..))
import Graphics.Gloss.Interface.Pure.Game
import System.Random (StdGen)
import Game.Hazards.Types

data GameStatus = MainMenu | Playing | Victory | GameOver
    deriving (Eq)

data SoundEvent
    = PlayerShotSound
    | EnemyAttackSound
    | EnemyDeathSound
    | VodkaPickupSound
    deriving (Eq, Show)

data World = World
    { player :: Player
    , pressedKeys :: [Key]
    , projectiles :: [Projectile]
    , pendingProjectileWaves :: [[Projectile]]
    , lasers :: [Laser]
    , pendingHazardEvents :: [HazardEvent]
    , activeHazards :: [Hazard]
    , pendingHazardAttacks :: [HazardAttackEvent]
    , enemies :: [Enemy]
    , scheduledSpawnIndex :: Int
    , levelElapsed :: Float
    , backgroundOffset :: Float
    , droppedItems :: [Item]
    , usedDropWindows :: [DropWindow]
    , elixirsCollected :: Int
    , gameStatus :: GameStatus
    , worldRandomGen :: StdGen
    , soundEvents :: [SoundEvent]
    }
