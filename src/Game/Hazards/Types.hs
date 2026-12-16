
module Game.Hazards.Types
    ( GridCell(..)
    , ArenaPosition(..)
    , PathWaypoint(..)
    , HazardTrigger(..)
    , HazardAttack(..)
    , HazardAction(..)
    , HazardEvent(..)
    , Hazard(..)
    , HazardAttackEvent(..)
    ) where

import Game.Arena.Types
import Game.Attacks.Types
import Game.Lasers.Types

-- Условия запуска сценария
data HazardTrigger
    = AtLevelTime Float
    | AfterWave Int
    deriving (Eq, Show)

-- Варианты атак тотема
data HazardAttack
    = ProjectileAttack AttackPattern
    | LaserAttack AttackPattern [LaserRotationPhase]
    deriving (Eq)

-- Последовательность действий тотема
data HazardAction
    = Wait Float
    | PerformAttack HazardAttack
    | Despawn
    deriving (Eq)

-- Запланированное появление тотема
data HazardEvent = HazardEvent
    { hazardEventId :: Int
    , hazardTrigger :: HazardTrigger
    , hazardPosition :: ArenaPosition
    , hazardScript :: [HazardAction]
    }
    deriving (Eq)

-- Активный тотемм на арене
data Hazard = Hazard
    { hazardId :: Int
    , hazardX :: Float
    , hazardY :: Float
    , hazardActions :: [HazardAction]
    , hazardActionElapsed :: Float
    , hazardAge :: Float
    , hazardDespawnElapsed :: Maybe Float
    }
    deriving (Eq)

-- Запрос на выполнение атаки от тотема
data HazardAttackEvent = HazardAttackEvent
    { attackEventHazardId :: Int
    , attackEventX :: Float
    , attackEventY :: Float
    , attackEventAttack :: HazardAttack
    }
    deriving (Eq)
