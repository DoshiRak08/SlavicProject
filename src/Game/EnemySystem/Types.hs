
module Game.EnemySystem.Types
    ( EnemyKind(..)
    , EnemyMovement(..)
    , Enemy(..)
    ) where

import Game.Attacks.Types

-- Тип противника
data EnemyKind
    = Leshachok
    | Kikimora
    | Firebird
    | Domovoy
    | Upyr
    deriving (Eq)

-- Состояние движения противника
data EnemyMovement
    = Stationary
    | HorizontalPatrol
    | WPathMovement
    | MoveToPosition
        { movementTargetX :: Float
        , movementTargetY :: Float
        , movementSpeed :: Float
        }
    | ApproachAttackLeave
        Float -- X точки подлёта
        Float -- Y точки подлёта
        Float -- Скорость подлёта
        Float -- X точки ухода
        Float -- Y точки ухода
        Float -- Скорость ухода
    | WaitForAttackThenLeave
        Float -- X точки ухода
        Float -- Y точки ухода
        Float -- Скорость ухода
    | LeavingAfterAttack
        Float -- X точки ухода
        Float -- Y точки ухода
        Float -- Скорость ухода
    | WaypointMovement
        [(Float, Float, Float)]
        Float
        Int
        Float
    | FirebirdScheduled Float EnemyMovement
    deriving (Eq)

-- Состояние противника
data Enemy = Enemy
    { enemyKind :: EnemyKind
    , enemyMovement :: EnemyMovement
    , enemyX :: Float
    , enemyY :: Float
    , enemyHP :: Int
    , enemyMaxHP :: Int
    , enemyPathProgress :: Float
    , enemyPathDirection :: Float
    , enemyPathSpeed :: Float
    , enemyVerticalOffset :: Float
    , enemyAttackPattern :: AttackPattern
    , enemyShotCooldown :: Float
    , enemyShotInterval :: Float
    , enemyBurstRemaining :: Int
    , enemyBurstCooldown :: Float
    , enemyBurstDirectionX :: Float
    , enemyBurstDirectionY :: Float
    , enemySpiralRemaining :: Int
    , enemySpiralAngle :: Float
    , enemySprayRemaining :: Int
    , enemySprayCooldown :: Float
    , enemySprayDirection :: Float
    , enemyDeathTimer :: Float
    , enemyAttackAnimationTimer :: Float
    }
