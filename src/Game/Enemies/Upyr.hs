module Game.Enemies.Upyr
    ( UpyrConfig(..)
    , defaultUpyrConfig
    , createUpyr
    ) where

import Game.EnemySystem.Types
import Game.Attacks.Types
import Game.Projectiles.Types

-- Все параметры Упыря и его разделения пуль настраиваются отдельно
data UpyrConfig = UpyrConfig
    { upyrSpawnX :: Float
    , upyrSpawnY :: Float
    , upyrX :: Float
    , upyrY :: Float
    , upyrMovementSpeed :: Float
    , upyrHealth :: Int
    , upyrInitialCount :: Int
    , upyrInitialSpeed :: Float
    , upyrInitialSize :: ProjectileSize
    , upyrSplitDelay :: Float
    , upyrChildSpread :: Float
    , upyrChildrenPerSplit :: Int
    , upyrMaxSplitGeneration :: Int
    , upyrInitialSpread :: Float
    , upyrChildSpeed :: Float
    , upyrChildSize :: ProjectileSize
    , upyrSlowdownStart :: Float
    , upyrSlowdownDuration :: Float
    , upyrFinalSpeed :: Float
    , upyrAttackCooldown :: Float
    }

defaultUpyrConfig :: UpyrConfig
defaultUpyrConfig =
    UpyrConfig
        { upyrSpawnX = 0
        , upyrSpawnY = 380
        , upyrX = 0
        , upyrY = 190
        , upyrMovementSpeed = 250
        , upyrHealth = 5
        , upyrInitialCount = 13
        , upyrInitialSpeed = 50
        , upyrInitialSize = Medium
        , upyrSplitDelay = 1.2
        , upyrChildSpread = pi 
        , upyrChildrenPerSplit = 2
        , upyrMaxSplitGeneration = 2
        , upyrInitialSpread = 2 * pi * 7 / 8
        , upyrChildSpeed = 50
        , upyrChildSize = Medium
        , upyrSlowdownStart = 0.5
        , upyrSlowdownDuration = 1.2
        , upyrFinalSpeed = 375
        , upyrAttackCooldown = 4
        }

upyrProjectileMotion :: UpyrConfig -> ProjectileMotion
upyrProjectileMotion config =
    ProfiledMotion
        { motionInitialSpeed = max 1 (upyrChildSpeed config)
        , motionPhases =
            [ ProjectileMotionPhase
                { motionPhaseTrigger = AtTime (max 0 (upyrSlowdownStart config))
                , motionPhaseTargetSpeed = max 1 (upyrFinalSpeed config)
                , motionPhaseTransition = max 0 (upyrSlowdownDuration config)
                , motionPhaseInterpolation = Smooth
                }
            ]
        , motionElapsedTime = 0
        }

createUpyr :: UpyrConfig -> Enemy
createUpyr config =
    let
        health = max 1 (upyrHealth config)
        childMotion = upyrProjectileMotion config
        splitConfig =
            SplitConfig
                { splitDelay = max 0.05 (upyrSplitDelay config)
                , splitChildren = max 1 (upyrChildrenPerSplit config)
                , splitSpreadAngle = upyrChildSpread config
                , splitChildSpeed = max 1 (upyrChildSpeed config)
                , splitChildSize = upyrChildSize config
                , splitMaxGeneration = max 0 (upyrMaxSplitGeneration config)
                , splitChildMotion = childMotion
                }
    in
        Enemy
            { enemyX = upyrSpawnX config
            , enemyY = upyrSpawnY config
            , enemyHP = health
            , enemyMaxHP = health
            , enemyKind = Upyr
            , enemyMovement =
                MoveToPosition
                    (upyrX config)
                    (upyrY config)
                    (max 1 (upyrMovementSpeed config))
            , enemyPathProgress = 0
            , enemyPathDirection = 1
            , enemyPathSpeed = 0
            , enemyVerticalOffset = 0
            , enemyAttackPattern =
                WithProjectileMotion
                    childMotion
                    (SplitPattern
                        { splitPatternCount = max 1 (upyrInitialCount config)
                        , splitPatternSpread = upyrInitialSpread config
                        , splitPatternSpeed = max 1 (upyrInitialSpeed config)
                        , splitPatternSize = upyrInitialSize config
                        , splitPatternConfig = splitConfig
                        }
                    )
            , enemyShotCooldown = 0.5
            , enemyShotInterval = max 0.1 (upyrAttackCooldown config)
            , enemyBurstRemaining = 0
            , enemyBurstCooldown = 0
            , enemyBurstDirectionX = 0
            , enemyBurstDirectionY = -1
            , enemySpiralRemaining = 0
            , enemySpiralAngle = 0
            , enemySprayRemaining = 0
            , enemySprayCooldown = 0
            , enemySprayDirection = 0
            , enemyDeathTimer = 0
            , enemyAttackAnimationTimer = 0
            }
