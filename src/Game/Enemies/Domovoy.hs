module Game.Enemies.Domovoy
    ( DomovoyConfig(..)
    , defaultDomovoyConfig
    , createDomovoy
    ) where

import Game.EnemySystem.Types
import Game.Attacks.Types
import Game.Projectiles.Types

-- Все параметры вращающихся залпов и положение Домового настраиваются отдельно
data DomovoyConfig = DomovoyConfig
    { domovoySpawnX :: Float
    , domovoySpawnY :: Float
    , domovoyX :: Float
    , domovoyY :: Float
    , domovoyMovementSpeed :: Float
    , domovoyHealth :: Int
    , domovoyBulletCount :: Int
    , domovoyBulletSpeed :: Float
    , domovoyBulletSize :: ProjectileSize
    , domovoyInitialAngle :: Float
    , domovoyDirection :: Float
    , domovoyFinalBulletSpeed :: Float
    , domovoySlowdownStart :: Float
    , domovoySlowdownDuration :: Float
    , domovoyBurstCount :: Int
    , domovoyBurstInterval :: Float
    , domovoyRotationStep :: Float
    , domovoyAttackCooldown :: Float
    }

defaultDomovoyConfig :: DomovoyConfig
defaultDomovoyConfig =
    DomovoyConfig
        { domovoySpawnX = 0
        , domovoySpawnY = 380
        , domovoyX = 0
        , domovoyY = 245
        , domovoyMovementSpeed = 125
        , domovoyHealth = 5
        , domovoyBulletCount = 16
        , domovoyBulletSpeed = 450
        , domovoyBulletSize = Medium
        , domovoyInitialAngle = negate (pi / 4)
        , domovoyDirection = 1
        , domovoyFinalBulletSpeed = 125
        , domovoySlowdownStart = 0.25
        , domovoySlowdownDuration = 0.7
        , domovoyBurstCount = 4
        , domovoyBurstInterval = 0.25
        , domovoyRotationStep = pi / 12
        , domovoyAttackCooldown = 4.0
        }

-- Профиль скорости отдельной последовательности Домового
domovoyBulletMotion :: DomovoyConfig -> Float -> Float -> ProjectileMotion
domovoyBulletMotion config initialSpeed finalSpeed =
    ProfiledMotion
        { motionInitialSpeed = initialSpeed
        , motionPhases =
            [ ProjectileMotionPhase
                { motionPhaseTrigger = AtTime (max 0 (domovoySlowdownStart config))
                , motionPhaseTargetSpeed = finalSpeed
                , motionPhaseTransition = max 0 (domovoySlowdownDuration config)
                , motionPhaseInterpolation = Smooth
                }
            ]
        , motionElapsedTime = 0
        }

createDomovoy :: DomovoyConfig -> Enemy
createDomovoy config =
    let
        health = max 1 (domovoyHealth config)
    in
        Enemy
            { enemyX = domovoySpawnX config
            , enemyY = domovoySpawnY config
            , enemyHP = health
            , enemyMaxHP = health
            , enemyKind = Domovoy
            , enemyMovement =
                MoveToPosition
                    (domovoyX config)
                    (domovoyY config)
                    (max 1 (domovoyMovementSpeed config))
            , enemyPathProgress = 0
            , enemyPathDirection = 1
            , enemyPathSpeed = 0
            , enemyVerticalOffset = 0
            , enemyAttackPattern =
                SpinPattern
                    { spinCount =
                        if domovoyBulletCount config <= 8 then 8 else 16
                    , spinSpeed = max 1 (domovoyBulletSpeed config)
                    , spinSize = domovoyBulletSize config
                    , spinInitialAngle = domovoyInitialAngle config
                    , spinDirection =
                        if domovoyDirection config < 0 then -1 else 1
                    , spinMotion =
                        domovoyBulletMotion config
                            (max 1 (domovoyBulletSpeed config))
                            (max 1 (domovoyFinalBulletSpeed config))
                    , spinBurstCount =
                        max 1 (domovoyBurstCount config)
                    , spinBurstInterval =
                        max 0 (domovoyBurstInterval config)
                    , spinRotationStep = domovoyRotationStep config
                    }
            , enemyShotCooldown = 0.35
            , enemyShotInterval = max 0.1 (domovoyAttackCooldown config)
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
