
module Game.Enemies.Leshachok
    ( LeshachokConfig(..)
    , leshachokConstantSpeedConfig
    , leshachokDistanceAccelerationConfig
    , leshachokTimeAccelerationConfig
    , createLeshachokWithConfig
    ) where

import Game.EnemySystem.Types
import Game.Attacks.Types (AttackPattern(..))
import Game.Projectiles.Types
    ( ProjectileSize(..)
    , ProjectileMotion(..)
    , MotionTrigger(..)
    , MotionInterpolation(..)
    , ProjectileMotionPhase(..)
    )

-- Все настраиваемые параметры Лешачка
data LeshachokConfig = LeshachokConfig
    { leshachokSpawnX :: Float
    , leshachokSpawnY :: Float
    , leshachokTargetX :: Float
    , leshachokTargetY :: Float
    , leshachokHealth :: Int
    , leshachokMovementSpeed :: Float
    , leshachokBulletSize :: ProjectileSize
    , leshachokBulletCount :: Int
    , leshachokBurstCount :: Int
    , leshachokBulletSpread :: Float
    , leshachokBulletSpeed :: Float
    , leshachokProjectileMotion :: ProjectileMotion
    , leshachokFirstShotDelay :: Float
    , leshachokAttackCooldown :: Float
    , leshachokBurstShotInterval :: Float
    }

-- ТИП 1: ПОСТОЯННАЯ СКОРОСТЬ ПУЛЬ
leshachokConstantSpeedConfig :: LeshachokConfig
leshachokConstantSpeedConfig =
    LeshachokConfig
        { leshachokSpawnX = 300
        , leshachokSpawnY = 390
        , leshachokTargetX = 150
        , leshachokTargetY = 250

        , leshachokHealth = 3
        , leshachokMovementSpeed = 300

        , leshachokBulletSize = MediumSmall
        , leshachokBulletCount = 3
        , leshachokBurstCount = 3
        , leshachokBulletSpread = pi / 6
        , leshachokBulletSpeed = 200
        , leshachokProjectileMotion = ConstantMotion

        , leshachokFirstShotDelay = 0.2
        , leshachokAttackCooldown = 1.5
        , leshachokBurstShotInterval = 0.3
        }

-- ТИП 2: ЗАМЕДЛЕНИЕ ПУЛИ ПОСЛЕ ПРОХОЖДЕНИЯ ДИСТАНЦИИ
leshachokDistanceAccelerationConfig :: LeshachokConfig
leshachokDistanceAccelerationConfig =
    LeshachokConfig
        { leshachokSpawnX = -300
        , leshachokSpawnY = 390
        , leshachokTargetX = -150
        , leshachokTargetY = 250

        , leshachokHealth = 3
        , leshachokMovementSpeed = 300

        , leshachokBulletSize = Medium
        , leshachokBulletCount = 5
        , leshachokBurstCount = 3
        , leshachokBulletSpread = pi / 4
        , leshachokBulletSpeed = 180

        , leshachokProjectileMotion =
            ProfiledMotion
                { motionInitialSpeed = 400
                , motionPhases =
                    [ ProjectileMotionPhase
                        { motionPhaseTrigger = AtDistance 140
                        , motionPhaseTargetSpeed = 150
                        , motionPhaseTransition = 100
                        , motionPhaseInterpolation = Smooth
                        }
                    ]
                , motionElapsedTime = 0
                }

        , leshachokFirstShotDelay = 0
        , leshachokAttackCooldown = 3
        , leshachokBurstShotInterval = 0.5
        }

-- ТИП 3: УСКОРЕНИЕ ПУЛИ ПОСЛЕ ПРОХОЖДЕНИЯ ВРЕМЕНИ
leshachokTimeAccelerationConfig :: LeshachokConfig
leshachokTimeAccelerationConfig =
    LeshachokConfig
        { leshachokSpawnX = 0
        , leshachokSpawnY = 390
        , leshachokTargetX = 0
        , leshachokTargetY = 250

        , leshachokHealth = 3
        , leshachokMovementSpeed = 300

        , leshachokBulletSize = Medium
        , leshachokBulletCount = 4
        , leshachokBurstCount = 4
        , leshachokBulletSpread = pi / 3
        , leshachokBulletSpeed = 90

        , leshachokProjectileMotion =
            ProfiledMotion
                { motionInitialSpeed = 100
                , motionPhases =
                    [ ProjectileMotionPhase
                        { motionPhaseTrigger = AtTime 1.2
                        , motionPhaseTargetSpeed = 225
                        , motionPhaseTransition = 0.8
                        , motionPhaseInterpolation = Smooth
                        }
                    ]
                , motionElapsedTime = 0
                }

        , leshachokFirstShotDelay = 0
        , leshachokAttackCooldown = 4
        , leshachokBurstShotInterval = 0.4
        }

-- Создание Лешачка с индивидуальными настройками
createLeshachokWithConfig :: LeshachokConfig -> Enemy
createLeshachokWithConfig config =
    Enemy
        { enemyX = leshachokSpawnX config
        , enemyY = leshachokSpawnY config
        , enemyHP = leshachokHealth config
        , enemyMaxHP = leshachokHealth config
        , enemyKind = Leshachok
        , enemyMovement =
            MoveToPosition
                (leshachokTargetX config)
                (leshachokTargetY config)
                (leshachokMovementSpeed config)
        , enemyPathProgress = 0
        , enemyPathDirection = 1
        , enemyPathSpeed = 0
        , enemyVerticalOffset = 0
        , enemyAttackPattern =
            WithProjectileMotion
                (leshachokProjectileMotion config)
                (FanPattern
                    { fanSize = leshachokBulletSize config
                    , fanCount = leshachokBulletCount config
                    , fanSpread = leshachokBulletSpread config
                    , fanSpeed = leshachokBulletSpeed config
                    , fanBurstCount = leshachokBurstCount config
                    , fanBurstInterval = leshachokBurstShotInterval config
                    }
                )
        , enemyShotCooldown = leshachokFirstShotDelay config
        , enemyShotInterval = leshachokAttackCooldown config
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
