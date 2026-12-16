module Game.Enemies.Firebird
    ( FirebirdConfig(..)
    , defaultFirebirdConfig
    , firebirdCrossingConfig
    , firebirdCrossingReverseConfig
    , createFirebirdGroup
    , createFirebirdWithConfig
    ) where

import Game.EnemySystem.Types
import Game.Attacks.Types
import Game.Projectiles.Types

-- Настройки одного экземпляра Жар-птицы
data FirebirdConfig = FirebirdConfig
    { firebirdSpawnX :: Float
    , firebirdSpawnY :: Float
    , firebirdRoute :: [(Float, Float, Float)]
    , firebirdUseSemicircle :: Bool
    , firebirdMovementSpeed :: Float
    , firebirdHealth :: Int
    , firebirdBulletSize :: ProjectileSize
    , firebirdBulletSpeed :: Float
    , firebirdFirstShotDelay :: Float
    , firebirdShotInterval :: Float
    , firebirdWhipAngleStep :: Float
    , firebirdWhipMaxAngle :: Float
    , firebirdProjectileMotion :: ProjectileMotion
    }

-- Шаблон маршрута №1: фиксированный дугообразный пролет через верхнюю часть арены
defaultFirebirdConfig :: FirebirdConfig
defaultFirebirdConfig =
    FirebirdConfig
        { firebirdSpawnX = -280
        , firebirdSpawnY = 300
        , firebirdRoute = [(300, 300, 0)]
        , firebirdUseSemicircle = True
        , firebirdMovementSpeed = 300
        , firebirdHealth = 2
        , firebirdBulletSize = MediumSmall
        , firebirdBulletSpeed = 300
        , firebirdFirstShotDelay = 0.5
        , firebirdShotInterval = 0.25
        , firebirdWhipAngleStep = 0.05
        , firebirdWhipMaxAngle = 0.25
        , firebirdProjectileMotion =
            ProfiledMotion
                { motionInitialSpeed = 250
                , motionPhases =
                    [ ProjectileMotionPhase
                        { motionPhaseTrigger = AtTime 0.6
                        , motionPhaseTargetSpeed = 200
                        , motionPhaseTransition = 0.5
                        , motionPhaseInterpolation = Smooth
                        }
                    , ProjectileMotionPhase
                        { motionPhaseTrigger = AtTime 1.2
                        , motionPhaseTargetSpeed = 125
                        , motionPhaseTransition = 0.6
                        , motionPhaseInterpolation = Smooth
                        }
                    ]
                , motionElapsedTime = 0
                }
        }

-- Маршрут №1: слева направо по фиксированной дуге в верхней четверти арены
firebirdCrossingConfig :: FirebirdConfig
firebirdCrossingConfig = defaultFirebirdConfig

-- Тот же маршрут в обратном направлении: справа налево
firebirdCrossingReverseConfig :: FirebirdConfig
firebirdCrossingReverseConfig =
    defaultFirebirdConfig
        { firebirdSpawnX = 280
        , firebirdRoute = [(-300, 300, 0)]
        }

-- Фиксированная дуга окружностис с небольшим изгибом для пролета в верхней части арены
-- Радиус намеренно не вынесен в настройки: форма траектории единая
arcWaypoints
    :: Float -> Float -> Float -> Float -> Float
    -> [(Float, Float, Float)]
arcWaypoints startX startY endX endY direction =
    let
        dx = endX - startX
        dy = endY - startY
        distance = sqrt (dx * dx + dy * dy)
        halfChord = distance / 2
        radius = max (halfChord + 0.001) 400
        tangentX = if distance == 0 then 1 else dx / distance
        tangentY = if distance == 0 then 0 else dy / distance
        normalX = negate tangentY
        normalY = tangentX
        middleX = (startX + endX) / 2
        middleY = (startY + endY) / 2
        centerRoot =
            sqrt (max 0 (radius * radius - halfChord * halfChord))
        side = if direction < 0 then -1 else 1

        point index =
            let
                t = fromIntegral index / 40
                along = negate halfChord + distance * t
                root = sqrt (max 0 (radius * radius - along * along))
                -- Устойчивая форма разности корней, не теряет точность
                -- при очень большом радиусе (почти прямая линия).
                height =
                    if radius > 10000000
                        then 0
                        else
                            (halfChord * halfChord - along * along)
                                / max 0.000001 (root + centerRoot)
                offset = side * height
            in
                ( middleX + tangentX * along + normalX * offset
                , middleY + tangentY * along + normalY * offset
                , 0
                )
    in
        if distance < 0.001
            then [(endX, endY, 0)]
            else [point index | index <- [1 .. 40 :: Int]]

-- Группа птиц с независимыми настройками каждого экземпляра.
-- Следующая птица стартует через interval секунд после предыдущей.
-- При interval, равном паузе на огневой точке, заходы синхронизируются:
-- следующая прибывает к огневой точке, когда предыдущая уходит
createFirebirdGroup :: [FirebirdConfig] -> Float -> [Enemy]
createFirebirdGroup configs interval =
    [ let
        bird = createFirebirdWithConfig config
        delay = fromIntegral index * max 0 interval
      in
        bird
            { enemyMovement =
                FirebirdScheduled delay (enemyMovement bird)
            }
    | (index, config) <- zip [0 :: Int ..] configs
    ]

-- Создание одного экземпляра с индивидуальными параметрами
createFirebirdWithConfig :: FirebirdConfig -> Enemy
createFirebirdWithConfig config =
    let
        health = max 1 (firebirdHealth config)
        rawRoute = firebirdRoute config
        route =
            case rawRoute of
                [] -> []
                (endX, endY, pause) : rest
                    | firebirdUseSemicircle config ->
                        let
                            arcPoints =
                                arcWaypoints
                                    (firebirdSpawnX config)
                                    (firebirdSpawnY config)
                                    endX endY
                                    (if endX >= firebirdSpawnX config then -1 else 1)
                        in
                            init arcPoints
                                ++ [(endX, endY, pause)]
                                ++ rest
                    | otherwise -> rawRoute
        attackSpeed = max 1 (firebirdBulletSpeed config)
        speed = max 1 (firebirdMovementSpeed config)
        initialShotDelay =
            case (firebirdUseSemicircle config, rawRoute) of
                (False, (firstX, firstY, _) : _) ->
                    let
                        dx = firstX - firebirdSpawnX config
                        dy = firstY - firebirdSpawnY config
                        travelTime = sqrt (dx * dx + dy * dy) / speed
                    in
                        travelTime + max 0 (firebirdFirstShotDelay config)
                _ -> max 0 (firebirdFirstShotDelay config)
    in
        Enemy
            { enemyX = firebirdSpawnX config
            , enemyY = firebirdSpawnY config
            , enemyHP = health
            , enemyMaxHP = health
            , enemyKind = Firebird
            , enemyMovement =
                WaypointMovement
                    route
                    speed
                    0
                    0
            , enemyPathProgress = 0
            , enemyPathDirection = 1
            , enemyPathSpeed = 0
            , enemyVerticalOffset = 0
            , enemyAttackPattern =
                WithProjectileMotion
                    (firebirdProjectileMotion config)
                    (WhipPattern
                        { whipAngleStep = firebirdWhipAngleStep config
                        , whipMaxAngle = firebirdWhipMaxAngle config
                        , whipSpeed = attackSpeed
                        , whipSize = firebirdBulletSize config
                        }
                    )
            , enemyShotCooldown = initialShotDelay
            , enemyShotInterval = max 0.01 (firebirdShotInterval config)
            , enemyBurstRemaining = 0
            , enemyBurstCooldown = 0
            , enemyBurstDirectionX = 0
            , enemyBurstDirectionY = -1
            , enemySpiralRemaining = 1
            , enemySpiralAngle = 0
            , enemySprayRemaining = 0
            , enemySprayCooldown = 0
            , enemySprayDirection = 0
            , enemyDeathTimer = 0
            , enemyAttackAnimationTimer = 0
            }
