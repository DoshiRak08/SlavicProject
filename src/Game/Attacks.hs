module Game.Attacks where

import Game.Attacks.Types
import Game.Projectiles.Types
import Game.Lasers.Types
import Game.Combat.Types

skinForOwner :: ProjectileOwner -> ProjectileSkin
skinForOwner owner =
    case owner of
        PlayerProjectile -> CharacterBullet
        EnemyProjectile -> RedBullet

-- Круговая атака
circularAttack
    :: Float -> Float -> Int -> Float -> ProjectileSize
    -> ProjectileOwner -> [Projectile]

circularAttack x y count speed size owner
    | count <= 0 = []
    | otherwise =
        [ Projectile
            { projectileX = x
            , projectileY = y
            , projectileVelocityX = speed * cos angle
            , projectileVelocityY = speed * sin angle
            , projectileSize = size
            , projectileOwner = owner
            , projectileSkin = skinForOwner owner
            , projectileDistanceTravelled = 0
            , projectileMotion = ConstantMotion
            , projectileSplitConfig = Nothing
            , projectileSplitTimer = 0
            , projectileGeneration = 0
            }
        | i <- [0 .. count - 1]
        , let angle =
                2 * pi * fromIntegral i / fromIntegral count
        ]

-- Веерная атака
fanAttack
    :: Float -> Float -> Float -> Float -> Int
    -> Float -> Float -> ProjectileSize -> ProjectileOwner
    -> [Projectile]

fanAttack x y targetX targetY count spread speed size owner
    | count <= 0 = []
    | otherwise =
        [ Projectile
            { projectileX = x
            , projectileY = y
            , projectileVelocityX = speed * cos angle
            , projectileVelocityY = speed * sin angle
            , projectileSize = size
            , projectileOwner = owner
            , projectileSkin = skinForOwner owner
            , projectileDistanceTravelled = 0
            , projectileMotion = ConstantMotion
            , projectileSplitConfig = Nothing
            , projectileSplitTimer = 0
            , projectileGeneration = 0
            }
        | i <- [0 .. count - 1]
        , let offset =
                if count == 1 then 0
                else
                    fromIntegral i / fromIntegral (count - 1) - 0.5
        , let angle = baseAngle + offset * spread
        ]
    where
        baseAngle = atan2 (targetY - y) (targetX - x)

-- Одна пулька, направленная по заданному вектору
beadAttack
    :: Float -> Float
    -> Float -> Float
    -> Float -> ProjectileSize
    -> ProjectileMotion
    -> ProjectileOwner
    -> Projectile

beadAttack x y dirX dirY speed size motion owner =
    Projectile
        { projectileX = x
        , projectileY = y
        , projectileVelocityX = dirX * speed
        , projectileVelocityY = dirY * speed
        , projectileSize = size
        , projectileOwner = owner
        , projectileSkin = skinForOwner owner
        , projectileDistanceTravelled = 0
        , projectileMotion = motion
        , projectileSplitConfig = Nothing
        , projectileSplitTimer = 0
        , projectileGeneration = 0
        }

-- Одна пуля спиральной атаки
spiralAttack
    :: Float -> Float -> Float
    -> Float -> ProjectileSize
    -> ProjectileOwner
    -> Projectile

spiralAttack x y angle speed size owner =
    Projectile
        { projectileX = x
        , projectileY = y
        , projectileVelocityX = speed * cos angle
        , projectileVelocityY = speed * sin angle
        , projectileSize = size
        , projectileOwner = owner
        , projectileSkin = skinForOwner owner
        , projectileDistanceTravelled = 0
        , projectileMotion = ConstantMotion
        , projectileSplitConfig = Nothing
        , projectileSplitTimer = 0
        , projectileGeneration = 0
        }

-- Создание залпа из нескольких лазеров
createLaserVolley :: Float -> Float -> AttackPattern -> [Laser]
createLaserVolley x y pattern =
    case pattern of
        config@LaserPattern {} ->
            let
                count = max 0 (patternLaserCount config)

                fullCircle =
                    patternLaserSpread config >= 6.0

                makeLaser i =
                    let
                        startAngle =
                            if fullCircle
                                then
                                    patternLaserDirectionAngle config
                                        + 2 * pi * fromIntegral i
                                            / fromIntegral (max 1 count)
                                else
                                    patternLaserDirectionAngle config
                                        - patternLaserSpread config / 2
                                        + patternLaserSpread config
                                            * fromIntegral i
                                            / fromIntegral (max 1 (count - 1))

                        endAngle =
                            case patternLaserMode config of
                                StraightLaser -> startAngle
                                SweepingLaser ->
                                    startAngle
                                        + patternLaserSweepAngle config

                    in
                        Laser
                            { activeLaserX = x
                            , activeLaserY = y
                            , activeLaserStartAngle = startAngle
                            , activeLaserEndAngle = endAngle
                            , activeLaserLength = patternLaserLength config
                            , activeLaserVisualWidth = patternLaserVisualWidth config
                            , activeLaserHitboxWidth = patternLaserHitboxWidth config
                            , activeLaserElapsed = 0
                            , activeLaserDelay = patternLaserDelay config
                            , activeLaserExpansionSpeed =
                                patternLaserExpansionSpeed config
                            , activeLaserDuration = patternLaserDuration config
                            , activeLaserSweepDuration =
                                case patternLaserMode config of
                                    StraightLaser -> 0
                                    SweepingLaser -> patternLaserSweepDuration config
                            , activeLaserFadeDuration = patternLaserFadeDuration config
                            , activeLaserColor = patternLaserColor config
                            , activeLaserRotationPhases = []
                            }

            in
                [makeLaser i | i <- [0 .. count - 1]]

        _ -> []

