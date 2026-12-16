module Game.Enemies.Kikimora
    ( KikimoraConfig(..)
    , defaultKikimoraConfig
    , createKikimoraGroupWithConfig
    ) where

import Game.EnemySystem.Types
import Game.Attacks.Types
import Game.Projectiles.Types

-- Все координаты точек задаются для центральной линии строя.
-- Левая и правая группы автоматически зеркалятся по горизонтали
data KikimoraConfig = KikimoraConfig
    { kikimoraGroupSize :: Int
    , kikimoraHealth :: Int
    , kikimoraMovementSpeed :: Float
    , kikimoraBulletCount :: Int
    , kikimoraBulletSpeed :: Float
    , kikimoraBulletSize :: ProjectileSize
    , kikimoraStopDuration :: Float
    , kikimoraFormationSpacing :: Float
    , kikimoraSpawnY :: Float
    , kikimoraFirstStopX :: Float
    , kikimoraFirstStopY :: Float
    , kikimoraSecondStopX :: Float
    , kikimoraSecondStopY :: Float
    }

defaultKikimoraConfig :: KikimoraConfig
defaultKikimoraConfig =
    KikimoraConfig
        { kikimoraGroupSize = 4
        , kikimoraHealth = 2
        , kikimoraMovementSpeed = 225
        , kikimoraBulletCount = 16
        , kikimoraBulletSpeed = 175
        , kikimoraBulletSize = MediumSmall
        , kikimoraStopDuration = 1.2
        , kikimoraFormationSpacing = 100
        , kikimoraSpawnY = 390
        , kikimoraFirstStopX = 170
        , kikimoraFirstStopY = 0
        , kikimoraSecondStopX = 170
        , kikimoraSecondStopY = 120
        }

-- Поддерживаются группы из 2, 4, 6 или 8 существ: одинаковое количество слева и справа
createKikimoraGroupWithConfig :: KikimoraConfig -> [Enemy]
createKikimoraGroupWithConfig config =
    concatMap createSide [-1, 1]
    where
        totalCount = normalizeGroupSize (kikimoraGroupSize config)
        perSide = totalCount `div` 2

        createSide side =
            [ createKikimora config side offsetX offsetY
            | (offsetX, offsetY) <- formationOffsets config perSide
            ]

        normalizeGroupSize requested
            | requested <= 2 = 2
            | requested <= 4 = 4
            | requested <= 6 = 6
            | otherwise = 8

-- Для 2 на стороне - вертикальная пара.
-- Третья занимает левую диагональ между ними, четвертая - правую, образуя ромб
formationOffsets :: KikimoraConfig -> Int -> [(Float, Float)]
formationOffsets config count =
    let
        spacing = max 50 (kikimoraFormationSpacing config)
        halfSpacing = spacing / 2
    in
        case count of
            1 ->
                [(0, 0)]

            2 ->
                [ (0, 0)
                , (0, spacing)
                ]

            3 ->
                [ (0, 0)
                , (0, spacing)
                , (-halfSpacing, halfSpacing)
                ]

            _ ->
                [ (0, 0)
                , (0, spacing)
                , (-halfSpacing, halfSpacing)
                , (halfSpacing, halfSpacing)
                ]

createKikimora :: KikimoraConfig -> Float -> Float -> Float -> Enemy
createKikimora config side offsetX offsetY =
    let
        spawnX =
            side * (kikimoraFirstStopX config + offsetX)

        firstStopX =
            side * (kikimoraFirstStopX config + offsetX)

        secondStopX =
            side * (kikimoraSecondStopX config + offsetX)

        spawnY =
            kikimoraSpawnY config + offsetY

        firstStopY =
            kikimoraFirstStopY config + offsetY

        secondStopY =
            kikimoraSecondStopY config + offsetY

        stopDuration =
            max 0 (kikimoraStopDuration config)

        route =
            [ (firstStopX, firstStopY, stopDuration)
            , (secondStopX, secondStopY, stopDuration)
            , (secondStopX, -500 + offsetY, 0)
            ]

        health =
            max 1 (kikimoraHealth config)

    in
        Enemy
            { enemyX = spawnX
            , enemyY = spawnY
            , enemyHP = health
            , enemyMaxHP = health
            , enemyKind = Kikimora
            , enemyMovement =
                WaypointMovement
                    route
                    (max 1 (kikimoraMovementSpeed config))
                    0
                    0
            , enemyPathProgress = 0
            , enemyPathDirection = 1
            , enemyPathSpeed = 0
            , enemyVerticalOffset = 0
            , enemyAttackPattern =
                ConfiguredCircularPattern
                    { configuredCircularCount =
                        max 1 (kikimoraBulletCount config)
                    , configuredCircularSpeed =
                        max 1 (kikimoraBulletSpeed config)
                    , configuredCircularSize =
                        kikimoraBulletSize config
                    }
            , enemyShotCooldown = 0.35
            , enemyShotInterval = 1.5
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
