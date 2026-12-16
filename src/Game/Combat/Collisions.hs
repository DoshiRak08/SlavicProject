
module Game.Combat.Collisions
    ( projectileHitsEnemy
    , projectileHitsPlayer
    , laserHitsPlayer
    , enemyBodyHitsPlayer
    , hazardBodyHitsPlayer
    ) where

import Game.World
import Game.EnemySystem.Types (EnemyKind(..), EnemyMovement(..))
import Game.Combat.Lasers
    ( laserIsActive
    , currentLaserAngle
    , currentLaserLength
    )


distanceSquared :: Float -> Float -> Float -> Float -> Float
distanceSquared x1 y1 x2 y2 =
    (x1 - x2) ^ (2 :: Int) + (y1 - y2) ^ (2 :: Int)

playerHitboxRadius :: Float
playerHitboxRadius = 3.5

enemyHitboxRadius :: Enemy -> Float
enemyHitboxRadius enemy =
    case enemyKind enemy of
        Leshachok     -> 15
        Kikimora      -> 15
        Firebird      -> 10
        Domovoy       -> 20
        Upyr          -> 21

laserHitboxStartOffset :: Float
laserHitboxStartOffset = 25

-- Попадание снаряда игрока во врага
projectileHitsEnemy :: Projectile -> Enemy -> Bool
projectileHitsEnemy projectile enemy =
    projectileOwner projectile == PlayerProjectile
        && enemyHP enemy > 0
        && not (isScheduled (enemyMovement enemy))
        && hitsEnemyShape projectile enemy

-- Для Упыря: широкий эллипс по силуэту крыльев пнг
hitsEnemyShape :: Projectile -> Enemy -> Bool
hitsEnemyShape projectile enemy
    | enemyKind enemy == Upyr =
        let
            dx = abs (projectileX projectile - enemyX enemy)
            dy = abs (projectileY projectile - enemyY enemy)
            radius = projectileRadius projectile
            horizontalRadius = 44 + radius
            verticalRadius = 21 + radius
        in
            (dx / horizontalRadius) ^ (2 :: Int)
                + (dy / verticalRadius) ^ (2 :: Int) <= 1
    | otherwise =
        distanceSquared
            (projectileX projectile)
            (projectileY projectile)
            (enemyX enemy)
            (enemyY enemy)
            <= (enemyHitboxRadius enemy + projectileRadius projectile) ^ (2 :: Int)

-- Столкновение живого противника с игроком
enemyBodyHitsPlayer :: Float -> Float -> Enemy -> Bool
enemyBodyHitsPlayer px py enemy =
    enemyHP enemy > 0
        && not (isScheduled (enemyMovement enemy))
        && distanceSquared px py (enemyX enemy) (enemyY enemy)
            <= (playerHitboxRadius + enemyHitboxRadius enemy) ^ (2 :: Int)

-- Небольшой круглый хитбокс внутри пнг тотема
hazardBodyHitsPlayer :: Float -> Float -> Hazard -> Bool
hazardBodyHitsPlayer px py hazard =
    distanceSquared px py (hazardX hazard) (hazardY hazard)
        <= (hazardHitboxRadius * spriteScale + playerHitboxRadius) ^ (2 :: Int)
    where
        appearanceProgress =
            min 1 (max 0 (hazardAge hazard / 0.9))

        appearanceEased =
            appearanceProgress * appearanceProgress
                * (3 - 2 * appearanceProgress)

        despawnProgress =
            case hazardDespawnElapsed hazard of
                Nothing -> 0
                Just value -> min 1 (max 0 (value / 0.7))

        despawnEased =
            despawnProgress * despawnProgress
                * (3 - 2 * despawnProgress)

        spriteScale =
            (0.02 + 0.98 * appearanceEased)
                * (1 - 0.98 * despawnEased)

        -- Радиус хитбокса тотема совпадает с внешней круглой аурой пнг тролл-лазера
        hazardHitboxRadius = 25

-- Попадание вражеского снаряда в игрока
projectileHitsPlayer :: Float -> Float -> Projectile -> Bool
projectileHitsPlayer playerX playerY projectile =
    projectileOwner projectile == EnemyProjectile
        && distanceSquared
            (projectileX projectile)
            (projectileY projectile)
            playerX
            playerY
            <= (playerHitboxRadius + projectileRadius projectile) ^ (2 :: Int)

-- Расстояние от игрока до рабочей части отрезка лазера
distanceToLaserSquared :: Float -> Float -> Laser -> Float
distanceToLaserSquared px py laser =
    let
        angle = currentLaserAngle laser

        originX = activeLaserX laser
        originY = activeLaserY laser

        beamLength = currentLaserLength laser

        offset = min laserHitboxStartOffset beamLength

        startX = originX + offset * cos angle
        startY = originY + offset * sin angle

        endX = originX + beamLength * cos angle
        endY = originY + beamLength * sin angle

        dx = endX - startX
        dy = endY - startY

        lengthSquared = dx * dx + dy * dy

        t =
            if lengthSquared == 0 then 0
            else max 0 $ min 1 $
                ((px - startX) * dx + (py - startY) * dy)
                    / lengthSquared

        closestX = startX + t * dx
        closestY = startY + t * dy

    in
        distanceSquared px py closestX closestY

-- Попадание активного лазера в игрока
laserHitsPlayer :: Float -> Float -> Laser -> Bool
laserHitsPlayer px py laser =
    laserIsActive laser
        && distanceToLaserSquared px py laser
            <= (playerHitboxRadius
                + activeLaserHitboxWidth laser / 2) ^ (2 :: Int)

-- Ожидающая птица еще не участвует в битве
isScheduled :: EnemyMovement -> Bool
isScheduled (FirebirdScheduled _ _) = True
isScheduled _ = False
