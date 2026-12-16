
module Game.Combat.Resolution
    ( resolveCombat
    ) where

import Game.World
import Game.Combat.Collisions
import Game.EnemySystem.Lifecycle (markEnemyDeaths)

-- Разрешение столкновений и определение новых смертей
resolveCombat
    :: Float
    -> Float
    -> Bool
    -> [Projectile]
    -> [Enemy]
    -> [Laser]
    -> [Hazard]
    -> ([Projectile], [Enemy], [Enemy], Bool)

resolveCombat playerPosX playerPosY playerIsInvulnerable
    allProjectiles currentEnemies currentLasers currentHazards =
    let
        projectileHitsAnyEnemy projectile =
            any
                (\enemy ->
                    enemyHP enemy > 0
                        && projectileHitsEnemy projectile enemy
                )
                currentEnemies

        damageEnemy enemy
            | enemyHP enemy <= 0 = enemy
            | otherwise =
                enemy
                    { enemyHP =
                        max 0
                            (enemyHP enemy
                                - length
                                    [ projectile
                                    | projectile <- allProjectiles
                                    , projectileHitsEnemy projectile enemy
                                    ])
                    }

        damagedEnemies =
            map damageEnemy currentEnemies

        (markedEnemies, deathEvents) =
            markEnemyDeaths currentEnemies damagedEnemies

        afterEnemyHits =
            filter
                (not . projectileHitsAnyEnemy)
                allProjectiles

        projectileHitsPlayerAtPlayer projectile =
            projectileHitsPlayer playerPosX playerPosY projectile

        playerWasHit =
            not playerIsInvulnerable
                && (any projectileHitsPlayerAtPlayer afterEnemyHits
                    || any
                        (laserHitsPlayer playerPosX playerPosY)
                        currentLasers
                    || any
                        (enemyBodyHitsPlayer playerPosX playerPosY)
                        currentEnemies
                    || any
                        (hazardBodyHitsPlayer playerPosX playerPosY)
                        currentHazards)

        remainingProjectiles
            | playerIsInvulnerable = afterEnemyHits
            | otherwise =
                filter
                    (not . projectileHitsPlayerAtPlayer)
                    afterEnemyHits

    in
        (remainingProjectiles, markedEnemies, deathEvents, playerWasHit)
