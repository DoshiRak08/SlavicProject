
module Game.EnemySystem.Lifecycle
    ( enemyDeathAnimationDuration
    , markEnemyDeaths
    , advanceEnemyDeaths
    ) where

import Game.EnemySystem.Types

-- Длительность анимации смерти
enemyDeathAnimationDuration :: Float
enemyDeathAnimationDuration = 0.65 / 1.5

-- Отмечаем противников, которые только что погибли
markEnemyDeaths
    :: [Enemy]
    -> [Enemy]
    -> ([Enemy], [Enemy])

markEnemyDeaths previousEnemies updatedEnemies =
    let
        markedEnemies =
            zipWith markDeath previousEnemies updatedEnemies

        deathEvents =
            [ updated
            | (previous, updated) <-
                zip previousEnemies markedEnemies
            , enemyHP previous > 0
            , enemyHP updated <= 0
            ]

    in
        (markedEnemies, deathEvents)

    where
        markDeath previous updated
            | enemyHP previous > 0 && enemyHP updated <= 0 =
                updated
                    { enemyDeathTimer =
                        enemyDeathAnimationDuration
                    }

            | otherwise = updated

-- Продвигаем анимацию смерти и удаляем завершивших ее противников
advanceEnemyDeaths :: Float -> [Enemy] -> [Enemy]
advanceEnemyDeaths dt = foldr advance []
    where
        advance enemy remaining
            | enemyHP enemy > 0 =
                enemy : remaining

            | otherwise =
                let
                    timer =
                        max 0 (enemyDeathTimer enemy - dt)
                in
                    if timer <= 0
                        then remaining
                        else
                            enemy
                                { enemyDeathTimer = timer
                                } : remaining
