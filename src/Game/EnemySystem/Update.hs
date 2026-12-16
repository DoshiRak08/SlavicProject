
module Game.EnemySystem.Update
    ( updateEnemies
    ) where

import Game.World
import Game.Combat.AttackPatterns (updateEnemyAttack)
import System.Random (StdGen)
import Data.List (mapAccumL)
import Game.EnemySystem.Types
    ( EnemyKind(..)
    , EnemyMovement(..)
    )

-- Обновление всех противников за текущий кадр
updateEnemies
    :: StdGen
    -> Float
    -> Float
    -> Float
    -> [Enemy]
    -> ([Enemy], [[Projectile]], [Laser], StdGen)

updateEnemies generator dt targetX targetY currentEnemies =
    let
        (newGenerator, enemyResults) =
            mapAccumL
                (\gen enemy ->
                    let
                        (updated, shots, beams, nextGen) =
                            updateEnemyAttack
                                gen dt targetX targetY enemy
                        skin = bulletSkinFor (enemyKind enemy)
                        styledShots =
                            map (\shot -> shot { projectileSkin = skin }) shots
                    in
                        (nextGen, (updated, styledShots, beams))
                )
                generator
                currentEnemies

        movedEnemies =
            [ enemy
            | (enemy, _, _) <- enemyResults
            , not
                ( enemyHP enemy > 0
                    && (
                        (enemyKind enemy == Kikimora
                            && enemyY enemy < -360)

                        || (enemyKind enemy == Firebird
                            && ( enemyX enemy < -290
                                || enemyX enemy > 290
                                || enemyY enemy < -390
                                || enemyY enemy > 390
                            ))

                        || (case enemyMovement enemy of
                                LeavingAfterAttack _ _ _ ->
                                    enemyX enemy < -290
                                        || enemyX enemy > 290
                                        || enemyY enemy < -390
                                        || enemyY enemy > 390

                                _ -> False
                            )
                    )
                )
            ]

        projectileWaves =
            [ shots
            | (_, shots, _) <- enemyResults
            , not (null shots)
            ]

        newLasers =
            concat [beams | (_, _, beams) <- enemyResults]

    in
        (movedEnemies, projectileWaves, newLasers, newGenerator)

-- Цвет пули определяется видом противника, который ее выпустил
bulletSkinFor :: EnemyKind -> ProjectileSkin
bulletSkinFor kind =
    case kind of
        Leshachok -> GreenBullet
        Kikimora -> PurpleBullet
        Firebird -> OrangeBullet
        Domovoy -> YellowBullet
        Upyr -> RedBullet
