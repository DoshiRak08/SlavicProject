module Game.Update (updateWorld) where

import Game.Player.Types
import Game.Player.Movement (updatePlayerMovement)
import Game.Player.Health (updatePlayerHealth)
import Game.Player.Weapon (updatePlayerWeapon)
import Game.World
import Game.Combat.Resolution (resolveCombat)
import Game.Combat.Lasers
import Game.Combat.Projectiles
    ( updateProjectileAndSplit
    , releaseProjectileWaves
    )
import Game.EnemySystem.Update (updateEnemies)
import Game.EnemySystem.Types (EnemyKind(..))
import Game.Hazards.Update
    ( updateHazardScheduler
    , updateHazardScripts
    )
import Game.EnemySystem.Lifecycle (advanceEnemyDeaths)
import Game.Items.Drops (rollEnemyDrops)
import Game.Items.Pickup (updateItems, collectItems)
import Game.Hazards.Attacks (dispatchHazardAttacks)
import Game.EnemySystem.LevelOneSchedule
    ( levelOneSchedule
    , spawnEventsDue
    )

import Game.Background
    ( levelOneBackgroundScrollDistance
    , levelOneBackgroundScrollSpeed
    )

updateWorld :: Float -> World -> World
updateWorld dt world
    | gameStatus world /= Playing = world
    | otherwise =
        let
            safeDt = max 0 dt
            newLevelElapsed =
                levelElapsed world + safeDt

            enemiesForUpdate =
                enemies world

            (remainingHazardEvents, newHazards) =
                updateHazardScheduler
                    newLevelElapsed
                    (pendingHazardEvents world)

            (updatedHazards, newHazardAttacks) =
                updateHazardScripts
                    safeDt
                    (activeHazards world ++ newHazards)

            allHazardAttacks =
                pendingHazardAttacks world ++ newHazardAttacks

            movedPlayer =
                updatePlayerMovement
                    safeDt
                    (pressedKeys world)
                    (player world)

            (armedPlayer, playerShots) =
                updatePlayerWeapon
                    safeDt
                    (pressedKeys world)
                    movedPlayer

            playerPositionNow =
                playerPosition armedPlayer

            newX = playerX playerPositionNow
            newY = playerY playerPositionNow

            playerIsInvulnerable =
                playerInvulnerability (playerHealth armedPlayer) > 0

            projectileUpdates =
                map (updateProjectileAndSplit safeDt) (projectiles world)

            movedProjectiles =
                concatMap fst projectileUpdates

            splitProjectileWaves =
                concatMap snd projectileUpdates

            movedLasers =
                [ moved
                | laser <- lasers world
                , let moved = updateLaser safeDt laser
                , laserIsAlive moved
                ]

            (movedEnemies, enemyProjectileWaves, newLasers, newGenerator) =
                updateEnemies
                    (worldRandomGen world)
                    safeDt
                    newX
                    newY
                    enemiesForUpdate

            (hazardProjectileWaves, hazardLasers, hazardGenerator) =
                dispatchHazardAttacks
                    newGenerator
                    newX
                    newY
                    allHazardAttacks

            enemiesAfterDeathUpdate =
                advanceEnemyDeaths safeDt movedEnemies

            allLasers =
                movedLasers ++ newLasers ++ hazardLasers

            newProjectileWaves =
                splitProjectileWaves
                    ++ enemyProjectileWaves
                    ++ hazardProjectileWaves
                    ++ [playerShots | not (null playerShots)]

            queuedWaves =
                pendingProjectileWaves world
                    ++ newProjectileWaves

            (allProjectiles, remainingWaves) =
                releaseProjectileWaves
                    maxActiveProjectiles
                    movedProjectiles
                    queuedWaves

            (remainingProjectiles, damagedEnemies, newDeathEvents, playerWasHit) =
                resolveCombat
                    newX
                    newY
                    playerIsInvulnerable
                    allProjectiles
                    enemiesAfterDeathUpdate
                    allLasers
                    updatedHazards

            (scheduledEnemiesNow, nextScheduleIndex) =
                spawnEventsDue
                    newLevelElapsed
                    (scheduledSpawnIndex world)

            enemiesAfterSchedule =
                damagedEnemies ++ scheduledEnemiesNow

            (newDrops, newUsedWindows, dropGenerator) =
                rollEnemyDrops
                    newLevelElapsed
                    newDeathEvents
                    (usedDropWindows world)
                    hazardGenerator

            itemsAfterUpdate =
                updateItems safeDt (droppedItems world ++ newDrops)

            (remainingItems, collectedItems) =
                collectItems newX newY itemsAfterUpdate

            newElixirsCollected =
                elixirsCollected world
                    + length collectedItems

            newSoundEvents =
                [PlayerShotSound | not (null playerShots)]
                    ++ [ EnemyAttackSound
                       | (not (null enemyProjectileWaves) || not (null newLasers))
                           && not (any ((== Firebird) . enemyKind) enemiesForUpdate)
                       ]
                    ++ [EnemyDeathSound | not (null newDeathEvents)]
                    ++ [VodkaPickupSound | not (null collectedItems)]

            currentWeapon = playerWeapon armedPlayer
            bottlesCollected = length collectedItems
            bottlesNeededForLevelThree =
                max 0 (3 - weaponLevel currentWeapon)
            bottlesUsedForLevelUps =
                min bottlesCollected bottlesNeededForLevelThree
            bottlesBeyondLevelThree =
                max 0 (bottlesCollected - bottlesUsedForLevelUps)
            upgradedWeapon =
                currentWeapon
                    { weaponLevel =
                        min 3 (weaponLevel currentWeapon + bottlesUsedForLevelUps)
                    , weaponSpeedLevel =
                        weaponSpeedLevel currentWeapon + bottlesBeyondLevelThree
                    }

            playerAfterPickups =
                armedPlayer { playerWeapon = upgradedWeapon }

            updatedPlayer =
                updatePlayerHealth safeDt playerWasHit playerAfterPickups

            scheduledSpawnIndexComplete =
                nextScheduleIndex >= length levelOneSchedule

            allEnemiesDefeated =
                scheduledSpawnIndexComplete
                    && null enemiesAfterSchedule
                    && null remainingItems
                    && null remainingHazardEvents
                    && null updatedHazards
                    && null remainingProjectiles
                    && null remainingWaves
                    && null allLasers

            newGameStatus
                | playerHP (playerHealth updatedPlayer) <= 0 = GameOver
                | allEnemiesDefeated && null allHazardAttacks = Victory
                | otherwise = Playing

            newBackgroundOffset =
                min levelOneBackgroundScrollDistance
                    (backgroundOffset world
                        + safeDt * levelOneBackgroundScrollSpeed)

        in
            world
                { player = updatedPlayer
                , projectiles = remainingProjectiles
                , pendingProjectileWaves = remainingWaves
                , lasers = allLasers
                , enemies = enemiesAfterSchedule
                , scheduledSpawnIndex = nextScheduleIndex
                , levelElapsed = newLevelElapsed
                , backgroundOffset = newBackgroundOffset
                , droppedItems = remainingItems
                , usedDropWindows = newUsedWindows
                , elixirsCollected = newElixirsCollected
                , gameStatus = newGameStatus
                , worldRandomGen = dropGenerator
                , pendingHazardEvents = remainingHazardEvents
                , activeHazards = updatedHazards
                , pendingHazardAttacks = []
                , soundEvents = newSoundEvents
                }
