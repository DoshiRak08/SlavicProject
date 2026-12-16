
module Game.Player.Weapon
    ( updatePlayerWeapon
    ) where

import Graphics.Gloss.Interface.Pure.Game
import Game.Player.Types
import Game.Projectiles.Types
import Game.Combat.Types

updatePlayerWeapon
    :: Float
    -> [Key]
    -> Player
    -> (Player, [Projectile])

updatePlayerWeapon dt keys playerState =
    let
        position = playerPosition playerState
        weapon = playerWeapon playerState

        shooting = Char '/' `elem` keys
        cooldown = max 0 (weaponCooldown weapon - dt)
        level = max 1 (min 3 (weaponLevel weapon))
        speedMultiplier = 1 + 0.1 * fromIntegral (max 0 (weaponSpeedLevel weapon))
        verticalSpeed = 500 * speedMultiplier

        makeProjectile offsetX velocityX =
            Projectile
                { projectileX = playerX position + offsetX
                , projectileY = playerY position + 22
                , projectileVelocityX = velocityX * speedMultiplier
                , projectileVelocityY = verticalSpeed
                , projectileSize = MediumSmall
                , projectileOwner = PlayerProjectile
                , projectileSkin = CharacterBullet
                , projectileDistanceTravelled = 0
                , projectileMotion = ConstantMotion
                , projectileSplitConfig = Nothing
                , projectileSplitTimer = 0
                , projectileGeneration = 0
                }

        shotsForLevel =
            case level of
                1 -> [makeProjectile 0 0]
                2 ->
                    [ makeProjectile (-10) 0
                    , makeProjectile 10 0
                    ]
                _ ->
                    [ makeProjectile (-12) (-100)
                    , makeProjectile 0 0
                    , makeProjectile 12 100
                    ]

        (playerShots, newCooldown) =
            if shooting && cooldown <= 0
                then (shotsForLevel, 0.16)
                else ([], cooldown)

        newWeapon =
            weapon
                { weaponCooldown = newCooldown }

    in
        ( playerState { playerWeapon = newWeapon }
        , playerShots
        )
