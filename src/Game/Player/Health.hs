
module Game.Player.Health
    ( updatePlayerHealth
    ) where

import Game.Player.Types

updatePlayerHealth :: Float -> Bool -> Player -> Player
updatePlayerHealth dt wasHit playerState =
    let
        health = playerHealth playerState

        invulnerability =
            max 0 (playerInvulnerability health - dt)

        takeDamage =
            wasHit && invulnerability <= 0

        newHP =
            max 0
                (playerHP health - if takeDamage then 1 else 0)

        newInvulnerability =
            if takeDamage then 2.0 else invulnerability

        newHealth =
            health
                { playerHP = newHP
                , playerInvulnerability = newInvulnerability
                }

    in
        playerState
            { playerHealth = newHealth }
