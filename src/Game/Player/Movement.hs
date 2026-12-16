
module Game.Player.Movement
    ( updatePlayerMovement
    ) where

import Graphics.Gloss.Interface.Pure.Game
import Game.Player.Types
import Game.Arena (arenaLeft, arenaRight, arenaBottom, arenaTop)

updatePlayerMovement :: Float -> [Key] -> Player -> Player
updatePlayerMovement dt keys playerState =
    let
        dx =
            fromEnum (Char 'd' `elem` keys || Char 'в' `elem` keys)
            -
            fromEnum (Char 'a' `elem` keys || Char 'ф' `elem` keys)

        dy =
            fromEnum (Char 'w' `elem` keys || Char 'ц' `elem` keys)
            -
            fromEnum (Char 's' `elem` keys || Char 'ы' `elem` keys)

        directionLength =
            sqrt (fromIntegral (dx * dx + dy * dy))

        speed = 250

        moveX =
            if directionLength == 0 then 0
            else fromIntegral dx / directionLength * speed * dt

        moveY =
            if directionLength == 0 then 0
            else fromIntegral dy / directionLength * speed * dt

        oldPosition = playerPosition playerState

        newPosition =
            oldPosition
                { playerX =
                    max (arenaLeft + 18) $ min (arenaRight - 18) (playerX oldPosition + moveX)
                , playerY =
                    max (arenaBottom + 18) $ min (arenaTop - 18) (playerY oldPosition + moveY)
                }

    in
        playerState
            { playerPosition = newPosition }
