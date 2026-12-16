
module Game.Player.Types
    ( Player(..)
    , PlayerPosition(..)
    , PlayerHealth(..)
    , PlayerWeapon(..)
    , initialPlayer
    ) where

data PlayerPosition = PlayerPosition
    { playerX :: Float
    , playerY :: Float
    }

data PlayerHealth = PlayerHealth
    { playerHP :: Int
    , playerInvulnerability :: Float
    }

data PlayerWeapon = PlayerWeapon
    { weaponCooldown :: Float
    , weaponLevel :: Int
    , weaponSpeedLevel :: Int
    }

data Player = Player
    { playerPosition :: PlayerPosition
    , playerHealth :: PlayerHealth
    , playerWeapon :: PlayerWeapon
    }

initialPlayer :: Player
initialPlayer =
    Player
        { playerPosition =
            PlayerPosition
                { playerX = 0
                , playerY = -220
                }
        , playerHealth =
            PlayerHealth
                { playerHP = 6
                , playerInvulnerability = 0
                }
        , playerWeapon =
            PlayerWeapon
                { weaponCooldown = 0
                , weaponLevel = 1
                , weaponSpeedLevel = 0
                }
        }
