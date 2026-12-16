
module Game.Combat.Types
    ( ProjectileOwner(..)
    ) where

-- Кому принадлежит боевой объект
data ProjectileOwner
    = PlayerProjectile
    | EnemyProjectile
    deriving (Eq)
