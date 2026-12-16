
module Game.Projectiles.Types
    ( ProjectileSize(..)
    , ProjectileSkin(..)
    , ProjectileMotion(..)
    , MotionTrigger(..)
    , MotionInterpolation(..)
    , ProjectileMotionPhase(..)
    , SplitConfig(..)
    , Projectile(..)
    , maxActiveProjectiles
    , projectileRadius
    , withProjectileMotion
    ) where

import Game.Combat.Types

data ProjectileSize
    = Small
    | MediumSmall
    | Medium
    | Large
    deriving (Eq)

-- Художественный тип пнг спрайта снаряда
data ProjectileSkin
    = CharacterBullet
    | GreenBullet
    | PurpleBullet
    | OrangeBullet
    | YellowBullet
    | RedBullet
    deriving (Eq)

-- Условие начала очередной фазы движения
data MotionTrigger
    = AtTime Float
    | AtDistance Float
    deriving (Eq)

-- Способ изменения скорости
data MotionInterpolation
    = Instant
    | Linear
    | Smooth
    deriving (Eq)

-- Одна фаза изменения скорости
data ProjectileMotionPhase = ProjectileMotionPhase
    { motionPhaseTrigger :: MotionTrigger
    , motionPhaseTargetSpeed :: Float
    , motionPhaseTransition :: Float
    , motionPhaseInterpolation :: MotionInterpolation
    }
    deriving (Eq)

data ProjectileMotion
    = ConstantMotion
    | BeadMotion
        { motionFastSpeed :: Float
        , motionFinalSpeed :: Float
        , motionChangeDistance :: Float
        , motionTransitionDistance :: Float
        }
    | ProfiledMotion
        { motionInitialSpeed :: Float
        , motionPhases :: [ProjectileMotionPhase]
        , motionElapsedTime :: Float
        }
    | SpiralMotion
        { spiralOriginX :: Float
        , spiralOriginY :: Float
        , spiralCurrentAngle :: Float
        , spiralCurrentRadius :: Float
        , spiralAngularVelocity :: Float
        , spiralBaseMotion :: ProjectileMotion
        }
    deriving (Eq)

data SplitConfig = SplitConfig
    { splitDelay :: Float
    , splitChildren :: Int
    , splitSpreadAngle :: Float
    , splitChildSpeed :: Float
    , splitChildSize :: ProjectileSize
    , splitMaxGeneration :: Int
    , splitChildMotion :: ProjectileMotion
    }
    deriving (Eq)

data Projectile = Projectile
    { projectileX :: Float
    , projectileY :: Float
    , projectileVelocityX :: Float
    , projectileVelocityY :: Float
    , projectileSize :: ProjectileSize
    , projectileOwner :: ProjectileOwner
    , projectileSkin :: ProjectileSkin
    , projectileDistanceTravelled :: Float
    , projectileMotion :: ProjectileMotion
    , projectileSplitConfig :: Maybe SplitConfig
    , projectileSplitTimer :: Float
    , projectileGeneration :: Int
    }

maxActiveProjectiles :: Int
maxActiveProjectiles = 1100

projectileRadius :: Projectile -> Float
projectileRadius projectile =
    case projectileSize projectile of
        Small -> 5
        MediumSmall -> 8
        Medium -> 12
        Large -> 25

-- Назначение профиля движения снаряду. Время профиля всегда начинается с нуля
withProjectileMotion :: ProjectileMotion -> Projectile -> Projectile
withProjectileMotion motion projectile =
    projectile
        { projectileMotion = resetMotion motion
        }

resetMotion :: ProjectileMotion -> ProjectileMotion
resetMotion motion =
    case motion of
        ProfiledMotion initial phases _ ->
            ProfiledMotion initial phases 0

        SpiralMotion originX originY angle radius angularVelocity baseMotion ->
            SpiralMotion originX originY angle radius angularVelocity
                (resetMotion baseMotion)

        other ->
            other