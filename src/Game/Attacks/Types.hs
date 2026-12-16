
module Game.Attacks.Types
    ( BurstAimMode(..)
    , RandomSprayMode(..)
    , LaserMode(..)
    , AttackPattern(..)
    ) where

import Game.Projectiles.Types
import Graphics.Gloss (Color)

data BurstAimMode
    = LockDirection
    | TrackPlayer
    deriving (Eq)

data RandomSprayMode
    = PureRandom
    | RandomAim
    deriving (Eq)

data LaserMode
    = StraightLaser
    | SweepingLaser
    deriving (Eq)

data AttackPattern
    = CircularPattern
        { circularSize :: ProjectileSize
        }
    | ConfiguredCircularPattern
        { configuredCircularCount :: Int
        , configuredCircularSpeed :: Float
        , configuredCircularSize :: ProjectileSize
        }
    | FanPattern
        { fanSize :: ProjectileSize
        , fanCount :: Int
        , fanSpread :: Float
        , fanSpeed :: Float
        , fanBurstCount :: Int
        , fanBurstInterval :: Float
        }
    | SpinPattern
        { spinCount :: Int
        , spinSpeed :: Float
        , spinSize :: ProjectileSize
        , spinInitialAngle :: Float
        , spinDirection :: Float
        , spinMotion :: ProjectileMotion
        , spinBurstCount :: Int
        , spinBurstInterval :: Float
        , spinRotationStep :: Float
        }
    | ExpandingSpiralPattern
        { spiralCount :: Int
        , spiralSpeed :: Float
        , spiralSize :: ProjectileSize
        , spiralInitialAngle :: Float
        , spiralDirection :: Float
        , spiralMotion :: ProjectileMotion
        , spiralBurstCount :: Int
        , spiralBurstInterval :: Float
        , spiralRotationSpeed :: Float
        }
    | RandomSprayPattern
        { sprayCount :: Int
        , sprayInterval :: Float
        , sprayMode :: RandomSprayMode
        , spraySpreadAngle :: Float
        , sprayMinSpeed :: Float
        , sprayMaxSpeed :: Float
        , spraySize :: ProjectileSize
        }
    | BeadPattern
        { beadCount :: Int
        , beadInterval :: Float
        , beadAimMode :: BurstAimMode
        , beadInitialSpeed :: Float
        , beadFirstFastCount :: Int
        , beadSpeedDecrease :: Float
        , beadMinimumSpeed :: Float
        , beadChangeDistance :: Float
        , beadTransitionDistance :: Float
        , beadSize :: ProjectileSize
        }
    | WhipPattern
        { whipAngleStep :: Float
        , whipMaxAngle :: Float
        , whipSpeed :: Float
        , whipSize :: ProjectileSize
        }
    | SplitPattern
        { splitPatternCount :: Int
        , splitPatternSpread :: Float
        , splitPatternSpeed :: Float
        , splitPatternSize :: ProjectileSize
        , splitPatternConfig :: SplitConfig
        }
    | LaserPattern
        { patternLaserCount :: Int
        , patternLaserSpread :: Float
        , patternLaserDirectionAngle :: Float
        , patternLaserMode :: LaserMode
        , patternLaserSweepAngle :: Float
        , patternLaserLength :: Float
        , patternLaserVisualWidth :: Float
        , patternLaserHitboxWidth :: Float
        , patternLaserDelay :: Float
        , patternLaserExpansionSpeed :: Float
        , patternLaserDuration :: Float
        , patternLaserSweepDuration :: Float
        , patternLaserFadeDuration :: Float
        , patternLaserColor :: Color
        }
    | WithProjectileMotion ProjectileMotion AttackPattern
    deriving (Eq)
