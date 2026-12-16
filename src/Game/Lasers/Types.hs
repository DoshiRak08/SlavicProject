module Game.Lasers.Types
    ( Laser(..)
    , LaserRotationPhase(..)
    ) where

import Graphics.Gloss (Color)

-- Одна фаза вращения лазера. Скорость измеряется в радианах в секунду
data LaserRotationPhase = LaserRotationPhase
    { rotationPhaseDuration :: Float
    , rotationPhaseStartSpeed :: Float
    , rotationPhaseEndSpeed :: Float
    }
    deriving (Eq, Show)

-- Состояние лазера
data Laser = Laser
    { activeLaserX :: Float
    , activeLaserY :: Float
    , activeLaserStartAngle :: Float
    , activeLaserEndAngle :: Float
    , activeLaserLength :: Float
    , activeLaserVisualWidth :: Float
    , activeLaserHitboxWidth :: Float
    , activeLaserElapsed :: Float
    , activeLaserDelay :: Float
    , activeLaserExpansionSpeed :: Float
    , activeLaserDuration :: Float
    , activeLaserSweepDuration :: Float
    , activeLaserFadeDuration :: Float
    , activeLaserColor :: Color
    , activeLaserRotationPhases :: [LaserRotationPhase]
    }
