
module Game.Combat.Lasers
    ( updateLaser
    , laserIsWarning
    , laserIsGrowing
    , laserIsActive
    , laserIsFading
    , laserIsAlive
    , currentLaserLength
    , currentLaserVisualWidth
    , currentLaserAlpha
    , currentLaserAngle
    ) where

import Game.World

laserWarningWidth :: Float
laserWarningWidth = 2

-- Продолжительность расширения лазера
laserExpansionDuration :: Laser -> Float
laserExpansionDuration laser
    | activeLaserExpansionSpeed laser <= 0 = 0
    | otherwise =
        max 0
            (activeLaserVisualWidth laser - laserWarningWidth)
                / activeLaserExpansionSpeed laser

-- Начало активной фазы
laserActiveStart :: Laser -> Float
laserActiveStart laser =
    activeLaserDelay laser + laserExpansionDuration laser

-- Конец активной фазы
laserActiveEnd :: Laser -> Float
laserActiveEnd laser =
    laserActiveStart laser + activeLaserDuration laser

-- Полное время жизни
laserEndTime :: Laser -> Float
laserEndTime laser =
    laserActiveEnd laser + activeLaserFadeDuration laser

updateLaser :: Float -> Laser -> Laser
updateLaser dt laser =
    laser
        { activeLaserElapsed =
            activeLaserElapsed laser + dt
        }

laserIsWarning :: Laser -> Bool
laserIsWarning laser =
    activeLaserElapsed laser < activeLaserDelay laser

laserIsGrowing :: Laser -> Bool
laserIsGrowing laser =
    activeLaserElapsed laser >= activeLaserDelay laser
        && activeLaserElapsed laser < laserActiveStart laser

laserIsActive :: Laser -> Bool
laserIsActive laser =
    activeLaserElapsed laser >= laserActiveStart laser
        && activeLaserElapsed laser <= laserActiveEnd laser

laserIsFading :: Laser -> Bool
laserIsFading laser =
    activeLaserElapsed laser > laserActiveEnd laser
        && activeLaserElapsed laser <= laserEndTime laser

laserIsAlive :: Laser -> Bool
laserIsAlive laser =
    activeLaserElapsed laser <= laserEndTime laser

-- Тонкая линия сразу показывает всю траекторию лизера
currentLaserLength :: Laser -> Float
currentLaserLength = activeLaserLength

-- Текущая ширина луча
currentLaserVisualWidth :: Laser -> Float
currentLaserVisualWidth laser
    | laserIsWarning laser =
        laserWarningWidth

    | laserIsGrowing laser =
        let
            duration = laserExpansionDuration laser
            elapsed =
                activeLaserElapsed laser - activeLaserDelay laser

            progress =
                if duration <= 0 then 1
                else clamp01 (elapsed / duration)
        in
            laserWarningWidth
                + (activeLaserVisualWidth laser - laserWarningWidth)
                    * smoothStep progress

    | laserIsActive laser =
        activeLaserVisualWidth laser

    | laserIsFading laser =
        let
            duration = activeLaserFadeDuration laser
            elapsed =
                activeLaserElapsed laser - laserActiveEnd laser

            progress =
                if duration <= 0 then 1
                else clamp01 (elapsed / duration)
        in
            activeLaserVisualWidth laser
                + (laserWarningWidth - activeLaserVisualWidth laser)
                    * smoothStep progress

    | otherwise = 0

currentLaserAlpha :: Laser -> Float
currentLaserAlpha laser
    | laserIsWarning laser = 0.35
    | laserIsGrowing laser = 0.85
    | laserIsActive laser = 1
    | laserIsFading laser =
        let
            duration = activeLaserFadeDuration laser
            elapsed =
                activeLaserElapsed laser - laserActiveEnd laser

            progress =
                if duration <= 0 then 1
                else clamp01 (elapsed / duration)
        in
            1 - progress
    | otherwise = 0

clamp01 :: Float -> Float
clamp01 value = max 0 (min 1 value)

smoothStep :: Float -> Float
smoothStep value =
    let t = clamp01 value
    in t * t * (3 - 2 * t)

-- Угол, пройденный лазером за заданное время
rotationAngle :: [LaserRotationPhase] -> Float -> Float
rotationAngle phases elapsed =
    go phases (max 0 elapsed)
    where
        go [] _ = 0

        go (phase : remaining) time =
            let
                duration = rotationPhaseDuration phase
                startSpeed = rotationPhaseStartSpeed phase
                endSpeed = rotationPhaseEndSpeed phase
            in
                if duration <= 0 then
                    go remaining time

                else if time >= duration then
                    phaseAngle duration duration startSpeed endSpeed
                        + go remaining (time - duration)

                else
                    phaseAngle time duration startSpeed endSpeed

        phaseAngle time duration startSpeed endSpeed =
            startSpeed * time
                + (endSpeed - startSpeed)
                    * time * time / (2 * duration)

currentLaserAngle :: Laser -> Float
currentLaserAngle laser =
    let
        elapsed =
            activeLaserElapsed laser - laserActiveStart laser

        phases =
            activeLaserRotationPhases laser
    in
        case phases of
            [] ->
                let
                    duration = activeLaserSweepDuration laser

                    progress =
                        if duration <= 0 then 1
                        else clamp01 (elapsed / duration)

                    smooth =
                        smoothStep progress
                in
                    activeLaserStartAngle laser
                        + (activeLaserEndAngle laser
                            - activeLaserStartAngle laser) * smooth

            _ ->
                activeLaserStartAngle laser
                    + rotationAngle phases elapsed
