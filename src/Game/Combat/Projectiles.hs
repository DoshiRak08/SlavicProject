
module Game.Combat.Projectiles
    ( updateProjectile
    , createSplitChildren
    , updateProjectileAndSplit
    , releaseProjectileWaves
    ) where

import Game.World
import Game.Arena (arenaLeft, arenaRight, arenaTop, arenaBottom)

-- Ограничение значения диапазоном 0..1
clamp01 :: Float -> Float
clamp01 value = max 0 (min 1 value)

-- Плавная интерполяция
smoothStep :: Float -> Float
smoothStep t =
    let
        clamped = clamp01 t
    in
        clamped * clamped * (3 - 2 * clamped)

interpolate :: Float -> Float -> Float -> Float
interpolate a b t =
    a + (b - a) * smoothStep t

-- Скорость старой системы BeadMotion
beadSpeedAtDistance :: ProjectileMotion -> Float -> Float
beadSpeedAtDistance ConstantMotion _ = 0

beadSpeedAtDistance
    (BeadMotion fast final changeDistance transition)
    distance
        | distance <= changeDistance = fast
        | transition <= 0 = final
        | distance < changeDistance + transition =
            interpolate fast final
                ((distance - changeDistance) / transition)
        | otherwise = final

beadSpeedAtDistance _ _ = 0

-- Проверка наступления фазы
phaseReached :: Float -> Float -> MotionTrigger -> Bool
phaseReached elapsed distance trigger =
    case trigger of
        AtTime time -> elapsed >= time
        AtDistance requiredDistance ->
            distance >= requiredDistance

-- Прогресс перехода скорости
phaseProgress
    :: Float
    -> Float
    -> ProjectileMotionPhase
    -> Float
phaseProgress elapsed distance phase =
    let
        transition = max 0 (motionPhaseTransition phase)
    in
        case motionPhaseTrigger phase of
            AtTime time
                | transition <= 0 -> 1
                | otherwise ->
                    clamp01 ((elapsed - time) / transition)

            AtDistance requiredDistance
                | transition <= 0 -> 1
                | otherwise ->
                    clamp01
                        ((distance - requiredDistance) / transition)

-- Скорость после применения одной фазы
applyMotionPhase
    :: Float
    -> Float
    -> Float
    -> ProjectileMotionPhase
    -> Float
applyMotionPhase elapsed distance previousSpeed phase
    | not (phaseReached elapsed distance
        (motionPhaseTrigger phase)) =
            previousSpeed

    | otherwise =
        let
            targetSpeed = motionPhaseTargetSpeed phase

            progress =
                phaseProgress elapsed distance phase

        in
            case motionPhaseInterpolation phase of
                Instant -> targetSpeed

                Linear ->
                    previousSpeed
                        + (targetSpeed - previousSpeed) * progress

                Smooth ->
                    previousSpeed
                        + (targetSpeed - previousSpeed)
                            * smoothStep progress

-- Вычисление скорости универсального профиля
profileSpeedAt
    :: ProjectileMotion
    -> Float
    -> Float
    -> Float
profileSpeedAt
    (ProfiledMotion initialSpeed phases elapsed)
    distance
    _
        =
            foldl
                (applyMotionPhase elapsed distance)
                initialSpeed
                phases

profileSpeedAt _ _ _ = 0

-- Направление снаряда
projectileDirection :: Projectile -> (Float, Float)
projectileDirection projectile =
    let
        vx = projectileVelocityX projectile
        vy = projectileVelocityY projectile

        speed = sqrt (vx * vx + vy * vy)
    in
        if speed <= 0.0001 then
            (0, -1)
        else
            (vx / speed, vy / speed)

-- Обновление одного снаряда
updateProjectile :: Float -> Projectile -> Projectile
updateProjectile dt projectile =
    case projectileMotion projectile of
        ConstantMotion ->
            projectile
                { projectileX =
                    projectileX projectile
                        + projectileVelocityX projectile * dt
                , projectileY =
                    projectileY projectile
                        + projectileVelocityY projectile * dt
                }

        motion@(BeadMotion {}) ->
            let
                distance =
                    projectileDistanceTravelled projectile

                speed =
                    beadSpeedAtDistance motion distance

                (dirX, dirY) =
                    projectileDirection projectile

                vx = dirX * speed
                vy = dirY * speed
            in
                projectile
                    { projectileX =
                        projectileX projectile + vx * dt
                    , projectileY =
                        projectileY projectile + vy * dt
                    , projectileVelocityX = vx
                    , projectileVelocityY = vy
                    , projectileDistanceTravelled =
                        distance + speed * dt
                    }

        motion@(ProfiledMotion initialSpeed phases elapsed) ->
            let
                newElapsed =
                    elapsed + dt

                distance =
                    projectileDistanceTravelled projectile

                speed =
                    profileSpeedAt
                        (motion
                            { motionElapsedTime = newElapsed })
                        distance
                        0

                (dirX, dirY) =
                    projectileDirection projectile

                vx = dirX * speed
                vy = dirY * speed

                -- При остановке сохраняем прежний вектор направления.
                -- Это позволяет снаряду позднее снова ускориться.
                storedVX =
                    if speed <= 0.0001
                        then projectileVelocityX projectile
                        else vx

                storedVY =
                    if speed <= 0.0001
                        then projectileVelocityY projectile
                        else vy
            in
                projectile
                    { projectileX =
                        projectileX projectile + vx * dt
                    , projectileY =
                        projectileY projectile + vy * dt
                    , projectileVelocityX = storedVX
                    , projectileVelocityY = storedVY
                    , projectileDistanceTravelled =
                        distance + speed * dt
                    , projectileMotion =
                        ProfiledMotion
                            initialSpeed
                            phases
                            newElapsed
                    }

        SpiralMotion originX originY currentAngle currentRadius
            angularVelocity baseMotion ->
            let
                -- Сначала обновляем профиль скорости, не используя его прямолинейное положение
                moved =
                    updateProjectile dt
                        (projectile
                            { projectileMotion = baseMotion })

                speed =
                    sqrt
                        ( projectileVelocityX moved
                            * projectileVelocityX moved
                            + projectileVelocityY moved
                                * projectileVelocityY moved
                        )

                -- Радиус растет медленнее линейной скорости пули.
                -- Это дает ей пройти несколько витков до края арены
                expansionSpeed = speed * 0.35

                nextRadius =
                    currentRadius + expansionSpeed * dt

                nextAngle =
                    currentAngle + angularVelocity * dt

                nextX =
                    originX + nextRadius * cos nextAngle

                nextY =
                    originY + nextRadius * sin nextAngle

                -- Скорость направлена по касательной к спирали:
                -- радиальная составляющая расширяет витки,
                -- угловая заставляет пулю непрерывно закручиваться.
                tangentVX =
                    expansionSpeed * cos nextAngle
                        - nextRadius * angularVelocity * sin nextAngle

                tangentVY =
                    expansionSpeed * sin nextAngle
                        + nextRadius * angularVelocity * cos nextAngle
            in
                moved
                    { projectileX = nextX
                    , projectileY = nextY
                    , projectileVelocityX = tangentVX
                    , projectileVelocityY = tangentVY
                    , projectileMotion =
                        SpiralMotion
                            originX originY nextAngle nextRadius
                            angularVelocity
                            (projectileMotion moved)
                    }

-- Создание дочерних снарядов
createSplitChildren :: Projectile -> SplitConfig -> [Projectile]
createSplitChildren parent config =
    let
        count = max 0 (splitChildren config)

        baseAngle =
            atan2
                (projectileVelocityY parent)
                (projectileVelocityX parent)

        makeChild i =
            let
                offset =
                    if count == 1 then 0
                    else
                        fromIntegral i / fromIntegral (count - 1) - 0.5

                angle =
                    baseAngle + offset * splitSpreadAngle config

                speed = splitChildSpeed config
            in
                Projectile
                    { projectileX = projectileX parent
                    , projectileY = projectileY parent
                    , projectileVelocityX = speed * cos angle
                    , projectileVelocityY = speed * sin angle
                    , projectileSize = splitChildSize config
                    , projectileOwner = projectileOwner parent
                    , projectileSkin = projectileSkin parent
                    , projectileDistanceTravelled = 0
                    , projectileMotion =
                        case splitChildMotion config of
                            ProfiledMotion initial phases _ ->
                                ProfiledMotion initial phases 0
                            other -> other
                    , projectileSplitConfig = Just config
                    , projectileSplitTimer = splitDelay config
                    , projectileGeneration =
                        projectileGeneration parent + 1
                    }
    in
        [makeChild i | i <- [0 .. count - 1]]

-- Обновление снаряда с проверкой разделения
updateProjectileAndSplit
    :: Float
    -> Projectile
    -> ([Projectile], [[Projectile]])
updateProjectileAndSplit dt projectile =
    let
        moved = updateProjectile dt projectile

        insideArena =
            let
                radius = projectileRadius moved
            in
                projectileX moved > (arenaLeft - radius)
                    && projectileX moved < (arenaRight + radius)
                    && projectileY moved > (arenaBottom - radius)
                    && projectileY moved < (arenaTop + radius)
    in
        if not insideArena then
            ([], [])
        else
            case projectileSplitConfig moved of
                Nothing ->
                    ([moved], [])

                Just config
                    | projectileGeneration moved
                        >= splitMaxGeneration config ->
                            ([moved], [])

                    | otherwise ->
                        let
                            timer =
                                projectileSplitTimer moved - dt
                        in
                            if timer > 0 then
                                ( [moved
                                    { projectileSplitTimer = timer
                                    }]
                                , []
                                )
                            else
                                let
                                    children =
                                        createSplitChildren moved config
                                in
                                    ( []
                                    , [children | not (null children)]
                                    )

-- Выпуск залпов с учетом глобального лимита
releaseProjectileWaves
    :: Int
    -> [Projectile]
    -> [[Projectile]]
    -> ([Projectile], [[Projectile]])
releaseProjectileWaves limit activeProjectiles waves =
    go activeProjectiles waves
    where
        go current [] =
            (current, [])

        go current (wave : remaining)
            | length current + length wave <= limit =
                go (current ++ wave) remaining

            | otherwise =
                (current, wave : remaining)
