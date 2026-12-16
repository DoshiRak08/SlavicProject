
module Game.Combat.AttackPatterns
    ( updateEnemyAttack
    ) where

import Game.World
import Game.Attacks
import Game.EnemySystem.Common (moveEnemy)
import Game.Projectiles.Types (ProjectileSize)
import Game.EnemySystem.Types (EnemyKind(..), EnemyMovement(..))
import System.Random (StdGen, randomR)

-- Нормализация направления
normalizeDirection :: Float -> Float -> (Float, Float)
normalizeDirection x y =
    let
        magnitude = sqrt (x * x + y * y)
    in
        if magnitude == 0
            then (0, -1)
            else (x / magnitude, y / magnitude)

-- Проверяет, завершил ли противник один полный цикл атаки
attackCycleFinished
    :: Enemy -> [Projectile] -> [Laser] -> Bool

attackCycleFinished enemy shots beams
    | null shots && null beams = False
    | otherwise =
        case enemyAttackPattern enemy of

            WithProjectileMotion _ innerPattern ->
                attackCycleFinished
                    (enemy { enemyAttackPattern = innerPattern })
                    shots
                    beams

            FanPattern {} ->
                enemyBurstRemaining enemy == 0

            BeadPattern {} ->
                enemyBurstRemaining enemy == 0

            ExpandingSpiralPattern {} ->
                enemyBurstRemaining enemy == 0

            SpinPattern {} ->
                enemyBurstRemaining enemy == 0

            RandomSprayPattern {} ->
                enemySprayRemaining enemy == 0

            _ -> True

-- Обновление серии веерных залпов
updateFanEnemy
    :: Float -> Float -> Float -> Enemy
    -> (Enemy, [Projectile])

updateFanEnemy dt targetX targetY enemy =
    case enemyAttackPattern enemy of
        pattern@FanPattern {} ->
            updateFanEnemyWithConfig
                dt targetX targetY enemy
                (fanCount pattern) (fanSpread pattern)
                (fanSpeed pattern) (fanSize pattern)
                (fanBurstCount pattern) (fanBurstInterval pattern)

        _ -> (enemy, [])

updateFanEnemyWithConfig
    :: Float -> Float -> Float -> Enemy
    -> Int -> Float -> Float -> ProjectileSize -> Int -> Float
    -> (Enemy, [Projectile])

updateFanEnemyWithConfig
    dt targetX targetY enemy count spread speed size burstCount burstInterval =
        let
            shotCooldown = max 0 (enemyShotCooldown enemy - dt)
            burstCooldown = max 0 (enemyBurstCooldown enemy - dt)
            targetDirection =
                normalizeDirection
                    (targetX - enemyX enemy)
                    (targetY - enemyY enemy)
            fireDirection =
                if enemyBurstRemaining enemy > 0 then
                    (enemyBurstDirectionX enemy, enemyBurstDirectionY enemy)
                else targetDirection
            makeVolley =
                fanAttack
                    (enemyX enemy) (enemyY enemy)
                    (enemyX enemy + fst fireDirection)
                    (enemyY enemy + snd fireDirection)
                    count spread speed size EnemyProjectile
            fireVolley remaining =
                let
                    updated =
                        enemy
                            { enemyShotCooldown =
                                if remaining == 0 then enemyShotInterval enemy
                                else shotCooldown
                            , enemyBurstRemaining = remaining
                            , enemyBurstCooldown = burstInterval
                            , enemyBurstDirectionX = fst fireDirection
                            , enemyBurstDirectionY = snd fireDirection
                            }
                in
                    (updated, makeVolley)
        in
            if enemyHP enemy <= 0 then (enemy, [])
            else if enemyBurstRemaining enemy > 0 then
                if burstCooldown <= 0 then
                    fireVolley (enemyBurstRemaining enemy - 1)
                else
                    ( enemy
                        { enemyShotCooldown = shotCooldown
                        , enemyBurstCooldown = burstCooldown
                        }
                    , []
                    )
            else if shotCooldown <= 0 && burstCount > 0 then
                fireVolley (burstCount - 1)
            else
                (enemy { enemyShotCooldown = shotCooldown}, [])

-- Обновление бусинного залпа
updateBeadEnemy
    :: Float -> Float -> Float -> Enemy
    -> (Enemy, [Projectile])

updateBeadEnemy dt targetX targetY enemy =
    case enemyAttackPattern enemy of
        pattern@BeadPattern {} ->
            let
                shotCooldown =
                    max 0 (enemyShotCooldown enemy - dt)

                burstCooldown =
                    max 0 (enemyBurstCooldown enemy - dt)

                speedAfterChange index
                    | index < beadFirstFastCount pattern =
                        beadInitialSpeed pattern
                    | otherwise =
                        max (beadMinimumSpeed pattern)
                            (beadInitialSpeed pattern
                                - beadSpeedDecrease pattern
                                    * fromIntegral
                                        (index - beadFirstFastCount pattern + 1))

                makeShot index dirX dirY =
                    let
                        finalSpeed = speedAfterChange index

                        motion =
                            BeadMotion
                                (beadInitialSpeed pattern)
                                finalSpeed
                                (beadChangeDistance pattern)
                                (beadTransitionDistance pattern)
                    in
                        beadAttack
                            (enemyX enemy)
                            (enemyY enemy)
                            dirX
                            dirY
                            (beadInitialSpeed pattern)
                            (beadSize pattern)
                            motion
                            EnemyProjectile

                (targetDirX, targetDirY) =
                    normalizeDirection
                        (targetX - enemyX enemy)
                        (targetY - (enemyY enemy))

                fireDirection =
                    case beadAimMode pattern of
                        LockDirection ->
                            if enemyBurstRemaining enemy > 0
                                then
                                    ( enemyBurstDirectionX enemy
                                    , enemyBurstDirectionY enemy
                                    )
                                else
                                    (targetDirX, targetDirY)

                        TrackPlayer ->
                            (targetDirX, targetDirY)
            in
                if enemyHP enemy <= 0 then
                    (enemy, [])

                else if enemyBurstRemaining enemy > 0 then
                    if burstCooldown <= 0 then
                        let
                            index =
                                beadCount pattern
                                    - enemyBurstRemaining enemy

                            shot =
                                makeShot index
                                    (fst fireDirection)
                                    (snd fireDirection)

                            updated =
                                enemy
                                    { enemyShotCooldown = shotCooldown
                                    , enemyBurstRemaining =
                                        enemyBurstRemaining enemy - 1
                                    , enemyBurstCooldown =
                                        beadInterval pattern
                                    }
                        in
                            (updated, [shot])
                    else
                        ( enemy
                            { enemyShotCooldown = shotCooldown
                            , enemyBurstCooldown = burstCooldown
                            }
                        , []
                        )

                else if shotCooldown <= 0
                    && beadCount pattern > 0 then
                    let
                        shot =
                            makeShot 0 targetDirX targetDirY

                        updated =
                            enemy
                                { enemyShotCooldown =
                                    enemyShotInterval enemy
                                , enemyBurstRemaining =
                                    beadCount pattern - 1
                                , enemyBurstCooldown =
                                    beadInterval pattern
                                , enemyBurstDirectionX = targetDirX
                                , enemyBurstDirectionY = targetDirY
                                }
                    in
                        (updated, [shot])

                else
                    (enemy { enemyShotCooldown = shotCooldown}, [])

        _ -> (enemy, [])

-- Серия круговых залпов с непрерывно закручивающимися траекториями
-- Угол каждой пули меняется во время полета с заданной угловой скоростью
updateExpandingSpiralEnemy
    :: Float -> Enemy
    -> (Enemy, [Projectile])

updateExpandingSpiralEnemy dt enemy =
    case enemyAttackPattern enemy of
        pattern@ExpandingSpiralPattern {} ->
            let
                shotCooldown =
                    max 0 (enemyShotCooldown enemy - dt)
                burstCooldown =
                    max 0 (enemyBurstCooldown enemy - dt)
                count =
                    if spiralCount pattern <= 8 then 8 else 16
                angularVelocity =
                    spiralDirection pattern
                        * abs (spiralRotationSpeed pattern)
                makeVolley angleOffset =
                    [ (spiralAttack
                        (enemyX enemy) (enemyY enemy)
                        (spiralInitialAngle pattern + angleOffset
                            + spiralDirection pattern
                                * 2 * pi * fromIntegral index
                                    / fromIntegral count)
                        (spiralSpeed pattern)
                        (spiralSize pattern)
                        EnemyProjectile)
                        { projectileMotion =
                            SpiralMotion
                                (enemyX enemy)
                                (enemyY enemy)
                                (spiralInitialAngle pattern + angleOffset
                                    + spiralDirection pattern
                                        * 2 * pi * fromIntegral index
                                            / fromIntegral count)
                                0
                                angularVelocity
                                (spiralMotion pattern)
                        }
                    | index <- [0 .. count - 1]
                    ]
                fireVolley remaining angleOffset =
                    let
                        nextRemaining = max 0 (remaining - 1)
                        nextAngle =
                            if nextRemaining == 0
                                then 0
                                else angleOffset
                                    + angularVelocity
                                        * max 0 (spiralBurstInterval pattern)
                        nextShotCooldown =
                            if nextRemaining == 0
                                then max 0 (enemyShotInterval enemy)
                                else shotCooldown
                    in
                        ( enemy
                            { enemyShotCooldown = nextShotCooldown
                            , enemyBurstRemaining = nextRemaining
                            , enemyBurstCooldown =
                                max 0 (spiralBurstInterval pattern)
                            , enemySpiralAngle = nextAngle
                            }
                        , makeVolley angleOffset
                        )
            in
                if enemyHP enemy <= 0 then
                    (enemy, [])
                else if enemyBurstRemaining enemy > 0 then
                    if burstCooldown <= 0 then
                        fireVolley
                            (enemyBurstRemaining enemy)
                            (enemySpiralAngle enemy)
                    else
                        ( enemy
                            { enemyShotCooldown = shotCooldown
                            , enemyBurstCooldown = burstCooldown
                            }
                        , []
                        )
                else if shotCooldown <= 0
                    && spiralBurstCount pattern > 0 then
                    fireVolley (spiralBurstCount pattern) 0
                else
                    (enemy { enemyShotCooldown = shotCooldown }, [])
        _ -> (enemy, [])

-- Круговые залпы с поворотом направления между залпами
-- Сами пули летят прямо. Поворачивается только следующий залп
updateSpinEnemy
    :: Float -> Enemy
    -> (Enemy, [Projectile])

updateSpinEnemy dt enemy =
    case enemyAttackPattern enemy of
        pattern@SpinPattern {} ->
            let
                shotCooldown =
                    max 0 (enemyShotCooldown enemy - dt)
                burstCooldown =
                    max 0 (enemyBurstCooldown enemy - dt)
                count =
                    if spinCount pattern <= 8 then 8 else 16
                makeVolley angleOffset =
                    [ withProjectileMotion (spinMotion pattern)
                        (spiralAttack
                            (enemyX enemy) (enemyY enemy)
                            (spinInitialAngle pattern + angleOffset
                                + spinDirection pattern
                                    * 2 * pi * fromIntegral index
                                        / fromIntegral count)
                            (spinSpeed pattern)
                            (spinSize pattern)
                            EnemyProjectile)
                    | index <- [0 .. count - 1]
                    ]
                fireVolley remaining angleOffset =
                    let
                        nextRemaining = max 0 (remaining - 1)
                        nextAngle =
                            if nextRemaining == 0
                                then 0
                                else angleOffset
                                    + spinDirection pattern
                                        * spinRotationStep pattern
                        nextShotCooldown =
                            if nextRemaining == 0
                                then max 0 (enemyShotInterval enemy)
                                else shotCooldown
                    in
                        ( enemy
                            { enemyShotCooldown = nextShotCooldown
                            , enemyBurstRemaining = nextRemaining
                            , enemyBurstCooldown =
                                max 0 (spinBurstInterval pattern)
                            , enemySpiralAngle = nextAngle
                            }
                        , makeVolley angleOffset
                        )
            in
                if enemyHP enemy <= 0 then
                    (enemy, [])
                else if enemyBurstRemaining enemy > 0 then
                    if burstCooldown <= 0 then
                        fireVolley
                            (enemyBurstRemaining enemy)
                            (enemySpiralAngle enemy)
                    else
                        ( enemy
                            { enemyShotCooldown = shotCooldown
                            , enemyBurstCooldown = burstCooldown
                            }
                        , []
                        )
                else if shotCooldown <= 0 && spinBurstCount pattern > 0 then
                    fireVolley (spinBurstCount pattern) 0
                else
                    (enemy { enemyShotCooldown = shotCooldown }, [])
        _ -> (enemy, [])

-- Обновление случайной атаки
updateRandomSprayEnemy
    :: Float -> Float -> Float -> StdGen -> Enemy
    -> (Enemy, [Projectile], StdGen)

updateRandomSprayEnemy dt targetX targetY generator enemy =
    case enemyAttackPattern enemy of
        pattern@RandomSprayPattern {} ->
            let
                shotCooldown =
                    max 0 (enemyShotCooldown enemy - dt)

                sprayCooldown =
                    max 0 (enemySprayCooldown enemy - dt)

                targetAngle =
                    atan2
                        (targetY - (enemyY enemy))
                        (targetX - enemyX enemy)

                makeShot gen =
                    let
                        (randomValue, gen1) =
                            case sprayMode pattern of
                                PureRandom ->
                                    randomR (0, 2 * pi) gen

                                RandomAim ->
                                    randomR
                                        ( negate (spraySpreadAngle pattern / 2)
                                        , spraySpreadAngle pattern / 2
                                        )
                                        gen

                        (speed, gen2) =
                            randomR
                                (sprayMinSpeed pattern, sprayMaxSpeed pattern)
                                gen1

                        angle =
                            case sprayMode pattern of
                                PureRandom -> randomValue
                                RandomAim ->
                                    enemySprayDirection enemy + randomValue

                        shot =
                            Projectile
                                { projectileX = enemyX enemy
                                , projectileY = enemyY enemy
                                , projectileVelocityX = cos angle * speed
                                , projectileVelocityY = sin angle * speed
                                , projectileSize = spraySize pattern
                                , projectileOwner = EnemyProjectile
                                , projectileSkin = RedBullet
                                , projectileDistanceTravelled = 0
                                , projectileMotion = ConstantMotion
                                , projectileSplitConfig = Nothing
                                , projectileSplitTimer = 0
                                , projectileGeneration = 0
                                }
                    in
                        (shot, gen2)
            in
                if enemyHP enemy <= 0 then
                    (enemy, [], generator)

                else if enemySprayRemaining enemy > 0 then
                    if sprayCooldown <= 0 then
                        let
                            (shot, newGenerator) =
                                makeShot generator

                            remaining =
                                enemySprayRemaining enemy - 1

                            updated =
                                enemy
                                    { enemyShotCooldown =
                                        if remaining == 0
                                            then enemyShotInterval enemy
                                            else shotCooldown
                                    , enemySprayRemaining = remaining
                                    , enemySprayCooldown =
                                        sprayInterval pattern
                                    }
                        in
                            (updated, [shot], newGenerator)
                    else
                        ( enemy
                            { enemyShotCooldown = shotCooldown
                            , enemySprayCooldown = sprayCooldown
                            }
                        , []
                        , generator
                        )

                else if shotCooldown <= 0
                    && sprayCount pattern > 0 then
                    let
                        (shot, newGenerator) =
                            makeShot generator

                        updated =
                            enemy
                                { enemyShotCooldown =
                                    if sprayCount pattern == 1
                                        then enemyShotInterval enemy
                                        else shotCooldown
                                , enemySprayRemaining =
                                    sprayCount pattern - 1
                                , enemySprayCooldown =
                                    sprayInterval pattern
                                , enemySprayDirection = targetAngle
                                }
                    in
                        (updated, [shot], newGenerator)

                else
                    (enemy { enemyShotCooldown = shotCooldown}, [], generator)

        _ -> (enemy, [], generator)

-- Обновление атаки противника
updateEnemyAttack
    :: StdGen -> Float -> Float -> Float -> Enemy
    -> (Enemy, [Projectile], [Laser], StdGen)

updateEnemyAttack generator dt targetX targetY enemy =
    let
        (updated, shots, beams, newGenerator) =
            if enemyKind enemy == Firebird then
                case enemyMovement enemy of
                    FirebirdScheduled _ _ ->
                        (moveEnemy dt enemy, [], [], generator)
                    _ ->
                        let
                            moved = moveEnemy dt enemy
                            movementAfterMove = enemyMovement moved
                            readyToAttack =
                                moved { enemyMovement = Stationary }
                            (attacked, firedShots, firedBeams, nextGenerator) =
                                updateEnemyAttackReady
                                    generator dt targetX targetY readyToAttack
                        in
                            ( attacked { enemyMovement = movementAfterMove }
                            , firedShots
                            , firedBeams
                            , nextGenerator
                            )

            else if isApproaching then
                (moveEnemy dt enemy, [], [], generator)

            else
                updateEnemyAttackReady generator dt targetX targetY enemy


        -- Анимация запускается только фактическим выпуском снаряда или лазера
        -- Любой новый выстрел перезапускает короткий визуальный импульс
        attackAnimationDuration =
            if enemyKind enemy == Firebird
                then 0.15
                else 0.30
        nextAnimationTimer =
            if not (null shots) || not (null beams)
                then attackAnimationDuration
                else
                    max 0
                        (enemyAttackAnimationTimer enemy - max 0 dt)

        attackCompleted =
            attackCycleFinished updated shots beams

        movementAfterAttack =
            case enemyMovement enemy of
                WaitForAttackThenLeave exitX exitY exitSpeed
                    | attackCompleted ->
                        updated
                            { enemyMovement =
                                LeavingAfterAttack
                                    exitX exitY exitSpeed
                            }
                _ -> updated

        finalEnemy =
            movementAfterAttack
                { enemyAttackAnimationTimer = nextAnimationTimer }
    in
        (finalEnemy, shots, beams, newGenerator)

    where
        isApproaching =
            case enemyMovement enemy of
                MoveToPosition {} -> True
                ApproachAttackLeave _ _ _ _ _ _ -> True
                LeavingAfterAttack _ _ _ -> True
                WaypointMovement _ _ _ pauseRemaining ->
                    pauseRemaining <= 0
                _ -> False

updateEnemyAttackReady
    :: StdGen -> Float -> Float -> Float -> Enemy
    -> (Enemy, [Projectile], [Laser], StdGen)

updateEnemyAttackReady generator dt targetX targetY enemy =
    case enemyAttackPattern enemy of
        WithProjectileMotion motion innerPattern ->
            let
                unwrappedEnemy =
                    enemy
                        { enemyAttackPattern = innerPattern }

                (updated, shots, newLasers, newGenerator) =
                    updateEnemyAttackReadyBase
                        generator dt targetX targetY unwrappedEnemy

                restoredEnemy =
                    updated
                        { enemyAttackPattern =
                            WithProjectileMotion motion innerPattern
                        }

                updatedShots =
                    map (withProjectileMotion motion) shots
            in
                (restoredEnemy, updatedShots, newLasers, newGenerator)

        _ ->
            updateEnemyAttackReadyBase
                generator dt targetX targetY enemy

updateEnemyAttackReadyBase
    :: StdGen -> Float -> Float -> Float -> Enemy
    -> (Enemy, [Projectile], [Laser], StdGen)

updateEnemyAttackReadyBase generator dt targetX targetY enemy =
    let
        moved = moveEnemy dt enemy

        updateSimpleAttack attack =
            let
                cooldown =
                    max 0 (enemyShotCooldown moved - dt)

                fires = cooldown <= 0 && enemyHP moved > 0

                updated =
                    moved
                        { enemyShotCooldown =
                            if fires
                                then enemyShotInterval moved
                                else cooldown
                        }
            in
                (updated, if fires then attack else [], [], generator)
    in
        case enemyAttackPattern moved of
            pattern@CircularPattern {} ->
                updateSimpleAttack
                    (circularAttack
                        (enemyX moved)
                        (enemyY moved)
                        16 120
                        (circularSize pattern)
                        EnemyProjectile)
                        
            pattern@ConfiguredCircularPattern {} ->
                updateSimpleAttack
                    (circularAttack
                        (enemyX moved)
                        (enemyY moved)
                        (configuredCircularCount pattern)
                        (configuredCircularSpeed pattern)
                        (configuredCircularSize pattern)
                        EnemyProjectile)
            FanPattern {} ->
                let
                    (updated, shots) =
                        updateFanEnemy dt targetX targetY moved
                in
                    (updated, shots, [], generator)

            BeadPattern {} ->
                let
                    (updated, shots) =
                        updateBeadEnemy dt targetX targetY moved
                in
                    (updated, shots, [], generator)

            pattern@WhipPattern {} ->
                let
                    cooldown =
                        max 0 (enemyShotCooldown moved - dt)

                    fires =
                        cooldown <= 0 && enemyHP moved > 0

                    targetAngle =
                        atan2
                            (targetY - enemyY moved)
                            (targetX - enemyX moved)

                    direction =
                        if enemySpiralRemaining moved < 0 then -1 else 1

                    currentOffset = enemySpiralAngle moved

                    nextOffsetRaw =
                        currentOffset
                            + abs (whipAngleStep pattern)
                                * fromIntegral direction

                    limit = abs (whipMaxAngle pattern)

                    (nextOffset, nextDirection) =
                        if nextOffsetRaw >= limit then
                            (limit, -1)
                        else if nextOffsetRaw <= negate limit then
                            (negate limit, 1)
                        else
                            (nextOffsetRaw, direction)

                    updated =
                        moved
                            { enemyShotCooldown =
                                if fires
                                    then enemyShotInterval moved
                                    else cooldown
                            , enemySpiralAngle = nextOffset
                            , enemySpiralRemaining = nextDirection
                            }

                    shots =
                        if fires then
                            [ spiralAttack
                                (enemyX moved)
                                (enemyY moved)
                                (targetAngle + currentOffset)
                                (whipSpeed pattern)
                                (whipSize pattern)
                                EnemyProjectile
                            ]
                        else []
                in
                    (updated, shots, [], generator)

            ExpandingSpiralPattern {} ->
                let
                    (updated, shots) =
                        updateExpandingSpiralEnemy dt moved
                in
                    (updated, shots, [], generator)
            SpinPattern {} ->
                let
                    (updated, shots) =
                        updateSpinEnemy dt moved
                in
                    (updated, shots, [], generator)

            RandomSprayPattern {} ->
                let
                    (updated, shots, newGenerator) =
                        updateRandomSprayEnemy
                            dt targetX targetY generator moved
                in
                    (updated, shots, [], newGenerator)

            pattern@SplitPattern {} ->
                let
                    cooldown =
                        max 0 (enemyShotCooldown moved - dt)

                    fires =
                        cooldown <= 0
                            && enemyHP moved > 0
                            && splitPatternCount pattern > 0

                    updated =
                        moved
                            { enemyShotCooldown =
                                if fires
                                    then enemyShotInterval moved
                                    else cooldown
                            }

                    shots =
                        if fires then
                            let
                                baseAngle =
                                    atan2
                                        (targetY - (enemyY moved))
                                        (targetX - enemyX moved)

                                count = splitPatternCount pattern

                                makeShot i =
                                    let
                                        offset =
                                            if count == 1 then 0
                                            else
                                                fromIntegral i
                                                    / fromIntegral (count - 1)
                                                    - 0.5

                                        angle =
                                            baseAngle
                                                + offset
                                                    * splitPatternSpread pattern

                                        speed = splitPatternSpeed pattern

                                        config =
                                            splitPatternConfig pattern
                                    in
                                        Projectile
                                            { projectileX = enemyX moved
                                            , projectileY = enemyY moved
                                            , projectileVelocityX = speed * cos angle
                                            , projectileVelocityY = speed * sin angle
                                            , projectileSize = splitPatternSize pattern
                                            , projectileOwner = EnemyProjectile
                                            , projectileSkin = RedBullet
                                            , projectileDistanceTravelled = 0
                                            , projectileMotion = ConstantMotion
                                            , projectileSplitConfig = Just config
                                            , projectileSplitTimer = splitDelay config
                                            , projectileGeneration = 0
                                            }
                            in
                                [makeShot i | i <- [0 .. count - 1]]
                        else []
                in
                    (updated, shots, [], generator)

            LaserPattern {} ->
                let
                    cooldown =
                        max 0 (enemyShotCooldown moved - dt)

                    fires =
                        cooldown <= 0 && enemyHP moved > 0

                    updated =
                        moved
                            { enemyShotCooldown =
                                if fires
                                    then enemyShotInterval moved
                                    else cooldown
                            }

                    newLasers =
                        if fires
                            then createLaserVolley
                                (enemyX moved)
                                (enemyY moved)
                                (enemyAttackPattern moved)
                            else []
                in
                    (updated, [], newLasers, generator)
