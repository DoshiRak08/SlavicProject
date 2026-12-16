
module Game.Hazards.Attacks
    ( dispatchHazardAttacks
    ) where

import Data.List (mapAccumL)
import System.Random (StdGen, randomR)

import Game.Attacks
import Game.Attacks.Types
import Game.Combat.Types
import Game.Hazards.Types
import Game.Lasers.Types
import Game.Projectiles.Types

-- Превращает запросы тотемов в реальные снаряды и лазеры
dispatchHazardAttacks
    :: StdGen
    -> Float
    -> Float
    -> [HazardAttackEvent]
    -> ([[Projectile]], [Laser], StdGen)

dispatchHazardAttacks generator targetX targetY events =
    let
        (finalGenerator, results) =
            mapAccumL
                processAttack
                generator
                events

        projectileWaves =
            concatMap fst results

        newLasers =
            concatMap snd results
    in
        (projectileWaves, newLasers, finalGenerator)
    where
        processAttack gen event =
            case attackEventAttack event of
                ProjectileAttack pattern ->
                    let
                        (shots, nextGen) =
                            createHazardProjectiles
                                gen
                                (attackEventX event)
                                (attackEventY event)
                                targetX
                                targetY
                                pattern
                    in
                        ( nextGen
                        , ([shots | not (null shots)], [])
                        )

                LaserAttack pattern phases ->
                    let
                        newLasers =
                            createLaserVolley
                                (attackEventX event)
                                (attackEventY event)
                                pattern

                        rotatedLasers =
                            [ laser
                                { activeLaserRotationPhases = phases
                                }
                            | laser <- newLasers
                            ]
                    in
                        (gen, ([], rotatedLasers))


-- Создает один залп снарядов по заданному шаблону
createHazardProjectiles
    :: StdGen
    -> Float
    -> Float
    -> Float
    -> Float
    -> AttackPattern
    -> ([Projectile], StdGen)

createHazardProjectiles generator x y targetX targetY pattern =
    case pattern of
        WithProjectileMotion motion innerPattern ->
            let
                (shots, newGenerator) =
                    createHazardProjectiles
                        generator x y targetX targetY innerPattern
            in
                (map (withProjectileMotion motion) shots, newGenerator)
                
        CircularPattern size ->
            ( circularAttack
                x y 16 120 size EnemyProjectile
            , generator
            )

        FanPattern
            { fanSize = size
            , fanCount = count
            , fanSpread = spread
            , fanSpeed = speed
            } ->
            ( fanAttack
                x y targetX targetY
                count spread speed size EnemyProjectile
            , generator
            )

        pattern@ExpandingSpiralPattern {} ->
            let
                count =
                    if spiralCount pattern <= 8 then 8 else 16
                makeShot index =
                    let
                        angle =
                            spiralInitialAngle pattern
                                + spiralDirection pattern
                                    * 2 * pi * fromIntegral index
                                        / fromIntegral count
                    in
                        withProjectileMotion
                            (SpiralMotion
                                x
                                y
                                angle
                                0
                                (spiralDirection pattern
                                    * abs (spiralRotationSpeed pattern))
                                (spiralMotion pattern))
                            (spiralAttack
                                x y angle
                                (spiralSpeed pattern)
                                (spiralSize pattern)
                                EnemyProjectile)
            in
                (map makeShot [0 .. count - 1], generator)

        RandomSprayPattern count _ mode spread minSpeed maxSpeed size ->
            createRandomSpray
                generator x y targetX targetY
                count mode spread minSpeed maxSpeed size

        BeadPattern count _ _ initialSpeed firstFastCount
            speedDecrease minimumSpeed changeDistance transitionDistance size ->
                let
                    directionAngle =
                        atan2 (targetY - y) (targetX - x)

                    dirX = cos directionAngle
                    dirY = sin directionAngle

                    makeBead index =
                        let
                            finalSpeed =
                                if index < firstFastCount then
                                    initialSpeed
                                else
                                    max minimumSpeed
                                        (initialSpeed
                                            - speedDecrease
                                                * fromIntegral
                                                    (index - firstFastCount + 1))

                            motion =
                                BeadMotion
                                    initialSpeed
                                    finalSpeed
                                    changeDistance
                                    transitionDistance
                        in
                            beadAttack
                                x y dirX dirY
                                initialSpeed size motion EnemyProjectile
                in
                    ( [ makeBead i | i <- [0 .. max 0 count - 1] ]
                    , generator
                    )

        SplitPattern count spread speed size config ->
            let
                baseAngle =
                    atan2 (targetY - y) (targetX - x)

                makeShot i =
                    let
                        offset =
                            if count <= 1 then 0
                            else
                                fromIntegral i / fromIntegral (count - 1)
                                    - 0.5

                        angle = baseAngle + offset * spread
                    in
                        Projectile
                            { projectileX = x
                            , projectileY = y
                            , projectileVelocityX = speed * cos angle
                            , projectileVelocityY = speed * sin angle
                            , projectileSize = size
                            , projectileOwner = EnemyProjectile
                            , projectileSkin = RedBullet
                            , projectileDistanceTravelled = 0
                            , projectileMotion = ConstantMotion
                            , projectileSplitConfig = Just config
                            , projectileSplitTimer = splitDelay config
                            , projectileGeneration = 0
                            }
            in
                ( [ makeShot i | i <- [0 .. max 0 count - 1] ]
                , generator
                )

        LaserPattern {} ->
            ([], generator)

-- Создаёт случайный залп
createRandomSpray
    :: StdGen
    -> Float
    -> Float
    -> Float
    -> Float
    -> Int
    -> RandomSprayMode
    -> Float
    -> Float
    -> Float
    -> ProjectileSize
    -> ([Projectile], StdGen)

createRandomSpray generator x y targetX targetY count mode spread minSpeed maxSpeed size =
    go [0 .. max 0 count - 1] generator
    where
        targetAngle =
            atan2 (targetY - y) (targetX - x)

        go [] gen =
            ([], gen)

        go (_ : remaining) gen =
            let
                (angle, gen1) =
                    case mode of
                        PureRandom ->
                            randomR (0, 2 * pi) gen

                        RandomAim ->
                            let
                                (offset, nextGen) =
                                    randomR
                                        (negate (spread / 2), spread / 2)
                                        gen
                            in
                                (targetAngle + offset, nextGen)

                (speed, gen2) =
                    randomR (minSpeed, maxSpeed) gen1

                shot =
                    spiralAttack
                        x y angle speed size EnemyProjectile

                (rest, finalGen) =
                    go remaining gen2
            in
                (shot : rest, finalGen)
