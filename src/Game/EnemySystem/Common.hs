
module Game.EnemySystem.Common
    ( moveEnemy
    ) where

import Game.EnemySystem.Types

-- W-образная траектория
wPath :: [(Float, Float)]
wPath =
    [ (180, 250)
    , (90, 180)
    , (0, 250)
    , (-90, 180)
    , (-180, 250)
    ]

getWPosition :: Float -> Float -> (Float, Float)
getWPosition progress verticalOffset =
    let
        p = max 0 (min 1 progress)
        segment = min 3 (floor (p * 4))
        localT = p * 4 - fromIntegral segment

        (x1, y1) = wPath !! segment
        (x2, y2) = wPath !! (segment + 1)

        x = x1 + (x2 - x1) * localT
        y = y1 + (y2 - y1) * localT + verticalOffset
    in
        (x, y)

-- Общее движение противников
moveEnemy :: Float -> Enemy -> Enemy
moveEnemy dt enemy
    | enemyHP enemy <= 0 = enemy
    | otherwise =
        case enemyMovement enemy of

            FirebirdScheduled delay nextMovement
                | delay > dt ->
                    enemy
                        { enemyMovement =
                            FirebirdScheduled (delay - dt) nextMovement
                        }
                | otherwise ->
                    enemy { enemyMovement = nextMovement }

            Stationary ->
                enemy

            HorizontalPatrol ->
                moveHorizontally

            WPathMovement ->
                let
                    proposed =
                        enemyPathProgress enemy
                            + enemyPathDirection enemy
                            * enemyPathSpeed enemy
                            * dt

                    (progress, direction)
                        | proposed >= 1 = (1, -1)
                        | proposed <= 0 = (0, 1)
                        | otherwise =
                            (proposed, enemyPathDirection enemy)

                    (x, y) =
                        getWPosition progress
                            (enemyVerticalOffset enemy)
                in
                    enemy
                        { enemyX = x
                        , enemyY = y
                        , enemyPathProgress = progress
                        , enemyPathDirection = direction
                        }

            MoveToPosition targetX targetY speed ->
                moveTowards targetX targetY speed Stationary

            ApproachAttackLeave
                targetX targetY approachSpeed
                exitX exitY exitSpeed ->

                    moveTowards
                        targetX
                        targetY
                        approachSpeed
                        (WaitForAttackThenLeave exitX exitY exitSpeed)

            WaitForAttackThenLeave _ _ _ ->
                enemy

            LeavingAfterAttack exitX exitY exitSpeed ->
                moveTowards
                    exitX
                    exitY
                    exitSpeed
                    (LeavingAfterAttack exitX exitY exitSpeed)

            WaypointMovement points speed index pauseRemaining
                | pauseRemaining > 0 ->
                    enemy
                        { enemyMovement =
                            WaypointMovement
                                points
                                speed
                                index
                                (max 0 (pauseRemaining - dt))
                        }

                | index >= length points ->
                    enemy { enemyMovement = Stationary }

                | otherwise ->
                    let
                        (targetX, targetY, pauseAtPoint) =
                            points !! index

                        dx = targetX - enemyX enemy
                        dy = targetY - enemyY enemy

                        distance = sqrt (dx * dx + dy * dy)
                        step = max 0 speed * dt
                    in
                        if distance <= step || distance == 0 then
                            enemy
                                { enemyX = targetX
                                , enemyY = targetY
                                , enemyMovement =
                                    WaypointMovement
                                        points
                                        speed
                                        (index + 1)
                                        (max 0 pauseAtPoint)
                                }
                        else
                            enemy
                                { enemyX =
                                    enemyX enemy + dx / distance * step
                                , enemyY =
                                    enemyY enemy + dy / distance * step
                                }

    where
        moveTowards targetX targetY speed nextMovement =
            let
                dx = targetX - enemyX enemy
                dy = targetY - enemyY enemy

                distance = sqrt (dx * dx + dy * dy)
                step = max 0 speed * dt
            in
                if distance <= step || distance == 0 then
                    enemy
                        { enemyX = targetX
                        , enemyY = targetY
                        , enemyMovement = nextMovement
                        }
                else
                    enemy
                        { enemyX =
                            enemyX enemy + dx / distance * step
                        , enemyY =
                            enemyY enemy + dy / distance * step
                        }

        moveHorizontally =
            let
                proposed =
                    enemyX enemy
                        + enemyPathDirection enemy
                        * enemyPathSpeed enemy
                        * dt

                (x, direction)
                    | proposed >= 180 = (180, -1)
                    | proposed <= -180 = (-180, 1)
                    | otherwise =
                        (proposed, enemyPathDirection enemy)
            in
                enemy
                    { enemyX = x
                    , enemyPathDirection = direction
                    }
