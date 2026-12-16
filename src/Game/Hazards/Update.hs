
module Game.Hazards.Update
    ( updateHazardScheduler
    , updateHazardScripts
    ) where

import Game.Hazards.Types
import Game.Hazards.Grid (resolveHazardPosition)

-- Запускает события, время которых уже наступило
updateHazardScheduler
    :: Float
    -> [HazardEvent]
    -> ([HazardEvent], [Hazard])

updateHazardScheduler currentTime events =
    foldr processEvent ([], []) events
    where
        processEvent event (remaining, spawned) =
            case hazardTrigger event of
                AtLevelTime triggerTime
                    | triggerTime <= currentTime ->
                        case resolveHazardPosition
                            (hazardPosition event) of

                            Nothing ->
                                (remaining, spawned)

                            Just (x, y) ->
                                let newHazard =
                                        Hazard
                                            { hazardId =
                                                hazardEventId event
                                            , hazardX = x
                                            , hazardY = y
                                            , hazardActions =
                                                hazardScript event
                                            , hazardActionElapsed = 0
                                            , hazardAge = 0
                                            , hazardDespawnElapsed = Nothing
                                            }
                                in
                                    (remaining, newHazard : spawned)

                _ ->
                    (event : remaining, spawned)

-- Обновляет сценарии всех активных тотемов
updateHazardScripts
    :: Float
    -> [Hazard]
    -> ([Hazard], [HazardAttackEvent])

updateHazardScripts dt hazards =
    foldr processHazard ([], []) hazards
    where
        processHazard hazard (remaining, attacks) =
            case advanceHazard dt
                (hazard
                    { hazardAge = hazardAge hazard + max 0 dt
                    }) of
    
                (Nothing, newAttacks) ->
                    (remaining, newAttacks ++ attacks)

                (Just updated, newAttacks) ->
                    (updated : remaining, newAttacks ++ attacks)


-- Выполняет последовательность действий одного тотема
advanceHazard
    :: Float
    -> Hazard
    -> (Maybe Hazard, [HazardAttackEvent])

advanceHazard dt hazard =
    runActions
        (hazardActions hazard)
        (hazardActionElapsed hazard)
        (max 0 dt)
        []
    where
        despawnDuration = 0.7

        runActions [] _ time attacks =
            case hazardDespawnElapsed hazard of
                Nothing ->
                    (Nothing, attacks)

                Just elapsed ->
                    let
                        newElapsed = elapsed + time
                    in
                        if newElapsed >= despawnDuration then
                            (Nothing, attacks)
                        else
                            ( Just hazard
                                { hazardDespawnElapsed =
                                    Just newElapsed
                                }
                            , attacks
                            )

        runActions (action : remaining) elapsed time attacks =
            case action of
                Wait duration ->
                    let
                        waitRemaining =
                            max 0 (duration - elapsed)
                    in
                        if time < waitRemaining then
                            ( Just hazard
                                { hazardActions = action : remaining
                                , hazardActionElapsed = elapsed + time
                                }
                            , attacks
                            )
                        else
                            runActions
                                remaining
                                0
                                (time - waitRemaining)
                                attacks

                PerformAttack attack ->
                    let
                        request =
                            HazardAttackEvent
                                { attackEventHazardId = hazardId hazard
                                , attackEventX = hazardX hazard
                                , attackEventY = hazardY hazard
                                , attackEventAttack = attack
                                }
                    in
                        runActions
                            remaining
                            0
                            time
                            (attacks ++ [request])

                Despawn ->
                    ( Just hazard
                        { hazardActions = []
                        , hazardActionElapsed = 0
                        , hazardDespawnElapsed = Just 0
                        }
                    , attacks
                    )
