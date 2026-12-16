module Game.Hazards.LevelOne
    ( levelOneHazardEvents
    ) where

import Graphics.Gloss (makeColor)

import Game.Hazards.Types
import Game.Attacks.Types
import Game.Projectiles.Types
import Game.Lasers.Types

levelOneHazardEvents :: [HazardEvent]
levelOneHazardEvents =
    [
        -- ТОТЕМ №1: один вращающийся troll-лазер
        HazardEvent
            { hazardEventId = 2
            , hazardTrigger = AtLevelTime 130
            , hazardPosition = ExactPosition 0 50
            , hazardScript =
                [ Wait 0.5
                , PerformAttack
                    (LaserAttack
                        (LaserPattern
                            { patternLaserCount = 1
                            , patternLaserSpread = 0
                            , patternLaserDirectionAngle = 0
                            , patternLaserMode = StraightLaser
                            , patternLaserSweepAngle = 0
                            , patternLaserLength = 700
                            , patternLaserVisualWidth = 25
                            , patternLaserHitboxWidth = 25
                            , patternLaserDelay = 1.5
                            , patternLaserExpansionSpeed = 80
                            , patternLaserDuration = 39
                            , patternLaserFadeDuration = 2
                            , patternLaserSweepDuration = 0
                            , patternLaserColor = makeColor 0.3 0.8 1 1
                            }
                        )
                        [ LaserRotationPhase 14 1 5.5 
                        , LaserRotationPhase 7 (-1.5) (-4)
                        , LaserRotationPhase 2 2 2
                        , LaserRotationPhase 2 (-2) (-2)
                        , LaserRotationPhase 2 2 2
                        , LaserRotationPhase 1 (-1.5) (-1.5)
                        , LaserRotationPhase 0.5 4 4
                        , LaserRotationPhase 0.8 (-3.5) (-4)
                        , LaserRotationPhase 2 1 2
                        , LaserRotationPhase 6 (-1.5) (-5)
                        ]
                    )
                , Wait 41.5
                , Despawn
                ]
            } ,

        -- ТОТЕМ №2: несколько появляющихся тотемов
        HazardEvent
            { hazardEventId = 3
            , hazardTrigger = AtLevelTime 110
            , hazardPosition = ExactPosition 0 190
            , hazardScript =
                [ Wait 0.5
                , PerformAttack
                    (LaserAttack
                        (LaserPattern
                            { patternLaserCount = 40
                            , patternLaserSpread = 2 * pi
                            , patternLaserDirectionAngle = pi / 2
                            , patternLaserMode = StraightLaser
                            , patternLaserSweepAngle = 0
                            , patternLaserLength = 1000
                            , patternLaserVisualWidth = 8
                            , patternLaserHitboxWidth = 8
                            , patternLaserDelay = 0.8
                            , patternLaserExpansionSpeed = 20
                            , patternLaserDuration = 0.8
                            , patternLaserFadeDuration = 1
                            , patternLaserSweepDuration = 1
                            , patternLaserColor = makeColor 0.8 0.35 1 1
                            }
                        )
                        [ LaserRotationPhase 0.8 0 0 ]
                    )
                , Wait 2
                , Despawn
                ]
            } ,

        HazardEvent
            { hazardEventId = 4
            , hazardTrigger = AtLevelTime 112
            , hazardPosition = ExactPosition 200 0
            , hazardScript =
                [ Wait 0.5
                , PerformAttack
                    (LaserAttack
                        (LaserPattern
                            { patternLaserCount = 40
                            , patternLaserSpread = 2 * pi
                            , patternLaserDirectionAngle = pi / 6
                            , patternLaserMode = StraightLaser
                            , patternLaserSweepAngle = 0
                            , patternLaserLength = 1000
                            , patternLaserVisualWidth = 8
                            , patternLaserHitboxWidth = 8
                            , patternLaserDelay = 0.8
                            , patternLaserExpansionSpeed = 20
                            , patternLaserDuration = 0.8
                            , patternLaserFadeDuration = 1
                            , patternLaserSweepDuration = 1
                            , patternLaserColor = makeColor 0.8 0.35 1 1
                            }
                        )
                        [ LaserRotationPhase 0.8 0 0 ]
                    )
                , Wait 2
                , Despawn
                ]
            } ,

        HazardEvent
            { hazardEventId = 5
            , hazardTrigger = AtLevelTime 114
            , hazardPosition = ExactPosition (-150) 300
            , hazardScript =
                [ Wait 0.5
                , PerformAttack
                    (LaserAttack
                        (LaserPattern
                            { patternLaserCount = 50
                            , patternLaserSpread = 2 * pi
                            , patternLaserDirectionAngle = pi / 2
                            , patternLaserMode = StraightLaser
                            , patternLaserSweepAngle = 0
                            , patternLaserLength = 1000
                            , patternLaserVisualWidth = 8
                            , patternLaserHitboxWidth = 8
                            , patternLaserDelay = 0.8
                            , patternLaserExpansionSpeed = 20
                            , patternLaserDuration = 0.8
                            , patternLaserFadeDuration = 1
                            , patternLaserSweepDuration = 1
                            , patternLaserColor = makeColor 0.8 0.35 1 1
                            }
                        )
                        [ LaserRotationPhase 0.8 0 0 ]
                    )
                , Wait 2
                , Despawn
                ]
            } ,

        HazardEvent
            { hazardEventId = 6
            , hazardTrigger = AtLevelTime 116
            , hazardPosition = ExactPosition 50 1
            , hazardScript =
                [ Wait 0.5
                , PerformAttack
                    (LaserAttack
                        (LaserPattern
                            { patternLaserCount = 60
                            , patternLaserSpread = 2 * pi
                            , patternLaserDirectionAngle = pi / 4
                            , patternLaserMode = StraightLaser
                            , patternLaserSweepAngle = 0
                            , patternLaserLength = 1000
                            , patternLaserVisualWidth = 8
                            , patternLaserHitboxWidth = 8
                            , patternLaserDelay = 0.8
                            , patternLaserExpansionSpeed = 20
                            , patternLaserDuration = 0.8
                            , patternLaserFadeDuration = 1
                            , patternLaserSweepDuration = 1
                            , patternLaserColor = makeColor 0.8 0.35 1 1
                            }
                        )
                        [ LaserRotationPhase 0.8 0 0 ]
                    )
                , Wait 2
                , Despawn
                ]
            } ,

        HazardEvent
            { hazardEventId = 7
            , hazardTrigger = AtLevelTime 118
            , hazardPosition = ExactPosition 270 310
            , hazardScript =
                [ Wait 0.5
                , PerformAttack
                    (LaserAttack
                        (LaserPattern
                            { patternLaserCount = 70
                            , patternLaserSpread = 2 * pi
                            , patternLaserDirectionAngle = pi / 3
                            , patternLaserMode = StraightLaser
                            , patternLaserSweepAngle = 0
                            , patternLaserLength = 1000
                            , patternLaserVisualWidth = 8
                            , patternLaserHitboxWidth = 8
                            , patternLaserDelay = 0.8
                            , patternLaserExpansionSpeed = 20
                            , patternLaserDuration = 0.8
                            , patternLaserFadeDuration = 1.2
                            , patternLaserSweepDuration = 1
                            , patternLaserColor = makeColor 0.8 0.35 1 1
                            }
                        )
                        [ LaserRotationPhase 0.8 0 0 ]
                    )
                , Wait 2
                , Despawn
                ]
            } ,

        HazardEvent
            { hazardEventId = 8
            , hazardTrigger = AtLevelTime 120
            , hazardPosition = ExactPosition 0 260
            , hazardScript =
                [ Wait 0.5
                , PerformAttack
                    (LaserAttack
                        (LaserPattern
                            { patternLaserCount = 50
                            , patternLaserSpread = 2 * pi
                            , patternLaserDirectionAngle = pi / 2
                            , patternLaserMode = StraightLaser
                            , patternLaserSweepAngle = 0
                            , patternLaserLength = 1000
                            , patternLaserVisualWidth = 8
                            , patternLaserHitboxWidth = 8
                            , patternLaserDelay = 0.8
                            , patternLaserExpansionSpeed = 20
                            , patternLaserDuration = 5
                            , patternLaserFadeDuration = 1
                            , patternLaserSweepDuration = 1
                            , patternLaserColor = makeColor 0.8 0.35 1 1
                            }
                        )
                        [ LaserRotationPhase 5 0.1 0.2 ]
                    )
                , Wait 7
                , Despawn
                ]
            } 
    ]
