module Game.EnemySystem.LevelOneSchedule
    ( ScheduledSpawn(..)
    , levelOneSchedule
    , spawnEventsDue
    ) where

import Game.EnemySystem.Types
    ( Enemy(..)
    , EnemyMovement(..)
    )
import Game.Enemies.Leshachok
    ( LeshachokConfig(..)
    , leshachokConstantSpeedConfig
    , leshachokDistanceAccelerationConfig
    , leshachokTimeAccelerationConfig
    , createLeshachokWithConfig
    )
import Game.Enemies.Kikimora
    ( KikimoraConfig(..)
    , defaultKikimoraConfig
    , createKikimoraGroupWithConfig
    )
import Game.Enemies.Firebird
    ( firebirdCrossingConfig
    , firebirdCrossingReverseConfig
    , createFirebirdGroup
    )   
import Game.Enemies.Domovoy
    ( DomovoyConfig(..)
    , defaultDomovoyConfig
    , createDomovoy
    )
import Game.Enemies.Upyr
    ( UpyrConfig(..)
    , defaultUpyrConfig
    , createUpyr
    )
import Game.Projectiles.Types (ProjectileSize(..))

-- Одно событие расписания. Время задается в секундах от начала уровня.
-- В одном событии может появиться один враг или целая группа.
data ScheduledSpawn = ScheduledSpawn
    { scheduledSpawnTime :: Float
    , scheduledEnemies :: [Enemy]
    }

-- ВРЕМЕННОЕ ТЕСТОВОЕ РАСПИСАНИЕ
levelOneSchedule :: [ScheduledSpawn]
levelOneSchedule =
    [ ScheduledSpawn
        { scheduledSpawnTime = 2
        , scheduledEnemies =
            [ createLeshachokWithConfig
                (leshachokConstantSpeedConfig
                    { leshachokSpawnX = -300
                    , leshachokTargetX = -125
                    , leshachokMovementSpeed = 175
                    , leshachokAttackCooldown = 2
                    })
            , createLeshachokWithConfig
                (leshachokConstantSpeedConfig
                    { leshachokSpawnX = -250
                    , leshachokTargetX = -175
                    , leshachokMovementSpeed = 175
                    , leshachokAttackCooldown = 2
                    })
            ]
        }

    , ScheduledSpawn
            { scheduledSpawnTime = 4
            , scheduledEnemies =
                [ createLeshachokWithConfig
                    (leshachokConstantSpeedConfig
                        { leshachokSpawnX = -300
                        , leshachokTargetX = 0
                        , leshachokMovementSpeed = 175
                        , leshachokAttackCooldown = 4
                        })
                , createLeshachokWithConfig
                    (leshachokConstantSpeedConfig
                        { leshachokSpawnX = -250
                        , leshachokTargetX = -75
                        , leshachokMovementSpeed = 175
                        , leshachokAttackCooldown = 4
                        })
                ]
            }

    , ScheduledSpawn
            { scheduledSpawnTime = 6
            , scheduledEnemies =
                [ createLeshachokWithConfig
                    (leshachokConstantSpeedConfig
                        { leshachokSpawnX = 300
                        , leshachokTargetX = 25
                        , leshachokMovementSpeed = 175
                        , leshachokAttackCooldown = 4
                        })
                , createLeshachokWithConfig
                    (leshachokConstantSpeedConfig
                        { leshachokSpawnX = 250
                        , leshachokTargetX = 75
                        , leshachokMovementSpeed = 175
                        , leshachokAttackCooldown = 4
                        })
                ]
            }

    , ScheduledSpawn
            { scheduledSpawnTime = 8
            , scheduledEnemies =
                [ createLeshachokWithConfig
                    (leshachokConstantSpeedConfig
                        { leshachokSpawnX = 250
                        , leshachokTargetX = 75
                        , leshachokTargetY = 225
                        , leshachokMovementSpeed = 175
                        , leshachokAttackCooldown = 4
                        })
                ]
            }

    , ScheduledSpawn
            { scheduledSpawnTime = 11
            , scheduledEnemies =
                [ createLeshachokWithConfig
                    (leshachokConstantSpeedConfig
                        { leshachokSpawnX = 0
                        , leshachokTargetX = 0
                        , leshachokTargetY = 225
                        , leshachokMovementSpeed = 125
                        , leshachokAttackCooldown = 6
                        })
                ]
            }

    , ScheduledSpawn
        { scheduledSpawnTime = 13.7
        , scheduledEnemies =
            [ (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = -300
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (-150) 200 300
                        (-150) 400 250
                }
            , (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = 275
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (150) 235 300
                        (150) 400 250
                }
            ]
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 15.5
        , scheduledEnemies =
            [ (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = -200
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (-75) 215 300
                        (-75) 400 250
                }
            , (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = 200
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        75 220 300
                        75 400 250
                }
                ]
            }

    , ScheduledSpawn
        { scheduledSpawnTime = 17.3
        , scheduledEnemies =
            [ (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = -100
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (-100) 260 300
                        (-100) 400 250
                }
            , (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = 100
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (100) 260 300
                        (100) 400 250
                }
                ]
            }

    , ScheduledSpawn
        { scheduledSpawnTime = 18
        , scheduledEnemies =
            [ (createLeshachokWithConfig
                (leshachokTimeAccelerationConfig
                    { leshachokSpawnX = 0
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        0 275 250
                        0 400 250
                }
            , (createLeshachokWithConfig
                (leshachokTimeAccelerationConfig
                    { leshachokSpawnX = 250
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        250 250 250
                        250 400 250
                }
            , (createLeshachokWithConfig
                (leshachokTimeAccelerationConfig
                    { leshachokSpawnX = -270
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (-270) 225 250
                        (-270) 400 250
                }
                ]
            }

    , ScheduledSpawn
        { scheduledSpawnTime = 21
        , scheduledEnemies =
            [ (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = -260
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (-260) 300 250
                        (-260) (-400) 250
                }
            , createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = -20
                    })
            , (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = 220
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        220 300 250
                        220 (-400) 250
                }
                ]
            }

    , ScheduledSpawn
        { scheduledSpawnTime = 25
        , scheduledEnemies =
            [ (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = -120
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (-270) 300 250
                        (-270) 400 250
                }
            , (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = -200
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (-100) 265 250
                        (-100) 400 250
                }
            , createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = 270
                    , leshachokTargetX = 170
                    , leshachokTargetY = 230
                    , leshachokMovementSpeed = 175
                    , leshachokAttackCooldown = 2
                    })
                ]
            }

    , ScheduledSpawn
        { scheduledSpawnTime = 32
        , scheduledEnemies =
            [ (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = 150
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        150 300 200
                        150 400 250
                }
            , (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = -150
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (-150) 300 200
                        (-150) 400 250
                }
            , (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = 270
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        270 230 200
                        270 400 250
                }
                ]
            }

    , ScheduledSpawn
        { scheduledSpawnTime = 34
        , scheduledEnemies =
            [ (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = -150
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (-150) 300 200
                        (-150) 400 250
                }
            , (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = 150
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (150) 300 200
                        (150) 400 250
                }
            , (createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = -270
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (-270) 230 200
                        (-270) 400 250
                }
                ]
            }

    , ScheduledSpawn
        { scheduledSpawnTime = 39
        , scheduledEnemies =
            [ createLeshachokWithConfig
                (leshachokTimeAccelerationConfig
                    { leshachokSpawnX = -250
                    , leshachokTargetX = -200
                    , leshachokTargetY = 300
                    , leshachokMovementSpeed = 175
                    , leshachokAttackCooldown = 1.5
                    })
            , createLeshachokWithConfig
                (leshachokTimeAccelerationConfig
                    { leshachokSpawnX = 250
                    , leshachokTargetX = 200
                    , leshachokTargetY = 300
                    , leshachokMovementSpeed = 170
                    , leshachokAttackCooldown = 1.5
                    })
                ]
            }

    , ScheduledSpawn
        { scheduledSpawnTime = 44
        , scheduledEnemies =
            createKikimoraGroupWithConfig
                (defaultKikimoraConfig
                    { kikimoraFormationSpacing = 90
                    , kikimoraMovementSpeed = 225                
                    , kikimoraSpawnY = 390
                    , kikimoraFirstStopX = 270
                    , kikimoraFirstStopY = 172
                    , kikimoraSecondStopX = 270
                    , kikimoraSecondStopY = -70
                    })
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 47
        , scheduledEnemies =
            createKikimoraGroupWithConfig
                (defaultKikimoraConfig
                    { kikimoraFormationSpacing = 60
                    , kikimoraMovementSpeed = 225                
                    , kikimoraSpawnY = 390
                    , kikimoraFirstStopX = 200
                    , kikimoraFirstStopY = 100
                    , kikimoraSecondStopX = 260
                    , kikimoraSecondStopY = -120
                    })
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 50
        , scheduledEnemies =
            createKikimoraGroupWithConfig
                (defaultKikimoraConfig
                    { kikimoraFormationSpacing = 30
                    , kikimoraMovementSpeed = 225                
                    , kikimoraSpawnY = 390
                    , kikimoraFirstStopX = 100
                    , kikimoraFirstStopY = 130
                    , kikimoraSecondStopX = 170
                    , kikimoraSecondStopY = -90
                    })
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 55
        , scheduledEnemies =
            createKikimoraGroupWithConfig
                (defaultKikimoraConfig
                    { kikimoraFormationSpacing = 45
                    , kikimoraMovementSpeed = 225                
                    , kikimoraSpawnY = 390
                    , kikimoraFirstStopX = 20
                    , kikimoraFirstStopY = 100
                    , kikimoraSecondStopX = 250
                    , kikimoraSecondStopY = -120
                    })
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 55
        , scheduledEnemies =
            createKikimoraGroupWithConfig
                (defaultKikimoraConfig
                    { kikimoraFormationSpacing = 45
                    , kikimoraMovementSpeed = 225                
                    , kikimoraSpawnY = 390
                    , kikimoraFirstStopX = 250
                    , kikimoraFirstStopY = 100
                    , kikimoraSecondStopX = 20
                    , kikimoraSecondStopY = -120
                    })
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 60
        , scheduledEnemies =
            createFirebirdGroup
                [ firebirdCrossingConfig
                , firebirdCrossingReverseConfig
                , firebirdCrossingConfig
                , firebirdCrossingReverseConfig
                , firebirdCrossingConfig
                , firebirdCrossingReverseConfig
                , firebirdCrossingConfig
                , firebirdCrossingReverseConfig
                , firebirdCrossingConfig
                , firebirdCrossingReverseConfig
                , firebirdCrossingConfig
                , firebirdCrossingReverseConfig
                ]
                0.75
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 70
        , scheduledEnemies =
            [ (createDomovoy
                (defaultDomovoyConfig
                    { domovoySpawnX = -175
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (-175) 220 300
                        (-175) 400 300
                }
            , (createDomovoy
                (defaultDomovoyConfig
                    { domovoySpawnX = 0
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        0 200 300
                        0 400 300
                }
            , (createDomovoy
                (defaultDomovoyConfig
                    { domovoySpawnX = 175
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        175 200 300
                        175 400 300
                }
            ]
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 73
        , scheduledEnemies =
            [ (createDomovoy
                (defaultDomovoyConfig
                    { domovoySpawnX = -175
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (-175) 220 300
                        (-175) 400 300
                }
            , (createDomovoy
                (defaultDomovoyConfig
                    { domovoySpawnX = 0
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        0 200 300
                        0 400 300
                }
            , (createDomovoy
                (defaultDomovoyConfig
                    { domovoySpawnX = 175
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        175 200 300
                        175 400 300
                }
            ]
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 76
        , scheduledEnemies =
            [ (createDomovoy
                (defaultDomovoyConfig
                    { domovoySpawnX = -175
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        (-175) 220 300
                        (-175) 400 300
                }
            , (createDomovoy
                (defaultDomovoyConfig
                    { domovoySpawnX = 0
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        0 200 300
                        0 400 300
                }
            , (createDomovoy
                (defaultDomovoyConfig
                    { domovoySpawnX = 175
                    }))
                { enemyMovement =
                    ApproachAttackLeave
                        175 200 300
                        175 400 300
                }
            ]
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 83
        , scheduledEnemies =
            [ createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = 300
                    , leshachokTargetX = 150
                    })
            , createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = -300
                    , leshachokTargetX = -200
                    })
            , createLeshachokWithConfig
                (leshachokConstantSpeedConfig
                    { leshachokSpawnX = 200
                    , leshachokTargetX = 125
                    , leshachokMovementSpeed = 200
                    , leshachokAttackCooldown = 3
                    })
            ]
            ++ createKikimoraGroupWithConfig
                (defaultKikimoraConfig
                    { kikimoraGroupSize = 8
                    })
            ++
            [ createDomovoy defaultDomovoyConfig ]
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 86
        , scheduledEnemies =
            [ createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = -300
                    , leshachokTargetX = -150
                    })
            , createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = 300
                    , leshachokTargetX = 150
                    })
            ]
            ++ createKikimoraGroupWithConfig
                (defaultKikimoraConfig
                    { kikimoraGroupSize = 4
                    })
            ++
            [ createDomovoy defaultDomovoyConfig ]
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 93
        , scheduledEnemies =
            [ createLeshachokWithConfig
                (leshachokConstantSpeedConfig
                    { leshachokSpawnX = 300
                    , leshachokTargetX = 150
                    })
            , createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = 75
                    , leshachokTargetX = 150
                    })
            ]
            ++ createKikimoraGroupWithConfig
                (defaultKikimoraConfig
                    { kikimoraGroupSize = 4
                    })
            ++
            [ createDomovoy defaultDomovoyConfig ]
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 98
        , scheduledEnemies =
            [ createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = 200
                    , leshachokTargetX = 50
                    })
            , createLeshachokWithConfig
                (leshachokDistanceAccelerationConfig
                    { leshachokSpawnX = -200
                    , leshachokTargetX = -50
                    })
            ]
            ++ createKikimoraGroupWithConfig
                (defaultKikimoraConfig
                    { kikimoraGroupSize = 16
                    })
            ++
            [ createDomovoy defaultDomovoyConfig ]
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 99
        , scheduledEnemies =
            [ createLeshachokWithConfig
                (leshachokConstantSpeedConfig
                    { leshachokSpawnX = 100
                    , leshachokTargetX = 175
                    })
            , createLeshachokWithConfig
                (leshachokConstantSpeedConfig
                    { leshachokSpawnX = -100
                    , leshachokTargetX = -175
                    })
            ]
            ++ createKikimoraGroupWithConfig
                (defaultKikimoraConfig
                    { kikimoraGroupSize = 8
                    })
            ++
            [ createDomovoy defaultDomovoyConfig ]
        }

    , ScheduledSpawn
        { scheduledSpawnTime = 175
        , scheduledEnemies =
            [ createUpyr
                (defaultUpyrConfig
                    { upyrSpawnX = 0
                    , upyrX = 0
                    , upyrY = 150
                    , upyrHealth = 50
                    , upyrMovementSpeed = 60
                    , upyrAttackCooldown = 1.5
                    })
            , createUpyr
                (defaultUpyrConfig
                    { upyrSpawnX = -200
                    , upyrX = -200
                    , upyrY = 200
                    , upyrHealth = 50
                    , upyrMovementSpeed = 55
                    , upyrAttackCooldown = 1.5
                    })
            , createUpyr
                (defaultUpyrConfig
                    { upyrSpawnX = 185
                    , upyrX = 185
                    , upyrY = 250
                    , upyrHealth = 50
                    , upyrMovementSpeed = 50
                    , upyrAttackCooldown = 2
                    })
            ]
        }
    , ScheduledSpawn
        { scheduledSpawnTime = 200
        , scheduledEnemies =
            [ createDomovoy
                (defaultDomovoyConfig
                    { domovoySpawnX = 0
                    , domovoySpawnY = 380
                    , domovoyX = 0
                    , domovoyY = 300
                    , domovoyMovementSpeed = 25
                    , domovoyHealth = 100
                    , domovoyBulletCount = 16
                    , domovoyBulletSpeed = 250
                    , domovoyBulletSize = Medium
                    , domovoyInitialAngle = pi
                    , domovoyDirection = 1
                    , domovoyFinalBulletSpeed = 150
                    , domovoySlowdownStart = 0.5
                    , domovoySlowdownDuration = 0.7
                    , domovoyBurstCount = 200
                    , domovoyBurstInterval = 0.1
                    , domovoyRotationStep = pi / 34
                    , domovoyAttackCooldown = 4
                    })
            ]
        }
    ]

-- Возвращает всех врагов, чье время уже наступило, и новый индекс.
-- Проверка через <=, а не равенство: событие не потеряется между кадрами.
spawnEventsDue :: Float -> Int -> ([Enemy], Int)
spawnEventsDue elapsed currentIndex =
    let
        remainingEvents = drop currentIndex levelOneSchedule
        dueEvents =
            takeWhile
                ((<= elapsed) . scheduledSpawnTime)
                remainingEvents
        spawnedEnemies = concatMap scheduledEnemies dueEvents
    in
        (spawnedEnemies, currentIndex + length dueEvents)
