
module Game.Arena.Types
    ( GridCell(..)
    , ArenaPosition(..)
    , PathWaypoint(..)
    ) where

-- Клетка логической сетки арены
-- Нумерация столбцов и строк начинается с нуля
data GridCell = GridCell
    { gridColumn :: Int
    , gridRow :: Int
    }
    deriving (Eq, Show)

-- Координата задается клеткой или точными игровыми координатами
data ArenaPosition
    = GridPosition GridCell Float Float
    | ExactPosition Float Float
    deriving (Eq, Show)

-- Одна точка заранее заданного маршрута
data PathWaypoint = PathWaypoint
    { waypointPosition :: ArenaPosition
    , waypointSpeed :: Float
    , waypointWait :: Float
    }
    deriving (Eq, Show)
