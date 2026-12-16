
module Game.Arena
    ( arenaWidth
    , arenaHeight
    , arenaLeft
    , arenaRight
    , arenaTop
    , arenaBottom
    ) where

-- Логические размеры игровой арены. Не зависят от разрешения монитора
arenaWidth :: Float
arenaWidth = 590

arenaHeight :: Float
arenaHeight = 690

-- Границы арены в игровых координатах
arenaLeft :: Float
arenaLeft = negate (arenaWidth / 2)

arenaRight :: Float
arenaRight = arenaWidth / 2

arenaTop :: Float
arenaTop = arenaHeight / 2

arenaBottom :: Float
arenaBottom = negate (arenaHeight / 2)
