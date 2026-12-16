
module Game.Hazards.Grid
    ( hazardGridColumns
    , hazardGridRows
    , gridCellWidth
    , gridCellHeight
    , gridCellCenter
    , resolveHazardPosition
    ) where

import Game.Arena
import Game.Arena.Types
import Game.Hazards.Types

hazardGridColumns :: Int
hazardGridColumns = 10

hazardGridRows :: Int
hazardGridRows = 14

gridCellWidth :: Float
gridCellWidth =
    arenaWidth / fromIntegral hazardGridColumns

gridCellHeight :: Float
gridCellHeight =
    arenaHeight / fromIntegral hazardGridRows

-- Возвращает центр клетки в логических координатах арены
gridCellCenter :: GridCell -> Maybe (Float, Float)
gridCellCenter (GridCell column row)
    | column < 0 || column >= hazardGridColumns = Nothing
    | row < 0 || row >= hazardGridRows = Nothing
    | otherwise =
        Just
            ( arenaLeft
                + (fromIntegral column + 0.5) * gridCellWidth
            , arenaTop
                - (fromIntegral row + 0.5) * gridCellHeight
            )

-- Преобразует позицию тотема в координаты арены
resolveHazardPosition :: ArenaPosition -> Maybe (Float, Float)
resolveHazardPosition position =
    case position of
        GridPosition cell offsetX offsetY ->
            case gridCellCenter cell of
                Nothing -> Nothing
                Just (x, y) ->
                    Just (x + offsetX, y + offsetY)

        ExactPosition x y ->
            Just (x, y)
