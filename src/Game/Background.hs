module Game.Background
    ( drawLevelOneBackground
    , levelOneBackgroundHeight
    , levelOneBackgroundScrollDistance
    , levelOneBackgroundScrollSpeed
    ) where

import Graphics.Gloss
import Game.Arena (arenaWidth, arenaHeight)

-- Размер утверждённого assets/backgroundsLevel1/level1.png.
-- PNG масштабируется по ширине игровой арены без изменения пропорций.
levelOneBackgroundHeight :: Float
levelOneBackgroundHeight = 8103 * arenaWidth / 948

-- Расстояние между начальным и конечным положениями:
-- в начале нижний край изображения совпадает с нижним краем экрана,
-- в конце верхний край изображения совпадает с верхним краем экрана.
levelOneBackgroundScrollDistance :: Float
levelOneBackgroundScrollDistance =
    max 0 (levelOneBackgroundHeight - arenaHeight)

-- Полный путь фона проходится за длительность музыки (198 секунд).
levelOneBackgroundScrollSpeed :: Float
levelOneBackgroundScrollSpeed =
    levelOneBackgroundScrollDistance / 198

-- Стартуем с нижнего края PNG и постепенно прокручиваем изображение вверх.
drawLevelOneBackground :: Picture -> Float -> Float -> Picture
drawLevelOneBackground backgroundImage imageHeight scrollOffset =
    pictures
        [ color (makeColor 0.055 0.075 0.065 1) $
            rectangleSolid arenaWidth arenaHeight
        , translate 0 (-arenaHeight / 2 + imageHeight / 2 - scrollOffset)
            backgroundImage
        ]
