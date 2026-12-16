module Game.Input where

import Graphics.Gloss.Interface.Pure.Game
import Game.World
import Game.Initialization (initialWorld)
import Data.Char (toLower)
import System.Random (split)

-- Нормализация символов клавиатуры
normalizeKey :: Key -> Key
normalizeKey (Char key) = Char (toLower key)
normalizeKey key = key

-- Обработка клавиш
handleInput :: Event -> World -> World
handleInput event world =
    case event of

        EventKey key Down _ _ ->
            let normalized = normalizeKey key
            in
                if gameStatus world /= Playing then
                    if normalized `elem` map Char "rк" then
                        let (newGenerator, _) = split (worldRandomGen world)
                        in initialWorld newGenerator
                    else
                        -- После победы/поражения игнорируем управление
                        -- и очищаем клавиши, удержанные в момент завершения
                        world { pressedKeys = [] }
                else
                    world
                        { pressedKeys =
                            normalized :
                            filter (/= normalized) (pressedKeys world)
                        }

        EventKey key Up _ _ ->
            if gameStatus world /= Playing then
                world { pressedKeys = [] }
            else
                let normalized = normalizeKey key
                in
                    world
                        { pressedKeys =
                            filter (/= normalized) (pressedKeys world)
                        }

        _ -> world