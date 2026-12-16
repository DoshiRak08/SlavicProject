module Game.Items.Drops
    ( rollEnemyDrops
    , dropWindowDuration
    , elixirDropChance
    ) where

import Game.Items.Types
import Game.EnemySystem.Types
import System.Random (StdGen, randomR)

dropWindowDuration :: Float
dropWindowDuration = 60

elixirDropChance :: Float
elixirDropChance = 0.30

-- Определяем активное окно по времени уровня
-- Эликсир выпадает только в первых двух окнах: 0–60 и 60–120 секунд
currentDropWindow :: Float -> Maybe DropWindow
currentDropWindow elapsed
    | elapsed < 0 = Nothing
    | elapsed < dropWindowDuration = Just FirstDropWindow
    | elapsed < dropWindowDuration * 2 = Just SecondDropWindow
    | otherwise = Nothing

-- Проверяем смерти противников и создаем водку
rollEnemyDrops
    :: Float
    -> [Enemy]
    -> [DropWindow]
    -> StdGen
    -> ([Item], [DropWindow], StdGen)

rollEnemyDrops elapsed deathEvents usedWindows generator =
    case currentDropWindow elapsed of
        Nothing ->
            ([], usedWindows, generator)

        Just window ->
            processDeaths deathEvents [] usedWindows generator window

    where
        processDeaths [] newItems used gen _ =
            (newItems, used, gen)

        processDeaths (enemy : rest) newItems used gen window
            | window `elem` used =
                processDeaths rest newItems used gen window

            | otherwise =
                let
                    (roll, nextGen) = randomR (0.0, 1.0) gen
                in
                    if roll < elixirDropChance then
                        let
                            item =
                                Item
                                    { itemKind = Elixir
                                    , itemX = enemyX enemy
                                    , itemY = enemyY enemy
                                    , itemAge = 0
                                    }
                        in
                            processDeaths
                                rest
                                (item : newItems)
                                (window : used)
                                nextGen
                                window
                    else
                        processDeaths
                            rest
                            newItems
                            used
                            nextGen
                            window
