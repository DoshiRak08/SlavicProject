
module Game.Items.Pickup
    ( updateItems
    , collectItems
    ) where

import Game.Items.Types

pickupRadius :: Float
pickupRadius = 24

updateItems :: Float -> [Item] -> [Item]
updateItems dt =
    map
        (\item ->
            item { itemAge = itemAge item + dt }
        )

collectItems :: Float -> Float -> [Item] -> ([Item], [Item])
collectItems playerPosX playerPosY =
    foldr collect ([], [])
    where
        collect item (remaining, collected)
            | distanceSquared item <= pickupRadius ^ (2 :: Int) =
                (remaining, item : collected)

            | otherwise =
                (item : remaining, collected)

        distanceSquared item =
            (itemX item - playerPosX) ^ (2 :: Int)
                + (itemY item - playerPosY) ^ (2 :: Int)
