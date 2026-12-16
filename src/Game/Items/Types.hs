
module Game.Items.Types
    ( ItemKind(..)
    , Item(..)
    , DropWindow(..)
    ) where

data ItemKind
    = Elixir
    deriving (Eq)

-- Предмет, находящийся на арене
data Item = Item
    { itemKind :: ItemKind
    , itemX :: Float
    , itemY :: Float
    , itemAge :: Float
    }
    deriving (Eq)

-- Три временных окна первого уровня
data DropWindow
    = FirstDropWindow
    | SecondDropWindow
    | ThirdDropWindow
    deriving (Eq, Ord)
