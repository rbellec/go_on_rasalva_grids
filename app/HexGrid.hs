module HexGrid
  ( AxialCoord (..), -- exporte le type + constructeur
    neighbors, -- exporte la fonction
    diagonals,
  )
where

data AxialCoord = AxialCoord {q :: !Int, r :: !Int}
  deriving (Eq, Ord, Show)

newtype Tile = Tile AxialCoord deriving (Eq, Ord, Show)

newtype Vector = Vector AxialCoord deriving (Eq, Ord, Show)

initialGreenhouseCoords = AxialCoord {q = 0, r = 0}

initialWaterCoords = AxialCoord {q = 1, r = 0}

initialMineCoords = AxialCoord {q = -1, r = 0}

diagonalVectors :: [Vector]
diagonalVectors =
  let diagCoordinates =
        [ AxialCoord   2  (-1)
        , AxialCoord   1  (-2)
        , AxialCoord (-1) (-1)
        , AxialCoord (-2)   1
        , AxialCoord (-1)   2
        , AxialCoord   1    1
        ]
  in map Vector diagCoordinates

-- translate :: Vector -> Tile -> Tile
-- translate vec tile =


neighbors :: Tile -> [Tile]
neighbors = undefined

diagonals :: Tile -> [Tile]
diagonals = undefined
