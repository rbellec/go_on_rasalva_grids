module HexGrid
  ( AxialCoord (..), -- exporte le type + constructeur
    Tile (..),
    Vector,
    neighbors, -- exporte la fonction
    diagonals,
    centerTile,
    isInGrid,
    waterTile,
    mineTile,
    diagonalTilesFromCenter,
    printDiagonalTilesFromCenter,
    diagonalTilesFrom,
    tilesToJson,
  )
 where

import Data.List (intercalate, nub)
import Data.Set (Set)
import qualified Data.Set as Set


data AxialCoord = AxialCoord {q :: !Int, r :: !Int}
  deriving (Eq, Ord, Show)

newtype Tile = Tile AxialCoord deriving (Eq, Ord)

instance Show Tile where
  show (Tile (AxialCoord qVal rVal)) = show (qVal, rVal)

newtype Vector = Vector AxialCoord deriving (Eq, Ord, Show)

initialGreenhouseCoords = AxialCoord {q = 0, r = 0}

initialWaterCoords = AxialCoord {q = 1, r = 0}

initialMineCoords = AxialCoord {q = -1, r = 0}

centerTile = Tile initialGreenhouseCoords
waterTile = Tile initialWaterCoords
mineTile = Tile initialMineCoords

diagonalVectors :: [Vector]
diagonalVectors =
  let diagCoordinates =
        [ AxialCoord 2 (-1),
          AxialCoord 1 (-2),
          AxialCoord (-1) (-1),
          AxialCoord (-2) 1,
          AxialCoord (-1) 2,
          AxialCoord 1 1
        ]
   in map Vector diagCoordinates

translate :: Vector -> Tile -> Tile
translate (Vector vCoords) (Tile tCoords) =
  let qDest = q vCoords + q tCoords
      rDest = r vCoords + r tCoords
      destCoords = AxialCoord {q = qDest, r = rDest}
   in Tile destCoords

neighbors :: Tile -> [Tile]
neighbors = undefined

-- Return
diagonals :: [Tile] -> [Tile]
diagonals tile =
  nub $ translate <$> diagonalVectors <*> tile

isInGrid :: Int -> Tile -> Bool
isInGrid radius (Tile coords) =
  let x = q coords
      z = r coords
      y = negate x - z
      distance = maximum [abs x, abs y, abs z]
   in distance <= radius

-- return all diagonals within grid for all tiles passed in parameters
allDiagonals :: Int -> Set Tile -> Set Tile -> Set Tile
allDiagonals radius visited frontier =
  let inGrid = filter (isInGrid radius)
      diagonalFrontier = Set.fromList $ inGrid $ diagonals $ Set.toList frontier
      nextFrontier = Set.difference diagonalFrontier visited
      visited' = Set.union visited nextFrontier
   in if Set.null nextFrontier
        then visited'
        else allDiagonals radius visited' nextFrontier

diagonalTilesFrom :: Int -> Tile -> [Tile]
diagonalTilesFrom size start = Set.toList $ allDiagonals size Set.empty (Set.singleton start)

diagonalTilesFromCenter :: Int -> [Tile]
diagonalTilesFromCenter size = diagonalTilesFrom size centerTile

-- Print count and coordinates (8 per line) for a given grid size
printDiagonalTilesFromCenter :: Int -> IO ()
printDiagonalTilesFromCenter size = do
  let tiles = diagonalTilesFromCenter size
      chunksOf n xs =
        case splitAt n xs of
          ([], _) -> []
          (h, t)  -> h : chunksOf n t
  putStrLn (show (length tiles))
  putStrLn ""
  mapM_ (putStrLn . unwords . fmap show) (chunksOf 8 tiles)

tilesToJson :: [Tile] -> String
tilesToJson tiles =
  let toPair (Tile (AxialCoord qVal rVal)) = "[" ++ show qVal ++ "," ++ show rVal ++ "]"
   in "[" ++ intercalate "," (map toPair tiles) ++ "]"
