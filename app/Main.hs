module Main where

import HexGrid
  ( AxialCoord (..),
    Tile (..),
    centerTile,
    diagonalTilesFrom,
    mineTile,
    tilesToJson,
    waterTile,
  )
import HexGridSvg (renderSvg)

main :: IO ()
main = do
  let gridSize = 8
      greenhouseTiles = diagonalTilesFrom gridSize centerTile
      waterTiles = diagonalTilesFrom gridSize waterTile
      mineTiles = diagonalTilesFrom gridSize mineTile
      cornerTiles =
        map (uncurry (\q r -> Tile (AxialCoord q r)))
          [ (gridSize, 0),
            (0, gridSize),
            (-gridSize, gridSize),
            (-gridSize, 0),
            (0, -gridSize),
            (gridSize, -gridSize)
          ]
      useIcons = False
      jsonPayload =
        "{"
          ++ "\"greenhouse\":"
          ++ tilesToJson greenhouseTiles
          ++ ",\"water\":"
          ++ tilesToJson waterTiles
          ++ ",\"mine\":"
          ++ tilesToJson mineTiles
          ++ "}"
      svgPayload =
        renderSvg useIcons
          (concat
             [ map (\t -> ('G', t)) greenhouseTiles,
               map (\t -> ('W', t)) waterTiles,
               map (\t -> ('M', t)) mineTiles,
               map (\t -> ('C', t)) cornerTiles
             ])
  writeFile "diagonals.json" jsonPayload
  writeFile "diagonals.svg" svgPayload
