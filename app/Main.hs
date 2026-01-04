module Main where

import HexGrid
  ( centerTile,
    diagonalTilesFrom,
    mineTile,
    tilesToJson,
    waterTile,
  )

main :: IO ()
main = do
  let gridSize = 4
      greenhouseTiles = diagonalTilesFrom gridSize centerTile
      waterTiles = diagonalTilesFrom gridSize waterTile
      mineTiles = diagonalTilesFrom gridSize mineTile
      jsonPayload =
        "{"
          ++ "\"greenhouse\":"
          ++ tilesToJson greenhouseTiles
          ++ ",\"water\":"
          ++ tilesToJson waterTiles
          ++ ",\"mine\":"
          ++ tilesToJson mineTiles
          ++ "}"
  writeFile "diagonals.json" jsonPayload
