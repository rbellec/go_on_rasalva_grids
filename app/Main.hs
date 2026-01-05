module Main where

import HexGrid
  ( centerTile,
    diagonalTilesFrom,
    mineTile,
    tilesToJson,
    waterTile,
  )
import HexGridSvg (renderSvg)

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
      svgPayload =
        renderSvg
          (concat
             [ map (\t -> ('G', t)) greenhouseTiles,
               map (\t -> ('W', t)) waterTiles,
               map (\t -> ('M', t)) mineTiles
             ])
  writeFile "diagonals.json" jsonPayload
  writeFile "diagonals.svg" svgPayload
