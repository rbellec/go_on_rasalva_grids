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
import HexGridSvg (renderCnc, renderEmbroidery, renderEmboss, renderEngraving, renderSvg)
import System.Directory (createDirectoryIfMissing)

main :: IO ()
main = do
  let gridSize = 4
      rotationDeg = 0
      useIcons = True
      usePatterns = True
      toolRadius = 1.0 -- mm equivalent for CNC offset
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
        renderSvg rotationDeg useIcons
          (concat
             [ map (\t -> ('G', t)) greenhouseTiles,
               map (\t -> ('W', t)) waterTiles,
               map (\t -> ('M', t)) mineTiles,
               map (\t -> ('C', t)) cornerTiles
             ])
      engravingPayload =
        renderEngraving rotationDeg usePatterns
          (concat
             [ map (\t -> ('G', t)) greenhouseTiles,
               map (\t -> ('W', t)) waterTiles,
               map (\t -> ('M', t)) mineTiles,
               map (\t -> ('C', t)) cornerTiles
             ])
      svgBaseName = "GoOnGrid_" ++ show gridSize ++ "_" ++ (if useIcons then "icons" else "plain") ++ ".svg"
      svgFileName = "generated_grids/" ++ svgBaseName
      previewFileName = "preview.svg"
      engravingFile = "workGrid.svg"
      embroideryFile = "embroidery.svg"
      embossFile = "emboss.svg"
      cncFile = "cnc.svg"
  createDirectoryIfMissing True "generated_grids"
  writeFile "diagonals.json" jsonPayload
  writeFile svgFileName svgPayload
  writeFile previewFileName svgPayload
  writeFile engravingFile engravingPayload
  writeFile embroideryFile $
    renderEmbroidery rotationDeg
      (concat
         [ map (\t -> ('G', t)) greenhouseTiles,
           map (\t -> ('W', t)) waterTiles,
           map (\t -> ('M', t)) mineTiles,
           map (\t -> ('C', t)) cornerTiles
         ])
  writeFile embossFile $
    renderEmboss rotationDeg
      (concat
         [ map (\t -> ('G', t)) greenhouseTiles,
           map (\t -> ('W', t)) waterTiles,
           map (\t -> ('M', t)) mineTiles,
           map (\t -> ('C', t)) cornerTiles
         ])
  writeFile cncFile $
    renderCnc rotationDeg toolRadius
      (concat
         [ map (\t -> ('G', t)) greenhouseTiles,
           map (\t -> ('W', t)) waterTiles,
           map (\t -> ('M', t)) mineTiles,
           map (\t -> ('C', t)) cornerTiles
         ])
