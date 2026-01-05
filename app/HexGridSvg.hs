module HexGridSvg
  ( renderSvg,
  )
where

import HexGrid (AxialCoord (..), Tile (..))
import qualified Data.Map.Strict as Map
import Text.Printf (printf)

-- Adjust this to rotate the whole grid (degrees). Text and hexes rotate together.
gridRotationDeg :: Double
gridRotationDeg = 30

type Coord = (Int, Int)

coordOf :: Tile -> Coord
coordOf (Tile (AxialCoord q r)) = (q, r)

axialToPixel :: Double -> Coord -> (Double, Double)
axialToPixel size (q, r) =
  let q' = fromIntegral q
      r' = fromIntegral r
      x = size * (sqrt 3 * q' + sqrt 3 / 2 * r')
      y = size * (3 / 2 * r')
   in (x, y)

rotateDeg :: Double -> (Double, Double) -> (Double, Double)
rotateDeg angleDeg (x, y) =
  let rad = angleDeg * pi / 180
      c = cos rad
      s = sin rad
   in (x * c - y * s, x * s + y * c)

polygonPoints :: Double -> (Double, Double) -> [(Double, Double)]
polygonPoints size (cx, cy) =
  let angles = [0 .. 5] :: [Int]
      point ang =
        let rad = (fromIntegral ang * 60 - 30) * pi / 180
            px = cx + size * cos rad
            py = cy + size * sin rad
         in (px, py)
   in map point angles

renderSvg :: Bool -> [(Char, Tile)] -> String
renderSvg useIcons tiles =
  let hexSize = 24 :: Double
      styleBlock =
        concat
          [ "<style>",
            ".tile .hex{stroke:#333;stroke-width:1;}",
            ".tile[data-type=\"G\"] .hex{fill:var(--color-g,#6dbf5a);}",
            ".tile[data-type=\"W\"] .hex{fill:var(--color-w,#5ab1d1);}",
            ".tile[data-type=\"M\"] .hex{fill:var(--color-m,#b0b0b0);}",
            ".tile[data-type=\"C\"] .hex{fill:var(--color-c,#a37adf);}",
            ".tile .label{font-family:monospace;font-size:10px;fill:#111;text-anchor:middle;}",
            ".tile .coords{font-family:monospace;font-size:8px;fill:#555;text-anchor:middle;}",
            ".tile .icon{display:none;}",
            ".use-icons .icon{display:block;}",
            ".use-icons .label{display:none;}",
            ".use-icons .coords{display:none;}",
            "</style>"
          ]
      insertTile acc (label, t) =
        let key = coordOf t
         in Map.insert key label acc
      labelMap = foldl insertTile Map.empty tiles
      positioned =
        [ let center = axialToPixel hexSize coord
           in (coord, label, center)
          | (coord, label) <- Map.toList labelMap
        ]
      pad = 24
      -- Compute bounds from rotated polygon vertices to fit the viewBox
      rotatedHexPoints =
        concat
          [ map (rotateDeg gridRotationDeg) (polygonPoints hexSize center)
            | (_, _, center) <- positioned
          ]
      xs = [x | (x, _) <- rotatedHexPoints]
      ys = [y | (_, y) <- rotatedHexPoints]
      minX = minimum xs
      maxX = maximum xs
      minY = minimum ys
      maxY = maximum ys
      width = (maxX - minX) + 2 * fromIntegral pad
      height = (maxY - minY) + 2 * fromIntegral pad
      shiftX = fromIntegral pad - minX
      shiftY = fromIntegral pad - minY
      iconHref 'G' = Just "assets/icon-greenhouse.svg"
      iconHref 'W' = Just "assets/icon-water.svg"
      iconHref 'M' = Just "assets/icon-mine.svg"
      iconHref _ = Nothing
      iconSize = 26 :: Double
      renderHex (coord, label, pos) =
        let (qVal, rVal) = coord
            rotatedCenter = rotateDeg gridRotationDeg pos
            (x, y) = rotatedCenter
            ptsRaw = map (rotateDeg gridRotationDeg) (polygonPoints hexSize pos)
            pts = unwords [printf "%.2f,%.2f" px py | (px, py) <- ptsRaw]
            fill = case label of
              'G' -> "#6dbf5a"
              'W' -> "#5ab1d1"
              'M' -> "#b0b0b0"
              'C' -> "#a37adf"
              _ -> "#cccccc"
         in concat
              [ "<g class=\"tile",
                if useIcons then " use-icons" else "",
                "\" id=\"tile-",
                show qVal,
                "-",
                show rVal,
                "\" data-q=\"",
                show qVal,
                "\" data-r=\"",
                show rVal,
                "\" data-type=\"",
                [label],
                "\">",
                "<polygon class=\"hex\" points=\"",
                pts,
                "\" />",
                maybe ""
                  ( \href ->
                      concat
                        [ "<image class=\"icon\" href=\"",
                          href,
                          "\" x=\"",
                          printf "%.2f" (x - iconSize / 2),
                          "\" y=\"",
                          printf "%.2f" (y - iconSize / 2),
                          "\" width=\"",
                          printf "%.0f" iconSize,
                          "\" height=\"",
                          printf "%.0f" iconSize,
                          "\" />"
                        ]
                  )
                  (if useIcons then iconHref label else Nothing),
                "<text x=\"",
                printf "%.2f" x,
                "\" y=\"",
                printf "%.2f" (y + 4),
                "\" class=\"label\">",
                [label],
                "</text>",
                "<text x=\"",
                printf "%.2f" x,
                "\" y=\"",
                printf "%.2f" (y + 16),
                "\" class=\"coords\">",
                show qVal,
                ",",
                show rVal,
                "</text>",
                "</g>"
              ]
      body = concatMap renderHex positioned
   in concat
        [ "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 ",
          printf "%.2f" width,
          " ",
          printf "%.2f" height,
          "\" width=\"",
          printf "%.0f" width,
          "\" height=\"",
          printf "%.0f" height,
          "\">",
          styleBlock,
          "<rect width=\"100%\" height=\"100%\" fill=\"#f8f8f8\"/>",
          "<g transform=\"translate(",
          printf "%.2f" shiftX,
          " ",
          printf "%.2f" shiftY,
          ")\">",
          body,
          "</g>",
          "</svg>"
        ]
