module HexGridSvg
  ( renderSvg,
    renderEngraving,
    renderEmbroidery,
    renderEmboss,
    renderCnc,
  )
where

import HexGrid (AxialCoord (..), Tile (..))
import qualified Data.Map.Strict as Map
import Text.Printf (printf)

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

renderSvg :: Double -> Bool -> [(Char, Tile)] -> String
renderSvg rotationDeg useIcons tiles =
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
      defsBlock =
        concat
          [ "<defs>",
            "<g id=\"iconG\">",
            "<rect x=\"6\" y=\"18\" width=\"20\" height=\"16\" rx=\"3\" fill=\"#6dbf5a\" stroke=\"#2f5d2f\" stroke-width=\"2\" />",
            "<path d=\"M6 18 L16 10 L26 18 Z\" fill=\"#8bd77c\" stroke=\"#2f5d2f\" stroke-width=\"2\" />",
            "<path d=\"M12 18 C12 14 22 12 24 6 C26 12 30 18 24 22 C20 24 16 22 12 18 Z\" fill=\"#6dbf5a\" stroke=\"#2f5d2f\" stroke-width=\"1.5\" />",
            "</g>",
            "<g id=\"iconW\">",
            "<path d=\"M16 4 C22 12 26 18 26 22 C26 28 21 32 16 32 C11 32 6 28 6 22 C6 18 10 12 16 4 Z\" fill=\"#5ab1d1\" stroke=\"#2c5c73\" stroke-width=\"2\" />",
            "<path d=\"M8 24 C11 26 14 26 16 24 C18 22 21 22 24 24\" stroke=\"#2c5c73\" stroke-width=\"2\" fill=\"none\" stroke-linecap=\"round\" />",
            "</g>",
            "<g id=\"iconM\">",
            "<path d=\"M6 26 L4 16 L12 6 L22 4 L30 14 L28 24 L18 28 Z\" fill=\"#b0b0b0\" stroke=\"#4a4a4a\" stroke-width=\"2\" />",
            "<line x1=\"10\" y1=\"28\" x2=\"26\" y2=\"6\" stroke=\"#2f2f2f\" stroke-width=\"3\" stroke-linecap=\"round\" />",
            "<line x1=\"20\" y1=\"12\" x2=\"30\" y2=\"8\" stroke=\"#2f2f2f\" stroke-width=\"4\" stroke-linecap=\"round\" />",
            "<line x1=\"16\" y1=\"18\" x2=\"24\" y2=\"6\" stroke=\"#2f2f2f\" stroke-width=\"4\" stroke-linecap=\"round\" />",
            "</g>",
            "<g id=\"iconMAlt1\">",
            "<rect x=\"6\" y=\"8\" width=\"24\" height=\"22\" rx=\"5\" fill=\"#c9c9c9\" stroke=\"#444\" stroke-width=\"2\" />",
            "<rect x=\"10\" y=\"18\" width=\"6\" height=\"12\" fill=\"#8c8c8c\" />",
            "<rect x=\"20\" y=\"14\" width=\"6\" height=\"16\" fill=\"#a0a0a0\" />",
            "<rect x=\"16\" y=\"12\" width=\"6\" height=\"12\" fill=\"#7a7a7a\" />",
            "</g>",
            "<g id=\"iconMAlt2\">",
            "<polygon points=\"18,6 28,16 24,30 12,30 8,16\" fill=\"#b8b8b8\" stroke=\"#3c3c3c\" stroke-width=\"2\" />",
            "<path d=\"M10 22 L22 10\" stroke=\"#2f2f2f\" stroke-width=\"3\" stroke-linecap=\"round\" />",
            "<path d=\"M14 26 L24 14\" stroke=\"#2f2f2f\" stroke-width=\"3\" stroke-linecap=\"round\" />",
            "</g>",
            "<g id=\"iconMAlt3\">",
            "<rect x=\"6\" y=\"18\" width=\"20\" height=\"10\" rx=\"2\" fill=\"#9c9c9c\" stroke=\"#3c3c3c\" stroke-width=\"2\" />",
            "<circle cx=\"12\" cy=\"30\" r=\"3\" fill=\"#777\" stroke=\"#2f2f2f\" stroke-width=\"2\" />",
            "<circle cx=\"22\" cy=\"30\" r=\"3\" fill=\"#777\" stroke=\"#2f2f2f\" stroke-width=\"2\" />",
            "<polygon points=\"10,18 14,14 18,18 14,20\" fill=\"#b8b8b8\" stroke=\"#4a4a4a\" stroke-width=\"1.5\" />",
            "<polygon points=\"16,18 20,12 24,18 20,20\" fill=\"#c6c6c6\" stroke=\"#4a4a4a\" stroke-width=\"1.5\" />",
            "<polygon points=\"20,18 24,14 26,18 22,20\" fill=\"#a0a0a0\" stroke=\"#4a4a4a\" stroke-width=\"1.5\" />",
            "</g>",
            "<g id=\"engraveLeaf\">",
            "<path d=\"M8 20 C8 14 16 10 20 6 C22 12 24 18 18 22 C14 24 10 22 8 20 Z\" fill=\"none\" stroke=\"#222\" stroke-width=\"1.5\" />",
            "<path d=\"M12 18 L18 10\" stroke=\"#222\" stroke-width=\"1.2\" />",
            "</g>",
            "<g id=\"engraveWave\">",
            "<path d=\"M6 18 C9 20 12 20 15 18 C18 16 21 16 24 18\" stroke=\"#222\" stroke-width=\"1.4\" fill=\"none\" stroke-linecap=\"round\" />",
            "<path d=\"M8 22 C11 24 14 24 17 22 C20 20 23 20 26 22\" stroke=\"#222\" stroke-width=\"1.2\" fill=\"none\" stroke-linecap=\"round\" />",
            "</g>",
            "<g id=\"engraveCart\">",
            "<rect x=\"6\" y=\"18\" width=\"20\" height=\"8\" rx=\"2\" fill=\"none\" stroke=\"#222\" stroke-width=\"1.5\" />",
            "<circle cx=\"12\" cy=\"28\" r=\"2.5\" fill=\"none\" stroke=\"#222\" stroke-width=\"1.3\" />",
            "<circle cx=\"22\" cy=\"28\" r=\"2.5\" fill=\"none\" stroke=\"#222\" stroke-width=\"1.3\" />",
            "<polygon points=\"10,18 14,14 18,18 14,19.5\" fill=\"none\" stroke=\"#222\" stroke-width=\"1.2\" />",
            "<polygon points=\"16,18 20,13 24,18 20,19.5\" fill=\"none\" stroke=\"#222\" stroke-width=\"1.2\" />",
            "</g>",
            "</defs>"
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
          [ map (rotateDeg rotationDeg) (polygonPoints hexSize center)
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
      iconHref 'G' = Just "#iconG"
      iconHref 'W' = Just "#iconW"
      iconHref 'M' = Just "#iconMAlt3"
      iconHref _ = Nothing
      iconSize = 26 :: Double
      renderHex (coord, label, pos) =
        let (qVal, rVal) = coord
            rotatedCenter = rotateDeg rotationDeg pos
            (x, y) = rotatedCenter
            ptsRaw = map (rotateDeg rotationDeg) (polygonPoints hexSize pos)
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
                        [ "<use class=\"icon\" href=\"",
                          href,
                          "\" xlink:href=\"",
                          href,
                          "\" transform=\"translate(",
                          printf "%.2f" (x - iconSize / 2),
                          " ",
                          printf "%.2f" (y - iconSize / 2),
                          ") scale(",
                          printf "%.2f" (iconSize / 32),
                          ")\" />"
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
        [ "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" viewBox=\"0 0 ",
          printf "%.2f" width,
          " ",
          printf "%.2f" height,
          "\" width=\"",
          printf "%.0f" width,
          "\" height=\"",
          printf "%.0f" height,
          "\">",
          styleBlock,
          defsBlock,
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

renderEngraving :: Double -> Bool -> [(Char, Tile)] -> String
renderEngraving rotationDeg usePatterns tiles =
  let hexSize = 24 :: Double
      shrinkFactor = 0.9 :: Double
      shrinkPoints factor (cx, cy) =
        map
          ( \(px, py) ->
              let dx = px - cx
                  dy = py - cy
               in (cx + factor * dx, cy + factor * dy)
          )
      styleBlock =
        concat
          [ "<style>",
            ".tile .hex{stroke:#000;stroke-width:1;}",
            "</style>"
          ]
      defsBlock =
        concat
          [ "<defs>",
            "<pattern id=\"patLeaf\" x=\"0\" y=\"0\" width=\"6\" height=\"6\" patternUnits=\"userSpaceOnUse\">",
            "<path d=\"M0 0 L6 6\" stroke=\"#555\" stroke-width=\"0.6\" />",
            "<path d=\"M0 6 L6 0\" stroke=\"#777\" stroke-width=\"0.4\" />",
            "</pattern>",
            "<pattern id=\"patWave\" x=\"0\" y=\"0\" width=\"8\" height=\"4\" patternUnits=\"userSpaceOnUse\">",
            "<path d=\"M0 2 Q2 0 4 2 T8 2\" stroke=\"#666\" stroke-width=\"0.6\" fill=\"none\" />",
            "</pattern>",
            "<pattern id=\"patCart\" x=\"0\" y=\"0\" width=\"4\" height=\"4\" patternUnits=\"userSpaceOnUse\">",
            "<rect x=\"0\" y=\"0\" width=\"2\" height=\"2\" fill=\"#888\" />",
            "</pattern>",
            "<g id=\"engLeaf\">",
            "<path d=\"M8 20 C8 14 16 10 20 6 C22 12 24 18 18 22 C14 24 10 22 8 20 Z\" fill=\"none\" stroke=\"#000\" stroke-width=\"1.4\" />",
            "<path d=\"M12 18 L18 10\" stroke=\"#000\" stroke-width=\"1.1\" />",
            "</g>",
            "<g id=\"engWave\">",
            "<path d=\"M6 18 C9 20 12 20 15 18 C18 16 21 16 24 18\" stroke=\"#000\" stroke-width=\"1.2\" fill=\"none\" stroke-linecap=\"round\" />",
            "<path d=\"M8 22 C11 24 14 24 17 22 C20 20 23 20 26 22\" stroke=\"#000\" stroke-width=\"1.0\" fill=\"none\" stroke-linecap=\"round\" />",
            "</g>",
            "<g id=\"engCart\">",
            "<rect x=\"6\" y=\"18\" width=\"20\" height=\"8\" rx=\"2\" fill=\"none\" stroke=\"#000\" stroke-width=\"1.3\" />",
            "<circle cx=\"12\" cy=\"28\" r=\"2.5\" fill=\"none\" stroke=\"#000\" stroke-width=\"1.1\" />",
            "<circle cx=\"22\" cy=\"28\" r=\"2.5\" fill=\"none\" stroke=\"#000\" stroke-width=\"1.1\" />",
            "<polygon points=\"10,18 14,14 18,18 14,19.5\" fill=\"none\" stroke=\"#000\" stroke-width=\"1.0\" />",
            "<polygon points=\"16,18 20,13 24,18 20,19.5\" fill=\"none\" stroke=\"#000\" stroke-width=\"1.0\" />",
            "</g>",
            "</defs>"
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
      rotatedHexPoints =
        concat
          [ let rotatedCenter = rotateDeg rotationDeg center
                rotatedPoly = map (rotateDeg rotationDeg) (polygonPoints hexSize center)
             in shrinkPoints shrinkFactor rotatedCenter rotatedPoly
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
      iconHref 'G' = Just "#engLeaf"
      iconHref 'W' = Just "#engWave"
      iconHref 'M' = Just "#engCart"
      iconHref 'C' = Nothing
      iconHref _ = Nothing
      patternFill 'G' = if usePatterns then "url(#patLeaf)" else "none"
      patternFill 'W' = if usePatterns then "url(#patWave)" else "none"
      patternFill 'M' = if usePatterns then "url(#patCart)" else "none"
      patternFill _ = "none"
      iconSize = 18 :: Double
      renderHex (coord, label, pos) =
        let (qVal, rVal) = coord
            rotatedCenter = rotateDeg rotationDeg pos
            (x, y) = rotatedCenter
            ptsRaw =
              let rotatedPoly = map (rotateDeg rotationDeg) (polygonPoints hexSize pos)
               in shrinkPoints shrinkFactor rotatedCenter rotatedPoly
            pts = unwords [printf "%.2f,%.2f" px py | (px, py) <- ptsRaw]
         in concat
              [ "<g class=\"tile\" id=\"tile-",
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
                "<polygon class=\"hex\" fill=\"",
                patternFill label,
                "\" points=\"",
                pts,
                "\" />",
                maybe ""
                  ( \href ->
                      concat
                        [ "<use class=\"icon\" href=\"",
                          href,
                          "\" xlink:href=\"",
                          href,
                          "\" transform=\"translate(",
                          printf "%.2f" (x - iconSize / 2),
                          " ",
                          printf "%.2f" (y - iconSize / 2),
                          ") scale(",
                          printf "%.2f" (iconSize / 32),
                          ")\" />"
                        ]
                  )
                  (iconHref label),
                "</g>"
              ]
      body = concatMap renderHex positioned
   in concat
         [ "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" viewBox=\"0 0 ",
          printf "%.2f" width,
          " ",
          printf "%.2f" height,
          "\" width=\"",
          printf "%.0f" width,
          "\" height=\"",
          printf "%.0f" height,
          "\">",
          styleBlock,
          defsBlock,
          "<rect width=\"100%\" height=\"100%\" fill=\"white\"/>",
          "<g transform=\"translate(",
          printf "%.2f" shiftX,
          " ",
          printf "%.2f" shiftY,
          ")\">",
          body,
          "</g>",
          "</svg>"
        ]

-- Simple filled version for embroidery: no hex stroke, flat fills per type, simple icons
renderEmbroidery :: Double -> [(Char, Tile)] -> String
renderEmbroidery rotationDeg tiles =
  let hexSize = 24 :: Double
      styleBlock =
        concat
          [ "<style>",
            ".tile .hex{stroke:none;}",
            ".tile .icon{fill:#0a0a0a;stroke:none;}",
            "</style>"
          ]
      defsBlock =
        concat
          [ "<defs>",
            "<g id=\"embLeaf\">",
            "<path d=\"M8 20 C8 14 16 10 20 6 C22 12 24 18 18 22 C14 24 10 22 8 20 Z\" />",
            "</g>",
            "<g id=\"embWave\">",
            "<path d=\"M6 18 C9 20 12 20 15 18 C18 16 21 16 24 18\" stroke=\"#0a0a0a\" stroke-width=\"1.5\" fill=\"none\" stroke-linecap=\"round\" />",
            "<path d=\"M8 22 C11 24 14 24 17 22 C20 20 23 20 26 22\" stroke=\"#0a0a0a\" stroke-width=\"1.3\" fill=\"none\" stroke-linecap=\"round\" />",
            "</g>",
            "<g id=\"embCart\">",
            "<rect x=\"6\" y=\"18\" width=\"20\" height=\"8\" rx=\"2\" />",
            "<circle cx=\"12\" cy=\"28\" r=\"2.5\" />",
            "<circle cx=\"22\" cy=\"28\" r=\"2.5\" />",
            "<polygon points=\"10,18 14,14 18,18 14,19.5\" />",
            "<polygon points=\"16,18 20,13 24,18 20,19.5\" />",
            "</g>",
            "</defs>"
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
      rotatedHexPoints =
        concat
          [ map (rotateDeg rotationDeg) (polygonPoints hexSize center)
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
      fillColor 'G' = "#6dbf5a"
      fillColor 'W' = "#5ab1d1"
      fillColor 'M' = "#b0b0b0"
      fillColor 'C' = "#a37adf"
      fillColor _ = "#cccccc"
      iconHref 'G' = Just "#embLeaf"
      iconHref 'W' = Just "#embWave"
      iconHref 'M' = Just "#embCart"
      iconHref _ = Nothing
      iconSize = 16 :: Double
      renderHex (coord, label, pos) =
        let (qVal, rVal) = coord
            rotatedCenter = rotateDeg rotationDeg pos
            (x, y) = rotatedCenter
            ptsRaw = map (rotateDeg rotationDeg) (polygonPoints hexSize pos)
            pts = unwords [printf "%.2f,%.2f" px py | (px, py) <- ptsRaw]
         in concat
              [ "<g class=\"tile\" id=\"tile-",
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
                "<polygon class=\"hex\" fill=\"",
                fillColor label,
                "\" points=\"",
                pts,
                "\" />",
                maybe ""
                  ( \href ->
                      concat
                        [ "<use class=\"icon\" href=\"",
                          href,
                          "\" xlink:href=\"",
                          href,
                          "\" transform=\"translate(",
                          printf "%.2f" (x - iconSize / 2),
                          " ",
                          printf "%.2f" (y - iconSize / 2),
                          ") scale(",
                          printf "%.2f" (iconSize / 32),
                          ")\" />"
                        ]
                  )
                  (iconHref label),
                "</g>"
              ]
      body = concatMap renderHex positioned
   in concat
        [ "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" viewBox=\"0 0 ",
          printf "%.2f" width,
          " ",
          printf "%.2f" height,
          "\" width=\"",
          printf "%.0f" width,
          "\" height=\"",
          printf "%.0f" height,
          "\">",
          styleBlock,
          defsBlock,
          "<rect width=\"100%\" height=\"100%\" fill=\"#ffffff\"/>",
          "<g transform=\"translate(",
          printf "%.2f" shiftX,
          " ",
          printf "%.2f" shiftY,
          ")\">",
          body,
          "</g>",
          "</svg>"
        ]

-- Embossing-friendly version: thin strokes only, no fills, small inset to separate tiles
renderEmboss :: Double -> [(Char, Tile)] -> String
renderEmboss rotationDeg tiles =
  let hexSize = 24 :: Double
      shrinkFactor = 0.93 :: Double
      shrinkPoints factor (cx, cy) pts =
        map
          ( \(px, py) ->
              let dx = px - cx
                  dy = py - cy
               in (cx + factor * dx, cy + factor * dy)
          )
          pts
      styleBlock =
        concat
          [ "<style>",
            ".tile .hex{stroke:#000;stroke-width:0.8;fill:none;}",
            ".tile .icon{stroke:#000;stroke-width:0.8;fill:none;}",
            "</style>"
          ]
      defsBlock =
        concat
          [ "<defs>",
            "<g id=\"embossLeaf\">",
            "<path d=\"M8 20 C8 14 16 10 20 6 C22 12 24 18 18 22 C14 24 10 22 8 20 Z\" />",
            "<path d=\"M12 18 L18 10\" />",
            "</g>",
            "<g id=\"embossWave\">",
            "<path d=\"M6 18 C9 20 12 20 15 18 C18 16 21 16 24 18\" />",
            "<path d=\"M8 22 C11 24 14 24 17 22 C20 20 23 20 26 22\" />",
            "</g>",
            "<g id=\"embossCart\">",
            "<rect x=\"6\" y=\"18\" width=\"20\" height=\"8\" rx=\"2\" />",
            "<circle cx=\"12\" cy=\"28\" r=\"2.5\" />",
            "<circle cx=\"22\" cy=\"28\" r=\"2.5\" />",
            "<polygon points=\"10,18 14,14 18,18 14,19.5\" />",
            "<polygon points=\"16,18 20,13 24,18 20,19.5\" />",
            "</g>",
            "</defs>"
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
      rotatedHexPoints =
        concat
          [ let rotatedCenter = rotateDeg rotationDeg center
                rotatedPoly = map (rotateDeg rotationDeg) (polygonPoints hexSize center)
             in shrinkPoints shrinkFactor rotatedCenter rotatedPoly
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
      iconHref 'G' = Just "#embossLeaf"
      iconHref 'W' = Just "#embossWave"
      iconHref 'M' = Just "#embossCart"
      iconHref _ = Nothing
      iconSize = 16 :: Double
      renderHex (coord, label, pos) =
        let (qVal, rVal) = coord
            rotatedCenter = rotateDeg rotationDeg pos
            (x, y) = rotatedCenter
            ptsRaw =
              let rotatedPoly = map (rotateDeg rotationDeg) (polygonPoints hexSize pos)
               in shrinkPoints shrinkFactor rotatedCenter rotatedPoly
            pts = unwords [printf "%.2f,%.2f" px py | (px, py) <- ptsRaw]
         in concat
              [ "<g class=\"tile\" id=\"tile-",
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
                        [ "<use class=\"icon\" href=\"",
                          href,
                          "\" xlink:href=\"",
                          href,
                          "\" transform=\"translate(",
                          printf "%.2f" (x - iconSize / 2),
                          " ",
                          printf "%.2f" (y - iconSize / 2),
                          ") scale(",
                          printf "%.2f" (iconSize / 32),
                          ")\" />"
                        ]
                  )
                  (iconHref label),
                "</g>"
              ]
      body = concatMap renderHex positioned
   in concat
        [ "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" viewBox=\"0 0 ",
          printf "%.2f" width,
          " ",
          printf "%.2f" height,
          "\" width=\"",
          printf "%.0f" width,
          "\" height=\"",
          printf "%.0f" height,
          "\">",
          styleBlock,
          defsBlock,
          "<rect width=\"100%\" height=\"100%\" fill=\"white\"/>",
          "<g transform=\"translate(",
          printf "%.2f" shiftX,
          " ",
          printf "%.2f" shiftY,
          ")\">",
          body,
          "</g>",
          "</svg>"
        ]

-- CNC-friendly version: contour-only, configurable inset based on tool radius
renderCnc :: Double -> Double -> [(Char, Tile)] -> String
renderCnc rotationDeg toolRadius tiles =
  let hexSize = 24 :: Double
      baseInsetFactor = 1 - (toolRadius / (hexSize * 0.8))
      shrinkFactor = max 0.6 (min 0.98 baseInsetFactor)
      shrinkPoints factor (cx, cy) pts =
        map
          ( \(px, py) ->
              let dx = px - cx
                  dy = py - cy
               in (cx + factor * dx, cy + factor * dy)
          )
          pts
      styleBlock =
        concat
          [ "<style>",
            ".tile .hex{stroke:#000;stroke-width:0.4;fill:none;}",
            ".tile .icon{stroke:#000;stroke-width:0.35;fill:none;}",
            "</style>"
          ]
      defsBlock =
        concat
          [ "<defs>",
            "<g id=\"cncLeaf\">",
            "<path d=\"M8 20 C8 14 16 10 20 6 C22 12 24 18 18 22 C14 24 10 22 8 20 Z\" />",
            "<path d=\"M12 18 L18 10\" />",
            "</g>",
            "<g id=\"cncWave\">",
            "<path d=\"M6 18 C9 20 12 20 15 18 C18 16 21 16 24 18\" />",
            "<path d=\"M8 22 C11 24 14 24 17 22 C20 20 23 20 26 22\" />",
            "</g>",
            "<g id=\"cncCart\">",
            "<rect x=\"6\" y=\"18\" width=\"20\" height=\"8\" rx=\"2\" />",
            "<circle cx=\"12\" cy=\"28\" r=\"2.5\" />",
            "<circle cx=\"22\" cy=\"28\" r=\"2.5\" />",
            "<polygon points=\"10,18 14,14 18,18 14,19.5\" />",
            "<polygon points=\"16,18 20,13 24,18 20,19.5\" />",
            "</g>",
            "</defs>"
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
      rotatedHexPoints =
        concat
          [ let rotatedCenter = rotateDeg rotationDeg center
                rotatedPoly = map (rotateDeg rotationDeg) (polygonPoints hexSize center)
             in shrinkPoints shrinkFactor rotatedCenter rotatedPoly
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
      iconHref 'G' = Just "#cncLeaf"
      iconHref 'W' = Just "#cncWave"
      iconHref 'M' = Just "#cncCart"
      iconHref _ = Nothing
      iconSize = 16 :: Double
      renderHex (coord, label, pos) =
        let (qVal, rVal) = coord
            rotatedCenter = rotateDeg rotationDeg pos
            (x, y) = rotatedCenter
            ptsRaw =
              let rotatedPoly = map (rotateDeg rotationDeg) (polygonPoints hexSize pos)
               in shrinkPoints shrinkFactor rotatedCenter rotatedPoly
            pts = unwords [printf "%.2f,%.2f" px py | (px, py) <- ptsRaw]
         in concat
              [ "<g class=\"tile\" id=\"tile-",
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
                        [ "<use class=\"icon\" href=\"",
                          href,
                          "\" xlink:href=\"",
                          href,
                          "\" transform=\"translate(",
                          printf "%.2f" (x - iconSize / 2),
                          " ",
                          printf "%.2f" (y - iconSize / 2),
                          ") scale(",
                          printf "%.2f" (iconSize / 32),
                          ")\" />"
                        ]
                  )
                  (iconHref label),
                "</g>"
              ]
      body = concatMap renderHex positioned
   in concat
        [ "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" viewBox=\"0 0 ",
          printf "%.2f" width,
          " ",
          printf "%.2f" height,
          "\" width=\"",
          printf "%.0f" width,
          "\" height=\"",
          printf "%.0f" height,
          "\">",
          styleBlock,
          defsBlock,
          "<rect width=\"100%\" height=\"100%\" fill=\"white\"/>",
          "<g transform=\"translate(",
          printf "%.2f" shiftX,
          " ",
          printf "%.2f" shiftY,
          ")\">",
          body,
          "</g>",
          "</svg>"
        ]
