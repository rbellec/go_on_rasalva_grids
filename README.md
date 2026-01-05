# Hex Grid Playground
> Hex-grid exploration in Haskell with multi-target SVG outputs (print, engrave, embroider, emboss, CNC).

This started as a Haskell playground to compute all tiles reachable “en diagonale” on a hex grid. Then I used Codex to explore exporting the grid in various formats (SVGs tuned for different physical outputs).

## Formats generated

All outputs are produced by running `cabal run` and use parameters in `app/Main.hs`:
- `gridSize` (Int): radius of the grid.
- `rotationDeg` (Double): rotation applied to layouts.
- `useIcons` (Bool): toggle icon-based rendering for the default grid.
- `usePatterns` (Bool): toggle fill patterns in the engraving version.
- `toolRadius` (Double): inset factor for the CNC draft.

Generated files:
- `preview.svg`: Default grid with icons, for quick inspection.
- `generated_grids/GoOnGrid_<size>_<icons|plain>.svg`: Archived default grid with current parameters.
- `workGrid.svg`: “Light engraving” version; thin strokes, optional patterns, slight inset to separate cells; no text.
- `embroidery.svg`: Flat color fills per type, no borders, simple icons (for SVG-friendly embroidery machines).
- `emboss.svg`: Embossing-friendly; thin contour-only icons, cells slightly inset to leave gaps.
- `cnc.svg`: CNC draft; contour-only, icons in strokes, inset based on a tool radius.
- `diagonals.json`: Raw coordinates for greenhouse, water, and mine tile sets.

## Initial problem: diagonal tiles

We work with axial coordinates on a hex grid. Diagonal vectors (six of them) are applied repeatedly, filtering tiles that remain within a radius. The search uses a visited/frontier approach (`allDiagonals`) to avoid repeats:
1) Start from a set of initial tiles (e.g., center).
2) Expand by applying diagonal vectors, filter by `isInGrid`.
3) Remove already visited tiles; if none remain, stop; otherwise continue with the new frontier.

Distance to the origin uses the axial-cube max norm (`max |x| |y| |z|`), and `isInGrid` keeps tiles with distance ≤ radius. The result is exposed via helpers like `diagonalTilesFrom`.
