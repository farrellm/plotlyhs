-- |
-- Grids of subplots, as plotly.py's @plotly.subplots.make_subplots@ makes
-- them, checked by the type checker. The grid is a type (see
-- "Graphics.Plotly.Grid"); 'makeSubplots' lays out its axes, scenes, polar
-- plots and so on, and 'addTraceAt' puts a trace in a cell:
--
-- @
-- fig :: Figure ('Grid '[ '[XY, Domain]])
-- fig =
--   makeSubplots \@'[ '[XY, Domain]] subplotOptions {subplotTitles = [\"Line\", \"Pie\"]}
--     & addTraceAt \@1 \@1 (scatter & #y ?~ dataArray [1, 3, 2 :: Double])
--     & addTraceAt \@1 \@2 (pie & #values ?~ dataArray [2, 1 :: Double])
-- @
--
-- A cell outside the grid or blank, a trace on the wrong kind of subplot
-- (a pie on an xy cell), or a secondary y axis that is not there, is a type
-- error. The layout is the same as plotly.py's, so figures look alike in
-- both.
module Graphics.Plotly.Subplots
  ( -- * Making a grid
    makeSubplots,
    SubplotOptions (..),
    subplotOptions,
    Padding (..),
    noPadding,
    Sharing (..),
    StartCell (..),
    module Graphics.Plotly.Grid,

    -- * Placing traces
    addTraceAt,
    addTraceSecondaryY,

    -- ** Cells as values
    CellIx,
    cell,
    cellY2,
    cellPosition,
    KnownY2 (..),
    addTraceIn,

    -- * Grids sized at runtime
    withUniformSubplots,

    -- * The grid
    printGrid,
  )
where

import Graphics.Plotly.Grid
import Graphics.Plotly.Internal.Subplots
