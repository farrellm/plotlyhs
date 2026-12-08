{-# LANGUAGE DataKinds #-}

-- |
-- Whole figures from rows of data in one call, as plotly.py's
-- @plotly.express@ makes them from a data frame. Each builder takes the
-- rows and options naming the columns to draw; the figure is the same as
-- plotly.py's for the same data and options, other than the template
-- (see 'Opts''s @template@).
--
-- @
-- import Graphics.Plotly.Express
-- import Optics.Core
--
-- data Flower = Flower {width :: Double, len :: Double, species :: Text}
--
-- fig :: [Flower] -> Figure 'NoGrid
-- fig flowers =
--   scatterOf flowers $
--     px
--       & #x ?~ column "width" (.width)
--       & #y ?~ column "length" (.len)
--       & #color ?~ column "species" (.species)
--       & #marginalY ?~ MarginalBox
-- @
--
-- A column is named, and its name titles axes, legends and hover
-- labels; @#labels@ renames columns for display. Colouring, symbols,
-- dashes and patterns by a column of categories make a trace per
-- category, in a legend group; colouring by a column of numbers uses a
-- colour scale. @#facetRow@ and @#facetCol@ draw a subplot per category.
--
-- Each builder takes only plotly.py's options for it: setting another
-- (@#symbol@ on a bar chart) is a type error. Not supported: animation
-- frames, trendlines, wide-form data and RGB images.
module Graphics.Plotly.Express
  ( -- * Columns
    Column,
    column,
    discrete,
    TimeColumn,
    timeColumn,

    -- * Options
    Px,
    px,
    Opts (..),
    Marginal (..),
    RenderMode (..),
    EcdfNorm (..),
    EcdfMode (..),
    TextAuto (..),
    ImageOrigin (..),
    ImageAspect (..),
    Chart (..),
    ChartOptions,

    -- * Basic charts
    scatterOf,
    lineOf,
    areaOf,
    barOf,
    pieOf,
    funnelOf,
    timelineOf,

    -- * Distributions
    histogramOf,
    boxOf,
    violinOf,
    stripOf,
    ecdfOf,

    -- * Two dimensions and images
    densityHeatmapOf,
    densityContourOf,
    imshow,

    -- * Other kinds of subplot
    scatter3dOf,
    scatterPolarOf,
    parallelCoordinatesOf,
    sunburstOf,
    treemapOf,
    scatterMapOf,
    choroplethMapOf,
  )
where

import Data.Aeson (ToJSON)
import Graphics.Plotly.Internal.Core (Figure, FigureGrid (..))
import Graphics.Plotly.Internal.Express (chartOf, imshowOf)
import Graphics.Plotly.Internal.Express.Options

-- | Points, one trace per category (plotly.py's @px.scatter@). Marginal
-- plots go above (@#marginalX@) and to the right (@#marginalY@).
scatterOf :: [a] -> Px 'ScatterChart a -> Figure 'NoGrid
scatterOf = chartOf

-- | Lines through the points in order, one per category or @#lineGroup@
-- (@px.line@).
lineOf :: [a] -> Px 'LineChart a -> Figure 'NoGrid
lineOf = chartOf

-- | Stacked areas, one per category (@px.area@).
areaOf :: [a] -> Px 'AreaChart a -> Figure 'NoGrid
areaOf = chartOf

-- | Bars, stacked by default (@px.bar@). With only one of x and y, bars
-- count rows by category, or run along the row numbers.
barOf :: [a] -> Px 'BarChart a -> Figure 'NoGrid
barOf = chartOf

-- | A pie of @#values@ by @#names@ (@px.pie@).
pieOf :: [a] -> Px 'PieChart a -> Figure 'NoGrid
pieOf = chartOf

-- | A funnel (@px.funnel@).
funnelOf :: [a] -> Px 'FunnelChart a -> Figure 'NoGrid
funnelOf = chartOf

-- | A bar per task from its start to its end, on a date axis
-- (@px.timeline@). The start and end columns are required, as plotly.py
-- requires @x_start@ and @x_end@.
timelineOf :: [a] -> TimeColumn a -> TimeColumn a -> Px 'TimelineChart a -> Figure 'NoGrid
timelineOf rs start end (Px o) = chartOf @'TimelineChart rs (Px o {xStart = Just start, xEnd = Just end})

-- | A histogram, binned by plotly.js (@px.histogram@): of x, or of y
-- for a horizontal one; with both, y (or x) is summed in each bin.
histogramOf :: [a] -> Px 'HistogramChart a -> Figure 'NoGrid
histogramOf = chartOf

-- | Box plots (@px.box@).
boxOf :: [a] -> Px 'BoxChart a -> Figure 'NoGrid
boxOf = chartOf

-- | Violin plots (@px.violin@).
violinOf :: [a] -> Px 'ViolinChart a -> Figure 'NoGrid
violinOf = chartOf

-- | Every point, jittered across its category (@px.strip@).
stripOf :: [a] -> Px 'StripChart a -> Figure 'NoGrid
stripOf = chartOf

-- | Empirical cumulative distributions (@px.ecdf@).
ecdfOf :: [a] -> Px 'EcdfChart a -> Figure 'NoGrid
ecdfOf = chartOf

-- | A 2D histogram (@px.density_heatmap@).
densityHeatmapOf :: [a] -> Px 'DensityHeatmapChart a -> Figure 'NoGrid
densityHeatmapOf = chartOf

-- | Contours of a 2D histogram (@px.density_contour@).
densityContourOf :: [a] -> Px 'DensityContourChart a -> Figure 'NoGrid
densityContourOf = chartOf

-- | A matrix as a heatmap with square pixels, row by row from the top
-- (@px.imshow@ of a 2D array). Its rows are the numbers of the matrix's
-- columns and rows, from 0: @#x@ and @#y@ give their coordinates, and
-- titles. @#labels@ may name @"x"@, @"y"@ and @"color"@.
imshow :: (ToJSON z) => [[z]] -> Px 'ImshowChart Int -> Figure 'NoGrid
imshow = imshowOf

-- | Points in 3D (@px.scatter_3d@).
scatter3dOf :: [a] -> Px 'Scatter3dChart a -> Figure 'NoGrid
scatter3dOf = chartOf

-- | Points in polar coordinates (@px.scatter_polar@).
scatterPolarOf :: [a] -> Px 'ScatterPolarChart a -> Figure 'NoGrid
scatterPolarOf = chartOf

-- | Parallel coordinates of the @#dimensions@, the continuous ones
-- (@px.parallel_coordinates@).
parallelCoordinatesOf :: [a] -> Px 'ParallelCoordinatesChart a -> Figure 'NoGrid
parallelCoordinatesOf = chartOf

-- | A sunburst of a hierarchy, by @#path@ or by @#ids@ and @#parents@
-- (@px.sunburst@).
sunburstOf :: [a] -> Px 'SunburstChart a -> Figure 'NoGrid
sunburstOf = chartOf

-- | A treemap of a hierarchy, as 'sunburstOf' (@px.treemap@).
treemapOf :: [a] -> Px 'TreemapChart a -> Figure 'NoGrid
treemapOf = chartOf

-- | Points on a tile map (@px.scatter_map@).
scatterMapOf :: [a] -> Px 'ScatterMapChart a -> Figure 'NoGrid
scatterMapOf = chartOf

-- | GeoJSON features on a tile map, coloured (@px.choropleth_map@).
choroplethMapOf :: [a] -> Px 'ChoroplethMapChart a -> Figure 'NoGrid
choroplethMapOf = chartOf
