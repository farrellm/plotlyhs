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
-- (@#symbol@ on a bar chart) is a type error.
--
-- == Wide-form data
--
-- On the cartesian charts, @#x@ or @#y@ may be a non-empty list of
-- columns, as plotly.py takes wide-form data:
--
-- @
-- lineOf prices $ px
--   & #x ?~ column "date" (.date)
--   & #y .~ (column "AAPL" (.aapl) :| [column "GOOG" (.goog)])
-- @
--
-- draws a line per column, coloured by 'wideVariable', the column of the
-- columns' names; their values are 'wideValue'. A list changes the type of
-- the options, from @'Px' c a ''Long'@ to @'Px' c a ''WideY'@ (see 'Form'),
-- so lists for both @#x@ and @#y@, or a list for a chart that does not
-- take one, are type errors. Setting the option to a column, or to
-- 'Nothing', goes back to @''Long'@.
--
-- == Animations
--
-- @#animationFrame@ draws a frame per category, with a play button and a
-- slider; @#animationGroup@ says which marks are the same across frames.
--
-- Not supported: trendlines, marginal heatmaps, RGB images, and data
-- frames' own wide form (every column of the frame, without @#x@ or @#y@).
module Graphics.Plotly.Express
  ( -- * Columns
    Column,
    column,
    discrete,
    wideVariable,
    wideValue,
    TimeColumn,
    timeColumn,

    -- * Options
    Px,
    px,
    Form (..),
    KnownForm,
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
    funnelAreaOf,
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

    -- * Many dimensions
    scatterMatrixOf,
    parallelCoordinatesOf,
    parallelCategoriesOf,

    -- * Hierarchies
    sunburstOf,
    treemapOf,
    icicleOf,

    -- * 3D, polar and ternary
    scatter3dOf,
    line3dOf,
    scatterPolarOf,
    linePolarOf,
    barPolarOf,
    scatterTernaryOf,
    lineTernaryOf,

    -- * Maps
    scatterGeoOf,
    lineGeoOf,
    choroplethOf,
    scatterMapOf,
    lineMapOf,
    choroplethMapOf,
    densityMapOf,
  )
where

import Data.Aeson (ToJSON)
import Graphics.Plotly.Internal.Core (Figure, FigureGrid (..))
import Graphics.Plotly.Internal.Express (chartOf, imshowOf)
import Graphics.Plotly.Internal.Express.Options

-- | Points, one trace per category (plotly.py's @px.scatter@). Marginal
-- plots go above (@#marginalX@) and to the right (@#marginalY@).
scatterOf :: (KnownForm w) => [a] -> Px 'ScatterChart a w -> Figure 'NoGrid
scatterOf = chartOf

-- | Lines through the points in order, one per category or @#lineGroup@
-- (@px.line@).
lineOf :: (KnownForm w) => [a] -> Px 'LineChart a w -> Figure 'NoGrid
lineOf = chartOf

-- | Stacked areas, one per category (@px.area@).
areaOf :: (KnownForm w) => [a] -> Px 'AreaChart a w -> Figure 'NoGrid
areaOf = chartOf

-- | Bars, stacked by default (@px.bar@). With only one of x and y, bars
-- count rows by category, or run along the row numbers.
barOf :: (KnownForm w) => [a] -> Px 'BarChart a w -> Figure 'NoGrid
barOf = chartOf

-- | A pie of @#values@ by @#names@ (@px.pie@).
pieOf :: (KnownForm w) => [a] -> Px 'PieChart a w -> Figure 'NoGrid
pieOf = chartOf

-- | A funnel (@px.funnel@).
funnelOf :: (KnownForm w) => [a] -> Px 'FunnelChart a w -> Figure 'NoGrid
funnelOf = chartOf

-- | A funnel of areas, of @#values@ by @#names@ (@px.funnel_area@).
funnelAreaOf :: (KnownForm w) => [a] -> Px 'FunnelAreaChart a w -> Figure 'NoGrid
funnelAreaOf = chartOf

-- | A bar per task from its start to its end, on a date axis
-- (@px.timeline@). The start and end columns are required, as plotly.py
-- requires @x_start@ and @x_end@.
timelineOf :: forall a w. (KnownForm w) => [a] -> TimeColumn a -> TimeColumn a -> Px 'TimelineChart a w -> Figure 'NoGrid
timelineOf rs start end (Px o) = chartOf @'TimelineChart @a @w rs (Px o {xStart = Just start, xEnd = Just end})

-- | A histogram, binned by plotly.js (@px.histogram@): of x, or of y
-- for a horizontal one; with both, y (or x) is summed in each bin.
histogramOf :: (KnownForm w) => [a] -> Px 'HistogramChart a w -> Figure 'NoGrid
histogramOf = chartOf

-- | Box plots (@px.box@).
boxOf :: (KnownForm w) => [a] -> Px 'BoxChart a w -> Figure 'NoGrid
boxOf = chartOf

-- | Violin plots (@px.violin@).
violinOf :: (KnownForm w) => [a] -> Px 'ViolinChart a w -> Figure 'NoGrid
violinOf = chartOf

-- | Every point, jittered across its category (@px.strip@).
stripOf :: (KnownForm w) => [a] -> Px 'StripChart a w -> Figure 'NoGrid
stripOf = chartOf

-- | Empirical cumulative distributions (@px.ecdf@).
ecdfOf :: (KnownForm w) => [a] -> Px 'EcdfChart a w -> Figure 'NoGrid
ecdfOf = chartOf

-- | A 2D histogram (@px.density_heatmap@).
densityHeatmapOf :: (KnownForm w) => [a] -> Px 'DensityHeatmapChart a w -> Figure 'NoGrid
densityHeatmapOf = chartOf

-- | Contours of a 2D histogram (@px.density_contour@).
densityContourOf :: (KnownForm w) => [a] -> Px 'DensityContourChart a w -> Figure 'NoGrid
densityContourOf = chartOf

-- | A matrix as a heatmap with square pixels, row by row from the top
-- (@px.imshow@ of a 2D array). Its rows are the numbers of the matrix's
-- columns and rows, from 0: @#x@ and @#y@ give their coordinates, and
-- titles. @#labels@ may name @"x"@, @"y"@ and @"color"@.
imshow :: (ToJSON z) => [[z]] -> Px 'ImshowChart Int w -> Figure 'NoGrid
imshow = imshowOf

-- | A scatter plot of each pair of @#dimensions@ (@px.scatter_matrix@).
scatterMatrixOf :: (KnownForm w) => [a] -> Px 'ScatterMatrixChart a w -> Figure 'NoGrid
scatterMatrixOf = chartOf

-- | Parallel coordinates of the @#dimensions@, the continuous ones
-- (@px.parallel_coordinates@).
parallelCoordinatesOf :: (KnownForm w) => [a] -> Px 'ParallelCoordinatesChart a w -> Figure 'NoGrid
parallelCoordinatesOf = chartOf

-- | Parallel categories of the @#dimensions@ (@px.parallel_categories@).
parallelCategoriesOf :: (KnownForm w) => [a] -> Px 'ParallelCategoriesChart a w -> Figure 'NoGrid
parallelCategoriesOf = chartOf

-- | A sunburst of a hierarchy, by @#path@ or by @#ids@ and @#parents@
-- (@px.sunburst@).
sunburstOf :: (KnownForm w) => [a] -> Px 'SunburstChart a w -> Figure 'NoGrid
sunburstOf = chartOf

-- | A treemap of a hierarchy, as 'sunburstOf' (@px.treemap@).
treemapOf :: (KnownForm w) => [a] -> Px 'TreemapChart a w -> Figure 'NoGrid
treemapOf = chartOf

-- | An icicle plot of a hierarchy, as 'sunburstOf' (@px.icicle@).
icicleOf :: (KnownForm w) => [a] -> Px 'IcicleChart a w -> Figure 'NoGrid
icicleOf = chartOf

-- | Points in 3D (@px.scatter_3d@).
scatter3dOf :: (KnownForm w) => [a] -> Px 'Scatter3dChart a w -> Figure 'NoGrid
scatter3dOf = chartOf

-- | Lines in 3D (@px.line_3d@).
line3dOf :: (KnownForm w) => [a] -> Px 'Line3dChart a w -> Figure 'NoGrid
line3dOf = chartOf

-- | Points in polar coordinates (@px.scatter_polar@).
scatterPolarOf :: (KnownForm w) => [a] -> Px 'ScatterPolarChart a w -> Figure 'NoGrid
scatterPolarOf = chartOf

-- | Lines in polar coordinates (@px.line_polar@); @#lineClose@ closes them.
linePolarOf :: (KnownForm w) => [a] -> Px 'LinePolarChart a w -> Figure 'NoGrid
linePolarOf = chartOf

-- | Wedges in polar coordinates, stacked by default (@px.bar_polar@).
barPolarOf :: (KnownForm w) => [a] -> Px 'BarPolarChart a w -> Figure 'NoGrid
barPolarOf = chartOf

-- | Points in ternary coordinates, @#a@, @#b@ and @#c@ (@px.scatter_ternary@).
scatterTernaryOf :: (KnownForm w) => [a] -> Px 'ScatterTernaryChart a w -> Figure 'NoGrid
scatterTernaryOf = chartOf

-- | Lines in ternary coordinates (@px.line_ternary@).
lineTernaryOf :: (KnownForm w) => [a] -> Px 'LineTernaryChart a w -> Figure 'NoGrid
lineTernaryOf = chartOf

-- | Points on a geographic map, by @#lat@ and @#lon@ or by @#locations@
-- (@px.scatter_geo@).
scatterGeoOf :: (KnownForm w) => [a] -> Px 'ScatterGeoChart a w -> Figure 'NoGrid
scatterGeoOf = chartOf

-- | Lines on a geographic map (@px.line_geo@).
lineGeoOf :: (KnownForm w) => [a] -> Px 'LineGeoChart a w -> Figure 'NoGrid
lineGeoOf = chartOf

-- | Places on a geographic map, coloured (@px.choropleth@): countries by
-- default, or GeoJSON features.
choroplethOf :: (KnownForm w) => [a] -> Px 'ChoroplethChart a w -> Figure 'NoGrid
choroplethOf = chartOf

-- | Points on a tile map (@px.scatter_map@).
scatterMapOf :: (KnownForm w) => [a] -> Px 'ScatterMapChart a w -> Figure 'NoGrid
scatterMapOf = chartOf

-- | Lines on a tile map (@px.line_map@).
lineMapOf :: (KnownForm w) => [a] -> Px 'LineMapChart a w -> Figure 'NoGrid
lineMapOf = chartOf

-- | GeoJSON features on a tile map, coloured (@px.choropleth_map@).
choroplethMapOf :: (KnownForm w) => [a] -> Px 'ChoroplethMapChart a w -> Figure 'NoGrid
choroplethMapOf = chartOf

-- | A heatmap of points' density on a tile map (@px.density_map@).
densityMapOf :: (KnownForm w) => [a] -> Px 'DensityMapChart a w -> Figure 'NoGrid
densityMapOf = chartOf
