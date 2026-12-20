{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}

-- |
-- Whole figures from rows of data in one call, as plotly.py's
-- @plotly.express@ makes them from a data frame. Each builder takes the
-- rows and options naming the columns to draw; the figure is the same as
-- plotly.py's for the same data and options, other than the template
-- (see the @template@ field of the options, t'Opts').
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
-- Whether a column is numbers, dates and times, or categories comes from
-- the type of its values ('KindOf'), not the values themselves: a
-- newtype over a number is a category unless marked 'numeric'.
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
-- the options, from @t'Px' c a ''Long'@ to @t'Px' c a ''WideY'@ (see 'Form'),
-- so lists for both @#x@ and @#y@, or a list for a chart that does not
-- take one, are type errors. Setting the option to a column, or to
-- 'Nothing', goes back to @''Long'@.
--
-- == Animations
--
-- @#animationFrame@ draws a frame per category, with a play button and a
-- slider; @#animationGroup@ says which marks are the same across frames.
--
-- == Trendlines
--
-- @scatterOf@ fits a line to each trace's points with @#trendline@:
-- least squares, LOWESS, or pandas' moving windows, matching statsmodels'
-- and pandas' results:
--
-- @
-- scatterOf tips $ px
--   & #x ?~ column "total_bill" (.bill)
--   & #y ?~ column "tip" (.tip)
--   & #trendline ?~ Ols olsOptions
-- @
--
-- == Images
--
-- 'imshow' draws a matrix of numbers as a heatmap and one of t'RGB' or
-- t'RGBA' colours as an image; 'imshowStack' draws several, as facets or
-- animation frames.
--
-- Not supported: a data frame's own wide form, every column without
-- @#x@ or @#y@ (give @#y .~ 'columnsOf' \@Row@ instead); JPEG images; and
-- per-channel @#zmin@ and @#zmax@.
module Graphics.Plotly.Express
  ( -- * Columns
    Column,
    column,
    columnsOf,
    ColumnValue,
    KindOf,
    ColumnKind (..),
    discrete,
    numeric,
    temporal,
    wideVariable,
    wideValue,
    TimeColumn,
    timeColumn,

    -- * Options
    Px,
    px,
    Form (..),
    Opts (..),
    Marginal (..),
    RenderMode (..),
    EcdfNorm (..),
    EcdfMode (..),
    TextAuto (..),
    Chart (..),
    ChartOptions,

    -- * Trendlines
    Trendline (..),
    TrendlineScope (..),
    OlsOptions (..),
    olsOptions,
    RollingOptions (..),
    rolling,
    Window (..),
    Aggregate (..),
    EwmOptions (..),
    ewm,
    Decay (..),
    EwmAggregate (..),
    OlsFit (..),
    olsFit,

    -- * Images
    Pixel,
    Channel,
    RGB (..),
    RGBA (..),
    ImageOrigin (..),
    ImageAspect (..),
    ContrastRescaling (..),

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
    imshowStack,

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

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Graphics.Plotly.Internal.Core (Figure, FigureGrid (..))
import Graphics.Plotly.Internal.Express (chartOf, imshowOf, imshowStackOf)
import Graphics.Plotly.Internal.Express.Options
import Graphics.Plotly.Internal.Express.Trendline (OlsFit (..), olsFit)

-- | Points, one trace per category (plotly.py's @px.scatter@). Marginal
-- plots go above (@#marginalX@) and to the right (@#marginalY@).
scatterOf :: [a] -> Px 'ScatterChart a w -> Figure 'NoGrid
scatterOf = chartOf

-- | Lines through the points in order, one per category or @#lineGroup@
-- (@px.line@).
lineOf :: [a] -> Px 'LineChart a w -> Figure 'NoGrid
lineOf = chartOf

-- | Stacked areas, one per category (@px.area@).
areaOf :: [a] -> Px 'AreaChart a w -> Figure 'NoGrid
areaOf = chartOf

-- | Bars, stacked by default (@px.bar@). With only one of x and y, bars
-- count rows by category, or run along the row numbers.
barOf :: [a] -> Px 'BarChart a w -> Figure 'NoGrid
barOf = chartOf

-- | A pie of @#values@ by @#names@ (@px.pie@).
pieOf :: [a] -> Px 'PieChart a w -> Figure 'NoGrid
pieOf = chartOf

-- | A funnel (@px.funnel@).
funnelOf :: [a] -> Px 'FunnelChart a w -> Figure 'NoGrid
funnelOf = chartOf

-- | A funnel of areas, of @#values@ by @#names@ (@px.funnel_area@).
funnelAreaOf :: [a] -> Px 'FunnelAreaChart a w -> Figure 'NoGrid
funnelAreaOf = chartOf

-- | A bar per task from its start to its end, on a date axis
-- (@px.timeline@). The start and end columns are required, as plotly.py
-- requires @x_start@ and @x_end@.
timelineOf :: [a] -> TimeColumn a -> TimeColumn a -> Px 'TimelineChart a w -> Figure 'NoGrid
timelineOf rs start end (Px o w) = chartOf @'TimelineChart rs (Px o {xStart = Just start, xEnd = Just end} w)

-- | A histogram, binned by plotly.js (@px.histogram@): of x, or of y
-- for a horizontal one; with both, y (or x) is summed in each bin.
histogramOf :: [a] -> Px 'HistogramChart a w -> Figure 'NoGrid
histogramOf = chartOf

-- | Box plots (@px.box@).
boxOf :: [a] -> Px 'BoxChart a w -> Figure 'NoGrid
boxOf = chartOf

-- | Violin plots (@px.violin@).
violinOf :: [a] -> Px 'ViolinChart a w -> Figure 'NoGrid
violinOf = chartOf

-- | Every point, jittered across its category (@px.strip@).
stripOf :: [a] -> Px 'StripChart a w -> Figure 'NoGrid
stripOf = chartOf

-- | Empirical cumulative distributions (@px.ecdf@).
ecdfOf :: [a] -> Px 'EcdfChart a w -> Figure 'NoGrid
ecdfOf = chartOf

-- | A 2D histogram (@px.density_heatmap@).
densityHeatmapOf :: [a] -> Px 'DensityHeatmapChart a w -> Figure 'NoGrid
densityHeatmapOf = chartOf

-- | Contours of a 2D histogram (@px.density_contour@).
densityContourOf :: [a] -> Px 'DensityContourChart a w -> Figure 'NoGrid
densityContourOf = chartOf

-- | An image, row by row from the top (@px.imshow@): a matrix of numbers
-- as a heatmap with square pixels, or of t'RGB' or t'RGBA' colours as an
-- image (by default a PNG; see @#binaryString@). Its rows are the numbers
-- of the matrix's columns and rows, from 0: @#x@ and @#y@ give their
-- coordinates, and titles. @#labels@ may name @"x"@, @"y"@ and
-- @"color"@.
imshow :: (Pixel p) => [[p]] -> Px 'ImshowChart Int w -> Figure 'NoGrid
imshow img = imshowOf [img]

-- | A stack of images of the same size (@px.imshow@ of an array sliced
-- along its first axis): a facet or an animation frame each. Its rows are
-- the numbers of the images, from 0, as well as the numbers of their
-- columns and rows: @#facetCol@, @#facetRow@ and @#animationFrame@ are
-- columns of the images' numbers, which give the images' categories, in
-- the order the images come in (as plotly.py's slices go). Without any of
-- them, each image is a column facet, named @facet_col@ as plotly.py's.
imshowStack :: (Pixel p) => [[[p]]] -> Px 'ImshowStackChart Int w -> Figure 'NoGrid
imshowStack = imshowStackOf

-- | A scatter plot of each pair of the columns given
-- (@px.scatter_matrix@). plotly.py uses every column of the data frame when
-- none are given; rows have no such list, so at least one is required.
scatterMatrixOf :: [a] -> NonEmpty (Column a) -> Px 'ScatterMatrixChart a w -> Figure 'NoGrid
scatterMatrixOf rs dims (Px o w) = chartOf @'ScatterMatrixChart rs (Px o {dimensions = toList dims} w)

-- | Parallel coordinates of the continuous columns among those given
-- (@px.parallel_coordinates@). Columns of categories are left out, as in
-- plotly.py: draw those with 'parallelCategoriesOf'. The 'NonEmpty' only
-- ensures that a column is given, so if every column given holds categories,
-- the chart is empty.
parallelCoordinatesOf :: [a] -> NonEmpty (Column a) -> Px 'ParallelCoordinatesChart a w -> Figure 'NoGrid
parallelCoordinatesOf rs dims (Px o w) = chartOf @'ParallelCoordinatesChart rs (Px o {dimensions = toList dims} w)

-- | Parallel categories of the columns given (@px.parallel_categories@).
parallelCategoriesOf :: [a] -> NonEmpty (Column a) -> Px 'ParallelCategoriesChart a w -> Figure 'NoGrid
parallelCategoriesOf rs dims (Px o w) = chartOf @'ParallelCategoriesChart rs (Px o {dimensions = toList dims} w)

-- | A sunburst of a hierarchy, by @#path@ or by @#ids@ and @#parents@
-- (@px.sunburst@).
sunburstOf :: [a] -> Px 'SunburstChart a w -> Figure 'NoGrid
sunburstOf = chartOf

-- | A treemap of a hierarchy, as 'sunburstOf' (@px.treemap@).
treemapOf :: [a] -> Px 'TreemapChart a w -> Figure 'NoGrid
treemapOf = chartOf

-- | An icicle plot of a hierarchy, as 'sunburstOf' (@px.icicle@).
icicleOf :: [a] -> Px 'IcicleChart a w -> Figure 'NoGrid
icicleOf = chartOf

-- | Points in 3D (@px.scatter_3d@).
scatter3dOf :: [a] -> Px 'Scatter3dChart a w -> Figure 'NoGrid
scatter3dOf = chartOf

-- | Lines in 3D (@px.line_3d@).
line3dOf :: [a] -> Px 'Line3dChart a w -> Figure 'NoGrid
line3dOf = chartOf

-- | Points in polar coordinates (@px.scatter_polar@).
scatterPolarOf :: [a] -> Px 'ScatterPolarChart a w -> Figure 'NoGrid
scatterPolarOf = chartOf

-- | Lines in polar coordinates (@px.line_polar@); @#lineClose@ closes them.
linePolarOf :: [a] -> Px 'LinePolarChart a w -> Figure 'NoGrid
linePolarOf = chartOf

-- | Wedges in polar coordinates, stacked by default (@px.bar_polar@).
barPolarOf :: [a] -> Px 'BarPolarChart a w -> Figure 'NoGrid
barPolarOf = chartOf

-- | Points in ternary coordinates, @#a@, @#b@ and @#c@ (@px.scatter_ternary@).
scatterTernaryOf :: [a] -> Px 'ScatterTernaryChart a w -> Figure 'NoGrid
scatterTernaryOf = chartOf

-- | Lines in ternary coordinates (@px.line_ternary@).
lineTernaryOf :: [a] -> Px 'LineTernaryChart a w -> Figure 'NoGrid
lineTernaryOf = chartOf

-- | Points on a geographic map, by @#lat@ and @#lon@ or by @#locations@
-- (@px.scatter_geo@).
scatterGeoOf :: [a] -> Px 'ScatterGeoChart a w -> Figure 'NoGrid
scatterGeoOf = chartOf

-- | Lines on a geographic map (@px.line_geo@).
lineGeoOf :: [a] -> Px 'LineGeoChart a w -> Figure 'NoGrid
lineGeoOf = chartOf

-- | Places on a geographic map, coloured (@px.choropleth@): countries by
-- default, or GeoJSON features.
choroplethOf :: [a] -> Px 'ChoroplethChart a w -> Figure 'NoGrid
choroplethOf = chartOf

-- | Points on a tile map (@px.scatter_map@).
scatterMapOf :: [a] -> Px 'ScatterMapChart a w -> Figure 'NoGrid
scatterMapOf = chartOf

-- | Lines on a tile map (@px.line_map@).
lineMapOf :: [a] -> Px 'LineMapChart a w -> Figure 'NoGrid
lineMapOf = chartOf

-- | GeoJSON features on a tile map, coloured (@px.choropleth_map@).
choroplethMapOf :: [a] -> Px 'ChoroplethMapChart a w -> Figure 'NoGrid
choroplethMapOf = chartOf

-- | A heatmap of points' density on a tile map (@px.density_map@).
densityMapOf :: [a] -> Px 'DensityMapChart a w -> Figure 'NoGrid
densityMapOf = chartOf
