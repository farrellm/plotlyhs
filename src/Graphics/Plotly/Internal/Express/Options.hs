{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The options of "Graphics.Plotly.Express", and which charts take
-- which.
module Graphics.Plotly.Internal.Express.Options
  ( -- * Columns
    Column (..),
    column,
    discrete,
    TimeColumn (..),
    timeColumn,

    -- * Options
    Px (..),
    px,
    Opts (..),
    defaultOpts,
    mapColumns,
    Marginal (..),
    RenderMode (..),
    EcdfNorm (..),
    EcdfMode (..),
    TextAuto (..),
    ImageOrigin (..),
    ImageAspect (..),

    -- * Charts
    Chart (..),
    KnownChart (..),
    ChartOptions,
    ChartFunction,
    HasOption,
    OptionCheck',
  )
where

import Data.Aeson (ToJSON, Value, toJSON)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (LocalTime)
import Data.Type.Bool (If)
import GHC.Generics (Generic)
import GHC.TypeError (ErrorMessage (..), TypeError)
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import Graphics.Plotly.Enums (Barnorm, Boxmode, Boxpoints, Branchvalues, Direction (..), FillpatternShape, Histfunc, Histnorm, LayoutBarmode (..), Orientation, ScatterLineShape)
import Graphics.Plotly.Enums qualified as E
import Graphics.Plotly.Grid (check)
import Graphics.Plotly.Types (Color, Template)
import Optics.Core

-- | A column of the data: its name, which titles axes, legends and hover
-- labels, and its value in each row. Columns with the same name are the
-- same column: the first one given is used.
--
-- A column whose values are all numbers is continuous: colouring by it
-- uses a colour scale, as plotly.py colours by a numeric column. Other
-- columns, and those marked 'discrete', are categories.
data Column a = Column
  { name :: Text,
    value :: a -> Value,
    isDiscrete :: Bool
  }

-- | A column named @n@ with the values of a function of each row.
column :: (ToJSON b) => Text -> (a -> b) -> Column a
column n f = Column n (toJSON . f) False

-- | The same column, as categories even if its values are numbers.
discrete :: Column a -> Column a
discrete c = c {isDiscrete = True}

-- | A column of times, for 'Graphics.Plotly.Express.timelineOf'.
data TimeColumn a = TimeColumn
  { name :: Text,
    time :: a -> LocalTime
  }

-- | A column of times named @n@.
timeColumn :: Text -> (a -> LocalTime) -> TimeColumn a
timeColumn = TimeColumn

-- | Where a marginal plot goes, and what it draws: beside the main plot,
-- one trace per group.
data Marginal
  = -- | A box plot of the points, drawn as ticks.
    MarginalRug
  | MarginalBox
  | MarginalViolin
  | MarginalHistogram
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Whether a scatter plot uses @scatter@ (SVG) or @scattergl@ (WebGL)
-- traces.
data RenderMode
  = -- | WebGL for more than 1000 rows, unless lines are splines.
    RenderAuto
  | RenderSvg
  | RenderWebgl
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | What an ECDF plots.
data EcdfNorm
  = -- | Counts.
    EcdfCount
  | -- | Fractions of the total, from 0 to 1.
    EcdfProbability
  | -- | Percentages of the total.
    EcdfPercent
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Which way an ECDF accumulates.
data EcdfMode
  = -- | The points at or below each value.
    EcdfStandard
  | -- | The points at or above each value.
    EcdfReversed
  | -- | The points above each value.
    EcdfComplementary
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Values written on bars and heatmap cells.
data TextAuto
  = -- | As they are.
    TextAuto
  | -- | With a d3 format: @TextFormat ".2s"@.
    TextFormat Text
  deriving stock (Eq, Ord, Show)

-- | Where an image's first row goes.
data ImageOrigin
  = -- | At the top, as images are drawn.
    OriginUpper
  | -- | At the bottom, as plots are drawn.
    OriginLower
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The shape of an image's pixels.
data ImageAspect
  = -- | Square.
    AspectEqual
  | -- | Whatever fills the plot.
    AspectAuto
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The options of an Express chart, named as plotly.py's are, in camel
-- case. Set them on a 'Px' with their labels (@#color@, @#facetCol@, …);
-- each chart takes only some of them (see each chart's documentation),
-- and setting another is a type error.
--
-- @col@ is the type of a column ('Column' of the row type) and @time@ of
-- a column of times ('TimeColumn').
data Opts col time = Opts
  { -- | The x coordinates.
    x :: Maybe col,
    -- | The y coordinates.
    y :: Maybe col,
    -- | The z coordinates, or the values a density chart aggregates.
    z :: Maybe col,
    -- | Polar radii.
    r :: Maybe col,
    -- | Polar angles.
    theta :: Maybe col,
    -- | Latitudes.
    lat :: Maybe col,
    -- | Longitudes.
    lon :: Maybe col,
    -- | Ids of the GeoJSON features to colour.
    locations :: Maybe col,
    -- | Sector names.
    names :: Maybe col,
    -- | Sector values.
    values :: Maybe col,
    -- | Parents of sectors, by id or name.
    parents :: Maybe col,
    -- | Ids of sectors.
    ids :: Maybe col,
    -- | Columns from the root of a hierarchy to its leaves, in place of
    -- 'ids', 'names' and 'parents'. Values are summed up the hierarchy.
    path :: [col],
    -- | The columns of a parallel coordinates plot.
    dimensions :: [col],
    -- | Where bars start.
    base :: Maybe col,
    -- | Where each task of a timeline starts: set by
    -- 'Graphics.Plotly.Express.timelineOf', not an option.
    xStart :: Maybe time,
    -- | Where each task of a timeline ends: set by
    -- 'Graphics.Plotly.Express.timelineOf', not an option.
    xEnd :: Maybe time,
    -- | Colour the marks by this column: by a colour scale for a
    -- continuous column, or else with a colour per category (a trace per
    -- category).
    color :: Maybe col,
    -- | A marker symbol per category.
    symbol :: Maybe col,
    -- | Size markers by this column, by area.
    size :: Maybe col,
    -- | A line dash pattern per category.
    lineDash :: Maybe col,
    -- | A fill pattern per category.
    patternShape :: Maybe col,
    -- | A separate line per category, all alike.
    lineGroup :: Maybe col,
    -- | Text by each mark.
    text :: Maybe col,
    -- | Shown in bold at the top of each hover label.
    hoverName :: Maybe col,
    -- | More columns in the hover labels.
    hoverData :: [col],
    -- | Columns in each trace's @customdata@, for events.
    customData :: [col],
    -- | A row of subplots per category.
    facetRow :: Maybe col,
    -- | A column of subplots per category.
    facetCol :: Maybe col,
    -- | Wrap the column facets into rows of at most this many; 0 for one
    -- row. Ignored with a 'facetRow' or marginal plots.
    facetColWrap :: Int,
    -- | The space between rows of facets, as a fraction of the height:
    -- by default 0.03, or 0.07 when wrapped.
    facetRowSpacing :: Maybe Double,
    -- | The space between columns of facets, as a fraction of the width:
    -- by default 0.02.
    facetColSpacing :: Maybe Double,
    -- | The sizes of x error bars, or of those above if 'errorXMinus' is
    -- set.
    errorX :: Maybe col,
    -- | The sizes of x error bars below.
    errorXMinus :: Maybe col,
    -- | The sizes of y error bars, or of those above if 'errorYMinus' is
    -- set.
    errorY :: Maybe col,
    -- | The sizes of y error bars below.
    errorYMinus :: Maybe col,
    -- | The sizes of z error bars, or of those above if 'errorZMinus' is
    -- set.
    errorZ :: Maybe col,
    -- | The sizes of z error bars below.
    errorZMinus :: Maybe col,
    -- | The order of a column's categories, by the column's name: for
    -- legends, facets and axes. Categories not listed follow, in the order
    -- they first appear.
    categoryOrders :: [(Text, [Value])],
    -- | Labels for columns, by their names, used in place of the names.
    labels :: [(Text, Text)],
    -- | The colours of categories, in turn. By default the template's.
    colorDiscreteSequence :: Maybe [Color],
    -- | The colours of some categories, by value; the others take colours
    -- from 'colorDiscreteSequence'.
    colorDiscreteMap :: [(Value, Color)],
    -- | The colour scale of a continuous 'color', as colours evenly
    -- spaced: @"Graphics.Plotly.Colors.Sequential".viridis@. By default
    -- the template's.
    colorContinuousScale :: Maybe [Color],
    -- | The values at the ends of the colour scale.
    rangeColor :: Maybe (Double, Double),
    -- | The value at the middle of the colour scale.
    colorContinuousMidpoint :: Maybe Double,
    -- | The symbols of categories, in turn.
    symbolSequence :: Maybe [E.Symbol],
    -- | The symbols of some categories, by value.
    symbolMap :: [(Value, E.Symbol)],
    -- | The dash patterns of categories, in turn (@"solid"@, @"dot"@,
    -- …).
    lineDashSequence :: Maybe [Text],
    -- | The dash patterns of some categories, by value.
    lineDashMap :: [(Value, Text)],
    -- | The fill patterns of categories, in turn.
    patternShapeSequence :: Maybe [FillpatternShape],
    -- | The fill patterns of some categories, by value.
    patternShapeMap :: [(Value, FillpatternShape)],
    -- | The opacity of the marks, from 0 to 1.
    opacity :: Maybe Double,
    -- | The size in pixels of the largest marker, for 'size'. By default
    -- 20.
    sizeMax :: Maybe Double,
    -- | A plot of the x values above the main one.
    marginalX :: Maybe Marginal,
    -- | A plot of the y values to the right of the main one.
    marginalY :: Maybe Marginal,
    -- | A plot of the distribution beside the main one, along its axis.
    marginal :: Maybe Marginal,
    -- | Which way bars, boxes and the like go. By default from which of x
    -- and y are set, and which are continuous.
    orientation :: Maybe Orientation,
    -- | A logarithmic x axis.
    logX :: Bool,
    -- | A logarithmic y axis.
    logY :: Bool,
    -- | A logarithmic z axis.
    logZ :: Bool,
    -- | A logarithmic radial axis.
    logR :: Bool,
    -- | The range of the x axis.
    rangeX :: Maybe (Double, Double),
    -- | The range of the y axis.
    rangeY :: Maybe (Double, Double),
    -- | The range of the z axis.
    rangeZ :: Maybe (Double, Double),
    -- | The range of the radial axis.
    rangeR :: Maybe (Double, Double),
    -- | The angles a polar plot spans, in degrees.
    rangeTheta :: Maybe (Double, Double),
    -- | The figure's title.
    title :: Maybe Text,
    -- | A subtitle, under the title.
    subtitle :: Maybe Text,
    -- | The figure's template. Without one, none is set, and the colours
    -- and symbols are plotly.py's default template's.
    template :: Maybe Template,
    -- | The figure's width in pixels.
    width :: Maybe Int,
    -- | The figure's height in pixels.
    height :: Maybe Int,
    -- | Markers on the lines.
    markers :: Bool,
    -- | Lines between the points (for an ECDF).
    lines :: Bool,
    -- | How lines join their points.
    lineShape :: Maybe ScatterLineShape,
    -- | SVG or WebGL traces.
    renderMode :: RenderMode,
    -- | How bars of different traces at the same place are drawn. By
    -- default stacked, negative values below zero.
    barmode :: LayoutBarmode,
    -- | Normalize stacked bars to fractions or percentages.
    barnorm :: Maybe Barnorm,
    -- | Normalize stacked areas to fractions or percentages.
    groupnorm :: Maybe Barnorm,
    -- | Write the values on bars or heatmap cells.
    textAuto :: Maybe TextAuto,
    -- | What a histogram counts: points by default, or fractions,
    -- percentages or densities.
    histnorm :: Maybe Histnorm,
    -- | How a histogram aggregates its values: by default a count, or a
    -- sum when both x and y (or z) are set.
    histfunc :: Maybe Histfunc,
    -- | The most bins a histogram has.
    nbins :: Maybe Int,
    -- | The most bins along x.
    nbinsx :: Maybe Int,
    -- | The most bins along y.
    nbinsy :: Maybe Int,
    -- | A cumulative histogram.
    cumulative :: Bool,
    -- | Which points a box or violin plot shows beside it. By default the
    -- outliers.
    points :: Maybe Boxpoints,
    -- | Notched boxes.
    notched :: Bool,
    -- | A box plot inside each violin.
    box :: Bool,
    -- | How boxes at the same place are drawn: by default side by side.
    boxmode :: Maybe Boxmode,
    -- | How violins at the same place are drawn: by default side by side.
    violinmode :: Maybe Boxmode,
    -- | How strips at the same place are drawn: by default side by side.
    stripmode :: Maybe Boxmode,
    -- | What an ECDF counts.
    ecdfnorm :: EcdfNorm,
    -- | Which way an ECDF accumulates.
    ecdfmode :: EcdfMode,
    -- | The fraction of a pie's radius cut out, for a donut.
    hole :: Maybe Double,
    -- | Whether a sector's value includes its children's ('BranchvaluesTotal')
    -- or adds to them. By default 'BranchvaluesTotal' with a 'path'.
    branchvalues :: Maybe Branchvalues,
    -- | The most levels shown at once.
    maxdepth :: Maybe Int,
    -- | Which way polar angles go.
    direction :: Direction,
    -- | Where polar angles start, in degrees counterclockwise from east.
    startAngle :: Double,
    -- | The map's zoom level.
    zoom :: Maybe Double,
    -- | The map's centre, as latitude and longitude.
    center :: Maybe (Double, Double),
    -- | The map's style: @"open-street-map"@, @"carto-positron"@, ….
    mapStyle :: Maybe Text,
    -- | GeoJSON features, for 'locations'.
    geojson :: Maybe Value,
    -- | The key of a feature that 'locations' matches: @"id"@ by default,
    -- or a path such as @"properties.name"@.
    featureidkey :: Maybe Text,
    -- | Where an image's first row goes.
    origin :: ImageOrigin,
    -- | The shape of an image's pixels.
    aspect :: ImageAspect
  }
  deriving stock (Generic)

-- | Nothing set, with plotly.py's defaults.
defaultOpts :: Opts col time
defaultOpts =
  Opts
    { x = Nothing,
      y = Nothing,
      z = Nothing,
      r = Nothing,
      theta = Nothing,
      lat = Nothing,
      lon = Nothing,
      locations = Nothing,
      names = Nothing,
      values = Nothing,
      parents = Nothing,
      ids = Nothing,
      path = [],
      dimensions = [],
      base = Nothing,
      xStart = Nothing,
      xEnd = Nothing,
      color = Nothing,
      symbol = Nothing,
      size = Nothing,
      lineDash = Nothing,
      patternShape = Nothing,
      lineGroup = Nothing,
      text = Nothing,
      hoverName = Nothing,
      hoverData = [],
      customData = [],
      facetRow = Nothing,
      facetCol = Nothing,
      facetColWrap = 0,
      facetRowSpacing = Nothing,
      facetColSpacing = Nothing,
      errorX = Nothing,
      errorXMinus = Nothing,
      errorY = Nothing,
      errorYMinus = Nothing,
      errorZ = Nothing,
      errorZMinus = Nothing,
      categoryOrders = [],
      labels = [],
      colorDiscreteSequence = Nothing,
      colorDiscreteMap = [],
      colorContinuousScale = Nothing,
      rangeColor = Nothing,
      colorContinuousMidpoint = Nothing,
      symbolSequence = Nothing,
      symbolMap = [],
      lineDashSequence = Nothing,
      lineDashMap = [],
      patternShapeSequence = Nothing,
      patternShapeMap = [],
      opacity = Nothing,
      sizeMax = Nothing,
      marginalX = Nothing,
      marginalY = Nothing,
      marginal = Nothing,
      orientation = Nothing,
      logX = False,
      logY = False,
      logZ = False,
      logR = False,
      rangeX = Nothing,
      rangeY = Nothing,
      rangeZ = Nothing,
      rangeR = Nothing,
      rangeTheta = Nothing,
      title = Nothing,
      subtitle = Nothing,
      template = Nothing,
      width = Nothing,
      height = Nothing,
      markers = False,
      lines = True,
      lineShape = Nothing,
      renderMode = RenderAuto,
      barmode = LayoutBarmodeRelative,
      barnorm = Nothing,
      groupnorm = Nothing,
      textAuto = Nothing,
      histnorm = Nothing,
      histfunc = Nothing,
      nbins = Nothing,
      nbinsx = Nothing,
      nbinsy = Nothing,
      cumulative = False,
      points = Nothing,
      notched = False,
      box = False,
      boxmode = Nothing,
      violinmode = Nothing,
      stripmode = Nothing,
      ecdfnorm = EcdfProbability,
      ecdfmode = EcdfStandard,
      hole = Nothing,
      branchvalues = Nothing,
      maxdepth = Nothing,
      direction = DirectionClockwise,
      startAngle = 90,
      zoom = Nothing,
      center = Nothing,
      mapStyle = Nothing,
      geojson = Nothing,
      featureidkey = Nothing,
      origin = OriginUpper,
      aspect = AspectEqual
    }

-- | Change the columns.
mapColumns :: (col -> col') -> (time -> time') -> Opts col time -> Opts col' time'
mapColumns f g o =
  o
    { x = f <$> o.x,
      y = f <$> o.y,
      z = f <$> o.z,
      r = f <$> o.r,
      theta = f <$> o.theta,
      lat = f <$> o.lat,
      lon = f <$> o.lon,
      locations = f <$> o.locations,
      names = f <$> o.names,
      values = f <$> o.values,
      parents = f <$> o.parents,
      ids = f <$> o.ids,
      path = f <$> o.path,
      dimensions = f <$> o.dimensions,
      base = f <$> o.base,
      xStart = g <$> o.xStart,
      xEnd = g <$> o.xEnd,
      color = f <$> o.color,
      symbol = f <$> o.symbol,
      size = f <$> o.size,
      lineDash = f <$> o.lineDash,
      patternShape = f <$> o.patternShape,
      lineGroup = f <$> o.lineGroup,
      text = f <$> o.text,
      hoverName = f <$> o.hoverName,
      hoverData = f <$> o.hoverData,
      customData = f <$> o.customData,
      facetRow = f <$> o.facetRow,
      facetCol = f <$> o.facetCol,
      errorX = f <$> o.errorX,
      errorXMinus = f <$> o.errorXMinus,
      errorY = f <$> o.errorY,
      errorYMinus = f <$> o.errorYMinus,
      errorZ = f <$> o.errorZ,
      errorZMinus = f <$> o.errorZMinus
    }

-- | The options of a chart of kind @c@ over rows of type @a@. Start from
-- 'px' and set options with their labels:
--
-- @
-- scatterOf rows $ px
--   & #x ?~ column "width" width
--   & #y ?~ column "length" length
--   & #color ?~ column "species" species
-- @
newtype Px (c :: Chart) a = Px (Opts (Column a) (TimeColumn a))

type role Px nominal representational

-- | No options set, for any chart.
px :: Px c a
px = Px defaultOpts

-- | An option, by its label, if chart @c@ takes it.
instance
  ( k ~ A_Lens,
    HasOption c name,
    GField name (Opts (Column r) (TimeColumn r)) (Opts (Column r) (TimeColumn r)) u u,
    u ~ v
  ) =>
  LabelOptic name k (Px c r) (Px c r) u v
  where
  labelOptic = check @(OptionCheck' c name) (iso (\(Px o) -> o) Px % gfield @name)

-- | The kinds of chart, one per builder in "Graphics.Plotly.Express".
data Chart
  = ScatterChart
  | LineChart
  | AreaChart
  | BarChart
  | PieChart
  | FunnelChart
  | HistogramChart
  | BoxChart
  | ViolinChart
  | EcdfChart
  | StripChart
  | DensityHeatmapChart
  | DensityContourChart
  | Scatter3dChart
  | ScatterPolarChart
  | ParallelCoordinatesChart
  | SunburstChart
  | TreemapChart
  | TimelineChart
  | ScatterMapChart
  | ChoroplethMapChart
  | ImshowChart
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Chart @c@ takes the option @name@: a type error saying so otherwise.
type HasOption (c :: Chart) (name :: Symbol) = OptionCheck' c name ~ '()

type family OptionCheck' (c :: Chart) (name :: Symbol) :: () where
  OptionCheck' c name =
    If
      (Elem name (ChartOptions c))
      '()
      (TypeError ('Text "plotlyhs: " ':<>: 'Text (ChartFunction c) ':<>: 'Text " has no option #" ':<>: 'Text name))

type family Elem (x :: Symbol) (xs :: [Symbol]) :: Bool where
  Elem _ '[] = 'False
  Elem x (x ': _) = 'True
  Elem x (_ ': xs) = Elem x xs

type family (++) (xs :: [k]) (ys :: [k]) :: [k] where
  '[] ++ ys = ys
  (x ': xs) ++ ys = x ': (xs ++ ys)

-- | The function that draws a kind of chart, for messages.
type family ChartFunction (c :: Chart) :: Symbol where
  ChartFunction 'ScatterChart = "scatterOf"
  ChartFunction 'LineChart = "lineOf"
  ChartFunction 'AreaChart = "areaOf"
  ChartFunction 'BarChart = "barOf"
  ChartFunction 'PieChart = "pieOf"
  ChartFunction 'FunnelChart = "funnelOf"
  ChartFunction 'HistogramChart = "histogramOf"
  ChartFunction 'BoxChart = "boxOf"
  ChartFunction 'ViolinChart = "violinOf"
  ChartFunction 'EcdfChart = "ecdfOf"
  ChartFunction 'StripChart = "stripOf"
  ChartFunction 'DensityHeatmapChart = "densityHeatmapOf"
  ChartFunction 'DensityContourChart = "densityContourOf"
  ChartFunction 'Scatter3dChart = "scatter3dOf"
  ChartFunction 'ScatterPolarChart = "scatterPolarOf"
  ChartFunction 'ParallelCoordinatesChart = "parallelCoordinatesOf"
  ChartFunction 'SunburstChart = "sunburstOf"
  ChartFunction 'TreemapChart = "treemapOf"
  ChartFunction 'TimelineChart = "timelineOf"
  ChartFunction 'ScatterMapChart = "scatterMapOf"
  ChartFunction 'ChoroplethMapChart = "choroplethMapOf"
  ChartFunction 'ImshowChart = "imshow"

-- | Options every chart takes.
type Common = '["labels", "title", "subtitle", "template", "width", "height"]

type Hover = '["hoverName", "hoverData", "customData"]

type Facets = '["facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "categoryOrders"]

type Axes = '["logX", "logY", "rangeX", "rangeY"]

type ErrorsXY = '["errorX", "errorXMinus", "errorY", "errorYMinus"]

type Discrete = '["colorDiscreteSequence", "colorDiscreteMap"]

type Continuous = '["colorContinuousScale", "rangeColor", "colorContinuousMidpoint"]

type Symbols = '["symbol", "symbolSequence", "symbolMap"]

type Dashes = '["lineDash", "lineDashSequence", "lineDashMap"]

type Patterns = '["patternShape", "patternShapeSequence", "patternShapeMap"]

-- | The options chart @c@ takes, as plotly.py's function does.
type family ChartOptions (c :: Chart) :: [Symbol] where
  ChartOptions 'ScatterChart =
    '["x", "y", "color", "size", "text", "orientation", "opacity", "sizeMax", "marginalX", "marginalY", "renderMode"]
      ++ Symbols
      ++ Hover
      ++ Facets
      ++ ErrorsXY
      ++ Discrete
      ++ Continuous
      ++ Axes
      ++ Common
  ChartOptions 'LineChart =
    '["x", "y", "lineGroup", "color", "text", "orientation", "markers", "lineShape", "renderMode"]
      ++ Dashes
      ++ Symbols
      ++ Hover
      ++ Facets
      ++ ErrorsXY
      ++ Discrete
      ++ Axes
      ++ Common
  ChartOptions 'AreaChart =
    '["x", "y", "lineGroup", "color", "text", "orientation", "markers", "lineShape", "groupnorm"]
      ++ Patterns
      ++ Symbols
      ++ Hover
      ++ Facets
      ++ Discrete
      ++ Axes
      ++ Common
  ChartOptions 'BarChart =
    '["x", "y", "color", "text", "base", "opacity", "orientation", "barmode", "textAuto"]
      ++ Patterns
      ++ Hover
      ++ Facets
      ++ ErrorsXY
      ++ Discrete
      ++ Continuous
      ++ Axes
      ++ Common
  ChartOptions 'PieChart =
    '["names", "values", "color", "opacity", "hole"] ++ Hover ++ Facets ++ Discrete ++ Common
  ChartOptions 'FunnelChart =
    '["x", "y", "color", "text", "opacity", "orientation"] ++ Hover ++ Facets ++ Discrete ++ Axes ++ Common
  ChartOptions 'HistogramChart =
    '["x", "y", "color", "marginal", "opacity", "orientation", "barmode", "barnorm", "histnorm", "histfunc", "cumulative", "nbins", "textAuto", "hoverName", "hoverData"]
      ++ Patterns
      ++ Facets
      ++ Discrete
      ++ Axes
      ++ Common
  ChartOptions 'BoxChart =
    '["x", "y", "color", "orientation", "boxmode", "points", "notched"] ++ Hover ++ Facets ++ Discrete ++ Axes ++ Common
  ChartOptions 'ViolinChart =
    '["x", "y", "color", "orientation", "violinmode", "points", "box"] ++ Hover ++ Facets ++ Discrete ++ Axes ++ Common
  ChartOptions 'EcdfChart =
    '["x", "y", "color", "text", "markers", "lines", "marginal", "opacity", "orientation", "ecdfnorm", "ecdfmode", "renderMode", "hoverName", "hoverData"]
      ++ Dashes
      ++ Symbols
      ++ Facets
      ++ Discrete
      ++ Axes
      ++ Common
  ChartOptions 'StripChart =
    '["x", "y", "color", "orientation", "stripmode"] ++ Hover ++ Facets ++ Discrete ++ Axes ++ Common
  ChartOptions 'DensityHeatmapChart =
    '["x", "y", "z", "marginalX", "marginalY", "opacity", "histfunc", "histnorm", "nbinsx", "nbinsy", "textAuto", "hoverName", "hoverData"]
      ++ Facets
      ++ Continuous
      ++ Axes
      ++ Common
  ChartOptions 'DensityContourChart =
    '["x", "y", "z", "color", "marginalX", "marginalY", "histfunc", "histnorm", "nbinsx", "nbinsy", "textAuto", "hoverName", "hoverData"]
      ++ Facets
      ++ Discrete
      ++ Axes
      ++ Common
  ChartOptions 'Scatter3dChart =
    '["x", "y", "z", "color", "size", "text", "errorZ", "errorZMinus", "categoryOrders", "sizeMax", "opacity", "logX", "logY", "logZ", "rangeX", "rangeY", "rangeZ"]
      ++ Symbols
      ++ Hover
      ++ ErrorsXY
      ++ Discrete
      ++ Continuous
      ++ Common
  ChartOptions 'ScatterPolarChart =
    '["r", "theta", "color", "size", "text", "categoryOrders", "opacity", "direction", "startAngle", "sizeMax", "rangeR", "rangeTheta", "logR", "renderMode"]
      ++ Symbols
      ++ Hover
      ++ Discrete
      ++ Continuous
      ++ Common
  ChartOptions 'ParallelCoordinatesChart =
    '["dimensions", "color"] ++ Continuous ++ Common
  ChartOptions 'SunburstChart =
    '["names", "values", "parents", "path", "ids", "color", "branchvalues", "maxdepth"] ++ Hover ++ Discrete ++ Continuous ++ Common
  ChartOptions 'TreemapChart =
    '["names", "values", "parents", "path", "ids", "color", "branchvalues", "maxdepth"] ++ Hover ++ Discrete ++ Continuous ++ Common
  ChartOptions 'TimelineChart =
    '["y", "color", "text", "opacity", "rangeX", "rangeY"]
      ++ Patterns
      ++ Hover
      ++ Facets
      ++ Discrete
      ++ Continuous
      ++ Common
  ChartOptions 'ScatterMapChart =
    '["lat", "lon", "color", "text", "size", "categoryOrders", "opacity", "sizeMax", "zoom", "center", "mapStyle"]
      ++ Hover
      ++ Discrete
      ++ Continuous
      ++ Common
  ChartOptions 'ChoroplethMapChart =
    '["geojson", "featureidkey", "locations", "color", "categoryOrders", "opacity", "zoom", "center", "mapStyle"]
      ++ Hover
      ++ Discrete
      ++ Continuous
      ++ Common
  ChartOptions 'ImshowChart =
    '["x", "y", "textAuto", "origin", "aspect"] ++ Continuous ++ Common

-- | A chart known at compile time.
class KnownChart (c :: Chart) where
  chartVal :: Chart

  -- | The names of the options the chart takes.
  chartOptions :: [Text]

instance (KnownSymbols (ChartOptions c), KnownChartVal c) => KnownChart c where
  chartVal = chartValOf @c
  chartOptions = symbolsVal @(ChartOptions c)

class KnownChartVal (c :: Chart) where
  chartValOf :: Chart

instance KnownChartVal 'ScatterChart where chartValOf = ScatterChart

instance KnownChartVal 'LineChart where chartValOf = LineChart

instance KnownChartVal 'AreaChart where chartValOf = AreaChart

instance KnownChartVal 'BarChart where chartValOf = BarChart

instance KnownChartVal 'PieChart where chartValOf = PieChart

instance KnownChartVal 'FunnelChart where chartValOf = FunnelChart

instance KnownChartVal 'HistogramChart where chartValOf = HistogramChart

instance KnownChartVal 'BoxChart where chartValOf = BoxChart

instance KnownChartVal 'ViolinChart where chartValOf = ViolinChart

instance KnownChartVal 'EcdfChart where chartValOf = EcdfChart

instance KnownChartVal 'StripChart where chartValOf = StripChart

instance KnownChartVal 'DensityHeatmapChart where chartValOf = DensityHeatmapChart

instance KnownChartVal 'DensityContourChart where chartValOf = DensityContourChart

instance KnownChartVal 'Scatter3dChart where chartValOf = Scatter3dChart

instance KnownChartVal 'ScatterPolarChart where chartValOf = ScatterPolarChart

instance KnownChartVal 'ParallelCoordinatesChart where chartValOf = ParallelCoordinatesChart

instance KnownChartVal 'SunburstChart where chartValOf = SunburstChart

instance KnownChartVal 'TreemapChart where chartValOf = TreemapChart

instance KnownChartVal 'TimelineChart where chartValOf = TimelineChart

instance KnownChartVal 'ScatterMapChart where chartValOf = ScatterMapChart

instance KnownChartVal 'ChoroplethMapChart where chartValOf = ChoroplethMapChart

instance KnownChartVal 'ImshowChart where chartValOf = ImshowChart

class KnownSymbols (ss :: [Symbol]) where
  symbolsVal :: [Text]

instance KnownSymbols '[] where
  symbolsVal = []

instance (KnownSymbol s, KnownSymbols ss) => KnownSymbols (s ': ss) where
  symbolsVal = T.pack (symbolVal (Proxy @s)) : symbolsVal @ss
