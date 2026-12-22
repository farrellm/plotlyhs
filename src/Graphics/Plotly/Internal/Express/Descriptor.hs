{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE TypeFamilies #-}

-- | What sets each chart of "Graphics.Plotly.Express" apart from the
-- others.
module Graphics.Plotly.Internal.Express.Descriptor
  ( Descriptor (..),
    SomeDescriptor (..),
    ColorUse (..),
    ColorTarget (..),
    LoneAxis (..),

    -- * Traces
    Drawn (..),
    Placing (..),
    KindFor,
    drawn,
    TraceSpec (..),
    Source (..),

    -- * Axes
    Axes (..),
    GridCells,
  )
where

import Graphics.Plotly.Enums (LayoutBarmode)
import Graphics.Plotly.Grid
import Graphics.Plotly.Internal.Core
import Graphics.Plotly.Internal.Express.Options
import Graphics.Plotly.Internal.Express.State
import Graphics.Plotly.Internal.Express.Trace
import Graphics.Plotly.TraceType (TraceSubplotKind)
import Graphics.Plotly.Types (Dim)

-- | What sets a chart, whose traces are drawn on subplots of kind @k@,
-- apart from the others.
data Descriptor (k :: SubplotKind) = Descriptor
  { -- | The main trace.
    trace :: Drawn k,
    -- | The main trace drawn with WebGL, if it can be.
    webgl :: Maybe (Drawn k),
    -- | Options the chart always has, which are not in its 'ChartOptions'
    -- because its builder sets them.
    builtinOptions :: [Option],
    -- | What to do to the data before drawing it: plotly.py's
    -- @build_dataframe@ and @process_dataframe_*@.
    prepare :: St -> St,
    -- | What to do to each group's rows before drawing them.
    groupData :: St -> [Row] -> [Row],
    colorUse :: ColorUse,
    -- | Which axis, set alone, makes the chart horizontal; 'Nothing' if it
    -- has no orientation.
    horizontalWith :: Maybe LoneAxis,
    -- | How bars at the same place are drawn, if the chart sets it.
    barmode :: St -> Maybe LayoutBarmode,
    -- | The layout's other attributes.
    setLayout :: St -> Layout -> Layout,
    -- | Whether traces are in legend groups, by category.
    legendGroups :: Bool,
    axes :: Axes k
  }

-- | A chart's descriptor, whatever its traces are drawn on.
data SomeDescriptor = forall k. (KnownSubplotKind k) => SomeDescriptor (Descriptor k)

-- | How a chart uses its colour column.
data ColorUse
  = -- | A trace per category.
    ByCategory ColorTarget
  | -- | By a colour scale for a column of numbers, or else a trace per
    -- category, by markers.
    ByKind
  | -- | Always by a colour scale.
    ByScale
  | -- | A colour per sector: by category, or by a colour scale for a column
    -- of numbers if 'True'.
    BySector Bool
  | -- | No colour column: a colour scale of the z values.
    ByZ

-- | Which axis has a column when the other has none.
data LoneAxis = OnlyX | OnlyY
  deriving stock (Eq, Show)

-- * Traces

-- | A type of trace drawn on subplots of kind @k@, with its attributes that
-- don't come from columns.
data Drawn (k :: SubplotKind) = forall t. (ExpressTrace t) => Drawn (Placing t k) (St -> Trace t -> Trace t)

-- | Where a type of trace goes.
data Placing (t :: TraceType) (k :: SubplotKind) where
  InCell :: (KindMatches t k) => Placing t k
  -- | It makes its own subplots.
  OwnSubplots :: Placing t k

-- | The kind of subplot a type of trace is drawn on; for one that makes its
-- own, a rectangle that it ignores.
type KindFor (t :: TraceType) = KindOr (TraceSubplotKind t)

type family KindOr (k :: Maybe SubplotKind) :: SubplotKind where
  KindOr ('Just k) = k
  KindOr 'Nothing = 'SubplotDomain

drawn :: forall t k. (ExpressTrace t, KindMatches t k) => (St -> Trace t -> Trace t) -> Drawn k
drawn = Drawn (InCell @t)

-- | What makes a trace: its type and its attributes that don't come from
-- columns, what it takes its data from, and which marginal plot it is, if
-- one: of the x or the y values.
data TraceSpec (k :: SubplotKind) = forall t. (ExpressTrace t) => TraceSpec
  { placing :: Placing t k,
    style :: Trace t -> Trace t,
    sources :: [Source],
    marginalOf :: Maybe Dim,
    -- | Whether its traces are in legend groups.
    legendGroups :: Bool
  }

-- | What a trace takes data from.
data Source
  = FromColumn Direct
  | FromDimensions
  | FromCustomData
  | FromHoverData
  | -- | A line fitted to the x and y columns.
    FromTrendline
  | -- | A marginal histogram's counts, which only its hover labels show.
    FromCounts
  | -- | The z column as a marginal histogram's weights: its other
    -- coordinate.
    FromWeights Direct
  deriving stock (Eq)

-- * Axes

-- | The cells of a figure's grid of @k@ subplots, by row from the bottom.
type GridCells g k = [[CellIx g k 'False]]

-- | How to set the axes, scenes, polar plots or maps, as plotly.py's
-- @configure_axes@ does.
data Axes (k :: SubplotKind) where
  -- | x and y axes. Such charts can have marginal plots and trendlines.
  Cartesian :: (forall g. St -> Orders -> GridCells g 'SubplotXY -> Figure ('Grid g) -> Figure ('Grid g)) -> Axes 'SubplotXY
  -- | From the number of subplots.
  InLayout :: (St -> Orders -> Int -> Layout -> Layout) -> Axes k
