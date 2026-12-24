{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The options of "Graphics.Plotly.Express", and which charts take
-- which.
module Graphics.Plotly.Internal.Express.Options
  ( -- * Columns
    Column (..),
    ColumnRole (..),
    ColumnKind (..),
    KindOf,
    ColumnValue,
    column,
    columnsOf,
    GColumns,
    discrete,
    numeric,
    temporal,
    wideVariable,
    wideValue,
    TimeColumn (..),
    timeColumn,

    -- * Options
    Px (..),
    px,
    Form (..),
    WideCols (..),
    wideColumns,
    Opts (..),
    defaultOpts,
    mapColumns,
    Marginal (..),
    MarginalKind (..),
    marginalKind,
    RenderMode (..),
    EcdfNorm (..),
    EcdfMode (..),
    TextAuto (..),
    ImageOrigin (..),
    ImageAspect (..),
    ContrastRescaling (..),

    -- * Pixels
    Pixel (..),
    Channel (..),
    ChannelRange (..),
    RGB (..),
    RGBA (..),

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

    -- * Charts
    Chart (..),
    ChartOptions,
    Option,
    option,
    KnownOptions (..),
    Direct (..),
    direct,
    directs,
    ChartFunction,
    HasOption,
    OptionCheck',
  )
where

import Data.Aeson (ToJSON, Value (..), toJSON)
import Data.Int (Int16, Int32, Int64, Int8)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Proxy (Proxy (..))
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, LocalTime, NominalDiffTime, UTCTime, ZonedTime)
import Data.Type.Bool (If)
import Data.Word (Word16, Word32, Word64, Word8)
import GHC.Generics (C1, D1, Generic (..), K1 (..), M1 (..), Meta (..), Rec0, S1, U1, (:*:) (..), (:+:))
import GHC.Records (HasField (..))
import GHC.TypeError (ErrorMessage (..), TypeError)
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import Graphics.Plotly.Enums (Barnorm, Boxmode, Boxpoints, Branchvalues, Direction (..), FillpatternShape, GeoFitbounds, GeoProjectionType, Histfunc, Histnorm, LayoutBarmode (..), Locationmode, Orientation, ScatterLineShape, Scope)
import Graphics.Plotly.Enums qualified as E
import Graphics.Plotly.Grid (check)
import Graphics.Plotly.Types (Color, Template)
import Numeric.Natural (Natural)
import Optics.Core

-- | A column of the data: its name, which titles axes, legends and hover
-- labels, and its value in each row. Columns with the same name are the
-- same column: the first one given is used.
--
-- Its kind comes from the type of its values ('KindOf'): a column of
-- numbers is continuous, and colouring by it uses a colour scale, as
-- plotly.py colours by a numeric column. Dates and times are fitted by
-- their instant in trendlines. Other columns are categories: 'discrete',
-- 'numeric' and 'temporal' set the kind instead. A kind set so on any
-- copy of a column wins over the kind of its type, and the first one set
-- wins over the others.
data Column a = Column
  { name :: Text,
    value :: a -> Value,
    -- | The kind of its values' type.
    typeKind :: ColumnKind,
    -- | The kind set by 'discrete', 'numeric' or 'temporal', if any.
    setKind :: Maybe ColumnKind,
    role :: ColumnRole
  }

-- | What a column's values are, which decides how Express draws them.
data ColumnKind
  = -- | Numbers: continuous colour, and fitted by value in trendlines.
    Numeric
  | -- | Dates and times: categories for colour and orientation, as
    -- plotly.py takes datetime columns, and fitted by their instant in
    -- trendlines.
    Temporal
  | -- | Categories.
    Categorical
  deriving stock (Eq, Show)

-- | The kind of a column of values of type @b@: numbers are 'Numeric',
-- @time@'s 'Day', 'LocalTime', 'UTCTime' and 'ZonedTime' are 'Temporal',
-- @'Maybe' b@ is @b@'s kind, and every other type (a newtype over a
-- number, or 'Value', too) is 'Categorical': mark those 'numeric' or
-- 'temporal'.
type KindOf :: Type -> ColumnKind
type family KindOf b where
  KindOf Double = 'Numeric
  KindOf Float = 'Numeric
  KindOf Int = 'Numeric
  KindOf Int8 = 'Numeric
  KindOf Int16 = 'Numeric
  KindOf Int32 = 'Numeric
  KindOf Int64 = 'Numeric
  KindOf Integer = 'Numeric
  KindOf Word = 'Numeric
  KindOf Word8 = 'Numeric
  KindOf Word16 = 'Numeric
  KindOf Word32 = 'Numeric
  KindOf Word64 = 'Numeric
  KindOf Natural = 'Numeric
  KindOf Scientific = 'Numeric
  KindOf Day = 'Temporal
  KindOf LocalTime = 'Temporal
  KindOf UTCTime = 'Temporal
  KindOf ZonedTime = 'Temporal
  KindOf (Maybe b) = KindOf b
  KindOf b = 'Categorical

-- | The value of a type-level 'ColumnKind'.
class KnownColumnKind (k :: ColumnKind) where
  kindVal :: ColumnKind

instance KnownColumnKind 'Numeric where kindVal = Numeric

instance KnownColumnKind 'Temporal where kindVal = Temporal

instance KnownColumnKind 'Categorical where kindVal = Categorical

-- | A type of a column's values: written as JSON, of the kind 'KindOf'
-- gives. A function polymorphic in the type of a column's values needs
-- this constraint to call 'column'.
type ColumnValue b = (ToJSON b, KnownColumnKind (KindOf b))

kindOf :: forall b. (KnownColumnKind (KindOf b)) => ColumnKind
kindOf = kindVal @(KindOf b)

-- | Where a column's values come from.
data ColumnRole
  = -- | The rows.
    RowData
  | -- | The names of wide-form columns.
    WideVariable
  | -- | The values of wide-form columns.
    WideValue
  deriving stock (Eq, Show)

-- | A column named @n@ with the values of a function of each row.
column :: forall b a. (ColumnValue b) => Text -> (a -> b) -> Column a
column n f = Column n (toJSON . f) (kindOf @b) Nothing RowData

-- | A column per field of a record type, named by the field, in order: as
-- plotly.py takes a whole data frame. For wide-form data,
-- @#y .~ columnsOf \@Price@, or for more hover data, its
-- 'Data.List.NonEmpty.toList'.
--
-- @
-- data Price = Price {aapl :: Double, goog :: Double}
--   deriving stock (Generic)
--
-- lineOf prices (px & #y .~ columnsOf \@Price)
-- @
columnsOf :: forall a. (Generic a, ColumnsCheck (Rep a), GColumns (Rep a)) => NonEmpty (Column a)
columnsOf = check @(ColumnsCheck' (Rep a)) $ (\(n, k, f) -> Column n (f . from) k Nothing RowData) <$> gcolumns @(Rep a)

-- | The named fields of a record's generic representation, with their
-- kinds: at least one.
class GColumns (f :: Type -> Type) where
  gcolumns :: NonEmpty (Text, ColumnKind, f p -> Value)

instance (GColumns f) => GColumns (D1 m f) where
  gcolumns = fmap (. unM1) <$> gcolumns @f

instance (GColumns f) => GColumns (C1 m f) where
  gcolumns = fmap (. unM1) <$> gcolumns @f

instance (GColumns f, GColumns g) => GColumns (f :*: g) where
  gcolumns =
    (fmap (. (\(a :*: _) -> a)) <$> gcolumns @f)
      <> (fmap (. (\(_ :*: b) -> b)) <$> gcolumns @g)

instance (KnownSymbol name, ColumnValue t) => GColumns (S1 ('MetaSel ('Just name) su ss ds) (Rec0 t)) where
  gcolumns = (T.pack (symbolVal (Proxy @name)), kindOf @t, toJSON . unK1 . unM1) :| []

-- 'ColumnsCheck' refuses these before their columns are used.

instance GColumns (S1 ('MetaSel 'Nothing su ss ds) f) where
  gcolumns = noColumns

instance GColumns (f :+: g) where
  gcolumns = noColumns

instance GColumns U1 where
  gcolumns = noColumns

noColumns :: a
noColumns = error "plotlyhs: columnsOf needs a record type"

-- | The type with generic representation @f@ is a record with fields.
type ColumnsCheck (f :: Type -> Type) = ColumnsCheck' f ~ '()

-- | Looks no further than the first field: a constructor's fields all have
-- names, or none do.
type family ColumnsCheck' (f :: Type -> Type) :: () where
  ColumnsCheck' (D1 _ f) = ColumnsCheck' f
  ColumnsCheck' (C1 _ f) = ColumnsCheck' f
  ColumnsCheck' (f :*: _) = ColumnsCheck' f
  ColumnsCheck' (S1 ('MetaSel ('Just _) _ _ _) _) = '()
  ColumnsCheck' (S1 ('MetaSel 'Nothing _ _ _) _) = TypeError ('Text "plotlyhs: columnsOf needs a record type, with named fields")
  ColumnsCheck' (_ :+: _) = TypeError ('Text "plotlyhs: columnsOf needs a type with one constructor")
  ColumnsCheck' U1 = TypeError ('Text "plotlyhs: columnsOf needs a record with at least one field")

-- | With wide-form data (a list of columns for @#x@ or @#y@), the column
-- of the names of those columns, named @variable@. The data is drawn a
-- row per row and column, and by default coloured by this column; give it
-- to @#facetCol@ (say) to split the columns into subplots instead.
-- Without wide-form data it has no values: colouring or splitting by it
-- draws everything as one group, named @None@.
wideVariable :: Column a
wideVariable = Column (T.pack "variable") (const Null) Categorical Nothing WideVariable

-- | With wide-form data, the column of the values of the wide-form
-- columns, named @value@. Without wide-form data it has no values: its
-- hover labels, say, are all null.
wideValue :: Column a
wideValue = Column (T.pack "value") (const Null) Categorical Nothing WideValue

-- | The same column, as categories even if its values are numbers.
discrete :: Column a -> Column a
discrete c = c {setKind = Just Categorical}

-- | The same column, as numbers: for a type 'KindOf' doesn't know, such
-- as a newtype over a number.
numeric :: Column a -> Column a
numeric c = c {setKind = Just Numeric}

-- | The same column, as dates or times: for a type 'KindOf' doesn't know,
-- such as ISO 8601 text. Values that aren't dates or times give no
-- trendline.
temporal :: Column a -> Column a
temporal c = c {setKind = Just Temporal}

-- | A column of times, for 'Graphics.Plotly.Express.timelineOf'.
data TimeColumn a = TimeColumn
  { name :: Text,
    time :: a -> LocalTime
  }

-- | A column of times named @n@.
timeColumn :: Text -> (a -> LocalTime) -> TimeColumn a
timeColumn = TimeColumn

-- | What a marginal plot of chart @c@ draws, beside the main plot: one
-- trace per group, or for 'MarginalHeatmap' one in all.
type Marginal :: Chart -> Type
data Marginal c where
  -- | A box plot of the points, drawn as ticks.
  MarginalRug :: Marginal c
  MarginalBox :: Marginal c
  MarginalViolin :: Marginal c
  MarginalHistogram :: Marginal c
  -- | A heatmap one bin across, coloured as the main one: only for
  -- 'Graphics.Plotly.Express.densityHeatmapOf'.
  MarginalHeatmap :: (HeatmapCheck c) => Marginal c

deriving stock instance Eq (Marginal c)

deriving stock instance Show (Marginal c)

-- | Chart @c@ takes 'MarginalHeatmap'.
type HeatmapCheck (c :: Chart) = HeatmapCheck' c ~ '()

type family HeatmapCheck' (c :: Chart) :: () where
  HeatmapCheck' 'DensityHeatmapChart = '()
  HeatmapCheck' c = TypeError ('Text "plotlyhs: MarginalHeatmap is only for densityHeatmapOf, not " ':<>: 'Text (ChartFunction c))

-- | What a marginal plot draws, whatever the chart.
data MarginalKind = RugKind | BoxKind | ViolinKind | HistogramKind | HeatmapKind
  deriving stock (Eq, Ord, Show, Enum, Bounded)

marginalKind :: Marginal c -> MarginalKind
marginalKind = \case
  MarginalRug -> RugKind
  MarginalBox -> BoxKind
  MarginalViolin -> ViolinKind
  MarginalHistogram -> HistogramKind
  MarginalHeatmap -> HeatmapKind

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

-- | Which values the ends of an image's colour range are, unless given by
-- @#zmin@ and @#zmax@.
data ContrastRescaling
  = -- | The image's least and greatest values. The default for an image
    -- of numbers.
    RescaleMinmax
  | -- | From the pixels' type: 0 and 255 for 'Data.Word.Word8' (and no
    -- rescaling), the type's range for other integers, and for 'Double'
    -- 0 and the first of 1, 255, 65535 and 2³² not much below the greatest
    -- value. The default for colour images.
    RescaleInfer
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The type of an image's pixels: a number, for an image coloured by a
-- colour scale, or t'RGB' or t'RGBA' of numbers.
class Pixel p where
  -- | How many channels a pixel has: 1, 3 or 4.
  channelCount :: Int
  channelCount = 1

  -- | A pixel's channels.
  channelValues :: p -> [Double]
  default channelValues :: (Channel p) => p -> [Double]
  channelValues c = [realToFrac c]

  -- | A pixel as plotly.js takes it.
  pixelJson :: p -> Value
  default pixelJson :: (Channel p) => p -> Value
  pixelJson = toJSON

  -- | The range of its channels' type.
  pixelRange :: ChannelRange
  default pixelRange :: (Channel p) => ChannelRange
  pixelRange = channelRange @p

-- | The type of a pixel's channels: a number type.
class (Real c, ToJSON c) => Channel c where
  -- | The range of the type, as numpy's dtype gives it: by default an
  -- integer type's, up to its 'maxBound'.
  channelRange :: ChannelRange
  default channelRange :: (Bounded c, Integral c) => ChannelRange
  channelRange = IntegerRange (fromIntegral (maxBound @c))

-- | The range of a type of channel.
data ChannelRange
  = -- | Bytes, 0 to 255, which images need no rescaling for.
    ByteRange
  | -- | Integers up to this.
    IntegerRange Double
  | -- | Floating point.
    FloatRange
  deriving stock (Eq, Show)

-- | A colour: red, green and blue.
data RGB c = RGB c c c
  deriving stock (Eq, Show)

-- | A colour with an opacity.
data RGBA c = RGBA c c c c
  deriving stock (Eq, Show)

instance Channel Word8 where channelRange = ByteRange

instance Channel Word16

instance Channel Word32

instance Channel Word64

instance Channel Word

instance Channel Int8

instance Channel Int16

instance Channel Int32

instance Channel Int64

instance Channel Int

instance Channel Double where channelRange = FloatRange

instance Channel Float where channelRange = FloatRange

instance Pixel Word8

instance Pixel Word16

instance Pixel Word32

instance Pixel Word64

instance Pixel Word

instance Pixel Int8

instance Pixel Int16

instance Pixel Int32

instance Pixel Int64

instance Pixel Int

instance Pixel Double

instance Pixel Float

instance (Channel c) => Pixel (RGB c) where
  channelCount = 3
  channelValues (RGB r g b) = map realToFrac [r, g, b]
  pixelJson (RGB r g b) = toJSON [r, g, b]
  pixelRange = channelRange @c

instance (Channel c) => Pixel (RGBA c) where
  channelCount = 4
  channelValues (RGBA r g b a) = map realToFrac [r, g, b, a]
  pixelJson (RGBA r g b a) = toJSON [r, g, b, a]
  pixelRange = channelRange @c

-- | A line through each trace's points, fitted to them, as plotly.py's
-- @trendline@ and @trendline_options@. Points without both an x and a y
-- are left out, and dates on the x axis are fitted as seconds since 1970.
-- The x values must all be numbers or all dates and times; text is a
-- category, even text that reads as a number. A trendline that cannot be
-- fitted (text x, fewer than two points, or options the points do not
-- allow) leaves no trace, where plotly.py raises an error.
data Trendline
  = -- | Ordinary least squares, as statsmodels' @OLS@.
    Ols OlsOptions
  | -- | Locally weighted smoothing, as statsmodels' @lowess@, each point
    -- from this fraction of the points (plotly.py's default is
    -- 0.6666666).
    Lowess Double
  | -- | An aggregate of a moving window of points, as pandas' @rolling@.
    Rolling RollingOptions Aggregate
  | -- | An aggregate of every point so far, as pandas' @expanding@, once
    -- there are at least this many (plotly.py's default is 1).
    Expanding Int Aggregate
  | -- | An exponentially weighted aggregate, as pandas' @ewm@.
    Ewm EwmOptions EwmAggregate
  deriving stock (Eq, Show)

-- | Whether each trace has a trendline, or one is fitted to all the
-- points.
data TrendlineScope
  = TrendlinePerTrace
  | -- | One trendline, in every subplot with points but the marginal
    -- plots, named @Overall Trendline@.
    TrendlineOverall
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Options of an 'Ols' fit.
data OlsOptions = OlsOptions
  { -- | Fit an intercept. Without one the line passes through the origin.
    addConstant :: Bool,
    -- | Fit the base 10 logarithm of x. Points with x at or below 0 leave
    -- the trace without a trendline.
    logX :: Bool,
    -- | Fit the base 10 logarithm of y, and draw 10 to the power of the
    -- fit.
    logY :: Bool
  }
  deriving stock (Eq, Show, Generic)

-- | An intercept, no logarithms.
olsOptions :: OlsOptions
olsOptions = OlsOptions {addConstant = True, logX = False, logY = False}

-- | Options of a 'Rolling' window.
data RollingOptions = RollingOptions
  { window :: Window,
    -- | The fewest points with a y value a window needs for a value: by
    -- default all of a 'Rows' window, and 1 for 'Within'.
    minPeriods :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)

-- | A window, with the default @minPeriods@.
rolling :: Window -> RollingOptions
rolling w = RollingOptions {window = w, minPeriods = Nothing}

-- | The points in a window, which are in order of x.
data Window
  = -- | This many, ending at each point.
    Rows Int
  | -- | This many, around each point (one more before it than after for
    -- an even number).
    CenteredRows Int
  | -- | Those within this time up to each point: for dates on the x axis.
    -- With other x values the trace has no trendline.
    Within NominalDiffTime
  deriving stock (Eq, Show)

-- | What a window's values are reduced to.
data Aggregate
  = Mean
  | Sum
  | Median
  | Minimum
  | Maximum
  | -- | The standard deviation, dividing by the count less this many.
    Std Int
  | -- | The variance, dividing by the count less this many.
    Var Int
  | -- | A quantile from 0 to 1, interpolating linearly.
    Quantile Double
  deriving stock (Eq, Show)

-- | Options of an 'Ewm' trendline.
data EwmOptions = EwmOptions
  { decay :: Decay,
    -- | Divide by the sum of the weights so far (pandas' default), rather
    -- than taking each value's weight as if there were infinitely many.
    adjust :: Bool,
    -- | Weigh by position among the values, not among all points.
    ignoreNa :: Bool,
    -- | The fewest values for a value.
    minPeriods :: Int
  }
  deriving stock (Eq, Show, Generic)

-- | A decay with pandas' other defaults.
ewm :: Decay -> EwmOptions
ewm d = EwmOptions {decay = d, adjust = True, ignoreNa = False, minPeriods = 0}

-- | How fast weights decay, by one of pandas' four measures.
data Decay
  = -- | @com@: the smoothing factor is 1 / (1 + com).
    CenterOfMass Double
  | -- | @span@: the smoothing factor is 2 / (span + 1).
    DecaySpan Double
  | -- | @halflife@: weights halve over this many points.
    HalfLife Double
  | -- | @alpha@: the smoothing factor.
    Alpha Double
  deriving stock (Eq, Show)

-- | What an 'Ewm' trendline computes.
data EwmAggregate = EwmMean | EwmStd | EwmVar
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The options of an Express chart, named as plotly.py's are, in camel
-- case. Set them on a t'Px' with their labels (@#color@, @#facetCol@, …);
-- each chart takes only some of them (see each chart's documentation),
-- and setting another is a type error.
--
-- @col@ is the type of a column, a t'Column' of the row type; @time@ of a
-- column of times, a t'TimeColumn'; and @marginal@ of a marginal plot, a
-- 'Marginal' of the chart.
data Opts col time marginal = Opts
  { -- | The x coordinates. @#x@ also takes a list of columns, for
    -- wide-form data, which t'Px' keeps apart (see 'WideCols').
    x :: Maybe col,
    -- | The y coordinates, or with @#y@, a list of columns.
    y :: Maybe col,
    -- | The z coordinates, or the values a density chart aggregates.
    z :: Maybe col,
    -- | The first coordinates of a ternary plot.
    a :: Maybe col,
    -- | The second coordinates of a ternary plot.
    b :: Maybe col,
    -- | The third coordinates of a ternary plot.
    c :: Maybe col,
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
    -- | The columns of a scatter matrix or a parallel coordinates or
    -- categories plot: set by 'Graphics.Plotly.Express.scatterMatrixOf'
    -- and the like, not an option.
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
    -- | An animation frame per category, with a play button and a slider.
    animationFrame :: Maybe col,
    -- | Which marks are the same from frame to frame, for smooth
    -- transitions: the traces' @ids@.
    animationGroup :: Maybe col,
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
    marginalX :: Maybe marginal,
    -- | A plot of the y values to the right of the main one.
    marginalY :: Maybe marginal,
    -- | A plot of the distribution beside the main one, along its axis.
    marginal :: Maybe marginal,
    -- | A line fitted to each trace's points.
    trendline :: Maybe Trendline,
    -- | The colour of trendlines. By default each trace's.
    trendlineColorOverride :: Maybe Color,
    -- | A trendline per trace, or one for all.
    trendlineScope :: TrendlineScope,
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
    -- | Join each line's last point to its first.
    lineClose :: Bool,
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
    -- | Whether a sector's value includes its children's ('Graphics.Plotly.Enums.BranchvaluesTotal')
    -- or adds to them. By default total with a 'path'.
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
    -- | How 'locations' name places on a geographic map: by default
    -- ISO-3 country codes.
    locationmode :: Maybe Locationmode,
    -- | A geographic map's projection.
    projection :: Maybe GeoProjectionType,
    -- | The part of the world a geographic map shows.
    scope :: Maybe Scope,
    -- | Fit a geographic map to its data.
    fitbounds :: Maybe GeoFitbounds,
    -- | Whether a geographic map's base map is drawn.
    basemapVisible :: Maybe Bool,
    -- | The radius of each point's influence on a density map, in pixels.
    radius :: Maybe Double,
    -- | Where an image's first row goes.
    origin :: ImageOrigin,
    -- | The shape of an image's pixels.
    aspect :: ImageAspect,
    -- | The value at the bottom of an image's colour range, for every
    -- channel.
    zmin :: Maybe Double,
    -- | The value at the top of an image's colour range, for every
    -- channel but opacity, whose top is 255.
    zmax :: Maybe Double,
    -- | Where an image's colour range ends, unless given.
    contrastRescaling :: Maybe ContrastRescaling,
    -- | Draw an image as a PNG, rescaled to bytes, rather than with its
    -- values: by default for colour images. Faster for big images, but
    -- the hover labels show no values once rescaled.
    binaryString :: Maybe Bool,
    -- | The zlib compression level of such a PNG, from 0 to 9.
    binaryCompressionLevel :: Int
  }
  deriving stock (Generic)

-- | Nothing set, with plotly.py's defaults.
defaultOpts :: Opts col time marginal
defaultOpts =
  Opts
    { x = Nothing,
      y = Nothing,
      z = Nothing,
      a = Nothing,
      b = Nothing,
      c = Nothing,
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
      animationFrame = Nothing,
      animationGroup = Nothing,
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
      trendline = Nothing,
      trendlineColorOverride = Nothing,
      trendlineScope = TrendlinePerTrace,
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
      lineClose = False,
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
      locationmode = Nothing,
      projection = Nothing,
      scope = Nothing,
      fitbounds = Nothing,
      basemapVisible = Nothing,
      radius = Nothing,
      origin = OriginUpper,
      aspect = AspectEqual,
      zmin = Nothing,
      zmax = Nothing,
      contrastRescaling = Nothing,
      binaryString = Nothing,
      binaryCompressionLevel = 4
    }

-- | Change the columns and marginal plots.
mapColumns :: (col -> col') -> (time -> time') -> (marginal -> marginal') -> Opts col time marginal -> Opts col' time' marginal'
mapColumns f g h o =
  o
    { x = f <$> o.x,
      y = f <$> o.y,
      z = f <$> o.z,
      a = f <$> o.a,
      b = f <$> o.b,
      c = f <$> o.c,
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
      animationFrame = f <$> o.animationFrame,
      animationGroup = f <$> o.animationGroup,
      facetRow = f <$> o.facetRow,
      facetCol = f <$> o.facetCol,
      errorX = f <$> o.errorX,
      errorXMinus = f <$> o.errorXMinus,
      errorY = f <$> o.errorY,
      errorYMinus = f <$> o.errorYMinus,
      errorZ = f <$> o.errorZ,
      errorZMinus = f <$> o.errorZMinus,
      marginalX = h <$> o.marginalX,
      marginalY = h <$> o.marginalY,
      marginal = h <$> o.marginal
    }

-- | The options of a chart of kind @c@ over rows of type @a@, with data
-- of shape @w@. Start from 'px' and set options with their labels:
--
-- @
-- scatterOf rows $ px
--   & #x ?~ column "width" width
--   & #y ?~ column "length" length
--   & #color ?~ column "species" species
-- @
--
-- Setting @#x@ or @#y@ to a list of columns changes the form (see
-- 'Form').
data Px (c :: Chart) a (w :: Form) = Px (Opts (Column a) (TimeColumn a) (Marginal c)) (WideCols w (Column a))

-- | No options set, for any chart.
px :: Px c a 'Long
px = Px defaultOpts NoWide

-- | The wide-form columns of options of form @w@, set by @#x@ or @#y@
-- with a list.
data WideCols (w :: Form) col where
  NoWide :: WideCols 'Long col
  WideXs :: NonEmpty col -> WideCols 'WideX col
  WideYs :: NonEmpty col -> WideCols 'WideY col
  -- | Lists for both, which setting is a type error.
  WideBoths :: NonEmpty col -> NonEmpty col -> WideCols 'WideBoth col

-- | The form of wide-form columns and the columns.
wideColumns :: WideCols w col -> (Form, [col])
wideColumns = \case
  NoWide -> (Long, [])
  WideXs cs -> (WideX, NE.toList cs)
  WideYs cs -> (WideY, NE.toList cs)
  WideBoths xs ys -> (WideBoth, NE.toList xs <> NE.toList ys)

-- | The shape of a chart's data, as plotly.py's long and wide forms.
data Form
  = -- | A column per option.
    Long
  | -- | Wide-form: a list of columns for @#x@, drawn as a row per row and
    -- column (see 'wideVariable' and 'wideValue').
    WideX
  | -- | Wide-form: a list of columns for @#y@.
    WideY
  | -- | Lists for both, which no chart takes.
    WideBoth

deriving stock instance Eq Form

deriving stock instance Show Form

-- | An option, by its label, if chart @c@ takes it.
instance (LabelPx (AxisOf name) name k (Px c r w) (Px c' r' w') u v) => LabelOptic name k (Px c r w) (Px c' r' w') u v where
  labelOptic = labelPx @(AxisOf name) @name

-- | @#x@ and @#y@ are set to a column or a list of columns.
data AxisName = NotAxis | AxisX | AxisY

type family AxisOf (name :: Symbol) :: AxisName where
  AxisOf "x" = 'AxisX
  AxisOf "y" = 'AxisY
  AxisOf _ = 'NotAxis

-- | The options of t'Px', by whether they are @#x@ or @#y@.
class LabelPx (ax :: AxisName) (name :: Symbol) k s t a b | ax name s -> k a, ax name t -> k b, ax name s b -> t, ax name t a -> s where
  labelPx :: Optic k NoIx s t a b

instance
  ( k ~ A_Lens,
    t ~ Px c r w,
    HasOption c name,
    GField name (Opts (Column r) (TimeColumn r) (Marginal c)) (Opts (Column r) (TimeColumn r) (Marginal c)) u u,
    u ~ v
  ) =>
  LabelPx 'NotAxis name k (Px c r w) t u v
  where
  labelPx = check @(OptionCheck' c name) (lens (\(Px o _) -> o) (\(Px _ w) o -> Px o w) % gfield @name)

-- A single column is set as @Maybe x@, with @x ~ Column r'@ in the context,
-- so a bare 'Nothing' picks these instances: a list is set as a
-- 'NonEmpty', never a 'Maybe'.

-- x: a column, staying long or wide in y.
instance (k ~ A_Lens, HasOption c "x", x ~ Column r) => LabelPx 'AxisX "x" k (Px c r 'Long) (Px c r 'Long) (Maybe (Column r)) (Maybe x) where
  labelPx = check @(OptionCheck' c "x") (lens (\(Px o _) -> o.x) (\(Px o w) v -> Px o {x = v} w))

instance (k ~ A_Lens, HasOption c "x", x ~ Column r) => LabelPx 'AxisX "x" k (Px c r 'WideY) (Px c r 'WideY) (Maybe (Column r)) (Maybe x) where
  labelPx = check @(OptionCheck' c "x") (lens (\(Px o _) -> o.x) (\(Px o w) v -> Px o {x = v} w))

instance (k ~ A_Lens, HasOption c "x", x ~ Column r) => LabelPx 'AxisX "x" k (Px c r 'WideX) (Px c r 'Long) (NonEmpty (Column r)) (Maybe x) where
  labelPx = check @(OptionCheck' c "x") (lens (\(Px _ (WideXs cs)) -> cs) (\(Px o _) v -> Px o {x = v} NoWide))

-- x: a list of columns.
instance (k ~ A_Lens, HasOption c "x", WideCheck c "x", r ~ r') => LabelPx 'AxisX "x" k (Px c r 'Long) (Px c r 'WideX) (Maybe (Column r)) (NonEmpty (Column r')) where
  labelPx = check @(WideCheck' c "x") (lens (\(Px o _) -> o.x) (\(Px o _) v -> Px o {x = Nothing} (WideXs v)))

instance (k ~ A_Lens, r ~ r') => LabelPx 'AxisX "x" k (Px c r 'WideX) (Px c r 'WideX) (NonEmpty (Column r)) (NonEmpty (Column r')) where
  labelPx = lens (\(Px _ (WideXs cs)) -> cs) (\(Px o _) v -> Px o (WideXs v))

instance (k ~ A_Lens, BothWide, r ~ r') => LabelPx 'AxisX "x" k (Px c r 'WideY) (Px c r 'WideBoth) (Maybe (Column r)) (NonEmpty (Column r')) where
  labelPx = check @BothWide' (lens (\(Px o _) -> o.x) (\(Px o (WideYs ys)) xs -> Px o (WideBoths xs ys)))

-- y, the same.
instance (k ~ A_Lens, HasOption c "y", y ~ Column r) => LabelPx 'AxisY "y" k (Px c r 'Long) (Px c r 'Long) (Maybe (Column r)) (Maybe y) where
  labelPx = check @(OptionCheck' c "y") (lens (\(Px o _) -> o.y) (\(Px o w) v -> Px o {y = v} w))

instance (k ~ A_Lens, HasOption c "y", y ~ Column r) => LabelPx 'AxisY "y" k (Px c r 'WideX) (Px c r 'WideX) (Maybe (Column r)) (Maybe y) where
  labelPx = check @(OptionCheck' c "y") (lens (\(Px o _) -> o.y) (\(Px o w) v -> Px o {y = v} w))

instance (k ~ A_Lens, HasOption c "y", y ~ Column r) => LabelPx 'AxisY "y" k (Px c r 'WideY) (Px c r 'Long) (NonEmpty (Column r)) (Maybe y) where
  labelPx = check @(OptionCheck' c "y") (lens (\(Px _ (WideYs cs)) -> cs) (\(Px o _) v -> Px o {y = v} NoWide))

instance (k ~ A_Lens, HasOption c "y", WideCheck c "y", r ~ r') => LabelPx 'AxisY "y" k (Px c r 'Long) (Px c r 'WideY) (Maybe (Column r)) (NonEmpty (Column r')) where
  labelPx = check @(WideCheck' c "y") (lens (\(Px o _) -> o.y) (\(Px o _) v -> Px o {y = Nothing} (WideYs v)))

instance (k ~ A_Lens, r ~ r') => LabelPx 'AxisY "y" k (Px c r 'WideY) (Px c r 'WideY) (NonEmpty (Column r)) (NonEmpty (Column r')) where
  labelPx = lens (\(Px _ (WideYs cs)) -> cs) (\(Px o _) v -> Px o (WideYs v))

instance (k ~ A_Lens, BothWide, r ~ r') => LabelPx 'AxisY "y" k (Px c r 'WideX) (Px c r 'WideBoth) (Maybe (Column r)) (NonEmpty (Column r')) where
  labelPx = check @BothWide' (lens (\(Px o _) -> o.y) (\(Px o (WideXs xs)) ys -> Px o (WideBoths xs ys)))

-- | Chart @c@ takes wide-form data for the option @name@.
type WideCheck (c :: Chart) (name :: Symbol) = WideCheck' c name ~ '()

type family WideCheck' (c :: Chart) (name :: Symbol) :: () where
  WideCheck' c name =
    If
      (Elem c WideCharts)
      '()
      (TypeError ('Text "plotlyhs: " ':<>: 'Text (ChartFunction c) ':<>: 'Text " takes one column for #" ':<>: 'Text name ':<>: 'Text ", not a list"))

type BothWide = BothWide' ~ '()

type family BothWide' :: () where
  BothWide' = TypeError ('Text "plotlyhs: #x and #y cannot both be lists of columns")

-- | The charts that take wide-form data, as plotly.py's cartesian charts.
type WideCharts =
  '[ 'ScatterChart,
     'LineChart,
     'AreaChart,
     'BarChart,
     'FunnelChart,
     'HistogramChart,
     'BoxChart,
     'ViolinChart,
     'StripChart,
     'EcdfChart,
     'DensityHeatmapChart,
     'DensityContourChart
   ]

-- | The kinds of chart, one per builder in "Graphics.Plotly.Express".
data Chart
  = ScatterChart
  | LineChart
  | AreaChart
  | BarChart
  | PieChart
  | FunnelChart
  | FunnelAreaChart
  | TimelineChart
  | HistogramChart
  | BoxChart
  | ViolinChart
  | StripChart
  | EcdfChart
  | DensityHeatmapChart
  | DensityContourChart
  | Scatter3dChart
  | Line3dChart
  | ScatterPolarChart
  | LinePolarChart
  | BarPolarChart
  | ScatterTernaryChart
  | LineTernaryChart
  | ScatterMatrixChart
  | ParallelCoordinatesChart
  | ParallelCategoriesChart
  | SunburstChart
  | TreemapChart
  | IcicleChart
  | ScatterGeoChart
  | LineGeoChart
  | ChoroplethChart
  | ScatterMapChart
  | LineMapChart
  | ChoroplethMapChart
  | DensityMapChart
  | ImshowChart
  | ImshowStackChart
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Chart @c@ takes the option @name@: a type error saying so otherwise.
type HasOption (c :: Chart) (name :: Symbol) = OptionCheck' c name ~ '()

type family OptionCheck' (c :: Chart) (name :: Symbol) :: () where
  OptionCheck' c name =
    If
      (Elem name (ChartOptions c))
      '()
      (TypeError ('Text "plotlyhs: " ':<>: 'Text (ChartFunction c) ':<>: 'Text " has no option #" ':<>: 'Text name))

type family Elem (x :: k) (xs :: [k]) :: Bool where
  Elem _ '[] = 'False
  Elem x (x ': _) = 'True
  Elem x (_ ': xs) = Elem x xs

-- | The function that draws a kind of chart, for messages.
type family ChartFunction (c :: Chart) :: Symbol where
  ChartFunction 'ScatterChart = "scatterOf"
  ChartFunction 'LineChart = "lineOf"
  ChartFunction 'AreaChart = "areaOf"
  ChartFunction 'BarChart = "barOf"
  ChartFunction 'PieChart = "pieOf"
  ChartFunction 'FunnelChart = "funnelOf"
  ChartFunction 'FunnelAreaChart = "funnelAreaOf"
  ChartFunction 'TimelineChart = "timelineOf"
  ChartFunction 'HistogramChart = "histogramOf"
  ChartFunction 'BoxChart = "boxOf"
  ChartFunction 'ViolinChart = "violinOf"
  ChartFunction 'StripChart = "stripOf"
  ChartFunction 'EcdfChart = "ecdfOf"
  ChartFunction 'DensityHeatmapChart = "densityHeatmapOf"
  ChartFunction 'DensityContourChart = "densityContourOf"
  ChartFunction 'Scatter3dChart = "scatter3dOf"
  ChartFunction 'Line3dChart = "line3dOf"
  ChartFunction 'ScatterPolarChart = "scatterPolarOf"
  ChartFunction 'LinePolarChart = "linePolarOf"
  ChartFunction 'BarPolarChart = "barPolarOf"
  ChartFunction 'ScatterTernaryChart = "scatterTernaryOf"
  ChartFunction 'LineTernaryChart = "lineTernaryOf"
  ChartFunction 'ScatterMatrixChart = "scatterMatrixOf"
  ChartFunction 'ParallelCoordinatesChart = "parallelCoordinatesOf"
  ChartFunction 'ParallelCategoriesChart = "parallelCategoriesOf"
  ChartFunction 'SunburstChart = "sunburstOf"
  ChartFunction 'TreemapChart = "treemapOf"
  ChartFunction 'IcicleChart = "icicleOf"
  ChartFunction 'ScatterGeoChart = "scatterGeoOf"
  ChartFunction 'LineGeoChart = "lineGeoOf"
  ChartFunction 'ChoroplethChart = "choroplethOf"
  ChartFunction 'ScatterMapChart = "scatterMapOf"
  ChartFunction 'LineMapChart = "lineMapOf"
  ChartFunction 'ChoroplethMapChart = "choroplethMapOf"
  ChartFunction 'DensityMapChart = "densityMapOf"
  ChartFunction 'ImshowChart = "imshow"
  ChartFunction 'ImshowStackChart = "imshowStack"

-- | The options chart @c@ takes: plotly.py's function's arguments, but
-- @trendline_options@ (part of 'Trendline' here), and imshow's
-- @binary_backend@ and @binary_format@ (always PNG).
type family ChartOptions (c :: Chart) :: [Symbol] where
  ChartOptions 'ScatterChart =
    '["x", "y", "color", "symbol", "size", "hoverName", "hoverData", "customData", "text", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "errorX", "errorXMinus", "errorY", "errorYMinus", "animationFrame", "animationGroup", "categoryOrders", "labels", "orientation", "colorDiscreteSequence", "colorDiscreteMap", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "symbolSequence", "symbolMap", "opacity", "sizeMax", "marginalX", "marginalY", "trendline", "trendlineColorOverride", "trendlineScope", "logX", "logY", "rangeX", "rangeY", "renderMode", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'LineChart =
    '["x", "y", "lineGroup", "color", "lineDash", "symbol", "hoverName", "hoverData", "customData", "text", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "errorX", "errorXMinus", "errorY", "errorYMinus", "animationFrame", "animationGroup", "categoryOrders", "labels", "orientation", "colorDiscreteSequence", "colorDiscreteMap", "lineDashSequence", "lineDashMap", "symbolSequence", "symbolMap", "markers", "logX", "logY", "rangeX", "rangeY", "lineShape", "renderMode", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'AreaChart =
    '["x", "y", "lineGroup", "color", "patternShape", "symbol", "hoverName", "hoverData", "customData", "text", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "patternShapeSequence", "patternShapeMap", "symbolSequence", "symbolMap", "markers", "orientation", "groupnorm", "logX", "logY", "rangeX", "rangeY", "lineShape", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'BarChart =
    '["x", "y", "color", "patternShape", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "hoverName", "hoverData", "customData", "text", "base", "errorX", "errorXMinus", "errorY", "errorYMinus", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "colorContinuousScale", "patternShapeSequence", "patternShapeMap", "rangeColor", "colorContinuousMidpoint", "opacity", "orientation", "barmode", "logX", "logY", "rangeX", "rangeY", "textAuto", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'PieChart =
    '["names", "values", "color", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "colorDiscreteSequence", "colorDiscreteMap", "hoverName", "hoverData", "customData", "categoryOrders", "labels", "title", "subtitle", "template", "width", "height", "opacity", "hole"]
  ChartOptions 'FunnelChart =
    '["x", "y", "color", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "hoverName", "hoverData", "customData", "text", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "opacity", "orientation", "logX", "logY", "rangeX", "rangeY", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'FunnelAreaChart =
    '["names", "values", "color", "colorDiscreteSequence", "colorDiscreteMap", "hoverName", "hoverData", "customData", "labels", "title", "subtitle", "template", "width", "height", "opacity"]
  ChartOptions 'TimelineChart =
    '["y", "color", "patternShape", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "hoverName", "hoverData", "customData", "text", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "patternShapeSequence", "patternShapeMap", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "opacity", "rangeX", "rangeY", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'HistogramChart =
    '["x", "y", "color", "patternShape", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "hoverName", "hoverData", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "patternShapeSequence", "patternShapeMap", "marginal", "opacity", "orientation", "barmode", "barnorm", "histnorm", "logX", "logY", "rangeX", "rangeY", "histfunc", "cumulative", "nbins", "textAuto", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'BoxChart =
    '["x", "y", "color", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "hoverName", "hoverData", "customData", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "orientation", "boxmode", "logX", "logY", "rangeX", "rangeY", "points", "notched", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'ViolinChart =
    '["x", "y", "color", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "hoverName", "hoverData", "customData", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "orientation", "violinmode", "logX", "logY", "rangeX", "rangeY", "points", "box", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'StripChart =
    '["x", "y", "color", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "hoverName", "hoverData", "customData", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "orientation", "stripmode", "logX", "logY", "rangeX", "rangeY", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'EcdfChart =
    '["x", "y", "color", "text", "lineDash", "symbol", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "hoverName", "hoverData", "animationFrame", "animationGroup", "markers", "lines", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "lineDashSequence", "lineDashMap", "symbolSequence", "symbolMap", "marginal", "opacity", "orientation", "ecdfnorm", "ecdfmode", "renderMode", "logX", "logY", "rangeX", "rangeY", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'DensityHeatmapChart =
    '["x", "y", "z", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "hoverName", "hoverData", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "marginalX", "marginalY", "opacity", "logX", "logY", "rangeX", "rangeY", "histfunc", "histnorm", "nbinsx", "nbinsy", "textAuto", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'DensityContourChart =
    '["x", "y", "z", "color", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "hoverName", "hoverData", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "marginalX", "marginalY", "logX", "logY", "rangeX", "rangeY", "histfunc", "histnorm", "nbinsx", "nbinsy", "textAuto", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'Scatter3dChart =
    '["x", "y", "z", "color", "symbol", "size", "text", "hoverName", "hoverData", "customData", "errorX", "errorXMinus", "errorY", "errorYMinus", "errorZ", "errorZMinus", "animationFrame", "animationGroup", "categoryOrders", "labels", "sizeMax", "colorDiscreteSequence", "colorDiscreteMap", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "symbolSequence", "symbolMap", "opacity", "logX", "logY", "logZ", "rangeX", "rangeY", "rangeZ", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'Line3dChart =
    '["x", "y", "z", "color", "lineDash", "text", "lineGroup", "symbol", "hoverName", "hoverData", "customData", "errorX", "errorXMinus", "errorY", "errorYMinus", "errorZ", "errorZMinus", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "lineDashSequence", "lineDashMap", "symbolSequence", "symbolMap", "markers", "logX", "logY", "logZ", "rangeX", "rangeY", "rangeZ", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'ScatterPolarChart =
    '["r", "theta", "color", "symbol", "size", "hoverName", "hoverData", "customData", "text", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "symbolSequence", "symbolMap", "opacity", "direction", "startAngle", "sizeMax", "rangeR", "rangeTheta", "logR", "renderMode", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'LinePolarChart =
    '["r", "theta", "color", "lineDash", "hoverName", "hoverData", "customData", "lineGroup", "text", "symbol", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "lineDashSequence", "lineDashMap", "symbolSequence", "symbolMap", "markers", "direction", "startAngle", "lineClose", "lineShape", "renderMode", "rangeR", "rangeTheta", "logR", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'BarPolarChart =
    '["r", "theta", "color", "patternShape", "hoverName", "hoverData", "customData", "base", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "colorContinuousScale", "patternShapeSequence", "patternShapeMap", "rangeColor", "colorContinuousMidpoint", "barnorm", "barmode", "direction", "startAngle", "rangeR", "rangeTheta", "logR", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'ScatterTernaryChart =
    '["a", "b", "c", "color", "symbol", "size", "text", "hoverName", "hoverData", "customData", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "symbolSequence", "symbolMap", "opacity", "sizeMax", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'LineTernaryChart =
    '["a", "b", "c", "color", "lineDash", "lineGroup", "symbol", "hoverName", "hoverData", "customData", "text", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "lineDashSequence", "lineDashMap", "symbolSequence", "symbolMap", "markers", "lineShape", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'ScatterMatrixChart =
    '["color", "symbol", "size", "hoverName", "hoverData", "customData", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "symbolSequence", "symbolMap", "opacity", "sizeMax", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'ParallelCoordinatesChart =
    '["color", "labels", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'ParallelCategoriesChart =
    '["color", "labels", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'SunburstChart =
    '["names", "values", "parents", "path", "ids", "color", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "colorDiscreteSequence", "colorDiscreteMap", "hoverName", "hoverData", "customData", "labels", "title", "subtitle", "template", "width", "height", "branchvalues", "maxdepth"]
  ChartOptions 'TreemapChart =
    '["names", "values", "parents", "ids", "path", "color", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "colorDiscreteSequence", "colorDiscreteMap", "hoverName", "hoverData", "customData", "labels", "title", "subtitle", "template", "width", "height", "branchvalues", "maxdepth"]
  ChartOptions 'IcicleChart =
    '["names", "values", "parents", "path", "ids", "color", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "colorDiscreteSequence", "colorDiscreteMap", "hoverName", "hoverData", "customData", "labels", "title", "subtitle", "template", "width", "height", "branchvalues", "maxdepth"]
  ChartOptions 'ScatterGeoChart =
    '["lat", "lon", "locations", "locationmode", "geojson", "featureidkey", "color", "text", "symbol", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "hoverName", "hoverData", "customData", "size", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "symbolSequence", "symbolMap", "opacity", "sizeMax", "projection", "scope", "center", "fitbounds", "basemapVisible", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'LineGeoChart =
    '["lat", "lon", "locations", "locationmode", "geojson", "featureidkey", "color", "lineDash", "text", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "hoverName", "hoverData", "customData", "lineGroup", "symbol", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "lineDashSequence", "lineDashMap", "symbolSequence", "symbolMap", "markers", "projection", "scope", "center", "fitbounds", "basemapVisible", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'ChoroplethChart =
    '["lat", "lon", "locations", "locationmode", "geojson", "featureidkey", "color", "facetRow", "facetCol", "facetColWrap", "facetRowSpacing", "facetColSpacing", "hoverName", "hoverData", "customData", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "projection", "scope", "center", "fitbounds", "basemapVisible", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'ScatterMapChart =
    '["lat", "lon", "color", "text", "hoverName", "hoverData", "customData", "size", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "opacity", "sizeMax", "zoom", "center", "mapStyle", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'LineMapChart =
    '["lat", "lon", "color", "text", "hoverName", "hoverData", "customData", "lineGroup", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "zoom", "center", "mapStyle", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'ChoroplethMapChart =
    '["geojson", "featureidkey", "locations", "color", "hoverName", "hoverData", "customData", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorDiscreteSequence", "colorDiscreteMap", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "opacity", "zoom", "center", "mapStyle", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'DensityMapChart =
    '["lat", "lon", "z", "hoverName", "hoverData", "customData", "animationFrame", "animationGroup", "categoryOrders", "labels", "colorContinuousScale", "rangeColor", "colorContinuousMidpoint", "opacity", "zoom", "center", "mapStyle", "radius", "title", "subtitle", "template", "width", "height"]
  ChartOptions 'ImshowChart =
    '["zmin", "zmax", "origin", "labels", "x", "y", "colorContinuousScale", "colorContinuousMidpoint", "rangeColor", "title", "template", "width", "height", "aspect", "contrastRescaling", "binaryString", "binaryCompressionLevel", "textAuto"]
  ChartOptions 'ImshowStackChart =
    '["zmin", "zmax", "origin", "labels", "x", "y", "animationFrame", "facetCol", "facetRow", "facetColWrap", "facetColSpacing", "facetRowSpacing", "colorContinuousScale", "colorContinuousMidpoint", "rangeColor", "title", "template", "width", "height", "aspect", "contrastRescaling", "binaryString", "binaryCompressionLevel", "textAuto"]

-- | The name of an option: a field of t'Opts'. There is no other way to make
-- one than 'option', so a name that is not an option is a type error.
newtype Option = Option Text
  deriving stock (Eq, Ord, Show)

-- | An option by its name: @option \@"color"@.
option :: forall name v. (KnownSymbol name, HasField name (Opts () () ()) v) => Option
option = fieldOf (getField @name) (Option (T.pack (symbolVal (Proxy @name))))
  where
    -- Uses the evidence that the field exists.
    fieldOf :: (Opts () () () -> v) -> Option -> Option
    fieldOf _ = id

-- | Lists of options known at compile time.
class KnownOptions (names :: [Symbol]) where
  optionVals :: [Option]

instance KnownOptions '[] where
  optionVals = []

instance (KnownSymbol s, HasField s (Opts () () ()) v, KnownOptions ss) => KnownOptions (s ': ss) where
  optionVals = option @s : optionVals @ss

-- | The options that name one column that each trace takes data from, in
-- plotly.py's order.
data Direct
  = ColBase
  | ColX
  | ColY
  | ColZ
  | ColA
  | ColB
  | ColC
  | ColR
  | ColTheta
  | ColSize
  | ColHoverName
  | ColText
  | ColNames
  | ColValues
  | ColParents
  | ColIds
  | ColErrorX
  | ColErrorXMinus
  | ColErrorY
  | ColErrorYMinus
  | ColErrorZ
  | ColErrorZMinus
  | ColLat
  | ColLon
  | ColLocations
  | ColAnimationGroup
  | -- | Taken from the column only if it is not one the traces are grouped
    -- by.
    ColColor
  deriving stock (Eq, Show, Enum, Bounded)

-- | Each such option, and its column.
direct :: Direct -> (Option, Opts col time marginal -> Maybe col)
direct = \case
  ColBase -> (option @"base", (.base))
  ColX -> (option @"x", (.x))
  ColY -> (option @"y", (.y))
  ColZ -> (option @"z", (.z))
  ColA -> (option @"a", (.a))
  ColB -> (option @"b", (.b))
  ColC -> (option @"c", (.c))
  ColR -> (option @"r", (.r))
  ColTheta -> (option @"theta", (.theta))
  ColSize -> (option @"size", (.size))
  ColHoverName -> (option @"hoverName", (.hoverName))
  ColText -> (option @"text", (.text))
  ColNames -> (option @"names", (.names))
  ColValues -> (option @"values", (.values))
  ColParents -> (option @"parents", (.parents))
  ColIds -> (option @"ids", (.ids))
  ColErrorX -> (option @"errorX", (.errorX))
  ColErrorXMinus -> (option @"errorXMinus", (.errorXMinus))
  ColErrorY -> (option @"errorY", (.errorY))
  ColErrorYMinus -> (option @"errorYMinus", (.errorYMinus))
  ColErrorZ -> (option @"errorZ", (.errorZ))
  ColErrorZMinus -> (option @"errorZMinus", (.errorZMinus))
  ColLat -> (option @"lat", (.lat))
  ColLon -> (option @"lon", (.lon))
  ColLocations -> (option @"locations", (.locations))
  ColAnimationGroup -> (option @"animationGroup", (.animationGroup))
  ColColor -> (option @"color", (.color))

-- | The options every trace takes data from: all but the colour.
directs :: [Direct]
directs = filter (/= ColColor) [minBound .. maxBound]
