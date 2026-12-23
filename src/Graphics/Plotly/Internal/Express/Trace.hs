{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

-- | How "Graphics.Plotly.Express" sets the attributes of each type of
-- trace that come from the data: a class with an instance for each type,
-- so that what a type doesn't have cannot be set on it.
module Graphics.Plotly.Internal.Express.Trace
  ( ExpressTrace (..),
    DataLens (..),
    dataLens,
    ColorScale (..),
    ColorTarget (..),
    setColumn,
    convert,
    Attr,
    changes,
    namedTrace,
  )
where

import Data.Aeson (FromJSON, Result (..), ToJSON, fromJSON, toJSON)
import Data.List qualified as List
import Data.Proxy (Proxy (..))
import Data.Sequence qualified as Seq
import Data.String (fromString)
import Data.Text (Text)
import GHC.TypeLits (KnownSymbol, symbolVal)
import Graphics.Plotly.Enums
import Graphics.Plotly.Internal.Core
import Graphics.Plotly.Internal.Express.Options (ColumnKind (..), Direct (..))
import Graphics.Plotly.Traces ()
import Graphics.Plotly.Types
import Optics.Core

-- | That a trace or object has an attribute, of a type.
type Attr name s a = LabelOptic' name A_Lens s (Maybe a)

-- | Make each of these changes, in order. In a list they all have the same
-- type, which labels need to be told on a type that is not known.
changes :: [a -> a] -> a -> a
changes fs a = List.foldl' (&) a fs

-- | An attribute that holds a column's values.
newtype DataLens t = DataLens (Lens' (Trace t) (Maybe DataArray))

-- | What the colour of a category colours.
data ColorTarget = ColorMarkers | ColorLines
  deriving stock (Eq, Show)

-- | How a trace is coloured by a colour scale.
data ColorScale t = ColorScale
  { -- | The colour in a hover template.
    variable :: Text,
    colors :: DataLens t,
    axis :: Lens' (Trace t) (Maybe SubplotId)
  }

-- | A type of trace that the engine draws. The methods set attributes from
-- the data; one that does nothing by default is for types that have such
-- an attribute.
class (KnownTraceType t, Attr "name" (Trace t) Text) => ExpressTrace (t :: TraceType) where
  -- | The attributes that options' columns set. A column of another option
  -- is not drawn.
  dataColumns :: [(Direct, DataLens t)]

  customData :: DataArray -> Trace t -> Trace t
  default customData :: (Attr "customdata" (Trace t) DataArray) => DataArray -> Trace t -> Trace t
  customData vs = #customdata ?~ vs

  hoverTemplate :: Text -> Trace t -> Trace t
  default hoverTemplate :: (Attr "hovertemplate" (Trace t) (ArrayOk Text)) => Text -> Trace t -> Trace t
  hoverTemplate h = #hovertemplate ?~ One h

  -- | Put it in a legend group, and show it in the legend or not.
  legendGroup :: Text -> Bool -> Trace t -> Trace t
  default legendGroup :: (Attr "legendgroup" (Trace t) Text, Attr "showlegend" (Trace t) Bool) => Text -> Bool -> Trace t -> Trace t
  legendGroup g shown = (#legendgroup ?~ g) . (#showlegend ?~ shown)

  -- | Place it beside those of other groups.
  offsetGroup :: Text -> Trace t -> Trace t
  offsetGroup _ = id

  -- | The colour of its category, and how many rows it has.
  categoryColor :: ColorTarget -> Int -> Color -> Trace t -> Trace t
  categoryColor _ _ _ = id

  categoryDash :: Text -> Trace t -> Trace t
  categoryDash _ = id

  categorySymbol :: Symbol -> Trace t -> Trace t
  categorySymbol _ = id

  categoryPattern :: FillpatternShape -> Trace t -> Trace t
  categoryPattern _ = id

  -- | The areas of its markers, and what to divide them by.
  markerSizes :: Maybe (DataArray -> Double -> Trace t -> Trace t)
  markerSizes = Nothing

  colorScale :: Maybe (ColorScale t)
  colorScale = Nothing

  -- | A colour for each sector.
  sectorColors :: Maybe ([Color] -> Trace t -> Trace t)
  sectorColors = Nothing

  -- | Columns drawn against each other, with their labels.
  dimensionColumns :: [(Text, DataArray)] -> Trace t -> Trace t
  dimensionColumns _ = id

  -- | Whether a dimension can be a column of a kind.
  dimensionKind :: ColumnKind -> Bool
  dimensionKind _ = True

  -- | What hover labels show of the dimensions.
  dimensionHover :: [(Text, Text)]
  dimensionHover = []

  -- | For a trace that bins its rows: the options that are counts if they
  -- have no column. Its hover labels can't show rows' data.
  counted :: [Direct]
  counted = []

namedTrace :: forall t. (ExpressTrace t) => Text -> Trace t
namedTrace n = newTrace @t & #name ?~ n

-- | Set an option's column, if the trace has an attribute for it.
setColumn :: (ExpressTrace t) => Direct -> DataArray -> Trace t -> Trace t
setColumn d vs = case lookup d dataColumns of
  Just (DataLens l) -> l ?~ vs
  Nothing -> id

-- | An attribute by its label as a list of any values: a column of numbers
-- can be the text of a trace, and may have nulls.
dataLens :: forall name s a. (KnownSymbol name, IsObject s, Attr name s a) => Lens' s (Maybe DataArray)
dataLens = checked (labelOptic @name) (field (fromString (symbolVal (Proxy @name))))
  where
    -- Uses the evidence that the attribute exists.
    checked :: Lens' s (Maybe a) -> Lens' s (Maybe DataArray) -> Lens' s (Maybe DataArray)
    checked _ l = l

-- | The attribute for an option's column: @on \@"x" ColX@.
on :: forall name t a. (KnownSymbol name, Attr name (Trace t) a) => Direct -> (Direct, DataLens t)
on d = (d, DataLens (dataLens @name))

-- | An axis's error bars.
errors ::
  forall name t path.
  (LabelOptic' name A_Lens (Trace t) (Obj path), Attr "array" (Obj path) DataArray, Attr "arrayminus" (Obj path) DataArray) =>
  Direct ->
  Direct ->
  [(Direct, DataLens t)]
errors plus minus = [(plus, DataLens (labelOptic @name % #array)), (minus, DataLens (labelOptic @name % #arrayminus))]

type Labelled t a h =
  ( Attr "text" (Trace t) a,
    Attr "hovertext" (Trace t) h,
    Attr "ids" (Trace t) DataArray
  )

-- | What most traces have for each of their marks.
labelled :: (Labelled t a h) => [(Direct, DataLens t)]
labelled = [on @"text" ColText, on @"hovertext" ColHoverName, on @"ids" ColIds, on @"ids" ColAnimationGroup]

type HasMarkers t path =
  ( LabelOptic' "marker" A_Lens (Trace t) (Obj path),
    Attr "color" (Obj path) (ArrayOk Color),
    Attr "coloraxis" (Obj path) SubplotId
  )

markerColors :: (HasMarkers t path) => Maybe (ColorScale t)
markerColors = Just (ColorScale "marker.color" (DataLens (#marker % dataLens @"color")) (#marker % #coloraxis))

type HasSizes t path =
  ( LabelOptic' "marker" A_Lens (Trace t) (Obj path),
    Attr "size" (Obj path) (ArrayOk Double),
    Attr "sizemode" (Obj path) Sizemode,
    Attr "sizeref" (Obj path) Double
  )

areas :: (HasSizes t path) => Maybe (DataArray -> Double -> Trace t -> Trace t)
areas = Just $ \vs ref -> #marker %~ ((dataLens @"size" ?~ vs) . (#sizemode ?~ SizemodeArea) . (#sizeref ?~ ref))

-- | The same value of another enumeration, if it has it: some traces take
-- only a few of the symbols, dashes and line shapes.
convert :: (ToJSON a, FromJSON b) => a -> Maybe b
convert a = case fromJSON (toJSON a) of
  Success b -> Just b
  Error _ -> Nothing

-- | The colour of markers or of lines.
pointColor ::
  (HasMarkers t m, LabelOptic' "line" A_Lens (Trace t) (Obj l), Attr "color" (Obj l) Color) =>
  ColorTarget ->
  Int ->
  Color ->
  Trace t ->
  Trace t
pointColor target _ c = case target of
  ColorMarkers -> #marker % #color ?~ One c
  ColorLines -> #line % #color ?~ c

-- * Points and lines

instance ExpressTrace 'Scatter where
  dataColumns = [on @"x" ColX, on @"y" ColY] <> errors @"error_x" ColErrorX ColErrorXMinus <> errors @"error_y" ColErrorY ColErrorYMinus <> labelled
  categoryColor = pointColor
  categoryDash d = #line % #dash ?~ d
  categorySymbol s = #marker % #symbol ?~ One s
  categoryPattern p = #fillpattern % #shape ?~ One p
  markerSizes = areas
  colorScale = markerColors

instance ExpressTrace 'Scattergl where
  dataColumns = [on @"x" ColX, on @"y" ColY] <> errors @"error_x" ColErrorX ColErrorXMinus <> errors @"error_y" ColErrorY ColErrorYMinus <> labelled
  categoryColor = pointColor
  categoryDash d = #line % #dash .~ convert d
  categorySymbol s = #marker % #symbol ?~ One s
  markerSizes = areas
  colorScale = markerColors

instance ExpressTrace 'Scatter3d where
  dataColumns =
    [on @"x" ColX, on @"y" ColY, on @"z" ColZ]
      <> errors @"error_x" ColErrorX ColErrorXMinus
      <> errors @"error_y" ColErrorY ColErrorYMinus
      <> errors @"error_z" ColErrorZ ColErrorZMinus
      <> labelled
  categoryColor target _ c = case target of
    ColorMarkers -> #marker % #color ?~ One c
    ColorLines -> #line % #color ?~ One c
  categoryDash d = #line % #dash .~ convert d
  categorySymbol s = #marker % #symbol .~ (One <$> convert s)
  markerSizes = areas
  colorScale = markerColors

instance ExpressTrace 'Scatterpolar where
  dataColumns = [on @"r" ColR, on @"theta" ColTheta] <> labelled
  categoryColor = pointColor
  categoryDash d = #line % #dash ?~ d
  categorySymbol s = #marker % #symbol ?~ One s
  markerSizes = areas
  colorScale = markerColors

instance ExpressTrace 'Scatterpolargl where
  dataColumns = [on @"r" ColR, on @"theta" ColTheta] <> labelled
  categoryColor = pointColor
  categoryDash d = #line % #dash .~ convert d
  categorySymbol s = #marker % #symbol ?~ One s
  markerSizes = areas
  colorScale = markerColors

instance ExpressTrace 'Scatterternary where
  dataColumns = [on @"a" ColA, on @"b" ColB, on @"c" ColC] <> labelled
  categoryColor = pointColor
  categoryDash d = #line % #dash ?~ d
  categorySymbol s = #marker % #symbol ?~ One s
  markerSizes = areas
  colorScale = markerColors

instance ExpressTrace 'Scattergeo where
  dataColumns = [on @"lat" ColLat, on @"lon" ColLon, on @"locations" ColLocations] <> labelled
  categoryColor = pointColor
  categoryDash d = #line % #dash ?~ d
  categorySymbol s = #marker % #symbol ?~ One s
  markerSizes = areas
  colorScale = markerColors

instance ExpressTrace 'Scattermap where
  dataColumns = [on @"lat" ColLat, on @"lon" ColLon] <> labelled
  categoryColor = pointColor
  markerSizes = areas
  colorScale = markerColors

-- * Bars

instance ExpressTrace 'Bar where
  dataColumns = [on @"x" ColX, on @"y" ColY, on @"base" ColBase] <> errors @"error_x" ColErrorX ColErrorXMinus <> errors @"error_y" ColErrorY ColErrorYMinus <> labelled
  offsetGroup g = (#alignmentgroup ?~ "True") . (#offsetgroup ?~ g)
  categoryColor _ _ c = #marker % #color ?~ One c
  categoryPattern p = #marker % #pattern % #shape ?~ One p
  colorScale = markerColors

instance ExpressTrace 'Barpolar where
  dataColumns = [on @"r" ColR, on @"theta" ColTheta, on @"base" ColBase] <> labelled
  categoryColor _ _ c = #marker % #color ?~ One c
  categoryPattern p = #marker % #pattern % #shape ?~ One p
  colorScale = markerColors

instance ExpressTrace 'Funnel where
  dataColumns = [on @"x" ColX, on @"y" ColY] <> labelled
  categoryColor _ _ c = #marker % #color ?~ One c

-- * Distributions

instance ExpressTrace 'Histogram where
  dataColumns = [on @"x" ColX, on @"y" ColY, on @"ids" ColAnimationGroup]
  offsetGroup g = (#alignmentgroup ?~ "True") . (#offsetgroup ?~ g)
  categoryColor _ _ c = #marker % #color ?~ One c
  categoryPattern p = #marker % #pattern % #shape ?~ One p
  counted = [ColX, ColY]

instance ExpressTrace 'Histogram2d where
  dataColumns = [on @"x" ColX, on @"y" ColY, on @"z" ColZ, on @"ids" ColAnimationGroup]
  counted = [ColZ]

instance ExpressTrace 'Histogram2dcontour where
  dataColumns = [on @"x" ColX, on @"y" ColY, on @"z" ColZ, on @"ids" ColAnimationGroup]
  categoryColor _ _ c = #line % #color ?~ c
  counted = [ColZ]

instance ExpressTrace 'Box where
  dataColumns = [on @"x" ColX, on @"y" ColY] <> labelled
  offsetGroup g = (#alignmentgroup ?~ "True") . (#offsetgroup ?~ g)

  -- A density contour's marginal boxes take their markers' colour from
  -- their line's, as in plotly.py.
  categoryColor target _ c = (#marker % #color ?~ c) . (if target == ColorLines then #line % #color ?~ c else id)
  categorySymbol s = #marker % #symbol ?~ s

instance ExpressTrace 'Violin where
  dataColumns = [on @"x" ColX, on @"y" ColY] <> labelled
  offsetGroup g = (#alignmentgroup ?~ "True") . (#offsetgroup ?~ g)
  categoryColor target _ c = case target of
    ColorMarkers -> #marker % #color ?~ c
    ColorLines -> #line % #color ?~ c
  categorySymbol s = #marker % #symbol ?~ s

-- * Many dimensions

instance ExpressTrace 'Splom where
  dataColumns = labelled
  categoryColor _ _ c = #marker % #color ?~ One c
  categorySymbol s = #marker % #symbol ?~ One s
  markerSizes = areas
  colorScale = markerColors
  dimensionColumns dims = #dimensions .~ Seq.fromList [emptyObj & #label ?~ l & #values ?~ vs & #axis % #matches ?~ True | (l, vs) <- dims]
  dimensionHover = [("%{xaxis.title.text}", "%{x}"), ("%{yaxis.title.text}", "%{y}")]

instance ExpressTrace 'Parcoords where
  dataColumns = []
  hoverTemplate _ = id
  legendGroup _ _ = id
  colorScale = Just (ColorScale "line.color" (DataLens (#line % dataLens @"color")) (#line % #coloraxis))
  dimensionColumns dims = #dimensions .~ Seq.fromList [emptyObj & #label ?~ l & #values ?~ vs | (l, vs) <- dims]
  dimensionKind = (== Numeric)

instance ExpressTrace 'Parcats where
  dataColumns = []
  customData _ = id
  hoverTemplate _ = id
  legendGroup _ _ = id
  colorScale = Just (ColorScale "line.color" (DataLens (#line % dataLens @"color")) (#line % #coloraxis))
  dimensionColumns dims = #dimensions .~ Seq.fromList [emptyObj & #label ?~ l & #values ?~ vs | (l, vs) <- dims]

-- * Parts of a whole

type HasSectors t path =
  ( LabelOptic' "marker" A_Lens (Trace t) (Obj path),
    Attr "colors" (Obj path) DataArray
  )

sectors :: (HasSectors t path) => Maybe ([Color] -> Trace t -> Trace t)
sectors = Just (\cs -> #marker % #colors ?~ dataArray cs)

-- | The colour scale of a hierarchy's sectors.
sectorScale :: (HasSectors t path, Attr "coloraxis" (Obj path) SubplotId) => Maybe (ColorScale t)
sectorScale = Just (ColorScale "color" (DataLens (#marker % #colors)) (#marker % #coloraxis))

instance ExpressTrace 'Pie where
  dataColumns = [on @"labels" ColNames, on @"values" ColValues] <> labelled
  legendGroup g shown = (#legendgroup ?~ g) . (#showlegend ?~ One shown)
  sectorColors = sectors

instance ExpressTrace 'Funnelarea where
  dataColumns = [on @"labels" ColNames, on @"values" ColValues] <> labelled
  sectorColors = sectors

instance ExpressTrace 'Sunburst where
  dataColumns = [on @"labels" ColNames, on @"values" ColValues, on @"parents" ColParents] <> labelled
  legendGroup _ _ = id
  sectorColors = sectors
  colorScale = sectorScale

instance ExpressTrace 'Treemap where
  dataColumns = [on @"labels" ColNames, on @"values" ColValues, on @"parents" ColParents] <> labelled
  legendGroup _ _ = id
  sectorColors = sectors
  colorScale = sectorScale

instance ExpressTrace 'Icicle where
  dataColumns = [on @"labels" ColNames, on @"values" ColValues, on @"parents" ColParents] <> labelled
  legendGroup _ _ = id
  sectorColors = sectors
  colorScale = sectorScale

-- * Maps

type HasFill t =
  ( Attr "z" (Trace t) DataArray,
    Attr "colorscale" (Trace t) Colorscale,
    Attr "coloraxis" (Trace t) SubplotId,
    Attr "showscale" (Trace t) Bool,
    Attr "showlegend" (Trace t) Bool
  )

-- | A choropleth of one colour: a scale with nothing else.
fill :: (HasFill t) => ColorTarget -> Int -> Color -> Trace t -> Trace t
fill _ n c =
  (#z ?~ dataArray (replicate n (1 :: Int)))
    . (#colorscale ?~ ColorscaleStops [(0, c), (1, c)])
    . (#showscale ?~ False)
    . (#showlegend ?~ True)

fillScale :: (HasFill t) => Maybe (ColorScale t)
fillScale = Just (ColorScale "z" (DataLens #z) #coloraxis)

instance ExpressTrace 'Choropleth where
  dataColumns = on @"locations" ColLocations : labelled
  categoryColor = fill
  colorScale = fillScale

instance ExpressTrace 'Choroplethmap where
  dataColumns = on @"locations" ColLocations : labelled
  categoryColor = fill
  colorScale = fillScale

instance ExpressTrace 'Densitymap where
  dataColumns = [on @"lat" ColLat, on @"lon" ColLon, on @"z" ColZ] <> labelled
