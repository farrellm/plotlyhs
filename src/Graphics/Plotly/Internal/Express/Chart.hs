{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What sets each chart of "Graphics.Plotly.Express" apart: a
-- t'Descriptor' per chart, as plotly.py has a function per chart that
-- passes its trace type and attributes to @make_figure@.
module Graphics.Plotly.Internal.Express.Chart
  ( KnownChart (..),
    onlyPoints,
    textTemplate,
  )
where

import Control.Monad (join)
import Data.Aeson (FromJSON, Value)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Graphics.Plotly.Enums
import Graphics.Plotly.Grid (KindMatches)
import Graphics.Plotly.Internal.Core
import Graphics.Plotly.Internal.Express.Axes
import Graphics.Plotly.Internal.Express.Descriptor
import Graphics.Plotly.Internal.Express.Frame
import Graphics.Plotly.Internal.Express.Options
import Graphics.Plotly.Internal.Express.State
import Graphics.Plotly.Internal.Express.Trace
import Graphics.Plotly.Layout ()
import Graphics.Plotly.Types
import Optics.Core

-- | A chart that 'Graphics.Plotly.Internal.Express.chartOf' draws.
class (KnownOptions (ChartOptions c)) => KnownChart (c :: Chart) where
  chartDescriptor :: SomeDescriptor

-- | Traces of a type, one per category, in legend groups, with these
-- attributes, and nothing else.
plain :: forall t. (ExpressTrace t, KindMatches t (KindFor t)) => (St -> Trace t -> Trace t) -> Descriptor (KindFor t)
plain = describe . drawn

describe :: Drawn k -> Descriptor k
describe d =
  Descriptor
    { trace = d,
      webgl = Nothing,
      builtinOptions = [],
      prepare = id,
      groupData = const id,
      colorUse = ByCategory ColorMarkers,
      horizontalWith = Nothing,
      barmode = const Nothing,
      setLayout = const id,
      legendGroups = True,
      axes = InLayout (\_ _ _ -> id)
    }

-- * Points, lines and areas

instance KnownChart 'ScatterChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Scatter (\st -> oriented st . markerMode st . markerOpacity st))
        { webgl = Just (drawn @'Scattergl (\st -> markerMode st . markerOpacity st)),
          prepare = lineFrame,
          colorUse = ByKind,
          horizontalWith = Just OnlyY,
          axes = Cartesian cartesianAxes
        }

instance KnownChart 'LineChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Scatter (\st -> oriented st . lineMode st . lineShaped st))
        { webgl = Just (drawn @'Scattergl (\st -> lineMode st . lineShaped st)),
          prepare = lineFrame,
          colorUse = ByCategory ColorLines,
          horizontalWith = Just OnlyY,
          axes = Cartesian cartesianAxes
        }

instance KnownChart 'AreaChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Scatter (\st -> (#stackgroup ?~ "1") . (#groupnorm .~ st.o.groupnorm) . oriented st . lineMode st . lineShaped st))
        { prepare = lineFrame,
          colorUse = ByCategory ColorLines,
          horizontalWith = Just OnlyY,
          axes = Cartesian cartesianAxes
        }

instance KnownChart 'FunnelChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Funnel (\st -> oriented st . traceOpacity st))
        { prepare = lineFrame,
          horizontalWith = Just OnlyX,
          axes = Cartesian cartesianAxes
        }

-- * Bars

instance KnownChart 'BarChart where
  chartDescriptor =
    SomeDescriptor
      ( plain @'Bar $ \st ->
          (#textposition ?~ One BarTextpositionAuto)
            . oriented st
            . (#texttemplate .~ (One <$> autoText (if st.orient == Just OrientationV then "y" else "x") st))
            . barOpacity st
      )
        { prepare = barFrame,
          colorUse = ByKind,
          horizontalWith = Just OnlyX,
          barmode = \st -> Just st.o.barmode,
          axes = Cartesian cartesianAxes
        }

instance KnownChart 'TimelineChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Bar (\st -> (#textposition ?~ One BarTextpositionAuto) . (#orientation ?~ OrientationH) . markerOpacity st))
        { builtinOptions = [option @"x", option @"base"],
          prepare = timelineFrame,
          colorUse = ByKind,
          barmode = const (Just LayoutBarmodeOverlay),
          axes = Cartesian timelineAxes
        }

instance KnownChart 'BarPolarChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Barpolar (const id))
        { colorUse = ByKind,
          barmode = \st -> Just st.o.barmode,
          setLayout = \st -> #barnorm .~ st.o.barnorm,
          axes = InLayout polarAxes
        }

-- * Distributions

instance KnownChart 'HistogramChart where
  chartDescriptor =
    SomeDescriptor
      ( plain @'Histogram $ \st ->
          (#histnorm .~ st.o.histnorm)
            . (#histfunc .~ join st.histfuncArg)
            . (if st.o.cumulative then #cumulative % #enabled ?~ True else id)
            . (if st.orient == Just OrientationV then (#nbinsx .~ st.o.nbins) . (#bingroup ?~ "x") else (#nbinsy .~ st.o.nbins) . (#bingroup ?~ "y"))
            . oriented st
            . (#texttemplate .~ autoText "value" st)
            . barOpacity st
      )
        { prepare = histogramFrame,
          horizontalWith = Just OnlyY,
          barmode = \st -> Just st.o.barmode,
          setLayout = \st -> #barnorm .~ st.o.barnorm,
          axes = Cartesian cartesianAxes
        }

instance KnownChart 'EcdfChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Scatter (\st -> oriented st . stepped st))
        { webgl = Just (drawn @'Scattergl stepped),
          prepare = ecdfFrame,
          groupData = ecdfRows,
          horizontalWith = Just OnlyY,
          axes = Cartesian ecdfAxes
        }
    where
      stepped st = lineMode st . (#line % #shape .~ convert (if st.o.ecdfmode == EcdfReversed then ScatterLineShapeVh else ScatterLineShapeHv)) . markerOpacity st

instance KnownChart 'ViolinChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Violin (\st -> (#points .~ st.o.points) . (#box % #visible ?~ st.o.box) . (#scalegroup ?~ "True") . (#x0 ?~ " ") . (#y0 ?~ " ") . oriented st))
        { prepare = boxFrame,
          horizontalWith = Just OnlyX,
          setLayout = \st -> #violinmode ?~ boxesMode st st.o.violinmode,
          axes = Cartesian cartesianAxes
        }

instance KnownChart 'BoxChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Box (\st -> (#boxpoints .~ st.o.points) . (#notched ?~ st.o.notched) . (#x0 ?~ " ") . (#y0 ?~ " ") . oriented st))
        { prepare = boxFrame,
          horizontalWith = Just OnlyX,
          setLayout = \st -> #boxmode ?~ boxesMode st st.o.boxmode,
          axes = Cartesian cartesianAxes
        }

instance KnownChart 'StripChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Box (\st -> onlyPoints . (#pointpos ?~ 0) . (#x0 ?~ " ") . (#y0 ?~ " ") . oriented st))
        { prepare = boxFrame,
          horizontalWith = Just OnlyX,
          setLayout = \st -> #boxmode ?~ boxesMode st st.o.stripmode,
          axes = Cartesian cartesianAxes
        }

-- | A box plot of which only the points show.
onlyPoints :: Trace 'Box -> Trace 'Box
onlyPoints = (#boxpoints ?~ BoxpointsAll) . (#hoveron ?~ Flags (BoxHoveronPoints :| [])) . (#fillcolor ?~ clear) . (#line % #color ?~ clear)
  where
    clear = "rgba(255,255,255,0)"

-- | How boxes at the same place are drawn: unless given, over each other
-- if they are coloured by the axis they are placed along, and so are never
-- at the same place.
boxesMode :: St -> Maybe Boxmode -> Boxmode
boxesMode st = \case
  Just m -> m
  Nothing
    | isJust st.o.color, st.o.color == along -> BoxmodeOverlay
    | otherwise -> BoxmodeGroup
  where
    along = if st.orient == Just OrientationH then st.o.y else st.o.x

instance KnownChart 'DensityHeatmapChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Histogram2d (\st -> histogram2dStyle st . (#coloraxis ?~ "coloraxis") . traceOpacity st))
        { prepare = densityFrame False,
          colorUse = ByZ,
          legendGroups = False,
          axes = Cartesian cartesianAxes
        }

instance KnownChart 'DensityContourChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Histogram2dcontour (\st -> (#contours % #coloring ?~ ColoringNone) . histogram2dStyle st))
        { prepare = densityFrame True,
          colorUse = ByCategory ColorLines,
          axes = Cartesian cartesianAxes
        }

histogram2dStyle ::
  ( Attr "histfunc" (Trace t) Histfunc,
    Attr "histnorm" (Trace t) Histnorm,
    Attr "nbinsx" (Trace t) Int,
    Attr "nbinsy" (Trace t) Int,
    Attr "xbingroup" (Trace t) Text,
    Attr "ybingroup" (Trace t) Text,
    Attr "texttemplate" (Trace t) Text
  ) =>
  St ->
  Trace t ->
  Trace t
histogram2dStyle st =
  changes
    [ #histfunc .~ join st.histfuncArg,
      #histnorm .~ st.o.histnorm,
      #nbinsx .~ st.o.nbinsx,
      #nbinsy .~ st.o.nbinsy,
      #xbingroup ?~ "x",
      #ybingroup ?~ "y",
      #texttemplate .~ autoText "z" st
    ]

-- * 3D, polar and ternary

instance KnownChart 'Scatter3dChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Scatter3d (\st -> markerMode st . (#marker % #opacity .~ st.o.opacity))) {colorUse = ByKind, axes = InLayout sceneAxes}

instance KnownChart 'Line3dChart where
  chartDescriptor = SomeDescriptor (plain @'Scatter3d lineMode) {colorUse = ByCategory ColorLines, axes = InLayout sceneAxes}

instance KnownChart 'ScatterPolarChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Scatterpolar (\st -> markerMode st . markerOpacity st))
        { webgl = Just (drawn @'Scatterpolargl (\st -> markerMode st . markerOpacity st)),
          colorUse = ByKind,
          axes = InLayout polarAxes
        }

instance KnownChart 'LinePolarChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Scatterpolar (\st -> lineMode st . lineShaped st))
        { webgl = Just (drawn @'Scatterpolargl lineMode),
          groupData = \st rs -> if st.o.lineClose then rs <> take 1 rs else rs,
          colorUse = ByCategory ColorLines,
          axes = InLayout polarAxes
        }

instance KnownChart 'ScatterTernaryChart where
  chartDescriptor =
    SomeDescriptor (plain @'Scatterternary (\st -> markerMode st . markerOpacity st)) {colorUse = ByKind, axes = InLayout ternaryAxes}

instance KnownChart 'LineTernaryChart where
  chartDescriptor =
    SomeDescriptor (plain @'Scatterternary (\st -> lineMode st . lineShaped st)) {colorUse = ByCategory ColorLines, axes = InLayout ternaryAxes}

-- * Many dimensions

instance KnownChart 'ScatterMatrixChart where
  chartDescriptor =
    SomeDescriptor
      (describe (Drawn @'SubplotDomain @'Splom OwnSubplots markerOpacity))
        { builtinOptions = [option @"dimensions"],
          colorUse = ByKind,
          setLayout = const (#dragmode ?~ LayoutDragmodeSelect)
        }

instance KnownChart 'ParallelCoordinatesChart where
  chartDescriptor = SomeDescriptor (parallel @'Parcoords)

instance KnownChart 'ParallelCategoriesChart where
  chartDescriptor = SomeDescriptor (parallel @'Parcats)

parallel :: forall t. (ExpressTrace t, KindMatches t (KindFor t)) => Descriptor (KindFor t)
parallel = (plain @t (const id)) {builtinOptions = [option @"dimensions"], colorUse = ByScale, legendGroups = False}

-- * Parts of a whole

instance KnownChart 'PieChart where
  chartDescriptor =
    SomeDescriptor
      ( plain @'Pie $ \st ->
          (#showlegend ?~ One (isJust st.o.names))
            . (#hole .~ st.o.hole)
            . (if isJust (pieOrder st) then (#sort ?~ False) . (#direction ?~ DirectionClockwise) else id)
            . traceOpacity st
      )
        { prepare = pieFrame,
          colorUse = BySector False,
          setLayout = \st -> #piecolorway .~ st.o.colorDiscreteSequence
        }

instance KnownChart 'FunnelAreaChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Funnelarea (\st -> (#showlegend ?~ isJust st.o.names) . traceOpacity st))
        { prepare = pieFrame,
          colorUse = BySector False,
          setLayout = \st -> #funnelareacolorway .~ st.o.colorDiscreteSequence
        }

instance KnownChart 'SunburstChart where
  chartDescriptor = SomeDescriptor (hierarchy @'Sunburst) {setLayout = \st -> #sunburstcolorway .~ st.o.colorDiscreteSequence}

instance KnownChart 'TreemapChart where
  chartDescriptor = SomeDescriptor (hierarchy @'Treemap) {setLayout = \st -> #treemapcolorway .~ st.o.colorDiscreteSequence}

instance KnownChart 'IcicleChart where
  chartDescriptor = SomeDescriptor (hierarchy @'Icicle) {setLayout = \st -> #iciclecolorway .~ st.o.colorDiscreteSequence}

-- | Sectors of a hierarchy.
hierarchy ::
  forall t.
  (ExpressTrace t, KindMatches t (KindFor t), Attr "branchvalues" (Trace t) Branchvalues, Attr "maxdepth" (Trace t) Int) =>
  Descriptor (KindFor t)
hierarchy =
  (plain @t (\st -> (#branchvalues .~ st.o.branchvalues) . (#maxdepth .~ st.o.maxdepth)))
    { prepare = hierarchyFrame,
      colorUse = BySector True,
      legendGroups = False
    }

-- * Maps

instance KnownChart 'ScatterGeoChart where
  chartDescriptor =
    SomeDescriptor (plain @'Scattergeo (\st -> located st . markerMode st . markerOpacity st)) {colorUse = ByKind, axes = InLayout geoAxes}

instance KnownChart 'LineGeoChart where
  chartDescriptor =
    SomeDescriptor (plain @'Scattergeo (\st -> located st . lineMode st)) {colorUse = ByCategory ColorLines, axes = InLayout geoAxes}

instance KnownChart 'ChoroplethChart where
  chartDescriptor = SomeDescriptor (plain @'Choropleth located) {colorUse = ByKind, legendGroups = False, axes = InLayout geoAxes}

instance KnownChart 'ScatterMapChart where
  chartDescriptor =
    SomeDescriptor (plain @'Scattermap (\st -> markerMode st . markerOpacity st)) {colorUse = ByKind, axes = InLayout mapAxes}

instance KnownChart 'LineMapChart where
  chartDescriptor = SomeDescriptor (plain @'Scattermap lineMode) {colorUse = ByCategory ColorLines, axes = InLayout mapAxes}

instance KnownChart 'ChoroplethMapChart where
  chartDescriptor =
    SomeDescriptor (plain @'Choroplethmap (\st -> features st . markerOpacity st)) {colorUse = ByKind, legendGroups = False, axes = InLayout mapAxes}

instance KnownChart 'DensityMapChart where
  chartDescriptor =
    SomeDescriptor
      (plain @'Densitymap (\st -> (#radius .~ (One <$> st.o.radius)) . (#coloraxis ?~ "coloraxis") . traceOpacity st))
        { colorUse = ByZ,
          legendGroups = False,
          axes = InLayout mapAxes
        }

-- | How locations name places on a geographic map.
located ::
  (Attr "locationmode" (Trace t) Locationmode, Attr "featureidkey" (Trace t) Text, Attr "geojson" (Trace t) Value) =>
  St ->
  Trace t ->
  Trace t
located st = changes [#locationmode .~ st.o.locationmode, features st]

features :: (Attr "featureidkey" (Trace t) Text, Attr "geojson" (Trace t) Value) => St -> Trace t -> Trace t
features st = changes [#featureidkey .~ st.o.featureidkey, #geojson .~ st.o.geojson]

-- * Attributes

oriented :: (Attr "orientation" (Trace t) Orientation) => St -> Trace t -> Trace t
oriented st = #orientation .~ st.orient

-- | Markers, and text if there is any.
markerMode :: (Attr "mode" (Trace t) (Flags Mode ModeExtra)) => St -> Trace t -> Trace t
markerMode st = #mode ?~ Flags (ModeMarkers :| [ModeText | isJust st.o.text])

-- | Lines, markers and text, as the options ask.
lineMode :: (Attr "mode" (Trace t) (Flags Mode ModeExtra)) => St -> Trace t -> Trace t
lineMode st = #mode ?~ Flags (fromMaybe (ModeLines :| []) (nonEmpty modes))
  where
    modes =
      [ModeLines | st.o.lines]
        <> [ModeMarkers | isJust st.o.text || isJust st.o.symbol || st.o.markers]
        <> [ModeText | isJust st.o.text]

-- | The shape of the lines, if the trace has it.
lineShaped :: (LabelOptic' "line" A_Lens (Trace t) (Obj l), Attr "shape" (Obj l) s, FromJSON s) => St -> Trace t -> Trace t
lineShaped st = #line % #shape .~ (convert =<< st.o.lineShape)

markerOpacity :: (LabelOptic' "marker" A_Lens (Trace t) (Obj m), Attr "opacity" (Obj m) (ArrayOk Double)) => St -> Trace t -> Trace t
markerOpacity st = #marker % #opacity .~ (One <$> st.o.opacity)

-- | Bars over each other can be seen through, unless given an opacity.
barOpacity :: (LabelOptic' "marker" A_Lens (Trace t) (Obj m), Attr "opacity" (Obj m) (ArrayOk Double)) => St -> Trace t -> Trace t
barOpacity st
  | Nothing <- st.o.opacity, st.o.barmode == LayoutBarmodeOverlay = #marker % #opacity ?~ One 0.5
  | otherwise = markerOpacity st

traceOpacity :: (Attr "opacity" (Trace t) Double) => St -> Trace t -> Trace t
traceOpacity st = #opacity .~ st.o.opacity

-- | The values of a variable written on the marks, as @#textAuto@ asks.
autoText :: Text -> St -> Maybe Text
autoText letter st = textTemplate letter <$> st.o.textAuto

-- | A text template of a value, as @#textAuto@ asks.
textTemplate :: Text -> TextAuto -> Text
textTemplate letter ta = "%{" <> letter <> (case ta of TextAuto -> ""; TextFormat f -> ":" <> f) <> "}"
