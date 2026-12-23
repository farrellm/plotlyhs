{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What sets each chart of "Graphics.Plotly.Express" apart: a
-- t'Descriptor' per chart, as plotly.py has a function per chart that
-- passes its trace type and patches to @make_figure@.
module Graphics.Plotly.Internal.Express.Chart
  ( KnownChart (..),
    textTemplate,
  )
where

import Control.Monad (join)
import Data.Aeson (Value (..), toJSON)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Graphics.Plotly.Enums
import Graphics.Plotly.Internal.Core
import Graphics.Plotly.Internal.Express.Axes
import Graphics.Plotly.Internal.Express.Frame
import Graphics.Plotly.Internal.Express.Options
import Graphics.Plotly.Internal.Express.State

-- | A chart that 'Graphics.Plotly.Internal.Express.chartOf' draws.
class (KnownOptions (ChartOptions c)) => KnownChart (c :: Chart) where
  chartDescriptor :: Descriptor

-- | A trace per category, in legend groups, and nothing else.
plain :: TraceType -> Descriptor
plain t =
  Descriptor
    { trace = t,
      builtinOptions = [],
      prepare = id,
      groupData = const id,
      colorUse = ByCategory ColorMarkers,
      horizontalWith = Nothing,
      tracePatch = const [],
      layoutPatch = const [],
      legendGroups = True,
      axes = noAxes
    }

-- * Points, lines and areas

instance KnownChart 'ScatterChart where
  chartDescriptor =
    (plain Scatter)
      { prepare = lineFrame,
        colorUse = ByKind,
        horizontalWith = Just OnlyY,
        tracePatch = \st -> oriented st <> markerMode st <> markerOpacity st,
        axes = cartesianAxes
      }

instance KnownChart 'LineChart where
  chartDescriptor =
    (plain Scatter)
      { prepare = lineFrame,
        colorUse = ByCategory ColorLines,
        horizontalWith = Just OnlyY,
        tracePatch = \st -> oriented st <> lineMode st <> lineShaped st,
        axes = cartesianAxes
      }

instance KnownChart 'AreaChart where
  chartDescriptor =
    (plain Scatter)
      { prepare = lineFrame,
        colorUse = ByCategory ColorLines,
        horizontalWith = Just OnlyY,
        tracePatch = \st -> [("stackgroup", "1"), ("groupnorm", opt st.o.groupnorm)] <> oriented st <> lineMode st <> lineShaped st,
        axes = cartesianAxes
      }

instance KnownChart 'FunnelChart where
  chartDescriptor =
    (plain Funnel)
      { prepare = lineFrame,
        horizontalWith = Just OnlyX,
        tracePatch = \st -> oriented st <> traceOpacity st,
        axes = cartesianAxes
      }

-- * Bars

instance KnownChart 'BarChart where
  chartDescriptor =
    (plain Bar)
      { prepare = barFrame,
        colorUse = ByKind,
        horizontalWith = Just OnlyX,
        tracePatch = \st -> ("textposition", "auto") : oriented st <> texts (if st.orient == Just OrientationV then "y" else "x") st <> barOpacity st,
        layoutPatch = \st -> [("barmode", toJSON st.o.barmode)],
        axes = cartesianAxes
      }

instance KnownChart 'TimelineChart where
  chartDescriptor =
    (plain Bar)
      { builtinOptions = [option @"x", option @"base"],
        prepare = timelineFrame,
        colorUse = ByKind,
        tracePatch = \st -> [("textposition", "auto"), ("orientation", "h")] <> markerOpacity st,
        layoutPatch = const [("barmode", "overlay")],
        axes = timelineAxes
      }

instance KnownChart 'BarPolarChart where
  chartDescriptor =
    (plain Barpolar)
      { colorUse = ByKind,
        layoutPatch = \st -> [("barnorm", opt st.o.barnorm), ("barmode", toJSON st.o.barmode)],
        axes = polarAxes
      }

-- * Distributions

instance KnownChart 'HistogramChart where
  chartDescriptor =
    (plain Histogram)
      { prepare = histogramFrame,
        horizontalWith = Just OnlyY,
        tracePatch = \st ->
          let vertical = st.orient == Just OrientationV
           in [ ("histnorm", opt st.o.histnorm),
                ("histfunc", opt (join st.histfuncArg)),
                ("cumulative.enabled", if st.o.cumulative then Bool True else Null),
                (if vertical then "nbinsx" else "nbinsy", opt st.o.nbins),
                ("bingroup", if vertical then "x" else "y")
              ]
                <> oriented st
                <> texts "value" st
                <> barOpacity st,
        layoutPatch = \st -> [("barmode", toJSON st.o.barmode), ("barnorm", opt st.o.barnorm)],
        axes = cartesianAxes
      }

instance KnownChart 'EcdfChart where
  chartDescriptor =
    (plain Scatter)
      { prepare = ecdfFrame,
        groupData = ecdfRows,
        horizontalWith = Just OnlyY,
        tracePatch = \st -> oriented st <> lineMode st <> [("line.shape", if st.o.ecdfmode == EcdfReversed then "vh" else "hv")] <> markerOpacity st,
        axes = ecdfAxes
      }

instance KnownChart 'ViolinChart where
  chartDescriptor =
    (plain Violin)
      { prepare = boxFrame,
        horizontalWith = Just OnlyX,
        tracePatch = \st -> [("points", opt st.o.points), ("box.visible", Bool st.o.box), ("scalegroup", "True"), ("x0", " "), ("y0", " ")] <> oriented st,
        layoutPatch = \st -> [("violinmode", toJSON (boxesMode st st.o.violinmode))],
        axes = cartesianAxes
      }

instance KnownChart 'BoxChart where
  chartDescriptor =
    (plain Box)
      { prepare = boxFrame,
        horizontalWith = Just OnlyX,
        tracePatch = \st -> [("boxpoints", opt st.o.points), ("notched", Bool st.o.notched), ("x0", " "), ("y0", " ")] <> oriented st,
        layoutPatch = \st -> [("boxmode", toJSON (boxesMode st st.o.boxmode))],
        axes = cartesianAxes
      }

instance KnownChart 'StripChart where
  chartDescriptor =
    (plain Box)
      { prepare = boxFrame,
        horizontalWith = Just OnlyX,
        tracePatch = \st ->
          [ ("boxpoints", "all"),
            ("pointpos", num 0),
            ("hoveron", "points"),
            ("fillcolor", "rgba(255,255,255,0)"),
            ("line.color", "rgba(255,255,255,0)"),
            ("x0", " "),
            ("y0", " ")
          ]
            <> oriented st,
        layoutPatch = \st -> [("boxmode", toJSON (boxesMode st st.o.stripmode))],
        axes = cartesianAxes
      }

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
    (plain Histogram2d)
      { prepare = densityFrame False,
        colorUse = ByZ,
        legendGroups = False,
        tracePatch = \st -> histogram2d st <> texts "z" st <> [("coloraxis", "coloraxis")] <> markerOpacity st,
        axes = cartesianAxes
      }

instance KnownChart 'DensityContourChart where
  chartDescriptor =
    (plain Histogram2dcontour)
      { prepare = densityFrame True,
        colorUse = ByCategory ColorLines,
        tracePatch = \st -> ("contours.coloring", "none") : histogram2d st <> texts "z" st,
        axes = cartesianAxes
      }

histogram2d :: St -> Patch
histogram2d st =
  [ ("histfunc", opt (join st.histfuncArg)),
    ("histnorm", opt st.o.histnorm),
    ("nbinsx", opt st.o.nbinsx),
    ("nbinsy", opt st.o.nbinsy),
    ("xbingroup", "x"),
    ("ybingroup", "y")
  ]

-- * 3D, polar and ternary

instance KnownChart 'Scatter3dChart where
  chartDescriptor = (plain Scatter3d) {colorUse = ByKind, tracePatch = \st -> markerMode st <> markerOpacity st, axes = sceneAxes}

instance KnownChart 'Line3dChart where
  chartDescriptor = (plain Scatter3d) {colorUse = ByCategory ColorLines, tracePatch = lineMode, axes = sceneAxes}

instance KnownChart 'ScatterPolarChart where
  chartDescriptor = (plain Scatterpolar) {colorUse = ByKind, tracePatch = \st -> markerMode st <> markerOpacity st, axes = polarAxes}

instance KnownChart 'LinePolarChart where
  chartDescriptor =
    (plain Scatterpolar)
      { groupData = \st rs -> if st.o.lineClose then rs <> take 1 rs else rs,
        colorUse = ByCategory ColorLines,
        tracePatch = \st -> lineMode st <> lineShaped st,
        axes = polarAxes
      }

instance KnownChart 'ScatterTernaryChart where
  chartDescriptor = (plain Scatterternary) {colorUse = ByKind, tracePatch = \st -> markerMode st <> markerOpacity st, axes = ternaryAxes}

instance KnownChart 'LineTernaryChart where
  chartDescriptor = (plain Scatterternary) {colorUse = ByCategory ColorLines, tracePatch = \st -> lineMode st <> lineShaped st, axes = ternaryAxes}

-- * Many dimensions

instance KnownChart 'ScatterMatrixChart where
  chartDescriptor =
    (plain Splom)
      { builtinOptions = [option @"dimensions"],
        colorUse = ByKind,
        tracePatch = markerOpacity,
        layoutPatch = const [("dragmode", "select")]
      }

instance KnownChart 'ParallelCoordinatesChart where
  chartDescriptor = parallel Parcoords

instance KnownChart 'ParallelCategoriesChart where
  chartDescriptor = parallel Parcats

parallel :: TraceType -> Descriptor
parallel t = (plain t) {builtinOptions = [option @"dimensions"], colorUse = ByScale, legendGroups = False}

-- * Parts of a whole

instance KnownChart 'PieChart where
  chartDescriptor =
    (plain Pie)
      { prepare = pieFrame,
        colorUse = BySector False,
        tracePatch = \st ->
          [("showlegend", Bool (isJust st.o.names)), ("hole", opt st.o.hole)]
            <> concat [[("sort", Bool False), ("direction", "clockwise")] | isJust (pieOrder st)]
            <> traceOpacity st,
        layoutPatch = colorway "piecolorway"
      }

instance KnownChart 'FunnelAreaChart where
  chartDescriptor =
    (plain Funnelarea)
      { prepare = pieFrame,
        colorUse = BySector False,
        tracePatch = \st -> ("showlegend", Bool (isJust st.o.names)) : traceOpacity st,
        layoutPatch = colorway "funnelareacolorway"
      }

instance KnownChart 'SunburstChart where
  chartDescriptor = hierarchy Sunburst "sunburstcolorway"

instance KnownChart 'TreemapChart where
  chartDescriptor = hierarchy Treemap "treemapcolorway"

instance KnownChart 'IcicleChart where
  chartDescriptor = hierarchy Icicle "iciclecolorway"

-- | Sectors of a hierarchy, with the layout's key for their colours.
hierarchy :: TraceType -> Text -> Descriptor
hierarchy t key =
  (plain t)
    { prepare = hierarchyFrame,
      colorUse = BySector True,
      legendGroups = False,
      tracePatch = \st -> [("branchvalues", opt st.o.branchvalues), ("maxdepth", opt st.o.maxdepth)],
      layoutPatch = colorway key
    }

colorway :: Text -> St -> Patch
colorway key st = [(key, opt st.o.colorDiscreteSequence)]

-- * Maps

instance KnownChart 'ScatterGeoChart where
  chartDescriptor = (plain Scattergeo) {colorUse = ByKind, tracePatch = \st -> located st <> markerMode st <> markerOpacity st, axes = geoAxes}

instance KnownChart 'LineGeoChart where
  chartDescriptor = (plain Scattergeo) {colorUse = ByCategory ColorLines, tracePatch = \st -> located st <> lineMode st, axes = geoAxes}

instance KnownChart 'ChoroplethChart where
  chartDescriptor = (plain Choropleth) {colorUse = ByKind, legendGroups = False, tracePatch = located, axes = geoAxes}

instance KnownChart 'ScatterMapChart where
  chartDescriptor = (plain Scattermap) {colorUse = ByKind, tracePatch = \st -> markerMode st <> markerOpacity st, axes = mapAxes}

instance KnownChart 'LineMapChart where
  chartDescriptor = (plain Scattermap) {colorUse = ByCategory ColorLines, tracePatch = lineMode, axes = mapAxes}

instance KnownChart 'ChoroplethMapChart where
  chartDescriptor = (plain Choroplethmap) {colorUse = ByKind, legendGroups = False, tracePatch = \st -> features st <> markerOpacity st, axes = mapAxes}

instance KnownChart 'DensityMapChart where
  chartDescriptor =
    (plain Densitymap)
      { colorUse = ByZ,
        legendGroups = False,
        tracePatch = \st -> [("radius", opt st.o.radius), ("coloraxis", "coloraxis")] <> traceOpacity st,
        axes = mapAxes
      }

-- | How locations name places on a geographic map.
located :: St -> Patch
located st = ("locationmode", opt st.o.locationmode) : features st

features :: St -> Patch
features st = [("featureidkey", opt st.o.featureidkey), ("geojson", opt st.o.geojson)]

-- * Attributes

oriented :: St -> Patch
oriented st = [("orientation", opt st.orient)]

-- | Markers, and text if there is any.
markerMode :: St -> Patch
markerMode st = [("mode", if isJust st.o.text then "markers+text" else "markers")]

-- | Lines, markers and text, as the options ask.
lineMode :: St -> Patch
lineMode st = [("mode", String (if null modes then "lines" else T.intercalate "+" modes))]
  where
    modes =
      ["lines" | st.o.lines]
        <> ["markers" | isJust st.o.text || isJust st.o.symbol || st.o.markers]
        <> ["text" | isJust st.o.text]

lineShaped :: St -> Patch
lineShaped st = [("line.shape", opt st.o.lineShape)]

markerOpacity :: St -> Patch
markerOpacity st = [("marker.opacity", opt st.o.opacity)]

-- | Bars over each other can be seen through, unless given an opacity.
barOpacity :: St -> Patch
barOpacity st
  | Nothing <- st.o.opacity, st.o.barmode == LayoutBarmodeOverlay = [("marker.opacity", num 0.5)]
  | otherwise = markerOpacity st

traceOpacity :: St -> Patch
traceOpacity st = [("opacity", opt st.o.opacity)]

-- | The values of a variable written on the marks, as @#textAuto@ asks.
texts :: Text -> St -> Patch
texts letter st = [("texttemplate", opt (textTemplate letter <$> st.o.textAuto))]

-- | A text template of a value, as @#textAuto@ asks.
textTemplate :: Text -> TextAuto -> Text
textTemplate letter ta = "%{" <> letter <> (case ta of TextAuto -> ""; TextFormat f -> ":" <> f) <> "}"
