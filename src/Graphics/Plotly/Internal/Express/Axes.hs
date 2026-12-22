{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The axes, scenes, polar plots and maps of a chart, as plotly.py's
-- @configure_axes@ sets them.
module Graphics.Plotly.Internal.Express.Axes
  ( cartesianAxes,
    timelineAxes,
    ecdfAxes,
    sceneAxes,
    ternaryAxes,
    polarAxes,
    mapAxes,
    geoAxes,
    noAxes,
    updateAxes,
  )
where

import Data.Aeson (Value (..), toJSON)
import Data.List (nub)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Graphics.Plotly.Enums
import Graphics.Plotly.Internal.Core
import Graphics.Plotly.Internal.Express.Options
import Graphics.Plotly.Internal.Express.State
import Graphics.Plotly.Layout ()
import Graphics.Plotly.Types (AxisId (..), subplotIdText)
import Optics.Core

-- | For charts whose layout has no axes to set.
noAxes :: St -> Orders -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
noAxes _ _ _ = id

-- | The x, y and z axes of a scene.
sceneAxes :: St -> Orders -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
sceneAxes st orders _ =
  #layout
    %~ applyPatch
      ( axis "scene.xaxis" st.o.logX st.o.rangeX st.o.x
          <> axis "scene.yaxis" st.o.logY st.o.rangeY st.o.y
          <> axis "scene.zaxis" st.o.logZ st.o.rangeZ st.o.z
      )
  where
    axis key logA rangeA c = [(key <> ".title.text", opt (label st <$> c))] <> logRange key logA rangeA <> categories orders key c

ternaryAxes :: St -> Orders -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
ternaryAxes st _ _ =
  #layout
    %~ applyPatch
      [ ("ternary.aaxis.title.text", opt (label st <$> st.o.a)),
        ("ternary.baxis.title.text", opt (label st <$> st.o.b)),
        ("ternary.caxis.title.text", opt (label st <$> st.o.c))
      ]

polarAxes :: St -> Orders -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
polarAxes st orders _ =
  #layout
    %~ applyPatch
      ( [ ("polar.angularaxis.direction", toJSON st.o.direction),
          ("polar.angularaxis.rotation", num st.o.startAngle)
        ]
          <> categories orders "polar.radialaxis" st.o.r
          <> categories orders "polar.angularaxis" st.o.theta
          <> logRange "polar.radialaxis" st.o.logR st.o.rangeR
          <> [("polar.sector", toJSON [a, b]) | Just (a, b) <- [st.o.rangeTheta]]
      )

mapAxes :: St -> Orders -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
mapAxes st _ _ =
  #layout
    %~ applyPatch
      ( [("map.center", latLon c) | Just c <- [st.o.center]]
          <> [("map.zoom", num z) | Just z <- [st.o.zoom]]
          <> [("map.style", String s) | Just s <- [st.o.mapStyle]]
      )

-- | Every geographic map of the grid.
geoAxes :: St -> Orders -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
geoAxes st _ g fig = foldl' geo fig (nub [subplotIdText (subplotName k) n | row <- gridCells g, Just ci <- row, NamedRef k n <- [cellRef ci], k == NamedGeo])
  where
    geo f key =
      f
        & #layout
          %~ applyPatch
            ( [(key <> ".center", latLon c) | Just c <- [st.o.center]]
                <> [(key <> ".scope", toJSON sc) | Just sc <- [st.o.scope]]
                <> [(key <> ".fitbounds", toJSON fb) | Just fb <- [st.o.fitbounds]]
                <> [(key <> ".visible", Bool v) | Just v <- [st.o.basemapVisible]]
                <> [(key <> ".projection.type", toJSON pr) | Just pr <- [st.o.projection]]
            )

latLon :: (Double, Double) -> Value
latLon (lat, lon) = object' [("lat", num lat), ("lon", num lon)]

-- | The order of an axis's categories.
categories :: Orders -> Text -> Maybe Text -> Patch
categories orders key c = case c >>= (`lookup` orders) of
  Just vs -> [(key <> ".categoryorder", "array"), (key <> ".categoryarray", toJSON vs)]
  Nothing -> []

-- | An axis's type and range for a logarithmic axis or a range.
logRange :: Text -> Bool -> Maybe (Double, Double) -> Patch
logRange key isLog range
  | isLog = (key <> ".type", "log") : [(key <> ".range", toJSON [logBase 10 a, logBase 10 b]) | Just (a, b) <- [range]]
  | otherwise = [(key <> ".range", toJSON [a, b]) | Just (a, b) <- [range]]

-- | The axis numbers of the cells, by row and column from 1.
gridAxes :: GridInfo -> [((Int, Int), (Int, Int))]
gridAxes g = [((r, c), (x, y)) | (r, row) <- zip [1 ..] (gridCells g), (c, Just ci) <- zip [1 ..] row, AxesRef (AxisId x) (AxisId y) <- [cellRef ci]]

-- | Update the x axes (for @'x'@) or y axes of the cells selected by row
-- and column.
updateAxes :: Char -> GridInfo -> (Int -> Int -> Bool) -> Patch -> Figure 'NoGrid -> Figure 'NoGrid
updateAxes letter g sel p fig = foldl' upd fig (nub [if letter == 'x' then x else y | ((r, c), (x, y)) <- gridAxes g, sel r c])
  where
    upd f n = f & #layout %~ applyPatch [(prefix n <> "." <> k, v) | (k, v) <- p]
    prefix = subplotIdText (if letter == 'x' then "xaxis" else "yaxis")

-- | Update every x or y axis.
updateAllAxes :: Char -> GridInfo -> Patch -> Figure 'NoGrid -> Figure 'NoGrid
updateAllAxes letter g = updateAxes letter g (\_ _ -> True)

-- | An x or y axis's options: plotly.py's @set_cartesian_axis_opts@.
axisOpts :: St -> Orders -> Char -> Patch
axisOpts st orders letter =
  logRange "" isLog range' <> cats
  where
    (isLog, range', c) = if letter == 'x' then (st.o.logX, st.o.rangeX, st.o.x) else (st.o.logY, st.o.rangeY, st.o.y)
    cats = case c >>= (`lookup` orders) of
      Just vs -> [(".categoryorder", "array"), (".categoryarray", toJSON (if letter == 'x' then vs else reverse vs))]
      Nothing -> []

-- | Without the leading dot of 'logRange' with an empty key.
undot :: Patch -> Patch
undot = map (\(k, v) -> (fromMaybe k (T.stripPrefix "." k), v))

-- | x and y axes, those of marginal plots too: plotly.py's
-- @configure_cartesian_axes@.
cartesianAxes :: St -> Orders -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
cartesianAxes st orders g
  | isJust st.o.marginalX || isJust st.o.marginalY = marginalAxes st orders g
  | otherwise = updateAxes 'x' g (\r _ -> r == 1) [("title.text", opt (decoratedLabel st st.o.x "x"))] . mainAxes st orders g

-- | A timeline's x axis has dates, and no title.
timelineAxes :: St -> Orders -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
timelineAxes st orders g = updateAllAxes 'x' g [("type", "date")] . mainAxes st orders g

-- | An ECDF's axis of sums starts at 0, unless there are marginal plots.
ecdfAxes :: St -> Orders -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
ecdfAxes st orders g
  | isJust st.o.marginalX || isJust st.o.marginalY = cartesianAxes st orders g
  | otherwise = updateAllAxes (if st.o.orientation == Just OrientationV then 'y' else 'x') g [("rangemode", "tozero")] . cartesianAxes st orders g

-- | The axes without marginal plots, but for the x axis's title.
mainAxes :: St -> Orders -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
mainAxes st orders g fig =
  fig
    & updateAxes 'y' g (\_ c -> c == 1) (("title.text", opt (decoratedLabel st st.o.y "y")) : undot (axisOpts st orders 'y'))
    & updateAxes 'x' g (\r _ -> r == 1) (undot (axisOpts st orders 'x'))
    & (if st.o.logX then updateAllAxes 'x' g [("type", "log")] else id)
    & (if st.o.logY then updateAllAxes 'y' g [("type", "log")] else id)

-- | plotly.py's @configure_cartesian_marginal_axes@.
marginalAxes :: St -> Orders -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
marginalAxes st orders g fig =
  fig
    & updateAxes 'y' g (\_ c -> c == 1) (undot (axisOpts st orders 'y'))
    & updateAxes 'x' g (\r _ -> r == 1) (undot (axisOpts st orders 'x'))
    & ( case st.o.marginalX of
          Just m ->
            updateAxes 'y' g (\r _ -> r == nRows) [("showticklabels", Bool False), ("showline", Bool False), ("ticks", ""), ("range", Null)]
              . (if isNothing (templateAt st.tmpl ["layout", "yaxis", "showgrid"]) then updateAxes 'y' g (\r _ -> r == nRows) [("showgrid", Bool (m == HistogramKind))] else id)
              . (if isNothing (templateAt st.tmpl ["layout", "xaxis", "showgrid"]) then updateAxes 'x' g (\r _ -> r == nRows) [("showgrid", Bool True)] else id)
          Nothing -> id
      )
    & ( case st.o.marginalY of
          Just m ->
            updateAxes 'x' g (\_ c -> c == nCols) [("showticklabels", Bool False), ("showline", Bool False), ("ticks", ""), ("range", Null)]
              . (if isNothing (templateAt st.tmpl ["layout", "xaxis", "showgrid"]) then updateAxes 'x' g (\_ c -> c == nCols) [("showgrid", Bool (m == HistogramKind))] else id)
              . (if isNothing (templateAt st.tmpl ["layout", "yaxis", "showgrid"]) then updateAxes 'y' g (\_ c -> c == nCols) [("showgrid", Bool True)] else id)
          Nothing -> id
      )
    & ( if isJust st.o.marginalX
          then updateAxes 'y' g (\r c -> r == 1 && c == 1) [("title.text", opt yTitle)]
          else updateAxes 'y' g (\_ c -> c == 1) [("title.text", opt yTitle)]
      )
    & ( if isJust st.o.marginalY
          then updateAxes 'x' g (\r c -> r == 1 && c == 1) [("title.text", opt xTitle)]
          else updateAxes 'x' g (\r _ -> r == 1) [("title.text", opt xTitle)]
      )
    & (if st.o.logX then updateAllAxes 'x' g [("type", "log")] else id)
    & (if st.o.logY then updateAllAxes 'y' g [("type", "log")] else id)
    & ( if isJust st.o.marginalX
          then updateAxes 'y' g (\r _ -> even r) [("matches", String ("y" <> tshow (nCols + 1))), ("type", Null)]
          else id
      )
    & ( if isJust st.o.marginalY
          then updateAxes 'x' g (\_ c -> even c) [("matches", "x2"), ("type", Null)]
          else id
      )
  where
    nRows = length (gridCells g)
    nCols = maybe 0 length (listToMaybe (gridCells g))
    yTitle = decoratedLabel st st.o.y "y"
    xTitle = decoratedLabel st st.o.x "x"
