{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The axes, scenes, polar plots and maps of a chart, as plotly.py's
-- @configure_axes@ sets them.
module Graphics.Plotly.Internal.Express.Axes
  ( -- * x and y axes
    cartesianAxes,
    timelineAxes,
    ecdfAxes,
    updateXOf,
    updateYOf,

    -- * Other subplots
    sceneAxes,
    ternaryAxes,
    polarAxes,
    mapAxes,
    geoAxes,
  )
where

import Data.Aeson (Value (..), toJSON)
import Data.List qualified as List
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Graphics.Plotly.Enums
import Graphics.Plotly.Figure (cellsOf, updateXAxes, updateYAxes)
import Graphics.Plotly.Internal.Core
import Graphics.Plotly.Internal.Express.Descriptor (GridCells)
import Graphics.Plotly.Internal.Express.Options
import Graphics.Plotly.Internal.Express.State
import Graphics.Plotly.Internal.Express.Trace (Attr, changes)
import Graphics.Plotly.Internal.Subplots (cellPosition)
import Graphics.Plotly.Layout (geoN)
import Graphics.Plotly.Types
import Optics.Core

-- * Any axis

-- | Set an axis's title.
titled :: (LabelOptic' "title" A_Lens a (Obj t), Attr "text" (Obj t) Text) => Maybe Text -> a -> a
titled t = #title % #text .~ t

-- | The order of an axis's categories.
categories :: (Attr "categoryorder" a Categoryorder, Attr "categoryarray" a DataArray) => Maybe [Value] -> a -> a
categories = \case
  Just vs -> (#categoryorder ?~ CategoryorderArray) . (#categoryarray ?~ dataArray vs)
  Nothing -> id

-- | An axis's type and range for a logarithmic axis (of the type given) or
-- a range.
logRange :: (Attr "type" a ty, Attr "range" a (Value, Value)) => ty -> Bool -> Maybe (Double, Double) -> a -> a
logRange logType isLog range
  | isLog = (#type ?~ logType) . ranged (logBase 10)
  | otherwise = ranged id
  where
    ranged f = maybe id (\(a, b) -> #range ?~ (toJSON (f a), toJSON (f b))) range

-- * Other subplots

-- | The x, y and z axes of a scene.
sceneAxes :: St -> Orders -> Int -> Layout -> Layout
sceneAxes st orders _ =
  (#scene % #xaxis %~ axis st.o.logX st.o.rangeX st.o.x)
    . (#scene % #yaxis %~ axis st.o.logY st.o.rangeY st.o.y)
    . (#scene % #zaxis %~ axis st.o.logZ st.o.rangeZ st.o.z)
  where
    axis ::
      ( LabelOptic' "title" A_Lens a (Obj t),
        Attr "text" (Obj t) Text,
        Attr "type" a RadialaxisType,
        Attr "range" a (Value, Value),
        Attr "categoryorder" a Categoryorder,
        Attr "categoryarray" a DataArray
      ) =>
      Bool ->
      Maybe (Double, Double) ->
      Maybe Text ->
      a ->
      a
    axis isLog range c = titled (label st <$> c) . logRange RadialaxisTypeLog isLog range . categories (orderOf orders c)

ternaryAxes :: St -> Orders -> Int -> Layout -> Layout
ternaryAxes st _ _ =
  (#ternary % #aaxis %~ titled (label st <$> st.o.a))
    . (#ternary % #baxis %~ titled (label st <$> st.o.b))
    . (#ternary % #caxis %~ titled (label st <$> st.o.c))

polarAxes :: St -> Orders -> Int -> Layout -> Layout
polarAxes st orders _ =
  #polar
    %~ (#angularaxis %~ (#direction ?~ st.o.direction) . (#rotation ?~ Angle st.o.startAngle) . categories (orderOf orders st.o.theta))
      . (#radialaxis %~ categories (orderOf orders st.o.r) . logRange RadialaxisTypeLog st.o.logR st.o.rangeR)
      . (#sector .~ st.o.rangeTheta)

mapAxes :: St -> Orders -> Int -> Layout -> Layout
mapAxes st _ _ =
  #map
    %~ (#center %~ centred st.o.center)
      . (#zoom .~ st.o.zoom)
      . (#style .~ (String <$> st.o.mapStyle))

-- | Every geographic map of the grid.
geoAxes :: St -> Orders -> Int -> Layout -> Layout
geoAxes st _ n layout = List.foldl' (\l i -> l & geoN i %~ geo) layout [1 .. n]
  where
    geo =
      (#center %~ centred st.o.center)
        . (#scope .~ st.o.scope)
        . (#fitbounds .~ st.o.fitbounds)
        . (#visible .~ st.o.basemapVisible)
        . (#projection % #type .~ st.o.projection)

-- | A latitude and longitude.
centred :: (Attr "lat" a Double, Attr "lon" a Double) => Maybe (Double, Double) -> a -> a
centred c = (#lat .~ (fst <$> c)) . (#lon .~ (snd <$> c))

-- * x and y axes

type Update g = Figure ('Grid g) -> Figure ('Grid g)

-- | Update the x axes of the cells selected by row (from the bottom) and
-- column.
updateXOf :: GridCells g k -> (Int -> Int -> Bool) -> (XAxis -> XAxis) -> Update g
updateXOf cells sel f fig = List.foldl' (\acc c -> updateXAxes (cellsOf c) f acc) fig (concatMap (filter (uncurry sel . cellPosition)) cells)

-- | Update the y axes of the cells selected.
updateYOf :: GridCells g k -> (Int -> Int -> Bool) -> (YAxis -> YAxis) -> Update g
updateYOf cells sel f fig = List.foldl' (\acc c -> updateYAxes (cellsOf c) f acc) fig (concatMap (filter (uncurry sel . cellPosition)) cells)

-- | The cells of the bottom row, of the leftmost column, and all of them.
bottom, leftmost, everywhere :: Int -> Int -> Bool
bottom r _ = r == 1
leftmost _ c = c == 1
everywhere _ _ = True

-- | x and y axes, those of marginal plots too: plotly.py's
-- @configure_cartesian_axes@.
cartesianAxes :: St -> Orders -> GridCells g k -> Update g
cartesianAxes st orders cells
  | hasMarginals st = marginalAxes st orders cells
  | otherwise = updateXOf cells bottom (titled (decoratedLabel st ColX)) . mainAxes st orders cells

hasMarginals :: St -> Bool
hasMarginals st = isJust st.o.marginalX || isJust st.o.marginalY

-- | A timeline's x axis has dates, and no title.
timelineAxes :: St -> Orders -> GridCells g k -> Update g
timelineAxes st orders cells = updateXOf cells everywhere (#type ?~ XaxisTypeDate) . mainAxes st orders cells

-- | An ECDF's axis of sums starts at 0, unless there are marginal plots.
ecdfAxes :: St -> Orders -> GridCells g k -> Update g
ecdfAxes st orders cells
  | hasMarginals st = cartesianAxes st orders cells
  | otherwise = fromZero . cartesianAxes st orders cells
  where
    fromZero
      | st.o.orientation == Just OrientationV = updateYOf cells everywhere (#rangemode ?~ RangemodeTozero)
      | otherwise = updateXOf cells everywhere (#rangemode ?~ RangemodeTozero)

-- | The ranges and categories of the bottom x axes and leftmost y axes:
-- plotly.py's @set_cartesian_axis_opts@.
ranges :: St -> Orders -> GridCells g k -> Update g
ranges st orders cells =
  updateXOf cells bottom (logRange XaxisTypeLog st.o.logX st.o.rangeX . categories (orderOf orders st.o.x))
    . updateYOf cells leftmost (logRange XaxisTypeLog st.o.logY st.o.rangeY . categories (reverse <$> orderOf orders st.o.y))

-- | Make every axis logarithmic, if the options say so.
logAxes :: St -> GridCells g k -> Update g
logAxes st cells =
  (if st.o.logY then updateYOf cells everywhere (#type ?~ XaxisTypeLog) else id)
    . (if st.o.logX then updateXOf cells everywhere (#type ?~ XaxisTypeLog) else id)

-- | The axes without marginal plots, but for the x axis's title.
mainAxes :: St -> Orders -> GridCells g k -> Update g
mainAxes st orders cells = logAxes st cells . updateYOf cells leftmost (titled (decoratedLabel st ColY)) . ranges st orders cells

-- | plotly.py's @configure_cartesian_marginal_axes@.
marginalAxes :: St -> Orders -> GridCells g k -> Update g
marginalAxes st orders cells fig =
  fig
    & ranges st orders cells
    & whenJust st.o.marginalX (\m -> updateXOf cells top (grid "xaxis" True) . updateYOf cells top (grid "yaxis" (m == HistogramKind) . bare))
    & whenJust st.o.marginalY (\m -> updateYOf cells rightmost (grid "yaxis" True) . updateXOf cells rightmost (grid "xaxis" (m == HistogramKind) . bare))
    & updateYOf cells (if isJust st.o.marginalX then corner else leftmost) (titled (decoratedLabel st ColY))
    & updateXOf cells (if isJust st.o.marginalY then corner else bottom) (titled (decoratedLabel st ColX))
    & logAxes st cells
    -- The marginal plots' axes of counts match each other, not the main
    -- plot's.
    & whenJust st.o.marginalX (\_ -> updateYOf cells (\r _ -> even r) ((#matches ?~ YAxisId (AxisId (nCols + 1))) . (#type .~ Nothing)))
    & whenJust st.o.marginalY (\_ -> updateXOf cells (\_ c -> even c) ((#matches ?~ XAxisId (AxisId 2)) . (#type .~ Nothing)))
  where
    nRows = length cells
    nCols = maybe 0 length (listToMaybe cells)
    top r _ = r == nRows
    rightmost _ c = c == nCols
    corner r c = r == 1 && c == 1
    whenJust m f = maybe id f m
    -- An axis without ticks or a line.
    bare :: (Attr "showticklabels" a Bool, Attr "showline" a Bool, Attr "ticks" a Ticks, Attr "range" a (Value, Value)) => a -> a
    bare = changes [#showticklabels ?~ False, #showline ?~ False, #ticks ?~ TicksNone, #range .~ Nothing]
    -- Grid lines or none, unless the template says.
    grid :: (Attr "showgrid" a Bool) => Text -> Bool -> a -> a
    grid axis shown
      | isNothing (templateAt st.tmpl ["layout", axis, "showgrid"]) = #showgrid ?~ shown
      | otherwise = id
