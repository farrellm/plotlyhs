{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The engine of "Graphics.Plotly.Express": plotly.py's
-- @plotly.express._core.make_figure@, step by step, on rows of named
-- columns.
module Graphics.Plotly.Internal.Express
  ( chartOf,
    imshowOf,
    imshowStackOf,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (join)
import Data.Aeson (Value (..), toJSON)
import Data.ByteString.Builder qualified as B
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.List (elemIndex, nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Scientific (toRealFloat)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (LocalTime (..), UTCTime, ZonedTime, diffLocalTime, fromGregorian, midnight, nominalDiffTimeToSeconds, zonedTimeToUTC)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Data.Word (Word8)
import Graphics.Plotly.Colors (toColorscale)
import Graphics.Plotly.Enums
import Graphics.Plotly.Figure (frame)
import Graphics.Plotly.Internal.Core
import Graphics.Plotly.Internal.Express.Axes (updateAxes)
import Graphics.Plotly.Internal.Express.Chart (KnownChart (..), textTemplate)
import Graphics.Plotly.Internal.Express.Frame (tableOf)
import Graphics.Plotly.Internal.Express.Options
import Graphics.Plotly.Internal.Express.State
import Graphics.Plotly.Internal.Express.Trendline (finite, fitTrendline)
import Graphics.Plotly.Internal.Png (PngColor (..), pngDataUri)
import Graphics.Plotly.Internal.Subplots (Sharing (..), SubplotOptions (..), placeTrace, subplotOptions, uniformGrid)
import Graphics.Plotly.Layout ()
import Graphics.Plotly.Template.Builtin qualified as Builtin
import Graphics.Plotly.Types (Color (..), Dim (..), Template (..))
import Optics.Core

-- * Building a chart

-- | A chart of kind @c@ from rows.
chartOf :: forall c a w. (KnownChart c) => [a] -> Px c a w -> Figure 'NoGrid
chartOf rs (Px opts wideCols) = makeFigure (chartDescriptor @c) (optionVals @(ChartOptions c)) wide table o
  where
    (table, o, wide) = tableOf opts wideCols rs

-- | A figure for a chart, as plotly.py's @make_figure@ makes it.
makeFigure :: Descriptor -> [Option] -> Wide -> DataFrame -> Opts Text Text MarginalKind -> Figure 'NoGrid
makeFigure desc options wide table0 o0 = finish
  where
    trace0 = desc.trace
    (st, specs, groupings) = inferConfig (desc.prepare (applyDefaults (initialState desc options wide table0 o0)))
    layoutPatch0
      -- Only the marginal options, not @#marginal@.
      | HistogramKind `elem` catMaybes [o0.marginalX, o0.marginalY] = setP "barmode" "overlay" (desc.layoutPatch st)
      | otherwise = desc.layoutPatch st
    sizeref = case st.o.size of
      Just s -> maximum (0 : mapMaybe toDouble (col s st.table.rows)) / fromMaybe 20 st.o.sizeMax ^ (2 :: Int)
      _ -> 0
    (groups, orders) = groupsAndOrders st (if null groupings then [Nothing] else map (.by) groupings)
    facetLabels which = case [vs | g <- groupings, g.maps == which, Just c <- [g.by], Just vs <- [(c,) <$> lookup c orders]] of
      (c, vs) : _ -> [label st c <> "=" <> pyStr v | v <- vs]
      [] -> []
    colLabels = facetLabels FacetCol
    rowLabels = facetLabels FacetRow
    nCols0 = if null colLabels then 1 else length colLabels
    nRows0 = if null rowLabels then 1 else length rowLabels
    wrap = st.o.facetColWrap
    -- Each group's traces, with their row and column.
    built = buildTraces st orders (getP "barmode" layoutPatch0) specs groupings groups sizeref
    traceNameLabels = case reverse built of
      (_, names, _) : _ -> names
      [] -> []
    -- The traces of each animation frame, in order.
    frameGroups =
      let byFrame = groupInOrder [(fr, ts) | (ts, _, fr) <- built]
          frameOrder = maybe [] (\c -> fromMaybe [] (lookup c orders)) st.o.animationFrame
          rank (fr, _) = fromMaybe (-1) (elemIndex fr frameOrder)
       in sortOn rank byFrame
    placed = case frameGroups of
      (_, tss) : _ -> concat tss
      [] -> []
    -- The layout.
    coloraxis = case desc.colorUse of
      ByZ -> scale ColZ
      _
        | st.colorIsContinuous -> scale ColColor
        | otherwise -> []
    scale column' =
      colorAxisPatch st.continuousScale (fst <$> st.o.rangeColor, snd <$> st.o.rangeColor) st.o
        <> [("coloraxis.colorbar.title.text", opt (decoratedLabel st column'))]
    layoutPatch1 =
      layoutPatch0
        <> coloraxis
        <> sizeAndTitlePatch st.tmpl st.o
        <> [("legend.tracegroupgap", num 0)]
        <> [("legend.title.text", String (T.intercalate ", " (map fst traceNameLabels))) | not (null traceNameLabels)]
        <> [ ("legend.itemsizing", "constant")
           | isJust st.o.size,
             isNothing (templateAt st.tmpl ["layout", "legend", "itemsizing"])
           ]
    nRows1 = if wrap > 0 then (nCols0 + wrap - 1) `div` wrap else nRows0
    nCols1 = if wrap > 0 then min nCols0 wrap else nCols0
    nRows = nRows1 + (if isJust st.o.marginalX then 1 else 0)
    nCols = nCols1 + (if isJust st.o.marginalY then 1 else 0)
    kind = fromMaybe SubplotDomain (traceSubplotKind trace0)
    grid = uniformGrid kind nRows nCols (gridOptions st.o kind nRows nCols colLabels rowLabels)
    place (t, (r, c)) = if trace0 == Splom then t else placeTrace False (nRows - r + 1) c grid t
    -- One trendline for all the points, in each subplot with traces, as
    -- plotly.py adds it last, the last one in the legend.
    overall = case specs of
      main : _
        | isJust st.o.trendline,
          st.o.trendlineScope == TrendlineOverall ->
            let spec0 = trendlineSpec st main.constructor
                -- The colour after the categories' own.
                lineColor = case [colors st orders g.by | g <- groupings, ColorMap _ <- [g.maps]] of
                  a : _ | isNothing st.o.trendlineColorOverride -> [("line.color", toJSON c) | Just c <- [cycleAt (length a.table) a.cycled]]
                  _ -> []
                spec = spec0 {patch = spec0.patch <> lineColor}
                patch = traceKwargs st spec st.table.rows [] sizeref
                trace =
                  rawTrace (traceTypeName spec.constructor)
                    & attr "name" ?~ "Overall Trendline"
                    & attr "legendgroup" ?~ "Overall Trendline"
                    & attr "showlegend" ?~ Bool False
                    & applyPatch patch
                used = [rc | (_, rc) <- placed]
                -- By figure row, from the bottom, as plotly.py's
                -- add_trace(row="all") walks them.
                cells = [(r, c) | fr <- [1 .. nRows], let r = nRows - fr + 1, c <- [1 .. nCols], (r, c) `elem` used]
             in [ place (if i == length cells then trace & attr "showlegend" ?~ Bool True else trace, rc)
                | not (unfitted spec patch),
                  (i, rc) <- zip [1 :: Int ..] cells
                ]
      _ -> []
    withTraces = grid & #data .~ Seq.fromList (map place placed <> overall)
    frames
      | length frameGroups > 1 = [frame (pyStr fr) (map place (concat tss)) | (fr, tss) <- frameGroups]
      | otherwise = []
    laidOut =
      withTraces
        & #layout % #annotations % traversed %~ (#font .~ emptyObj)
        & #layout %~ applyPatch layoutPatch1
        & #layout % #template .~ st.o.template
        & #frames .~ Seq.fromList frames
    finish =
      forgetGrid laidOut
        & desc.axes st orders (gridInfo laidOut)
        & animationControls (label st <$> st.o.animationFrame) (trace0 /= Scatter) (map fst frameGroups)

-- | The state before any options are filled in.
initialState :: Descriptor -> [Option] -> Wide -> DataFrame -> Opts Text Text MarginalKind -> St
initialState desc options wide table o =
  St
    { o = o,
      table = table,
      descriptor = desc,
      has = (`Set.member` Set.fromList (options <> desc.builtinOptions)),
      histfuncArg = if option @"histfunc" `elem` options then Just o.histfunc else Nothing,
      histnormArg = if option @"histnorm" `elem` options then jsonStr <$> o.histnorm else Nothing,
      orient = Nothing,
      colorIsContinuous = False,
      tmpl = fromMaybe Builtin.plotly o.template,
      discreteSeq = [],
      continuousScale = [],
      symbolSeq = [],
      dashSeq = [],
      patternSeq = [],
      wide = wide
    }

colorAxisPatch :: [Color] -> (Maybe Double, Maybe Double) -> Opts c t m -> Patch
colorAxisPatch scale (cmin, cmax) o =
  [ ("coloraxis.colorscale", toJSON (toColorscale scale)),
    ("coloraxis.cmid", maybe Null num o.colorContinuousMidpoint),
    ("coloraxis.cmin", maybe Null num cmin),
    ("coloraxis.cmax", maybe Null num cmax)
  ]
    <> [("coloraxis.autocolorscale", Bool False) | isJust o.colorContinuousScale]

-- | The figure's size, title and subtitle; without a title, the top
-- margin plotly.py leaves.
sizeAndTitlePatch :: Template -> Opts c t m -> Patch
sizeAndTitlePatch tmpl o =
  [("height", toJSON h) | Just h <- [o.height]]
    <> [("width", toJSON w) | Just w <- [o.width]]
    <> ( case o.title of
           Just t -> [("title.text", String t)]
           Nothing -> [("margin.t", num 60) | isNothing (templateAt tmpl ["layout", "margin", "t"])]
       )
    <> [("title.subtitle.text", String t) | Just t <- [o.subtitle]]

-- * Inferring the configuration

-- | What makes a trace: its type, what it takes its data from, its patch,
-- and which marginal plot it is, if one: of the x or the y values.
data TraceSpec = TraceSpec
  { constructor :: TraceType,
    sources :: [Source],
    patch :: Patch,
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
  deriving stock (Eq)

-- | A column whose categories group the rows, if one is given, and what
-- the categories are mapped to.
data Grouping = Grouping
  { by :: Maybe Text,
    maps :: Maps
  }

data Maps
  = ColorMap ColorTarget
  | DashMap
  | SymbolMap
  | PatternMap
  | AnimationFrames
  | FacetRow
  | FacetCol
  | LineGroup
  deriving stock (Eq)

-- | plotly.py's @infer_config@: the chart's orientation and marginal plots,
-- what makes its traces, and how its columns group them.
inferConfig :: St -> (St, [TraceSpec], [Grouping])
inferConfig st0 = (st, traceSpecs st sources, groupings)
  where
    takes = st0.has
    scaled = maybe False (continuous st0.table) st0.o.color
    sources =
      map FromColumn (filter (takes . optionOf) directs)
        <> [FromDimensions | takes (option @"dimensions")]
        <> [FromCustomData | takes (option @"customData")]
        <> [FromHoverData | takes (option @"hoverData")]
        <> [FromColumn ColColor | colorAttr]
    optionOf d = fst (direct d :: (Option, Opts Text Text MarginalKind -> Maybe Text))
    -- Whether each trace's marks take their colours from the column.
    (colorAttr, isContinuous) = case st0.descriptor.colorUse of
      ByKind -> (scaled, scaled)
      BySector scale -> (True, scale && scaled)
      ByScale -> (True, isJust st0.o.color)
      ByCategory _ -> (False, False)
      ByZ -> (False, False)
    groupings =
      [Grouping st.o.color (ColorMap target) | Just target <- [colorTarget]]
        <> [Grouping st.o.lineDash DashMap | takes (option @"lineDash")]
        <> [Grouping st.o.symbol SymbolMap | takes (option @"symbol")]
        <> [Grouping st.o.patternShape PatternMap | takes (option @"patternShape")]
        <> [Grouping st.o.animationFrame AnimationFrames | takes (option @"animationFrame")]
        <> [Grouping st.o.facetRow FacetRow | takes (option @"facetRow")]
        <> [Grouping st.o.facetCol FacetCol | takes (option @"facetCol")]
        <> [Grouping st.o.lineGroup LineGroup | takes (option @"lineGroup")]
    colorTarget = case st0.descriptor.colorUse of
      ByCategory target -> Just target
      ByKind | not scaled -> Just ColorMarkers
      _ -> Nothing
    st = marginals (oriented st0 {colorIsContinuous = isContinuous})
    oriented s = case s.descriptor.horizontalWith of
      Nothing -> s
      Just lone ->
        let orientation = fromMaybe OrientationV (s.o.orientation <|> inferred lone s.o.x s.o.y)
         in s {orient = Just orientation, o = s.o {orientation = Just orientation}}
    inferred lone x y = case (x, y) of
      (Nothing, Just _) | lone == OnlyY -> Just OrientationH
      (Just _, Nothing) | lone == OnlyX -> Just OrientationH
      (Just xc, Just yc) | continuous st0.table xc && not (continuous st0.table yc) -> Just OrientationH
      _ -> Nothing
    -- Marginals, facets and wrapping. Facets take the place of marginal
    -- plots, and no rows have no facets.
    marginals s =
      let o1 = case s.o.marginal of
            Nothing -> s.o
            m | s.orient == Just OrientationV -> s.o {marginalX = m}
            m -> s.o {marginalY = m}
          o2 = if null s.table.rows then o1 {facetRow = Nothing, facetCol = Nothing} else o1
          o3 = o2 {marginalY = if isJust o2.facetCol then Nothing else o2.marginalY, marginalX = if isJust o2.facetRow then Nothing else o2.marginalX}
          o4 = if isJust o3.marginalX || isJust o3.marginalY || isJust o3.facetRow then o3 {facetColWrap = 0} else o3
       in s {o = o4}

-- | What each category is mapped to, and the values that the rest take in
-- turn.
data Assignment a = Assignment
  { table :: [(Value, a)],
    cycled :: [a]
  }

-- | A value for each category of a column in order: the one given for it,
-- or else the next in turn. Without a column, everything is in the empty
-- category, which has the first.
assign :: Orders -> Maybe Text -> [(Value, a)] -> [a] -> Assignment a
assign orders c given vs = Assignment table vs
  where
    table = case c >>= (`lookup` orders) of
      Nothing -> given <> [("", a) | a <- take 1 vs]
      Just categories -> foldl' add given categories
    add m v
      | isJust (lookup v m) = m
      | otherwise = m <> [(v, a) | Just a <- [cycleAt (length m) vs]]

assigned :: Assignment a -> Value -> Maybe a
assigned a v = lookup v a.table

colors :: St -> Orders -> Maybe Text -> Assignment Color
colors st orders c = assign orders c st.o.colorDiscreteMap st.discreteSeq

-- | The @i@th of values used in turn, as plotly.py cycles its sequences.
cycleAt :: Int -> [a] -> Maybe a
cycleAt i vs = listToMaybe (drop (i `mod` max 1 (length vs)) vs)

-- | plotly.py's @make_trace_spec@: the main trace, and the marginal ones.
traceSpecs :: St -> [Source] -> [TraceSpec]
traceSpecs st sources = main : marginals
  where
    constructor0 = st.descriptor.trace
    patch0 = st.descriptor.tracePatch st
    webgl =
      st.has (option @"renderMode")
        && ( st.o.renderMode == RenderWebgl
               || ( st.o.renderMode == RenderAuto
                      && length st.table.rows > 1000
                      && st.o.lineShape /= Just ScatterLineShapeSpline
                      && isNothing st.o.animationFrame
                  )
           )
    (constructor, patch)
      | constructor0 == Scatter && webgl = (Scattergl, filter ((/= "orientation") . fst) patch0)
      | constructor0 == Scatterpolar && webgl = (Scatterpolargl, patch0)
      | otherwise = (constructor0, patch0)
    main = TraceSpec constructor sources patch Nothing st.descriptor.legendGroups
    marginals = catMaybes [marginalSpec X <$> st.o.marginalX, marginalSpec Y <$> st.o.marginalY] <> [trendlineSpec st constructor | isJust st.o.trendline, st.o.trendlineScope == TrendlinePerTrace]
    marginalSpec dim kind =
      let (along, across) = case dim of X -> (ColX, ColY); Y -> (ColY, ColX)
          (letter, other) = case dim of X -> ("x", "y"); Y -> ("y", "x")
          axisMap = [("xaxis", if dim == X then "x1" else "x2"), ("yaxis", if dim == Y then "y1" else "y2")]
          boxSources = [FromColumn along, FromColumn ColHoverName, FromHoverData]
          spec = case kind of
            HistogramKind ->
              TraceSpec
                Histogram
                ([FromColumn along, FromCounts] <> [FromColumn ColZ | isJust st.o.z])
                ( [("opacity", num 0.5), ("bingroup", String letter)]
                    <> axisMap
                    <> (if isJust st.o.z then [("histfunc", histfunc), ("orientation", if dim == X then "v" else "h")] else [])
                )
                (Just dim)
                True
            HeatmapKind ->
              let bins = case mapMaybe toDouble (maybe [] (`col` st.table.rows) (snd (direct across) st.o)) of
                    [] -> []
                    vs ->
                      let lo = minimum vs
                          hi = maximum vs
                          spanV = if hi - lo == 0 then 1 else hi - lo
                          pad = spanV * 0.001
                       in [(other <> "bins", object' [("start", num (lo - pad)), ("end", num (hi + pad)), ("size", num (spanV + 2 * pad))])]
               in TraceSpec
                    Histogram2d
                    [FromColumn along, FromColumn across, FromColumn ColZ]
                    ( [("coloraxis", "coloraxis"), ("histfunc", histfunc), (letter <> "bingroup", String letter)]
                        <> axisMap
                        <> bins
                        <> [("texttemplate", String (textTemplate "z" ta)) | Just ta <- [st.o.textAuto]]
                    )
                    (Just dim)
                    False
            ViolinKind -> TraceSpec Violin boxSources [("scalegroup", String letter)] (Just dim) True
            BoxKind -> TraceSpec Box boxSources [("notched", Bool True)] (Just dim) True
            RugKind ->
              TraceSpec
                Box
                boxSources
                [ ("fillcolor", "rgba(255,255,255,0)"),
                  ("line.color", "rgba(255,255,255,0)"),
                  ("boxpoints", "all"),
                  ("jitter", num 0),
                  ("hoveron", "points"),
                  ("marker.symbol", if dim == X then "line-ns-open" else "line-ew-open")
                ]
                (Just dim)
                True
          histfunc = opt (join st.histfuncArg)
       in if spec.constructor /= Histogram2d && (FromColumn ColColor `elem` sources || not (st.has (option @"color")))
            then spec {patch = spec.patch <> [("marker.color", opt (listToMaybe st.continuousScale))]}
            else spec

-- | Whether a trace is a trendline that could not be fitted, which is
-- left out (where plotly.py raises an error).
unfitted :: TraceSpec -> Patch -> Bool
unfitted spec patch = FromTrendline `elem` spec.sources && isNothing (getP "x" patch)

-- | plotly.py's @make_trendline_spec@.
trendlineSpec :: St -> TraceType -> TraceSpec
trendlineSpec st constructor =
  TraceSpec
    (if constructor == Scattergl then Scattergl else Scatter)
    [FromTrendline]
    (("mode", "lines") : [("line.color", toJSON c) | Just c <- [st.o.trendlineColorOverride]])
    Nothing
    True

-- | plotly.py's @get_groups_and_orders@: the groups of rows, keyed by
-- their value of each grouping column ('Nothing' for none), in order; and
-- the order of each column's categories.
groupsAndOrders :: St -> [Maybe Text] -> ([([Value], [Row])], [(Text, [Value])])
groupsAndOrders st grouper = (groups, orders)
  where
    rs = st.table.rows
    orders = foldl' addOrder st.o.categoryOrders (catMaybes grouper)
    addOrder os g = case lookup g os of
      Nothing -> os <> [(g, uniques g rs)]
      Just vs -> [(k, if k == g then nubOrd (vs <> uniques g rs) else v) | (k, v) <- os]
    singleName = [maybe (Just "") (\g -> case uniques g rs of [u] -> Just u; _ -> Nothing) mg | mg <- grouper]
    groups
      | Just names <- sequence singleName = [(names, rs)]
      | otherwise =
          let required = [g | (g, _) <- orders, Just g `elem` grouper]
              keyOf r = map (`cell` r) required
              grouped = Map.toList (groupRows [(keyOf r, r) | r <- rs, Null `notElem` keyOf r])
              rank key = [fromMaybe (-1) (lookup g orders >>= elemIndex v) | (g, v) <- zip required key]
              sorted = sortOn (rank . fst) grouped
              full key = [maybe "" (\g -> maybe "" (key !!) (elemIndex g required)) mg | mg <- grouper]
           in [(full key, grp) | (key, grp) <- sorted]

-- * Traces

-- | An ordered dictionary, as plotly.py's hover labels are kept: setting a
-- key ('setP') keeps its place.
type Ordered = [(Text, Text)]

-- | Each group's traces, with their rows and columns (row 1 at the
-- bottom), and the labels of the group that name its traces.
buildTraces :: St -> Orders -> Maybe Value -> [TraceSpec] -> [Grouping] -> [([Value], [Row])] -> Double -> [([(SomeTrace, (Int, Int))], Ordered, Value)]
buildTraces st orders barmode specs groupings groups sizeref = reverse (snd (foldl' step (Map.empty, []) groups))
  where
    step (seenBy, acc) (groupName, grp) =
      let -- Each grouping's category.
          grouped = zip groupings groupName
          labelsOf gs = foldl' (flip (uncurry setP)) [] [(label st c, pyStr v) | (g, v) <- gs, Just c <- [g.by]]
          mappingLabels = labelsOf grouped
          traceNameLabels = labelsOf (filter (inTraceName . (.maps) . fst) grouped)
          traceName = T.intercalate ", " (map snd traceNameLabels)
          frameName = fromMaybe "" (listToMaybe [v | (g, v) <- grouped, g.maps == AnimationFrames, isJust g.by])
          seen = Map.findWithDefault Set.empty (pyStr frameName) seenBy
          grp' = st.descriptor.groupData st grp
          oneTrace i spec = do
            let isSeen = i > (0 :: Int) || traceName `Set.member` seen
                patch = traceKwargs st spec grp' mappingLabels sizeref
                styled = foldl' (applyGrouping spec (length grp)) (baseTrace spec traceName isSeen) grouped
            if unfitted spec patch then Nothing else Just (applyPatch patch styled, cellOf spec grouped)
          seenBy' = Map.insert (pyStr frameName) (Set.insert traceName seen) seenBy
       in (seenBy', (catMaybes (zipWith oneTrace [0 ..] specs), traceNameLabels, frameName) : acc)
    inTraceName = (`notElem` [AnimationFrames, FacetRow, FacetCol, LineGroup])
    baseTrace spec traceName isSeen =
      rawTrace (traceTypeName spec.constructor)
        & attr "name" ?~ String traceName
        & (if spec.legendGroups then (attr "legendgroup" ?~ String traceName) . (attr "showlegend" ?~ Bool (traceName /= "" && not isSeen)) else id)
        & ( if spec.constructor `elem` [Bar, Box, Violin, Histogram] && maybe True (== "group") barmode
              then (attr "alignmentgroup" ?~ "True") . (attr "offsetgroup" ?~ String traceName)
              else id
          )
    -- Each column's assignment, shared by the groups.
    assignments = [(g.maps, assigner g) | g <- groupings]
    assigner g = case g.maps of
      ColorMap _ -> fmap toJSON . assigned (colors st orders g.by)
      DashMap -> fmap toJSON . assigned (assign orders g.by st.o.lineDashMap st.dashSeq)
      SymbolMap -> fmap toJSON . assigned (assign orders g.by st.o.symbolMap st.symbolSeq)
      PatternMap -> fmap toJSON . assigned (assign orders g.by st.o.patternShapeMap st.patternSeq)
      _ -> const Nothing
    applyGrouping spec nRows t (g, v) =
      let val = lookup g.maps assignments >>= ($ v)
          isMain = isNothing spec.marginalOf
       in case g.maps of
            ColorMap target
              | not isMain && spec.constructor == Histogram -> t & attr "marker.color" .~ val
              | spec.constructor `elem` [Choropleth, Choroplethmap] ->
                  t
                    & attr "z" ?~ toJSON (replicate nRows (1 :: Int))
                    & attr "colorscale" ?~ toJSON [[num 0, opt val], [num 1, opt val]]
                    & attr "showscale" ?~ Bool False
                    & attr "showlegend" ?~ Bool True
              | target == ColorLines ->
                  t
                    & attr "line.color" .~ val
                    -- A density contour's box marginals take their markers'
                    -- colour from their line's, as plotly.py does.
                    & (if spec.constructor == Box then attr "marker.color" .~ val else id)
              | otherwise -> t & attr "marker.color" .~ val
            DashMap
              | isMain -> t & attr "line.dash" .~ val
            SymbolMap
              | isMain || spec.constructor /= Histogram -> t & attr "marker.symbol" .~ val
            PatternMap
              | spec.constructor == Scatter -> t & attr "fillpattern.shape" .~ val
              | isMain || spec.constructor == Histogram -> t & attr "marker.pattern.shape" .~ val
            _ -> t
    -- The row and column of a trace: its facet's, or beside or below the
    -- marginal plots.
    cellOf spec grouped = (fromMaybe marginalRow (facetRow <|> (fst =<< wrapped)), maybe marginalCol snd wrapped)
      where
        facetRow = index FacetRow
        wrapped = (\c -> if st.o.facetColWrap > 0 then (Just (1 + (c - 1) `div` st.o.facetColWrap), 1 + (c - 1) `mod` st.o.facetColWrap) else (Nothing, c)) <$> index FacetCol
        index which = listToMaybe [i + 1 | (g, v) <- grouped, g.maps == which, Just c <- [g.by], Just i <- [elemIndex v =<< lookup c orders]]
        marginalRow = if isJust st.o.marginalX && spec.marginalOf /= Just X then 2 else 1
        marginalCol = if spec.marginalOf == Just Y then 2 else 1

-- | A date or time's seconds since 1970: a local time as if in UTC, as
-- pandas takes a naive one, and a time with a zone (as aeson writes
-- 'UTCTime' and 'ZonedTime') at its instant.
timeSeconds :: Value -> Maybe Double
timeSeconds = \case
  String t ->
    let s = T.unpack t
        epoch = LocalTime (fromGregorian 1970 1 1) midnight
        seconds = realToFrac . nominalDiffTimeToSeconds
        local = (\lt -> seconds (diffLocalTime lt epoch)) <$> (iso8601ParseM s <|> (`LocalTime` midnight) <$> iso8601ParseM s)
        zoned = seconds . utcTimeToPOSIXSeconds <$> (iso8601ParseM s <|> zonedTimeToUTC <$> (iso8601ParseM s :: Maybe ZonedTime) :: Maybe UTCTime)
     in local <|> zoned
  _ -> Nothing

-- | The attributes of a trace from its rows, and its hover template, as
-- plotly.py's @make_trace_kwargs@ sets them.
traceKwargs :: St -> TraceSpec -> [Row] -> Ordered -> Double -> Patch
traceKwargs st spec grp mappingLabels0 sizeref = finalPatch
  where
    histTypes = [Histogram, Histogram2d, Histogram2dcontour]
    domainTypes = [Sunburst, Treemap, Icicle, Pie, Funnelarea]
    values c = toJSON (col c grp)
    customDataCols0 = st.o.customData
    (patchOut, labelsOut, header, _) = foldl' step (spec.patch, mappingLabels0, "", customDataCols0) spec.sources
    step (p, ml, hh, cd) a = case a of
      FromDimensions ->
        let dims = [n | n <- st.table.columns, n `elem` st.o.dimensions, spec.constructor /= Parcoords || continuous st.table n]
            splom = spec.constructor == Splom
            dim n = object' ([("label", String (label st n)), ("values", values n)] <> [("axis", object' [("matches", Bool True)]) | splom])
            ml' = if splom then ml & setP "%{xaxis.title.text}" "%{x}" & setP "%{yaxis.title.text}" "%{y}" else ml
         in (setP "dimensions" (toJSON (map dim dims)) p, ml', hh, cd)
      FromCustomData
        | not (null st.o.customData) -> (setP "customdata" (rowsOf st.o.customData) p, ml, hh, cd)
        | otherwise -> (p, ml, hh, cd)
      FromHoverData
        | spec.constructor `notElem` histTypes,
          not (null st.o.hoverData) ->
            let skip = catMaybes [st.o.x, st.o.y, st.o.z, st.o.base]
                (cd', ml') =
                  foldl'
                    ( \(cds, mls) c ->
                        if c `elem` skip
                          then (cds, mls)
                          else case elemIndex c cds of
                            Just i -> (cds, setP (label st c) ("%{customdata[" <> tshow i <> "]}") mls)
                            Nothing -> (cds <> [c], setP (label st c) ("%{customdata[" <> tshow (length cds) <> "]}") mls)
                    )
                    (nub cd, ml)
                    st.o.hoverData
             in (if null cd' then p else setP "customdata" (rowsOf cd') p, ml', hh, cd')
        | otherwise -> (p, ml, hh, cd)
      FromTrendline
        | Just tl <- st.o.trendline,
          Just xc <- st.o.x,
          Just yc <- st.o.y,
          -- Numbers by value, and dates and times by their instant (as
          -- pandas sorts them, whatever their zones) as seconds since
          -- 1970, as plotly.py fits them. Categories have no trendline,
          -- where plotly.py raises.
          continuous st.table yc,
          Just (isTime, xOf) <- case kindIn st.table xc of
            Numeric -> Just (False, toDouble)
            Temporal -> Just (True, timeSeconds)
            Categorical -> Nothing,
          length [() | r <- grp, cell xc r /= Null, cell yc r /= Null] > 1,
          -- Each row's x, and its value to fit by, read once.
          let keyed = [(r, v, xOf v) | r <- grp, let v = cell xc r],
          -- A column marked numeric or temporal whose values aren't.
          and [isJust k | (_, v, k) <- keyed, v /= Null],
          -- Nulls last, in their order.
          let sorted = sortOn (\(_, _, k) -> (isNothing k, k)) keyed
              xsRaw = [v | (_, v, _) <- sorted]
              pts = [(k, toDouble (cell yc r)) | (r, _, k) <- sorted],
          Just (yOut, hdr) <- fitTrendline tl isTime xc yc pts ->
            ( p & setP "x" (toJSON [v | (v, (Just _, Just _)) <- zip xsRaw pts]) & setP "y" (toJSON (map (maybe Null num) yOut)),
              ml & setP (label st xc) "%{x}" & setP (label st yc) "%{y} <b>(trend)</b>",
              hdr,
              cd
            )
        | otherwise -> (p, ml, hh, cd)
      FromCounts
        | isNothing st.o.z -> (p, setP "count" (if spec.marginalOf == Just X then "%{y}" else "%{x}") ml, hh, cd)
        | otherwise -> (p, ml, hh, cd)
      FromColumn d -> case snd (direct d) st.o of
        Nothing
          | (spec.constructor == Histogram && d `elem` [ColX, ColY]) || (spec.constructor `elem` [Histogram2d, Histogram2dcontour] && d == ColZ),
            Just l <- decoratedLabel st d ->
              (p, setP l ("%{" <> pxName d <> "}") ml, hh, cd)
          | otherwise -> (p, ml, hh, cd)
        Just c ->
          let l = fromMaybe c (decoratedLabel st d)
           in case d of
                ColSize ->
                  ( p & setP "marker.size" (values c) & setP "marker.sizemode" "area" & setP "marker.sizeref" (num sizeref),
                    setP l "%{marker.size}" ml,
                    hh,
                    cd
                  )
                _
                  | Just (xy, arr) <- errorAttr d -> (setP (xy <> "." <> arr) (values c) p, ml, hh, cd)
                ColHoverName
                  | spec.constructor `notElem` histTypes ->
                      (setP "hovertext" (values c) p, ml, if T.null hh then "<b>%{hovertext}</b><br><br>" else hh, cd)
                  | otherwise -> (p, ml, hh, cd)
                ColColor
                  | spec.constructor `elem` [Choropleth, Choroplethmap] ->
                      (p & setP "z" (values c) & setP "coloraxis" "coloraxis", setP l "%{z}" ml, hh, cd)
                  | spec.constructor `elem` domainTypes ->
                      if st.colorIsContinuous
                        then (p & setP "marker.colors" (values c) & setP "marker.coloraxis" "coloraxis", setP l "%{color}" ml, hh, cd)
                        else (setP "marker.colors" (toJSON (categoryColors c)) p, ml, hh, cd)
                  | otherwise ->
                      let colorable = if spec.constructor `elem` [Parcats, Parcoords] then "line" else "marker"
                       in (p & setP (colorable <> ".color") (values c) & setP (colorable <> ".coloraxis") "coloraxis", setP l ("%{" <> colorable <> ".color}") ml, hh, cd)
                ColLocations -> (setP "locations" (values c) p, setP l "%{location}" ml, hh, cd)
                ColAnimationGroup -> (setP "ids" (values c) p, ml, hh, cd)
                ColValues -> (setP "values" (values c) p, setP (if l == "values" then "value" else l) "%{value}" ml, hh, cd)
                ColParents -> (setP "parents" (values c) p, setP (if l == "parents" then "parent" else l) "%{parent}" ml, hh, cd)
                ColIds -> (setP "ids" (values c) p, setP (if l == "ids" then "id" else l) "%{id}" ml, hh, cd)
                ColNames
                  | spec.constructor `elem` domainTypes -> (setP "labels" (values c) p, setP (if l == "names" then "label" else l) "%{label}" ml, hh, cd)
                  | otherwise -> (setP "names" (values c) p, ml, hh, cd)
                ColZ
                  | spec.constructor == Histogram ->
                      let other = if spec.marginalOf == Just X then "y" else "x"
                       in (setP other (values c) p, setP l ("%{" <> other <> "}") ml, hh, cd)
                _ -> (setP (pxName d) (values c) p, setP l ("%{" <> pxName d <> "}") ml, hh, cd)
    errorAttr = \case
      ColErrorX -> Just ("error_x", "array")
      ColErrorXMinus -> Just ("error_x", "arrayminus")
      ColErrorY -> Just ("error_y", "array")
      ColErrorYMinus -> Just ("error_y", "arrayminus")
      ColErrorZ -> Just ("error_z", "array")
      ColErrorZMinus -> Just ("error_z", "arrayminus")
      _ -> Nothing
    -- The attribute, and the hover variable, of the others.
    pxName = \case
      ColBase -> "base"
      ColX -> "x"
      ColY -> "y"
      ColZ -> "z"
      ColA -> "a"
      ColB -> "b"
      ColC -> "c"
      ColR -> "r"
      ColTheta -> "theta"
      ColText -> "text"
      ColLat -> "lat"
      ColLon -> "lon"
      d -> T.pack (show d)
    rowsOf cs = toJSON [[cell c r | c <- cs] | r <- grp]
    categoryColors c = reverse (snd (foldl' pick (st.o.colorDiscreteMap, []) (col c grp)))
      where
        pick (m, acc) v = case lookup v m <|> cycleAt (length m) st.discreteSeq of
          Just colr -> (if isJust (lookup v m) then m else m <> [(v, colr)], colr : acc)
          Nothing -> (m, acc)
    finalPatch
      | spec.constructor `elem` [Parcoords, Parcats] = patchOut
      | otherwise = setP "hovertemplate" (String (header <> T.intercalate "<br>" [k <> "=" <> v | (k, v) <- labelsOut] <> "<extra></extra>")) patchOut

-- * The grid and axes

-- | How plotly.py's @init_figure@ lays out the facets and marginal plots.
gridOptions :: Opts c t MarginalKind -> SubplotKind -> Int -> Int -> [Text] -> [Text] -> SubplotOptions
gridOptions o kind nRows nCols colLabels rowLabels =
  subplotOptions
    { sharedXAxes = ShareAll,
      sharedYAxes = ShareAll,
      startCell = BottomLeft,
      rowTitles = if wrap > 0 then [] else reverse rowLabels,
      columnTitles = if wrap > 0 then [] else colLabels,
      subplotTitles = if wrap > 0 then wrapLabels else [],
      horizontalSpacing = Just hSpacing,
      verticalSpacing = Just vSpacing,
      rowHeights = Just (\r -> fromMaybe 1 (lookup r (zip [1 ..] heights))),
      columnWidths = Just (\c -> fromMaybe 1 (lookup c (zip [1 ..] widths)))
    }
  where
    wrap = o.facetColWrap
    xy = kind == SubplotXY
    mainSize m = if m == HistogramKind || isJust o.color then 0.74 else 0.84
    orDefault d = \case
      Just v | v /= 0 -> v
      _ -> d
    (heights, vSpacing)
      | xy, Just m <- o.marginalX = (replicate (nRows - 1) (mainSize m) <> [1 - mainSize m], 0.01)
      | wrap > 0 = (replicate nRows 1, orDefault 0.07 o.facetRowSpacing)
      | otherwise = (replicate nRows 1, orDefault 0.03 o.facetRowSpacing)
    (widths, hSpacing)
      | xy, Just m <- o.marginalY = (replicate (nCols - 1) (mainSize m) <> [1 - mainSize m], 0.005)
      | otherwise = (replicate nCols 1, orDefault 0.02 o.facetColSpacing)
    padded = colLabels <> replicate (nRows * nCols - length colLabels) ""
    wrapLabels = [padded !! ((nRows - 1 - i) * nCols + j) | i <- [0 .. nRows - 1], j <- [0 .. nCols - 1]]

-- | The play and stop buttons and the slider of an animation, as
-- plotly.py's @configure_animation_controls@ makes them.
animationControls :: Maybe Text -> Bool -> [Value] -> Figure 'NoGrid -> Figure 'NoGrid
animationControls frameLabel redraw frameNames fig = case frameLabel of
  Just l
    | length frameNames > 1 ->
        fig
          & #layout
            %~ applyPatch
              [ ( "updatemenus",
                  toJSON
                    [ object'
                        [ ( "buttons",
                            toJSON
                              [ object' [("args", toJSON [Null, frameArgs 500]), ("label", "&#9654;"), ("method", "animate")],
                                object' [("args", toJSON [toJSON [Null], frameArgs 0]), ("label", "&#9724;"), ("method", "animate")]
                              ]
                          ),
                          ("direction", "left"),
                          ("pad", object' [("r", num 10), ("t", num 70)]),
                          ("showactive", Bool False),
                          ("type", "buttons"),
                          ("x", num 0.1),
                          ("xanchor", "right"),
                          ("y", num 0),
                          ("yanchor", "top")
                        ]
                    ]
                ),
                ( "sliders",
                  toJSON
                    [ object'
                        [ ("active", num 0),
                          ("yanchor", "top"),
                          ("xanchor", "left"),
                          ("currentvalue", object' [("prefix", String (l <> "="))]),
                          ("pad", object' [("b", num 10), ("t", num 60)]),
                          ("len", num 0.9),
                          ("x", num 0.1),
                          ("y", num 0),
                          ( "steps",
                            toJSON
                              [ object' [("args", toJSON [toJSON [pyStr fr], frameArgs 0]), ("label", String (pyStr fr)), ("method", "animate")]
                              | fr <- frameNames
                              ]
                          )
                        ]
                    ]
                )
              ]
  _ -> fig
  where
    frameArgs :: Double -> Value
    frameArgs d =
      object'
        [ ("frame", object' [("duration", num d), ("redraw", Bool redraw)]),
          ("mode", "immediate"),
          ("fromcurrent", Bool True),
          ("transition", object' [("duration", num d), ("easing", "linear")])
        ]

-- * Images

-- | A stack of images, as 'imshowOf' draws them; with none of the
-- slicing options, each image is a column facet named @facet_col@.
imshowStackOf :: (Pixel p) => [[[p]]] -> Px c Int w -> Figure 'NoGrid
imshowStackOf imgs (Px o w)
  | isNothing o.facetCol && isNothing o.facetRow && isNothing o.animationFrame = imshowOf imgs (Px o {facetCol = Just (column "facet_col" id)} w)
  | otherwise = imshowOf imgs (Px o w)

-- | Images, as plotly.py's @imshow@ draws an array: one, or a stack of
-- them sliced along their first axis into facets and animation frames by
-- the slicing options, columns of the images' numbers from 0. An image's
-- values in those columns choose its facet and frame, and the first image
-- with the same values wins.
imshowOf :: forall p c w. (Pixel p) => [[[p]]] -> Px c Int w -> Figure 'NoGrid
imshowOf slices (Px opts _) = finished
  where
    nSlices = length slices
    facetColC = opts.facetCol
    facetRowC = opts.facetRow
    animC = opts.animationFrame
    valuesOf :: Maybe (Column Int) -> [Value]
    valuesOf = maybe [] (\c -> nub [c.value i | i <- [0 .. nSlices - 1]])
    colVals = valuesOf facetColC
    rowVals = valuesOf facetRowC
    animVals = valuesOf animC
    nameOf c = optLabel opts c.name
    nColSlices = if isJust facetColC then length colVals else 1
    nRowSlices = if isJust facetRowC then length rowVals else 1
    wrap = if isJust facetRowC then 0 else opts.facetColWrap
    (nRows, nCols)
      | wrap > 0 = let nc = max 1 (min wrap nColSlices) in ((nColSlices + nc - 1) `div` nc, nc)
      | otherwise = (nRowSlices, nColSlices)
    faceted = isJust facetColC || isJust facetRowC
    nFacets = nColSlices * nRowSlices
    -- Each image under its (frame, facet row, facet column), in the order
    -- plotly.py's slices come in, with its position in that order.
    indexIn c vs i = fromMaybe 0 (c >>= \col' -> elemIndex (col'.value i) vs)
    images =
      nubOrdOn fst $
        sortOn fst [((indexIn animC animVals i, indexIn facetRowC rowVals i, indexIn facetColC colVals i), img) | (i, img) <- zip [0 ..] slices]
    facetOf (_, r, c) = r * nColSlices + c
    positionOf k@(a, _, _) = a * nFacets + facetOf k
    frameOf (a, _, _) = a
    channels = channelCount @p
    isColor = channels > 1
    height = maybe 0 length (listToMaybe slices)
    width = maybe 0 length (listToMaybe slices >>= listToMaybe)
    binary = fromMaybe isColor opts.binaryString
    allValues = concatMap channelValues (concat (concat slices))
    -- The colour range.
    (zmin1, zmax1) = case opts.rangeColor of
      Just (a, b) -> (Just a, Just b)
      Nothing -> (opts.zmin, opts.zmax)
    contrast = fromMaybe (if isColor then RescaleInfer else RescaleMinmax) opts.contrastRescaling
    (zmin, zmax) = case contrast of
      RescaleMinmax ->
        let zx = if (isJust zmin1 || binary) && isNothing zmax1 then Just (orZero maximum allValues) else zmax1
            zn = if (isJust zx || binary) && isNothing zmin1 then Just (orZero minimum allValues) else zmin1
         in (zn, zx)
      RescaleInfer ->
        let zx
              | isNothing zmax1 = case pixelRange @p of
                  ByteRange -> Nothing
                  IntegerRange m -> Just m
                  FloatRange ->
                    let m = maximum (0 : filter finite allValues)
                     in Just (if m <= 1.05 then 1 else if m <= 255 * 1.05 then 255 else if m <= 65535 * 1.05 then 65535 else 2 ^ (32 :: Int))
              | otherwise = zmax1
            zn = if isNothing zmin1 && isJust zx then Just 0 else zmin1
         in (zn, zx)
    orZero f vs = if null vs then 0 else f vs
    isHeatmap = not isColor && not binary
    -- Coordinates.
    coords c n = [c.value i | i <- [0 .. n - 1]]
    origin2 c = case (c.value 0, c.value 1) of
      (Number a, Number b) -> Just (toRealFloat a :: Double, toRealFloat b - toRealFloat a)
      _ -> Nothing
    -- The first coordinate and the step between them.
    ox = opts.x >>= origin2
    oy = opts.y >>= origin2
    imageCoords t = t & attr "x0" .~ (num . fst <$> ox) & attr "dx" .~ (num . snd <$> ox) & attr "y0" .~ (num . fst <$> oy) & attr "dy" .~ (num . snd <$> oy)
    reversedAxis = maybe False ((< 0) . snd)
    -- Rescaled to bytes, a channel at a time, for a PNG.
    rescale = isJust zmin && isJust zmax
    bounds ch = (vec (fromMaybe 0 zmin) 0 !! ch, vec (fromMaybe 0 zmax) 255 !! ch)
    vec z alpha = [z, z, z, alpha]
    toByte :: Int -> Double -> Word8
    toByte ch v
      | rescale =
          let (lo, hi) = bounds ch
              clipped = max lo (min hi v)
           in if lo /= hi then truncate ((clipped - lo) / (hi - lo) * 255) else truncate (max 0 (min 255 clipped))
      | otherwise = truncate (max 0 (min 255 v))
    pixelBytes px' = zipWith toByte [0 ..] (channelValues px')
    rowsOf img = [foldMap (foldMap B.word8 . pixelBytes) row | row <- img]
    changed = rescale && or [fromIntegral b /= v | img <- slices, row <- img, px' <- row, (b, v) <- zip (pixelBytes px') (channelValues px')]
    pngColor = case channels of
      3 -> PngRgb
      4 -> PngRgba
      _ -> PngGrey
    -- The traces, one per image.
    traces
      | isHeatmap =
          [ rawTrace "heatmap"
              & attr "x" .~ (toJSON . (`coords` width) <$> opts.x)
              & attr "y" .~ (toJSON . (`coords` height) <$> opts.y)
              & attr "z" ?~ toJSON (map (map pixelJson) img)
              & attr "coloraxis" ?~ "coloraxis"
              & attr "name" ?~ String (tshow (positionOf k))
              & attr "texttemplate" .~ (String . textTemplate "z" <$> opts.textAuto)
          | (k, img) <- images
          ]
      | binary =
          [ rawTrace "image"
              & attr "source" ?~ String (pngDataUri opts.binaryCompressionLevel pngColor width (rowsOf img))
              & attr "name" ?~ String (tshow (positionOf k))
              & imageCoords
          | (k, img) <- images
          ]
      | otherwise =
          [ rawTrace "image"
              & attr "z" ?~ toJSON (map (map pixelJson) img)
              & attr "zmin" .~ (if rescale then toJSON . (`vec` 0) <$> zmin else Nothing)
              & attr "zmax" .~ (if rescale then toJSON . (`vec` 255) <$> zmax else Nothing)
              & attr "colormodel" ?~ (if channels == 3 then "rgb" else "rgba256")
              & imageCoords
          | (_, img) <- images
          ]
    -- Labels.
    xLabel = nameOf <$> opts.x <|> lookup "x" opts.labels
    yLabel = nameOf <$> opts.y <|> lookup "y" opts.labels
    colorLabel = fromMaybe "" (lookup "color" opts.labels)
    orDefault d = \case
      Just l | not (T.null l) -> l
      _ -> d
    -- By the shape of the array plotly.py would have.
    hoverValue
      | isHeatmap = "%{z}"
      | ndim == 2 = "%{z[0]}"
      | ndim == 3 && lastDim == 3 = "[%{z[0]}, %{z[1]}, %{z[2]}]"
      | otherwise = "%{z}"
      where
        ndim = 2 + length (filter id [isJust facetColC, isJust facetRowC, isJust animC]) + (if isColor then 1 else 0)
        lastDim = if isColor then channels else width
    hovertemplate
      | binary && changed = orDefault "x" xLabel <> ": %{x}<br>" <> orDefault "y" yLabel <> ": %{y}<extra></extra>"
      | otherwise = orDefault "x" xLabel <> ": %{x}<br>" <> orDefault "y" yLabel <> ": %{y}<br>" <> orDefault "color" (Just colorLabel) <> ": " <> hoverValue <> "<extra></extra>"
    -- The layout, which animation frames also carry.
    tmpl = fromMaybe Builtin.plotly opts.template
    layoutPatch =
      ( if isHeatmap
          then
            [("yaxis.autorange", if opts.origin == OriginLower then Bool True else "reversed")]
              <> ( if opts.aspect == AspectEqual
                     then [("xaxis.scaleanchor", "y"), ("xaxis.constrain", "domain"), ("yaxis.constrain", "domain")]
                     else []
                 )
              <> colorAxisPatch (continuousScaleFor tmpl opts) (zmin, zmax) opts
              <> [("coloraxis.colorbar.title.text", String colorLabel) | not (T.null colorLabel)]
          else
            [("yaxis.autorange", Bool True) | opts.origin == OriginLower || reversedAxis oy]
              <> [("xaxis.autorange", "reversed") | reversedAxis ox]
      )
        <> sizeAndTitlePatch tmpl opts
    -- The grid, as plotly.py's @init_figure@ makes it.
    facetLabels c vs = [nameOf col' <> "=" <> pyStr v | Just col' <- [c], v <- vs]
    gridOpts = (mapColumns id id marginalKind opts) {facetColWrap = wrap}
    grid = uniformGrid SubplotXY nRows nCols (gridOptions gridOpts SubplotXY nRows nCols (facetLabels facetColC colVals) (facetLabels facetRowC rowVals))
    -- The first frame's traces, or for an unfaceted stack its first image's.
    keyed = zip (map fst images) traces
    shown = [(facetOf k, t) | (k, t) <- keyed, frameOf k == 0, faceted || facetOf k == 0]
    frames
      | isJust animC =
          [ emptyObj
              & #name ?~ pyStr fr
              & #data .~ Seq.fromList [t | (k, t) <- keyed, frameOf k == j]
              & #layout ?~ applyPatch layoutPatch emptyObj
          | (j, fr) <- zip [0 ..] animVals
          ]
      | otherwise = []
    laidOut =
      grid
        & #data .~ Seq.fromList [placeTrace False (nRows - i `div` nCols) (i `mod` nCols + 1) grid (t & attr "hovertemplate" ?~ String hovertemplate) | (i, t) <- shown]
        & #layout % #annotations % traversed %~ (#font .~ emptyObj)
        & #layout %~ applyPatch layoutPatch
        & #layout % #template .~ opts.template
        & #frames .~ Seq.fromList frames
    g = gridInfo laidOut
    finished =
      forgetGrid laidOut
        & updateAxes 'x' g (\r _ -> r == 1) [("title.text", String l) | Just l <- [xLabel], not (T.null l)]
        & updateAxes 'y' g (\_ cl -> cl == 1) [("title.text", String l) | Just l <- [yLabel], not (T.null l)]
        & animationControls (nameOf <$> animC) True (map (String . pyStr) animVals)
