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
import Control.Monad (foldM, guard, join, mfilter)
import Data.Aeson (Value (..), toJSON)
import Data.ByteString.Builder qualified as B
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.List (elemIndex, nub, sortOn)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Proxy (Proxy (..))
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
import Graphics.Plotly.Grid
import Graphics.Plotly.Internal.Core
import Graphics.Plotly.Internal.Express.Axes (updateXOf, updateYOf)
import Graphics.Plotly.Internal.Express.Chart (KnownChart (..), onlyPoints, textTemplate)
import Graphics.Plotly.Internal.Express.Descriptor
import Graphics.Plotly.Internal.Express.Frame (tableOf)
import Graphics.Plotly.Internal.Express.Options
import Graphics.Plotly.Internal.Express.State
import Graphics.Plotly.Internal.Express.Trace
import Graphics.Plotly.Internal.Express.Trendline (finite, fitTrendline)
import Graphics.Plotly.Internal.Png (PngColor (..), pngDataUri)
import Graphics.Plotly.Internal.Subplots (Sharing (..), SubplotOptions (..), cellPosition, placeIn, subplotOptions, withUniformSubplots)
import Graphics.Plotly.Layout ()
import Graphics.Plotly.Template.Builtin qualified as Builtin
import Graphics.Plotly.Traces ()
import Graphics.Plotly.Types
import Optics.Core

-- * Building a chart

-- | A chart of the rows' columns, as plotly.py's function for it draws
-- them.
chartOf :: forall c a w. (KnownChart c) => [a] -> Px c a w -> Figure 'NoGrid
chartOf rs (Px opts wideCols) = case chartDescriptor @c of
  SomeDescriptor desc -> makeFigure desc (optionVals @(ChartOptions c)) wide table o
  where
    (table, o, wide) = tableOf opts wideCols rs

-- | A figure for a chart, as plotly.py's @make_figure@ makes it.
makeFigure :: forall k. (KnownSubplotKind k) => Descriptor k -> [Option] -> Wide -> DataFrame -> Opts Text Text MarginalKind -> Figure 'NoGrid
makeFigure desc options wide table0 o0 =
  withUniformSubplots @('Plot k) nRows nCols (gridOptions st.o (subplotKindVal @k) nRows nCols colLabels rowLabels) onGrid
  where
    mainType = drawnType desc.trace
    (st, sources, groupings) = inferConfig desc (desc.prepare (applyDefaults mainType (initialState desc options wide table0 o0)))
    webgl = usesWebgl st
    main = case fromMaybe desc.trace (if webgl then desc.webgl else Nothing) of
      Drawn placing style -> TraceSpec placing (style st) sources Nothing desc.legendGroups
    -- Only x and y axes have marginal plots and trendlines.
    (extras, overallSpec) = case desc.axes of
      Cartesian _ ->
        ( marginalSpecs st sources <> [trendlineSpec st webgl Nothing | isJust st.o.trendline, st.o.trendlineScope == TrendlinePerTrace],
          [trendlineSpec st webgl nextColor | isJust st.o.trendline, st.o.trendlineScope == TrendlineOverall]
        )
      InLayout _ -> ([], [])
    -- The colour after the categories' own.
    nextColor = do
      by <- listToMaybe [g.by | g <- groupings, ColorMap _ <- [g.maps]]
      let a = colorsOf st orders by
      cycleAt (length a.table) a.cycled
    barmode
      -- Only the marginal options, not @#marginal@.
      | HistogramKind `elem` catMaybes [o0.marginalX, o0.marginalY] = Just LayoutBarmodeOverlay
      | otherwise = desc.barmode st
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
    nRows1 = if wrap > 0 then (nCols0 + wrap - 1) `div` wrap else nRows0
    nCols1 = if wrap > 0 then min nCols0 wrap else nCols0
    nRows = nRows1 + (if isJust st.o.marginalX then 1 else 0)
    nCols = nCols1 + (if isJust st.o.marginalY then 1 else 0)
    -- Each group's traces, with their row and column.
    built = buildTraces st desc.groupData orders barmode (main : extras) groupings groups sizeref
    traceNameLabels = case reverse built of
      (_, names, _) : _ -> names
      [] -> []
    -- The traces of each animation frame, in order.
    frameGroups =
      let byFrame = groupInOrder [(fr, ts) | (ts, _, fr) <- built]
          frameOrder = fromMaybe [] (orderOf orders st.o.animationFrame)
          rank (fr, _) = fromMaybe (-1) (elemIndex fr frameOrder)
       in sortOn rank byFrame
    placed = case frameGroups of
      (_, tss) : _ -> concat tss
      [] -> []
    -- One trendline for all the points, in each subplot with traces but the
    -- marginal plots (the top row and the last column), as plotly.py adds it
    -- last, the last one in the legend.
    overall =
      [ (Built placing (trace & legendGroup "Overall Trendline" (i == length cells)), rc)
      | TraceSpec {placing, style, sources = from} <- overallSpec,
        Just trace <- [fromRows st from st.table.rows [] sizeref (style (namedTrace "Overall Trendline"))],
        (i, rc) <- zip [1 ..] cells
      ]
      where
        used = map snd placed
        -- By figure row, from the bottom, as plotly.py's
        -- add_trace(row="all") walks them.
        cells = [(r, c) | r <- [nRows, nRows - 1 .. nRows - nRows1 + 1], c <- [1 .. nCols1], (r, c) `elem` used]
    layout =
      desc.setLayout st
        . (#barmode .~ barmode)
        . (if colored then colorAxis st.continuousScale (fst <$> st.o.rangeColor, snd <$> st.o.rangeColor) st.o . (#coloraxis % #colorbar % #title % #text .~ decoratedLabel st scaled) else id)
        . sizeAndTitle st.tmpl st.o
        . (#legend %~ legend)
        . (#template .~ st.o.template)
    (colored, scaled) = case desc.colorUse of
      ByZ -> (True, ColZ)
      _ -> (st.colorIsContinuous, ColColor)
    legend =
      (#tracegroupgap ?~ 0)
        . (if null traceNameLabels then id else #title % #text ?~ T.intercalate ", " (map fst traceNameLabels))
        . (if isJust st.o.size && isNothing (templateAt st.tmpl ["layout", "legend", "itemsizing"]) then #itemsizing ?~ ItemsizingConstant else id)
    onGrid :: forall g. Figure ('Grid g) -> GridCells g k -> Figure 'NoGrid
    onGrid grid cells =
      grid
        & #data .~ Seq.fromList (map place (placed <> overall))
        & #layout % #annotations % traversed %~ (#font .~ emptyObj)
        & #layout %~ layout
        & #frames .~ Seq.fromList [frame (pyStr fr) (map place (concat tss)) | length frameGroups > 1, (fr, tss) <- frameGroups]
        & ( case desc.axes of
              Cartesian f -> f st orders cells
              InLayout f -> #layout %~ f st orders (nRows * nCols)
          )
        & forgetGrid
        & animationControls (label st <$> st.o.animationFrame) (mainType /= Scatter) (map fst frameGroups)
      where
        byPosition = Map.fromList [(cellPosition c, c) | c <- concat cells]
        -- The traces' rows count from the top, and the grid's from the
        -- bottom.
        place (Built placing t, (r, c)) = case placing of
          InCell | Just atCell <- Map.lookup (nRows - r + 1, c) byPosition -> someTrace (placeIn atCell grid t)
          _ -> someTrace t

drawnType :: Drawn k -> TraceType
drawnType (Drawn (_ :: Placing t k) _) = traceTypeOf (Proxy @t)

-- | Whether the options ask for WebGL: for many rows, if they don't say.
usesWebgl :: St -> Bool
usesWebgl st =
  st.has (option @"renderMode")
    && case st.o.renderMode of
      RenderWebgl -> True
      RenderAuto -> length st.table.rows > 1000 && st.o.lineShape /= Just ScatterLineShapeSpline && isNothing st.o.animationFrame
      _ -> False

-- | The state before any options are filled in.
initialState :: Descriptor k -> [Option] -> Wide -> DataFrame -> Opts Text Text MarginalKind -> St
initialState desc options wide table o =
  St
    { o = o,
      table = table,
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

-- | The layout's colour axis: its scale, and its range.
colorAxis :: [Color] -> (Maybe Double, Maybe Double) -> Opts c t m -> Layout -> Layout
colorAxis scale (cmin, cmax) o =
  #coloraxis
    %~ (#colorscale ?~ toColorscale scale)
      . (#cmid .~ o.colorContinuousMidpoint)
      . (#cmin .~ cmin)
      . (#cmax .~ cmax)
      . (if isJust o.colorContinuousScale then #autocolorscale ?~ False else id)

-- | The figure's size, title and subtitle; without a title, the top
-- margin plotly.py leaves.
sizeAndTitle :: Template -> Opts c t m -> Layout -> Layout
sizeAndTitle tmpl o =
  (#height .~ (fromIntegral <$> o.height))
    . (#width .~ (fromIntegral <$> o.width))
    . (#title % #text .~ o.title)
    . (#title % #subtitle % #text .~ o.subtitle)
    . (if isNothing o.title && isNothing (templateAt tmpl ["layout", "margin", "t"]) then #margin % #t ?~ 60 else id)

-- * Inferring the configuration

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
-- what its traces take their data from, and how its columns group them.
inferConfig :: Descriptor k -> St -> (St, [Source], [Grouping])
inferConfig desc st0 = (st, sources, groupings)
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
    (colorAttr, isContinuous) = case desc.colorUse of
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
    colorTarget = case desc.colorUse of
      ByCategory target -> Just target
      ByKind | not scaled -> Just ColorMarkers
      _ -> Nothing
    st = marginals (oriented st0 {colorIsContinuous = isContinuous})
    oriented s = case desc.horizontalWith of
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
      Just categories -> List.foldl' add given categories
    add m v
      | isJust (lookup v m) = m
      | otherwise = m <> [(v, a) | Just a <- [cycleAt (length m) vs]]

assigned :: Assignment a -> Value -> Maybe a
assigned a v = lookup v a.table

colorsOf :: St -> Orders -> Maybe Text -> Assignment Color
colorsOf st orders c = assign orders c st.o.colorDiscreteMap st.discreteSeq

-- | The @i@th of values used in turn, as plotly.py cycles its sequences.
cycleAt :: Int -> [a] -> Maybe a
cycleAt i vs = listToMaybe (drop (i `mod` max 1 (length vs)) vs)

-- | The marginal plots, from plotly.py's @make_trace_spec@.
marginalSpecs :: St -> [Source] -> [TraceSpec 'SubplotXY]
marginalSpecs st sources = catMaybes [spec X <$> st.o.marginalX, spec Y <$> st.o.marginalY]
  where
    spec :: Dim -> MarginalKind -> TraceSpec 'SubplotXY
    spec dim = \case
      HistogramKind ->
        marginal @'Histogram
          ([FromColumn along, FromCounts] <> [FromWeights across | isJust st.o.z])
          ( uncolored
              . (#opacity ?~ 0.5)
              . (#bingroup ?~ letter)
              . (if isJust st.o.z then (#histfunc .~ histfunc) . (#orientation ?~ (if dim == X then OrientationV else OrientationH)) else id)
          )
      HeatmapKind ->
        TraceSpec
          { placing = InCell @'Histogram2d,
            style =
              (#coloraxis ?~ "coloraxis")
                . (#histfunc .~ histfunc)
                . (case dim of X -> (#xbingroup ?~ letter) . (#ybins %~ oneBin); Y -> (#ybingroup ?~ letter) . (#xbins %~ oneBin))
                . (#texttemplate .~ (textTemplate "z" <$> st.o.textAuto)),
            sources = [FromColumn along, FromColumn across, FromColumn ColZ],
            marginalOf = Just dim,
            legendGroups = False
          }
      ViolinKind -> marginal @'Violin points (uncolored . (#scalegroup ?~ letter))
      BoxKind -> marginal @'Box points (uncolored . (#notched ?~ True))
      RugKind -> marginal @'Box points (uncolored . onlyPoints . (#jitter ?~ 0) . (#marker % #symbol ?~ (if dim == X then SymbolLineNsOpen else SymbolLineEwOpen)))
      where
        (along, across, letter) = case dim of
          X -> (ColX, ColY, "x")
          Y -> (ColY, ColX, "y")
        marginal :: forall t. (ExpressTrace t, KindMatches t 'SubplotXY) => [Source] -> (Trace t -> Trace t) -> TraceSpec 'SubplotXY
        marginal from style = TraceSpec {placing = InCell, style = style, sources = from, marginalOf = Just dim, legendGroups = True}
        points = [FromColumn along, FromColumn ColHoverName, FromHoverData]
        -- The first colour of the scale, if there are no categories'.
        uncolored :: (ExpressTrace t) => Trace t -> Trace t
        uncolored
          | FromColumn ColColor `elem` sources || not (st.has (option @"color")) = maybe id (categoryColor ColorMarkers 0) (listToMaybe st.continuousScale)
          | otherwise = id
        -- One bin with all the values.
        oneBin :: (Attr "start" a Value, Attr "end" a Value, Attr "size" a Value) => a -> a
        oneBin = case mapMaybe toDouble (maybe [] (`col` st.table.rows) (snd (direct across) st.o)) of
          [] -> id
          vs ->
            let lo = minimum vs
                hi = maximum vs
                spanV = if hi - lo == 0 then 1 else hi - lo
                pad = spanV * 0.001
             in (#start ?~ num (lo - pad)) . (#end ?~ num (hi + pad)) . (#size ?~ num (spanV + 2 * pad))
    histfunc = join st.histfuncArg

-- | plotly.py's @make_trendline_spec@, with WebGL if the points are, and
-- a colour unless the options give one.
trendlineSpec :: St -> Bool -> Maybe Color -> TraceSpec 'SubplotXY
trendlineSpec st webgl color
  | webgl = lineTrace @'Scattergl
  | otherwise = lineTrace @'Scatter
  where
    lineTrace :: forall t. (ExpressTrace t, KindMatches t 'SubplotXY, Attr "mode" (Trace t) (Flags Mode ModeExtra)) => TraceSpec 'SubplotXY
    lineTrace =
      TraceSpec
        { placing = InCell @t,
          style = (#mode ?~ Flags (ModeLines :| [])) . maybe id (categoryColor ColorLines 0) (st.o.trendlineColorOverride <|> color),
          sources = [FromTrendline],
          marginalOf = Nothing,
          legendGroups = True
        }

-- | plotly.py's @get_groups_and_orders@: the groups of rows, keyed by
-- their value of each grouping column ('Nothing' for none), in order; and
-- the order of each column's categories.
groupsAndOrders :: St -> [Maybe Text] -> ([([Value], [Row])], [(Text, [Value])])
groupsAndOrders st grouper = (groups, orders)
  where
    rs = st.table.rows
    orders = List.foldl' addOrder st.o.categoryOrders (catMaybes grouper)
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
-- key ('setKey') keeps its place.
type Ordered = [(Text, Text)]

-- | A trace, and where its type goes.
data Built k = forall t. Built (Placing t k) (Trace t)

-- | Sets what a category is mapped to on a trace, given the number of its
-- rows.
newtype Styling = Styling (forall t. (ExpressTrace t) => Int -> Value -> Trace t -> Trace t)

-- | What a grouping column's categories set.
stylingOf :: St -> Orders -> Grouping -> Styling
stylingOf st orders g = case g.maps of
  ColorMap target -> let a = colorsOf st orders g.by in Styling (\n v -> maybe id (categoryColor target n) (assigned a v))
  DashMap -> let a = assign orders g.by st.o.lineDashMap st.dashSeq in Styling (\_ v -> maybe id categoryDash (assigned a v))
  SymbolMap -> let a = assign orders g.by st.o.symbolMap st.symbolSeq in Styling (\_ v -> maybe id categorySymbol (assigned a v))
  PatternMap -> let a = assign orders g.by st.o.patternShapeMap st.patternSeq in Styling (\_ v -> maybe id categoryPattern (assigned a v))
  _ -> Styling (\_ _ -> id)

-- | Each group's traces, with their rows and columns (row 1 at the top),
-- the labels of the group that name its traces, and its animation frame.
buildTraces :: St -> (St -> [Row] -> [Row]) -> Orders -> Maybe LayoutBarmode -> [TraceSpec k] -> [Grouping] -> [([Value], [Row])] -> Double -> [([(Built k, (Int, Int))], Ordered, Value)]
buildTraces st groupData orders barmode specs groupings groups sizeref = reverse (snd (List.foldl' step (Map.empty, []) groups))
  where
    stylings = map (stylingOf st orders) groupings
    step (seenBy, acc) (groupName, grp) =
      let -- Each grouping's category.
          grouped = zip groupings groupName
          labelsOf gs = List.foldl' (flip (uncurry setKey)) [] [(label st c, pyStr v) | (g, v) <- gs, Just c <- [g.by]]
          mappingLabels = labelsOf grouped
          traceNameLabels = labelsOf (filter (inTraceName . (.maps) . fst) grouped)
          traceName = T.intercalate ", " (map snd traceNameLabels)
          frameName = fromMaybe "" (listToMaybe [v | (g, v) <- grouped, g.maps == AnimationFrames, isJust g.by])
          seen = Map.findWithDefault Set.empty (pyStr frameName) seenBy
          grp' = groupData st grp
          oneTrace i TraceSpec {placing, style, sources, marginalOf, legendGroups} =
            let shown = traceName /= "" && i == (0 :: Int) && traceName `Set.notMember` seen
                styled =
                  List.foldl'
                    (\t (Styling f, v) -> f (length grp) v t)
                    ( namedTrace traceName
                        & (if legendGroups then legendGroup traceName shown else id)
                        & (if maybe True (== LayoutBarmodeGroup) barmode then offsetGroup traceName else id)
                    )
                    (zip stylings groupName)
             in (\t -> (Built placing t, cellOf marginalOf grouped)) <$> fromRows st sources grp' mappingLabels sizeref (style styled)
          seenBy' = Map.insert (pyStr frameName) (Set.insert traceName seen) seenBy
       in (seenBy', (catMaybes (zipWith oneTrace [0 ..] specs), traceNameLabels, frameName) : acc)
    inTraceName = (`notElem` [AnimationFrames, FacetRow, FacetCol, LineGroup])
    -- The row and column of a trace: its facet's, or beside or below the
    -- marginal plots.
    cellOf marginalOf grouped = (fromMaybe marginalRow (facetRow <|> (fst =<< wrapped)), maybe marginalCol snd wrapped)
      where
        facetRow = index FacetRow
        wrapped = (\c -> if st.o.facetColWrap > 0 then (Just (1 + (c - 1) `div` st.o.facetColWrap), 1 + (c - 1) `mod` st.o.facetColWrap) else (Nothing, c)) <$> index FacetCol
        index which = listToMaybe [i + 1 | (g, v) <- grouped, g.maps == which, isJust g.by, Just i <- [elemIndex v =<< orderOf orders g.by]]
        marginalRow = if isJust st.o.marginalX && marginalOf /= Just X then 2 else 1
        marginalCol = if marginalOf == Just Y then 2 else 1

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

-- | A trace while its columns are set, with what its hover labels show.
data Filling t = Filling
  { filled :: Trace t,
    -- | Each label, and the template of its value.
    hover :: Ordered,
    -- | What is above them.
    header :: Text,
    -- | The columns in @customdata@.
    custom :: [Text]
  }

-- | A trace with the attributes that come from its rows, and its hover
-- template, as plotly.py's @make_trace_kwargs@ sets them. 'Nothing' for a
-- trendline that could not be fitted, which is left out (where plotly.py
-- raises an error).
fromRows :: forall t. (ExpressTrace t) => St -> [Source] -> [Row] -> Ordered -> Double -> Trace t -> Maybe (Trace t)
fromRows st sources grp mappingLabels sizeref trace0 = finish <$> foldM step (Filling trace0 mappingLabels "" st.o.customData) sources
  where
    finish f = f.filled & hoverTemplate (f.header <> T.intercalate "<br>" [k <> "=" <> v | (k, v) <- f.hover] <> "<extra></extra>")
    values c = dataArray (col c grp)
    rowsOf cs = dataArray [[cell c r | c <- cs] | r <- grp]
    setting :: (Trace t -> Trace t) -> Filling t -> Filling t
    setting g f = f {filled = g f.filled}
    -- A label, and the variable that has its value.
    hovering l v f = f {hover = setKey l ("%{" <> v <> "}") f.hover}
    step :: Filling t -> Source -> Maybe (Filling t)
    step f = \case
      FromDimensions ->
        let dims = [(label st c, values c) | c <- st.table.columns, c `elem` st.o.dimensions, dimensionKind @t (kindIn st.table c)]
         in Just (setting (dimensionColumns dims) f {hover = List.foldl' (flip (uncurry setKey)) f.hover (dimensionHover @t)})
      FromCustomData
        | null st.o.customData -> Just f
        | otherwise -> Just (setting (customData (rowsOf st.o.customData)) f)
      FromHoverData
        | null st.o.hoverData || not (null (counted @t)) -> Just f
        | otherwise ->
            let shown = filter (`notElem` catMaybes [st.o.x, st.o.y, st.o.z, st.o.base]) st.o.hoverData
                add g c = case elemIndex c g.custom of
                  Just i -> hovering (label st c) ("customdata[" <> tshow i <> "]") g
                  Nothing -> hovering (label st c) ("customdata[" <> tshow (length g.custom) <> "]") g {custom = g.custom <> [c]}
                f' = List.foldl' add f {custom = nub f.custom} shown
             in Just (if null f'.custom then f' else setting (customData (rowsOf f'.custom)) f')
      FromTrendline -> trend f
      FromCounts
        | isNothing st.o.z -> Just (hovering "count" (if FromColumn ColX `elem` sources then "y" else "x") f)
        | otherwise -> Just f
      FromWeights d -> Just (maybe f (fromColumn ColZ d f) st.o.z)
      FromColumn ColColor -> Just (maybe f (fromColor f) st.o.color)
      FromColumn d -> Just $ case snd (direct d) st.o of
        Just c -> fromColumn d d f c
        Nothing
          | d `elem` counted @t, Just l <- decoratedLabel st d -> hovering l (variable d) f
          | otherwise -> f
    labelOf d c = fromMaybe c (decoratedLabel st d)
    -- An option's column as the attribute of another, or the same, option.
    fromColumn d as f c
      | ColSize <- as = case markerSizes of
          Just sizes -> f & setting (sizes (values c) sizeref) & hovering l "marker.size"
          Nothing -> f
      | isNothing (lookup as (dataColumns @t)) = f
      | otherwise = f & setting (setColumn as (values c)) & shown
      where
        l = labelOf d c
        shown = case as of
          ColHoverName -> \g -> if T.null g.header then g {header = "<b>%{hovertext}</b><br><br>"} else g
          ColLocations -> hovering l "location"
          ColValues -> orNamed "values" "value"
          ColParents -> orNamed "parents" "parent"
          ColIds -> orNamed "ids" "id"
          ColNames -> orNamed "names" "label"
          _
            | as `elem` [ColAnimationGroup, ColErrorX, ColErrorXMinus, ColErrorY, ColErrorYMinus, ColErrorZ, ColErrorZMinus] -> id
            | otherwise -> hovering l (variable as)
        orNamed plural v = hovering (if l == plural then v else l) v
    fromColor f c = case (sectorColors, colorScale) of
      (Just sectors, _) | not st.colorIsContinuous -> setting (sectors (categoryColors c)) f
      (_, Just ColorScale {variable = v, colors = DataLens l, axis}) ->
        f & setting ((l ?~ values c) . (axis ?~ "coloraxis")) & hovering (labelOf ColColor c) v
      _ -> f
    categoryColors c = reverse (snd (List.foldl' pick (st.o.colorDiscreteMap, []) (col c grp)))
      where
        pick (m, acc) v = case lookup v m <|> cycleAt (length m) st.discreteSeq of
          Just colr -> (if isJust (lookup v m) then m else m <> [(v, colr)], colr : acc)
          Nothing -> (m, acc)
    -- The hover variable of an option's column that has the option's name.
    variable = \case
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
      d -> tshow d
    trend f = do
      tl <- st.o.trendline
      xc <- st.o.x
      yc <- st.o.y
      -- Numbers by value, and dates and times by their instant (as pandas
      -- sorts them, whatever their zones) as seconds since 1970, as
      -- plotly.py fits them. Categories have no trendline, where plotly.py
      -- raises.
      guard (continuous st.table yc)
      (isTime, xOf) <- case kindIn st.table xc of
        Numeric -> Just (False, toDouble)
        Temporal -> Just (True, timeSeconds)
        Categorical -> Nothing
      guard (length [() | r <- grp, cell xc r /= Null, cell yc r /= Null] > 1)
      -- Each row's x, and its value to fit by, read once.
      let keyed = [(r, v, xOf v) | r <- grp, let v = cell xc r]
      -- A column marked numeric or temporal whose values aren't.
      guard (and [isJust k | (_, v, k) <- keyed, v /= Null])
      -- Nulls last, in their order.
      let sorted = sortOn (\(_, _, k) -> (isNothing k, k)) keyed
          pts = [(k, toDouble (cell yc r)) | (r, _, k) <- sorted]
      (yOut, header) <- fitTrendline tl isTime xc yc pts
      Just
        ( f {header = header}
            & setting (setColumn ColX (dataArray [v | ((_, v, _), (Just _, Just _)) <- zip sorted pts]) . setColumn ColY (dataArray (map (maybe Null num) yOut)))
            & hovering (label st xc) "x"
            & \g -> g {hover = setKey (label st yc) "%{y} <b>(trend)</b>" g.hover}
        )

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
    (heights, vSpacing)
      | xy, Just m <- o.marginalX = (replicate (nRows - 1) (mainSize m) <> [1 - mainSize m], 0.01)
      | wrap > 0 = (replicate nRows 1, fromMaybe 0.07 o.facetRowSpacing)
      | otherwise = (replicate nRows 1, fromMaybe 0.03 o.facetRowSpacing)
    (widths, hSpacing)
      | xy, Just m <- o.marginalY = (replicate (nCols - 1) (mainSize m) <> [1 - mainSize m], 0.005)
      | otherwise = (replicate nCols 1, fromMaybe 0.02 o.facetColSpacing)
    padded = colLabels <> replicate (nRows * nCols - length colLabels) ""
    wrapLabels = [padded !! ((nRows - 1 - i) * nCols + j) | i <- [0 .. nRows - 1], j <- [0 .. nCols - 1]]

-- | The play and stop buttons and the slider of an animation, as
-- plotly.py's @configure_animation_controls@ makes them.
animationControls :: Maybe Text -> Bool -> [Value] -> Figure 'NoGrid -> Figure 'NoGrid
animationControls frameLabel redraw frameNames = case frameLabel of
  Just l | length frameNames > 1 -> #layout %~ (#updatemenus .~ Seq.singleton buttons) . (#sliders .~ Seq.singleton (slider l))
  _ -> id
  where
    buttons :: Updatemenu
    buttons =
      emptyObj
        & #buttons .~ Seq.fromList [button "&#9654;" Null 500, button "&#9724;" (toJSON [Null]) 0]
        & #direction ?~ UpdatemenuDirectionLeft
        & #pad %~ (#r ?~ 10) . (#t ?~ 70)
        & #showactive ?~ False
        & #type ?~ UpdatemenuTypeButtons
        & #x ?~ 0.1
        & #xanchor ?~ AnnotationXanchorRight
        & #y ?~ 0
        & #yanchor ?~ AnnotationYanchorTop
    button :: Text -> Value -> Double -> Button
    button l frames d = emptyObj & #args ?~ [frames, toJSON (animation d)] & #label ?~ l & #method ?~ MethodAnimate
    slider :: Text -> Slider
    slider l =
      emptyObj
        & #active ?~ 0
        & #yanchor ?~ AnnotationYanchorTop
        & #xanchor ?~ AnnotationXanchorLeft
        & #currentvalue % #prefix ?~ l <> "="
        & #pad %~ (#b ?~ 10) . (#t ?~ 60)
        & #len ?~ 0.9
        & #x ?~ 0.1
        & #y ?~ 0
        & #steps .~ Seq.fromList (map (sliderStep . pyStr) frameNames)
    sliderStep :: Text -> SliderStep
    sliderStep n = emptyObj & #args ?~ [toJSON [n], toJSON (animation 0)] & #label ?~ n & #method ?~ MethodAnimate
    animation :: Double -> Animation
    animation d =
      emptyObj
        & #frame %~ (#duration ?~ d) . (#redraw ?~ redraw)
        & #mode ?~ AnimationModeImmediate
        & #fromcurrent ?~ True
        & #transition %~ (#duration ?~ d) . (#easing ?~ EasingLinear)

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
imshowOf slices (Px opts _)
  | isHeatmap = figureOf heatmaps
  | otherwise = figureOf rasters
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
    imageCoords :: Trace 'Image -> Trace 'Image
    imageCoords = (#x0 .~ (num . fst <$> ox)) . (#dx .~ (snd <$> ox)) . (#y0 .~ (num . fst <$> oy)) . (#dy .~ (snd <$> oy))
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
    heatmaps :: [Trace 'Heatmap]
    heatmaps =
      [ newTrace
          & #x .~ (dataArray . (`coords` width) <$> opts.x)
          & #y .~ (dataArray . (`coords` height) <$> opts.y)
          & #z ?~ dataArray (map (map pixelJson) img)
          & #coloraxis ?~ "coloraxis"
          & #name ?~ tshow (positionOf k)
          & #texttemplate .~ (textTemplate "z" <$> opts.textAuto)
      | (k, img) <- images
      ]
    rasters :: [Trace 'Image]
    rasters
      | binary =
          [ newTrace
              & #source ?~ pngDataUri opts.binaryCompressionLevel pngColor width (rowsOf img)
              & #name ?~ tshow (positionOf k)
              & imageCoords
          | (k, img) <- images
          ]
      | otherwise =
          [ newTrace
              & #z ?~ dataArray (map (map pixelJson) img)
              & (if rescale then (#zmin .~ (channelBounds 0 <$> zmin)) . (#zmax .~ (channelBounds 255 <$> zmax)) else id)
              & #colormodel ?~ (if channels == 3 then ColormodelRgb else ColormodelRgba256)
              & imageCoords
          | (_, img) <- images
          ]
    channelBounds alpha z = (z, z, z, alpha)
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
    layout :: Layout -> Layout
    layout =
      sizeAndTitle tmpl opts
        . if isHeatmap
          then
            (#yaxis % #autorange ?~ (if opts.origin == OriginLower then AutorangeTrue else AutorangeReversed))
              . ( if opts.aspect == AspectEqual
                    then (#xaxis %~ (#scaleanchor ?~ ScaleAnchor (YAxisId (AxisId 1))) . (#constrain ?~ ConstrainDomain)) . (#yaxis % #constrain ?~ ConstrainDomain)
                    else id
                )
              . colorAxis (continuousScaleFor tmpl opts) (zmin, zmax) opts
              . (if T.null colorLabel then id else #coloraxis % #colorbar % #title % #text ?~ colorLabel)
          else
            (if opts.origin == OriginLower || reversedAxis oy then #yaxis % #autorange ?~ AutorangeTrue else id)
              . (if reversedAxis ox then #xaxis % #autorange ?~ AutorangeReversed else id)
    -- The grid, as plotly.py's @init_figure@ makes it.
    facetLabels c vs = [nameOf col' <> "=" <> pyStr v | Just col' <- [c], v <- vs]
    gridOpts = (mapColumns id id marginalKind opts) {facetColWrap = wrap}
    nonEmptyLabel = mfilter (not . T.null)
    figureOf :: forall t. (KindMatches t 'SubplotXY, Attr "hovertemplate" (Trace t) (ArrayOk Text)) => [Trace t] -> Figure 'NoGrid
    figureOf traces =
      withUniformSubplots @XY nRows nCols (gridOptions gridOpts SubplotXY nRows nCols (facetLabels facetColC colVals) (facetLabels facetRowC rowVals)) $ \grid cells ->
        let -- From the top left.
            place (c, t) = someTrace (placeIn c grid (t & #hovertemplate ?~ One hovertemplate))
            inOrder = Map.fromList (zip [0 ..] (concat (reverse cells)))
         in grid
              & #data .~ Seq.fromList [place (c, t) | (i, t) <- shown, Just c <- [Map.lookup i inOrder]]
              & #layout % #annotations % traversed %~ (#font .~ emptyObj)
              & #layout %~ layout . (#template .~ opts.template)
              & #frames .~ Seq.fromList frames
              & updateXOf cells (\r _ -> r == 1) (maybe id (#title % #text ?~) (nonEmptyLabel xLabel))
              & updateYOf cells (\_ c -> c == 1) (maybe id (#title % #text ?~) (nonEmptyLabel yLabel))
              & forgetGrid
              & animationControls (nameOf <$> animC) True (map (String . pyStr) animVals)
      where
        -- The first frame's traces, or for an unfaceted stack its first
        -- image's.
        keyed = zip (map fst images) traces
        shown = [(facetOf k, t) | (k, t) <- keyed, frameOf k == 0, faceted || facetOf k == 0]
        frames =
          [ frame (pyStr fr) [someTrace t | (k, t) <- keyed, frameOf k == j] & #layout ?~ layout emptyObj
          | isJust animC,
            (j, fr) <- zip [0 ..] animVals
          ]
