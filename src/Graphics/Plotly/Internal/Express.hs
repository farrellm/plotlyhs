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
import Data.Aeson (ToJSON, Value (..), toJSON)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Builder qualified as B
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Foldable (toList)
import Data.List (elemIndex, nub, sortBy, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Ord (comparing)
import Data.Scientific (FPFormat (..), Scientific, base10Exponent, coefficient, floatingOrInteger, formatScientific, fromFloatDigits, toRealFloat)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (LocalTime (..), UTCTime, ZonedTime, diffLocalTime, fromGregorian, midnight, nominalDiffTimeToSeconds, zonedTimeToUTC)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Data.Word (Word8)
import Graphics.Plotly.Colors (toColorscale)
import Graphics.Plotly.Colors.Qualitative qualified as Qualitative
import Graphics.Plotly.Colors.Sequential qualified as Sequential
import Graphics.Plotly.Enums
import Graphics.Plotly.Figure (frame)
import Graphics.Plotly.Internal.Core
import Graphics.Plotly.Internal.Express.Options
import Graphics.Plotly.Internal.Express.Trendline (finite, fitTrendline)
import Graphics.Plotly.Internal.Png (PngColor (..), pngDataUri)
import Graphics.Plotly.Internal.Subplots (Sharing (..), SubplotOptions (..), placeTrace, subplotOptions, uniformGrid)
import Graphics.Plotly.Layout ()
import Graphics.Plotly.Template.Builtin qualified as Builtin
import Graphics.Plotly.Types (AxisId (..), Color (..), Template (..), subplotIdText)
import Optics.Core

-- * Tables

-- | A row: values by column name. A missing column is null.
type Row = Map Text Value

-- | The data as rows of named columns, and each column's kind. A column
-- without one is a category.
data DataFrame = DataFrame
  { rows :: [Row],
    -- | The columns, in order.
    columns :: [Text],
    kinds :: Map Text ColumnKind
  }

-- | A column's kind.
kindIn :: DataFrame -> Text -> ColumnKind
kindIn t c = Map.findWithDefault Categorical c t.kinds

-- | The data with a column added, of a kind, with a value per row.
addColumn :: Text -> ColumnKind -> [Value] -> DataFrame -> DataFrame
addColumn n k vs t = t {rows = zipWith (Map.insert n) vs t.rows, columns = t.columns <> [n], kinds = Map.insert n k t.kinds}

-- | A column's values.
col :: Text -> [Row] -> [Value]
col c = map (cell c)

cell :: Text -> Row -> Value
cell = Map.findWithDefault Null

-- | The data as a table of the columns the options use, in the order
-- plotly.py adds them to its data frame, and the options naming them;
-- and the names of wide-form data's columns of variables and values.
tableOf :: Opts (Column a) (TimeColumn a) (Marginal c) -> WideCols w (Column a) -> [a] -> (DataFrame, Opts Text Text MarginalKind, Wide)
tableOf o wideCols rs =
  ( DataFrame (map row rs) (map fst used) kinds,
    mapColumns nameOf (.name) marginalKind o,
    Wide form varName valName valueVars
  )
  where
    (form, wides) = wideColumns wideCols
    dataCols = filter ((== RowData) . (.role)) cols
    used = nubOrdOn fst ([(n, f) | (n, _, f) <- timeCols] <> [(c.name, c.value) | c <- dataCols])
    -- A kind set by hand (or by the timeline) wins over one taken from
    -- the type; otherwise the first column of a name is the one used, as
    -- for its values. 'discrete', 'numeric' or 'temporal' on
    -- 'wideVariable' or 'wideValue' wins over the kind the melt gives them.
    firstWins = Map.fromListWith (\_ first -> first)
    kinds =
      firstWins [(nameOf c, k) | c <- cols, c.role /= RowData, Just k <- [c.setKind]]
        `Map.union` dataKinds
        `Map.union` Map.fromList [(varName, Categorical), (valName, wideKind)]
    dataKinds =
      firstWins ([(n, k) | (n, k, _) <- timeCols] <> [(c.name, k) | c <- dataCols, Just k <- [c.setKind]])
        `Map.union` firstWins [(c.name, c.typeKind) | c <- dataCols]
    dataNames = map fst used
    varName = escapeName dataNames "variable"
    valName = escapeName dataNames "value"
    nameOf c = case c.role of
      RowData -> c.name
      WideVariable -> varName
      WideValue -> valName
    -- The wide columns that melt: those no other option uses.
    valueVars = [n | n <- nubOrd (map (.name) wides), n `notElem` [c.name | c <- nonWide, c.role == RowData]]
    -- The melted values have the kind every column that melts has, and
    -- are categories if they differ.
    wideKind = case nub [Map.findWithDefault Categorical n dataKinds | n <- valueVars] of
      [k] -> k
      _ -> Categorical
    row a = Map.fromList [(n, f a) | (n, f) <- used]
    -- A timeline's start, and its end as the milliseconds from the start,
    -- as plotly.py rewrites them.
    timeCols = case (o.xStart, o.xEnd) of
      (Just s, Just e) ->
        [ (s.name, Temporal, toJSON . s.time),
          (e.name, Numeric, \a -> Number (fromFloatDigits (realToFrac (nominalDiffTimeToSeconds (diffLocalTime (e.time a) (s.time a))) * 1000 :: Double)))
        ]
      _ -> []
    cols = nonWide <> wides
    nonWide =
      catMaybes [o.base, o.x, o.y, o.z, o.a, o.b, o.c, o.r, o.theta, o.size, o.hoverName, o.text, o.names, o.values, o.parents, o.ids, o.errorX, o.errorXMinus, o.errorY, o.errorYMinus, o.errorZ, o.errorZMinus, o.lat, o.lon, o.locations, o.animationGroup]
        <> o.dimensions
        <> o.customData
        <> o.hoverData
        <> o.path
        <> catMaybes [o.animationFrame, o.facetRow, o.facetCol, o.lineGroup, o.color, o.symbol, o.lineDash, o.patternShape]

-- | Wide-form data: its form, and its column names: of the variables
-- (the wide columns' names), of their values, and the wide columns that
-- are not used otherwise.
data Wide = Wide
  { form :: Form,
    variable :: Text,
    value :: Text,
    valueVars :: [Text]
  }

-- | A name not among the columns, with underscores before it, as
-- plotly.py's @_escape_col_name@.
escapeName :: [Text] -> Text -> Text
escapeName columns = until (`notElem` columns) ("_" <>)

-- | A value as Python's @str@ writes it: plotly.py's names for groups.
pyStr :: Value -> Text
pyStr = \case
  String s -> s
  Number n -> showNumber n
  Bool b -> if b then "True" else "False"
  Null -> "None"
  v -> T.pack (show v)

showNumber :: Scientific -> Text
showNumber n = case floatingOrInteger n :: Either Double Integer of
  Right i -> T.pack (show i)
  Left _
    | e >= -4 && e < 16 -> T.pack (formatScientific Fixed Nothing n)
    | otherwise -> T.pack (formatScientific Exponent Nothing n)
  where
    e = base10Exponent n + length (show (abs (coefficient n))) - 1

-- | Whether a column is continuous: numbers.
continuous :: DataFrame -> Text -> Bool
continuous t c = kindIn t c == Numeric

-- | The values of a column, without repeats, in the order they appear.
uniques :: Text -> [Row] -> [Value]
uniques c = nubOrd . col c

-- | Values compare as numbers, or else as text.
compareValue :: Value -> Value -> Ordering
compareValue (Number a) (Number b) = compare a b
compareValue (String a) (String b) = compare a b
compareValue (Number _) _ = LT
compareValue _ (Number _) = GT
compareValue a b = compare (pyStr a) (pyStr b)

toDouble :: Value -> Maybe Double
toDouble = \case
  Number n -> Just (toRealFloat n)
  _ -> Nothing

num :: Double -> Value
num = toJSON

-- * Patches

-- | Attributes by dotted path, applied in order; a null unsets one.
type Patch = [(Text, Value)]

-- | Set a key in an association list, in place if it is there already.
setP :: (Eq k) => k -> v -> [(k, v)] -> [(k, v)]
setP k v p
  | any ((== k) . fst) p = [(k', if k' == k then v else v') | (k', v') <- p]
  | otherwise = p <> [(k, v)]

getP :: Text -> Patch -> Maybe Value
getP k p = case lookup k p of
  Just Null -> Nothing
  v -> v

applyPatch :: (IsObject s) => Patch -> s -> s
applyPatch p s = foldl' (\acc (k, v) -> acc & attr k .~ (if v == Null then Nothing else Just v)) s p

-- | An ordered dictionary, as plotly.py's hover labels are kept: setting a
-- key ('setP') keeps its place.
type Ordered = [(Text, Text)]

-- * The state of a chart

-- | Everything plotly.py keeps in its @args@, by the column names.
data St = St
  { o :: Opts Text Text MarginalKind,
    table :: DataFrame,
    chart :: Chart,
    -- | The main trace type.
    trace :: TraceType,
    -- | Whether the chart takes an option, as plotly.py's @"x" in args@.
    has :: Text -> Bool,
    -- | Whether a histogram function is among the options, and which.
    histfuncArg :: Maybe (Maybe Histfunc),
    histnormArg :: Maybe Text,
    -- | The orientation, if the chart takes one; set while inferring.
    orient :: Maybe Orientation,
    colorIsContinuous :: Bool,
    -- | The template plotly.py would use, for defaults.
    tmpl :: Template,
    discreteSeq :: [Value],
    continuousScale :: [Color],
    symbolSeq :: [Value],
    dashSeq :: [Value],
    patternSeq :: [Value],
    wide :: Wide
  }

-- | Whether the chart is a timeline.
timeline :: St -> Bool
timeline st = st.chart == TimelineChart

label :: St -> Text -> Text
label st = optLabel st.o

-- | A column's label: its name, unless @#labels@ renames it.
optLabel :: Opts c t m -> Text -> Text
optLabel o c = fromMaybe c (lookup c o.labels)

-- | A label, with what a histogram does to it, as plotly.py's
-- @get_decorated_label@: @"sum of y"@, @"count"@, ….
decoratedLabel :: St -> Maybe Text -> Text -> Maybe Text
decoratedLabel st c role = case st.histfuncArg of
  Just hf
    | role == "z"
        || (role == "x" && st.orient == Just OrientationH)
        || (role == "y" && st.orient == Just OrientationV) ->
        let f = maybe "count" jsonStr hf
            l1 = if f /= "count" then f <> " of " <> orig else "count"
            l2 = case st.histnormArg of
              Nothing -> l1
              Just hn
                | l1 == "count" -> hn
                | f == "sum" -> case hn of
                    "probability" -> "fraction of " <> l1
                    "percent" -> "percent of " <> l1
                    _ -> hn <> " weighted by " <> orig
                | hn == "probability" -> "fraction of sum of " <> l1
                | hn == "percent" -> "percent of sum of " <> l1
                | otherwise -> hn <> " of " <> l1
            l3 = case (st.has "barnorm", st.o.barnorm) of
              (True, Just bn) -> l2 <> " (normalized as " <> jsonStr bn <> ")"
              _ -> l2
         in Just l3
  _ -> label st <$> c
  where
    orig = maybe "None" (label st) c

-- | An enumeration's value, as text.
jsonStr :: (ToJSON a) => a -> Text
jsonStr a = case toJSON a of
  String t -> t
  v -> pyStr v

-- * Building a chart

-- | A chart of kind @c@ from rows.
chartOf :: forall c a w. (KnownChart c) => [a] -> Px c a w -> Figure 'NoGrid
chartOf rs (Px opts wideCols) = makeFigure (chartVal @c) (chartOptions @c) wide table o
  where
    (table, o, wide) = tableOf opts wideCols rs

-- | The trace type and the patches of trace and layout each chart starts
-- with, as plotly.py's functions pass them to @make_figure@.
chartBase :: Chart -> Opts Text Text MarginalKind -> (TraceType, Patch, Patch)
chartBase c o = case c of
  ScatterChart -> (Scatter, [], [])
  LineChart -> (Scatter, [], [])
  EcdfChart -> (Scatter, [], [])
  AreaChart -> (Scatter, [("stackgroup", "1"), ("mode", "lines"), ("groupnorm", opt o.groupnorm)], [])
  BarChart -> (Bar, [("textposition", "auto")], [("barmode", toJSON o.barmode)])
  TimelineChart -> (Bar, [("textposition", "auto"), ("orientation", "h")], [("barmode", "overlay")])
  HistogramChart ->
    ( Histogram,
      [("histnorm", opt o.histnorm), ("histfunc", opt o.histfunc), ("cumulative.enabled", if o.cumulative then Bool True else Null)],
      [("barmode", toJSON o.barmode), ("barnorm", opt o.barnorm)]
    )
  ViolinChart ->
    ( Violin,
      [("points", opt o.points), ("box.visible", Bool o.box), ("scalegroup", "True"), ("x0", " "), ("y0", " ")],
      [("violinmode", opt o.violinmode)]
    )
  BoxChart ->
    ( Box,
      [("boxpoints", opt o.points), ("notched", Bool o.notched), ("x0", " "), ("y0", " ")],
      [("boxmode", opt o.boxmode)]
    )
  StripChart ->
    ( Box,
      [ ("boxpoints", "all"),
        ("pointpos", num 0),
        ("hoveron", "points"),
        ("fillcolor", "rgba(255,255,255,0)"),
        ("line.color", "rgba(255,255,255,0)"),
        ("x0", " "),
        ("y0", " ")
      ],
      [("boxmode", opt o.stripmode)]
    )
  DensityHeatmapChart -> (Histogram2d, histogram2d, [])
  DensityContourChart -> (Histogram2dcontour, ("contours.coloring", "none") : histogram2d, [])
  Scatter3dChart -> (Scatter3d, [], [])
  ScatterPolarChart -> (Scatterpolar, [], [])
  ParallelCoordinatesChart -> (Parcoords, [], [])
  PieChart -> (Pie, [("showlegend", Bool (isJust o.names)), ("hole", opt o.hole)], colorway "piecolorway")
  FunnelChart -> (Funnel, [], [])
  SunburstChart -> (Sunburst, hierarchy, colorway "sunburstcolorway")
  TreemapChart -> (Treemap, hierarchy, colorway "treemapcolorway")
  ScatterMapChart -> (Scattermap, [], [])
  LineMapChart -> (Scattermap, [], [])
  ChoroplethMapChart -> (Choroplethmap, [], [])
  DensityMapChart -> (Densitymap, [("radius", opt o.radius)], [])
  ScatterGeoChart -> (Scattergeo, [("locationmode", opt o.locationmode)], [])
  LineGeoChart -> (Scattergeo, [("locationmode", opt o.locationmode)], [])
  ChoroplethChart -> (Choropleth, [("locationmode", opt o.locationmode)], [])
  FunnelAreaChart -> (Funnelarea, [("showlegend", Bool (isJust o.names))], colorway "funnelareacolorway")
  IcicleChart -> (Icicle, hierarchy, colorway "iciclecolorway")
  Line3dChart -> (Scatter3d, [], [])
  LinePolarChart -> (Scatterpolar, [], [])
  BarPolarChart -> (Barpolar, [], [("barnorm", opt o.barnorm), ("barmode", toJSON o.barmode)])
  ScatterTernaryChart -> (Scatterternary, [], [])
  LineTernaryChart -> (Scatterternary, [], [])
  ScatterMatrixChart -> (Splom, [], [("dragmode", "select")])
  ParallelCategoriesChart -> (Parcats, [], [])
  ImshowChart -> (Heatmap, [], [])
  ImshowStackChart -> (Heatmap, [], [])
  where
    opt :: (ToJSON b) => Maybe b -> Value
    opt = maybe Null toJSON
    histogram2d =
      [ ("histfunc", opt o.histfunc),
        ("histnorm", opt o.histnorm),
        ("nbinsx", opt o.nbinsx),
        ("nbinsy", opt o.nbinsy),
        ("xbingroup", "x"),
        ("ybingroup", "y")
      ]
    colorway k = [(k, toJSON cs) | Just cs <- [o.colorDiscreteSequence]]
    hierarchy =
      [ ("branchvalues", maybe (if null o.path then Null else "total") toJSON o.branchvalues),
        ("maxdepth", opt o.maxdepth)
      ]

-- | A figure for a chart, as plotly.py's @make_figure@ makes it.
makeFigure :: Chart -> [Text] -> Wide -> DataFrame -> Opts Text Text MarginalKind -> Figure 'NoGrid
makeFigure chart options wide table0 o0 = finish
  where
    (trace0, tracePatch0, layoutPatch0) = chartBase chart o0
    st0 = applyDefaults (initialState chart options trace0 wide table0 o0)
    st1 = buildFrame st0
    st2 = case chart of
      _ | chart `elem` [SunburstChart, TreemapChart, IcicleChart] && not (null st1.o.path) -> hierarchyFrame st1
      _ -> st1
    (st3, tracePatch1) = case chart of
      PieChart -> pieOrder st2 tracePatch0
      _ -> (st2, tracePatch0)
    layoutPatch1
      | HistogramKind `elem` catMaybes [st3.o.marginalX, st3.o.marginalY] = setP "barmode" "overlay" layoutPatch0
      | otherwise = layoutPatch0
    Inferred st specs groupedMappings sizeref showColorbar layoutPatch2 = inferConfig st3 tracePatch1 layoutPatch1
    grouper = case [m.grouper | m <- groupedMappings] of
      [] -> [Nothing]
      gs -> gs
    (groups, orders) = groupsAndOrders st grouper
    -- The mappings, with a value for each category.
    mappings = map (fillMapping orders) groupedMappings
    facetLabels which = case [m | m <- mappings, m.facet == Just which] of
      m : _ | Just g <- m.grouper, Just vs <- lookup g orders -> [label st g <> "=" <> pyStr v | v <- vs]
      _ -> []
    colLabels = facetLabels FacetCol
    rowLabels = facetLabels FacetRow
    nCols0 = if null colLabels then 1 else length colLabels
    nRows0 = if null rowLabels then 1 else length rowLabels
    wrap = st.o.facetColWrap
    -- Each group's traces, with their row and column.
    built = buildTraces st (getP "barmode" layoutPatch2) specs mappings groups sizeref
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
    coloraxis
      | showColorbar =
          let colorvar = if trace0 `elem` [Histogram2d, Densitymap] then st.o.z else st.o.color
              role = if trace0 `elem` [Histogram2d, Densitymap] then "z" else "color"
           in colorAxisPatch st.continuousScale (fst <$> st.o.rangeColor, snd <$> st.o.rangeColor) st.o
                <> [("coloraxis.colorbar.title.text", maybe Null String (decoratedLabel st colorvar role))]
      | otherwise = []
    layoutPatch3 =
      layoutPatch2
        <> coloraxis
        <> sizeAndTitlePatch st.tmpl st.o
        <> [("legend.tracegroupgap", num 0)]
        <> [("legend.title.text", String (T.intercalate ", " (map fst traceNameLabels))) | not (null traceNameLabels)]
        <> [ ("legend.itemsizing", "constant")
           | st.has "size",
             isJust st.o.size,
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
        | st.has "trendline",
          isJust st.o.trendline,
          st.o.trendlineScope == TrendlineOverall ->
            let spec0 = trendlineSpec st main.constructor
                lineColor = case [m | m <- mappings, m.variable == "color", not (null m.sequence_)] of
                  m : _ | isNothing st.o.trendlineColorOverride -> [("line.color", cycleAt (length m.valMap) m.sequence_)]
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
        & #layout %~ applyPatch layoutPatch3
        & #layout % #template .~ st.o.template
        & #frames .~ Seq.fromList frames
    finish = animationControls (if st.has "animationFrame" then label st <$> st.o.animationFrame else Nothing) (trace0 /= Scatter) (map fst frameGroups) (configureAxes st orders (gridInfo laidOut) (forgetGrid laidOut))

-- | The state before any options are filled in.
initialState :: Chart -> [Text] -> TraceType -> Wide -> DataFrame -> Opts Text Text MarginalKind -> St
initialState chart options trace wide table o =
  St
    { o = o,
      table = table,
      chart = chart,
      trace = trace,
      has = (`Set.member` Set.fromList (options <> argumentOptions)),
      histfuncArg = if "histfunc" `elem` options then Just o.histfunc else Nothing,
      histnormArg = if "histnorm" `elem` options then jsonStr <$> o.histnorm else Nothing,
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
  where
    -- Options the builder takes as arguments, not from 'Opts'.
    argumentOptions
      | chart `elem` [ScatterMatrixChart, ParallelCoordinatesChart, ParallelCategoriesChart] = ["dimensions"]
      | otherwise = []

-- | A value in a template, by its path.
templateAt :: Template -> [Text] -> Maybe Value
templateAt (Template t) = go (Object t)
  where
    go v [] = if v == Null then Nothing else Just v
    go (Object m) (k : ks) = KM.lookup (Key.fromText k) m >>= (`go` ks)
    go _ _ = Nothing

-- | The template's traces of a type.
templateTraces :: Template -> Text -> [Value]
templateTraces t ty = case templateAt t ["data", ty] of
  Just (Array vs) -> toList vs
  _ -> []

valueAt :: Value -> [Text] -> Maybe Value
valueAt v ks = templateAt (Template (KM.singleton "v" v)) ("v" : ks)

-- | Colours, symbols and dashes from the options, or else the template, or
-- else plotly.py's fallbacks, as its @apply_default_cascade@ chooses them.
-- An empty sequence counts as none.
applyDefaults :: St -> St
applyDefaults st =
  st
    { continuousScale = continuousScaleFor st.tmpl st.o,
      discreteSeq =
        fromMaybe (map toJSON Qualitative.d3) $
          (nonEmpty . map toJSON =<< st.o.colorDiscreteSequence)
            <|> nonEmpty (mapMaybe (`valueAt` ["marker", "color"]) (templateTraces st.tmpl (traceTypeName st.trace)))
            <|> (case templateAt st.tmpl ["layout", "colorway"] of Just (Array cs) -> nonEmpty (toList cs); _ -> Nothing),
      symbolSeq =
        fromMaybe ["circle", "diamond", "square", "x", "cross"] $
          (nonEmpty . map toJSON =<< st.o.symbolSequence) <|> nonEmpty (mapMaybe (`valueAt` ["marker", "symbol"]) (templateTraces st.tmpl "scatter")),
      dashSeq =
        fromMaybe ["solid", "dot", "dash", "longdash", "dashdot", "longdashdot"] $
          (nonEmpty . map toJSON =<< st.o.lineDashSequence) <|> nonEmpty (mapMaybe (`valueAt` ["line", "dash"]) (templateTraces st.tmpl "scatter")),
      patternSeq =
        fromMaybe ["", "/", "\\", "x", "+", "."] $
          (nonEmpty . map toJSON =<< st.o.patternShapeSequence) <|> nonEmpty (mapMaybe (`valueAt` ["marker", "pattern", "shape"]) (templateTraces st.tmpl "bar"))
    }
  where
    nonEmpty xs = if null xs then Nothing else Just xs

-- | The continuous colour scale: the option's, or the template's, or
-- viridis.
continuousScaleFor :: Template -> Opts c t m -> [Color]
continuousScaleFor tmpl o = case (o.colorContinuousScale, sequentialStops tmpl) of
  (Just cs, _) -> cs
  (Nothing, []) -> Sequential.viridis
  (Nothing, cs) -> cs

-- | The colour axis's scale and range.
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

-- | A text template of a value, as @#textAuto@ asks.
textTemplate :: Text -> TextAuto -> Text
textTemplate letter ta = "%{" <> letter <> (case ta of TextAuto -> ""; TextFormat f -> ":" <> f) <> "}"

-- | The colours of the template's sequential colour scale.
sequentialStops :: Template -> [Color]
sequentialStops t = case templateAt t ["layout", "colorscale", "sequential"] of
  Just (Array stops) -> [ColorString c | Array s <- toList stops, String c <- drop 1 (toList s)]
  _ -> []

-- * Preparing the data

-- | What plotly.py's @build_dataframe@ does beyond collecting columns: a
-- missing x or y becomes the row number or a count, wide-form data is
-- melted, and a timeline's columns become a bar's base and length.
buildFrame :: St -> St
buildFrame st
  | timeline st =
      st {o = st.o {x = st.o.xEnd, base = st.o.xStart}, has = \k -> k `elem` ["x", "base"] || st.has k}
  | otherwise = ecdfStep (melt (crossAxis st))
  where
    ecdfStep s
      | hist1d s && s.trace == Scatter = ecdfFrame s
      | otherwise = s

-- | Whether the chart bins or accumulates one column: a histogram or ECDF.
hist1d :: St -> Bool
hist1d st = st.trace == Histogram || st.chart == EcdfChart

-- | The axis missing when the other has a column or wide-form columns:
-- the row number, or for bars of a column of categories a count.
crossAxis :: St -> St
crossAxis st
  | not indexable || hasX == hasY = st
  | st.trace == Bar && maybe False (not . continuous st.table) other = setAx count (addConstant count st)
  | otherwise =
      let s = setAx idx (addIndex idx st)
       in s {o = s.o {orientation = st.o.orientation <|> Just (if hasX then OrientationH else OrientationV)}}
  where
    indexable = st.trace `elem` [Scatter, Bar, Funnel, Histogram2d, Histogram2dcontour] && not (hist1d st)
    hasX = isJust st.o.x || st.wide.form == WideX
    hasY = isJust st.o.y || st.wide.form == WideY
    other = if hasX then st.o.x else st.o.y
    setAx n s = if hasX then s {o = s.o {y = Just n}} else s {o = s.o {x = Just n}}
    idx = freshName st "index"
    count = freshName st "count"

-- | An ECDF of one column counts its rows; of two, sums the other.
ecdfFrame :: St -> St
ecdfFrame st = case (st.o.x, st.o.y) of
  (Just _, Just _) -> st {histfuncArg = Just (Just HistfuncSum)}
  (Nothing, _) ->
    let s = addConstant count st
     in s {histfuncArg = Just Nothing, o = s.o {orientation = Just OrientationH, x = Just count}}
  (_, Nothing) ->
    let s = addConstant count st
     in s {histfuncArg = Just Nothing, o = s.o {orientation = Just OrientationV, y = Just count}}
  where
    count = freshName st "count"

-- | A name for a new column, taken by neither a column nor wide-form
-- data's columns of variables and values.
freshName :: St -> Text -> Text
freshName st = escapeName (st.wide.variable : st.wide.value : st.table.columns)

-- | Wide-form data made long, as plotly.py's @build_dataframe@ melts it:
-- a row per row and wide column, with the column's name and value, and
-- x and y set to them and to the other axis.
melt :: St -> St
melt st
  | st.wide.form == Long = st
  | otherwise = assign
  where
    isY = st.wide.form == WideY
    -- The other axis: its column, or the row numbers 'crossAxis' added.
    cross = if isY then st.o.x else st.o.y
    orientV
      | hist1d st = not isY
      | otherwise = isY
    count = freshName st "count"
    var = st.wide.variable
    val = st.wide.value
    valueVars = st.wide.valueVars
    idVars = filter (`notElem` valueVars) st.table.columns
    -- Each row without its wide columns, shared by its melted rows.
    idRows = [(r, Map.withoutKeys r (Set.fromList valueVars)) | r <- st.table.rows]
    melted =
      st
        { table =
            st.table
              { rows = [Map.insert var (String v) (Map.insert val (cell v r) ids) | v <- valueVars, (r, ids) <- idRows],
                columns = idVars <> [var, val]
              }
        }
    -- x and y, by orientation: the first along, the second across.
    setXY along across s = if orientV then s {o = s.o {x = along, y = across}} else s {o = s.o {y = along, x = across}}
    withColor s = s {o = s.o {color = s.o.color <|> Just var}}
    assign
      | hist1d st = withColor (setXY (Just val) cross melted)
      | st.trace `elem` [Scatter, Funnel, Histogram2d, Histogram2dcontour] =
          let s = setXY cross (Just val) melted
              s' = if st.trace /= Histogram2d then withColor s else s
           in if st.has "lineGroup" then s' {o = s'.o {lineGroup = s'.o.lineGroup <|> Just var}} else s'
      | st.trace == Bar =
          if continuous melted.table val
            then withColor (setXY cross (Just val) melted)
            else withColor (setXY (Just val) (Just count) (addConstant count melted))
      | otherwise = setXY (cross <|> Just var) (Just val) melted

-- | A column of 1s, named @n@.
addConstant :: Text -> St -> St
addConstant n st = st {table = addColumn n Numeric (repeat (toJSON (1 :: Int))) st.table}

-- | A column of row numbers, from 0.
addIndex :: Text -> St -> St
addIndex n st = st {table = addColumn n Numeric (map toJSON [0 :: Int ..]) st.table}

-- | Rows sorted by the order of their names, as plotly.py's
-- @process_dataframe_pie@ sorts them when the names have an order.
pieOrder :: St -> Patch -> (St, Patch)
pieOrder st patch = case st.o.names of
  Just n
    | Just orderIn <- lookup n st.o.categoryOrders,
      not (null orderIn) ->
        let us = uniques n st.table.rows
            present = Set.fromList us
            order = filter (`Set.member` present) (nubOrd (orderIn <> us))
            ranks = Map.fromList (zip order [0 :: Int ..])
            rank r = Map.findWithDefault 0 (cell n r) ranks
         in ( st {table = st.table {rows = sortOn rank st.table.rows}},
              patch <> [("sort", Bool False), ("direction", "clockwise")]
            )
  _ -> (st, patch)

-- | The sectors of a hierarchy given by a path of columns, as plotly.py's
-- @process_dataframe_hierarchy@ makes them: a row per node, with its id,
-- label and parent, its value the sum of its leaves', and its colour their
-- mean (weighted by value) or, for categories, their category if they
-- share one, and @(?)@ if not.
hierarchyFrame :: St -> St
hierarchyFrame st =
  st
    { table =
        DataFrame
          { rows = sortedTrees,
            columns = ["labels", "parent", "id"] <> others <> [countCol],
            -- Sums and means are numbers; the rest is text.
            kinds = Map.fromList ((countCol, Numeric) : [(c, Numeric) | Just c <- [continuousColor]])
          },
      o =
        st.o
          { path = [],
            ids = Just "id",
            names = Just "labels",
            parents = Just "parent",
            values = Just countCol,
            hoverData = st.o.hoverData <> [c | Just c <- [st.o.color], c `notElem` st.o.hoverData]
          }
    }
  where
    rows0 = st.table.rows
    levels = reverse st.o.path
    discreteColor = maybe False (not . continuous st.table) st.o.color
    (countCol, rows1) = case st.o.values of
      Just v
        | st.o.color == Just v -> (v <> "_sum", [Map.insert (v <> "_sum") (cell v r) r | r <- rows0])
        | otherwise -> (v, rows0)
      Nothing ->
        let n = escapeName st.table.columns "count"
         in (n, map (Map.insert n (toJSON (1 :: Int))) rows0)
    continuousColor = case st.o.color of
      Just c | not discreteColor -> Just c
      _ -> Nothing
    -- Every other column is aggregated as text: its value if the rows
    -- share it, and (?) if not.
    others = [c | c <- nub (st.table.columns <> Map.keys (Map.unions rows1)), c `notElem` st.o.path, c /= countCol, Just c /= continuousColor]
    asText c v
      | Just c == st.o.color && discreteColor = v
      | v == Null = Null
      | otherwise = String (pyStr v)
    count r = fromMaybe 0 (toDouble (cell countCol r))
    trees = concat [levelRows i | i <- [0 .. length levels - 1]]
    levelRows i =
      let keys = drop i levels
          groupsOf = groupInOrder [(map (`cell` r) keys, r) | r <- rows1, all ((/= Null) . (`cell` r)) keys]
       in [ Map.fromList $
              [ ("labels", String levelText),
                ("parent", String parentId),
                ("id", String (if T.null parentId then levelText else parentId <> "/" <> levelText)),
                (countCol, num total)
              ]
                <> [(c, num (sum [count r * fromMaybe 0 (toDouble (cell c r)) | r <- rs] / total)) | Just c <- [continuousColor]]
                <> [ (c, case map (asText c . cell c) rs of v : vs | all (== v) vs -> v; _ -> "(?)")
                   | c <- others
                   ]
          | (key, rs) <- groupsOf,
            let total = sum (map count rs)
                levelText = maybe "" pyStr (listToMaybe key)
                parentId = T.intercalate "/" (map pyStr (reverse (drop 1 key)))
          ]
    sortedTrees = case st.o.color of
      Just c | discreteColor -> sortBy (comparing (\r -> (cell c r == Null, pyStr (cell c r)))) trees
      _ -> trees

-- | Values grouped by key, the groups in the order their keys first
-- appear.
groupInOrder :: (Ord k) => [(k, v)] -> [(k, [v])]
groupInOrder kvs = [(k, Map.findWithDefault [] k grouped) | k <- nubOrd (map fst kvs)]
  where
    grouped = groupRows kvs

-- | Values by key, each key's in their order.
groupRows :: (Ord k) => [(k, v)] -> Map k [v]
groupRows kvs = Map.map reverse (Map.fromListWith (<>) [(k, [v]) | (k, v) <- kvs])

-- * Inferring the configuration

-- | What makes a trace: its type, the options it takes its data from, its
-- patch, and which marginal plot it is, if one.
data TraceSpec = TraceSpec
  { constructor :: TraceType,
    attrs :: [Text],
    patch :: Patch,
    marginalOf :: Maybe Text
  }

data Facet = FacetRow | FacetCol
  deriving stock (Eq)

-- | How a grouping column maps its categories to an attribute's values.
data Mapping = Mapping
  { showInTraceName :: Bool,
    variable :: Text,
    grouper :: Maybe Text,
    valMap :: [(Value, Value)],
    sequence_ :: [Value],
    -- | The attribute to set, if any.
    updater :: Maybe Text,
    facet :: Maybe Facet
  }

data Inferred = Inferred St [TraceSpec] [Mapping] Double Bool Patch

-- | plotly.py's @infer_config@.
inferConfig :: St -> Patch -> Patch -> Inferred
inferConfig st0 tracePatch0 layoutPatch0 = Inferred st5 specs (map (makeMapping st5) groupedAll) sizeref showColorbar layoutPatch1
  where
    takes = st0.has
    attrs0 = filter takes (directAttrs <> arrayAttrs)
    sizeref = case st0.o.size of
      Just s | takes "size" -> maximum (0 : mapMaybe toDouble (col s st0.table.rows)) / fromMaybe 20 st0.o.sizeMax ^ (2 :: Int)
      _ -> 0
    -- Colour.
    (attrs1, grouped0, st1, colorbar0)
      | takes "color" =
          let (as, gs, s)
                | takes "colorContinuousScale" =
                    if not (takes "colorDiscreteSequence")
                      then (["color"], [], st0)
                      else case st0.o.color of
                        Just c | continuous st0.table c -> (["color"], [], st0 {colorIsContinuous = True})
                        _
                          | st0.trace `elem` [Sunburst, Treemap, Icicle] -> (["color"], [], st0 {colorIsContinuous = False})
                          | otherwise -> ([], ["marker.color"], st0)
                | takes "lineGroup" || st0.trace == Histogram2dcontour = ([], ["line.color"], st0)
                | st0.trace `elem` [Pie, Funnelarea] =
                    (["color"], [], maybe st0 (\c -> st0 {o = st0.o {hoverData = st0.o.hoverData <> [c]}}) st0.o.color)
                | otherwise = ([], ["marker.color"], st0)
              cb =
                "color" `elem` as
                  && isJust st0.o.color
                  && st0.trace `notElem` [Pie, Funnelarea]
                  && (st0.trace `notElem` [Treemap, Sunburst, Icicle] || s.colorIsContinuous)
           in (attrs0 <> as, gs, s, cb)
      | otherwise = (attrs0, [], st0, False)
    grouped1 =
      grouped0
        <> ["line.dash" | takes "lineDash"]
        <> ["marker.symbol" | takes "symbol"]
        <> [if st1.trace == Scatter then "fillpattern.shape" else "marker.pattern.shape" | takes "patternShape"]
    -- Orientation.
    (st2, tracePatch1, layoutPatch1)
      | takes "orientation" =
          let hasX = isJust st1.o.x
              hasY = isJust st1.o.y
              o1 = st1.o.orientation
              o2
                | isJust o1 = o1
                | st1.trace `elem` [Histogram, Scatter], hasY && not hasX = Just OrientationH
                | st1.trace `elem` [Violin, Box, Bar, Funnel], hasX && not hasY = Just OrientationH
                | otherwise = Nothing
              o3 = case (o2, st1.o.x, st1.o.y) of
                (Nothing, Just xc, Just yc)
                  | continuous st1.table xc && not (continuous st1.table yc) -> Just OrientationH
                  | continuous st1.table yc && not (continuous st1.table xc) -> Just OrientationV
                _ -> o2
              orientation = fromMaybe OrientationV o3
              s = st1 {orient = Just orientation, o = st1.o {orientation = Just orientation}}
              (s', tp)
                | st1.trace == Histogram =
                    let summed = hasX && hasY && isNothing st1.o.histfunc
                        s2 = if summed then s {histfuncArg = Just (Just HistfuncSum)} else s
                        tp0 = if summed then setP "histfunc" "sum" tracePatch0 else tracePatch0
                        nb = maybe Null toJSON st1.o.nbins
                     in ( s2,
                          tp0
                            & setP "nbinsx" (if orientation == OrientationV then nb else Null)
                            & setP "nbinsy" (if orientation == OrientationV then Null else nb)
                            & setP "bingroup" (if orientation == OrientationV then "x" else "y")
                        )
                | otherwise = (s, tracePatch0)
              lp
                | st1.trace `elem` [Violin, Box] =
                    let modeKey = if st1.trace == Box then "boxmode" else "violinmode"
                        overlay =
                          isJust st1.o.color
                            && ( (st1.o.y == st1.o.color && orientation == OrientationH)
                                   || (st1.o.x == st1.o.color && orientation == OrientationV)
                               )
                        lp0 = if isNothing (getP modeKey layoutPatch0) && overlay then setP modeKey "overlay" layoutPatch0 else layoutPatch0
                     in if isNothing (getP modeKey lp0) then setP modeKey "group" lp0 else lp0
                | otherwise = layoutPatch0
           in (s', setP "orientation" (toJSON orientation) tp, lp)
      | otherwise = (st1, tracePatch0, layoutPatch0)
    (st3, tracePatch2a)
      | st2.trace == Histogram2d && isJust st2.o.z && isNothing st2.o.histfunc =
          (st2 {histfuncArg = Just (Just HistfuncSum)}, setP "histfunc" "sum" tracePatch1)
      | otherwise = (st2, tracePatch1)
    tracePatch2 = case st3.o.textAuto of
      Just ta
        | takes "textAuto" ->
            let letter
                  | st3.trace `elem` [Histogram2d, Histogram2dcontour] = "z"
                  | st3.trace == Bar = if st3.orient == Just OrientationV then "y" else "x"
                  | otherwise = "value"
             in setP "texttemplate" (String (textTemplate letter ta)) tracePatch2a
      _ -> tracePatch2a
    (showColorbar, tracePatch3)
      | st3.trace `elem` [Histogram2d, Densitymap] = (True, setP "coloraxis" "coloraxis" tracePatch2)
      | otherwise = (colorbar0, tracePatch2)
    tracePatch4
      | takes "opacity" = case st3.o.opacity of
          Nothing
            | takes "barmode" && st3.o.barmode == LayoutBarmodeOverlay -> setP "marker.opacity" (num 0.5) tracePatch3
            | otherwise -> tracePatch3
          Just op
            | st3.trace `elem` [Densitymap, Pie, Funnel, Funnelarea] -> setP "opacity" (num op) tracePatch3
            | otherwise -> setP "marker.opacity" (num op) tracePatch3
      | otherwise = tracePatch3
    tracePatch5a
      | takes "lineGroup" || takes "lineDash" =
          let modes =
                Set.fromList $
                  ["lines" | st3.o.lines]
                    <> ["markers" | isJust st3.o.text || isJust st3.o.symbol || st3.o.markers]
                    <> ["text" | isJust st3.o.text]
              modes' = if Set.null modes then Set.singleton "lines" else modes
           in setP "mode" (String (T.intercalate "+" (Set.toAscList modes'))) tracePatch4
      | st3.trace /= Splom && (takes "symbol" || st3.trace == Scattermap) =
          setP "mode" (String ("markers" <> (if isJust st3.o.text then "+text" else ""))) tracePatch4
      | otherwise = tracePatch4
    tracePatch5b
      | takes "lineShape" = setP "line.shape" (maybe Null toJSON st3.o.lineShape) tracePatch5a
      | takes "ecdfmode" = setP "line.shape" (if st3.o.ecdfmode == EcdfReversed then "vh" else "hv") tracePatch5a
      | otherwise = tracePatch5a
    tracePatch5
      | takes "geojson" = tracePatch5b & setP "featureidkey" (maybe Null String st3.o.featureidkey) & setP "geojson" (fromMaybe Null st3.o.geojson)
      | otherwise = tracePatch5b
    -- Marginals, facets and wrapping.
    st4a
      | takes "marginal" =
          if st3.orient == Just OrientationV
            then st3 {o = st3.o {marginalX = st3.o.marginal, marginalY = Nothing}}
            else st3 {o = st3.o {marginalY = st3.o.marginal, marginalX = Nothing}}
      | otherwise = st3
    st4b
      | null st4a.table.rows = st4a {o = st4a.o {facetRow = Nothing, facetCol = Nothing}}
      | otherwise = st4a
    st4c = st4b {o = st4b.o {marginalY = if isJust st4b.o.facetCol then Nothing else st4b.o.marginalY, marginalX = if isJust st4b.o.facetRow then Nothing else st4b.o.marginalX}}
    st4
      | isJust st4c.o.marginalX || isJust st4c.o.marginalY || isJust st4c.o.facetRow = st4c {o = st4c.o {facetColWrap = 0}}
      | otherwise = st4c
    st5
      | takes "ecdfnorm" = st4 {histnormArg = case st4.o.ecdfnorm of EcdfCount -> Nothing; EcdfProbability -> Just "probability"; EcdfPercent -> Just "percent"}
      | otherwise = st4
    groupedAll = grouped1 <> [g | g <- ["animationFrame", "facetRow", "facetCol", "lineGroup"], takes g]
    specs = traceSpecs st5 st3.trace attrs1 tracePatch5

-- | The options plotly.py takes data from directly, in its order.
directAttrs :: [Text]
directAttrs = ["base", "x", "y", "z", "a", "b", "c", "r", "theta", "size", "hoverName", "text", "names", "values", "parents", "ids", "errorX", "errorXMinus", "errorY", "errorYMinus", "errorZ", "errorZMinus", "lat", "lon", "locations", "animationGroup"]

arrayAttrs :: [Text]
arrayAttrs = ["dimensions", "customData", "hoverData", "path"]

-- | plotly.py's @make_mapping@.
makeMapping :: St -> Text -> Mapping
makeMapping st v = case v of
  "lineGroup" -> Mapping False "line_group" st.o.lineGroup [] [""] Nothing Nothing
  "animationFrame" -> Mapping False "animation_frame" st.o.animationFrame [] [""] Nothing Nothing
  "facetRow" -> Mapping False "y" st.o.facetRow [] (map toJSON [1 :: Int .. 999]) Nothing (Just FacetRow)
  "facetCol" -> Mapping False "x" st.o.facetCol [] (map toJSON [1 :: Int .. 999]) Nothing (Just FacetCol)
  _ ->
    let parts = T.splitOn "." v
        variable = parts !! 1
        (grouper, valMap, sq)
          | variable == "color" = (st.o.color, [(k, toJSON c) | (k, c) <- st.o.colorDiscreteMap], st.discreteSeq)
          | variable == "dash" = (st.o.lineDash, [(k, toJSON d) | (k, d) <- st.o.lineDashMap], st.dashSeq)
          | variable `elem` ["pattern", "shape"] = (st.o.patternShape, [(k, toJSON p) | (k, p) <- st.o.patternShapeMap], st.patternSeq)
          | otherwise = (st.o.symbol, [(k, toJSON s) | (k, s) <- st.o.symbolMap], st.symbolSeq)
     in Mapping True variable grouper valMap sq (Just v) Nothing

-- | A value for each category of the mapping's column, in order.
fillMapping :: [(Text, [Value])] -> Mapping -> Mapping
fillMapping orders m = case m.grouper >>= (`lookup` orders) of
  Nothing -> m {valMap = m.valMap <> [("", head' m.sequence_)]}
  Just vs -> m {valMap = foldl' add m.valMap vs}
  where
    head' = fromMaybe Null . listToMaybe
    add vm v
      | any ((== v) . fst) vm = vm
      | otherwise = vm <> [(v, cycleAt (length vm) m.sequence_)]

-- | The @i@th of values used in turn, as plotly.py cycles its sequences.
cycleAt :: Int -> [a] -> a
cycleAt i vs = vs !! (i `mod` max 1 (length vs))

-- | plotly.py's @make_trace_spec@: the main trace, and the marginal ones.
traceSpecs :: St -> TraceType -> [Text] -> Patch -> [TraceSpec]
traceSpecs st constructor0 attrs patch0 = main : marginals
  where
    webgl =
      st.has "renderMode"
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
    main = TraceSpec constructor attrs patch Nothing
    marginals = mapMaybe marginalSpec [("x", st.o.marginalX), ("y", st.o.marginalY)] <> [trendlineSpec st constructor | st.has "trendline", isJust st.o.trendline, st.o.trendlineScope == TrendlinePerTrace]
    marginalSpec (letter, m) = do
      kind <- m
      let axisMap = [("xaxis", if letter == "x" then "x1" else "x2"), ("yaxis", if letter == "y" then "y1" else "y2")]
          spec = case kind of
            HistogramKind ->
              TraceSpec
                Histogram
                ([letter, "marginal" <> T.toUpper letter] <> ["z" | isJust st.o.z])
                ( [("opacity", num 0.5), ("bingroup", String letter)]
                    <> [(k, String v) | (k, v) <- axisMap]
                    <> ( if isJust st.o.z
                           then [("histfunc", histfunc), ("orientation", if letter == "x" then "v" else "h")]
                           else []
                       )
                )
                (Just letter)
            HeatmapKind ->
              let other = if letter == "x" then "y" else "x"
                  otherValues = mapMaybe toDouble (maybe [] (`col` st.table.rows) (if letter == "x" then st.o.y else st.o.x))
                  bins = case otherValues of
                    [] -> []
                    vs ->
                      let lo = minimum vs
                          hi = maximum vs
                          spanV = if hi - lo == 0 then 1 else hi - lo
                          pad = spanV * 0.001
                       in [(other <> "bins", object' [("start", num (lo - pad)), ("end", num (hi + pad)), ("size", num (spanV + 2 * pad))])]
               in TraceSpec
                    Histogram2d
                    [letter, other, "z"]
                    ( [("coloraxis", "coloraxis"), ("histfunc", histfunc), (letter <> "bingroup", String letter)]
                        <> [(k, String v) | (k, v) <- axisMap]
                        <> bins
                        <> [("texttemplate", String (textTemplate "z" ta)) | Just ta <- [st.o.textAuto]]
                    )
                    (Just letter)
            ViolinKind -> TraceSpec Violin [letter, "hoverName", "hoverData"] [("scalegroup", String letter)] (Just letter)
            BoxKind -> TraceSpec Box [letter, "hoverName", "hoverData"] [("notched", Bool True)] (Just letter)
            RugKind ->
              TraceSpec
                Box
                [letter, "hoverName", "hoverData"]
                [ ("fillcolor", "rgba(255,255,255,0)"),
                  ("line.color", "rgba(255,255,255,0)"),
                  ("boxpoints", "all"),
                  ("jitter", num 0),
                  ("hoveron", "points"),
                  ("marker.symbol", if letter == "x" then "line-ns-open" else "line-ew-open")
                ]
                (Just letter)
          histfunc = maybe Null toJSON (join st.histfuncArg)
          firstColor = case st.continuousScale of
            c : _ -> toJSON c
            [] -> Null
      pure $
        if spec.constructor /= Histogram2d && ("color" `elem` attrs || not (st.has "color"))
          then spec {patch = spec.patch <> [("marker.color", firstColor)]}
          else spec

-- | Whether a trace is a trendline that could not be fitted, which is
-- left out (where plotly.py raises an error).
unfitted :: TraceSpec -> Patch -> Bool
unfitted spec patch = "trendline" `elem` spec.attrs && isNothing (getP "x" patch)

-- | plotly.py's @make_trendline_spec@.
trendlineSpec :: St -> TraceType -> TraceSpec
trendlineSpec st constructor =
  TraceSpec
    (if constructor == Scattergl then Scattergl else Scatter)
    ["trendline"]
    (("mode", "lines") : [("line.color", toJSON c) | Just c <- [st.o.trendlineColorOverride]])
    Nothing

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

-- | Each group's traces, with their rows and columns (row 1 at the
-- bottom), and the labels of the group that name its traces.
buildTraces :: St -> Maybe Value -> [TraceSpec] -> [Mapping] -> [([Value], [Row])] -> Double -> [([(SomeTrace, (Int, Int))], Ordered, Value)]
buildTraces st barmode specs mappings groups sizeref = reverse (snd (foldl' step (Map.empty, []) groups))
  where
    step (seenBy, acc) (groupName, grp) =
      let pairs = zip3 grouper groupName mappings
          mappingLabels = foldl' (flip (uncurry setP)) [] [(label st g, pyStr v) | (Just g, v, _) <- pairs]
          traceNameLabels = foldl' (flip (uncurry setP)) [] [(label st g, pyStr v) | (Just g, v, m) <- pairs, m.showInTraceName]
          traceName = T.intercalate ", " (map snd traceNameLabels)
          frameName = fromMaybe "" (listToMaybe [v | (Just _, v, m) <- pairs, m.variable == "animation_frame"])
          seen = Map.findWithDefault Set.empty (pyStr frameName) seenBy
          grp' = if st.chart == EcdfChart then ecdfRows st grp else grp
          traces = catMaybes [oneTrace spec groupName grp grp' mappingLabels traceName (if i > 0 then Set.insert traceName seen else seen) | (i, spec) <- zip [0 :: Int ..] specs]
          seenBy' = Map.insert (pyStr frameName) (Set.insert traceName seen) seenBy
       in (seenBy', (traces, traceNameLabels, frameName) : acc)
    grouper = map (.grouper) mappings
    oneTrace spec groupName grp grp' mappingLabels traceName seen =
      let base0 = rawTrace (traceTypeName spec.constructor) & attr "name" ?~ String traceName
          base1
            | spec.constructor `notElem` [Parcats, Parcoords, Choropleth, Choroplethmap, Densitymap, Histogram2d, Sunburst, Treemap, Icicle] =
                base0 & attr "legendgroup" ?~ String traceName & attr "showlegend" ?~ Bool (traceName /= "" && not (traceName `Set.member` seen))
            | otherwise = base0
          base2
            | spec.constructor `elem` [Bar, Box, Violin, Histogram] && maybe True (== "group") barmode =
                base1 & attr "alignmentgroup" ?~ "True" & attr "offsetgroup" ?~ String traceName
            | otherwise = base1
          (base3, rc) = foldl' (applyMapping spec grp) (base2, (1, 1)) (zip mappings groupName)
          -- A density contour's box marginals take their markers' colour
          -- from their line's, as plotly.py does.
          base4 = case base3 ^. attr "line.color" of
            Just c
              | mainConstructor == Just Histogram2dcontour,
                spec.constructor == Box ->
                  base3 & attr "marker.color" ?~ c
            _ -> base3
          patch = traceKwargs st spec grp' mappingLabels sizeref
       in if unfitted spec patch then Nothing else Just (applyPatch patch base4, rc)
    mainConstructor = (.constructor) <$> listToMaybe specs
    applyMapping spec grp (t, (row, colN)) (m, v) =
      let val = fromMaybe Null (lookup v m.valMap)
          isMain = isNothing spec.marginalOf
          t' = case m.updater of
            Nothing -> t
            Just path
              | not isMain && spec.constructor `elem` [Violin, Box] && m.variable `elem` ["pattern", "dash"] -> t
              | not isMain && spec.constructor == Histogram && m.variable `elem` ["symbol", "dash"] -> t
              | not isMain && spec.constructor == Histogram && m.variable == "color" -> t & attr "marker.color" ?~ val
              | spec.constructor `elem` [Choropleth, Choroplethmap] && m.variable == "color" ->
                  t
                    & attr "z" ?~ toJSON (replicate (length grp) (1 :: Int))
                    & attr "colorscale" ?~ toJSON [[num 0, val], [num 1, val]]
                    & attr "showscale" ?~ Bool False
                    & attr "showlegend" ?~ Bool True
              | otherwise -> t & attr path ?~ val
          row'
            | m.facet == Just FacetRow = fromMaybe 1 (valueInt val)
            | isJust st.o.marginalX && spec.marginalOf /= Just "x" = 2
            | otherwise = 1
          (row'', col')
            | m.facet == Just FacetCol =
                let c = fromMaybe 1 (valueInt val)
                    wrap = st.o.facetColWrap
                 in if wrap > 0 then (1 + (c - 1) `div` wrap, 1 + (c - 1) `mod` wrap) else (row', c)
            | spec.marginalOf == Just "y" = (row', 2)
            | otherwise = (row', 1)
       in (t', (if row'' > 1 then row'' else row, if col' > 1 then col' else colN))
    valueInt = \case
      Number n -> either (const Nothing) Just (floatingOrInteger n :: Either Double Int)
      _ -> Nothing

-- | An ECDF's rows: cumulative sums of its values, along its other axis.
ecdfRows :: St -> [Row] -> [Row]
ecdfRows st grp = final
  where
    vertical = st.o.orientation == Just OrientationV
    baseC = fromMaybe "" (if vertical then st.o.x else st.o.y)
    varC = fromMaybe "" (if vertical then st.o.y else st.o.x)
    ascending = st.o.ecdfmode /= EcdfReversed
    -- Sorted by the base, descending if reversed, with nulls last either way.
    sorted = sortBy (\a b -> nullsLast (if ascending then compareValue else flip compareValue) (cell baseC a) (cell baseC b)) grp
    total = sum (mapMaybe (toDouble . cell varC) grp)
    cums = scanl1 (+) (map (fromMaybe 0 . toDouble . cell varC) sorted)
    accumulated = zipWith (\r v -> Map.insert varC (numOf v) r) sorted cums
    resorted = if ascending then accumulated else sortBy (\a b -> nullsLast compareValue (cell baseC a) (cell baseC b)) accumulated
    complemented
      | st.o.ecdfmode == EcdfComplementary = map (Map.adjust (\v -> numOf (total - fromMaybe 0 (toDouble v))) varC) resorted
      | otherwise = resorted
    final = case st.o.ecdfnorm of
      EcdfProbability -> map (Map.adjust (\v -> num (fromMaybe 0 (toDouble v) / total)) varC) complemented
      EcdfPercent -> map (Map.adjust (\v -> num (fromMaybe 0 (toDouble v) / total * 100)) varC) complemented
      EcdfCount -> complemented
    numOf v = if v == fromInteger (round v) then toJSON (round v :: Integer) else num v

-- | Values in order, nulls last.
nullsLast :: (Value -> Value -> Ordering) -> Value -> Value -> Ordering
nullsLast cmp a b = case (a, b) of
  (Null, Null) -> EQ
  (Null, _) -> GT
  (_, Null) -> LT
  _ -> cmp a b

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
traceKwargs st spec grp0 mappingLabels0 sizeref = finalPatch
  where
    grp = if st.has "lineClose" && st.o.lineClose then grp0 <> take 1 grp0 else grp0
    histTypes = [Histogram, Histogram2d, Histogram2dcontour]
    domainTypes = [Sunburst, Treemap, Icicle, Pie, Funnelarea]
    values c = toJSON (col c grp)
    attrCol a = case a of
      "base" -> st.o.base
      "x" -> st.o.x
      "y" -> st.o.y
      "z" -> st.o.z
      "a" -> st.o.a
      "b" -> st.o.b
      "c" -> st.o.c
      "animationGroup" -> st.o.animationGroup
      "r" -> st.o.r
      "theta" -> st.o.theta
      "size" -> st.o.size
      "hoverName" -> st.o.hoverName
      "text" -> st.o.text
      "names" -> st.o.names
      "values" -> st.o.values
      "parents" -> st.o.parents
      "ids" -> st.o.ids
      "errorX" -> st.o.errorX
      "errorXMinus" -> st.o.errorXMinus
      "errorY" -> st.o.errorY
      "errorYMinus" -> st.o.errorYMinus
      "errorZ" -> st.o.errorZ
      "errorZMinus" -> st.o.errorZMinus
      "lat" -> st.o.lat
      "lon" -> st.o.lon
      "locations" -> st.o.locations
      "color" -> st.o.color
      _ -> Nothing
    pxName a = case a of
      "hoverName" -> "hover_name"
      _ -> a
    customDataCols0 = st.o.customData
    (patchOut, labelsOut, header, _) = foldl' step (spec.patch, mappingLabels0, "", customDataCols0) spec.attrs
    step (p, ml, hh, cd) a = case a of
      "dimensions" ->
        let dims = [n | n <- st.table.columns, n `elem` st.o.dimensions, spec.constructor /= Parcoords || continuous st.table n]
            splom = spec.constructor == Splom
            dim n = object' ([("label", String (label st n)), ("values", values n)] <> [("axis", object' [("matches", Bool True)]) | splom])
            ml' = if splom then ml & setP "%{xaxis.title.text}" "%{x}" & setP "%{yaxis.title.text}" "%{y}" else ml
         in (setP "dimensions" (toJSON (map dim dims)) p, ml', hh, cd)
      "customData"
        | not (null st.o.customData) -> (setP "customdata" (rowsOf st.o.customData) p, ml, hh, cd)
        | otherwise -> (p, ml, hh, cd)
      "hoverData"
        | spec.constructor `notElem` histTypes,
          not (null st.o.hoverData) ->
            let skip = catMaybes [st.o.x, st.o.y, st.o.z, st.o.base]
                (cd', ml') =
                  foldl'
                    ( \(cds, mls) c ->
                        if c `elem` skip
                          then (cds, mls)
                          else case elemIndex c cds of
                            Just i -> (cds, setP (fromMaybe c (decoratedLabel st (Just c) "")) ("%{customdata[" <> tshow i <> "]}") mls)
                            Nothing -> (cds <> [c], setP (fromMaybe c (decoratedLabel st (Just c) "")) ("%{customdata[" <> tshow (length cds) <> "]}") mls)
                    )
                    (nub cd, ml)
                    st.o.hoverData
             in (if null cd' then p else setP "customdata" (rowsOf cd') p, ml', hh, cd')
        | otherwise -> (p, ml, hh, cd)
      "path" -> (p, ml, hh, cd)
      "trendline"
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
      "marginalX" -> (p, if spec.constructor == Histogram && isNothing st.o.z then setP "count" "%{y}" ml else ml, hh, cd)
      "marginalY" -> (p, if spec.constructor == Histogram && isNothing st.o.z then setP "count" "%{x}" ml else ml, hh, cd)
      _ -> case attrCol a of
        Nothing
          | (spec.constructor == Histogram && a `elem` ["x", "y"]) || (spec.constructor `elem` [Histogram2d, Histogram2dcontour] && a == "z"),
            Just l <- decoratedLabel st Nothing a ->
              (p, setP l ("%{" <> a <> "}") ml, hh, cd)
          | otherwise -> (p, ml, hh, cd)
        Just c ->
          let l = fromMaybe c (decoratedLabel st (Just c) (pxRole a))
           in case a of
                "size" ->
                  ( p & setP "marker.size" (values c) & setP "marker.sizemode" "area" & setP "marker.sizeref" (num sizeref),
                    setP l "%{marker.size}" ml,
                    hh,
                    cd
                  )
                _
                  | Just (xy, arr) <- errorAttr a -> (setP (xy <> "." <> arr) (values c) p, ml, hh, cd)
                "hoverName"
                  | spec.constructor `notElem` histTypes ->
                      (setP "hovertext" (values c) p, ml, if T.null hh then "<b>%{hovertext}</b><br><br>" else hh, cd)
                  | otherwise -> (p, ml, hh, cd)
                "color"
                  | spec.constructor `elem` [Choropleth, Choroplethmap] ->
                      (p & setP "z" (values c) & setP "coloraxis" "coloraxis", setP l "%{z}" ml, hh, cd)
                  | spec.constructor `elem` domainTypes ->
                      if st.colorIsContinuous
                        then (p & setP "marker.colors" (values c) & setP "marker.coloraxis" "coloraxis", setP l "%{color}" ml, hh, cd)
                        else (setP "marker.colors" (toJSON (categoryColors c)) p, ml, hh, cd)
                  | otherwise ->
                      let colorable = if spec.constructor `elem` [Parcats, Parcoords] then "line" else "marker"
                       in (p & setP (colorable <> ".color") (values c) & setP (colorable <> ".coloraxis") "coloraxis", setP l ("%{" <> colorable <> ".color}") ml, hh, cd)
                "locations" -> (setP "locations" (values c) p, setP l "%{location}" ml, hh, cd)
                "animationGroup" -> (setP "ids" (values c) p, ml, hh, cd)
                "values" -> (setP "values" (values c) p, setP (if l == "values" then "value" else l) "%{value}" ml, hh, cd)
                "parents" -> (setP "parents" (values c) p, setP (if l == "parents" then "parent" else l) "%{parent}" ml, hh, cd)
                "ids" -> (setP "ids" (values c) p, setP (if l == "ids" then "id" else l) "%{id}" ml, hh, cd)
                "names"
                  | spec.constructor `elem` domainTypes -> (setP "labels" (values c) p, setP (if l == "names" then "label" else l) "%{label}" ml, hh, cd)
                  | otherwise -> (setP "names" (values c) p, ml, hh, cd)
                "z"
                  | spec.constructor == Histogram ->
                      let other = if spec.marginalOf == Just "x" then "y" else "x"
                       in (setP other (values c) p, setP l ("%{" <> other <> "}") ml, hh, cd)
                _ -> (setP (pxName a) (values c) p, setP l ("%{" <> pxName a <> "}") ml, hh, cd)
    pxRole a = if a `elem` ["x", "y", "z"] then a else ""
    errorAttr a = case a of
      "errorX" -> Just ("error_x", "array")
      "errorXMinus" -> Just ("error_x", "arrayminus")
      "errorY" -> Just ("error_y", "array")
      "errorYMinus" -> Just ("error_y", "arrayminus")
      "errorZ" -> Just ("error_z", "array")
      "errorZMinus" -> Just ("error_z", "arrayminus")
      _ -> Nothing
    rowsOf cs = toJSON [[cell c r | c <- cs] | r <- grp]
    categoryColors c = reverse (snd (foldl' pick ([(k, toJSON v) | (k, v) <- st.o.colorDiscreteMap], []) (col c grp)))
      where
        pick (m, acc) v = case lookup v m of
          Just colr -> (m, toJSON colr : acc)
          Nothing ->
            let colr = st.discreteSeq !! (length m `mod` max 1 (length st.discreteSeq))
             in (m <> [(v, colr)], colr : acc)
    finalPatch
      | spec.constructor `elem` [Parcoords, Parcats] = patchOut
      | otherwise = setP "hovertemplate" (String (header <> T.intercalate "<br>" [k <> "=" <> v | (k, v) <- labelsOut] <> "<extra></extra>")) patchOut

object' :: [(Text, Value)] -> Value
object' kvs = Object (KM.fromList [(Key.fromText k, v) | (k, v) <- kvs])

tshow :: (Show a) => a -> Text
tshow = T.pack . show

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

-- | The axes, scenes, polar plots and maps, as plotly.py's
-- @configure_axes@ sets them.
configureAxes :: St -> [(Text, [Value])] -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
configureAxes st orders g fig = case st.trace of
  t
    | t `elem` [Scatter, Bar, Funnel, Box, Violin, Histogram, Histogram2d, Histogram2dcontour] ->
        if isJust st.o.marginalX || isJust st.o.marginalY then marginalAxes st orders g fig else cartesianAxes st orders g fig
  Scatter3d -> fig & #layout %~ applyPatch (concatMap sceneAxis ["x", "y", "z"])
  Scatterternary ->
    fig
      & #layout
        %~ applyPatch
          [ ("ternary.aaxis.title.text", maybe Null (String . label st) st.o.a),
            ("ternary.baxis.title.text", maybe Null (String . label st) st.o.b),
            ("ternary.caxis.title.text", maybe Null (String . label st) st.o.c)
          ]
  t
    | t `elem` [Scatterpolar, Barpolar] ->
        fig
          & #layout
            %~ applyPatch
              ( [ ("polar.angularaxis.direction", toJSON st.o.direction),
                  ("polar.angularaxis.rotation", num st.o.startAngle)
                ]
                  <> categories "polar.radialaxis" st.o.r False
                  <> categories "polar.angularaxis" st.o.theta False
                  <> logRange "polar.radialaxis" st.o.logR st.o.rangeR
                  <> [("polar.sector", toJSON [a, b]) | Just (a, b) <- [st.o.rangeTheta]]
              )
  t | t `elem` [Scattermap, Choroplethmap, Densitymap] -> mapConfig
  t | t `elem` [Scattergeo, Choropleth] -> foldl' geoConfig fig geos
  _ -> fig
  where
    geos = nub [subplotIdText (subplotName k) n | row <- gridCells g, Just ci <- row, NamedRef k n <- [cellRef ci], k == NamedGeo]
    geoConfig f key =
      f
        & #layout
          %~ applyPatch
            ( [(key <> ".center", object' [("lat", num la), ("lon", num lo)]) | Just (la, lo) <- [st.o.center]]
                <> [(key <> ".scope", toJSON sc) | Just sc <- [st.o.scope]]
                <> [(key <> ".fitbounds", toJSON fb) | Just fb <- [st.o.fitbounds]]
                <> [(key <> ".visible", Bool v) | Just v <- [st.o.basemapVisible]]
                <> [(key <> ".projection.type", toJSON pr) | Just pr <- [st.o.projection]]
            )
    sceneAxis letter =
      let (logA, rangeA, c) = case letter of
            "x" -> (st.o.logX, st.o.rangeX, st.o.x)
            "y" -> (st.o.logY, st.o.rangeY, st.o.y)
            _ -> (st.o.logZ, st.o.rangeZ, st.o.z)
          key = "scene." <> letter <> "axis"
       in [(key <> ".title.text", maybe Null (String . label st) c)]
            <> logRange key logA rangeA
            <> categories key c False
    categories key c rev = case c >>= (`lookup` orders) of
      Just vs -> [(key <> ".categoryorder", "array"), (key <> ".categoryarray", toJSON (if rev then reverse vs else vs))]
      Nothing -> []
    mapConfig =
      fig
        & #layout
          %~ applyPatch
            ( [("map.center", object' [("lat", num la), ("lon", num lo)]) | Just (la, lo) <- [st.o.center]]
                <> [("map.zoom", num z) | Just z <- [st.o.zoom]]
                <> [("map.style", String s) | Just s <- [st.o.mapStyle]]
            )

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
axisOpts :: St -> [(Text, [Value])] -> Char -> Patch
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

cartesianAxes :: St -> [(Text, [Value])] -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
cartesianAxes st orders g fig =
  fig
    & updateAxes 'y' g (\_ c -> c == 1) (("title.text", maybe Null String yTitle) : undot (axisOpts st orders 'y'))
    & updateAxes 'x' g (\r _ -> r == 1) ([("title.text", maybe Null String xTitle) | not (timeline st)] <> undot (axisOpts st orders 'x'))
    & (if st.o.logX then updateAllAxes 'x' g [("type", "log")] else id)
    & (if st.o.logY then updateAllAxes 'y' g [("type", "log")] else id)
    & (if timeline st then updateAllAxes 'x' g [("type", "date")] else id)
    & ( if st.has "ecdfmode"
          then if st.o.orientation == Just OrientationV then updateAllAxes 'y' g [("rangemode", "tozero")] else updateAllAxes 'x' g [("rangemode", "tozero")]
          else id
      )
  where
    yTitle = decoratedLabel st st.o.y "y"
    xTitle = decoratedLabel st st.o.x "x"

-- | plotly.py's @configure_cartesian_marginal_axes@.
marginalAxes :: St -> [(Text, [Value])] -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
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
          then updateAxes 'y' g (\r c -> r == 1 && c == 1) [("title.text", maybe Null String yTitle)]
          else updateAxes 'y' g (\_ c -> c == 1) [("title.text", maybe Null String yTitle)]
      )
    & ( if isJust st.o.marginalY
          then updateAxes 'x' g (\r c -> r == 1 && c == 1) [("title.text", maybe Null String xTitle)]
          else updateAxes 'x' g (\r _ -> r == 1) [("title.text", maybe Null String xTitle)]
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
