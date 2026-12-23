{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | How charts prepare their data, as plotly.py's @build_dataframe@ and
-- @process_dataframe_*@ functions do.
module Graphics.Plotly.Internal.Express.Frame
  ( tableOf,

    -- * Preparing a chart's data
    lineFrame,
    barFrame,
    boxFrame,
    histogramFrame,
    ecdfFrame,
    densityFrame,
    timelineFrame,
    pieFrame,
    pieOrder,
    hierarchyFrame,

    -- * Preparing a group's rows
    ecdfRows,
  )
where

import Control.Applicative ((<|>))
import Data.Aeson (Value (..), toJSON)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.List (nub, sortBy, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Ord (comparing)
import Data.Scientific (fromFloatDigits)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (diffLocalTime, nominalDiffTimeToSeconds)
import Graphics.Plotly.Enums
import Graphics.Plotly.Internal.Express.Options
import Graphics.Plotly.Internal.Express.State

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

-- * Preparing a chart's data

-- | Points, lines, areas and funnels: a missing x or y becomes the row
-- number, and wide-form data is melted, coloured by its columns.
lineFrame :: St -> St
lineFrame = withLineGroup . withColor . acrossWide . indexed
  where
    withLineGroup st
      | st.wide.form /= Long && st.has "lineGroup" = st {o = st.o {lineGroup = st.o.lineGroup <|> Just st.wide.variable}}
      | otherwise = st

-- | Contours, as 'lineFrame', or with 'False' heatmaps, which have no
-- colour.
densityFrame :: Bool -> St -> St
densityFrame colored st0 =
  let st = (if colored then withColor else id) (acrossWide (indexed st0))
   in if isJust st.o.z && isNothing st.o.histfunc && not colored then st {histfuncArg = Just (Just HistfuncSum)} else st

-- | Bars: as 'lineFrame', but a column of categories alone is counted.
barFrame :: St -> St
barFrame st0
  | st.wide.form == Long = st
  | continuous (melted st).table st.wide.value = withColor (acrossWide st)
  | otherwise =
      let count = freshName st "count"
       in withColor (setAlong (st.wide.form == WideY) (Just st.wide.value) (Just count) (addConstant count (melted st)))
  where
    st = case (hasAxis st0, st0.o.x <|> st0.o.y) of
      ((True, True), _) -> st0
      (_, Just c)
        | not (continuous st0.table c) ->
            let count = freshName st0 "count"
             in setOther count (addConstant count st0)
      _ -> indexed st0

-- | Boxes, violins and strips: wide-form data has a box per column.
boxFrame :: St -> St
boxFrame st
  | st.wide.form == Long = st
  | otherwise = setAlong (st.wide.form == WideY) (crossAxis st <|> Just st.wide.variable) (Just st.wide.value) (melted st)

-- | Histograms, which sum the other axis's column, if it has one.
histogramFrame :: St -> St
histogramFrame st0
  | isJust st.o.x && isJust st.o.y && isNothing st.o.histfunc = st {histfuncArg = Just (Just HistfuncSum)}
  | otherwise = st
  where
    st = alongWide st0

-- | An ECDF of one column counts its rows; of two, sums the other.
ecdfFrame :: St -> St
ecdfFrame st0 = (accumulated (alongWide st0)) {histnormArg = norm}
  where
    norm = case st0.o.ecdfnorm of
      EcdfCount -> Nothing
      EcdfProbability -> Just "probability"
      EcdfPercent -> Just "percent"
    accumulated st = case (st.o.x, st.o.y) of
      (Just _, Just _) -> st {histfuncArg = Just (Just HistfuncSum)}
      (Nothing, _) -> counted OrientationH (\n o -> o {x = Just n})
      (_, Nothing) -> counted OrientationV (\n o -> o {y = Just n})
      where
        count = freshName st "count"
        counted orientation setCount =
          let s = addConstant count st
           in s {histfuncArg = Just Nothing, o = setCount count s.o {orientation = Just orientation}}

-- | A timeline's columns become a bar's base and length.
timelineFrame :: St -> St
timelineFrame st = st {o = st.o {x = st.o.xEnd, base = st.o.xStart}}

-- | Pies are in the order of their names, if it is given, and have their
-- colour column in the hover labels.
pieFrame :: St -> St
pieFrame st = sectorHover $ case pieOrder st of
  Just (n, order) ->
    let ranks = Map.fromList (zip order [0 :: Int ..])
        rank r = Map.findWithDefault 0 (cell n r) ranks
     in st {table = st.table {rows = sortOn rank st.table.rows}}
  Nothing -> st

-- | The names of a pie's sectors in order, and their column, if the
-- options order them.
pieOrder :: St -> Maybe (Text, [Value])
pieOrder st = do
  n <- st.o.names
  orderIn <- lookup n st.o.categoryOrders
  let us = uniques n st.table.rows
      present = Set.fromList us
  if null orderIn then Nothing else Just (n, filter (`Set.member` present) (nubOrd (orderIn <> us)))

-- | The colour column in the hover labels.
sectorHover :: St -> St
sectorHover st = maybe st (\c -> st {o = st.o {hoverData = st.o.hoverData <> [c]}}) st.o.color

-- | Whether x and y each have a column or wide-form columns.
hasAxis :: St -> (Bool, Bool)
hasAxis st = (isJust st.o.x || st.wide.form == WideX, isJust st.o.y || st.wide.form == WideY)

-- | With only one of x and y, the row number as the other.
indexed :: St -> St
indexed st = case hasAxis st of
  (True, False) -> along OrientationH
  (False, True) -> along OrientationV
  _ -> st
  where
    idx = freshName st "index"
    along orientation =
      let s = setOther idx (addColumn' idx (map toJSON [0 :: Int ..]) st)
       in s {o = s.o {orientation = st.o.orientation <|> Just orientation}}

-- | Set the axis without a column: y, or x if y has one.
setOther :: Text -> St -> St
setOther n st
  | fst (hasAxis st) = st {o = st.o {y = Just n}}
  | otherwise = st {o = st.o {x = Just n}}

-- | A name for a new column, taken by neither a column nor wide-form
-- data's columns of variables and values.
freshName :: St -> Text -> Text
freshName st = escapeName (st.wide.variable : st.wide.value : st.table.columns)

-- | Wide-form data made long, as plotly.py's @build_dataframe@ melts it:
-- a row per row and wide column, with the column's name and value.
melted :: St -> St
melted st =
  st
    { table =
        st.table
          { rows = [Map.insert st.wide.variable (String v) (Map.insert st.wide.value (cell v r) ids) | v <- valueVars, (r, ids) <- idRows],
            columns = filter (`notElem` valueVars) st.table.columns <> [st.wide.variable, st.wide.value]
          }
    }
  where
    valueVars = st.wide.valueVars
    -- Each row without its wide columns, shared by its melted rows.
    idRows = [(r, Map.withoutKeys r (Set.fromList valueVars)) | r <- st.table.rows]

-- | With wide-form data, its values against the other axis.
acrossWide :: St -> St
acrossWide st
  | st.wide.form == Long = st
  | otherwise = setAlong (st.wide.form == WideY) (crossAxis st) (Just st.wide.value) (melted st)

-- | With wide-form data, its values along their own axis, as a histogram
-- bins them, coloured by its columns.
alongWide :: St -> St
alongWide st
  | st.wide.form == Long = st
  | otherwise = withColor (setAlong (st.wide.form == WideX) (Just st.wide.value) (crossAxis st) (melted st))

-- | Of wide-form data, the column of the other axis: its own, or the row
-- numbers 'indexed' added.
crossAxis :: St -> Maybe Text
crossAxis st = if st.wide.form == WideY then st.o.x else st.o.y

-- | Set x and y to two columns, or if 'False' y and x.
setAlong :: Bool -> Maybe Text -> Maybe Text -> St -> St
setAlong vertical along across st
  | vertical = st {o = st.o {x = along, y = across}}
  | otherwise = st {o = st.o {y = along, x = across}}

-- | With wide-form data, coloured by its columns, unless by another.
withColor :: St -> St
withColor st
  | st.wide.form == Long = st
  | otherwise = st {o = st.o {color = st.o.color <|> Just st.wide.variable}}

-- | A column of 1s, named @n@.
addConstant :: Text -> St -> St
addConstant n = addColumn' n (repeat (toJSON (1 :: Int)))

-- | A column of numbers.
addColumn' :: Text -> [Value] -> St -> St
addColumn' n vs st = st {table = addColumn n Numeric vs st.table}

-- | The sectors of a hierarchy given by a path of columns, as plotly.py's
-- @process_dataframe_hierarchy@ makes them: a row per node, with its id,
-- label and parent, its value the sum of its leaves', and its colour their
-- mean (weighted by value) or, for categories, their category if they
-- share one, and @(?)@ if not. Without a path the rows are the sectors.
hierarchyFrame :: St -> St
hierarchyFrame st
  | null st.o.path = st
  | otherwise =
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
                branchvalues = st.o.branchvalues <|> Just BranchvaluesTotal,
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

-- * Preparing a group's rows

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
