{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the engine of "Graphics.Plotly.Express" keeps while it makes a
-- figure: the data as rows of named columns, the options, and what sets
-- the chart apart from the others.
module Graphics.Plotly.Internal.Express.State
  ( -- * Tables
    Row,
    DataFrame (..),
    kindIn,
    addColumn,
    col,
    cell,
    continuous,
    uniques,
    groupInOrder,
    groupRows,
    Wide (..),
    escapeName,

    -- * Values
    pyStr,
    tshow,
    compareValue,
    toDouble,
    num,
    setKey,

    -- * The state of a chart
    St (..),
    Orders,
    orderOf,
    label,
    optLabel,
    decoratedLabel,
    jsonStr,

    -- * Templates
    templateAt,
    applyDefaults,
    continuousScaleFor,
  )
where

import Control.Applicative ((<|>))
import Control.Monad ((<=<))
import Data.Aeson (FromJSON, Result (..), ToJSON, Value (..), fromJSON, toJSON)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Scientific (FPFormat (..), Scientific, base10Exponent, coefficient, floatingOrInteger, formatScientific, toRealFloat)
import Data.Text (Text)
import Data.Text qualified as T
import Graphics.Plotly.Colors.Qualitative qualified as Qualitative
import Graphics.Plotly.Colors.Sequential qualified as Sequential
import Graphics.Plotly.Enums
import Graphics.Plotly.Internal.Core
import Graphics.Plotly.Internal.Express.Options
import Graphics.Plotly.Types (Color (..), Template (..))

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

-- | Values grouped by key, the groups in the order their keys first
-- appear.
groupInOrder :: (Ord k) => [(k, v)] -> [(k, [v])]
groupInOrder kvs = [(k, Map.findWithDefault [] k grouped) | k <- nubOrd (map fst kvs)]
  where
    grouped = groupRows kvs

-- | Values by key, each key's in their order.
groupRows :: (Ord k) => [(k, v)] -> Map k [v]
groupRows kvs = Map.map reverse (Map.fromListWith (<>) [(k, [v]) | (k, v) <- kvs])

tshow :: (Show a) => a -> Text
tshow = T.pack . show

-- | Set a key in an association list, in place if it is there already.
setKey :: (Eq k) => k -> v -> [(k, v)] -> [(k, v)]
setKey k v p
  | any ((== k) . fst) p = [(k', if k' == k then v else v') | (k', v') <- p]
  | otherwise = p <> [(k, v)]

-- * The state of a chart

-- | Everything plotly.py keeps in its @args@, by the column names.
data St = St
  { o :: Opts Text Text MarginalKind,
    table :: DataFrame,
    -- | Whether the chart takes an option, as plotly.py's @"x" in args@.
    has :: Option -> Bool,
    -- | Whether a histogram function is among the options, and which.
    histfuncArg :: Maybe (Maybe Histfunc),
    histnormArg :: Maybe Text,
    -- | The orientation, if the chart takes one; set while inferring.
    orient :: Maybe Orientation,
    -- | Whether the colour column is drawn by a colour scale.
    colorIsContinuous :: Bool,
    -- | The template plotly.py would use, for defaults.
    tmpl :: Template,
    discreteSeq :: [Color],
    continuousScale :: [Color],
    symbolSeq :: [Symbol],
    dashSeq :: [Text],
    patternSeq :: [FillpatternShape],
    wide :: Wide
  }

-- | The order of each column's categories.
type Orders = [(Text, [Value])]

-- | The order of a column's categories, if it has one.
orderOf :: Orders -> Maybe Text -> Maybe [Value]
orderOf orders c = c >>= (`lookup` orders)

label :: St -> Text -> Text
label st = optLabel st.o

-- | A column's label: its name, unless @#labels@ renames it.
optLabel :: Opts c t m -> Text -> Text
optLabel o c = fromMaybe c (lookup c o.labels)

-- | The label of the column of an option, with what a histogram does to it,
-- as plotly.py's @get_decorated_label@: @"sum of y"@, @"count"@, ….
decoratedLabel :: St -> Direct -> Maybe Text
decoratedLabel st d = case st.histfuncArg of
  Just hf
    | d == ColZ
        || (d == ColX && st.orient == Just OrientationH)
        || (d == ColY && st.orient == Just OrientationV) ->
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
            l3 = case st.o.barnorm of
              Just bn -> l2 <> " (normalized as " <> jsonStr bn <> ")"
              Nothing -> l2
         in Just l3
  _ -> label st <$> c
  where
    orig = maybe "None" (label st) c
    c = snd (direct d) st.o

-- | An enumeration's value, as text.
jsonStr :: (ToJSON a) => a -> Text
jsonStr a = case toJSON a of
  String t -> t
  v -> pyStr v

-- * Templates

-- | A value in a template, by its path.
templateAt :: Template -> [Text] -> Maybe Value
templateAt (Template t) path = valueAt path (Object t)

-- | An array in a template, by its path.
templateArray :: Template -> [Text] -> Maybe [Value]
templateArray t path = case templateAt t path of
  Just (Array vs) -> Just (toList vs)
  _ -> Nothing

-- | A value in another, by its path; 'Nothing' for a null.
valueAt :: [Text] -> Value -> Maybe Value
valueAt [] v = if v == Null then Nothing else Just v
valueAt (k : ks) (Object m) = KM.lookup (Key.fromText k) m >>= valueAt ks
valueAt _ _ = Nothing

-- | Colours, symbols and dashes from the options, or else the template, or
-- else plotly.py's fallbacks, as its @apply_default_cascade@ chooses them.
-- An empty sequence counts as none.
applyDefaults :: TraceType -> St -> St
applyDefaults main st =
  st
    { continuousScale = continuousScaleFor st.tmpl st.o,
      discreteSeq =
        fromMaybe Qualitative.d3 $
          (nonEmpty =<< st.o.colorDiscreteSequence)
            <|> fromTraces (traceTypeName main) ["marker", "color"]
            <|> (nonEmpty . mapMaybe decode =<< templateArray st.tmpl ["layout", "colorway"]),
      symbolSeq =
        fromMaybe [SymbolCircle, SymbolDiamond, SymbolSquare, SymbolX, SymbolCross] $
          (nonEmpty =<< st.o.symbolSequence) <|> fromTraces "scatter" ["marker", "symbol"],
      dashSeq =
        fromMaybe ["solid", "dot", "dash", "longdash", "dashdot", "longdashdot"] $
          (nonEmpty =<< st.o.lineDashSequence) <|> fromTraces "scatter" ["line", "dash"],
      patternSeq =
        fromMaybe [FillpatternShapeNone, FillpatternShapeSlash, FillpatternShapeBackslash, FillpatternShapeX, FillpatternShapePlus, FillpatternShapeDot] $
          (nonEmpty =<< st.o.patternShapeSequence) <|> fromTraces "bar" ["marker", "pattern", "shape"]
    }
  where
    -- An attribute of the template's traces of a type.
    fromTraces :: (FromJSON a) => Text -> [Text] -> Maybe [a]
    fromTraces ty path = nonEmpty (mapMaybe (decode <=< valueAt path) (fromMaybe [] (templateArray st.tmpl ["data", ty])))
    decode :: (FromJSON a) => Value -> Maybe a
    decode v = case fromJSON v of
      Success a -> Just a
      Error _ -> Nothing
    nonEmpty xs = if null xs then Nothing else Just xs

-- | The continuous colour scale: the option's, or the template's, or
-- viridis.
continuousScaleFor :: Template -> Opts c t m -> [Color]
continuousScaleFor tmpl o = case (o.colorContinuousScale, sequentialStops tmpl) of
  (Just cs, _) -> cs
  (Nothing, []) -> Sequential.viridis
  (Nothing, cs) -> cs

-- | The colours of the template's sequential colour scale.
sequentialStops :: Template -> [Color]
sequentialStops t = [ColorString c | Array s <- fromMaybe [] (templateArray t ["layout", "colorscale", "sequential"]), String c <- drop 1 (toList s)]
