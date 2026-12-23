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
    object',

    -- * Patches
    Patch,
    setP,
    getP,
    applyPatch,
    opt,

    -- * The state of a chart
    St (..),
    Descriptor (..),
    ColorUse (..),
    ColorTarget (..),
    LoneAxis (..),
    Orders,
    label,
    optLabel,
    decoratedLabel,
    jsonStr,

    -- * Templates
    templateAt,
    templateTraces,
    applyDefaults,
    continuousScaleFor,
  )
where

import Control.Applicative ((<|>))
import Data.Aeson (ToJSON, Value (..), toJSON)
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

object' :: [(Text, Value)] -> Value
object' kvs = Object (KM.fromList [(Key.fromText k, v) | (k, v) <- kvs])

tshow :: (Show a) => a -> Text
tshow = T.pack . show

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

-- | An option's value, or null to leave its attribute unset.
opt :: (ToJSON a) => Maybe a -> Value
opt = maybe Null toJSON

-- * The state of a chart

-- | Everything plotly.py keeps in its @args@, by the column names.
data St = St
  { o :: Opts Text Text MarginalKind,
    table :: DataFrame,
    descriptor :: Descriptor,
    -- | Whether the chart takes an option, as plotly.py's @"x" in args@.
    has :: Text -> Bool,
    -- | Whether a histogram function is among the options, and which.
    histfuncArg :: Maybe (Maybe Histfunc),
    histnormArg :: Maybe Text,
    -- | The orientation, if the chart takes one; set while inferring.
    orient :: Maybe Orientation,
    -- | Whether the colour column is drawn by a colour scale.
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

-- | What sets a chart apart from the others.
data Descriptor = Descriptor
  { -- | The main trace's type.
    trace :: TraceType,
    -- | Options the chart always has, which are not in its 'ChartOptions'
    -- because its builder sets them.
    builtinOptions :: [Text],
    -- | What to do to the data before drawing it: plotly.py's
    -- @build_dataframe@ and @process_dataframe_*@.
    prepare :: St -> St,
    -- | What to do to each group's rows before drawing them.
    groupData :: St -> [Row] -> [Row],
    colorUse :: ColorUse,
    -- | Which axis, set alone, makes the chart horizontal; 'Nothing' if it
    -- has no orientation.
    horizontalWith :: Maybe LoneAxis,
    -- | The main trace's attributes that don't come from columns.
    tracePatch :: St -> Patch,
    layoutPatch :: St -> Patch,
    -- | Whether traces are in legend groups, by category.
    legendGroups :: Bool,
    -- | Set the axes, scenes, polar plots or maps, as plotly.py's
    -- @configure_axes@ does.
    axes :: St -> Orders -> GridInfo -> Figure 'NoGrid -> Figure 'NoGrid
  }

-- | How a chart uses its colour column.
data ColorUse
  = -- | A trace per category.
    ByCategory ColorTarget
  | -- | By a colour scale for a column of numbers, or else a trace per
    -- category, by markers.
    ByKind
  | -- | Always by a colour scale.
    ByScale
  | -- | A colour per sector: by category, or by a colour scale for a column
    -- of numbers if 'True'.
    BySector Bool
  | -- | No colour column: a colour scale of the z values.
    ByZ

-- | What the colour of a category colours.
data ColorTarget = ColorMarkers | ColorLines
  deriving stock (Eq, Show)

-- | Which axis has a column when the other has none.
data LoneAxis = OnlyX | OnlyY
  deriving stock (Eq, Show)

-- | The order of each column's categories.
type Orders = [(Text, [Value])]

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
            l3 = case st.o.barnorm of
              Just bn -> l2 <> " (normalized as " <> jsonStr bn <> ")"
              Nothing -> l2
         in Just l3
  _ -> label st <$> c
  where
    orig = maybe "None" (label st) c

-- | An enumeration's value, as text.
jsonStr :: (ToJSON a) => a -> Text
jsonStr a = case toJSON a of
  String t -> t
  v -> pyStr v

-- * Templates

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
            <|> nonEmpty (mapMaybe (`valueAt` ["marker", "color"]) (templateTraces st.tmpl (traceTypeName st.descriptor.trace)))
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

-- | The colours of the template's sequential colour scale.
sequentialStops :: Template -> [Color]
sequentialStops t = case templateAt t ["layout", "colorscale", "sequential"] of
  Just (Array stops) -> [ColorString c | Array s <- toList stops, String c <- drop 1 (toList s)]
  _ -> []
