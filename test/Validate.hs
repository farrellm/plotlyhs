{-# LANGUAGE OverloadedStrings #-}

-- | Checks figure JSON against plotly.js's @plot-schema.json@: that every key
-- is an attribute, every container an object or an array of objects, and
-- every value one its attribute accepts. The rules follow plotly.js's own
-- coercion (@src/lib/coerce.js@), as @Plotly.validate@ does, but only the
-- parts that need no defaults: what plotly.js drops while supplying them
-- (an axis no trace uses, an attribute another one turns off) is not
-- checked. CI runs @Plotly.validate@ itself as well
-- (@scripts/validate-plotly.js@).
--
-- It is stricter than plotly.js in a few places, where plotlyhs should never
-- emit what plotly.js tolerates: a schema's meta keys (@editType@, @role@)
-- are not attributes, an array given to an @arrayOk@ attribute is checked
-- element by element, and numbers are never strings.
module Validate
  ( Schema,
    readSchema,
    Issue (..),
    validateFigure,
    validateTrace,
    validateLayout,
  )
where

import Control.Monad (guard)
import Data.Aeson (Object, Value (..), eitherDecodeFileStrict)
import Data.Aeson.Key (Key)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Char (isDigit, isHexDigit, isSpace)
import Data.Foldable (asum, toList)
import Data.List (nub)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Scientific (Scientific, isInteger)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read qualified as TR

-- | The parts of the schema a figure is checked against.
data Schema = Schema
  { -- | Each trace type's attributes.
    schemaTraces :: KM.KeyMap Object,
    -- | The layout's attributes, with every trace type's layout attributes
    -- merged in, as plotlyhs's @Layout@ has them.
    schemaLayout :: Object,
    schemaConfig :: Object,
    -- | The attributes of an entry of @frames@.
    schemaFrame :: Object
  }

readSchema :: FilePath -> IO Schema
readSchema file = do
  v <- eitherDecodeFileStrict file >>= either fail pure
  either fail pure (parseSchema v)

parseSchema :: Value -> Either String Schema
parseSchema v = do
  traces <- objectAt ["traces"] v
  traceDefs <- traverse (objectAt ["attributes"]) traces
  layout <- objectAt ["layout", "layoutAttributes"] v
  config <- objectAt ["config"] v
  frameDef <- objectAt ["frames", "items", "frames_entry"] v
  let traceLayout = mapMaybe traceLayoutAttrs (KM.elems traces)
  pure
    Schema
      { schemaTraces = traceDefs,
        schemaLayout = foldl mergeInto layout traceLayout,
        schemaConfig = config,
        schemaFrame = frameDef
      }
  where
    -- A trace type's layout attributes, and the layout object they belong
    -- in: a polar trace's go in @polar@, as plotly.js merges them.
    traceLayoutAttrs t = do
      attrs <- either (const Nothing) Just (objectAt ["layoutAttributes"] t)
      pure (either (const Nothing) Just (stringAt ["attributes", "subplot", "dflt"] t), attrs)
    mergeInto layout (Nothing, attrs) = KM.union layout attrs
    mergeInto layout (Just subplot, attrs) = case KM.lookup (Key.fromText subplot) layout of
      Just (Object o) -> KM.insert (Key.fromText subplot) (Object (KM.union o attrs)) layout
      _ -> layout

objectAt :: [Key] -> Value -> Either String Object
objectAt path v = case at path v of
  Just (Object o) -> Right o
  _ -> Left ("plot-schema.json has no object at " <> show path)

stringAt :: [Key] -> Value -> Either String Text
stringAt path v = case at path v of
  Just (String s) -> Right s
  _ -> Left ("plot-schema.json has no string at " <> show path)

at :: [Key] -> Value -> Maybe Value
at [] v = Just v
at (k : ks) (Object o) = KM.lookup k o >>= at ks
at _ _ = Nothing

-- | A problem with the value at a path, such as @data[0].marker.color@.
data Issue = Issue {issuePath :: Text, issueProblem :: Text}
  deriving stock (Eq, Show)

data Seg = Field Key | Index Int

render :: [Seg] -> Text
render = T.concat . zipWith seg [0 :: Int ..]
  where
    seg 0 (Field k) = Key.toText k
    seg _ (Field k) = "." <> Key.toText k
    seg _ (Index i) = "[" <> T.pack (show i) <> "]"

issue :: [Seg] -> Text -> [Issue]
issue path problem = [Issue (render path) problem]

-- | Checks plotly's figure JSON: @data@, @layout@, @config@ and @frames@.
validateFigure :: Schema -> Value -> [Issue]
validateFigure s (Object o) = concatMap part (KM.toList o)
  where
    part ("data", Array ts) = concat (zipWith (\i t -> trace s [Field "data", Index i] t) [0 ..] (toList ts))
    part ("layout", l) = container (schemaLayout s) [Field "layout"] l
    part ("config", c) = container (schemaConfig s) [Field "config"] c
    part ("frames", Array fs) = concat (zipWith (frame s traceTypes) [0 ..] (toList fs))
    part (k, v) = issue [Field k] ("not part of a figure, or not of the right kind: " <> describe v)
    traceTypes = case KM.lookup "data" o of
      Just (Array ts) -> [fromMaybe "scatter" (traceType t) | t <- toList ts]
      _ -> []
validateFigure _ v = issue [] ("a figure must be an object, not " <> describe v)

-- | Checks one trace, as it appears in @data@.
validateTrace :: Schema -> Value -> [Issue]
validateTrace s = trace s []

-- | Checks a layout.
validateLayout :: Schema -> Value -> [Issue]
validateLayout s = container (schemaLayout s) []

traceType :: Value -> Maybe Text
traceType (Object t) | Just (String ty) <- KM.lookup "type" t = Just ty
traceType _ = Nothing

trace :: Schema -> [Seg] -> Value -> [Issue]
trace s path (Object o) = case KM.lookup "type" o of
  Nothing -> typed "scatter"
  Just (String ty) -> typed ty
  Just v -> issue (path <> [Field "type"]) ("not a trace type: " <> describe v)
  where
    typed ty = case KM.lookup (Key.fromText ty) (schemaTraces s) of
      Nothing -> issue (path <> [Field "type"]) ("not a trace type: " <> ty)
      Just attrs -> container attrs path (Object (KM.delete "type" o))
trace _ path v = issue path ("a trace must be an object, not " <> describe v)

-- | A frame's traces are partial: one without a type has the type of the
-- trace it changes (by @traces@, or else by position).
frame :: Schema -> [Text] -> Int -> Value -> [Issue]
frame s types i (Object o) = concatMap part (KM.toList o)
  where
    path = [Field "frames", Index i]
    part ("data", Array ts) = concat (zipWith3 frameTrace [0 ..] targets (toList ts))
    part ("layout", l) = container (schemaLayout s) (path <> [Field "layout"]) l
    part (k, v) = container (schemaFrame s) path (Object (KM.singleton k v))
    targets = case KM.lookup "traces" o of
      -- Keep one target per entry, so a bad entry does not shift the rest.
      Just (Array ns) -> [case x of Number n -> truncate n; _ -> -1 | x <- toList ns] <> repeat (-1)
      _ -> [0 ..]
    frameTrace j target t@(Object to)
      | KM.member "type" to = trace s (path <> [Field "data", Index j]) t
      | target >= 0,
        target < length types =
          trace s (path <> [Field "data", Index j]) (Object (KM.insert "type" (String (types !! target)) to))
    frameTrace j _ t = trace s (path <> [Field "data", Index j]) t
frame _ _ i v = issue [Field "frames", Index i] ("a frame must be an object, not " <> describe v)

-- | Checks an object's keys against a container in the schema.
container :: Object -> [Seg] -> Value -> [Issue]
container node path (Object o) = concatMap child (KM.toList o)
  where
    child (k, v) = case attribute node k of
      Nothing -> issue (path <> [Field k]) "not part of the schema"
      Just def -> checkAttr def (path <> [Field k]) v
container _ path v = issue path ("expected an object, got " <> describe v)

-- | The attribute a key names: one of the container's, or, for @xaxis2@ and
-- the like, one marked @_isSubplotObj@. The schema's meta keys
-- (@editType@, @role@, @items@, …) are not attributes.
attribute :: Object -> Key -> Maybe Object
attribute node k = case KM.lookup k node of
  Just (Object d) | isAttribute d -> Just d
  _ -> do
    (base, _) <- splitCounter (Key.toText k)
    Object d <- KM.lookup (Key.fromText base) node
    guard (KM.lookup "_isSubplotObj" d == Just (Bool True))
    pure d
  where
    isAttribute d = KM.member "valType" d || KM.lookup "role" d == Just (String "object")

-- | Splits @xaxis12@ into @xaxis@ and @12@. The number is never 0 or 1.
splitCounter :: Text -> Maybe (Text, Text)
splitCounter t = do
  let (base, n) = T.span (not . isDigit) t
  guard (not (T.null base) && validCounter n && not (T.null n))
  pure (base, n)

-- | @([2-9]|[1-9][0-9]+)?@
validCounter :: Text -> Bool
validCounter n = case T.unpack n of
  "" -> True
  [c] -> c >= '2' && c <= '9'
  c : cs -> c >= '1' && c <= '9' && all isDigit cs

checkAttr :: Object -> [Seg] -> Value -> [Issue]
checkAttr def path v
  | Just (String ty) <- KM.lookup "valType" def = leaf ty def path v
  | Just (Object items) <- KM.lookup "items" def,
    [Object item] <- KM.elems items =
      case v of
        Array es -> concat (zipWith (\i e -> container item (path <> [Index i]) e) [0 ..] (toList es))
        _ -> issue path ("expected an array of objects, got " <> describe v)
  | otherwise = container def path v

leaf :: Text -> Object -> [Seg] -> Value -> [Issue]
leaf ty def path v
  | arrayOk, Array es <- v = concat (zipWith (\i e -> element (path <> [Index i]) e) [0 ..] (toList es))
  | otherwise = maybe [] (issue path) (valid ty def v)
  where
    arrayOk = KM.lookup "arrayOk" def == Just (Bool True)
    -- In an array, a missing value is null, and a colour can be a number
    -- for a colour scale to map.
    element _ Null = []
    element _ (Number _) | ty == "color" = []
    element p e = maybe [] (issue p) (valid ty def e)

-- | Why the value is not one the attribute accepts, if it is not.
valid :: Text -> Object -> Value -> Maybe Text
valid ty def v = case ty of
  "any" -> Nothing
  "data_array" -> case v of
    Array _ -> Nothing
    _ -> bad "an array"
  "boolean" -> case v of
    Bool _ -> Nothing
    _ -> bad "a boolean"
  "number" -> case v of
    Number n -> inRange n
    _ -> bad "a number"
  "integer"
    | v `elem` extras -> Nothing
    | Number n <- v, isInteger n -> inRange n
    | otherwise -> bad "an integer"
  "angle" -> case v of
    Number _ -> Nothing
    String "auto" -> Nothing
    _ -> bad "an angle"
  "string" -> case v of
    String s
      | flag "noBlank", T.null s -> bad "a string that is not blank"
      | otherwise -> Nothing
    Number _ | not (flag "strict") -> Nothing
    _ -> bad "a string"
  "color" -> case v of
    String s | isColor s -> Nothing
    _ -> bad "a colour"
  "colorlist" -> case v of
    Array cs | not (null cs), all colorValue cs -> Nothing
    _ -> bad "a non-empty list of colours"
  "colorscale" -> case v of
    String s | s `elem` colorscaleNames -> Nothing
    Array stops | validScale (toList stops) -> Nothing
    _ -> bad "a colour scale"
  "enumerated" ->
    let v' = if flag "coerceNumber" then numberFromString v else v
     in if any (enumMatches v') (listOf "values") then Nothing else bad ("one of " <> showValues)
  "flaglist"
    | v `elem` extras -> Nothing
    | String s <- v,
      fs <- T.splitOn "+" s,
      all ((`elem` listOf "flags") . String) fs,
      nub fs == fs ->
        Nothing
    | otherwise -> bad "flags joined by +"
  "subplotid" -> case v of
    String s | s `elem` [d | Just (String d) <- [KM.lookup "dflt" def]] -> Nothing
    String s
      | Just (String d) <- KM.lookup "dflt" def,
        Just n <- T.stripPrefix d s,
        validCounter n ->
          Nothing
    String s | Just (String re) <- KM.lookup "regex" def, regexMatches re s -> Nothing
    _ -> bad "a subplot id"
  "info_array" -> infoArray def v
  _ -> Just ("has a valType this check does not know: " <> ty)
  where
    bad what = Just ("expected " <> what <> ", got " <> describe v)
    flag k = KM.lookup k def == Just (Bool True)
    extras = listOf "extras"
    listOf k = case KM.lookup k def of
      Just (Array xs) -> toList xs
      _ -> []
    showValues = case splitAt 8 (listOf "values") of
      (vs, []) -> T.intercalate ", " (map describe vs)
      (vs, more) -> T.intercalate ", " (map describe vs) <> " (and " <> T.pack (show (length more)) <> " more)"
    inRange n
      | Just lo <- bound "min", n < lo = bad ("a number ≥ " <> T.pack (show lo))
      | Just hi <- bound "max", n > hi = bad ("a number ≤ " <> T.pack (show hi))
      | otherwise = Nothing
    bound k = case KM.lookup k def of
      Just (Number b) -> Just b
      _ -> Nothing

-- | An enumerated value matches a value, or a value that is a regex.
enumMatches :: Value -> Value -> Bool
enumMatches v (String re)
  | T.length re > 2,
    T.head re == '/',
    T.last re == '/' = case v of
      String s -> regexMatches re s
      _ -> False
enumMatches v e = v == e

numberFromString :: Value -> Value
numberFromString (String s) | Right (n, "") <- TR.signed TR.rational s = Number (n :: Scientific)
numberFromString v = v

-- | plotly.js's @info_array@: a fixed list (unless @freeLength@) of values,
-- each checked by its item, in one or two dimensions. A missing value is
-- null.
infoArray :: Object -> Value -> Maybe Text
infoArray def v = case v of
  Array xs -> check (toList xs)
  _ -> Just ("expected an array, got " <> describe v)
  where
    freeLength = KM.lookup "freeLength" def == Just (Bool True)
    twoD = case KM.lookup "dimensions" def of
      Just (Number 2) -> const True
      Just (String "1-2") -> \case
        Array _ : _ -> True
        _ -> False
      _ -> const False
    items = KM.lookup "items" def
    check xs
      | twoD xs = firstJust (zipWith row [0 ..] xs)
      | otherwise = row1 (itemList items) xs
    row i (Array ys) = row1 (rowItems i) (toList ys)
    row _ y = Just ("expected an array of arrays, got " <> describe y)
    rowItems i = case items of
      Just (Array rows) | (Array r : _) <- drop i (toList rows) -> Just (map Just (toList r))
      Just (Array rows) | (Array _ : _) <- toList rows -> Just []
      _ -> itemList items
    -- The item for each position: a list of them, or one for every position.
    itemList (Just (Array is)) = Just (map Just (toList is))
    itemList _ = Nothing
    row1 Nothing ys = firstJust (map (element (items >>= asObject)) ys)
    row1 (Just is) ys
      | not freeLength, length ys /= length is = Just ("expected " <> T.pack (show (length is)) <> " values, got " <> T.pack (show (length ys)))
      | length ys > length is = Just ("expected at most " <> T.pack (show (length is)) <> " values, got " <> T.pack (show (length ys)))
      | otherwise = firstJust (zipWith element (map (>>= asObject) is) ys)
    element _ Null = Nothing
    element (Just item) y | Just (String ty) <- KM.lookup "valType" item = valid ty item y
    element _ _ = Just "has an item the schema does not describe"
    asObject (Object o) = Just o
    asObject _ = Nothing
    firstJust = asum

-- | A colour scale given as stops: at least two @[position, colour]@ pairs,
-- the positions running from 0 to 1 without going back.
validScale :: [Value] -> Bool
validScale stops =
  length stops >= 2
    && all colorPair pairs
    && fmap fst (take 1 pairs) == [0]
    && fmap fst (take 1 (reverse pairs)) == [1]
    && and (zipWith (<=) ps (drop 1 ps))
    && length pairs == length stops
  where
    pairs = [(p, c) | Array s <- stops, [Number p, c] <- [toList s]]
    ps = map fst pairs
    colorPair (_, c) = colorValue c

colorValue :: Value -> Bool
colorValue (String s) = isColor s
colorValue _ = False

-- | The colour scales plotly.js knows by name.
colorscaleNames :: [Text]
colorscaleNames =
  ["Greys", "YlGnBu", "Greens", "YlOrRd", "Bluered", "RdBu", "Reds", "Blues", "Picnic", "Rainbow", "Portland", "Jet", "Hot", "Blackbody", "Earth", "Electric", "Viridis", "Cividis"]

-- | A colour as plotly.js's tinycolor reads one: a CSS name, a hex code, or
-- @rgb@, @rgba@, @hsl@, @hsla@, @hsv@ or @hsva@ of three or four numbers.
isColor :: Text -> Bool
isColor raw
  | Just hex <- T.stripPrefix "#" s = T.length hex `elem` [3, 4, 6, 8] && T.all isHexDigit hex
  | s `Set.member` cssColors = True
  | otherwise = case T.breakOn "(" s of
      (fn, rest)
        | fn `elem` ["rgb", "rgba", "hsl", "hsla", "hsv", "hsva"],
          Just inner <- T.stripPrefix "(" rest >>= T.stripSuffix ")" . T.stripEnd,
          args <- filter (not . T.null) (T.split (\c -> c == ',' || isSpace c) inner),
          length args `elem` [3, 4] ->
            all isNumberArg args
      _ -> False
  where
    s = T.toLower (T.strip raw)
    -- tinycolor reads CSS numbers, which may start with a point (@.5@).
    isNumberArg a = case TR.signed TR.rational (leadingZero (fromMaybe a (T.stripSuffix "%" a))) of
      Right (_ :: Double, "") -> True
      _ -> False
    leadingZero n = case T.uncons n of
      Just (c, rest) | c `elem` ['+', '-'] -> T.cons c (leadingZero rest)
      Just ('.', _) -> "0" <> n
      _ -> n

cssColors :: Set.Set Text
cssColors =
  Set.fromList . T.words $
    "transparent aliceblue antiquewhite aqua aquamarine azure beige bisque black blanchedalmond blue \
    \blueviolet brown burlywood cadetblue chartreuse chocolate coral cornflowerblue cornsilk crimson cyan \
    \darkblue darkcyan darkgoldenrod darkgray darkgreen darkgrey darkkhaki darkmagenta darkolivegreen \
    \darkorange darkorchid darkred darksalmon darkseagreen darkslateblue darkslategray darkslategrey \
    \darkturquoise darkviolet deeppink deepskyblue dimgray dimgrey dodgerblue firebrick floralwhite \
    \forestgreen fuchsia gainsboro ghostwhite gold goldenrod gray green greenyellow grey honeydew hotpink \
    \indianred indigo ivory khaki lavender lavenderblush lawngreen lemonchiffon lightblue lightcoral \
    \lightcyan lightgoldenrodyellow lightgray lightgreen lightgrey lightpink lightsalmon lightseagreen \
    \lightskyblue lightslategray lightslategrey lightsteelblue lightyellow lime limegreen linen magenta \
    \maroon mediumaquamarine mediumblue mediumorchid mediumpurple mediumseagreen mediumslateblue \
    \mediumspringgreen mediumturquoise mediumvioletred midnightblue mintcream mistyrose moccasin \
    \navajowhite navy oldlace olive olivedrab orange orangered orchid palegoldenrod palegreen \
    \paleturquoise palevioletred papayawhip peachpuff peru pink plum powderblue purple rebeccapurple red \
    \rosybrown royalblue saddlebrown salmon sandybrown seagreen seashell sienna silver skyblue slateblue \
    \slategray slategrey snow springgreen steelblue tan teal thistle tomato turquoise violet wheat white \
    \whitesmoke yellow yellowgreen"

-- | Matches the schema's regexes, which are all of plotly.js's counter
-- form: literal text, @([2-9]|[1-9][0-9]+)?@, and optional literal groups,
-- between @/^@ and @$/@ (@/^x([2-9]|[1-9][0-9]+)?( domain)?$/@). Another
-- regex is an error, so a new form in a new plotly.js is noticed.
regexMatches :: Text -> Text -> Bool
regexMatches re s = case parseRegex re of
  Just parts -> matches parts s
  Nothing -> error ("Validate: a regex this check cannot read: " <> T.unpack re)

data Part = Lit Text | Counter | Optional Text

parseRegex :: Text -> Maybe [Part]
parseRegex re = T.stripPrefix "/^" re >>= T.stripSuffix "$/" >>= go
  where
    go t
      | T.null t = Just []
      | Just rest <- T.stripPrefix "([2-9]|[1-9][0-9]+)?" t = (Counter :) <$> go rest
      | Just rest <- T.stripPrefix "(" t,
        (inner, after) <- T.breakOn ")?" rest,
        Just rest' <- T.stripPrefix ")?" after,
        plain inner =
          (Optional inner :) <$> go rest'
      | (lit, rest) <- T.span plainChar t, not (T.null lit) = (Lit lit :) <$> go rest
      | otherwise = Nothing
    plain = T.all plainChar
    plainChar c = c `notElem` ("()[]|?*+.\\^${}" :: String)

matches :: [Part] -> Text -> Bool
matches [] s = T.null s
matches (Lit l : ps) s = maybe False (matches ps) (T.stripPrefix l s)
matches (Optional l : ps) s = matches ps s || maybe False (matches ps) (T.stripPrefix l s)
matches (Counter : ps) s =
  or [matches ps rest | n <- [0 .. T.length (T.takeWhile isDigit s)], let (c, rest) = T.splitAt n s, validCounter c]

-- | A short description of a value, for a message.
describe :: Value -> Text
describe = \case
  Object _ -> "an object"
  Array _ -> "an array"
  String s -> T.pack (show (T.unpack (T.take 40 s)))
  Number n -> T.pack (show n)
  Bool b -> T.toLower (T.pack (show b))
  Null -> "null"
