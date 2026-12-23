{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Reads plotly.js's @plot-schema.json@ into a tree of objects and typed
-- attributes.
module PlotlyGen.Schema
  ( Schema (..),
    TraceDef (..),
    Subplot (..),
    NamedKindDef (..),
    ObjDef (..),
    Child (..),
    Leaf (..),
    HsType (..),
    AxisDim (..),
    AxisLink (..),
    EnumVal (..),
    Payload (..),
    EnumKey (..),
    readSchema,
    objPathText,
    allObjects,
    objectsIn,
    allLeaves,
    enumsIn,
    boolExtras,
  )
where

import Control.Monad (foldM, forM, guard, unless, when)
import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Char (isLetter)
import Data.List (find, nub, tails)
import Data.Maybe (catMaybes)
import Data.Scientific (Scientific)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | What the generator reads from the schema.
data Schema = Schema
  { schemaTraces :: [TraceDef],
    -- | The kinds of subplot with ids, in the order of @namedKindNames@.
    schemaNamedKinds :: [NamedKindDef],
    schemaLayout :: ObjDef,
    schemaConfig :: ObjDef,
    schemaFrame :: ObjDef,
    schemaAnimation :: ObjDef
  }

-- | A trace type and its attributes.
data TraceDef = TraceDef
  { -- | The trace's @type@, e.g. @scatter@.
    traceName :: Text,
    traceDoc :: Maybe Text,
    -- | The kind of subplot it is drawn on; 'Nothing' for a trace with no
    -- subplot of its own (@splom@ makes its own axes).
    traceSubplot :: Maybe (Subplot NamedKindDef),
    traceAttrs :: ObjDef
  }

-- | A kind of subplot, naming a kind with ids by @k@.
data Subplot k
  = -- | Cartesian x and y axes.
    OnXY
  | -- | A rectangle of the plot area, the trace's @domain@.
    OnDomain
  | -- | A kind whose subplots have ids.
    OnNamed k
  deriving stock (Functor, Foldable, Traversable)

-- | A kind of subplot whose subplots have ids (@scene@, @scene2@, …).
data NamedKindDef = NamedKindDef
  { -- | The layout key of its subplots, and their ids' prefix: @scene@.
    nkKey :: Text,
    -- | The trace attribute naming a trace's subplot: the key, or
    -- @subplot@, whose default is the key.
    nkAttr :: Text,
    -- | The name of a grid cell holding one: @Scene@.
    nkCell :: Text,
    -- | Haddock text, a noun phrase: @a 3D \@scene\@@.
    nkDoc :: Text
  }

-- | What the schema doesn't say about the kinds of subplot with ids, by
-- layout key: each one's cell name ('nkCell') and documentation ('nkDoc').
-- The kinds traces are drawn on must be exactly these keys.
namedKindNames :: [(Text, Text -> NamedKindDef)]
namedKindNames =
  [ named "scene" "Scene" "a 3D @scene@",
    named "geo" "Geo" "a @geo@ map",
    named "polar" "Polar" "a @polar@ subplot",
    named "ternary" "Ternary" "a @ternary@ subplot",
    -- Not Map, which would clash with Data.Map.
    named "map" "TileMap" "a tile @map@",
    named "smith" "Smith" "a @smith@ chart"
  ]
  where
    named key cell doc = (key, \attr -> NamedKindDef key attr cell doc)

-- | Trace attributes holding a subplot id that don't place the trace: they
-- only share the numbering (@coloraxis2@, @legend2@). The schema doesn't
-- tell these apart from the ids that place a trace.
sharedIds :: [Text]
sharedIds = ["coloraxis", "legend"]

-- | The end of an error about a subplot id, in case it is a new one that
-- belongs in 'sharedIds'.
sharedIdHint :: String
sharedIdHint = " (if an id only shares the numbering of a layout object, as legend does, add it to sharedIds)"

-- | An object in the attribute tree. Its path names it: @["scatter", "marker"]@.
data ObjDef = ObjDef
  { objPath :: [Text],
    objChildren :: [Child]
  }

-- | An entry of an object: an attribute, an object, or an array of objects.
data Child
  = -- | An attribute holding a value.
    CLeaf Text Leaf
  | -- | A nested object. 'True' marks a subplot object (@xaxis@, @scene@,
    -- …), which may also appear as @xaxis2@, @xaxis3@, ….
    CObject Text (Maybe Text) Bool ObjDef
  | -- | An array of objects, such as @layout.annotations@.
    CArray Text (Maybe Text) ObjDef

-- | An attribute holding a value.
data Leaf = Leaf
  { leafType :: HsType,
    leafDoc :: Maybe Text,
    leafDefault :: Maybe Value,
    leafMin :: Maybe Value,
    leafMax :: Maybe Value
  }

-- | The Haskell type of an attribute's value.
data HsType
  = TDouble
  | TInt
  | TBool
  | TText
  | TValue
  | TColor
  | TColorscale
  | TDataArray
  | TSubplotId
  | -- | A cartesian axis: a trace's @xaxis@ or @yaxis@.
    TAxisId AxisDim
  | -- | An @xref@ or @yref@: the paper, an axis, or an axis's domain.
    TAxisRef AxisDim
  | -- | Another value linking to cartesian axes, typed by hand in
    -- @Graphics.Plotly.Types@ (see @axisLink@).
    TAxisLink AxisLink
  | TAngle
  | TEnum EnumKey [EnumVal]
  | TFlags EnumKey [EnumVal]
  | TArrayOk HsType
  | TTuple [HsType]
  | TList HsType
  | -- | A sequence of objects, reached with @objects@: traces, which are
    -- added at the end one at a time.
    TSeq HsType
  | -- | A type named outright, for the few attributes typed by hand.
    TNamed Text
  deriving stock (Eq, Show)

-- | Which cartesian axes an 'TAxisId', 'TAxisRef' or 'AxisLink' is of.
data AxisDim = AxisX | AxisY
  deriving stock (Eq, Ord, Show)

-- | The axis's letter: @"x"@ or @"y"@.
axisLetter :: AxisDim -> Text
axisLetter = \case
  AxisX -> "x"
  AxisY -> "y"

-- | A type of @Graphics.Plotly.Types@ linking to cartesian axes, with the
-- dimension it takes, if it takes one.
data AxisLink
  = -- | An axis's @anchor@: @AxisAnchor@.
    LinkAnchor AxisDim
  | -- | An annotation's @axref@ or @ayref@: @ArrowRef@.
    LinkArrowRef AxisDim
  | -- | A grid's @xaxes@ or @yaxes@: @GridAxis@.
    LinkGridAxis AxisDim
  | -- | A grid's @subplots@: @GridSubplot@.
    LinkGridSubplot
  | -- | An axis's @matches@: @SomeAxisId@.
    LinkSomeAxisId
  | -- | An axis's @scaleanchor@: @ScaleAnchor@.
    LinkScaleAnchor
  deriving stock (Eq, Show)

-- | A value of an enumeration or flag list, as JSON gives it.
data EnumVal = VBool Bool | VNum Scientific | VStr Text
  deriving stock (Eq, Ord, Show)

-- | The non-constant alternative of an enumeration.
data Payload
  = -- | An integer, for an @integer@ attribute with @extras@.
    PInt
  | -- | A number, for a @number@ attribute with @extras@.
    PNumber
  deriving stock (Eq, Ord, Show)

-- | Identifies an enumeration: the same values and payload, used anywhere in
-- the schema, give the same Haskell type.
data EnumKey = EnumKey
  { ekFlags :: Bool,
    ekValues :: Set EnumVal,
    -- | For a flag list, the values that stand alone rather than combine.
    ekExtras :: Set EnumVal,
    ekPayload :: Maybe Payload,
    -- | Other ways plotly.js spells the values, which are decoded but never
    -- encoded, with the value each stands for.
    ekAliases :: [(EnumVal, EnumVal)]
  }
  deriving stock (Eq, Ord, Show)

-- | An object's path, dotted: @scatter.marker@.
objPathText :: ObjDef -> Text
objPathText = T.intercalate "." . objPath

-- | Read the schema, or say what in it the generator does not understand.
readSchema :: Value -> Either String Schema
readSchema schema = do
  traces <- objectAt ["traces"] schema
  layoutAttrs <- objectAt ["layout", "layoutAttributes"] schema
  configAttrs <- objectAt ["config"] schema
  frameAttrs <- objectAt ["frames", "items", "frames_entry"] schema
  animationAttrs <- objectAt ["animation"] schema
  parsed <- forM (KM.toList traces) $ \(k, v) -> do
    let name = Key.toText k
    obj <- parseObj [name] =<< objectAt ["attributes"] v
    placement <- tracePlacement name obj
    pure (name, v, obj, placement)
  kinds <- namedKinds [p | (_, _, _, Just p) <- parsed]
  traceDefs <- forM parsed $ \(name, v, obj, placement) -> do
    subplot <- traverse (traverse (namedKind kinds name)) placement
    pure
      TraceDef
        { traceName = name,
          traceDoc = either (const Nothing) Just (objectAt ["meta"] v) >>= descriptionOf,
          traceSubplot = subplot,
          traceAttrs = obj
        }
  -- Trace types add layout attributes (barmode, boxgap, …). A trace type
  -- drawn on subplots of its own kind (barpolar, whose @subplot@ defaults to
  -- @polar@) adds them to each of those subplots, as plotly.js does.
  let traceLayoutAttrs =
        [ (dest, (Key.toText k, a))
        | v <- KM.elems traces,
          let dest = either (const Nothing) Just (objectAt ["attributes", "subplot"] v) >>= textAt "dflt",
          Right o <- [objectAt ["layoutAttributes"] v],
          (k, a) <- KM.toList o
        ]
      into dest = [a | (d, a) <- traceLayoutAttrs, d == dest]
      subplots = nub [d | (Just d, _) <- traceLayoutAttrs]
  layoutAttrs' <- mergeAttrs [] layoutAttrs (into Nothing)
  layoutAttrs'' <- foldM (mergeSubplot (into . Just)) layoutAttrs' subplots
  layout <- overrideLayout <$> parseObj ["layout"] layoutAttrs''
  config <- parseObj ["config"] configAttrs
  frame <- overrideFrame <$> parseObj ["frame"] frameAttrs
  animation <- parseObj ["animation"] animationAttrs
  let s = Schema traceDefs kinds layout config frame animation
      paths = map objPath (allObjects s)
  when (length (nub paths) /= length paths) $
    Left "two objects share a path"
  pure s

-- | Add trace-contributed attributes to a subplot object of the layout.
mergeSubplot :: (Text -> [(Text, Value)]) -> KeyMap Value -> Text -> Either String (KeyMap Value)
mergeSubplot attrs layout subplot = case KM.lookup (Key.fromText subplot) layout of
  Just (Object o) -> do
    o' <- mergeAttrs [subplot] o (attrs subplot)
    pure (KM.insert (Key.fromText subplot) (Object o') layout)
  _ -> Left ("layout has no " <> T.unpack subplot <> " object for trace layout attributes")

-- | Add trace-contributed attributes to an object. An attribute contributed
-- twice must be defined the same way both times.
mergeAttrs :: [Text] -> KeyMap Value -> [(Text, Value)] -> Either String (KeyMap Value)
mergeAttrs path = foldl step . Right
  where
    step acc (k, v) = do
      o <- acc
      case KM.lookup (Key.fromText k) o of
        Nothing -> pure (KM.insert (Key.fromText k) v o)
        Just v' -> do
          unless (withoutDoc v == withoutDoc v') $
            Left ("conflicting definitions of layout attribute " <> T.unpack (T.intercalate "." (path <> [k])))
          pure o
    withoutDoc (Object o) = Object (KM.delete "description" o)
    withoutDoc v = v

-- | The subplot a trace is drawn on, from the attributes that place it:
-- @xaxis@ and @yaxis@; a subplot id (@scene@, or @subplot@ for @polar@),
-- whose default is the layout key of its kind; or @domain@. A named kind
-- comes with the attribute naming it. A trace with none of them (@splom@)
-- has no subplot.
tracePlacement :: Text -> ObjDef -> Either String (Maybe (Subplot (Text, Text)))
tracePlacement name obj = do
  named <-
    sequence
      [ case leafDefault l of
          Just (String key) -> Right (key, attr)
          _ -> Left ("subplot id " <> T.unpack attr <> " of trace " <> T.unpack name <> " has no default kind" <> sharedIdHint)
      | CLeaf attr l <- objChildren obj,
        leafType l == TSubplotId,
        attr `notElem` sharedIds
      ]
  if
    | onXY && not (null named) -> Left ("trace " <> T.unpack name <> " has cartesian axes and a subplot id: " <> show (map snd named) <> sharedIdHint)
    | onXY -> Right (Just OnXY)
    | [p] <- named -> Right (Just (OnNamed p))
    | _ : _ : _ <- named -> Left ("trace " <> T.unpack name <> " names its subplot with more than one attribute: " <> show (map snd named) <> sharedIdHint)
    | not (null [() | CObject "domain" _ _ _ <- objChildren obj]) -> Right (Just OnDomain)
    | otherwise -> Right Nothing
  where
    axes = [d | CLeaf _ Leaf {leafType = TAxisId d} <- objChildren obj]
    onXY = AxisX `elem` axes && AxisY `elem` axes

-- | The kinds of subplot with ids in @namedKindNames@, from where traces
-- are drawn: each needs one attribute naming it. 'namedKind' finds a
-- trace's kind among them.
namedKinds :: [Subplot (Text, Text)] -> Either String [NamedKindDef]
namedKinds placements = do
  let named = nub [p | OnNamed p <- placements]
  forM namedKindNames $ \(key, def) -> case [a | (k, a) <- named, k == key] of
    [a] -> pure (def a)
    [] -> Left ("no trace is drawn on a " <> T.unpack key <> " subplot")
    as -> Left ("traces name their " <> T.unpack key <> " subplot with different attributes: " <> show as)

-- | The kind of subplot with ids a trace is drawn on, given its layout key
-- and the attribute naming it.
namedKind :: [NamedKindDef] -> Text -> (Text, Text) -> Either String NamedKindDef
namedKind kinds name (key, attr) = case [k | k <- kinds, nkKey k == key] of
  [k] -> Right k
  _ -> Left ("trace " <> T.unpack name <> " is drawn on a " <> T.unpack key <> " subplot, missing from namedKindNames, by its " <> T.unpack attr <> " attribute" <> sharedIdHint)

-- | The layout's @template@ is typed as @any@ in the schema; it is a
-- template.
overrideLayout :: ObjDef -> ObjDef
overrideLayout o = o {objChildren = map go (objChildren o)}
  where
    go (CLeaf "template" l) = CLeaf "template" l {leafType = TNamed "Template"}
    go c = c

-- | A frame's @data@ and @layout@ are typed as @any@ in the schema; they are
-- traces and a layout.
overrideFrame :: ObjDef -> ObjDef
overrideFrame o = o {objChildren = map go (objChildren o)}
  where
    go (CLeaf k l)
      | Just t <- lookup k overrides = CLeaf k l {leafType = t}
    go c = c
    overrides =
      [ ("data", TSeq (TNamed "SomeTrace")),
        ("layout", TNamed "Layout"),
        ("traces", TList TInt)
      ]

objectAt :: [Text] -> Value -> Either String (KeyMap Value)
objectAt [] (Object o) = Right o
objectAt (k : ks) (Object o)
  | Just v <- KM.lookup (Key.fromText k) o = objectAt ks v
objectAt ks _ = Left ("schema has no object at " <> T.unpack (T.intercalate "." ks))

textAt :: Text -> KeyMap Value -> Maybe Text
textAt k o = case KM.lookup (Key.fromText k) o of
  Just (String t) -> Just t
  _ -> Nothing

-- | An entry's @description@, unless it is blank, as the schema has it for
-- a few objects.
descriptionOf :: KeyMap Value -> Maybe Text
descriptionOf o = do
  doc <- textAt "description" o
  doc <$ guard (not (T.null (T.strip doc)))

-- | Parse an attribute object. Non-object entries (@role@, @editType@,
-- @description@), @impliedEdits@ and keys starting with @_@ are metadata.
parseObj :: [Text] -> KeyMap Value -> Either String ObjDef
parseObj path o = do
  children <- forM [(Key.toText k, v) | (k, Object v) <- KM.toList o] $ \(k, v) ->
    if
      | "_" `T.isPrefixOf` k || k == "impliedEdits" -> pure Nothing
      | KM.member "valType" v -> Just . CLeaf k <$> parseLeaf (path <> [k]) v
      | Just (Object items) <- KM.lookup "items" v -> case [(Key.toText ik, iv) | (ik, Object iv) <- KM.toList items] of
          [(ik, iv)] -> Just . CArray k (descriptionOf v) <$> parseObj (path <> [ik]) iv
          _ -> Left ("expected one item type in " <> T.unpack (T.intercalate "." (path <> [k])))
      | otherwise ->
          Just . CObject k (descriptionOf v) (KM.lookup "_isSubplotObj" v == Just (Bool True))
            <$> parseObj (path <> [k]) v
  pure (ObjDef path (catMaybes children))

parseLeaf :: [Text] -> KeyMap Value -> Either String Leaf
parseLeaf path o = do
  t <- valueType path o
  doc <- traverse (leafDocFor path t) (descriptionOf o)
  pure
    Leaf
      { leafType = t,
        leafDoc = doc,
        leafDefault = KM.lookup "dflt" o,
        leafMin = KM.lookup "min" o,
        leafMax = KM.lookup "max" o
      }

valueType :: [Text] -> KeyMap Value -> Either String HsType
valueType path o = do
  base <- case textAt "valType" o of
    Just "data_array" -> pure TDataArray
    Just "enumerated" -> enumerated path =<< listAt "values"
    Just "flaglist" -> do
      fs <- listAt "flags"
      let es = either (const []) (map toEnumVal) (listAt "extras")
          vals = map toEnumVal fs <> es
          isStr = \case VStr _ -> True; _ -> False
      unless (all (isStr . toEnumVal) fs) $
        Left ("non-string flags at " <> T.unpack (T.intercalate "." path))
      unless (all isStr es || Set.fromList es == boolExtras) $
        Left ("extras mixing booleans and strings at " <> T.unpack (T.intercalate "." path))
      -- With no flags, only one value can be given: an enumeration.
      pure $
        if null fs
          then enumWith Nothing es
          else TFlags (EnumKey True (Set.fromList vals) (Set.fromList es) Nothing []) vals
    Just "color" -> pure TColor
    Just "colorlist" -> pure (TList TColor)
    Just "colorscale" -> pure TColorscale
    Just "number" -> pure (withExtras PNumber TDouble)
    Just "integer" -> pure (withExtras PInt TInt)
    Just "boolean" -> pure TBool
    Just "string" -> pure TText
    Just "angle" -> pure TAngle
    -- A trace's axes, by default "x" and "y", and splom's lists of axes,
    -- with a regular expression for one letter's.
    Just "subplotid" -> pure $ case (KM.lookup "dflt" o, axisRegex =<< textAt "regex" o) of
      (Just (String "x"), _) -> TAxisId AxisX
      (Just (String "y"), _) -> TAxisId AxisY
      (_, Just (AxisOf d)) -> TAxisId d
      _ -> TSubplotId
    Just "any" -> pure TValue
    Just "info_array" -> infoArray
    t -> Left ("unknown valType " <> show t <> " at " <> T.unpack (T.intercalate "." path))
  pure $
    if KM.lookup "arrayOk" o == Just (Bool True) && base /= TValue
      then TArrayOk base
      else base
  where
    listAt k = case KM.lookup k o of
      Just (Array a) -> Right (foldr (:) [] a)
      _ -> Left ("no " <> T.unpack (Key.toText k) <> " at " <> T.unpack (T.intercalate "." path))
    withExtras payload t = case KM.lookup "extras" o of
      Just (Array a) | not (null a) -> enumWith (Just payload) (map toEnumVal (foldr (:) [] a))
      _ -> t
    infoArray = case KM.lookup "items" o of
      Just (Object item) -> do
        t <- valueType path item
        pure $ case KM.lookup "dimensions" o of
          Just (Number 2) -> TList (TList t)
          Just _ -> TValue
          Nothing -> TList t
      Just (Array items) -> do
        ts <- forM (foldr (:) [] items) $ \case
          Object item -> valueType path item
          _ -> Left ("bad info_array item at " <> T.unpack (T.intercalate "." path))
        let free = KM.lookup "freeLength" o == Just (Bool True)
        pure $ case nub ts of
          _ | not free && length ts `elem` [2 .. 4] -> TTuple ts
          [t] -> TList t
          _ -> TList TValue
      _ -> Left ("info_array without items at " <> T.unpack (T.intercalate "." path))

-- | An enumeration's type. Regular expressions (@/^x([2-9]|…)$/@) stand for
-- cartesian axes or subplots: see @axisLink@. Numbers that alias names
-- (@marker.symbol@'s @0@ and @"0"@ for @"circle"@) are only decoded: each
-- stands for the next name in the list.
enumerated :: [Text] -> [Value] -> Either String HsType
enumerated path vs
  | not (null regexes) = do
      patterns <- forM regexes $ \r ->
        maybe (Left ("an enumeration at " <> pathText <> " with an unknown regular expression: " <> T.unpack r)) Right (axisRegex r)
      maybe (Left ("an enumeration of axes at " <> pathText <> " that is not typed: " <> show (consts, patterns))) Right $
        axisLink path consts (Set.toList (Set.fromList patterns))
  | otherwise = pure $ case enumWith Nothing consts' of
      TEnum k vals -> TEnum k {ekAliases = aliases} vals
      t -> t
  where
    pathText = T.unpack (T.intercalate "." path)
    (regexes, consts) = foldr split ([], []) vs
    split (String s) (rs, cs) | "/^" `T.isPrefixOf` s = (s : rs, cs)
    split v (rs, cs) = (rs, toEnumVal v : cs)
    hasNames = or [not (isNumeric s) | VStr s <- consts]
    consts'
      | hasNames = filter (not . isNumber) consts
      | otherwise = consts
    aliases
      | hasNames = [(v, name) | v : rest <- tails consts, isNumber v, Just name <- [find (not . isNumber) rest]]
      | otherwise = []
    isNumber = \case
      VNum _ -> True
      VStr s -> isNumeric s
      VBool _ -> False
    isNumeric s = not (T.null s) && T.all (`elem` ("0123456789" :: String)) s

-- | What a regular expression in an enumeration matches.
data AxisPattern
  = -- | One letter's axes, numbered in any way, or their domains:
    -- @/^x([2-9]|[1-9][0-9]+)?( domain)?$/@.
    AxisOf AxisDim
  | -- | Cartesian subplots: @/^x([2-9]|[1-9][0-9]+)?y([2-9]|[1-9][0-9]+)?$/@.
    XYSubplot
  deriving stock (Eq, Ord, Show)

axisRegex :: Text -> Maybe AxisPattern
axisRegex r = do
  body <- T.stripSuffix "$/" =<< T.stripPrefix "/^" r
  case T.stripSuffix "( domain)?" body of
    Just axis -> AxisOf <$> letter axis
    Nothing ->
      let (x, y) = T.breakOn "y" body
       in XYSubplot <$ guard (letter x == Just AxisX && letter y == Just AxisY)
  where
    letter t = do
      (c, number) <- T.uncons t
      d <- find ((== T.singleton c) . axisLetter) [AxisX, AxisY]
      d <$ guard (not (T.any isLetter number))

-- | The type of an enumeration of axes, by the other values it allows and
-- what its regular expressions match, or 'Nothing' if it is none of these.
-- Where its values allow the axis's domain, plotly.js accepts only the
-- axis, except for an @xref@ or @yref@ and an @axref@ or @ayref@.
--
-- An axis's @anchor@, @overlaying@, @matches@ and @scaleanchor@ list both
-- letters' axes, so their dimension comes from the attribute: @anchor@
-- takes the other letter's axis, @overlaying@ the same letter's, and the
-- other two either. @overlaying@ allows @"free"@, which plotly.js does not
-- accept; it does accept @false@. Both mean the default, overlaying none,
-- which is the attribute left unset.
axisLink :: [Text] -> [EnumVal] -> [AxisPattern] -> Maybe HsType
axisLink path consts patterns = do
  [obj, attr] <- pure (drop (length path - 2) path)
  case (consts, patterns) of
    ([VStr "paper"], [AxisOf d]) -> Just (TAxisRef d)
    ([VStr "pixel"], [AxisOf d])
      | obj == "annotation" && attr == "a" <> axisLetter d <> "ref" -> Just (TAxisLink (LinkArrowRef d))
    ([VStr ""], [AxisOf d])
      | obj == "grid" && attr == axisLetter d <> "axes" -> Just (TAxisLink (LinkGridAxis d))
    ([VStr ""], [XYSubplot])
      | obj == "grid" && attr == "subplots" -> Just (TAxisLink LinkGridSubplot)
    (_, [AxisOf AxisX, AxisOf AxisY]) -> do
      d <- lookup obj [("xaxis", AxisX), ("yaxis", AxisY)]
      case (attr, consts) of
        ("anchor", [VStr "free"]) -> Just (TAxisLink (LinkAnchor (other d)))
        ("overlaying", [VStr "free"]) -> Just (TAxisId d)
        ("matches", []) -> Just (TAxisLink LinkSomeAxisId)
        ("scaleanchor", [VBool False]) -> Just (TAxisLink LinkScaleAnchor)
        _ -> Nothing
    _ -> Nothing
  where
    other = \case
      AxisX -> AxisY
      AxisY -> AxisX

-- | An attribute's documentation, corrected where it describes a value its
-- type leaves out: @overlaying@'s @false@ is the attribute left unset (see
-- 'axisLink').
leafDocFor :: [Text] -> HsType -> Text -> Either String Text
leafDocFor path t doc = case (drop (length path - 1) path, t) of
  (["overlaying"], TAxisId _) -> replace "If *false*, this axis" "Left unset, this axis"
  _ -> Right doc
  where
    replace old new
      | old `T.isInfixOf` doc = Right (T.replace old new doc)
      | otherwise = Left ("no " <> show old <> " to correct in the documentation at " <> T.unpack (T.intercalate "." path))

enumWith :: Maybe Payload -> [EnumVal] -> HsType
enumWith payload vals = TEnum (EnumKey False (Set.fromList vals) Set.empty payload []) vals

toEnumVal :: Value -> EnumVal
toEnumVal (Bool b) = VBool b
toEnumVal (Number n) = VNum n
toEnumVal (String s) = VStr s
toEnumVal v = VStr (T.pack (show v))

-- | Extras of @true@ and @false@, which become a t'Bool'.
boolExtras :: Set EnumVal
boolExtras = Set.fromList [VBool True, VBool False]

-- | Every object in the schema, roots included.
allObjects :: Schema -> [ObjDef]
allObjects s =
  concatMap (objectsIn . traceAttrs) (schemaTraces s)
    <> concatMap objectsIn [schemaLayout s, schemaConfig s, schemaFrame s, schemaAnimation s]

-- | An object and every object beneath it, in pre-order, children in
-- declaration order.
objectsIn :: ObjDef -> [ObjDef]
objectsIn o = o : concatMap objectsIn (concatMap sub (objChildren o))
  where
    sub (CObject _ _ _ c) = [c]
    sub (CArray _ _ c) = [c]
    sub _ = []

-- | Every attribute in the schema, with its path.
allLeaves :: Schema -> [([Text], Leaf)]
allLeaves s = [(objPath o <> [k], l) | o <- allObjects s, CLeaf k l <- objChildren o]

-- | The enumerations a type mentions.
enumsIn :: HsType -> [(EnumKey, [EnumVal])]
enumsIn = \case
  TEnum k vs -> [(k, vs)]
  TFlags k vs -> [(k, vs)]
  TArrayOk t -> enumsIn t
  TTuple ts -> concatMap enumsIn ts
  TList t -> enumsIn t
  TSeq t -> enumsIn t
  _ -> []
