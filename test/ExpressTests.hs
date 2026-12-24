{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Tests of "Graphics.Plotly.Express". The goldens match plotly.py's
-- @plotly.express@ for the same data and options, without the template
-- plotly.py always sets (see @scripts/check-express.py@).
module ExpressTests (expressTests) where

import Data.Aeson (Result (..), ToJSON, Value (..), fromJSON, object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.Foldable (toList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (LocalTime (..), fromGregorian, midnight)
import Data.Word (Word8)
import GHC.Generics (Generic)
import Golden (prettyJson)
import Graphics.Plotly
import Graphics.Plotly.Colors.Sequential qualified as Sequential
import Graphics.Plotly.Express
import Graphics.Plotly.Template qualified as Template
import Optics.Core
import Test.Tasty
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit

expressTests :: [TestTree]
expressTests = map golden expressFigures <> unitTests

golden :: (String, Figure 'NoGrid) -> TestTree
golden (name, f) = goldenVsString name ("test/golden/express/" <> name <> ".json") (pure (prettyJson (toJSON f)))

-- | A small version of plotly.py's tips data set.
data Tip = Tip {bill :: Double, tip :: Double, sex :: Text, smoker :: Text, day :: Text, party :: Int}

tips :: [Tip]
tips =
  [ Tip 16.99 1.01 "Female" "No" "Sun" 2,
    Tip 10.34 1.66 "Male" "No" "Sun" 3,
    Tip 21.01 3.5 "Male" "Yes" "Sat" 3,
    Tip 23.68 3.31 "Male" "No" "Sat" 2,
    Tip 24.59 3.61 "Female" "Yes" "Thur" 4,
    Tip 25.29 4.71 "Male" "No" "Thur" 4,
    Tip 8.77 2.0 "Male" "Yes" "Fri" 2,
    Tip 26.88 3.12 "Female" "No" "Fri" 4,
    Tip 15.04 1.96 "Male" "Yes" "Sun" 2,
    Tip 14.78 3.23 "Female" "No" "Sat" 2
  ]

billC, tipC, sexC, smokerC, dayC, partyC :: Column Tip
billC = column "total_bill" (.bill)
tipC = column "tip" (.tip)
sexC = column "sex" (.sex)
smokerC = column "smoker" (.smoker)
dayC = column "day" (.day)
partyC = column "size" (.party)

-- | Figures by name. scripts/check-express.py makes each with plotly.express.
expressFigures :: [(String, Figure 'NoGrid)]
expressFigures =
  [ ("scatter", scatterOf tips (px & #x ?~ billC & #y ?~ tipC)),
    ("scatter-color-symbol", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC & #symbol ?~ dayC)),
    ("scatter-continuous", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ tipC & #size ?~ partyC & #hoverName ?~ dayC)),
    ("scatter-facets", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ smokerC & #facetRow ?~ sexC & #facetCol ?~ dayC)),
    ("scatter-facets-no-spacing", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #facetRow ?~ sexC & #facetCol ?~ smokerC & #facetRowSpacing ?~ 0 & #facetColSpacing ?~ 0)),
    ("scatter-wrap-no-spacing", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #facetCol ?~ dayC & #facetColWrap .~ 3 & #facetRowSpacing ?~ 0 & #facetColSpacing ?~ 0)),
    ("scatter-wrap", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #facetCol ?~ dayC & #facetColWrap .~ 3)),
    ("scatter-marginals", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC & #marginalX ?~ MarginalHistogram & #marginalY ?~ MarginalBox)),
    ("scatter-rug-violin", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #marginalX ?~ MarginalRug & #marginalY ?~ MarginalViolin)),
    ( "scatter-options",
      scatterOf tips $
        px
          & #x ?~ billC
          & #y ?~ dayC
          & #color ?~ dayC
          & #hoverData .~ [sexC, partyC]
          & #labels .~ [("total_bill", "Total bill"), ("day", "Day")]
          & #categoryOrders .~ [("day", ["Thur", "Fri", "Sat", "Sun"])]
          & #title ?~ "Tips"
          & #logX .~ True
          & #rangeX ?~ (5, 30)
          & #width ?~ 600
          & #height ?~ 400
          & #opacity ?~ 0.7
    ),
    ("scatter-y-only", scatterOf tips (px & #y ?~ tipC)),
    ("line", lineOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC & #lineDash ?~ smokerC & #markers .~ True)),
    ("area", areaOf tips (px & #x ?~ partyC & #y ?~ tipC & #color ?~ sexC & #patternShape ?~ sexC)),
    ("bar", barOf tips (px & #x ?~ dayC & #y ?~ billC & #color ?~ sexC & #patternShape ?~ smokerC)),
    ("bar-count", barOf tips (px & #x ?~ dayC)),
    ("bar-group", barOf tips (px & #x ?~ billC & #y ?~ dayC & #color ?~ sexC & #barmode .~ LayoutBarmodeGroup & #textAuto ?~ TextFormat ".2s")),
    ("bar-continuous", barOf tips (px & #x ?~ dayC & #y ?~ billC & #color ?~ tipC & #colorContinuousScale ?~ Sequential.viridis)),
    ("pie", pieOf tips (px & #names ?~ dayC & #values ?~ billC & #hole ?~ 0.3)),
    ("pie-ordered", pieOf [tips !! i | i <- [0, 2, 4, 6]] (px & #names ?~ dayC & #values ?~ billC & #color ?~ dayC & #categoryOrders .~ [("day", ["Thur", "Fri"])])),
    ("funnel", funnelOf tips (px & #x ?~ billC & #y ?~ dayC & #color ?~ sexC)),
    ("timeline", timelineOf tasks (timeColumn "Start" (\(_, s, _) -> s)) (timeColumn "Finish" (\(_, _, e) -> e)) (px & #y ?~ column "Task" (\(t, _, _) -> t))),
    ("histogram", histogramOf tips (px & #x ?~ billC & #color ?~ sexC & #marginal ?~ MarginalRug)),
    ("histogram-sum", histogramOf tips (px & #x ?~ dayC & #y ?~ tipC & #histfunc ?~ HistfuncAvg & #nbins ?~ 5 & #histnorm ?~ HistnormPercent)),
    ("histogram-horizontal", histogramOf tips (px & #y ?~ billC & #barmode .~ LayoutBarmodeOverlay & #cumulative .~ True)),
    ("box", boxOf tips (px & #x ?~ dayC & #y ?~ tipC & #points ?~ BoxpointsAll & #notched .~ True)),
    ("box-color", boxOf tips (px & #x ?~ dayC & #y ?~ tipC & #color ?~ sexC)),
    ("violin", violinOf tips (px & #y ?~ tipC & #color ?~ sexC & #box .~ True)),
    ("strip", stripOf tips (px & #x ?~ sexC & #y ?~ tipC & #facetCol ?~ smokerC)),
    ("ecdf", ecdfOf tips (px & #x ?~ billC & #color ?~ sexC)),
    ("ecdf-options", ecdfOf tips (px & #x ?~ billC & #y ?~ tipC & #ecdfnorm .~ EcdfPercent & #ecdfmode .~ EcdfComplementary & #marginal ?~ MarginalHistogram)),
    ("ecdf-reversed", ecdfOf tips (px & #y ?~ billC & #ecdfnorm .~ EcdfCount & #ecdfmode .~ EcdfReversed & #markers .~ True)),
    ("density-heatmap", densityHeatmapOf tips (px & #x ?~ billC & #y ?~ tipC & #nbinsx ?~ 5 & #marginalX ?~ MarginalHistogram)),
    ("density-heatmap-z", densityHeatmapOf tips (px & #x ?~ dayC & #y ?~ sexC & #z ?~ tipC & #textAuto ?~ TextAuto)),
    ("density-contour", densityContourOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC)),
    ("density-contour-marginals", densityContourOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC & #marginalX ?~ MarginalHistogram & #marginalY ?~ MarginalBox)),
    ("density-heatmap-z-marginal", densityHeatmapOf tips (px & #x ?~ billC & #y ?~ tipC & #z ?~ tipC & #marginalX ?~ MarginalHistogram)),
    ("ecdf-reversed-ties", ecdfOf tips (px & #x ?~ partyC & #y ?~ tipC & #ecdfmode .~ EcdfReversed)),
    ("scatter-index-column", scatterOf tips (px & #y ?~ tipC & #hoverData .~ [column "index" (.party)])),
    ("imshow", imshow [[1, 2, 3], [4, 5, 6 :: Int]] px),
    ( "imshow-options",
      imshow
        [[1, 2, 3], [4, 5, 6 :: Int]]
        ( px
            & #x ?~ column "x" (["a", "b", "c" :: Text] !!)
            & #y ?~ column "y" (["p", "q" :: Text] !!)
            & #labels .~ [("color", "v")]
            & #textAuto ?~ TextAuto
            & #aspect .~ AspectAuto
            & #origin .~ OriginLower
            & #rangeColor ?~ (0, 10)
        )
    ),
    ("scatter-3d", scatter3dOf tips (px & #x ?~ billC & #y ?~ tipC & #z ?~ partyC & #color ?~ sexC & #logZ .~ True)),
    ("scatter-polar", scatterPolarOf tips (px & #r ?~ tipC & #theta ?~ dayC & #color ?~ sexC & #direction .~ DirectionCounterclockwise & #startAngle .~ 0 & #rangeR ?~ (0, 5))),
    ("parallel-coordinates", parallelCoordinatesOf tips (billC :| [tipC, partyC]) (px & #color ?~ tipC)),
    ("sunburst-ids", sunburstOf nodes (px & #ids ?~ column "id" fst3 & #names ?~ column "id" fst3 & #parents ?~ column "parent" snd3 & #values ?~ column "value" thd3)),
    ("sunburst-path", sunburstOf tips (px & #path .~ [dayC, sexC] & #values ?~ billC & #color ?~ smokerC)),
    ("treemap-path", treemapOf tips (px & #path .~ [sexC, dayC] & #values ?~ billC & #color ?~ tipC & #maxdepth ?~ 2)),
    ("scatter-map", scatterMapOf places (px & #lat ?~ column "lat" fst3 & #lon ?~ column "lon" snd3 & #size ?~ column "pop" thd3 & #zoom ?~ 3 & #center ?~ (45, -73))),
    ("choropleth-map", choroplethMapOf regions (px & #geojson ?~ geo & #locations ?~ column "id" fst & #color ?~ column "value" snd & #mapStyle ?~ "carto-positron")),
    ("template", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC & #template ?~ Template.ggplot2)),
    -- Wide-form data.
    ("wide-line", lineOf prices (px & #x ?~ dateC & #y .~ (goodC :| [badC]))),
    ("wide-line-index", lineOf prices (px & #y .~ (goodC :| [badC]) & #labels .~ [("value", "price"), ("variable", "stock")])),
    ("wide-line-hover", lineOf prices (px & #x ?~ dateC & #y .~ (goodC :| [badC]) & #hoverData .~ [goodC])),
    ("wide-scatter-facets", scatterOf prices (px & #x ?~ dateC & #y .~ (goodC :| [badC]) & #facetCol ?~ wideVariable & #color ?~ kindC)),
    ("wide-area", areaOf prices (px & #x ?~ dateC & #y .~ (goodC :| [badC]))),
    ("wide-bar", barOf prices (px & #x ?~ dateC & #y .~ (goodC :| [badC]) & #barmode .~ LayoutBarmodeGroup)),
    ("wide-bar-index", barOf prices (px & #x .~ (goodC :| [badC]))),
    ("wide-bar-categories", barOf tips (px & #x .~ (sexC :| [smokerC]))),
    ("wide-funnel", funnelOf prices (px & #x .~ (goodC :| [badC]))),
    ("wide-box", boxOf prices (px & #y .~ (goodC :| [badC]))),
    ("wide-violin", violinOf prices (px & #x ?~ dateC & #y .~ (goodC :| [badC]))),
    ("wide-strip", stripOf prices (px & #x .~ (goodC :| [badC]) & #color ?~ kindC)),
    ("wide-histogram", histogramOf prices (px & #x .~ (goodC :| [badC]))),
    ("wide-histogram-y", histogramOf prices (px & #y .~ (goodC :| [badC]) & #x ?~ dateC)),
    ("wide-ecdf", ecdfOf prices (px & #y .~ (goodC :| [badC]))),
    ("wide-density-heatmap", densityHeatmapOf prices (px & #y .~ (goodC :| [badC]))),
    ("wide-density-contour", densityContourOf prices (px & #x ?~ dateC & #y .~ (goodC :| [badC]))),
    -- Animations.
    ("animation", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC & #animationFrame ?~ dayC & #animationGroup ?~ sexC & #rangeX ?~ (0, 30))),
    ("animation-bar", barOf tips (px & #x ?~ sexC & #y ?~ billC & #animationFrame ?~ partyC & #categoryOrders .~ [("size", map toJSON [4, 3, 2 :: Int])])),
    ("animation-facets", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #facetCol ?~ smokerC & #animationFrame ?~ dayC)),
    -- More charts.
    ("funnel-area", funnelAreaOf tips (px & #names ?~ dayC & #values ?~ billC)),
    ("scatter-matrix", scatterMatrixOf tips (billC :| [tipC, partyC]) (px & #color ?~ sexC & #symbol ?~ smokerC)),
    ("parallel-categories", parallelCategoriesOf tips (sexC :| [smokerC, dayC]) (px & #color ?~ partyC)),
    ("icicle-path", icicleOf tips (px & #path .~ [dayC, sexC] & #values ?~ billC)),
    ("line-3d", line3dOf tips (px & #x ?~ billC & #y ?~ tipC & #z ?~ partyC & #color ?~ sexC & #markers .~ True)),
    ("line-polar", linePolarOf tips (px & #r ?~ tipC & #theta ?~ dayC & #color ?~ sexC & #lineClose .~ True)),
    ("bar-polar", barPolarOf tips (px & #r ?~ billC & #theta ?~ dayC & #color ?~ sexC & #patternShape ?~ smokerC)),
    ("scatter-ternary", scatterTernaryOf mixes (px & #a ?~ mixA & #b ?~ mixB & #c ?~ mixC & #color ?~ mixKind & #size ?~ mixA)),
    ("line-ternary", lineTernaryOf mixes (px & #a ?~ mixA & #b ?~ mixB & #c ?~ mixC & #lineDash ?~ mixKind)),
    ("scatter-geo", scatterGeoOf places (px & #lat ?~ column "lat" fst3 & #lon ?~ column "lon" snd3 & #size ?~ column "pop" thd3 & #projection ?~ GeoProjectionTypeNaturalEarth & #scope ?~ ScopeNorthAmerica)),
    ("scatter-geo-facets", scatterGeoOf countries (px & #locations ?~ column "iso" fst3 & #facetCol ?~ column "group" thd3 & #fitbounds ?~ GeoFitboundsLocations)),
    ("line-geo", lineGeoOf countries (px & #locations ?~ column "iso" fst3 & #color ?~ column "group" thd3 & #basemapVisible ?~ False)),
    ("choropleth", choroplethOf countries (px & #locations ?~ column "iso" fst3 & #color ?~ column "value" snd3 & #center ?~ (40, -100))),
    ("choropleth-geojson", choroplethOf regions (px & #geojson ?~ geo & #locations ?~ column "id" fst & #color ?~ column "value" snd & #locationmode ?~ LocationmodeGeojsonId)),
    ("line-map", lineMapOf places (px & #lat ?~ column "lat" fst3 & #lon ?~ column "lon" snd3 & #zoom ?~ 2)),
    ("density-map", densityMapOf places (px & #lat ?~ column "lat" fst3 & #lon ?~ column "lon" snd3 & #z ?~ column "pop" thd3 & #radius ?~ 20 & #mapStyle ?~ "open-street-map")),
    -- Marginal heatmaps.
    ("density-heatmap-marginal-heatmaps", densityHeatmapOf tips (px & #x ?~ billC & #y ?~ tipC & #marginalX ?~ MarginalHeatmap & #marginalY ?~ MarginalHeatmap & #textAuto ?~ TextAuto)),
    ("density-heatmap-marginal-z", densityHeatmapOf tips (px & #x ?~ billC & #y ?~ tipC & #z ?~ partyC & #marginalY ?~ MarginalHeatmap & #marginalX ?~ MarginalHistogram)),
    -- Trendlines.
    ("trendline-ols", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC & #trendline ?~ Ols olsOptions)),
    ("trendline-ols-log", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #trendline ?~ Ols (olsOptions & #addConstant .~ False & #logX .~ True & #logY .~ True))),
    ("trendline-lowess", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #trendline ?~ Lowess 0.6666666 & #marginalX ?~ MarginalBox)),
    ("trendline-lowess-frac", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #trendline ?~ Lowess 0.5 & #trendlineColorOverride ?~ "black")),
    ("trendline-rolling", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #trendline ?~ Rolling (rolling (Rows 3)) Mean)),
    ("trendline-rolling-centered", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #trendline ?~ Rolling (rolling (CenteredRows 4) & #minPeriods ?~ 1) (Std 1))),
    ("trendline-expanding", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ smokerC & #trendline ?~ Expanding 1 Median)),
    ("trendline-expanding-quantile", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #trendline ?~ Expanding 2 (Quantile 0.25))),
    ("trendline-ewm", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #trendline ?~ Ewm (ewm (HalfLife 2)) EwmMean)),
    ("trendline-ewm-var", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #trendline ?~ Ewm (ewm (Alpha 0.3) & #adjust .~ False & #minPeriods .~ 2) EwmVar)),
    ("trendline-overall", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC & #facetCol ?~ smokerC & #trendline ?~ Ols olsOptions & #trendlineScope .~ TrendlineOverall)),
    ("trendline-overall-rows", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #facetRow ?~ smokerC & #facetCol ?~ sexC & #trendline ?~ Ols olsOptions & #trendlineScope .~ TrendlineOverall)),
    ("trendline-overall-marginals", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC & #marginalX ?~ MarginalHistogram & #marginalY ?~ MarginalBox & #trendline ?~ Ols olsOptions & #trendlineScope .~ TrendlineOverall)),
    ("trendline-dates", scatterOf daily (px & #x ?~ column "when" fst & #y ?~ column "level" snd & #trendline ?~ Ols olsOptions)),
    ("trendline-span", scatterOf daily (px & #x ?~ column "when" fst & #y ?~ column "level" snd & #trendline ?~ Rolling (rolling (Within (2 * 86400))) Sum)),
    -- Images.
    ("imshow-rgb", imshow rgbImage px),
    ("imshow-rgb-values", imshow rgbImage (px & #binaryString ?~ False & #origin .~ OriginLower)),
    ("imshow-rgba", imshow rgbaImage (px & #binaryString ?~ False & #x ?~ column "x" (\i -> 10 - 2 * i))),
    ("imshow-rgba-png", imshow rgbaImage (px & #labels .~ [("color", "c")])),
    ("imshow-grey-png", imshow [[1, 2, 3], [4, 5, 6 :: Int]] (px & #binaryString ?~ True & #binaryCompressionLevel .~ 9)),
    ("imshow-zmin", imshow [[1, 2, 3], [4, 5, 6 :: Double]] (px & #zmin ?~ 2 & #title ?~ "Clipped")),
    ("imshow-facets", imshowStack stack (px & #facetColWrap .~ 2)),
    ("imshow-animation", imshowStack stack (px & #animationFrame ?~ column "animation_frame" id & #textAuto ?~ TextAuto)),
    ("imshow-facet-rows", imshowStack stack (px & #facetRow ?~ column "facet_row" id & #binaryString ?~ True)),
    ("imshow-facets-frames", imshowStack facetMajor (px & #facetCol ?~ column "facet_col" (`div` 2) & #animationFrame ?~ column "animation_frame" (`mod` 2))),
    -- A record's columns, as plotly.py's whole data frame.
    ("wide-columns-of", lineOf pairs (px & #y .~ columnsOf @Pair)),
    ("wide-columns-of-bars", barOf pairs (px & #y .~ columnsOf @Pair & #facetCol ?~ wideVariable))
  ]

-- | A number that 'KindOf' doesn't know.
newtype Score = Score Int
  deriving newtype (ToJSON)

-- | A record of each kind of column.
data Reading = Reading {label :: Text, level :: Double, at :: LocalTime, count :: Maybe Int}
  deriving stock (Generic)

readings :: [Reading]
readings = [Reading "a" 1.5 (LocalTime (fromGregorian 2024 1 1) midnight) (Just 3), Reading "b" 2 (LocalTime (fromGregorian 2024 1 2) midnight) Nothing]

-- | Levels on days, some missing.
daily :: [(LocalTime, Double)]
daily = [(LocalTime (fromGregorian 2024 1 d) midnight, v) | (d, v) <- [(1, 1.0), (2, 1.5), (4, 1.2), (5, 2.5), (8, 2.0), (9, 2.2)]]

rgbImage :: [[RGB Word8]]
rgbImage = [[RGB 255 0 0, RGB 0 255 0, RGB 0 0 255], [RGB 10 20 30, RGB 200 100 50, RGB 0 0 0]]

rgbaImage :: [[RGBA Double]]
rgbaImage = [[RGBA 0.1 0.2 0.3 1, RGBA 0.5 0.5 0.5 0.5], [RGBA 1 0 0 1, RGBA 0 1 0 0.2]]

stack :: [[[Int]]]
stack = [[[1, 2], [3, 4]], [[5, 6], [7, 8]], [[9, 10], [11, 12]]]

-- | plotly.py's 2 frames of 2 facets, given facet by facet rather than
-- frame by frame, so their columns, not their order, place them.
facetMajor :: [[[Int]]]
facetMajor = [slice (i `mod` 2) (i `div` 2) | i <- [0 .. 3]]
  where
    slice f c = let b = (f * 2 + c) * 4 in [[b + 1, b + 2], [b + 3, b + 4]]

data Pair = Pair {first :: Double, second :: Double}
  deriving stock (Generic)

pairs :: [Pair]
pairs = [Pair 1 2, Pair 1.5 1.8, Pair 1.2 2.4]

fst3 :: (a, b, c) -> a
fst3 (a, _, _) = a

snd3 :: (a, b, c) -> b
snd3 (_, b, _) = b

thd3 :: (a, b, c) -> c
thd3 (_, _, c) = c

-- | Prices of two goods by date, in wide form.
data Price = Price {date :: Text, good :: Double, bad :: Double, kind :: Text}

prices :: [Price]
prices =
  [ Price "2024-01-01" 1.0 2.0 "a",
    Price "2024-01-02" 1.5 1.8 "a",
    Price "2024-01-03" 1.2 2.4 "b",
    Price "2024-01-04" 1.9 2.1 "b"
  ]

dateC, goodC, badC, kindC :: Column Price
dateC = column "date" (.date)
goodC = column "good" (.good)
badC = column "bad" (.bad)
kindC = column "kind" (.kind)

-- | Mixtures of three parts.
mixes :: [(Double, Double, Double, Text)]
mixes = [(0.2, 0.3, 0.5, "p"), (0.6, 0.2, 0.2, "q"), (0.1, 0.8, 0.1, "p")]

mixA, mixB, mixC, mixKind :: Column (Double, Double, Double, Text)
mixA = column "a" (\(v, _, _, _) -> v)
mixB = column "b" (\(_, v, _, _) -> v)
mixC = column "c" (\(_, _, v, _) -> v)
mixKind = column "kind" (\(_, _, _, k) -> k)

countries :: [(Text, Double, Text)]
countries = [("USA", 1, "a"), ("CAN", 2, "a"), ("MEX", 3, "b")]

tasks :: [(Text, LocalTime, LocalTime)]
tasks =
  [ ("A", day' 2020 1 1, day' 2020 1 15),
    ("B", day' 2020 2 1, day' 2020 3 1)
  ]
  where
    day' y m d = LocalTime (fromGregorian y m d) midnight

nodes :: [(Text, Text, Double)]
nodes = [("root", "", 10), ("a", "root", 4), ("b", "root", 6), ("c", "a", 4)]

places :: [(Double, Double, Double)]
places = [(45.5, -73.6, 1.7), (43.7, -79.4, 2.7), (49.3, -123.1, 0.6)]

regions :: [(Text, Double)]
regions = [("r1", 1), ("r2", 2)]

geo :: Value
geo =
  object
    [ "type" .= ("FeatureCollection" :: Text),
      "features"
        .= [ object ["type" .= ("Feature" :: Text), "id" .= ("r" <> n :: Text), "geometry" .= object ["type" .= ("Point" :: Text), "coordinates" .= [0 :: Double, 0]]]
           | n <- ["1", "2"]
           ]
    ]

unitTests :: [TestTree]
unitTests =
  [ testCase "a column of numbers can be categories" $
      let f = scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ discrete partyC)
       in length (f ^. #data) @?= 3,
    testCase "a kind set on a later copy of a column wins" $
      let f = scatterOf tips (px & #x ?~ partyC & #y ?~ tipC & #color ?~ discrete partyC)
          g = scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #hoverData .~ [partyC] & #color ?~ discrete partyC)
       in (length (f ^. #data), length (g ^. #data)) @?= (3, 3),
    testCase "the first kind set on a column wins" $
      let f = scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #hoverData .~ [numeric partyC] & #color ?~ discrete partyC)
       in length (f ^. #data) @?= 1,
    testCase "a column of numbers colours by a scale" $
      length (scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ partyC) ^. #data) @?= 1,
    testCase "an empty colour sequence is the default one" $
      let f = scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC)
          g = scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC & #colorDiscreteSequence ?~ [] & #symbolSequence ?~ [])
       in toJSON g @?= toJSON f,
    testCase "a template's symbols can be numbers" $
      let scatters = [object ["marker" .= object ["symbol" .= s]] | s <- [Number 100, String "square"]]
          symbolsOf t = [s | tr <- toList (scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #symbol ?~ sexC & #template ?~ t) ^. #data), Object o <- [toJSON tr], Just (Object m) <- [KM.lookup "marker" o], Just s <- [KM.lookup "symbol" m]]
       in case fromJSON (object ["data" .= object ["scatter" .= scatters]]) of
            Success t -> symbolsOf t @?= [String "circle-open", String "square"]
            Error e -> assertFailure e,
    testCase "no rows still makes a figure" $
      -- plotly.py draws no trace for no rows of categories, and one
      -- for no rows of numbers.
      ( length (scatterOf [] (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC & #facetCol ?~ dayC) ^. #data),
        length (scatterOf [] (px & #x ?~ billC & #y ?~ tipC & #color ?~ partyC) ^. #data)
      )
        @?= (0, 1),
    testCase "a newtype over a number is categories unless marked numeric" $
      let score = column "score" (Score . (.party))
       in ( length (scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ score) ^. #data),
            length (scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ numeric score) ^. #data)
          )
            @?= (3, 1),
    testCase "columnsOf takes each field's kind" $
      -- Parallel coordinates keep only the columns of numbers.
      toJSON (parallelCoordinatesOf readings (columnsOf @Reading) px)
        @?= toJSON (parallelCoordinatesOf readings (column "level" (.level) :| [column "count" (.count)]) px),
    testCase "Nothing clears an axis" $
      toJSON (lineOf prices (px & #x ?~ dateC & #y ?~ goodC & #x .~ Nothing))
        @?= toJSON (lineOf prices (px & #y ?~ goodC)),
    testCase "Nothing leaves wide form" $
      toJSON (lineOf prices (px & #x ?~ dateC & #y .~ (goodC :| [badC]) & #y .~ Nothing & #y ?~ goodC))
        @?= toJSON (lineOf prices (px & #x ?~ dateC & #y ?~ goodC)),
    testCase "wideVariable in long form has no values" $
      let f = lineOf prices (px & #x ?~ dateC & #y ?~ goodC & #color ?~ wideVariable)
          g = lineOf prices (px & #x ?~ dateC & #y ?~ goodC)
       in (length (f ^. #data), toJSON (f ^.. #data % traversed % attr "y")) @?= (1, toJSON (g ^.. #data % traversed % attr "y")),
    testCase "wideValue in long form has no values" $
      let f = scatterOf prices (px & #x ?~ dateC & #y ?~ goodC & #hoverData .~ [wideValue])
       in toJSON (f ^.. #data % traversed % attr "customdata") @?= toJSON [Just (toJSON (replicate (length prices) [Null]))],
    testCase "a wide column named value still melts beside wideValue" $
      let f = lineOf prices (px & #y .~ (column "value" (.good) :| [badC]) & #hoverData .~ [wideValue])
       in toJSON (f ^.. #data % traversed % attr "name") @?= toJSON [Just (String "value"), Just (String "bad")],
    testCase "a kind set on wideValue wins over the kind of the wide columns" $
      let f c = scatterOf prices (px & #x ?~ dateC & #y .~ (goodC :| [badC]) & #color ?~ c)
       in (length (f wideValue ^. #data), length (f (discrete wideValue) ^. #data)) @?= (1, 8),
    testCase "the kind of a wide column used elsewhere does not change the melted values" $
      -- good is the color, so only bad melts: its numbers are the bars, not counts.
      let f = barOf prices (px & #x ?~ dateC & #y .~ (goodC :| [badC]) & #color ?~ discrete goodC)
          g = barOf prices (px & #x ?~ dateC & #y ?~ badC & #color ?~ discrete goodC)
       in toJSON (f ^.. #data % traversed % attr "y") @?= toJSON (g ^.. #data % traversed % attr "y"),
    testCase "a wide column listed twice melts once" $
      toJSON (lineOf prices (px & #x ?~ dateC & #y .~ (goodC :| [goodC, badC])))
        @?= toJSON (lineOf prices (px & #x ?~ dateC & #y .~ (goodC :| [badC]))),
    testCase "text x has no trendline, even if it reads as numbers" $
      let pts = [("9", 1), ("10", 2), ("11", 4 :: Double)] :: [(Text, Double)]
          f = scatterOf pts (px & #x ?~ column "x" fst & #y ?~ column "y" snd & #trendline ?~ Lowess 0.6666666)
       in length (f ^. #data) @?= 1,
    testCase "text dates are fitted only when marked temporal" $
      let pts = [("2024-01-0" <> T.pack (show d), v) | (d, v) <- [(1 :: Int, 1), (2, 2), (4, 4 :: Double)]] :: [(Text, Double)]
          f mark = scatterOf pts (px & #x ?~ mark (column "x" fst) & #y ?~ column "y" snd & #trendline ?~ Ols olsOptions)
       in (length (f id ^. #data), length (f temporal ^. #data)) @?= (1, 2),
    testCase "numbers are fitted in order of value" $
      let pts = [(10, 2), (9, 1), (11, 4 :: Double)] :: [(Double, Double)]
          f = scatterOf pts (px & #x ?~ column "x" fst & #y ?~ column "y" snd & #trendline ?~ Rolling (rolling (Rows 2)) Sum)
       in toJSON (f ^.. #data % traversed % attr "x") @?= toJSON [Just (toJSON (map fst pts)), Just (toJSON [9, 10, 11 :: Double])],
    testCase "an unfitted trendline leaves no trace" $
      let f = scatterOf tips (px & #x ?~ billC & #y ?~ partyC & #color ?~ sexC & #trendline ?~ Rolling (rolling (Within 86400)) Sum)
       in length (f ^. #data) @?= 2,
    testCase "a density heatmap's opacity is its trace's" $
      let f = densityHeatmapOf tips (px & #x ?~ billC & #y ?~ tipC & #opacity ?~ 0.5)
       in f ^.. #data % traversed % afolding fromSomeTrace % to (\(t :: Trace 'Histogram2d) -> t ^. #opacity) @?= [Just 0.5],
    testCase "a symbol that 3D points don't have is left out" $
      let f = scatter3dOf tips (px & #x ?~ billC & #y ?~ tipC & #z ?~ partyC & #symbol ?~ sexC & #symbolSequence ?~ [SymbolStar, SymbolX])
       in f ^.. #data % traversed % afolding fromSomeTrace % to (\(t :: Trace 'Scatter3d) -> t ^. #marker % #symbol) @?= [Nothing, Just (One MarkerSymbolX)],
    testCase "an unfitted overall trendline leaves no trace" $
      let f = scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #facetCol ?~ sexC & #trendline ?~ Rolling (rolling (Within 86400)) Sum & #trendlineScope .~ TrendlineOverall)
          g = scatterOf ([(-1, 1), (2, 3)] :: [(Double, Double)]) (px & #x ?~ column "x" fst & #y ?~ column "y" snd & #trendline ?~ Ols (olsOptions & #logX .~ True) & #trendlineScope .~ TrendlineOverall)
       in (length (f ^. #data), length (g ^. #data)) @?= (2, 1)
  ]
