{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Tests of "Graphics.Plotly.Express". The goldens match plotly.py's
-- @plotly.express@ for the same data and options, without the template
-- plotly.py always sets (see @scripts/check-express.py@).
module ExpressTests (expressTests) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Text (Text)
import Data.Time (LocalTime (..), fromGregorian, midnight)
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
    ("parallel-coordinates", parallelCoordinatesOf tips (px & #dimensions .~ [billC, tipC, partyC] & #color ?~ tipC)),
    ("sunburst-ids", sunburstOf nodes (px & #ids ?~ column "id" fst3 & #names ?~ column "id" fst3 & #parents ?~ column "parent" snd3 & #values ?~ column "value" thd3)),
    ("sunburst-path", sunburstOf tips (px & #path .~ [dayC, sexC] & #values ?~ billC & #color ?~ smokerC)),
    ("treemap-path", treemapOf tips (px & #path .~ [sexC, dayC] & #values ?~ billC & #color ?~ tipC & #maxdepth ?~ 2)),
    ("scatter-map", scatterMapOf places (px & #lat ?~ column "lat" fst3 & #lon ?~ column "lon" snd3 & #size ?~ column "pop" thd3 & #zoom ?~ 3 & #center ?~ (45, -73))),
    ("choropleth-map", choroplethMapOf regions (px & #geojson ?~ geo & #locations ?~ column "id" fst & #color ?~ column "value" snd & #mapStyle ?~ "carto-positron")),
    ("template", scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC & #template ?~ Template.ggplot2))
  ]
  where
    fst3 (a, _, _) = a
    snd3 (_, b, _) = b
    thd3 (_, _, c) = c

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
    testCase "a column of numbers colours by a scale" $
      length (scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ partyC) ^. #data) @?= 1,
    testCase "an empty colour sequence is the default one" $
      let f = scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC)
          g = scatterOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC & #colorDiscreteSequence ?~ [] & #symbolSequence ?~ [])
       in toJSON g @?= toJSON f,
    testCase "no rows still makes a figure" $
      length (scatterOf [] (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC & #facetCol ?~ dayC) ^. #data) @?= 1
  ]
