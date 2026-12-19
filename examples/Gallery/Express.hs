{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | An example of each of "Graphics.Plotly.Express"'s builders, on the data
-- sets in "Gallery.Data".
module Gallery.Express (examples) where

import Data.Text (Text)
import Data.Word (Word8)
import Gallery.Data
import Gallery.Example (Example, example)
import Graphics.Plotly
import Graphics.Plotly.Colors.Sequential qualified as Sequential
import Graphics.Plotly.Express
import Optics.Core

examples :: [Example]
examples =
  [ $(example 'scatterOfExample "scatterOf"),
    $(example 'scatterOfFacetsExample "scatterOf: facets and a trendline"),
    $(example 'scatterOfAnimationExample "scatterOf: an animation"),
    $(example 'lineOfExample "lineOf"),
    $(example 'areaOfExample "areaOf"),
    $(example 'barOfExample "barOf"),
    $(example 'pieOfExample "pieOf"),
    $(example 'funnelOfExample "funnelOf"),
    $(example 'funnelAreaOfExample "funnelAreaOf"),
    $(example 'timelineOfExample "timelineOf"),
    $(example 'histogramOfExample "histogramOf"),
    $(example 'boxOfExample "boxOf"),
    $(example 'violinOfExample "violinOf"),
    $(example 'stripOfExample "stripOf"),
    $(example 'ecdfOfExample "ecdfOf"),
    $(example 'densityHeatmapOfExample "densityHeatmapOf"),
    $(example 'densityContourOfExample "densityContourOf"),
    $(example 'imshowExample "imshow"),
    $(example 'imshowStackExample "imshowStack"),
    $(example 'scatterMatrixOfExample "scatterMatrixOf"),
    $(example 'parallelCoordinatesOfExample "parallelCoordinatesOf"),
    $(example 'parallelCategoriesOfExample "parallelCategoriesOf"),
    $(example 'sunburstOfExample "sunburstOf"),
    $(example 'treemapOfExample "treemapOf"),
    $(example 'icicleOfExample "icicleOf"),
    $(example 'scatter3dOfExample "scatter3dOf"),
    $(example 'line3dOfExample "line3dOf"),
    $(example 'scatterPolarOfExample "scatterPolarOf"),
    $(example 'linePolarOfExample "linePolarOf"),
    $(example 'barPolarOfExample "barPolarOf"),
    $(example 'scatterTernaryOfExample "scatterTernaryOf"),
    $(example 'lineTernaryOfExample "lineTernaryOf"),
    $(example 'scatterGeoOfExample "scatterGeoOf"),
    $(example 'lineGeoOfExample "lineGeoOf"),
    $(example 'choroplethOfExample "choroplethOf"),
    $(example 'scatterMapOfExample "scatterMapOf"),
    $(example 'lineMapOfExample "lineMapOf"),
    $(example 'choroplethMapOfExample "choroplethMapOf"),
    $(example 'densityMapOfExample "densityMapOf")
  ]

-- | Points coloured and shaped by category, with marginal distributions.
scatterOfExample :: Figure 'NoGrid
scatterOfExample =
  scatterOf tips $
    px
      & #x ?~ billC
      & #y ?~ tipC
      & #color ?~ sexC
      & #symbol ?~ smokerC
      & #marginalX ?~ MarginalHistogram
      & #marginalY ?~ MarginalBox

-- | A subplot per category of @day@, each with a least-squares line.
scatterOfFacetsExample :: Figure 'NoGrid
scatterOfFacetsExample =
  scatterOf tips $
    px
      & #x ?~ billC
      & #y ?~ tipC
      & #color ?~ smokerC
      & #facetCol ?~ dayC
      & #trendline ?~ Ols olsOptions
      & #categoryOrders .~ [("day", ["Thur", "Fri", "Sat", "Sun"])]

-- | A frame per day, with a play button and a slider.
scatterOfAnimationExample :: Figure 'NoGrid
scatterOfAnimationExample =
  scatterOf tips $
    px
      & #x ?~ billC
      & #y ?~ tipC
      & #size ?~ sizeC
      & #color ?~ sexC
      & #animationFrame ?~ dayC
      & #rangeX ?~ (0, 50)
      & #rangeY ?~ (0, 8)

-- | Wide-form data: a line per column.
lineOfExample :: Figure 'NoGrid
lineOfExample =
  lineOf prices $
    px
      & #x ?~ column "date" (.date)
      & #y .~ (column "alpha" (.alpha) :| [column "beta" (.beta)])
      & #markers .~ True
      & #labels .~ [("value", "price"), ("variable", "share")]

-- | Stacked areas.
areaOfExample :: Figure 'NoGrid
areaOfExample =
  areaOf prices $
    px
      & #x ?~ column "date" (.date)
      & #y .~ (column "alpha" (.alpha) :| [column "beta" (.beta)])

-- | Bars summed by category, grouped by colour.
barOfExample :: Figure 'NoGrid
barOfExample =
  barOf tips $
    px
      & #x ?~ dayC
      & #y ?~ billC
      & #color ?~ sexC
      & #barmode .~ LayoutBarmodeGroup
      & #categoryOrders .~ [("day", ["Thur", "Fri", "Sat", "Sun"])]

-- | Shares of the total bill by day.
pieOfExample :: Figure 'NoGrid
pieOfExample = pieOf tips (px & #names ?~ dayC & #values ?~ billC & #hole ?~ 0.3)

-- | Stages of a sale, a funnel per office.
funnelOfExample :: Figure 'NoGrid
funnelOfExample =
  funnelOf stages $
    px
      & #x ?~ column "visitors" (.visitors)
      & #y ?~ column "stage" (.stage)
      & #color ?~ column "office" (.office)

-- | Shares of the total bill by day, as a funnel of areas.
funnelAreaOfExample :: Figure 'NoGrid
funnelAreaOfExample = funnelAreaOf tips (px & #names ?~ dayC & #values ?~ billC)

-- | A Gantt chart, from start and finish times.
timelineOfExample :: Figure 'NoGrid
timelineOfExample =
  timelineOf tasks (timeColumn "start" (.start)) (timeColumn "finish" (.finish)) $
    px
      & #y ?~ column "task" (.task)
      & #color ?~ column "team" (.team)

-- | A histogram per category, overlaid, with a rug of the values.
histogramOfExample :: Figure 'NoGrid
histogramOfExample =
  histogramOf tips $
    px
      & #x ?~ billC
      & #color ?~ sexC
      & #barmode .~ LayoutBarmodeOverlay
      & #marginal ?~ MarginalRug

-- | Box plots by category, with every point.
boxOfExample :: Figure 'NoGrid
boxOfExample = boxOf tips (px & #x ?~ dayC & #y ?~ tipC & #color ?~ smokerC & #points ?~ BoxpointsAll)

-- | Violins with boxes inside.
violinOfExample :: Figure 'NoGrid
violinOfExample = violinOf tips (px & #x ?~ smokerC & #y ?~ tipC & #color ?~ sexC & #box .~ True)

-- | Every point, jittered within its category.
stripOfExample :: Figure 'NoGrid
stripOfExample = stripOf tips (px & #x ?~ dayC & #y ?~ tipC & #color ?~ sexC)

-- | Empirical cumulative distributions.
ecdfOfExample :: Figure 'NoGrid
ecdfOfExample = ecdfOf tips (px & #x ?~ billC & #color ?~ sexC & #markers .~ True)

-- | Counts in bins of two columns, with a histogram of each.
densityHeatmapOfExample :: Figure 'NoGrid
densityHeatmapOfExample =
  densityHeatmapOf tips $
    px
      & #x ?~ billC
      & #y ?~ tipC
      & #marginalX ?~ MarginalHistogram
      & #marginalY ?~ MarginalHistogram

-- | The density of points as contours, a set per category.
densityContourOfExample :: Figure 'NoGrid
densityContourOfExample = densityContourOf tips (px & #x ?~ billC & #y ?~ tipC & #color ?~ sexC)

-- | A matrix of numbers, with its values written in.
imshowExample :: Figure 'NoGrid
imshowExample =
  imshow
    [[1, 20, 30], [20, 1, 60], [30, 60, 1 :: Int]]
    ( px
        & #x ?~ column "day" (["Mon", "Tue", "Wed" :: Text] !!)
        & #y ?~ column "time" (["Morning", "Afternoon", "Evening" :: Text] !!)
        & #textAuto ?~ TextAuto
        & #colorContinuousScale ?~ Sequential.viridis
    )

-- | Several images, a facet each.
imshowStackExample :: Figure 'NoGrid
imshowStackExample =
  imshowStack
    [ [[RGB r g b | g <- [0, 64 .. 255]] | r <- [0, 64 .. 255]]
    | b <- [0, 128, 255 :: Word8]
    ]
    (px & #facetCol ?~ column "blue" (["0", "128", "255" :: Text] !!))

-- | Every pair of columns.
scatterMatrixOfExample :: Figure 'NoGrid
scatterMatrixOfExample = scatterMatrixOf tips (billC :| [tipC, sizeC]) (px & #color ?~ sexC)

-- | An axis per column, a line per row.
parallelCoordinatesOfExample :: Figure 'NoGrid
parallelCoordinatesOfExample = parallelCoordinatesOf tips (billC :| [tipC, sizeC]) (px & #color ?~ tipC)

-- | Rows flowing through categories.
parallelCategoriesOfExample :: Figure 'NoGrid
parallelCategoriesOfExample = parallelCategoriesOf tips (dayC :| [sexC, smokerC]) (px & #color ?~ sizeC)

-- | A hierarchy from a path of columns.
sunburstOfExample :: Figure 'NoGrid
sunburstOfExample = sunburstOf tips (px & #path .~ [dayC, sexC, smokerC] & #values ?~ billC)

-- | A hierarchy as rectangles, coloured by a number.
treemapOfExample :: Figure 'NoGrid
treemapOfExample = treemapOf tips (px & #path .~ [dayC, sexC] & #values ?~ billC & #color ?~ tipC)

-- | A hierarchy as stacked bars.
icicleOfExample :: Figure 'NoGrid
icicleOfExample = icicleOf tips (px & #path .~ [sexC, dayC] & #values ?~ billC & #color ?~ sexC)

-- | Points in 3D.
scatter3dOfExample :: Figure 'NoGrid
scatter3dOfExample = scatter3dOf tips (px & #x ?~ billC & #y ?~ tipC & #z ?~ sizeC & #color ?~ dayC)

-- | Lines in 3D.
line3dOfExample :: Figure 'NoGrid
line3dOfExample =
  line3dOf [0, 0.2 .. 20 :: Double] $
    px
      & #x ?~ column "x" cos
      & #y ?~ column "y" sin
      & #z ?~ column "t" id

-- | Points by angle and radius.
scatterPolarOfExample :: Figure 'NoGrid
scatterPolarOfExample = scatterPolarOf tips (px & #r ?~ tipC & #theta ?~ dayC & #color ?~ sexC & #size ?~ sizeC)

-- | Closed lines by angle and radius.
linePolarOfExample :: Figure 'NoGrid
linePolarOfExample =
  linePolarOf [0, 10 .. 360 :: Double] $
    px
      & #theta ?~ column "angle" id
      & #r ?~ column "radius" (\t -> 1 + cos (3 * t * pi / 180))
      & #lineClose .~ True

-- | Bars by angle.
barPolarOfExample :: Figure 'NoGrid
barPolarOfExample = barPolarOf tips (px & #r ?~ billC & #theta ?~ dayC & #color ?~ sexC)

-- | Mixtures of three parts.
scatterTernaryOfExample :: Figure 'NoGrid
scatterTernaryOfExample =
  scatterTernaryOf mixes $
    px
      & #a ?~ column "sand" (.sand)
      & #b ?~ column "silt" (.silt)
      & #c ?~ column "clay" (.clay)
      & #color ?~ column "soil" (.soil)

-- | Lines through mixtures of three parts.
lineTernaryOfExample :: Figure 'NoGrid
lineTernaryOfExample =
  lineTernaryOf mixes $
    px
      & #a ?~ column "sand" (.sand)
      & #b ?~ column "silt" (.silt)
      & #c ?~ column "clay" (.clay)
      & #markers .~ True

-- | Cities sized by population, on a map of North America.
scatterGeoOfExample :: Figure 'NoGrid
scatterGeoOfExample =
  scatterGeoOf cities $
    px
      & #lat ?~ column "lat" (.lat)
      & #lon ?~ column "lon" (.lon)
      & #size ?~ column "population" (.population)
      & #color ?~ column "country" (.country)
      & #hoverName ?~ column "city" (.name)
      & #scope ?~ ScopeNorthAmerica

-- | Lines between cities, a line per country.
lineGeoOfExample :: Figure 'NoGrid
lineGeoOfExample =
  lineGeoOf cities $
    px
      & #lat ?~ column "lat" (.lat)
      & #lon ?~ column "lon" (.lon)
      & #color ?~ column "country" (.country)
      & #projection ?~ GeoProjectionTypeNaturalEarth
      & #scope ?~ ScopeNorthAmerica

-- | Countries coloured by life expectancy.
choroplethOfExample :: Figure 'NoGrid
choroplethOfExample =
  choroplethOf countries $
    px
      & #locations ?~ column "iso_alpha" (.iso)
      & #color ?~ column "lifeExp" (.lifeExp)
      & #hoverName ?~ column "continent" (.continent)
      & #colorContinuousScale ?~ Sequential.plasma

-- | Cities on a tile map.
scatterMapOfExample :: Figure 'NoGrid
scatterMapOfExample =
  scatterMapOf cities $
    px
      & #lat ?~ column "lat" (.lat)
      & #lon ?~ column "lon" (.lon)
      & #size ?~ column "population" (.population)
      & #color ?~ column "country" (.country)
      & #hoverName ?~ column "city" (.name)
      & #zoom ?~ 2
      & #center ?~ (34, -95)

-- | A route on a tile map.
lineMapOfExample :: Figure 'NoGrid
lineMapOfExample =
  lineMapOf (filter ((== "Canada") . (.country)) cities) $
    px
      & #lat ?~ column "lat" (.lat)
      & #lon ?~ column "lon" (.lon)
      & #hoverName ?~ column "city" (.name)
      & #zoom ?~ 2
      & #center ?~ (48, -98)

-- | Regions of GeoJSON coloured by a value, on a tile map.
choroplethMapOfExample :: Figure 'NoGrid
choroplethMapOfExample =
  choroplethMapOf regions $
    px
      & #geojson ?~ regionShapes
      & #locations ?~ column "region" fst
      & #color ?~ column "value" snd
      & #zoom ?~ 2.5
      & #center ?~ (35, 15)
      & #opacity ?~ 0.6

-- | The density of cities, weighted by population.
densityMapOfExample :: Figure 'NoGrid
densityMapOfExample =
  densityMapOf cities $
    px
      & #lat ?~ column "lat" (.lat)
      & #lon ?~ column "lon" (.lon)
      & #z ?~ column "population" (.population)
      & #radius ?~ 30
      & #zoom ?~ 2
      & #center ?~ (34, -95)
