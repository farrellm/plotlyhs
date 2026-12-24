{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | An example of each of plotly.js's trace types, built from its typed
-- attributes.
module Gallery.Traces (examples) where

import Data.Sequence qualified as Seq
import Data.Text (Text)
import Gallery.Data (regionShapes, regions)
import Gallery.Example (Example, example)
import Graphics.Plotly
import Optics.Core

examples :: [Example]
examples =
  [ $(example 'scatterExample "Scatter"),
    $(example 'scatterLabelsExample "Scatter with placed labels"),
    $(example 'scatterglExample "Scatter (WebGL)"),
    $(example 'barExample "Bar"),
    $(example 'pieExample "Pie"),
    $(example 'histogramExample "Histogram"),
    $(example 'boxExample "Box"),
    $(example 'violinExample "Violin"),
    $(example 'heatmapExample "Heatmap"),
    $(example 'contourExample "Contour"),
    $(example 'histogram2dExample "2D histogram"),
    $(example 'histogram2dcontourExample "2D histogram contour"),
    $(example 'imageExample "Image"),
    $(example 'waterfallExample "Waterfall"),
    $(example 'funnelExample "Funnel"),
    $(example 'funnelareaExample "Funnel area"),
    $(example 'candlestickExample "Candlestick"),
    $(example 'ohlcExample "OHLC"),
    $(example 'quiverExample "Quiver"),
    $(example 'indicatorExample "Indicator"),
    $(example 'tableExample "Table"),
    $(example 'sunburstExample "Sunburst"),
    $(example 'treemapExample "Treemap"),
    $(example 'icicleExample "Icicle"),
    $(example 'sankeyExample "Sankey"),
    $(example 'parcoordsExample "Parallel coordinates"),
    $(example 'parcatsExample "Parallel categories"),
    $(example 'splomExample "Scatter plot matrix"),
    $(example 'scatterpolarExample "Polar scatter"),
    $(example 'scatterpolarglExample "Polar scatter (WebGL)"),
    $(example 'barpolarExample "Polar bar"),
    $(example 'scatterternaryExample "Ternary scatter"),
    $(example 'scatterternaryglExample "Ternary scatter (WebGL)"),
    $(example 'scattersmithExample "Smith chart"),
    $(example 'carpetExample "Carpet"),
    $(example 'scattercarpetExample "Scatter on a carpet"),
    $(example 'contourcarpetExample "Contour on a carpet"),
    $(example 'scatter3dExample "3D scatter"),
    $(example 'surfaceExample "Surface"),
    $(example 'mesh3dExample "3D mesh"),
    $(example 'coneExample "Cone"),
    $(example 'streamtubeExample "Streamtube"),
    $(example 'isosurfaceExample "Isosurface"),
    $(example 'volumeExample "Volume"),
    $(example 'scattergeoExample "Geographic scatter"),
    $(example 'choroplethExample "Choropleth"),
    $(example 'scattermapExample "Tile map scatter"),
    $(example 'densitymapExample "Tile map density"),
    $(example 'choroplethmapExample "Tile map choropleth")
  ]

-- | Lines and markers, with a filled area under a second line.
scatterExample :: Figure 'NoGrid
scatterExample =
  figure
    [ someTrace $
        scatter
          & #x ?~ dataArray [1, 2, 3, 4, 5 :: Double]
          & #y ?~ dataArray [1, 6, 3, 6, 1 :: Double]
          & #mode ?~ Flags (ModeLines :| [ModeMarkers])
          & #name ?~ "lines and markers"
          & #marker % #size ?~ One 10,
      someTrace $
        scatter
          & #x ?~ dataArray [1, 2, 3, 4, 5 :: Double]
          & #y ?~ dataArray [4, 2, 1, 2, 4 :: Double]
          & #fill ?~ ScatterFillTozeroy
          & #line % #shape ?~ ScatterLineShapeSpline
          & #name ?~ "filled spline"
    ]
    & #layout % #title % #text ?~ "Scatter"

-- | Labels that plotly.js moves apart, with a line back to a point whose
-- label is moved away from it.
scatterLabelsExample :: Figure 'NoGrid
scatterLabelsExample =
  figure
    [ someTrace $
        scatter
          & #x ?~ dataArray [1, 1.1, 1.15, 1.2, 1.3, 2, 2.05, 3 :: Double]
          & #y ?~ dataArray [2, 2.1, 1.95, 2.05, 2, 1, 1.05, 3 :: Double]
          & #mode ?~ Flags (ModeMarkers :| [ModeText])
          & #text ?~ Many ["hydrogen", "helium", "lithium", "beryllium", "boron", "carbon", "nitrogen", "oxygen"]
          & #textposition ?~ One ScatterTextpositionAuto
    ]

-- | The same as @scatter@, drawn with WebGL: for many points.
scatterglExample :: Figure 'NoGrid
scatterglExample =
  figure
    [ someTrace $
        scattergl
          & #x ?~ dataArray xs
          & #y ?~ dataArray [sin (x / 40) * cos (x / 7) | x <- xs]
          & #mode ?~ Flags (ModeMarkers :| [])
          & #marker % #color ?~ Many [ColorNumber x | x <- xs]
          & #marker % #colorscale ?~ "Viridis"
    ]
  where
    xs = [0 .. 999 :: Double]

-- | Grouped bars, one set of bars per trace.
barExample :: Figure 'NoGrid
barExample =
  figure
    [ someTrace $ bar & #x ?~ dataArray animals & #y ?~ dataArray [20, 14, 23 :: Int] & #name ?~ "SF Zoo",
      someTrace $ bar & #x ?~ dataArray animals & #y ?~ dataArray [12, 18, 29 :: Int] & #name ?~ "LA Zoo"
    ]
    & #layout % #barmode ?~ LayoutBarmodeGroup
  where
    animals = ["giraffes", "orangutans", "monkeys" :: Text]

-- | A donut: a pie with a hole.
pieExample :: Figure 'NoGrid
pieExample =
  figure
    [ someTrace $
        pie
          & #labels ?~ dataArray ["Oxygen", "Hydrogen", "Carbon dioxide", "Nitrogen" :: Text]
          & #values ?~ dataArray [4500, 2500, 1053, 500 :: Int]
          & #hole ?~ 0.4
    ]

-- | Two overlaid distributions, binned by plotly.js.
histogramExample :: Figure 'NoGrid
histogramExample =
  figure
    [ someTrace $ histogram & #x ?~ dataArray (wave 0) & #opacity ?~ 0.6 & #name ?~ "first",
      someTrace $ histogram & #x ?~ dataArray (wave 1) & #opacity ?~ 0.6 & #name ?~ "second"
    ]
    & #layout % #barmode ?~ LayoutBarmodeOverlay
  where
    wave :: Double -> [Double]
    wave s = [s + sin (i * 1.7) * cos (i * 0.3) * 2 | i <- [1 .. 200]]

-- | Box plots, with every point beside them.
boxExample :: Figure 'NoGrid
boxExample =
  figure
    [ someTrace $
        box
          & #y ?~ dataArray [fromIntegral (i * i `mod` 17) :: Double | i <- [1 .. 40 :: Int]]
          & #name ?~ "squares mod 17"
          & #boxpoints ?~ BoxpointsAll
          & #jitter ?~ 0.3,
      someTrace $
        box
          & #y ?~ dataArray [fromIntegral (i * 7 `mod` 23) :: Double | i <- [1 .. 40 :: Int]]
          & #name ?~ "multiples of 7 mod 23"
          & #boxmean ?~ BoxmeanSd
    ]

-- | A violin plot, showing the box and mean line inside it.
violinExample :: Figure 'NoGrid
violinExample =
  figure
    [ someTrace $
        violin
          & #y ?~ dataArray [sin i * 3 + cos (i * 2.3) | i <- [1 .. 100 :: Double]]
          & #name ?~ "waves"
          & #box % #visible ?~ True
          & #meanline % #visible ?~ True
    ]

-- | A matrix of values, with labelled rows and columns.
heatmapExample :: Figure 'NoGrid
heatmapExample =
  figure
    [ someTrace $
        heatmap
          & #z ?~ dataArray [[1, 20, 30, 50, 1], [20, 1, 60, 80, 30], [30, 60, 1, -10, 20 :: Int]]
          & #x ?~ dataArray ["Monday", "Tuesday", "Wednesday", "Thursday", "Friday" :: Text]
          & #y ?~ dataArray ["Morning", "Afternoon", "Evening" :: Text]
          & #colorscale ?~ "YlGnBu"
    ]

-- | Contours of a function on a grid, labelled.
contourExample :: Figure 'NoGrid
contourExample =
  figure
    [ someTrace $
        contour
          & #z ?~ dataArray [[sin (x / 2) * cos (y / 3) | x <- [0 .. 20 :: Double]] | y <- [0 .. 20 :: Double]]
          & #contours % #showlabels ?~ True
          & #colorscale ?~ "Portland"
    ]

-- | Counts of points in rectangular bins.
histogram2dExample :: Figure 'NoGrid
histogram2dExample =
  figure
    [ someTrace $
        histogram2d
          & #x ?~ dataArray [sin (i * 0.37) * i / 50 | i <- [1 .. 300 :: Double]]
          & #y ?~ dataArray [cos (i * 0.53) * i / 60 | i <- [1 .. 300 :: Double]]
          & #nbinsx ?~ 15
          & #nbinsy ?~ 15
          & #colorscale ?~ "Blues"
          & #reversescale ?~ True
    ]

-- | The density of points as contours, over the points themselves.
histogram2dcontourExample :: Figure 'NoGrid
histogram2dcontourExample =
  figure
    [ someTrace $ histogram2dcontour & #x ?~ dataArray xs & #y ?~ dataArray ys & #colorscale ?~ "Hot" & #reversescale ?~ True,
      someTrace $ scatter & #x ?~ dataArray xs & #y ?~ dataArray ys & #mode ?~ Flags (ModeMarkers :| []) & #marker % #size ?~ One 3 & #marker % #color ?~ One "black"
    ]
  where
    xs = [sin (i * 0.37) * i / 50 | i <- [1 .. 300 :: Double]]
    ys = [cos (i * 0.53) * i / 60 | i <- [1 .. 300 :: Double]]

-- | A small RGB image, given pixel by pixel.
imageExample :: Figure 'NoGrid
imageExample =
  figure
    [ someTrace $
        image
          & #z ?~ dataArray [[[r, g, 128] | g <- [0, 32 .. 255 :: Int]] | r <- [0, 32 .. 255 :: Int]]
    ]

-- | A running total, with relative steps and a total.
waterfallExample :: Figure 'NoGrid
waterfallExample =
  figure
    [ someTrace $
        waterfall
          & #x ?~ dataArray ["Sales", "Consulting", "Purchases", "Other expenses", "Profit" :: Text]
          & #y ?~ dataArray [60, 80, -40, -20, 0 :: Int]
          & #measure ?~ dataArray ["relative", "relative", "relative", "relative", "total" :: Text]
          & #connector % #line % #color ?~ "rgb(63, 63, 63)"
    ]

-- | Stages of a process, each narrower than the last.
funnelExample :: Figure 'NoGrid
funnelExample =
  figure
    [ someTrace $
        funnel
          & #y ?~ dataArray ["Website visit", "Downloads", "Potential customers", "Requested price", "Invoice sent" :: Text]
          & #x ?~ dataArray [39, 27.4, 20.6, 11, 2 :: Double]
    ]
    & #layout % #yaxis % #automargin ?~ Flags (AutomarginLeft :| [])

-- | A funnel drawn as areas, like a pie.
funnelareaExample :: Figure 'NoGrid
funnelareaExample =
  figure
    [ someTrace $
        funnelarea
          & #labels ?~ dataArray ["Visits", "Sign-ups", "Trials", "Purchases" :: Text]
          & #values ?~ dataArray [500, 260, 120, 45 :: Int]
    ]

-- | Daily prices as candles.
candlestickExample :: Figure 'NoGrid
candlestickExample =
  figure
    [ someTrace $
        candlestick
          & #x ?~ dataArray days
          & #open ?~ dataArray [33.0, 33.3, 33.5, 33.0, 34.1 :: Double]
          & #high ?~ dataArray [33.6, 33.8, 34.0, 34.2, 34.6 :: Double]
          & #low ?~ dataArray [32.7, 32.9, 32.8, 32.6, 33.9 :: Double]
          & #close ?~ dataArray [33.1, 33.6, 32.9, 34.0, 34.4 :: Double]
    ]
    & #layout % #xaxis % #rangeslider % #visible ?~ False
  where
    days = ["2024-01-02", "2024-01-03", "2024-01-04", "2024-01-05", "2024-01-08" :: Text]

-- | The same prices as open, high, low and close ticks.
ohlcExample :: Figure 'NoGrid
ohlcExample =
  figure
    [ someTrace $
        ohlc
          & #x ?~ dataArray ["2024-01-02", "2024-01-03", "2024-01-04", "2024-01-05", "2024-01-08" :: Text]
          & #open ?~ dataArray [33.0, 33.3, 33.5, 33.0, 34.1 :: Double]
          & #high ?~ dataArray [33.6, 33.8, 34.0, 34.2, 34.6 :: Double]
          & #low ?~ dataArray [32.7, 32.9, 32.8, 32.6, 33.9 :: Double]
          & #close ?~ dataArray [33.1, 33.6, 32.9, 34.0, 34.4 :: Double]
    ]
    & #layout % #xaxis % #rangeslider % #visible ?~ False

-- | A vector field: an arrow at each point.
quiverExample :: Figure 'NoGrid
quiverExample =
  figure
    [ someTrace $
        quiver
          & #x ?~ dataArray (map fst points)
          & #y ?~ dataArray (map snd points)
          & #u ?~ dataArray [-y | (_, y) <- points]
          & #v ?~ dataArray [x | (x, _) <- points]
          & #anchor ?~ QuiverAnchorCenter
    ]
    & #layout % #yaxis % #scaleanchor ?~ ScaleAnchor (XAxisId (AxisId 1))
  where
    points = [(x, y) | x <- [-2 .. 2 :: Double], y <- [-2 .. 2 :: Double]]

-- | A single number, with its change and a gauge.
indicatorExample :: Figure 'NoGrid
indicatorExample =
  figure
    [ someTrace $
        indicator
          & #mode ?~ Flags (IndicatorModeGauge :| [IndicatorModeNumber, IndicatorModeDelta])
          & #value ?~ 420
          & #delta % #reference ?~ 380
          & #title % #text ?~ "Speed"
          & #gauge % #axis % #range ?~ (0, 500)
          & #gauge % #steps
            .~ Seq.fromList
              [ emptyObj & #range ?~ (0, 250) & #color ?~ "lightgray",
                emptyObj & #range ?~ (250, 400) & #color ?~ "gray"
              ]
    ]

-- | A table of columns, with a styled header.
tableExample :: Figure 'NoGrid
tableExample =
  figure
    [ someTrace $
        table
          & #header % #values ?~ dataArray ["Trace type", "Subplot" :: Text]
          & #header % #fill % #color ?~ One "paleturquoise"
          & #cells % #values ?~ dataArray [["scatter", "pie", "scatter3d"], ["xy", "domain", "scene" :: Text]]
          & #cells % #align ?~ One XanchorLeft
    ]

-- | A hierarchy as rings, from labels and parents.
sunburstExample :: Figure 'NoGrid
sunburstExample =
  figure
    [ someTrace $
        sunburst
          & #labels ?~ dataArray (map fst family)
          & #parents ?~ dataArray (map snd family)
    ]
  where
    family :: [(Text, Text)]
    family = [("Eve", ""), ("Cain", "Eve"), ("Seth", "Eve"), ("Enos", "Seth"), ("Noam", "Seth"), ("Abel", "Eve"), ("Awan", "Eve"), ("Enoch", "Awan"), ("Azura", "Eve")]

-- | A hierarchy as nested rectangles, sized by value.
treemapExample :: Figure 'NoGrid
treemapExample =
  figure
    [ someTrace $
        treemap
          & #labels ?~ dataArray ["Fruit", "Apples", "Pears", "Vegetables", "Carrots", "Leeks", "Kale" :: Text]
          & #parents ?~ dataArray ["", "Fruit", "Fruit", "", "Vegetables", "Vegetables", "Vegetables" :: Text]
          & #values ?~ dataArray [0, 30, 20, 0, 25, 10, 15 :: Int]
          & #textinfo ?~ Flags (TextinfoLabel :| [TextinfoValue])
    ]

-- | A hierarchy as stacked bars.
icicleExample :: Figure 'NoGrid
icicleExample =
  figure
    [ someTrace $
        icicle
          & #labels ?~ dataArray ["All", "Fruit", "Apples", "Pears", "Vegetables", "Carrots", "Leeks" :: Text]
          & #parents ?~ dataArray ["", "All", "Fruit", "Fruit", "All", "Vegetables", "Vegetables" :: Text]
          & #values ?~ dataArray [0, 0, 30, 20, 0, 25, 10 :: Int]
    ]

-- | Flows between nodes.
sankeyExample :: Figure 'NoGrid
sankeyExample =
  figure
    [ someTrace $
        sankey
          & #node % #label ?~ dataArray ["Coal", "Gas", "Solar", "Electricity", "Homes", "Industry" :: Text]
          & #node % #pad ?~ 20
          & #link % #source ?~ dataArray [0, 1, 2, 3, 3 :: Int]
          & #link % #target ?~ dataArray [3, 3, 3, 4, 5 :: Int]
          & #link % #value ?~ dataArray [40, 30, 20, 50, 40 :: Int]
          & #link % #textinfo ?~ Flags (LinkTextinfoValue :| [])
    ]

-- | One vertical axis per dimension, a line per row.
parcoordsExample :: Figure 'NoGrid
parcoordsExample =
  figure
    [ someTrace $
        parcoords
          & #line % #color ?~ Many (map ColorNumber petalLength)
          & #line % #colorscale ?~ "Electric"
          & #dimensions
            .~ Seq.fromList
              [ dimension "sepal length" [5.1, 4.9, 7.0, 6.4, 6.3, 5.8],
                dimension "sepal width" [3.5, 3.0, 3.2, 3.2, 3.3, 2.7],
                dimension "petal length" petalLength
              ]
    ]
  where
    petalLength = [1.4, 1.4, 4.7, 4.5, 6.0, 5.1]
    dimension :: Text -> [Double] -> Obj "parcoords.dimension"
    dimension l vs = emptyObj & #label ?~ l & #values ?~ dataArray vs

-- | Flows of rows through categories.
parcatsExample :: Figure 'NoGrid
parcatsExample =
  figure
    [ someTrace $
        parcats
          & #dimensions
            .~ Seq.fromList
              [ emptyObj & #label ?~ "Hair" & #values ?~ dataArray ["Black", "Black", "Black", "Brown", "Brown", "Brown", "Red", "Brown" :: Text],
                emptyObj & #label ?~ "Eyes" & #values ?~ dataArray ["Brown", "Brown", "Brown", "Brown", "Brown", "Blue", "Blue", "Blue" :: Text],
                emptyObj & #label ?~ "Sex" & #values ?~ dataArray ["Female", "Female", "Female", "Male", "Female", "Male", "Male", "Male" :: Text]
              ]
    ]

-- | Every pair of dimensions plotted against each other.
splomExample :: Figure 'NoGrid
splomExample =
  figure
    [ someTrace $
        splom
          & #dimensions
            .~ Seq.fromList
              [ emptyObj & #label ?~ "a" & #values ?~ dataArray as,
                emptyObj & #label ?~ "b" & #values ?~ dataArray [sin a + a / 3 | a <- as],
                emptyObj & #label ?~ "c" & #values ?~ dataArray [cos (a * 1.3) | a <- as]
              ]
          & #diagonal % #visible ?~ False
    ]
  where
    as = [0, 0.25 .. 6 :: Double]

-- | Points by angle and radius, filled to make a shape.
scatterpolarExample :: Figure 'NoGrid
scatterpolarExample =
  figure
    [ someTrace $
        scatterpolar
          & #r ?~ dataArray [39, 28, 8, 7, 28, 39 :: Double]
          & #theta ?~ dataArray ["A", "B", "C", "D", "E", "A" :: Text]
          & #fill ?~ FillToself
    ]

-- | A rose curve, drawn with WebGL.
scatterpolarglExample :: Figure 'NoGrid
scatterpolarglExample =
  figure
    [ someTrace $
        scatterpolargl
          & #theta ?~ dataArray angles
          & #r ?~ dataArray [abs (cos (4 * t * pi / 180)) | t <- angles]
          & #mode ?~ Flags (ModeLines :| [])
    ]
  where
    angles = [0, 2 .. 360 :: Double]

-- | Bars by direction: a wind rose.
barpolarExample :: Figure 'NoGrid
barpolarExample =
  figure
    [ someTrace $ barpolar & #r ?~ dataArray [77.5, 72.5, 70.0, 45.0 :: Double] & #theta ?~ dataArray directions & #name ?~ "11–14 m/s",
      someTrace $ barpolar & #r ?~ dataArray [57.5, 50.0, 45.0, 35.0 :: Double] & #theta ?~ dataArray directions & #name ?~ "8–11 m/s",
      someTrace $ barpolar & #r ?~ dataArray [40.0, 30.0, 30.0, 35.0 :: Double] & #theta ?~ dataArray directions & #name ?~ "5–8 m/s"
    ]
  where
    directions = ["North", "East", "South", "West" :: Text]

-- | Points whose three parts sum to one.
scatterternaryExample :: Figure 'NoGrid
scatterternaryExample =
  figure
    [ someTrace $
        scatterternary
          & #a ?~ dataArray [0.7, 0.2, 0.1, 0.4 :: Double]
          & #b ?~ dataArray [0.2, 0.6, 0.3, 0.4 :: Double]
          & #c ?~ dataArray [0.1, 0.2, 0.6, 0.2 :: Double]
          & #mode ?~ Flags (ModeMarkers :| [ModeText])
          & #text ?~ Many ["sandy", "silty", "clay", "loam"]
          & #textposition ?~ One ScatterTextpositionTopCenter
          & #marker % #size ?~ One 12
    ]
    & #layout % #ternary % #aaxis % #title % #text ?~ "sand"
    & #layout % #ternary % #baxis % #title % #text ?~ "silt"
    & #layout % #ternary % #caxis % #title % #text ?~ "clay"

-- | A thousand points, drawn with WebGL. Only the proportions of a point's
-- three parts matter, so they need not sum to one.
scatterternaryglExample :: Figure 'NoGrid
scatterternaryglExample =
  figure
    [ someTrace $
        scatterternarygl
          & #a ?~ dataArray (map (part 0) is)
          & #b ?~ dataArray (map (part 1) is)
          & #c ?~ dataArray (map (part 2) is)
          & #mode ?~ Flags (ModeMarkers :| [])
          & #marker % #size ?~ One 4
    ]
  where
    is = [1 .. 1000 :: Double]
    part :: Double -> Double -> Int
    part k i = round (1000 * (1.1 + sin (i * 0.013 * (k + 1) + k)))

-- | Impedances on a Smith chart.
scattersmithExample :: Figure 'NoGrid
scattersmithExample =
  figure
    [ someTrace $
        scattersmith
          & #real ?~ dataArray [0.5, 1, 2, 3, 1 :: Double]
          & #imag ?~ dataArray [0.5, 1, 2, 0, -1 :: Double]
          & #mode ?~ Flags (ModeLines :| [ModeMarkers])
    ]

-- | A carpet: a grid in two parameters, drawn in x and y.
carpetExample :: Figure 'NoGrid
carpetExample = figure [someTrace carpetGrid]

-- The carpet the next two examples draw on as well.
carpetGrid :: Trace Carpet
carpetGrid =
  carpet
    & #a ?~ dataArray [4, 4, 4, 4.5, 4.5, 4.5, 5, 5, 5, 6, 6, 6 :: Double]
    & #b ?~ dataArray [1, 2, 3, 1, 2, 3, 1, 2, 3, 1, 2, 3 :: Double]
    & #y ?~ dataArray [2, 3.5, 4, 3, 4.5, 5, 5.5, 6.5, 7.5, 8, 8.5, 10 :: Double]
    & #aaxis % #title % #text ?~ "a"
    & #baxis % #title % #text ?~ "b"
    & #carpet ?~ "grid"

-- | Lines on a carpet, by its parameters.
scattercarpetExample :: Figure 'NoGrid
scattercarpetExample =
  figure
    [ someTrace carpetGrid,
      someTrace $
        scattercarpet
          & #carpet ?~ "grid"
          & #a ?~ dataArray [4, 4.5, 5, 6 :: Double]
          & #b ?~ dataArray [2.5, 2.5, 2.5, 2.5 :: Double]
          & #mode ?~ Flags (ModeLines :| [ModeMarkers])
    ]

-- | Contours of values on a carpet.
contourcarpetExample :: Figure 'NoGrid
contourcarpetExample =
  figure
    [ someTrace $
        contourcarpet
          & #carpet ?~ "grid"
          & #a ?~ dataArray [4, 4, 4, 4.5, 4.5, 4.5, 5, 5, 5, 6, 6, 6 :: Double]
          & #b ?~ dataArray [1, 2, 3, 1, 2, 3, 1, 2, 3, 1, 2, 3 :: Double]
          & #z ?~ dataArray [1, 1.96, 2.56, 3.0625, 4, 5.0625, 1, 7.5625, 9, 12.25, 15.21, 14.0625 :: Double],
      someTrace carpetGrid
    ]

-- | A helix of points in 3D, coloured by height.
scatter3dExample :: Figure 'NoGrid
scatter3dExample =
  figure
    [ someTrace $
        scatter3d
          & #x ?~ dataArray [cos t | t <- ts]
          & #y ?~ dataArray [sin t | t <- ts]
          & #z ?~ dataArray ts
          & #mode ?~ Flags (ModeMarkers :| [])
          & #marker % #size ?~ One 4
          & #marker % #color ?~ Many (map ColorNumber ts)
          & #marker % #colorscale ?~ "Viridis"
    ]
  where
    ts = [0, 0.1 .. 12 :: Double]

-- | A surface from a matrix of heights.
surfaceExample :: Figure 'NoGrid
surfaceExample =
  figure
    [ someTrace $
        surface
          & #z ?~ dataArray [[sin (x / 3) * cos (y / 4) * 10 | x <- [0 .. 25 :: Double]] | y <- [0 .. 25 :: Double]]
          & #colorscale ?~ "Earth"
    ]

-- | A tetrahedron, from vertices and the triangles between them.
mesh3dExample :: Figure 'NoGrid
mesh3dExample =
  figure
    [ someTrace $
        mesh3d
          & #x ?~ dataArray [0, 1, 2, 0 :: Double]
          & #y ?~ dataArray [0, 0, 1, 2 :: Double]
          & #z ?~ dataArray [0, 2, 0, 1 :: Double]
          & #i ?~ dataArray [0, 0, 0, 1 :: Int]
          & #j ?~ dataArray [1, 2, 3, 2 :: Int]
          & #k ?~ dataArray [2, 3, 1, 3 :: Int]
          & #intensity ?~ dataArray [0, 0.33, 0.66, 1 :: Double]
          & #colorscale ?~ "Viridis"
    ]

-- | Cones showing a 3D vector field.
coneExample :: Figure 'NoGrid
coneExample =
  figure
    [ someTrace $
        cone
          & #x ?~ dataArray [x | (x, _, _) <- grid]
          & #y ?~ dataArray [y | (_, y, _) <- grid]
          & #z ?~ dataArray [z | (_, _, z) <- grid]
          & #u ?~ dataArray [-y | (_, y, _) <- grid]
          & #v ?~ dataArray [x | (x, _, _) <- grid]
          & #w ?~ dataArray [0.3 :: Double | _ <- grid]
          & #sizeref ?~ 0.6
    ]
  where
    grid :: [(Double, Double, Double)]
    grid = [(x, y, z) | x <- [-1, 0, 1], y <- [-1, 0, 1], z <- [0, 1 :: Double]]

-- | Tubes along the flow of a 3D vector field.
streamtubeExample :: Figure 'NoGrid
streamtubeExample =
  figure
    [ someTrace $
        streamtube
          & #x ?~ dataArray [x | (x, _, _) <- grid]
          & #y ?~ dataArray [y | (_, y, _) <- grid]
          & #z ?~ dataArray [z | (_, _, z) <- grid]
          & #u ?~ dataArray [1 :: Double | _ <- grid]
          & #v ?~ dataArray [sin z | (_, _, z) <- grid]
          & #w ?~ dataArray [0.3 * cos y | (_, y, _) <- grid]
          & #starts % #x ?~ dataArray [0, 0, 0 :: Double]
          & #starts % #y ?~ dataArray [1, 2, 3 :: Double]
          & #starts % #z ?~ dataArray [1, 2, 3 :: Double]
    ]
  where
    grid :: [(Double, Double, Double)]
    grid = [(x, y, z) | x <- [0 .. 4], y <- [0 .. 4], z <- [0 .. 4 :: Double]]

-- | Surfaces where a function of 3D space takes chosen values.
isosurfaceExample :: Figure 'NoGrid
isosurfaceExample =
  figure
    [ someTrace $
        isosurface
          & #x ?~ dataArray [x | (x, _, _) <- grid]
          & #y ?~ dataArray [y | (_, y, _) <- grid]
          & #z ?~ dataArray [z | (_, _, z) <- grid]
          & #value ?~ dataArray [x * x + y * y + z * z | (x, y, z) <- grid]
          & #isomin ?~ 0.5
          & #isomax ?~ 1.5
          & #surface % #count ?~ 3
          & #caps % #x % #show ?~ False
          & #caps % #y % #show ?~ False
          & #caps % #z % #show ?~ False
    ]
  where
    grid = [(x, y, z) | x <- steps, y <- steps, z <- steps]
    steps = [-1, -0.75 .. 1 :: Double]

-- | A function of 3D space as translucent layers.
volumeExample :: Figure 'NoGrid
volumeExample =
  figure
    [ someTrace $
        volume
          & #x ?~ dataArray [x | (x, _, _) <- grid]
          & #y ?~ dataArray [y | (_, y, _) <- grid]
          & #z ?~ dataArray [z | (_, _, z) <- grid]
          & #value ?~ dataArray [sin (x * 2) * cos (y * 2) * z | (x, y, z) <- grid]
          & #isomin ?~ -0.5
          & #isomax ?~ 0.5
          & #opacity ?~ 0.15
          & #surface % #count ?~ 15
    ]
  where
    grid = [(x, y, z) | x <- steps, y <- steps, z <- steps]
    steps = [-1, -0.75 .. 1 :: Double]

-- | A flight path between cities, on a globe.
scattergeoExample :: Figure 'NoGrid
scattergeoExample =
  figure
    [ someTrace $
        scattergeo
          & #lat ?~ dataArray [40.71, 51.51, 35.68 :: Double]
          & #lon ?~ dataArray [-74.01, -0.13, 139.69 :: Double]
          & #text ?~ Many ["New York", "London", "Tokyo"]
          & #mode ?~ Flags (ModeLines :| [ModeMarkers])
          & #line % #width ?~ 2
    ]
    & #layout % #geo % #projection % #type ?~ GeoProjectionTypeOrthographic
    & #layout % #geo % #projection % #rotation % #lon ?~ 20
    & #layout % #geo % #projection % #rotation % #lat ?~ 60
    & #layout % #geo % #showocean ?~ True

-- | Countries coloured by a value, located by ISO code.
choroplethExample :: Figure 'NoGrid
choroplethExample =
  figure
    [ someTrace $
        choropleth
          & #locations ?~ dataArray ["CAN", "USA", "MEX", "BRA", "ARG", "FRA", "DEU", "CHN", "IND", "AUS" :: Text]
          & #z ?~ dataArray [82.3, 78.5, 75.0, 75.9, 76.6, 82.7, 81.0, 78.2, 70.8, 83.1 :: Double]
          & #colorscale ?~ "Viridis"
          & #colorbar % #title % #text ?~ "Life expectancy"
    ]

-- | Points on a tile map.
scattermapExample :: Figure 'NoGrid
scattermapExample =
  figure
    [ someTrace $
        scattermap
          & #lat ?~ dataArray [45.50, 43.65, 49.28, 51.05 :: Double]
          & #lon ?~ dataArray [-73.57, -79.38, -123.12, -114.07 :: Double]
          & #text ?~ Many ["Montreal", "Toronto", "Vancouver", "Calgary"]
          & #marker % #size ?~ One 14
    ]
    & #layout % #map % #center % #lat ?~ 50
    & #layout % #map % #center % #lon ?~ -98
    & #layout % #map % #zoom ?~ 2

-- | A heat map of points on a tile map.
densitymapExample :: Figure 'NoGrid
densitymapExample =
  figure
    [ someTrace $
        densitymap
          & #lat ?~ dataArray [45.50 + sin i | i <- [1 .. 60 :: Double]]
          & #lon ?~ dataArray [-73.57 + cos (i * 1.3) * 2 | i <- [1 .. 60 :: Double]]
          & #radius ?~ One 20
    ]
    & #layout % #map % #center % #lat ?~ 45.5
    & #layout % #map % #center % #lon ?~ -73.6
    & #layout % #map % #zoom ?~ 4

-- | Regions of GeoJSON coloured by a value, on a tile map.
choroplethmapExample :: Figure 'NoGrid
choroplethmapExample =
  figure
    [ someTrace $
        choroplethmap
          & #geojson ?~ regionShapes
          & #locations ?~ dataArray (map fst regions)
          & #z ?~ dataArray (map snd regions)
          & #marker % #opacity ?~ One 0.6
    ]
    & #layout % #map % #center % #lat ?~ 35
    & #layout % #map % #center % #lon ?~ 15
    & #layout % #map % #zoom ?~ 2.5
