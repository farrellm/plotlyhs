{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Examples of the figure helpers: subplots, shapes, templates, colours
-- and animation.
module Gallery.Figures (examples) where

import Data.Aeson (Value (..))
import Data.Maybe (fromMaybe)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as T
import Gallery.Example (Example, example)
import Graphics.Plotly
import Graphics.Plotly.Colors (sampleColorscale, toColorscale)
import Graphics.Plotly.Colors.Qualitative qualified as Qualitative
import Graphics.Plotly.Colors.Sequential qualified as Sequential
import Graphics.Plotly.Template qualified as Template
import Optics.Core

examples :: [Example]
examples =
  [ $(example 'subplotsExample "Subplots of mixed kinds"),
    $(example 'sharedAxesExample "Shared axes and a secondary y axis"),
    $(example 'shapesExample "Lines, rectangles and annotations"),
    $(example 'templateExample "Templates"),
    $(example 'colorsExample "Colour scales"),
    $(example 'animationExample "Animation")
  ]

-- | A grid whose type says what goes where: a 3D scene spanning two rows,
-- a pie, and a polar plot. Placing a trace in a cell of the wrong kind
-- does not compile.
subplotsExample :: Figure ('Grid '[ '[ 'Span 2 1 Scene, Domain], '[ 'Blank, Polar]])
subplotsExample =
  makeSubplots subplotOptions {subplotTitles = ["A helix", "A pie", "A rose"]}
    & addTraceAt @1 @1 (scatter3d & #x ?~ dataArray (map cos ts) & #y ?~ dataArray (map sin ts) & #z ?~ dataArray ts & #mode ?~ Flags (ModeLines :| []))
    & addTraceAt @1 @2 (pie & #labels ?~ dataArray ["a", "b", "c" :: Text] & #values ?~ dataArray [3, 2, 1 :: Int])
    & addTraceAt @2 @2 (scatterpolar & #theta ?~ dataArray degrees & #r ?~ dataArray [abs (sin (2 * d * pi / 180)) | d <- degrees])
    & updateLayout (#showlegend ?~ False)
  where
    ts = [0, 0.2 .. 12 :: Double]
    degrees = [0, 5 .. 360 :: Double]

-- | Two rows sharing their x axes, with a second y axis in the top row.
sharedAxesExample :: Figure ('Grid '[ '[PlotY2], '[XY]])
sharedAxesExample =
  makeSubplots subplotOptions {sharedXAxes = ShareColumns, verticalSpacing = Just 0.05}
    & addTraceAt @1 @1 (line' "temperature" [12, 14, 19, 23, 25, 21])
    & addTraceSecondaryY @1 @1 (bar & #x ?~ dataArray months & #y ?~ dataArray [80, 62, 45, 20, 12, 30 :: Double] & #name ?~ "rain" & #opacity ?~ 0.4)
    & addTraceAt @2 @1 (line' "sunshine" [5, 6, 7, 9, 10, 8])
    & updateYAxes (cellsOf (cellY2 @1 @1)) (#title % #text ?~ "rain (mm)")
  where
    months = ["Jan", "Feb", "Mar", "Apr", "May", "Jun" :: Text]
    line' :: Text -> [Double] -> Trace Scatter
    line' n vs = scatter & #x ?~ dataArray months & #y ?~ dataArray vs & #name ?~ n

-- | A threshold and a highlighted range drawn across every subplot, as
-- plotly.py's @add_hline@ and @add_vrect@ draw them, and an annotation.
shapesExample :: Figure ('Grid '[ '[XY, XY]])
shapesExample =
  makeSubplots subplotOptions {sharedYAxes = ShareRows}
    & addTraceAt @1 @1 (points "north" [3, 5, 4, 7, 6])
    & addTraceAt @1 @2 (points "south" [2, 4, 8, 5, 3])
    & addHLine defaultSpanOptions {annotation = Just (#text ?~ "target"), shapeStyle = #line % #dash ?~ "dash"} (6 :: Double)
    & addVRect defaultSpanOptions {shapeStyle = (#fillcolor ?~ "lightgreen") . (#opacity ?~ 0.3)} (2 :: Double) 3
    & addAnnotation (emptyObj & #x ?~ Number 4 & #y ?~ Number 7 & #text ?~ "peak" & #showarrow ?~ True)
  where
    points :: Text -> [Double] -> Trace Scatter
    points n vs = scatter & #x ?~ dataArray [1 .. 5 :: Int] & #y ?~ dataArray vs & #name ?~ n

-- | plotly.py's templates, here @plotly_dark@. A figure has no template
-- unless one is set.
templateExample :: Figure 'NoGrid
templateExample =
  figure
    [ someTrace $ bar & #x ?~ dataArray quarters & #y ?~ dataArray [3, 5, 4, 6 :: Int] & #name ?~ "2023",
      someTrace $ bar & #x ?~ dataArray quarters & #y ?~ dataArray [4, 6, 6, 8 :: Int] & #name ?~ "2024"
    ]
    & #layout % #title % #text ?~ "Sales"
    & Template.withTemplate Template.plotlyDark
  where
    quarters = ["Q1", "Q2", "Q3", "Q4" :: Text]

-- | plotly.py's colour sequences and scales: a qualitative sequence for
-- categories, and colours sampled from a sequential scale.
colorsExample :: Figure 'NoGrid
colorsExample =
  figure
    ( [ someTrace $ bar & #x ?~ dataArray ["bold " <> T.pack (show i)] & #y ?~ dataArray [1 :: Int] & #marker % #color ?~ One c
      | (i, c) <- zip [1 :: Int ..] (take 5 Qualitative.bold)
      ]
        <> [ someTrace $ bar & #x ?~ dataArray ["viridis " <> T.pack (show i)] & #y ?~ dataArray [1 :: Int] & #marker % #color ?~ One c
           | (i, c) <- zip [1 :: Int ..] (fromMaybe [] (sampleColorscale (toColorscale Sequential.viridis) [0, 0.25 .. 1]))
           ]
    )
    & #layout % #showlegend ?~ False
    & #layout % #yaxis % #visible ?~ False

-- | Frames of a travelling wave, with play and pause buttons and a slider.
animationExample :: Figure 'NoGrid
animationExample =
  figure [someTrace (wave 0)]
    & addFrames frames
    & #layout % #yaxis % #range ?~ (Number (-1.2), Number 1.2)
    & #layout % #updatemenus .~ Seq.fromList [playPauseMenu (emptyObj & #frame % #duration ?~ 100 & #transition % #duration ?~ 0)]
    & #layout % #sliders .~ Seq.fromList [framesSlider (emptyObj & #frame % #duration ?~ 0) frames]
  where
    frames = [frame (T.pack (show k)) [someTrace (wave k)] | k <- [0 .. 11 :: Int]]
    wave :: Int -> Trace Scatter
    wave k =
      scatter
        & #x ?~ dataArray xs
        & #y ?~ dataArray [sin (x - fromIntegral k * pi / 6) | x <- xs]
        & #mode ?~ Flags (ModeLines :| [])
    xs = [0, 0.1 .. 2 * pi :: Double]
