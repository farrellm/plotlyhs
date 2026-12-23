# Plotlyhs 

A Haskell library for data visualization, using [Plotly.js](https://plotly.com/javascript/). Generate interactive charts in HTML from your Haskell data.

This is a fork of plotlyhs, the library begun by @glutamate.

## Installation

plotlyhs is on GitHub only, not Hackage. Add it to your `cabal.project`, with
the commit you want as the `tag`:

```cabal
packages: .

source-repository-package
  type: git
  location: https://github.com/farrellm/plotlyhs.git
  tag: c607200b78dbcc71ea0cb4f2ca482c141c664ff8
```

and to your cabal file, with `optics-core` for the operators:

```cabal
default-language: GHC2024
build-depends:    base, optics-core, plotlyhs, text
```

It builds with GHC 9.6, 9.8, 9.10 and 9.12. The code here and in the gallery
uses `GHC2024`, which needs 9.10. With an older GHC, use `GHC2021` and turn on
`DataKinds`, and also `GADTs` or `LambdaCase` where the code needs them.

For IHaskell notebooks, take `plotlyhs-jupyter` from the same repository, by
adding `subdir: . plotlyhs-jupyter` to the `source-repository-package`. It needs
ZeroMQ's library and headers (`libzmq3-dev` on Debian and Ubuntu), and this in
your `cabal.project`:

```cabal
package ihaskell
  flags: -use-hlint
```

## Example

For more, see the [examples gallery](https://farrellm.github.io/plotlyhs/): every
trace type, subplots and Express charts, each with its source.

```haskell
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

import Graphics.Plotly
import Graphics.Plotly.Html (defaultHtmlOptions, showInBrowser, writeHtml)
import Graphics.Plotly.Image (defaultImageOptions, writeImage)
import Optics.Core

main :: IO ()
main = do
  writeHtml defaultHtmlOptions "plot.html" fig
  writeImage defaultImageOptions "plot.png" fig
  showInBrowser fig

fig :: Figure 'NoGrid
fig =
  figure [someTrace myTrace]
    & #layout % #title % #text ?~ "My plot"

myTrace :: Trace Scatter
myTrace =
  scatter
    & #x ?~ dataArray [1, 2, 3, 4 :: Double]
    & #y ?~ dataArray [500, 3000, 700, 200 :: Double]
    & #mode ?~ Flags (ModeLines :| [ModeMarkers])
```

## Subplots, templates and colours

```haskell
import Graphics.Plotly.Colors.Qualitative qualified as Qualitative
import Graphics.Plotly.Template qualified as Template

panels :: Figure ('Grid '[ '[XY, XY]])
panels =
  makeSubplots subplotOptions {subplotTitles = ["Line", "Bars"], sharedYAxes = ShareRows}
    & addTraceAt @1 @1 myTrace
    & addTraceAt @1 @2 (bar & #y ?~ dataArray [300, 900, 100 :: Double])
    & updateTracesOf @Bar mempty (#marker % #color ?~ One (Qualitative.d3 !! 1))
    & addHLine defaultSpanOptions {annotation = Just (#text ?~ "target")} (1000 :: Double)
    & Template.withTemplate Template.plotlyWhite
```

- **Subplots** (`Graphics.Plotly.Subplots`): the grid is part of the
  figure's type, e.g. `'[ '[ 'Span 1 2 XY, 'Blank], '[PlotY2, Domain]]`.
  The grid can mix subplot kinds (xy, 3D scenes, polar, geo, ternary, tile
  maps, Smith charts, and cells for domain traces such as pies), with row
  and column spans and secondary y axes. `makeSubplots` lays it out as
  plotly.py's `make_subplots` does, with shared axes and titles.
  `addTraceAt @row @col` places a trace. These mistakes don't compile:
  - a cell outside the grid, or a blank one;
  - a trace on the wrong kind of subplot, such as a pie on an xy cell;
  - a missing secondary y axis;
  - overlapping spans.

  `withUniformSubplots @XY` makes grids whose size is only known at runtime.
  `printGrid` shows the grid.
- **Figure helpers** (`Graphics.Plotly.Figure`): select traces by type, cell,
  name or attribute, and update them, typed with `updateTracesOf @Scatter`
  or as traversals (`traces`, `tracesOf`); update the axes of some cells
  (`updateXAxes (inRow @2)`); add shapes and annotations, and lines and
  rectangles across subplots (`addHLine`, `addVLine`, `addHRect`,
  `addVRect`); build animation frames, play and pause buttons, and a frame
  slider.
- **Templates** (`Graphics.Plotly.Template`): plotly.py's ten templates,
  combined with `<>`. A figure has none unless you set one.
- **Colours** (`Graphics.Plotly.Colors`): plotly.py's qualitative,
  sequential, diverging and cyclical colour scales, with `toColorscale`,
  `sampleColorscale` and `nColors`.

## Express

`Graphics.Plotly.Express` makes a whole figure from rows of data in one
call, as plotly.py's `plotly.express` does from a data frame. Name the
columns with accessor functions (`(.bill)` needs `OverloadedRecordDot`):

```haskell
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

import Data.Text (Text)
import Graphics.Plotly
import Graphics.Plotly.Express
import Optics.Core

data Tip = Tip {bill :: Double, tip :: Double, sex :: Text, day :: Text}

tipsByDay :: [Tip] -> Figure 'NoGrid
tipsByDay tips =
  scatterOf tips $
    px
      & #x ?~ column "total_bill" (.bill)
      & #y ?~ column "tip" (.tip)
      & #color ?~ column "sex" (.sex)
      & #facetCol ?~ column "day" (.day)
      & #marginalY ?~ MarginalBox
```

Colouring (or symbols, dashes, patterns) by a column of categories makes a
trace per category, in legend groups; by a column of numbers, a colour
scale. Facets, marginal plots, animation frames, hover data, labels,
category orders and templates work as in plotly.py, and the figures are
the same as plotly.express's (`scripts/check-express.py` checks this),
except that no template is set unless you set one. Each builder takes only
its own options: `barOf rows (px & #symbol ?~ …)` does not compile.

Wide-form data works as in plotly.py: set `#x` or `#y` to a non-empty list
of columns (`.~ (a :| [b])`), and each becomes a trace, coloured by `wideVariable`, the column of their
names.

```haskell
lineOf prices (px & #x ?~ column "date" (.date) & #y .~ (column "AAPL" (.aapl) :| [column "GOOG" (.goog)]))
```

A list changes the type of the options (`Px 'LineChart Price 'WideY`), so
lists for both `#x` and `#y`, or for a chart that takes one column, don't
compile; `#y .~ Nothing` goes back to long form.

`columnsOf @Row` lists every field of a record type (with a `Generic`
instance) as columns, as plotly.express takes a whole data frame.

Scatter plots take trendlines: least squares, LOWESS, and pandas' rolling,
expanding and exponentially weighted windows, each a typed `Trendline`
whose results match statsmodels' and pandas'.

```haskell
scatterOf tips (px & #x ?~ column "total_bill" (.bill) & #y ?~ column "tip" (.tip) & #trendline ?~ Lowess 0.5)
```

`imshow` draws a matrix of numbers as a heatmap, or of `RGB` or `RGBA`
colours as an image (a PNG by default, as plotly.express does), and
`imshowStack` draws a stack of images as facets or animation frames.
`densityHeatmapOf` takes `MarginalHeatmap`, which no other chart does: a
marginal plot's type is indexed by its chart.

There are 37 builders, one per plotly.express function (and `imshowStack`): scatter, line,
area, bar, pie, funnel and funnel area, timeline; histograms, box, violin,
strip and ECDF plots; density heatmaps and contours, and images; scatter
matrices, parallel coordinates and categories; sunbursts, treemaps and
icicles; 3D, polar and ternary scatter and line plots, and polar bars; and
points, lines, choropleths and densities on geographic and tile maps.

## Output

- **HTML** (`Graphics.Plotly.Html`): `toHtml` and `writeHtml` render a whole
  page or a fragment. plotly.js comes from its CDN, pinned to the vendored
  version (`CDN`), is embedded (`Inline`), is loaded when the figure is drawn
  (`Dynamic`, for notebooks), or is left to the page (`None`). `showInBrowser`
  opens a figure in a web browser.
- **JSON** (`Graphics.Plotly.Json`): `toJson`, `fromJson`, `writeJson` and
  `readJson`, in plotly.js's figure format, which plotly.py
  (`plotly.io.from_json`) and PlotlyBase.jl read too.
- **Images** (`Graphics.Plotly.Image`): `writeImage` writes PNG, JPEG, WebP,
  SVG or PDF. It runs a headless Chrome or Chromium (found on the `PATH`, or
  set `PLOTLYHS_CHROME`), with no Python needed; without one, it uses Python's
  `kaleido` (version 1 or later) if it is installed.
- **lucid and blaze-html**: the `plotlyhs:lucid` and `plotlyhs:blaze`
  sub-libraries provide `Graphics.Plotly.Lucid` and `Graphics.Plotly.Blaze`,
  so the core depends on neither.
- **Jupyter**: with the `plotlyhs-jupyter` package, IHaskell notebooks display
  figures and traces.

Every trace type and attribute of plotly.js is available, generated from
plotly.js's schema (`vendor/plotly.js/plot-schema.json`) by `plotlyhs-gen` into
`src-gen/`. The colour scales come from plotly.py (`vendor/plotly.py/`), along
with its templates. Regenerate the code with `cabal run plotlyhs-gen` after
updating either with `scripts/update-plotly-js.sh` or
`scripts/update-plotly-py.sh`.
