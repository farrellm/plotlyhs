1.0.0 (unreleased)

A rewrite. Every trace type and attribute of plotly.js 4.1.2 is available, through optics generated
from its schema, and the library reaches plotly.py's level: subplots, templates, colour scales,
images, and `Graphics.Plotly.Express`, a port of `plotly.express`. Nothing keeps the 0.2.2 API, so
code that uses it has to be rewritten.

Moving from 0.2.2:

* `Graphics.Plotly.Base`, `Simple`, `GoG`, `Histogram` and `Utils` are gone. Use the optics of
  `Graphics.Plotly` for `Base` and `Simple`, and the builders of `Graphics.Plotly.Express` for `GoG`
  (`scatterOf`) and `Histogram` (`histogramOf`)
* Attributes are reached with optics (`optics-core`), not microlens: labels, composed with `%`, as in
  `scatter & #marker % #color ?~ One c`. An attribute is a lens onto a `Maybe`, so set it with `?~`;
  a nested object is a lens onto the object
* A plot is a `Figure`, made by `figure` from its traces, with its layout, config and frames. Titles
  are objects, as plotly.js 3 and later need: `#layout % #title % #text ?~ "My plot"`
* `Graphics.Plotly.Lucid` and `Graphics.Plotly.Blaze` are in the sub-libraries `plotlyhs:lucid` and
  `plotlyhs:blaze`, and render a `Figure`: `plotly divId figure`, or `plotlyWith` for options.
  `plotlyCDN` loads the plotly.js version the library was made for, not `plotly-latest`, which has
  been plotly.js 1.58 since 2021
* It builds with cabal, on GHC 9.6, 9.8, 9.10 and 9.12, all tested in CI. The stack, nix and Travis
  files are gone

Core (`Graphics.Plotly`):

* Figures, traces and nested objects are JSON objects with phantom types: `Figure g`, `Trace t`,
  `Obj path`. Their constructors are hidden: convert with `toObject` and `fromObject`, or with
  `toJSON` and `parseJSON`; `attr` reaches any attribute by its path, untyped, and `attrKeys` lists
  those that are set
* Enumerations, flag lists, colours, colour scales, angles and subplot ids are types, not text.
  `Symbol` also reads plotly.js's numbers for symbols (`100` or `"100"` for `circle-open`)
* Axes are typed by dimension, so an x reference cannot be given where a y one is meant: `AxisId 'X`,
  `AxisRef 'X` (`Paper`, `Axis` or `AxisDomain`), and types for the attributes that link axes
  (`AxisAnchor`, `ScaleAnchor`, `ArrowRef`, `GridAxis`, `GridSubplot`). A reference that is not valid
  (`"y1"`) reads as unset, as in plotly.js
* A figure's traces and frames, and arrays of objects such as shapes and buttons, are `Seq`s, so
  adding to them one at a time takes linear time

Output:

* `Graphics.Plotly.Html`: `toHtml`, `writeHtml` and `showInBrowser`, with `HtmlOptions`: plotly.js
  from its CDN, inline, loaded dynamically or not at all; a whole page or a fragment; the div id;
  responsive sizing. JSON embedded in a page is escaped, so a label cannot end the script
* `Graphics.Plotly.Json`: `toJson`, `fromJson`, `writeJson` and `readJson`, in the format plotly.py
  and PlotlyBase.jl read
* `Graphics.Plotly.Image`: `writeImage` and `toImage` (PNG, JPEG, WebP, SVG, PDF), drawn by plotly.js
  in headless Chrome, or by Python's kaleido when there is no Chrome
* The package `plotlyhs-jupyter` shows figures and traces in IHaskell notebooks

Subplots and figure helpers:

* `Graphics.Plotly.Subplots`: grids of subplots as types (`'[ '[ 'Span 1 2 XY, 'Blank], '[PlotY2, Domain]]`),
  laid out by `makeSubplots` as plotly.py's `make_subplots` does. A figure's type says its grid,
  `Figure ('Grid …)`, or `Figure 'NoGrid`. Traces go in with `addTraceAt @row @col` and
  `addTraceSecondaryY`. These are compile errors that say what is wrong: a cell outside the grid or
  blank, a trace on the wrong kind of subplot, a missing secondary y axis, and a malformed grid.
  `withUniformSubplots @XY` makes grids sized at runtime, and `printGrid` shows a grid
* `Graphics.Plotly.Figure`: trace selectors and traversals (`traces`, `tracesOf`, `updateTraces`,
  `updateTracesOf`, `forEachTrace`); `updateLayout`, and `updateXAxes` and `updateYAxes` by cell
  (`inRow @2`, `atCell @1 @2`); shapes and annotations (`addShape`, `addHLine`, `addVRect`, …); and
  animations (`frame`, `playPauseMenu`, `framesSlider`)
* `Graphics.Plotly.Template`: plotly.py's ten templates, and a `Template` type that merges with `<>`
* `Graphics.Plotly.Colors`: plotly.py's colour scales (qualitative, sequential, diverging, cyclical),
  with `toColorscale`, `sampleColorscale` and `nColors`

Express (`Graphics.Plotly.Express`):

* 37 builders, for all of plotly.express's charts, make whole figures from rows of data, with columns
  named by accessors: `scatterOf tips (px & #x ?~ column "bill" (.bill) & #y ?~ column "tip" (.tip))`.
  The figures match plotly.express's, which `scripts/check-express.py` checks, except that no
  template is set unless asked for
* Each chart takes plotly.express's arguments for it; any other option is a compile error
* Grouping by colour, symbol, dash or pattern, facets, marginal plots, error bars, hover data, labels
  and category orders, and animations (`#animationFrame`)
* Wide-form data, with a list of columns for `#x` or `#y`, or a record's fields with `columnsOf @Row`
* Trendlines on `scatterOf`: `Ols`, `Lowess`, `Rolling`, `Expanding` and `Ewm`, matching statsmodels
  and pandas; `olsFit` gives a least-squares fit's parameters and R²
* `imshow` draws matrices of numbers, and `RGB` and `RGBA` images; `imshowStack` draws a stack of
  images as facets or animation frames
* Different from plotly.express: a column is numbers, times or categories by the type of its values,
  not by the values (`numeric`, `temporal` and `discrete` say otherwise), and a trendline on
  categories draws nothing instead of failing

Development:

* `plotlyhs-gen` generates the modules in `src-gen/` from plotly.js's schema and plotly.py 7.1.0's
  templates and colour scales, all vendored under `vendor/`
* The tests compare JSON and HTML with golden files, check the JSON against plotly.js's schema, and in
  CI, against plotly.js's own `Plotly.validate`
* An [examples gallery](https://farrellm.github.io/plotlyhs/), and Haddock documentation of every
  export


0.1.1

* Simple module to help build traces

* remove test-plotly executable


0.1

* Initial release
