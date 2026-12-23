Unreleased

* Build with cabal on GHC 9.6, 9.8, 9.10 and 9.12, all tested in CI; drop stack, nix and Travis CI for GitHub Actions
* Formatted with ormolu; hlint clean
* Use optics (optics-core, optics-th) instead of microlens; compose with `%`, not `.`
* Golden test suite (tasty) for the JSON and HTML output
* Multi-package cabal.project: plotlyhs, plotlyhs-gen (schema-driven code generator) and plotlyhs-jupyter
* Vendor plotly.js 4.1.2 (bundle and plot-schema.json) under vendor/plotly.js, updated by scripts/update-plotly-js.sh
* Breaking: a new core generated from plotly.js's schema, covering every trace type and attribute.
  Figures, traces and nested objects are JSON objects with phantom types (`Figure`, `Trace t`, `Obj path`),
  and attributes are optics named by labels (`#marker % #color`)
* `Symbol` also decodes plotly.js's numbers for symbols (`100` or `"100"` for `circle-open`)
* Breaking: `Graphics.Plotly.Base`, `Simple`, `GoG`, `Histogram` and `Utils` are removed
* Breaking: `Graphics.Plotly.Lucid` and `Blaze` render a `Figure`, with `plotly divId figure`;
  `plotlyCDN` loads the vendored plotly.js version instead of the frozen `plotly-latest`
* `Graphics.Plotly.Html`: `toHtml`, `writeHtml` and `showInBrowser`, with `HtmlOptions`
  (plotly.js from the CDN, inline, loaded dynamically or not at all; a whole page or a fragment;
  the div id; responsive sizing). The embedded JSON also escapes U+2028 and U+2029
* `Graphics.Plotly.Json`: `toJson`, `fromJson`, `writeJson` and `readJson`
* `Graphics.Plotly.Image`: `writeImage` and `toImage` (PNG, JPEG, WebP, SVG, PDF), drawn by
  plotly.js in headless Chrome, or by Python's kaleido when there is no Chrome
* Breaking: `Graphics.Plotly.Lucid` and `Blaze` move to the `plotlyhs:lucid` and `plotlyhs:blaze`
  sub-libraries, and gain `plotlyWith`
* plotlyhs-jupyter: IHaskell display instances for `Figure` and `Trace t`
* Breaking: `Figure` is indexed by its subplot grid, `Figure (g :: FigureGrid)`. A plain figure is
  `Figure 'NoGrid`, and its constructor is hidden: build one with `figure`, and reach its parts with
  `#data`, `#layout`, `#config` and `#frames`. `fromJson` reads a `Figure 'NoGrid`
* `Graphics.Plotly.Subplots` and `Graphics.Plotly.Grid`: grids of subplots as types
  (`'[ '[ 'Span 1 2 XY, 'Blank], '[PlotY2, Domain]]`), laid out by `makeSubplots` as plotly.py's
  `make_subplots` does. Traces go in with `addTraceAt @row @col` and `addTraceSecondaryY`. These
  are compile errors with plotlyhs messages: a cell outside the grid or blank, a trace on the wrong
  kind of subplot, a missing secondary y axis, and a malformed grid (ragged, spans overlapping or
  past the edge). `withUniformSubplots` makes grids sized at runtime, and `printGrid` matches
  plotly.py's `print_grid`. Spacing, padding, widths and heights cannot fail: they are clamped
* `Graphics.Plotly.Express`: whole figures from rows of data, as plotly.py's `plotly.express` makes
  them: `scatterOf`, `lineOf`, `barOf`, `histogramOf`, `boxOf`, `imshow`, `sunburstOf`,
  `scatterMapOf` and 14 more, with columns named by accessors (`column "tip" (.tip)`). Grouping
  by colour, symbol, dash or pattern, facets, marginal plots and colour scales match plotly.express,
  checked by `scripts/check-express.py`. Options a chart does not take are compile errors
* Breaking: `withUniformSubplots` takes the kind of its cells, `withUniformSubplots @XY`
* Express: wide-form data, with a list of columns for `#x` or `#y`; the list changes the options'
  type (`Px c a 'WideY`), so a list for a chart that takes one column, or for both axes, is a
  compile error. `wideVariable` and `wideValue` are the melted columns
* Express: animations, with `#animationFrame` and `#animationGroup`
* Express: 14 more builders, for all of plotly.express's charts: `funnelAreaOf`, `scatterMatrixOf`,
  `parallelCategoriesOf`, `icicleOf`, `line3dOf`, `linePolarOf`, `barPolarOf`, `scatterTernaryOf`,
  `lineTernaryOf`, `scatterGeoOf`, `lineGeoOf`, `choroplethOf`, `lineMapOf` and `densityMapOf`. Each
  chart's options are now exactly plotly.express's arguments
* Express: trendlines on `scatterOf` (`#trendline`, `#trendlineScope`, `#trendlineColorOverride`):
  `Ols`, `Lowess`, `Rolling`, `Expanding` and `Ewm`, matching statsmodels and pandas; `olsFit` gives
  a least-squares fit's parameters and R²
* Express: `imshow` takes `RGB` and `RGBA` images (as PNGs by default, or values with
  `#binaryString`), `#zmin`, `#zmax` and `#contrastRescaling`; `imshowStack` draws a stack of images
  as facets or animation frames
  (breaking: its elements are a `Pixel` type, numbers of a fixed size or colours, and it no longer
  takes `#subtitle`, which plotly.express's `imshow` does not)
* Express: `MarginalHeatmap` for `densityHeatmapOf`. Breaking: `Marginal` is indexed by its chart
  (`Marginal 'DensityHeatmapChart`), so the heatmap is a compile error elsewhere, and `Opts` has a
  third parameter, the marginal type
* Express: `columnsOf @Row`, a column per field of a record, as plotly.express takes a whole frame
* Express: breaking: `scatterMatrixOf`, `parallelCoordinatesOf` and `parallelCategoriesOf` take
  their dimensions as a `NonEmpty (Column a)` argument in place of the `#dimensions` option, which
  drew an empty chart when left out. This only ensures that a column is given:
  `parallelCoordinatesOf` still leaves out columns of categories, as plotly.py does, so a chart
  given only those is empty
* Express: breaking: a column's kind (numbers, dates and times, or categories) comes from the type
  of its values (`KindOf`), not the values. A newtype over a number, or a `Value`, is now a column
  of categories: mark it `numeric`. ISO 8601 text is no longer fitted as dates by trendlines unless
  marked `temporal`, and a trendline on a column of categories draws nothing, where plotly.py raises.
  A function polymorphic in a column's value type needs a `ColumnValue b` constraint to call `column`
* Express: figures no longer set attributes that their traces do not have. `densityHeatmapOf`'s
  `#opacity` now sets the trace's `opacity`, where it had no effect; `choroplethOf` ignores `#lat` and
  `#lon`; and a line shape, dash or symbol that a trace cannot draw (such as a star in 3D) is left out
* `Graphics.Plotly.Figure`: trace selectors and traversals (`traces`, `tracesOf`, `updateTraces`,
  `updateTracesOf`, `forEachTrace`), `updateLayout`, `updateXAxes` and `updateYAxes` by cell
  (`inRow @2`, `atCell @1 @2`, checked against the grid at compile time; `primaryY` and
  `secondaryY` pick a y axis, and a `cellY2` index selects only the secondary one),
  shapes and annotations (`addShape`, `addHLine`, `addVRect`, …), and animation helpers
  (`frame`, `playPauseMenu`, `framesSlider`)
* `Graphics.Plotly.Template`: plotly.py's ten templates, and a `Template` type that merges with `<>`;
  `layout.template` is typed as a `Template`
* `Graphics.Plotly.Colors`: plotly.py's colour scales (qualitative, sequential, diverging, cyclical),
  with `toColorscale`, `sampleColorscale` and `nColors`
* Vendor plotly.py 7.1.0's templates and colour scales under vendor/plotly.py, updated by
  scripts/update-plotly-py.sh
* Breaking: the `Shape` enumeration (marker pattern shapes) is now `FillpatternShape`; `Shape` is
  the type of a layout shape
* Breaking: cartesian axes are typed by their dimension. A trace's `xaxis` and `yaxis` are
  `AxisId 'X` and `AxisId 'Y` (`#xaxis ?~ AxisId 2` for `"x2"`), and the `xref` and `yref` of
  shapes, annotations, images and selections are `AxisRef 'X` and `AxisRef 'Y`: `Paper`, `Axis`
  or `AxisDomain` (`"x2 domain"`), replacing `AnnotationXref`. An x reference cannot be given
  where a y one is meant. An `xref` or `yref` that is not a valid id (`"y1"`) is read as unset,
  as plotly.js reads it: `addShapeAt` and friends place such a shape on the cell's axes, and
  `addShape` on the first ones
* Breaking: the attributes linking axes are typed too, replacing the `Anchor`, `Scaleanchor`,
  `Axref` and `Subplots` enumerations and `axisSubplotId`. An axis's `anchor` is an
  `AxisAnchor` of the other dimension (`AnchorFree` or `AnchorAxis`), its `overlaying` an
  `AxisId` of its own, and its `matches` a `SomeAxisId` (`XAxisId` or `YAxisId`), as is its
  `scaleanchor` inside a `ScaleAnchor` (or `NoScaleAnchor`, for `false`). An annotation's
  `axref` and `ayref` are `ArrowRef`s (`ArrowPixel`, or `ArrowAt` an `AxisRef`). A grid's
  `xaxes` and `yaxes` are lists of `GridAxis`, and its `subplots` rows of `GridSubplot`
  (`GridSubplot (AxisId 2) (AxisId 3)` for `"x2y3"`). A splom's `xaxes` and `yaxes` are lists of
  `AxisId`. None of these take an axis's domain, which plotly.js ignores there; an annotation's
  arrow can still refer to one. The generator fails on an enumeration of axes it cannot type
* Breaking: a figure's traces are a `Seq SomeTrace`, so `#data` is one, as is a frame's `#data`;
  `figure`, `addTraces` and `frame` still take a list. Adding traces one at a time no longer copies
  the list each time. Likewise a figure's `#frames` is a `Seq Frame`; `addFrames` still takes a list
* Breaking: an array of objects is a `Seq` of them, and its optic is a `Lens'` onto the `Seq`, empty
  when unset, not onto `Maybe` a list: `#layout % #shapes %~ (|> s)`, `#buttons .~ Seq.fromList bs`.
  Objects keep such arrays, and the objects nested in them, as they are rather than as JSON, so reading
  one and adding to its end does not copy it: adding n shapes, annotations, buttons or steps one at a
  time takes time linear in n, wherever they are nested. An object where an array is meant is read
  as its only element, and elements that are not objects are dropped
* Breaking: `Obj`, `Trace` and `SomeTrace` hide their constructors, and `IsObject` its methods:
  convert from and to JSON with `toObject` and `fromObject`, or with `toJSON` and `parseJSON`.
  `attrKeys` lists the attributes that are set
* Skipping empty cells stops looking once every target cell is drawn on; while one is empty, each
  `addHLine` still looks through all the figure's traces, shapes, annotations and images
* Tests check every JSON golden against plotly.js's schema (keys, enumeration values, value
  types), and CI runs plotly.js's own `Plotly.validate` on them (`scripts/validate-plotly.js`,
  which needs only Node)

0.1.1

* Simple module to help build traces

* remove test-plotly executable


0.1

* Initial release
