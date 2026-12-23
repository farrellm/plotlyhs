# Modernization plan

Goal: full coverage of plotly.js (currently 4.1.2: 47 trace types, ~9,000
attributes), at parity with plotly.py and PlotlyBase.jl/PlotlyJS.jl, with a
typed Haskell API.

## Decisions

- **Core:** figures are JSON objects underneath, with phantom types on top.
  Typed optics are generated from plotly.js's `plot-schema.json`.
- **Optics, not microlens.** Use `optics-core`. Attributes are reached through
  `LabelOptic` instances, so user code reads
  `scatter & #x .~ xs & #marker % #color .~ red`.
- **A clean break, with no compatibility shims.** `Graphics.Plotly.Base`,
  `Simple`, `GoG` and `Histogram` are deleted, not deprecated. Releases are
  version tags on GitHub only; nothing is published to Hackage.
- **In scope:** static image export and Jupyter support (package `plotlyhs-jupyter`).

## Known bugs in 0.2.2 (the rewrite must not repeat them)

- `plotlyCDN` loads `plotly-latest.min.js`, which has been frozen at v1.58.5
  since 2021.
- `title` and axis titles are sent as strings, and the layout uses
  `titlefont`. plotly.js 3.0 removed both: a title must be an object,
  `{text, font, ...}`.
- `HoverMode`'s `False` constructor encodes as the string `"False"`. It also
  clashes with `Prelude.False` for anyone who imports `Graphics.Plotly`.
- Some attributes are sent under the wrong key and silently ignored:
  `sizeMode` (plotly expects `sizemode`), `annotataonbgcolor` (a typo), and a
  top-level `layout.zaxis` (plotly only accepts it inside `layout.scene`).
- GoG colours: `RGBA Double` produces `rgb(r,g,b,a)` with alpha scaled to 0–256.
  `RGB Double` scales by 256 instead of 255.
- Trace JSON is spliced into `<script>` unescaped, so a `</script>` in any label
  breaks the page and allows injection.
- `{displayModeBar: false}` is hard-coded, and there is no way to pass config.
- `hbox`/`vbox` set `mode` and `hcontour` sets `orientation`, attributes those
  traces don't have.
- `histogram` crashes on empty input and puts the maximum value in an extra bin.

## Phase 0 — Groundwork (done)

- Vendor `plot-schema.json` and `plotly.min.js` for plotly.js 4.1.2 under
  `vendor/plotly.js/`, with a script that updates both to a new version.
- Replace `microlens`/`microlens-th` with `optics-core`/`optics-th`.
- Add a tasty test suite with golden JSON tests, run in CI.
- Turn the repo into a multi-package `cabal.project` with three packages:
  - `plotlyhs` (core),
  - `plotlyhs-gen` (the code generator, not a dependency of the core),
  - `plotlyhs-jupyter`.

## Phase 1 — Generated core (done)

- `Graphics.Plotly.Core`:
  - `newtype Trace (t :: TraceType) = Trace Object`, and
    `newtype Obj (path :: Symbol) = Obj Object` for nested attribute objects
    (`Obj "scatter.marker"`, `Obj "layout.xaxis"`, …). `Layout`, `Config`,
    `Frame` and `Animation` are `Obj "layout"` and so on;
  - `data Figure = Figure { data_ :: [SomeTrace], layout :: Layout, config :: Config, frames :: [Frame] }`,
    which encodes to plotly's standard figure JSON so it can be exchanged with
    plotly.py (`pio.from_json`) and PlotlyBase.jl;
  - `SomeTrace` is an untyped trace; `fromSomeTrace` recovers a typed one;
  - untyped escape hatches: `attr :: IsObject s => Text -> Lens' s (Maybe Value)`
    takes a dotted path (`"marker.line.width"`), plus `rawTrace`.
- The generator (`plotlyhs-gen`) reads the schema and emits committed modules
  under `src-gen/`, and keeps the cabal file's module list current:
  - `Graphics.Plotly.Trace.<Name>`: a constructor (e.g. `scatter :: Trace Scatter`),
    `LabelOptic` instances for each attribute of the trace and its nested
    objects, and Haddock text from the schema's descriptions;
  - `Graphics.Plotly.Layout` and `Graphics.Plotly.Layout.*` (one module per
    large layout object: axes, scenes, geo, polar, legend, …), with
    `xaxisN :: Int -> Lens' Layout (Obj "layout.xaxis")` and the like for
    numbered subplots; trace types' layout attributes (`barmode`, …) are merged
    in;
  - `Graphics.Plotly.Config`, `Frame`, `Animation`, `TraceType`, `Version`;
  - one Haskell type per schema value kind:

    | Schema value kind | Haskell type |
    |---|---|
    | enumerated | a sum type per distinct value set, deduplicated across the schema, in `Graphics.Plotly.Enums` |
    | flaglist | `Flags a`, with a generated flag type |
    | color | `Color` |
    | colorlist | `[Color]` |
    | colorscale | `Colorscale` |
    | data_array | `DataArray` (built with `dataArray`) |
    | info_array | a tuple, or a list |
    | subplotid | `SubplotId` |
    | angle | `Angle` |
    | any | `Value` |
    | arrayOk | `ArrayOk a` (`One a` or `Many [a]`) |
- Every attribute's optic is a `Lens'` onto `Maybe a`, so an unset field is
  omitted from the JSON. A nested object's optic is a `Lens'` onto the object,
  empty when unset, so optics compose: `#marker % #line % #width`.
- A test (`plotlyhs-gen`'s `generated` suite, and `plotlyhs-gen --check`)
  regenerates the code and fails if it differs from what is committed.
- `Base`, `Simple`, `GoG`, `Histogram` and `Utils` are deleted. `Lucid` and
  `Blaze` render a `Figure` until Phase 2 replaces them.

## Phase 2 — Output (done)

- `Graphics.Plotly.Html` takes an `HtmlOptions` record:
  - how to include plotly.js: `CDN version`, `Inline` (the vendored bundle,
    embedded with `file-embed`), `Dynamic`, or `None`. `Dynamic` replaces the
    planned `Require`: plotly.js 3 and later are not AMD modules (they always
    set `window.Plotly`), so it loads the CDN bundle with a `script` tag, once
    per page, unless the page already has plotly.js;
  - `fullHtml`, a `divId` (by default a hash of the figure's JSON, so the
    output is deterministic), and `responsive`. There is no `config` option:
    the figure carries its own.
- `<`, `>`, `&`, U+2028 and U+2029 are escaped in the embedded JSON.
- The CDN link is pinned to the vendored version.
- `toHtml`, `writeHtml`, `showInBrowser` in `Graphics.Plotly.Html`; `toJson`,
  `fromJson`, `writeJson`, `readJson` in `Graphics.Plotly.Json`. Neither
  module is re-exported by `Graphics.Plotly` (`toHtml` would clash with
  lucid's and blaze's).
- `Graphics.Plotly.Lucid` and `Graphics.Plotly.Blaze` are thin wrappers, in
  the public sub-libraries `plotlyhs:lucid` and `plotlyhs:blaze`.
- Static images in `Graphics.Plotly.Image` (`writeImage`, `toImage`: PNG,
  JPEG, WebP, SVG, PDF):
  - headless Chrome/Chromium, run with `--dump-dom`: the page calls
    `Plotly.toImage` and writes the result, base64-encoded, into the DOM. A
    PDF is drawn as SVG and printed with `--print-to-pdf`. No Python needed;
  - fallback: Python `kaleido>=1`, given the vendored bundle;
  - CI runs the image tests with the runner's preinstalled Chrome.
- `plotlyhs-jupyter`: IHaskell display instances for `Figure` and `Trace t`,
  as `text/html` (the `Dynamic` loader) with `text/plain`. The
  `application/vnd.plotly.v1+json` output is blocked upstream: IHaskell
  (0.13 and master) sends a custom MIME type's data as a JSON string, and
  plotly's renderers need an object. IHaskell's `use-hlint` flag is off in
  `cabal.project`, since hlint does not yet allow aeson 2.3.

## Phase 3 — Figure helpers (done)

- **Grids as types.** `Figure (g :: FigureGrid)` is `'NoGrid`, or `'Grid` of
  rows of `CellSpec`s (`'Plot kind`, `PlotY2`, `'Span rows cols spec`,
  `'Blank`) (`Graphics.Plotly.Grid`).
  - Misuse is a compile error with a plotlyhs message, never a runtime
    `error`: a cell outside the grid or blank, a trace whose kind does not
    match the cell's (or that has no subplot of its own, like `splom`), a
    missing secondary y axis, a malformed grid (ragged, empty, spans
    overlapping or past the edge), or a row or column outside the grid when
    selecting cells.
  - Each check is a type family that is an equality with `'()`. `check`
    uses the equality's evidence, so the check is not a redundant constraint
    and deferred type errors fire, which `test/TypeErrors.hs` relies on.
  - `TraceSubplotKind` and `TraceName` are generated from the schema. A
    `SubplotKind` is `SubplotXY`, `SubplotDomain`, or `SubplotNamed` of a
    `NamedKind` (scene, polar, …), so functions on named kinds are total;
    `splom` has no kind (`'Nothing`). Everything about a named kind (its
    layout key, trace attribute, cell type and docs) comes from the
    generator's `schemaNamedKinds`, read from the schema and checked
    against the hand-kept `namedKindNames` (cell names and docs). From it
    the generator emits
    `Graphics.Plotly.SubplotKind`: the kinds, `CellSpec` and its synonyms
    (`XY`, `Scene`, …), `KindName`, and `KnownSubplotKind`.
  - The constructor of `Figure` is hidden, so a typed figure always has the
    layout its type describes.
    Where its subplots are is a `FigureGridInfo g`, a GADT that is empty
    for `'NoGrid`, so code for grids gets the `GridInfo` with no impossible
    case to handle.
- `Graphics.Plotly.Subplots`: `makeSubplots @g subplotOptions`, with
  shared x/y axes, start cell, spacing, column widths and row heights (as
  functions of the column or row number), cell padding, and
  subplot/column/row/x/y titles.
  - It reproduces plotly.py's `make_subplots` layout exactly;
    `scripts/check-figures.py` compares the goldens with plotly.py's output.
  - Options cannot fail: spacing and padding are clamped.
  - Insets are not supported. Smith charts are, although plotly.py's
    `make_subplots` does not support them.
  - `addTraceAt @r @c` and `addTraceSecondaryY @r @c` place a trace.
  - `CellIx` values (`cell @r @c`, `cellY2`) and `addTraceIn` place traces
    by cell values. `withUniformSubplots` uses them for grids sized at
    runtime, which Phase 4's faceting uses.
  - `printGrid` matches plotly.py's `print_grid`.
- `Graphics.Plotly.Figure`:
  - **Selecting traces:** a `Selector g` is a predicate (`ofType @t`,
    `atIndex`, `named`, `inCells`, `onSecondaryY`, `withAttr`, `where_`),
    combined with `<>`. `traces` and `tracesOf @t` are traversals.
    `updateTraces`, `updateTracesOf`, `forEachTrace` and `selectTraces`
    wrap them.
  - **Axes:** `updateLayout`, plus `updateXAxes`/`updateYAxes` (and the
    `xaxes`/`yaxes` traversals), which take `Cells g` (`allCells`,
    `inRow @r`, `inCol @c`, `atCell @r @c`, `cellsOf`), checked against the
    grid.
  - **Shapes and annotations:** `addShape`, `addAnnotation` and their `...At`
    forms. `addHLine`, `addVLine`, `addHRect` and `addVRect` take
    `SpanOptions` and follow plotly.py's `add_hline` family, including
    annotation positions (an `AnnotationPosition` type) and skipping empty
    subplots.
  - **Animation:** `frame`, `addFrames`, `animationButton`,
    `playPauseMenu` and `framesSlider`.
- Templates: plotly.py 7.1.0's 10 template JSON files are vendored under
  `vendor/plotly.py/templates/` (by `scripts/update-plotly-py.sh`) and
  embedded in `Graphics.Plotly.Template`.
  - The generator emits `Graphics.Plotly.Template.Builtin` from that
    directory: a binding per file and the `templates` list. Each binding
    is a Template Haskell splice that decodes its file when the library is
    compiled, so a malformed template is a compile error.
  - `Template` merges with `<>`, as plotly.py's `merge_templates` does.
  - The generator types `layout.template` as `Template`.
  - No template is applied by default.
- `Graphics.Plotly.Colors`: plotly.py's colour scales are extracted (with
  Python's `ast`, without importing plotly) to `vendor/plotly.py/colors.json`.
  - The generator emits `Graphics.Plotly.Colors.{Qualitative,Sequential,Diverging,Cyclical}`
    from that file.
  - Helpers: `toColorscale`, `namedColorscale`, `sampleColorscale` and
    `nColors`.
- The names generated enumerations must not take are found, not listed
  (`PlotlyGen.Reserved`): what the hand-written modules in `src/` export
  (other than `Internal` ones), what the generator declares in its other
  modules, and a few Prelude and library names. The generator reports each
  enumeration that a reserved name renamed: the old `Shape` enumeration is
  `FillpatternShape`, since `Shape` is the type of a layout shape.
  The scanner reads every branch of a CPP conditional, and fails on source
  it cannot read (another CPP directive, an unterminated comment or string,
  an export item or top-level declaration it does not recognise, a
  re-export of a module whose names it does not know) rather than skipping
  it.

## Phase 4 — Express-style API (`Graphics.Plotly.Express`) (done)

- Builders over `[a]` with accessor functions (e.g. `scatterOf`, `lineOf`,
  `barOf`), each returning a `Figure`:

  | Category | Builders |
  |---|---|
  | Basic | `scatterOf`, `lineOf`, `areaOf`, `barOf`, `pieOf`, `funnelOf` |
  | Distributions | `histogramOf` (native `histogram` trace), `boxOf`, `violinOf`, `ecdfOf`, `stripOf` |
  | 2D and images | `densityHeatmapOf`, `densityContourOf`, `imshow` |
  | Specialized | `scatter3dOf`, `scatterPolarOf`, `parallelCoordinatesOf`, `sunburstOf`, `treemapOf`, `timelineOf`, `scatterMapOf`/`choroplethMapOf` |
- An options record covering colour, symbol, size, facet_row/facet_col/facet_wrap,
  hover data, labels, template and marginals.
- Grouping by colour or symbol produces one trace per group, with legend groups.
  Faceting builds on Phase 3's subplots, through `withUniformSubplots` (grids sized at runtime).

Progress:

- All 22 builders are in `Graphics.Plotly.Express`. Each takes the rows
  and a `Px chart a`: `scatterOf rows (px & #x ?~ column "tip" (.tip))`.
  - A `Column a` is a name and an accessor to JSON. Its values are
    categories if they are not all numbers, or if made with `discrete`.
    `TimeColumn a` (accessor to `LocalTime`) is for `timelineOf`.
  - One options record, `Opts`, holds every option. A chart's options
    are listed by the type family `ChartOptions`; setting another is a
    compile error ("plotlyhs: barOf has no option #symbol"), tested in
    `test/TypeErrors.hs`.
- `Graphics.Plotly.Internal.Express` ports plotly.py 7.1.0's
  `plotly/express/_core.py`: the default cascade, `build_dataframe`'s
  special cases (missing x or y, histogram and ECDF columns, timelines),
  path hierarchies, `infer_config`, grouping and category orders,
  `make_trace_kwargs` (hover templates, custom data, sizes, error bars,
  colour axes), `init_figure` (facets, wrapping, marginals) and the axis
  configuration of each kind of subplot. `imshow` covers 2D numeric
  matrices.
  - Each chart is an instance of `KnownChart`, whose `Descriptor` says how
    it prepares its data, uses its colour column, and sets its trace, layout
    and axes (issue #35). It is indexed by the kind of subplot its traces
    are drawn on, so faceting places them with `withUniformSubplots` and
    `placeIn`, checked by type; only charts on x and y axes can have
    marginal plots and trendlines.
  - Traces stay `Trace t` until they are placed. What the data sets on each
    type of trace is its instance of `ExpressTrace`, through the generated
    optics, so an attribute a trace does not have is a type error.
  - Options are named by `option @"color"`, checked against the fields of
    `Opts`, and `Direct` is the one table of options that name a column.
  - Colour sequences, symbol sequences and the continuous scale come from
    the template if one is set, otherwise from plotly.py's default
    (`plotly`) template, but no template is set unless asked for.
- 43 goldens under `test/golden/express/`; `scripts/check-express.py`
  makes each with plotly.express and compares, after decoding typed arrays,
  dropping plotly.express's template and empty objects, and dropping
  microseconds from times. All match.
- Follow-up: every plotly.express chart, wide-form data and animations.
  - 14 more builders cover the rest of plotly.express's functions: funnel
    area, scatter matrix, parallel categories, icicle, 3D lines, polar
    lines and bars, ternary scatter and lines, geographic scatter, lines
    and choropleths, tile-map lines and densities. Each chart's
    `ChartOptions` are now generated from plotly.express's own function
    signatures (less trendlines), so the options match exactly.
  - Wide-form data: `#x` or `#y` takes a list of columns. `Px` has a third
    index, its `Form` (`'Long`, `'WideX`, `'WideY`), and the labels for
    `x` and `y` change it by the type of the value set, through
    `LabelPx` instances chosen by functional dependencies. A list for a
    chart that is not cartesian (as plotly.py's `cartesians`), or for both
    axes, is a type error. The engine melts the data as `build_dataframe`
    does; `wideVariable` and `wideValue` name the melted columns.
  - Animations: `#animationFrame` makes frames, with plotly.py's play and
    stop buttons and slider; `#animationGroup` sets `ids`.
  - 36 more goldens (79 in all) are checked against plotly.express, and
    type-error tests cover wide-form misuse.
- Follow-up: trendlines, colour images, marginal heatmaps and whole
  records.
  - Trendlines (`#trendline` on `scatterOf`): `Ols`, `Lowess`, `Rolling`,
    `Expanding` and `Ewm`, with typed options in place of plotly.express's
    `trendline_options` dictionary. `Graphics.Plotly.Internal.Express.Trendline`
    ports statsmodels' OLS (closed form) and LOWESS (its Cython, line by
    line) and pandas' window aggregates, checked against them to within
    1e-11 before porting; the hover headers use ports of Python's `%g` and
    `%f`. `TrendlineOverall` adds one trendline to each subplot with traces.
    LOWESS with tied x values depends on numpy's unstable sort, and with a
    tiny `frac` on rounding noise, so the goldens use distinct x values.
  - `imshow` takes any `Pixel` type: numbers (by numpy dtype through
    `Channel`), `RGB` and `RGBA`. Colour images are PNGs by default
    (`Graphics.Plotly.Internal.Png`, zlib), with plotly.express's rescaling;
    the check compares PNGs by their pixels. `imshowStack` (its own
    `ImshowStackChart`) slices a stack into facets and animation frames by
    columns of the images' numbers.
  - `Marginal c` is a GADT indexed by the chart: `MarginalHeatmap` needs
    `'DensityHeatmapChart`, with a custom type error elsewhere. `Opts` has a
    third parameter, the marginal type.
  - `columnsOf @Row` (via `Generic`) stands in for a data frame's own wide
    form: `lineOf rows (px & #y .~ columnsOf @Row)` matches `px.line(df)`.
  - 26 more goldens (105 in all) match plotly.express.
- Not supported: per-channel `zmin`/`zmax`, JPEG images, `ewm` sums
  (pandas refuses them without `adjust`), and `px.get_trendline_results`'s
  statsmodels objects (`olsFit` gives the parameters and R²).

## Phase 5 — Quality and docs

- In the tests, validate the emitted JSON against the schema (keys, enum
  values, value types) in Haskell. In CI, also run plotly.js's
  `Plotly.validate` under Node.

  Progress:

  - `test/Validate.hs` checks JSON against `plot-schema.json`, following
    plotly.js's coercion rules: keys (subplot objects such as `xaxis2`
    included), containers and arrays of them, and each value kind
    (enumerations and their regexes, flag lists, ranges of numbers and
    integers, colours, colour scales, subplot ids, info arrays).
    Trace types' layout attributes are merged in, as the generated `Layout`
    has them. It is stricter than plotly.js where
    plotlyhs should never rely on leniency: meta keys are not attributes,
    `arrayOk` arrays are checked element by element, numbers are never
    strings.
  - The `schema` test group checks every JSON golden (130 files) with it,
    and has tests that it finds each kind of mistake.
  - `scripts/validate-plotly.js` runs `Plotly.validate` from the vendored
    bundle in plain Node (a vm context with a stub DOM, no npm packages),
    in its own CI job. It fails on everything but the codes that depend on
    defaults (`unused`, `invisible`, `dynamic`; `--all` shows them), after
    checking the values of `unused` attributes again, since it calls an
    invalid value with no default to fall back on `unused` too. It
    works around two bugs in `Plotly.validate`, still in plotly.js 4.3.1:
    it throws on a `layout.legend` when the legend is hidden (as with one
    trace), so the legend is checked on its own as `legend2`
    (plotly/plotly.js#8262); and it checks a `subplotid` without its
    `regex`, so it refuses every `coloraxis` reference
    (plotly/plotly.js#8263, first reported as #4940 and closed as stale),
    so the script gives such attributes the default their regex counts
    from. A third, seen in the vendored 4.1.2: it reads a pattern shape's
    value `"/"` as an empty regex, so it accepts any shape, and the script
    writes that value as a regex for `/`. It also merges every trace type's
    layout attributes in, which `Plotly.validate` knows only for the
    figure's own trace types (plotly.express sets `layout.barmode` on a
    polar bar chart). These
    changes are made once, to a schema that every call shares.
  - Every golden passes both. One thing found that matches plotly.py, so
    stays: plotly.express's marginal plots set an axis to match itself
    (`xaxis2.matches: "x2"`), which plotly.js ignores with a warning.
- Add an `examples/` gallery executable with at least one example per trace
  type and per Express function. It generates `docs/index.html`, and CI checks
  that the committed copy is current.

  Progress:

  - `plotlyhs-examples` (an executable in `plotlyhs.cabal`, sources under
    `examples/`) writes `docs/index.html`: 92 examples, each a top-level
    binding shown beside its plot. There is one example per trace type (47),
    six of the figure helpers (subplots, shared and secondary axes, shapes,
    templates, colours, animation), and 39 Express examples, covering every
    builder.
    - `$(example 'binding "Title")` names each example's binding, so a
      misspelt name does not compile. The page shows the binding's source,
      embedded with `file-embed`, and uses its Haddock comment as the
      description.
    - The page loads the pinned CDN bundle. It draws each plot when it comes
      near the window and purges it when it leaves, since the page has more
      WebGL plots than browsers allow contexts.
  - The golden suite's `gallery` group compares `docs/index.html` with the
    page (`--accept` rewrites it, as the executable does). It also writes each
    example's JSON as a golden under `test/golden/gallery/`, so both the
    Haskell schema check and `Plotly.validate` check every example. It tests
    that every `TraceType` is drawn and that every builder exported by
    `Graphics.Plotly.Express` is called.
  - Rendered in headless Chrome, all but the 7 tile-map examples draw. Tile
    maps do not draw in headless Chrome here, not even a minimal plotly.js
    one, so those 7 are checked by the validators only.
- Haddock coverage target: 100%, since descriptions come from the schema.

  Progress:

  - Every library (`plotlyhs`, `plotlyhs:lucid`, `plotlyhs:blaze`,
    `plotlyhs-gen`, `plotlyhs-jupyter`) is at 100%, and no reference in a
    comment is ambiguous or out of scope (`t'Px'` and the like name the type
    where a constructor shares its name).
  - Every generated optic has documentation, though Haddock does not count
    instances. The generator now documents the ones the schema leaves
    undocumented: nested objects and arrays of objects, and the attributes
    that have no description (mostly fonts' `color`). An object gets the
    schema's description if it has one, otherwise its path, and then the
    list of its attributes, which Haddock cannot otherwise show for an
    `Obj` path.
  - `scripts/check-haddock.sh`, run in CI in place of `cabal haddock`,
    fails on anything below 100%, on ambiguous or out-of-scope references,
    or if a library's report is missing. It does not check Haddock's
    "could not find link destinations" warnings. Those name the unexported
    helpers that appear in exported declarations: `Grid`'s type families
    (`Length`, `Elem`, `++`, …), the Express classes behind `#x`, and
    derived `Rep_` types. They stay unexported, since `Graphics.Plotly`
    would re-export names like `Length` to everyone.
- Test GHC 9.6, 9.8, 9.10 and 9.12 in a CI matrix, with base bounds widened to
  match.

  Progress:

  - Every package builds and passes its tests with 9.6.7, 9.8.4, 9.10.3 and
    9.12.4, with `-Werror`. Haddock, `cabal check` and the vendored files'
    checksums run with the newest only.
  - 9.6 and 9.8 do not have `GHC2024`, so the cabal files give `GHC2021` and
    the extensions that make up the difference. The gallery's code still says
    `GHC2024`, which needs 9.10.
  - No CPP was needed. `foldl'` is imported qualified, since the Prelude
    exports it from 9.10 on, where importing it by name is a warning.
- Rewrite the README for the new API. (done)

## Phase 6 — Release (optional)

- Write a changelog covering the break from 0.2.2. (done)
- Tag v1.0.0 on GitHub (no Hackage upload).
