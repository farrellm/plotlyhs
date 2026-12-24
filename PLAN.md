# Plan: update to plotly.js 4.4.0

Goal: move plotlyhs from plotly.js 4.1.2 to 4.4.0 (released 2026-12-22), and
from plotly.py 7.1.0 to 7.3.0, the release that bundles plotly.js 4.4.0.

The previous plan, for the 1.0.0 rewrite, is in the git history of this file.
One step of it is still open: tagging v1.0.0 (see Step 5).

Steps 1 to 3 were tried in a scratch copy with GHC 9.12.4 at `-O0`: every test
passed (651 in the golden suite, plus the `generated` and `display` suites),
and `Plotly.validate` accepted all 223 goldens. Not tried: `-Werror`, Haddock,
the other GHCs, hlint, the new features in existing examples, looking at the
gallery in a browser, and all of Step 4 but its two comparison scripts.

## Decisions that still hold

- Typed optics are generated from plotly.js's `plot-schema.json`; `src-gen/`
  is never edited by hand.
- No compatibility shims or aliases. A type that changes, changes.
- Express follows plotly.py: `scripts/check-express.py` requires the same
  figures, and the same options in the same order.
- Releases are tags on GitHub; nothing is published to Hackage.

## What changed from 4.1.2 to 4.4.0

The schema only gains attributes; none is removed.

| Change | Since | Effect on plotlyhs |
|---|---|---|
| Trace type `scatterternarygl` (48 types, was 47) | 4.4.0 | New generated module, and a gallery example, which a test requires |
| `textposition: "auto"` on `scatter`, `scattercarpet`, `scatterpolar`, `scattersmith`, `scatterternary` | 4.4.0 | **Breaking:** see below |
| `textrank` on the same five types | 4.4.0 | New optic |
| `sankey.link`: `textinfo`, `texttemplate`, `texttemplatefallback`, `textfont` | 4.4.0 | New optics; new types `LinkTextinfo`, `LinkTextinfoExtra` |
| `domainpad` (`left`, `right`, `top`, `bottom`) on x and y axes | 4.3.0 | New optics |
| `layout.legend.itemheight` | 4.2.0 | New optic |
| Spikelines on ternary axes (`showspikes`, `spikecolor`, `spikedash`, `spikemode`, `spikesnap`, `spikethickness`) | 4.2.0 | New optics; reuse the x and y axes' `spikemode` and `spikesnap` types |

Changes in behaviour, with no change to the API:

- Error bars work on date axes, with lengths in milliseconds.
- `tickprefix` and `ticksuffix` now apply to `tickvals` without `ticktext`.
- The `geo` base maps have one feature per country code, so a choropleth
  colours all of PRT, ESP, ECU, PSE, MUS and BES, and may zoom out to fit them.
- GeoJSON polygons with a counterclockwise outer ring no longer fill the globe.
- Security: `javascript:` links in MathJax text (4.2.0), and prototype
  pollution through plot API calls (4.3.0).

### The breaking change

The five types above no longer have the same `textposition` values as the
others, so the generator gives them an enumeration of their own,
`ScatterTextposition`:

```haskell
scatter & #textposition ?~ One TextpositionTopCenter          -- before
scatter & #textposition ?~ One ScatterTextpositionTopCenter   -- after
```

`Textposition` stays for `scattergl`, `scatter3d`, `scattergeo`,
`scatterternarygl` and the rest. Keep the generator's name: adding `auto` to
one shared type would let a program ask for it where plotly.js does not accept
it. The only use in the repository that breaks is `scatterternaryExample`.

## Step 1: vendored files and validator

- [x] Run `scripts/update-plotly-js.sh 4.4.0`. The files match the npm package,
  and the bundle matches the one on `cdn.plot.ly`.
- [ ] Add `TextEncoder` to the stub context in `scripts/validate-plotly.js`,
  beside `TextDecoder`. Without it the 4.4.0 bundle does not load ("TextEncoder
  is not defined") and the CI job fails.
- [ ] Update that script's comment on versions: `Plotly.validate` still throws
  on a hidden legend in 4.4.0 (plotly/plotly.js#8262, closed for not using an
  issue template) and still refuses `coloraxis` references
  (plotly/plotly.js#8263, open). Keep both work-arounds, and the one for the
  pattern shape `"/"`.

## Step 2: generated code

- [ ] Run `cabal run plotlyhs-gen`. It needs no changes: it regenerates
  `src-gen/`, adds `Graphics.Plotly.Trace.Scatterternarygl` to
  `plotlyhs.cabal`, and sets `plotlyJsVersion`, which pins the CDN link.

## Step 3: gallery and goldens

In `examples/Gallery/Traces.hs`:

- [ ] Use `ScatterTextpositionTopCenter` in `scatterternaryExample`.
- [ ] Add `scatterternaryglExample`, with enough points to show why one would
  use WebGL.
- [ ] Show the new features in existing examples: `textposition` `auto` on a
  crowded scatter, and `link.textinfo` on the sankey.

Then:

- [ ] Run the golden suite before accepting anything. Expect failures only in
  `blaze`, `dynamic`, `fragment`, `lucid` and `page` (the CDN link), the
  gallery page, and the goldens of examples edited on purpose. Any other
  failure is a regression.
- [ ] Accept, read the diff, and run `node scripts/validate-plotly.js`.
- [ ] Open `docs/index.html` in a browser and look at the ternary, sankey,
  choropleth and tile-map examples. The validators do not check drawing.

## Step 4: plotly.py 7.3.0

Its templates have entries for the new trace type, so it belongs with this
update, as a separate commit.

- [ ] Run `scripts/update-plotly-py.sh 7.3.0`, then `cabal run plotlyhs-gen`.
  Seven templates change: all gain `scatterternarygl` defaults, six gain
  `quiver` defaults, and `plotly`, `plotly_dark`, `plotly_white` and
  `simple_white` gain a `layout.map.style`.
- [ ] Accept the `template` goldens, in `test/golden/express/` and
  `test/golden/figures/`. With 7.3.0 they are the only goldens that differ from
  plotly.py's output. The gallery's Express and template examples embed a
  template too, so expect up to 38 of its goldens, and `docs/index.html`, to
  change.
- [ ] Port two fixes to `Graphics.Plotly.Internal.Express`. No golden covers
  either, so add one for each, and make them in `scripts/check-express.py` too:
  - A facet spacing of 0 is now used. The `orDefault` that sets the facet
    spacings copies the old behaviour, where 0 means the default.
  - An overall trendline is no longer added to the marginal plots. `overall`
    puts it in every cell with traces, marginal ones included.
- [ ] Run `scripts/check-express.py` and `scripts/check-figures.py` against
  7.3.0. plotly.py's other changes to Express (row order in `sunburst` and the
  like with Polars, not mutating arguments) should need nothing here.

No `renderMode` for `scatterTernaryOf` or `lineTernaryOf`: plotly.express 7.3.0
does not use `scatterternarygl`, and the options must match its own.

## Step 5: documentation and release

- [ ] In `changelog.md`, change plotly.js 4.1.2 to 4.4.0 and plotly.py 7.1.0 to
  7.3.0.
- [ ] Tag v1.0.0 once this update is merged, not before (decided). No release
  then has the old `textposition` type, so the change needs no migration note.

## Done when

- CI passes on GHC 9.6, 9.8, 9.10 and 9.12: build with `-Werror`, tests,
  checksums, Haddock at 100%, `cabal check`, `Plotly.validate`, hlint, ormolu.
- Both plotly.py checks pass against 7.3.0 (they are run by hand, not in CI).
- `grep -rnE '4\.1\.2|7\.1\.0'` over the tracked files finds nothing out of
  date.
