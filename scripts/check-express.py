"""Check the Express goldens against plotly.py's plotly.express.

Usage (from the repository root, with the vendored plotly.py version):

    uv run --no-project --with plotly==$(cat vendor/plotly.py/VERSION) \
        --with pandas python -I scripts/check-express.py

Each golden in test/golden/express/ is made again here with plotly.express
and compared as JSON, numbers to within 1e-9, after normalizing what
differs only in form:

- plotly.express always sets a template; plotlyhs sets one only when asked,
  so a template is compared only if the golden has one;
- numpy arrays, which plotly.py writes as base64 typed arrays, are decoded;
- empty objects are dropped, as plotlyhs never writes them;
- times are compared without plotly.py's microseconds;
- the points of the figures in UNORDERED_POINTS are compared as sets.
  plotly.py sorts their rows again with numpy's unstable quicksort, so
  rows that tie on x come out in an order that can depend on the CPU;
  plotlyhs keeps them in row order.

It also checks each chart's options (ChartOptions in
src/Graphics/Plotly/Internal/Express/Options.hs) against the parameters of
its plotly.express function: the same names, in the same order, but for
those in NOT_TAKEN.
"""

import base64
import inspect
import json
import math
import re
import sys
from pathlib import Path

import numpy as np
import pandas as pd
import plotly.express as px
import plotly.io as pio

GOLDENS = Path("test/golden/express")
UNORDERED_POINTS = {"ecdf-reversed-ties"}
OPTIONS = Path("src/Graphics/Plotly/Internal/Express/Options.hs")

# plotly.express parameters the builders do not take as options, and why.
TRENDLINES = {"trendline", "trendline_options", "trendline_color_override", "trendline_scope"}
NOT_TAKEN = {
    # Trendlines are not supported.
    "scatter": TRENDLINES,
    "density_contour": TRENDLINES | {"orientation"},
    # make_figure drops a 2D histogram's orientation.
    "density_heatmap": {"orientation"},
    # timelineOf takes them as arguments, as plotly.py requires them.
    "timeline": {"x_start", "x_end"},
    # It limits the data frame's own columns, used without dimensions,
    # which plotlyhs does not take.
    "parallel_categories": {"dimensions_max_cardinality"},
}

tips = pd.DataFrame(
    {
        "total_bill": [16.99, 10.34, 21.01, 23.68, 24.59, 25.29, 8.77, 26.88, 15.04, 14.78],
        "tip": [1.01, 1.66, 3.5, 3.31, 3.61, 4.71, 2.0, 3.12, 1.96, 3.23],
        "sex": ["Female", "Male", "Male", "Male", "Female", "Male", "Male", "Female", "Male", "Female"],
        "smoker": ["No", "No", "Yes", "No", "Yes", "No", "Yes", "No", "Yes", "No"],
        "day": ["Sun", "Sun", "Sat", "Sat", "Thur", "Thur", "Fri", "Fri", "Sun", "Sat"],
        "size": [2, 3, 3, 2, 4, 4, 2, 4, 2, 2],
    }
)

tasks = pd.DataFrame(
    {
        "Task": ["A", "B"],
        "Start": pd.to_datetime(["2020-01-01", "2020-02-01"]),
        "Finish": pd.to_datetime(["2020-01-15", "2020-03-01"]),
    }
)

nodes = pd.DataFrame({"id": ["root", "a", "b", "c"], "parent": ["", "root", "root", "a"], "value": [10.0, 4.0, 6.0, 4.0]})
places = pd.DataFrame({"lat": [45.5, 43.7, 49.3], "lon": [-73.6, -79.4, -123.1], "pop": [1.7, 2.7, 0.6]})
prices = pd.DataFrame(
    {
        "date": ["2024-01-01", "2024-01-02", "2024-01-03", "2024-01-04"],
        "good": [1.0, 1.5, 1.2, 1.9],
        "bad": [2.0, 1.8, 2.4, 2.1],
        "kind": ["a", "a", "b", "b"],
    }
)
mixes = pd.DataFrame({"a": [0.2, 0.6, 0.1], "b": [0.3, 0.2, 0.8], "c": [0.5, 0.2, 0.1], "kind": ["p", "q", "p"]})
countries = pd.DataFrame({"iso": ["USA", "CAN", "MEX"], "value": [1.0, 2.0, 3.0], "group": ["a", "a", "b"]})
regions = pd.DataFrame({"id": ["r1", "r2"], "value": [1.0, 2.0]})
geo = {
    "type": "FeatureCollection",
    "features": [
        {"type": "Feature", "id": f"r{n}", "geometry": {"type": "Point", "coordinates": [0.0, 0.0]}} for n in ["1", "2"]
    ],
}


def figures():
    t, x, y = tips, "total_bill", "tip"
    out = {}
    out["scatter"] = px.scatter(t, x=x, y=y)
    out["scatter-color-symbol"] = px.scatter(t, x=x, y=y, color="sex", symbol="day")
    out["scatter-continuous"] = px.scatter(t, x=x, y=y, color="tip", size="size", hover_name="day")
    out["scatter-facets"] = px.scatter(t, x=x, y=y, color="smoker", facet_row="sex", facet_col="day")
    out["scatter-wrap"] = px.scatter(t, x=x, y=y, facet_col="day", facet_col_wrap=3)
    out["scatter-marginals"] = px.scatter(t, x=x, y=y, color="sex", marginal_x="histogram", marginal_y="box")
    out["scatter-rug-violin"] = px.scatter(t, x=x, y=y, marginal_x="rug", marginal_y="violin")
    out["scatter-options"] = px.scatter(
        t,
        x=x,
        y="day",
        color="day",
        hover_data=["sex", "size"],
        labels={"total_bill": "Total bill", "day": "Day"},
        category_orders={"day": ["Thur", "Fri", "Sat", "Sun"]},
        title="Tips",
        log_x=True,
        range_x=[5, 30],
        width=600,
        height=400,
        opacity=0.7,
    )
    out["scatter-y-only"] = px.scatter(t, y=y)
    out["line"] = px.line(t, x=x, y=y, color="sex", line_dash="smoker", markers=True)
    out["area"] = px.area(t, x="size", y=y, color="sex", pattern_shape="sex")
    out["bar"] = px.bar(t, x="day", y=x, color="sex", pattern_shape="smoker")
    out["bar-count"] = px.bar(t, x="day")
    out["bar-group"] = px.bar(t, x=x, y="day", color="sex", barmode="group", text_auto=".2s")
    out["bar-continuous"] = px.bar(t, x="day", y=x, color="tip", color_continuous_scale="viridis")
    out["pie"] = px.pie(t, names="day", values=x, hole=0.3)
    out["pie-ordered"] = px.pie(t.iloc[[0, 2, 4, 6]], names="day", values=x, color="day", category_orders={"day": ["Thur", "Fri"]})
    out["funnel"] = px.funnel(t, x=x, y="day", color="sex")
    out["timeline"] = px.timeline(tasks, x_start="Start", x_end="Finish", y="Task")
    out["histogram"] = px.histogram(t, x=x, color="sex", marginal="rug")
    out["histogram-sum"] = px.histogram(t, x="day", y=y, histfunc="avg", nbins=5, histnorm="percent")
    out["histogram-horizontal"] = px.histogram(t, y=x, barmode="overlay", cumulative=True)
    out["box"] = px.box(t, x="day", y=y, points="all", notched=True)
    out["box-color"] = px.box(t, x="day", y=y, color="sex")
    out["violin"] = px.violin(t, y=y, color="sex", box=True)
    out["strip"] = px.strip(t, x="sex", y=y, facet_col="smoker")
    out["ecdf"] = px.ecdf(t, x=x, color="sex")
    out["ecdf-options"] = px.ecdf(t, x=x, y=y, ecdfnorm="percent", ecdfmode="complementary", marginal="histogram")
    out["ecdf-reversed"] = px.ecdf(t, y=x, ecdfnorm=None, ecdfmode="reversed", markers=True)
    out["density-heatmap"] = px.density_heatmap(t, x=x, y=y, nbinsx=5, marginal_x="histogram")
    out["density-heatmap-z"] = px.density_heatmap(t, x="day", y="sex", z=y, text_auto=True)
    out["density-contour"] = px.density_contour(t, x=x, y=y, color="sex")
    out["density-contour-marginals"] = px.density_contour(
        t, x=x, y=y, color="sex", marginal_x="histogram", marginal_y="box"
    )
    out["density-heatmap-z-marginal"] = px.density_heatmap(t, x=x, y=y, z=y, marginal_x="histogram")
    out["ecdf-reversed-ties"] = px.ecdf(t, x="size", y=y, ecdfmode="reversed")
    out["scatter-index-column"] = px.scatter(t.assign(index=t["size"]), y=y, hover_data=["index"])
    out["imshow"] = px.imshow([[1, 2, 3], [4, 5, 6]])
    out["imshow-options"] = px.imshow(
        [[1, 2, 3], [4, 5, 6]],
        x=["a", "b", "c"],
        y=["p", "q"],
        labels={"x": "x", "y": "y", "color": "v"},
        text_auto=True,
        aspect="auto",
        origin="lower",
        range_color=[0, 10],
    )
    out["scatter-3d"] = px.scatter_3d(t, x=x, y=y, z="size", color="sex", log_z=True)
    out["scatter-polar"] = px.scatter_polar(
        t, r=y, theta="day", color="sex", direction="counterclockwise", start_angle=0, range_r=[0, 5]
    )
    out["parallel-coordinates"] = px.parallel_coordinates(t, dimensions=[x, y, "size"], color="tip")
    out["sunburst-ids"] = px.sunburst(nodes, ids="id", names="id", parents="parent", values="value")
    out["sunburst-path"] = px.sunburst(t, path=["day", "sex"], values=x, color="smoker")
    out["treemap-path"] = px.treemap(t, path=["sex", "day"], values=x, color="tip", maxdepth=2)
    out["scatter-map"] = px.scatter_map(places, lat="lat", lon="lon", size="pop", zoom=3, center={"lat": 45, "lon": -73})
    out["choropleth-map"] = px.choropleth_map(
        regions, geojson=geo, locations="id", color="value", map_style="carto-positron"
    )
    out["template"] = px.scatter(t, x=x, y=y, color="sex", template="ggplot2")
    # Wide-form data.
    p, gb = prices, ["good", "bad"]
    out["wide-line"] = px.line(p, x="date", y=gb)
    out["wide-line-index"] = px.line(p, y=gb, labels={"value": "price", "variable": "stock"})
    out["wide-line-hover"] = px.line(p, x="date", y=gb, hover_data=["good"])
    out["wide-scatter-facets"] = px.scatter(p, x="date", y=gb, facet_col="variable", color="kind")
    out["wide-area"] = px.area(p, x="date", y=gb)
    out["wide-bar"] = px.bar(p, x="date", y=gb, barmode="group")
    out["wide-bar-index"] = px.bar(p, x=gb)
    out["wide-bar-categories"] = px.bar(t, x=["sex", "smoker"])
    out["wide-funnel"] = px.funnel(p, x=gb)
    out["wide-box"] = px.box(p, y=gb)
    out["wide-violin"] = px.violin(p, x="date", y=gb)
    out["wide-strip"] = px.strip(p, x=gb, color="kind")
    out["wide-histogram"] = px.histogram(p, x=gb)
    out["wide-histogram-y"] = px.histogram(p, y=gb, x="date")
    out["wide-ecdf"] = px.ecdf(p, y=gb)
    out["wide-density-heatmap"] = px.density_heatmap(p, y=gb)
    out["wide-density-contour"] = px.density_contour(p, x="date", y=gb)
    # Animations.
    out["animation"] = px.scatter(
        t, x=x, y=y, color="sex", animation_frame="day", animation_group="sex", range_x=[0, 30]
    )
    out["animation-bar"] = px.bar(t, x="sex", y=x, animation_frame="size", category_orders={"size": [4, 3, 2]})
    out["animation-facets"] = px.scatter(t, x=x, y=y, facet_col="smoker", animation_frame="day")
    # More charts.
    out["funnel-area"] = px.funnel_area(t, names="day", values=x)
    out["scatter-matrix"] = px.scatter_matrix(t, dimensions=[x, y, "size"], color="sex", symbol="smoker")
    out["parallel-categories"] = px.parallel_categories(t, dimensions=["sex", "smoker", "day"], color="size")
    out["icicle-path"] = px.icicle(t, path=["day", "sex"], values=x)
    out["line-3d"] = px.line_3d(t, x=x, y=y, z="size", color="sex", markers=True)
    out["line-polar"] = px.line_polar(t, r=y, theta="day", color="sex", line_close=True)
    out["bar-polar"] = px.bar_polar(t, r=x, theta="day", color="sex", pattern_shape="smoker")
    out["scatter-ternary"] = px.scatter_ternary(mixes, a="a", b="b", c="c", color="kind", size="a")
    out["line-ternary"] = px.line_ternary(mixes, a="a", b="b", c="c", line_dash="kind")
    out["scatter-geo"] = px.scatter_geo(
        places, lat="lat", lon="lon", size="pop", projection="natural earth", scope="north america"
    )
    out["scatter-geo-facets"] = px.scatter_geo(countries, locations="iso", facet_col="group", fitbounds="locations")
    out["line-geo"] = px.line_geo(countries, locations="iso", color="group", basemap_visible=False)
    out["choropleth"] = px.choropleth(countries, locations="iso", color="value", center={"lat": 40, "lon": -100})
    out["choropleth-geojson"] = px.choropleth(
        regions, geojson=geo, locations="id", color="value", locationmode="geojson-id"
    )
    out["line-map"] = px.line_map(places, lat="lat", lon="lon", zoom=2)
    out["density-map"] = px.density_map(places, lat="lat", lon="lon", z="pop", radius=20, map_style="open-street-map")
    return out


def normalize(v):
    if isinstance(v, dict):
        if "bdata" in v and "dtype" in v:
            a = np.frombuffer(base64.b64decode(v["bdata"]), dtype=v["dtype"])
            if "shape" in v:
                a = a.reshape([int(s) for s in v["shape"].split(",")])
            return a.tolist()
        out = {k: normalize(x) for k, x in v.items()}
        return {k: x for k, x in out.items() if x != {}}
    if isinstance(v, list):
        return [normalize(x) for x in v]
    if isinstance(v, str) and re.fullmatch(r"\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d\.0+", v):
        return v.split(".")[0]
    return v


def sort_points(fig):
    for trace in fig.get("data", []):
        if "x" in trace and "y" in trace:
            trace["x"], trace["y"] = map(list, zip(*sorted(zip(trace["x"], trace["y"]))))
    return fig


def same(a, b, path):
    if isinstance(a, dict) and isinstance(b, dict):
        ok = True
        for k in sorted(set(a) | set(b)):
            if k not in a or k not in b:
                print(f"  {path}.{k}: only in {'plotly.py' if k in a else 'plotlyhs'}: {a.get(k, b.get(k))!r}")
                ok = False
            else:
                ok = same(a[k], b[k], f"{path}.{k}") and ok
        return ok
    if isinstance(a, list) and isinstance(b, list):
        if len(a) != len(b):
            print(f"  {path}: {len(a)} items in plotly.py, {len(b)} in plotlyhs")
            return False
        return all([same(x, y, f"{path}[{i}]") for i, (x, y) in enumerate(zip(a, b))])
    if isinstance(a, (int, float)) and isinstance(b, (int, float)) and not isinstance(a, bool) and not isinstance(b, bool):
        if math.isclose(a, b, rel_tol=0, abs_tol=1e-9):
            return True
    elif a == b:
        return True
    print(f"  {path}: plotly.py {a!r}, plotlyhs {b!r}")
    return False


def snake(name):
    return re.sub(r"(?<!^)(?=[A-Z])", "_", name).lower()


def option_problems():
    """Charts whose options differ from their plotly.express function's."""
    source = OPTIONS.read_text(encoding="utf-8")
    source = source[source.index("type family ChartOptions") :]
    problems = []
    for chart, names in re.findall(r"ChartOptions '(\w+)Chart =\s*'\[(.*?)\]", source, re.S):
        # imshow takes an array, and its own options.
        if chart == "Imshow":
            continue
        function = snake(chart).replace("3d", "_3d")
        ours = [snake(n) for n in re.findall(r'"(\w+)"', names)]
        theirs = [
            p
            for p in inspect.signature(getattr(px, function)).parameters
            if p != "data_frame" and p not in NOT_TAKEN.get(function, set())
        ]
        if ours != theirs:
            missing = [p for p in theirs if p not in ours]
            extra = [o for o in ours if o not in theirs]
            detail = f"missing {missing}, extra {extra}" if missing or extra else "in another order"
            problems.append(f"{function}: {detail}")
    return problems


def main():
    problems = option_problems()
    if problems:
        sys.exit("options differ from plotly.express:\n  " + "\n  ".join(problems))
    figs = figures()
    goldens = {p.stem for p in GOLDENS.glob("*.json")}
    problems = [f"{n}: no golden" for n in sorted(set(figs) - goldens)]
    problems += [f"{n}: not checked" for n in sorted(goldens - set(figs))]
    if problems:
        sys.exit("golden list out of date:\n  " + "\n  ".join(problems))
    failed = []
    for name, fig in figs.items():
        with open(GOLDENS / f"{name}.json", encoding="utf-8") as f:
            actual = normalize(json.load(f))
        expected = normalize(json.loads(pio.to_json(fig)))
        expected.pop("config", None)
        if "template" not in actual.get("layout", {}):
            expected.get("layout", {}).pop("template", None)
        if name in UNORDERED_POINTS:
            actual, expected = sort_points(actual), sort_points(expected)
        print(name)
        if not same(expected, actual, ""):
            failed.append(name)
    if failed:
        sys.exit(f"differ from plotly.py: {', '.join(failed)}")
    print("all Express figures match plotly.py")


if __name__ == "__main__":
    main()
