#!/usr/bin/env node
// Runs plotly.js's own Plotly.validate, from the vendored bundle, on figure
// JSON: by default every golden under test/golden except raw.json, which is
// a trace of a made-up type on purpose. The Haskell tests check the same
// files against plot-schema.json (test/Validate.hs); this checks them with
// plotly.js itself.
//
// Usage: node scripts/validate-plotly.js [--all] [FILE.json ...]
//
// Needs only Node: the bundle runs in a vm context with a stub DOM, which is
// all Plotly.validate (supplyDefaults, no drawing) uses.
//
// Plotly.validate reports some things that depend on defaults rather than on
// the schema: an axis no trace is drawn on ("unused"), a trace with no data
// ("invisible"), a value that defaults replace ("dynamic", as when an axis
// is anchored to an unused one, or for a button's args, which plotly.js
// compares by reference). Those are counted, not failures, unless --all is
// given. Every other code is a failure, after the work-arounds below.
"use strict";

const fs = require("fs");
const path = require("path");
const vm = require("vm");

const root = path.resolve(__dirname, "..");
const notPlotly = ["test/golden/raw.json"];
const notFailures = new Set(["unused", "invisible", "dynamic"]);

function loadPlotly() {
  // A stub DOM: every property is another stub, and every stub is callable.
  const stub = () =>
    new Proxy(function () {}, {
      get: (_, key) => (key === Symbol.toPrimitive ? () => "" : stub()),
      apply: () => stub(),
    });
  const quiet = { log() {}, info() {}, warn() {}, error() {}, trace() {} };
  const context = {
    console: quiet,
    TextDecoder,
    setTimeout,
    clearTimeout,
    navigator: { userAgent: "node" },
    document: stub(),
    getComputedStyle: stub(),
    DOMParser: stub(),
    HTMLElement: class {},
  };
  context.window = context;
  context.self = context;
  vm.createContext(context);
  const bundle = path.join(root, "vendor/plotly.js/plotly.min.js");
  vm.runInContext(fs.readFileSync(bundle, "utf8"), context, { filename: bundle });
  const Plotly = context.Plotly;

  // Plotly.validate builds the schema on every call, which takes a second,
  // and merges trace types' layout attributes into the one it builds. So
  // build it once, and give each call its own copy, made in the bundle's
  // realm.
  const json = JSON.stringify(Plotly.PlotSchema.get());
  const parse = vm.runInContext("JSON.parse", context);
  Plotly.PlotSchema.get = () => parse(json);
  return Plotly;
}

function goldenFiles(dir) {
  return fs
    .readdirSync(dir, { withFileTypes: true })
    .flatMap((e) => {
      const p = path.join(dir, e.name);
      if (e.isDirectory()) return goldenFiles(p);
      return e.name.endsWith(".json") ? [p] : [];
    })
    .sort();
}

// The schema attribute at a path of Plotly.validate's, or undefined.
function attributeAt(node, keys) {
  for (const key of keys) {
    if (!node) return undefined;
    if (typeof key === "number") {
      if (!node.items) return node; // an arrayOk attribute's element
      if (Array.isArray(node.items)) node = node.items[key];
      else if (node.valType) node = node.items;
      else node = Object.values(node.items)[0];
    } else {
      node = node[key] ?? node[key.replace(/\d+$/, "")];
    }
  }
  return node;
}

function valueAt(value, keys) {
  return keys.reduce((v, k) => (v == null ? v : v[k]), value);
}

// The layout keys a trace type adds, by the layout object they go in ("" for
// the layout itself). plotly.js knows them only when the figure has a trace
// of that type; plotlyhs's Layout has them all.
function traceLayoutKeys(schema) {
  const keys = new Map();
  for (const trace of Object.values(schema.traces)) {
    if (!trace.layoutAttributes) continue;
    const parent = trace.attributes.subplot ? trace.attributes.subplot.dflt : "";
    if (!keys.has(parent)) keys.set(parent, new Set());
    for (const k of Object.keys(trace.layoutAttributes)) keys.get(parent).add(k);
  }
  return keys;
}

function validate(Plotly, schema, layoutKeys, fig) {
  const data = fig.data || [];
  const layout = { ...(fig.layout || {}) };

  // Plotly.validate (plotly.js 4.1.2 to 4.3.1 at least) throws on a
  // layout.legend when the legend is hidden, as it is with one trace: the
  // defaults set the full layout's legend to undefined, and validate then
  // checks the container as if it were a value
  // (https://github.com/plotly/plotly.js/issues/8262). So check
  // layout.legend on its own, as legend2 with a trace to show it, which is
  // checked against the same attributes.
  const legend = layout.legend;
  delete layout.legend;
  let errors = Plotly.validate(data, layout) || [];
  if (legend !== undefined) {
    const legendErrors =
      Plotly.validate([{ type: "scatter", x: [0], y: [0], legend: "legend2" }], { legend2: legend }) || [];
    for (const e of legendErrors) {
      if (e.container === "layout" && Array.isArray(e.path) && e.path[0] === "legend2") {
        const p = ["legend", ...e.path.slice(1)];
        errors.push({ ...e, path: p, msg: e.msg.replace(/\blegend2\b/g, "legend") });
      }
    }
  }

  return errors.filter((e) => {
    const keys = Array.isArray(e.path) ? e.path : [];
    // Plotly.validate checks a subplotid against its default, ignoring the
    // attribute's regex, so it refuses every coloraxis reference, though
    // plotly.js reads them (its coercion uses the regex)
    // (https://github.com/plotly/plotly.js/issues/8263, first reported as
    // #4940).
    if (e.code === "value") {
      const trace = e.container === "data" ? schema.traces[data[e.trace].type || "scatter"] : undefined;
      const attrs = e.container === "data" ? trace && trace.attributes : schema.layout.layoutAttributes;
      const attr = attributeAt(attrs, keys);
      const v = valueAt(e.container === "data" ? data[e.trace] : fig.layout, keys);
      if (attr && attr.valType === "subplotid" && attr.regex && typeof v === "string") {
        if (new RegExp(attr.regex.slice(1, -1)).test(v)) return false;
      }
    }
    // A trace type's layout attribute, without a trace of that type.
    if (e.code === "schema" && e.container === "layout") {
      const parent = keys.length === 2 ? String(keys[0]).replace(/\d+$/, "") : "";
      const key = keys[keys.length - 1];
      if (keys.length <= 2 && layoutKeys.has(parent) && layoutKeys.get(parent).has(key)) return false;
    }
    return true;
  });
}

function main() {
  let args = process.argv.slice(2);
  if (args.includes("--all")) {
    notFailures.clear();
    args = args.filter((a) => a !== "--all");
  }
  const files = args.length
    ? args.map((f) => path.resolve(f))
    : goldenFiles(path.join(root, "test/golden")).filter(
        (f) => !notPlotly.includes(path.relative(root, f)),
      );

  const Plotly = loadPlotly();
  const schema = Plotly.PlotSchema.get();
  const layoutKeys = traceLayoutKeys(schema);
  const counts = {};
  let failed = 0;

  for (const file of files) {
    const json = JSON.parse(fs.readFileSync(file, "utf8"));
    // A golden is a figure, a trace (it has a type) or a layout.
    const fig = json.data ? json : json.type ? { data: [json] } : { data: [], layout: json };
    let errors;
    try {
      errors = validate(Plotly, schema, layoutKeys, fig);
    } catch (e) {
      errors = [{ code: "exception", msg: `Plotly.validate threw: ${e.message}` }];
    }
    const failures = errors.filter((e) => !notFailures.has(e.code));
    for (const e of errors) counts[e.code] = (counts[e.code] || 0) + 1;
    if (failures.length) {
      failed++;
      console.log(`${path.relative(root, file)}:`);
      for (const e of failures) console.log(`  [${e.code}] ${e.msg}`);
    }
  }

  const ignored = Object.entries(counts)
    .filter(([code]) => notFailures.has(code))
    .map(([code, n]) => `${n} ${code}`)
    .join(", ");
  console.log(
    `Plotly.validate (plotly.js ${Plotly.version}): ${files.length - failed} of ${files.length} files pass` +
      (ignored ? ` (not failures: ${ignored})` : ""),
  );
  process.exit(failed ? 1 : 0);
}

main();
