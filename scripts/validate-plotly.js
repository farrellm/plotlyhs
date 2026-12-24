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
// given. Every other code is a failure, after the work-arounds below. An
// invalid value of an attribute with no default is "unused" to
// Plotly.validate as well, so the values of unused attributes are checked
// again (not those inside an unused container, which only the Haskell tests
// check).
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
    TextEncoder,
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

  // Plotly.validate builds the schema on every call, which takes a second, so
  // build it once, with the work-arounds below, and share it.
  const schema = Plotly.PlotSchema.get();
  mergeTraceLayouts(schema);
  fillSubplotDefaults(schema);
  escapeSlashValues(schema);
  Plotly.PlotSchema.get = () => schema;
  return Plotly;
}

// Plotly.validate knows a trace type's layout attributes only when the figure
// has a trace of that type; plotlyhs's Layout has them all. So merge them all
// in, as Plotly.validate merges one type's: into the layout, or for a trace
// type with subplots (polar's barpolar) into that subplot's object. Merging
// them again, as each call does, changes nothing.
function mergeTraceLayouts(schema) {
  const layout = schema.layout.layoutAttributes;
  for (const trace of Object.values(schema.traces)) {
    if (!trace.layoutAttributes) continue;
    const subplot = trace.attributes.subplot;
    Object.assign(subplot ? layout[subplot.dflt] : layout, trace.layoutAttributes);
  }
}

// Plotly.validate checks a subplotid against its default, ignoring the
// attribute's regex, so it refuses every coloraxis reference (whose default is
// null), though plotly.js reads them (its coercion uses the regex)
// (https://github.com/plotly/plotly.js/issues/8263, first reported as #4940).
// So give each such attribute the default its regex counts from. (For splom's
// xaxes and yaxes, that also refuses the regex's " domain" suffix, which an
// axis list never has.)
function fillSubplotDefaults(node) {
  if (!node || typeof node !== "object") return;
  if (node.valType === "subplotid" && node.dflt == null && typeof node.regex === "string") {
    node.dflt = /^\/\^([a-z]+)/.exec(node.regex)[1];
  }
  for (const child of Object.values(node)) fillSubplotDefaults(child);
}

// Plotly.validate reads an enumeration's value that starts and ends with "/" as
// a regex. The value "/" itself (of marker.pattern.shape) is then an empty
// one, which accepts anything. So write it as a regex for "/".
function escapeSlashValues(node) {
  if (!node || typeof node !== "object") return;
  if (node.valType === "enumerated") node.values = node.values.map((v) => (v === "/" ? "/^\\/$/" : v));
  for (const child of Object.values(node)) escapeSlashValues(child);
}

// The schema's definition of the attribute at a path of Plotly.validate's, and
// the figure's value there.
function lookup(node, value, path) {
  for (const key of path) {
    value = value[key];
    if (typeof key !== "number") node = node[key] || node[key.replace(/\d+$/, "")];
    else if (node.valType !== "info_array") node = Object.values(node.items)[0];
    // One value of an info_array: it has no definition when it is past the end.
    else return { def: Array.isArray(node.items) ? node.items[key] : node.items, value };
  }
  return { def: node, value };
}

// Whether an "unused" error is about a value its attribute does not accept.
// plotly.js's coercion replaces such a value with the attribute's default, and
// when there is none Plotly.validate finds nothing in the full figure and says
// "unused". So check the value where there is a default: as a scatter trace's
// opacity, with the attribute's definition in place of opacity's.
function isInvalidUnused(Plotly, fig, e) {
  const schema = Plotly.PlotSchema.get();
  const inLayout = e.container === "layout";
  const trace = inLayout ? null : fig.data[e.trace];
  const root = inLayout ? schema.layout.layoutAttributes : schema.traces[trace.type || "scatter"].attributes;
  const { def, value } = lookup(root, inLayout ? fig.layout : trace, e.path);
  if (!def) return true;
  if (!def.valType) return false; // a container

  const attributes = schema.traces.scatter.attributes;
  const opacity = attributes.opacity;
  attributes.opacity = def;
  try {
    const errors = Plotly.validate([{ type: "scatter", x: [0], y: [0], opacity: value }], {}) || [];
    return errors.some((p) => p.container === "data" && p.path[0] === "opacity" && p.code === "value");
  } finally {
    attributes.opacity = opacity;
  }
}

function goldenFiles(dir) {
  return fs
    .readdirSync(dir, { recursive: true })
    .filter((f) => f.endsWith(".json"))
    .map((f) => path.join(dir, f))
    .sort();
}

function validate(Plotly, fig) {
  const data = fig.data || [];
  const layout = { ...(fig.layout || {}) };

  // Plotly.validate (plotly.js 4.1.2 to 4.4.0 at least) throws on a
  // layout.legend when the legend is hidden, as it is with one trace: the
  // defaults set the full layout's legend to undefined, and validate then
  // checks the container as if it were a value
  // (https://github.com/plotly/plotly.js/issues/8262). So check
  // layout.legend on its own, as legend2 with a trace to show it, which is
  // checked against the same attributes.
  const legend = layout.legend;
  delete layout.legend;
  const errors = Plotly.validate(data, layout) || [];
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

  return errors.map((e) =>
    e.code === "unused" && isInvalidUnused(Plotly, fig, e)
      ? { ...e, code: "value", msg: `${e.msg}: its value is invalid` }
      : e,
  );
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
  const ignored = {};
  let failed = 0;

  for (const file of files) {
    const json = JSON.parse(fs.readFileSync(file, "utf8"));
    // A golden is a figure, a trace (it has a type) or a layout.
    const fig = json.data ? json : json.type ? { data: [json] } : { data: [], layout: json };
    let errors;
    try {
      errors = validate(Plotly, fig);
    } catch (e) {
      errors = [{ code: "exception", msg: `Plotly.validate threw: ${e.message}` }];
    }
    const failures = [];
    for (const e of errors) {
      if (notFailures.has(e.code)) ignored[e.code] = (ignored[e.code] || 0) + 1;
      else failures.push(e);
    }
    if (failures.length) {
      failed++;
      console.log(`${path.relative(root, file)}:`);
      for (const e of failures) console.log(`  [${e.code}] ${e.msg}`);
    }
  }

  const notFailed = Object.entries(ignored)
    .map(([code, n]) => `${n} ${code}`)
    .join(", ");
  console.log(
    `Plotly.validate (plotly.js ${Plotly.version}): ${files.length - failed} of ${files.length} files pass` +
      (notFailed ? ` (not failures: ${notFailed})` : ""),
  );
  process.exit(failed ? 1 : 0);
}

main();
