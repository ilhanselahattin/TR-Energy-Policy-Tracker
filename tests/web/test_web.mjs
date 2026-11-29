// =============================================================================
// test_web.mjs — the web atlas against the Shiny server, scenario by scenario
// -----------------------------------------------------------------------------
// tests/web/golden.json records what app/server.R produces under
// shiny::testServer() (tests/web/build_golden.R). This drives web/atlas-core.js
// through the same scenarios and compares:
//
//   - the filtered facility ids, in order;
//   - the text of every panel (tags and whitespace ignored — the two render
//     markup differently, the reader reads the words);
//   - every marker: position, radius, colours, outline, dash, label and popup
//     HTML, exactly as Leaflet would receive them;
//   - the series behind the chart (to 1e-9, relative);
//   - the CSV download, byte for byte apart from the timestamp.
//
//   Rscript tests/web/build_golden.R     # once, and after any app change
//   node tests/web/test_web.mjs
// =============================================================================

import { readFile } from "node:fs/promises";
import { fileURLToPath } from "node:url";
import path from "node:path";
import { createAtlas } from "../../web/atlas-core.js";

const HERE = path.dirname(fileURLToPath(import.meta.url));
const DATA = path.join(HERE, "..", "..", "web", "data");
const atlas = await createAtlas(async (n) => JSON.parse(await readFile(path.join(DATA, n), "utf8")));
const golden = JSON.parse(await readFile(path.join(HERE, "golden.json"), "utf8"));

let pass = 0, fail = 0;
const failures = [];
function check(ok, where, detail) {
  if (ok) { pass++; return; }
  fail++;
  if (failures.length < 40) failures.push(where + (detail ? "\n      " + detail : ""));
}

// --- normalisers --------------------------------------------------------------
const ENT = { amp: "&", lt: "<", gt: ">", quot: '"', "#39": "'", nbsp: " " };
const text = (html) => html == null ? "" : String(html)
  .replace(/<[^>]*>/g, " ")
  .replace(/&(#x?[0-9a-f]+|[a-z]+|#39);/gi, (m, e) => {
    if (ENT[e] !== undefined) return ENT[e];
    if (e[0] === "#") return String.fromCodePoint(e[1] === "x" ? parseInt(e.slice(2), 16) : Number(e.slice(1)));
    return m;
  })
  .replace(/\s+/g, "");
const arr = (x) => (Array.isArray(x) ? x : x === null || x === undefined ? x : [x]);
const near = (a, b) => (a === null || b === null) ? a === b
  : typeof a === "number" && typeof b === "number" ? Math.abs(a - b) <= 1e-9 * Math.max(1, Math.abs(a), Math.abs(b)) : a === b;

function sameField(g, m) {
  if (g === null || g === undefined) return m === null || m === undefined;
  // R unboxes length-1 vectors; a scalar argument (fillOpacity) stays scalar.
  if (!Array.isArray(g) && !Array.isArray(m)) return near(g, m);
  const ga = arr(g), ma = arr(m);
  if (!Array.isArray(ma)) return ga.every((v) => near(v, ma));
  if (ga.length !== ma.length) return false;
  return ga.every((v, i) => near(v, ma[i]));
}

function compareMarkers(where, g, m, fields) {
  if (!g) { check(!m, where + ": no markers expected"); return; }
  check(!!m, where + ": markers missing");
  if (!m) return;
  for (const f of fields) {
    const ok = sameField(g[f], m[f]);
    let detail = "";
    if (!ok) {
      const ga = arr(g[f]), ma = arr(m[f]);
      const i = Array.isArray(ga) && Array.isArray(ma) ? ga.findIndex((v, k) => !near(v, ma[k])) : -1;
      detail = i >= 0 ? `[${i}] R=${JSON.stringify(ga[i])}\n      JS=${JSON.stringify(ma[i])}`
                      : `R=${JSON.stringify(g[f])?.slice(0, 200)} JS=${JSON.stringify(m[f])?.slice(0, 200)}`;
    }
    check(ok, `${where}.${f}`, detail);
  }
}

const DOT_FIELDS = ["layerId", "lng", "lat", "radius", "fillColor", "fillOpacity", "color", "weight",
                    "opacity", "fill", "dashArray", "label", "popup"];
const ICON_FIELDS = ["layerId", "lng", "lat", "iconUrl", "iconWidth", "iconAnchorX", "iconAnchorY",
                     "className", "label", "popup"];

// --- scenarios -------------------------------------------------------------------
function stateOf(inputs) {
  const st = atlas.defaults();
  for (const [k, v] of Object.entries(inputs)) {
    if (k === "name") continue;
    if (k === "select") { st.selected = v; continue; }
    st[k] = ["asset_classes", "sectors", "provinces"].includes(k) ? (v === null ? [] : arr(v)) : v;
  }
  return st;
}

const MAP_OUT = {
  year_status: (st) => atlas.yearStatus(st), year_warning: (st) => atlas.yearWarning(st),
  status_strip: (st) => atlas.statusStrip(st), map_tag_year: (st) => atlas.mapTagYear(st),
  map_tag_n: (st) => atlas.mapTagN(st), map_title: (st) => atlas.mapTitle(st),
  trend_note: (st) => atlas.trendNote(st), facility_detail: (st) => atlas.facilityDetail(st),
  ownership_panel: (st) => atlas.ownershipPanel(st), geocode_summary: (st) => atlas.geocodeSummary(st),
  commissioning_summary: (st) => atlas.commissioningSummary(st), fleet_summary: () => atlas.fleetSummary(),
};

for (const [name, sc] of Object.entries(golden.map)) {
  const st = stateOf(sc.inputs);
  const ids = atlas.selectedFacilities(st).map((f) => f.facility_id);
  check(JSON.stringify(ids) === JSON.stringify(arr(sc.ids) || []), `${name}: ids`,
        `R ${arr(sc.ids)?.length} JS ${ids.length}`);

  for (const [o, fn] of Object.entries(MAP_OUT)) {
    const want = text(sc.outputs[o]), got = text(fn(st));
    let d = "";
    if (want !== got) { let i = 0; while (want[i] === got[i]) i++; d = `R: …${want.slice(Math.max(0, i - 40), i + 60)}\n      JS: …${got.slice(Math.max(0, i - 40), i + 60)}`; }
    check(want === got, `${name}: ${o}`, d);
  }

  // the series
  const ts = atlas.trendSeries(st);
  if (!sc.trend || !sc.trend.year) check(!ts || !ts.length, `${name}: trend empty`);
  else {
    const n = arr(sc.trend.year).length;
    const ok = ts && ts.length === n && ts.every((r, i) =>
      r.gas_basis === arr(sc.trend.gas_basis)[i] && r.year === arr(sc.trend.year)[i] && near(r.mt, arr(sc.trend.mt)[i]) &&
      r.months === arr(sc.trend.months)[i] && r.value_type === arr(sc.trend.value_type)[i]);
    check(ok, `${name}: trend series`);
  }

  // markers
  const mk = Array.isArray(sc.markers) ? {} : sc.markers;
  const m = atlas.markers(st);
  compareMarkers(`${name}: dots`, mk.facilities, m.facilities, DOT_FIELDS);
  compareMarkers(`${name}: icons`, mk.facility_icons, m.facility_icons, ICON_FIELDS);
  compareMarkers(`${name}: fleet`, mk.fleet, atlas.renewableMarkers(st), DOT_FIELDS.filter((f) => f !== "layerId"));
  compareMarkers(`${name}: selection`, mk.selection, atlas.selectionRing(st),
                 ["lng", "lat", "radius", "fill", "color", "weight", "opacity", "dashArray"]);
}

// --- fleet tab ----------------------------------------------------------------------
const FLEET_OUT = {
  fleet_year_status: (st) => atlas.fleetYearStatus(st), fleet_map_title: (st) => atlas.fleetMapTitle(st),
  fleet_strip: (st) => atlas.fleetStrip(st), fleet_plot_note: (st) => atlas.fleetPlotNote(st),
  policy_panel: (st) => atlas.policyPanel(st), fleet_coverage_panel: () => atlas.fleetCoveragePanel(),
};
for (const [name, sc] of Object.entries(golden.fleet)) {
  const st = stateOf(sc.inputs);
  for (const [o, fn] of Object.entries(FLEET_OUT)) {
    const want = text(sc.outputs[o]), got = text(fn(st));
    let d = "";
    if (want !== got) { let i = 0; while (want[i] === got[i]) i++; d = `R: …${want.slice(Math.max(0, i - 40), i + 60)}\n      JS: …${got.slice(Math.max(0, i - 40), i + 60)}`; }
    check(want === got, `${name}: ${o}`, d);
  }
}
const fm = atlas.fleetMarkers();
compareMarkers("fleet map: dated", golden.fleet_markers.fleet_years, fm.fleet_years,
               ["group", "lng", "lat", "radius", "fillColor", "fillOpacity", "color", "weight", "label", "popup"]);
compareMarkers("fleet map: undated", golden.fleet_markers.undated, fm.undated,
               ["lng", "lat", "radius", "fillOpacity", "color", "weight", "opacity", "label", "popup"]);

// --- static tabs ------------------------------------------------------------------------
check(text(golden.static.grid_panel) === text(atlas.gridPanel()), "grid panel");
check(text(golden.static.sources_panel).replace(/Esri—altlıkharita.*?görüldü\./, "") ===
      text(atlas.sourcesPanel({ forWeb: false })), "sources panel (Esri paragraph excepted)",
      text(golden.static.sources_panel).slice(0, 0));

// --- CSV ------------------------------------------------------------------------------------
for (const [name, c] of Object.entries(golden.csv)) {
  const want = c.text.replace(/^﻿/, "").replace(/\r\n/g, "\n").replace(/İndirildi: .*/, "İndirildi: X");
  const got = atlas.csv(stateOf(c.inputs)).replace(/İndirildi: .*/, "İndirildi: X");
  let d = "";
  if (want !== got) {
    const wl = want.split("\n"), gl = got.split("\n");
    const i = wl.findIndex((l, k) => l !== gl[k]);
    d = `line ${i}\n      R:  ${wl[i]}\n      JS: ${gl[i]}`;
  }
  check(want === got, `csv ${name}`, d);
}

console.log(failures.map((f) => "  FAIL " + f).join("\n"));
console.log(`\n${pass} passed, ${fail} failed`);
process.exit(fail ? 1 : 0);
