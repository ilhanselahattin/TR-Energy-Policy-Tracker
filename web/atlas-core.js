// =============================================================================
// atlas-core.js — the atlas's logic, without a page
// -----------------------------------------------------------------------------
// A line-by-line port of app/server.R to JavaScript, so the atlas can run as
// static files with no R process behind it. This module touches no DOM: it
// takes the view state (filters, year, selection) and returns data and HTML
// strings. web/atlas.js draws them; tests/web/test_web.mjs compares them with
// what the real Shiny server produces for the same inputs (tests/web/golden.json).
//
// Section numbers follow server.R, so each function can be read beside the R it
// stands for. Every label, colour and constant comes from web/data/vocab.json,
// which scripts/07_build_web.R exports from app/global.R — nothing here is
// retyped from the app.
//
// Copyright (c) 2026 Selahattin İlhan · MIT License (see LICENSE)
// =============================================================================

// ---------------------------------------------------------------------------
// 0. R SEMANTICS THE PORT DEPENDS ON
// ---------------------------------------------------------------------------

/** NA test: the JSON writes R's NA as null. */
export const isNA = (x) => x === null || x === undefined || (typeof x === "number" && Number.isNaN(x));

/**
 * R's round() (R >= 4.0): the nearer of the two neighbours at `d` decimals,
 * measured in double arithmetic, and an exact tie to the even neighbour. Not
 * Math.round, which sends every tie up: round(2.5) is 2 in R and 3 in JS.
 */
export function rRound(x, d = 0) {
  if (isNA(x) || !Number.isFinite(x)) return x;
  if (d === 0) {
    const f = Math.floor(x), diff = x - f;
    if (diff > 0.5) return f + 1;
    if (diff < 0.5) return f;
    return f % 2 === 0 ? f : f + 1;
  }
  const p = 10 ** d;
  const lo = Math.floor(x * p) / p, hi = Math.ceil(x * p) / p;
  const dl = x - lo, dh = hi - x;
  if (dl < dh) return lo;
  if (dh < dl) return hi;
  return Math.round(lo * p) % 2 === 0 ? lo : hi;
}

/**
 * global.R fmt_tr(): "." groups thousands, "," marks the decimal, exactly
 * `digits` decimals (R's nsmall). A Turkish reader takes "74.9" for seventy-four
 * thousand nine hundred, so English marks would be a wrong number.
 */
export function fmtTr(x, digits = 0) {
  if (isNA(x)) return "NA";
  const v = rRound(x, digits);
  const s = Math.abs(v).toFixed(digits);
  const [int, dec] = s.split(".");
  const grouped = int.replace(/\B(?=(\d{3})+(?!\d))/g, ".");
  return (v < 0 && Number(s) !== 0 ? "-" : "") + grouped + (dec ? "," + dec : "");
}

/** htmltools::htmlEscape(attribute = FALSE): & < > only. */
export const esc = (x) => String(x).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");

/** R's as.character() of a number in paste0(): up to 15 significant digits. */
export function rChr(x) {
  if (isNA(x)) return "NA";
  if (Number.isInteger(x) && Math.abs(x) < 1e15) return String(x);
  return r15(x);
}

/**
 * How write.csv and paste() print a double: 15 significant digits, in fixed
 * notation unless scientific is shorter (R's rule at scipen = 0) — which is
 * why a CSV from the app holds 6e+06 rather than 6000000.
 */
function r15(x) {
  if (x === 0) return "0";
  const v = Number(x.toPrecision(15));
  let fixed = Math.abs(v) < 1e21 ? v.toFixed(Math.max(0, 14 - Math.floor(Math.log10(Math.abs(v))))) : String(v);
  if (fixed.includes(".")) fixed = fixed.replace(/\.?0+$/, "");
  let [m, e] = v.toExponential(14).split("e");
  m = m.replace(/\.?0+$/, "");
  const en = Number(e);
  const sci = m + "e" + (en < 0 ? "-" : "+") + String(Math.abs(en)).padStart(2, "0");
  return fixed.length <= sci.length ? fixed : sci;
}

const sum = (a) => a.reduce((s, v) => s + v, 0);

// ---------------------------------------------------------------------------
// HTML — a small builder in the shape of htmltools::tags
// ---------------------------------------------------------------------------
// Text children are escaped; children that are already markup are wrapped in
// raw(). null, undefined and false render as nothing, as NULL does in a tagList.
class Raw { constructor(s) { this.s = s; } toString() { return this.s; } }
export const raw = (s) => new Raw(s);
const kids = (c) => c.flat(Infinity).filter((x) => x !== null && x !== undefined && x !== false && x !== "")
  .map((x) => (x instanceof Raw ? x.s : esc(x))).join("");
const attrs = (a) => Object.entries(a || {}).filter(([, v]) => v !== null && v !== undefined && v !== false)
  .map(([k, v]) => (v === true ? ` ${k}` : ` ${k}="${String(v).replace(/&/g, "&amp;").replace(/"/g, "&quot;")}"`)).join("");
export function h(tag, a, ...c) {
  if (a instanceof Raw || typeof a !== "object" || a === null || Array.isArray(a)) { c.unshift(a); a = {}; }
  const VOID = tag === "br" || tag === "hr";
  return raw(`<${tag}${attrs(a)}>` + (VOID ? "" : kids(c) + `</${tag}>`));
}
export const tagList = (...c) => raw(kids(c));

// The interface's three shapes (global.R section 11).
export function atlasPanel({ label, num, tone, fold, open }, ...body) {
  const head = h("div", { class: "pnl-head" },
    label != null ? h("span", { class: "pnl-label" }, label) : null,
    h("span", { class: "pnl-rule" }),
    num != null ? h("span", { class: "pnl-num" }, num) : null);
  const b = h("div", { class: "pnl-body" }, ...body);
  return h("section", { class: ["pnl", tone ? "t-" + tone : null].filter(Boolean).join(" ") },
    fold ? h("details", { class: "pnl-fold", open: !!open }, h("summary", head), b) : tagList(head, b));
}
export function readout(key, value, tone) {
  return h("div", { class: ["ro", tone ? "t-" + tone : null].filter(Boolean).join(" ") },
    h("span", { class: "ro-k" }, key), h("span", { class: "ro-d" }), h("span", { class: "ro-v" }, value));
}
export const readoutStrip = (...c) => h("div", { class: "ro-strip" }, ...c);
export function foldNote(head, ...body) {
  return h("details", { class: "fold fold-note" },
    h("summary", h("span", { class: "fold-head" }, head)),
    h("div", { class: "fold-body" }, ...body));
}

// Column-oriented JSON (scripts/07_build_web.R) to an array of row objects.
function rows(cols) {
  const keys = Object.keys(cols);
  const n = keys.length ? cols[keys[0]].length : 0;
  const out = new Array(n);
  for (let i = 0; i < n; i++) {
    const r = {};
    for (const k of keys) r[k] = cols[k][i];
    out[i] = r;
  }
  return out;
}

// =============================================================================
// LOADING
// =============================================================================

/**
 * Builds the atlas from the exported JSON. `load(name)` returns the parsed
 * content of web/data/<name> (fetch in the browser, readFile in the tests).
 */
export async function createAtlas(load) {
  const [V, fac, pan, osum, own, obp, ets, grid, ren, tl, cov, pev] = await Promise.all([
    "vocab.json", "facilities.json", "panel.json", "ownership_summary.json", "ownership.json",
    "ownership_by_parent.json", "tr_ets.json", "grid.json", "fleet_renewables.json",
    "fleet_timeline.json", "fleet_coverage.json", "policy_events.json"].map(load));
  return new Atlas(V, rows(fac), rows(pan), rows(osum), rows(own), rows(obp), rows(ets),
                   rows(grid), rows(ren), rows(tl), rows(cov), rows(pev));
}

export class Atlas {
  constructor(V, facilities, panel, ownSummary, ownership, ownByParent, trEts, grid,
              renewables, timeline, coverage, policyEvents) {
    Object.assign(this, { V, facilities, panel, ownSummary, ownership, ownByParent, trEts,
                          grid, renewables, timeline, coverage, policyEvents });
    this.byId = new Map(facilities.map((f) => [f.facility_id, f]));
    this.panelAt = new Map(panel.map((p) => [p.facility_id + "|" + p.year, p]));
    this.projectedYears = V.panel_years.filter((y) => !V.observed_years.includes(y));
    this.dotPrefix = "d|";
    this.#buildFleetPoints();
  }

  /** The interface defaults (ui.R). */
  defaults() {
    return {
      tab: "map", year: this.V.default_year,
      asset_classes: Object.keys(this.V.asset_class_labels), sectors: [...this.V.all_sectors],
      provinces: [], only_captive: false, ownership_filter: "all", route_filter: "all",
      show_fleet: false, flag_uncertain: false, selected: null,
      fleet_year: this.V.timeline_default, fleet_chart_mode: "cum", show_policy: true,
    };
  }

  // ===========================================================================
  // 1. THE SINGLE FILTERED DATASET
  // ===========================================================================

  selectedFacilities(st) {
    let out = this.facilities.filter((f) => st.asset_classes.includes(f.asset_class) && st.sectors.includes(f.sector));
    if (st.provinces.length > 0) out = out.filter((f) => st.provinces.includes(f.province_name_tr));
    if (st.only_captive) out = out.filter((f) => !isNA(f.is_captive) && f.is_captive);
    if (st.ownership_filter && st.ownership_filter !== "all") {
      const s = this.ownSummary, t = (v) => !isNA(v) && v;   // isTRUE_vec
      const flag = {
        eu: (r) => t(r.has_eu_parent), eu_certain: (r) => t(r.has_eu_parent_certain),
        foreign: (r) => t(r.has_foreign_parent), foreign_certain: (r) => t(r.has_foreign_parent_certain),
        unknown: (r) => !r.ownership_known,
      }[st.ownership_filter] || (() => true);
      const keep = new Set(s.filter(flag).map((r) => r.facility_id));
      out = out.filter((f) => keep.has(f.facility_id));
    }
    if (st.route_filter && st.route_filter !== "all") {
      out = st.route_filter === "none"
        ? out.filter((f) => isNA(f.process_route))
        : out.filter((f) => !isNA(f.process_route) && f.process_route === st.route_filter);
    }
    return out;
  }

  /** The selection joined to the year's panel row: a left join, so a facility
   *  with no row stays on the map with its figures unknown. */
  selectedYearData(st, sel = this.selectedFacilities(st)) {
    return sel.map((f) => {
      const p = this.panelAt.get(f.facility_id + "|" + st.year);
      return Object.assign({}, f, {
        emissions_reported_t: p ? p.emissions_reported_t : null,
        production_activity: p ? p.production_activity : null,
        emission_intensity: p ? p.emission_intensity : null,
        months_covered: p ? p.months_covered : null,
        value_type: p ? p.value_type : null,
        status: p ? p.status : null,
        confidence_emissions: p ? p.confidence_emissions : null,
      });
    });
  }

  yearIsProjected(year) { return this.projectedYears.includes(year); }

  /** global.R year_depth_note(): null when every population has 12 months. */
  yearDepthNote(yr) {
    const d = this.V.panel_depth;
    const idx = d.year.map((y, i) => (y === yr ? i : -1)).filter((i) => i >= 0);
    if (!idx.length) return null;
    if (idx.every((i) => d.months_covered[i] === 12)) return null;
    return idx.map((i) => (d.gas_basis[i] === "co2" ? "sanayi" : "enerji") + " " + d.months_covered[i] + "/12 ay").join(" · ");
  }

  // ===========================================================================
  // 2. THE YEAR'S STATUS
  // ===========================================================================

  yearStatus(st) {
    const vt = this.yearIsProjected(st.year) ? "projected" : "observed";
    const depth = this.yearDepthNote(st.year);
    return h("div", { style: "margin-top:-6px; font-size:12px; color:var(--ink-2);" },
      h("span", { class: "yr-badge " + (vt === "projected" ? "is-projected" : "is-live") }, this.V.value_type_labels[vt]),
      depth != null ? h("span", { style: "margin-left:8px; color:var(--ink-3);" }, depth) : null);
  }

  yearWarning(st) {
    const yr = st.year, depth = this.yearDepthNote(yr), out = [];
    if (this.yearIsProjected(yr)) {
      out.push(foldNote(tagList(h("b", yr, " bir KESTİRİM yılıdır."), " Gerçekleşmiş rakam olarak okunmamalıdır."),
        "Climate TRACE bu yıl için gözlem değil kestirim yayımlıyor. ",
        "Haritadaki noktalar kesik çizgili ve soluk çizilir."));
    }
    if (depth != null) {
      out.push(foldNote(tagList(h("b", yr, " kısmi bir yıldır — ", depth, "."), " İki popülasyon aynı uzunlukta değildir."),
        "Doğrudan karşılaştırılamaz. Kısmi yıl, tam yıla ",
        h("b", "ölçeklenerek tamamlanmaz"), ": çimento üretimi mevsimseldir, ",
        "12/5 çarpanı rastgele değil sistematik sapma üretir."));
    }
    return tagList(...out);
  }

  // ===========================================================================
  // 3. HEADLINE FIGURES
  // ===========================================================================

  #fmtMt(t) {
    if (t.every(isNA)) return "—";
    return fmtTr(sum(t.filter((v) => !isNA(v))) / 1e6, 1) + " Mt";
  }

  statusStrip(st) {
    const df = this.selectedFacilities(st);
    const yd = this.selectedYearData(st, df);
    const ind = yd.filter((r) => r.asset_class === "industrial");
    const ene = yd.filter((r) => r.asset_class === "energy");
    return readoutStrip(
      readout("Görüntülenen kayıt", fmtTr(df.length) + " / " + fmtTr(this.V.n_facilities)),
      readout("Sanayi CO₂ · " + ind.length + " tesis · " + st.year, this.#fmtMt(ind.map((r) => r.emissions_reported_t))),
      readout("Enerji CO₂e · " + ene.length + " varlık · " + st.year, this.#fmtMt(ene.map((r) => r.emissions_reported_t))),
      readout("SKDM maruziyeti", "hesap yok", "null"));
  }

  mapTagYear(st) { return tagList(st.year, this.yearIsProjected(st.year) ? " · kestirim" : ""); }
  mapTagN(st) { return this.selectedFacilities(st).length + " kayıt"; }
  mapTitle(st) {
    const df = this.selectedFacilities(st);
    const sites = new Set(df.map((f) => f.lat + "|" + f.lon)).size;
    return "Türkiye Karbon Atlası — " + st.year + " · " + df.length + " kayıt, " + sites + " ayrı konum";
  }

  // ===========================================================================
  // 3. MAP — the markers the Shiny server sends to Leaflet
  // ===========================================================================
  // Returned in the shape of the leaflet calls (one array per argument), in
  // drawing order, so the test can compare them field by field and atlas.js
  // can draw them.

  markers(st) {
    const V = this.V;
    let df = this.selectedYearData(st);
    const yr = st.year;
    if (df.length === 0) return { facilities: null, facility_icons: null };
    const projected = this.yearIsProjected(yr);
    const flag = !!st.flag_uncertain;
    let uncertain = df.map((f) => flag && f.geocode_quality !== "within_province");

    // Area scales with emissions; each population on its own scale.
    const s = new Array(df.length).fill(null);
    for (const k of [...new Set(df.map((f) => f.asset_class))]) {
      const idx = df.map((f, i) => (f.asset_class === k ? i : -1)).filter((i) => i >= 0);
      const vals = idx.map((i) => df[i].emissions_reported_t).filter((v) => !isNA(v));
      const top = vals.length ? Math.max(...vals) : -Infinity;
      for (const i of idx) {
        const v = df[i].emissions_reported_t;
        s[i] = !Number.isFinite(top) || top <= 0 ? 0 : (isNA(v) ? null : Math.sqrt(Math.max(v, 0) / top));
      }
    }
    let dotR = s.map((x) => (isNA(x) ? 2.5 : 2.5 + 5.5 * x));
    let iconW = s.map((x) => (isNA(x) ? 16 : rRound(18 + 16 * x)));

    // Largest first (a stable sort, as R's order() is), so small facilities sit on top.
    const o = dotR.map((r, i) => i).sort((a, b) => dotR[b] - dotR[a] || a - b);
    df = o.map((i) => df[i]); dotR = o.map((i) => dotR[i]); iconW = o.map((i) => iconW[i]); uncertain = o.map((i) => uncertain[i]);

    // Records sharing a location, fanned out sideways by the widest symbol there.
    const loc = df.map((f) => rRound(f.lat, 3) + " " + rRound(f.lon, 3));
    const nHere = new Map(), wHere = new Map(), seen = new Map();
    loc.forEach((l, i) => { nHere.set(l, (nHere.get(l) || 0) + 1); wHere.set(l, Math.max(wHere.get(l) ?? -Infinity, iconW[i])); });
    const kHere = loc.map((l) => { const k = (seen.get(l) || 0) + 1; seen.set(l, k); return k; });
    const shiftX = loc.map((l, i) => (kHere[i] - (nHere.get(l) + 1) / 2) * (wHere.get(l) + 4));

    const em = df.map((f) => f.emissions_reported_t);
    const label = df.map((f, i) => f.facility_name_tr + " — " +
      (isNA(em[i]) ? "veri yok" : fmtTr(em[i] / 1000, 1) + " kt"));
    const popup = df.map((f, i) =>
      "<strong>" + esc(f.facility_name_tr) + "</strong><br/>" +
      "<em>" + V.sector_labels[f.sector] + " · " + V.asset_class_labels[f.asset_class] + "</em><br/><br/>" +
      "<b>" + yr + " emisyonu:</b> " +
      (isNA(em[i]) ? "veri yok" : fmtTr(em[i] / 1000, 1) + " kt " + V.gas_labels[f.gas_basis]) +
      (isNA(f.value_type) ? "" : " <span style='color:" + (f.value_type === "projected" ? "var(--ink-3)" : "var(--live)") +
        ";'>(" + V.value_type_labels[f.value_type] + ")</span>") +
      "<br/>" +
      "<b>Üretim:</b> " + (isNA(f.production_activity) ? "yayımlanmıyor" : fmtTr(f.production_activity)) + "<br/>" +
      "<b>Yoğunluk:</b> " + (isNA(f.emission_intensity) ? "hesaplanamıyor" : fmtTr(f.emission_intensity, 3)) + "<br/>" +
      "<b>Güven (emisyon):</b> " + (isNA(f.confidence_emissions) ? "—" : f.confidence_emissions) + "<br/><br/>" +
      "<b>İşletmeci:</b> " + (isNA(f.operator_name) ? "—" : esc(f.operator_name)) + "<br/>" +
      "<b>Teknoloji:</b> " + (isNA(f.technology) ? "—" : esc(f.technology)) + "<br/>" +
      "<b>Devreye giriş:</b> " + (isNA(f.commissioning_year) ? "bilinmiyor" : rChr(f.commissioning_year)) + "<br/>" +
      "<b>İl:</b> " + esc(f.province_name_tr) + " (" + f.province_code + ")<br/>" +
      "<b>Yükümlülük:</b> " + V.liability_short[f.liability_class] + "<br/>" +
      "<b>Kaynak:</b> Climate TRACE " + V.release_by_gas[f.gas_basis] +
      (nHere.get(loc[i]) > 1 ? "<br/><br/><span style='color:var(--ink-2);'>Bu konumda " + nHere.get(loc[i]) +
        " kayıt var. Yakınlaştırınca sembolleri yan yana gösterilir.</span>" : ""));

    const ids = df.map((f) => f.facility_id);
    return {
      facilities: {
        layerId: ids.map((id) => this.dotPrefix + id), lng: df.map((f) => f.lon), lat: df.map((f) => f.lat),
        radius: dotR, fillColor: df.map((f) => V.sector_colours[f.sector]),
        fillOpacity: projected ? 0.45 : 0.9,
        color: uncertain.map((u) => (u ? "#FFFFFF" : "#11161A")),
        weight: uncertain.map((u) => (u ? 2.5 : 0.8)),
        opacity: 0.5, fill: true, dashArray: projected ? "2,3" : null, label, popup,
        sector: df.map((f) => f.sector), value_type: df.map((f) => f.value_type),
      },
      facility_icons: {
        layerId: ids, lng: df.map((f) => f.lon), lat: df.map((f) => f.lat),
        iconUrl: df.map((f) => V.sector_icons[f.sector]), iconWidth: iconW,
        iconAnchorX: iconW.map((w, i) => w / 2 - shiftX[i]), iconAnchorY: iconW.map((w) => w / 2),
        className: uncertain.map((u) => "atlas-ico " + (projected ? "is-projected" : "") + " " + (u ? "is-uncertain" : "")),
        label, popup,
      },
    };
  }

  /** The selected facility, ringed. Dropped when the filters hide it (section 4). */
  selectionRing(st) {
    const fid = this.validSelection(st);
    if (fid == null) return null;
    const f = this.byId.get(fid);
    return { layerId: null, lng: f.lon, lat: f.lat, radius: 19, fill: false, color: "#FFFFFF",
             weight: 2, opacity: 0.95, dashArray: "4,3" };
  }

  /** server.R section 4: a facility filtered out of view does not linger. */
  validSelection(st, sel = this.selectedFacilities(st)) {
    if (st.selected == null) return null;
    return sel.some((f) => f.facility_id === st.selected) ? st.selected : null;
  }

  /** The renewable fleet, drawn as context (off by default). */
  renewableMarkers(st) {
    if (!st.show_fleet) return null;
    let df = this.renewables;
    if (st.provinces.length > 0) df = df.filter((r) => st.provinces.includes(r.province_name_tr));
    if (!df.length) return null;
    const V = this.V;
    return {
      lng: df.map((r) => r.lon), lat: df.map((r) => r.lat),
      radius: df.map((r) => (isNA(r.capacity_mw) ? null : Math.max(2, Math.min(9, Math.sqrt(Math.max(r.capacity_mw, 0)) / 3)))),
      fillColor: df.map((r) => V.fleet_colours[r.fuel_type]), fillOpacity: 0.55, color: "#11161A", weight: 0.5,
      opacity: 0.5, fill: true, dashArray: null,
      label: df.map((r) => r.plant_name),
      popup: df.map((r) =>
        "<strong>" + esc(r.plant_name) + "</strong><br/>" +
        "<em>" + V.fleet_labels[r.fuel_type] + " — yenilenebilir filo</em><br/><br/>" +
        "<b>Kapasite:</b> " + fmtTr(r.capacity_mw, 1) + " MW" +
        (isNA(r.units) ? "NA" : r.units > 1 ? " (" + r.units + " ünite)" : "") + "<br/>" +
        "<b>Devreye giriş:</b> " + (isNA(r.commissioning_year) ? "bilinmiyor" : rChr(r.commissioning_year)) + "<br/>" +
        "<b>İl:</b> " + esc(r.province_name_tr) + "<br/>" +
        "<b>Kaynak:</b> Global Energy Monitor<br/><br/>" +
        "<span style='color:var(--ink-2);'>Bu tesis modellenen 300 kaydın parçası " +
        "değildir. Emisyon üretmediği için emisyon tablolarında yer almaz; " +
        "haritada, Climate TRACE'in elektrik kütüğünün göremediği üretimi " +
        "göstermek için bulunur.</span>"),
      fuel_type: df.map((r) => r.fuel_type),
    };
  }

  // ===========================================================================
  // 3b. THE SERIES
  // ===========================================================================

  /** Sum per gas basis and year over the selection; months and value type are
   *  the first panel row's, as dplyr::first() takes them. Sorted as group_by. */
  trendSeries(st) {
    const ids = new Set(this.selectedFacilities(st).map((f) => f.facility_id));
    if (ids.size === 0) return null;
    const g = new Map();
    for (const p of this.panel) {
      if (!ids.has(p.facility_id)) continue;
      const k = p.gas_basis + "|" + p.year;
      if (!g.has(k)) g.set(k, { gas_basis: p.gas_basis, year: p.year, t: [], months: p.months_covered, value_type: p.value_type });
      if (!isNA(p.emissions_reported_t)) g.get(k).t.push(p.emissions_reported_t);
    }
    return [...g.values()]
      .sort((a, b) => (a.gas_basis < b.gas_basis ? -1 : a.gas_basis > b.gas_basis ? 1 : a.year - b.year))
      .map((r) => ({ gas_basis: r.gas_basis, year: r.year, mt: sum(r.t) / 1e6, months: r.months, value_type: r.value_type }));
  }

  trendNote(st) {
    const s = this.trendSeries(st);
    if (!s || !s.length) return null;
    return h("div", { style: "margin-top:10px;" }, foldNote(
      tagList(h("b", "İki ayrı eksen, iki ayrı gaz."), " Eğriler aynı ölçekte değildir ve toplanmaz."),
      "Sol eksen sanayi CO₂, sağ eksen enerji CO₂e (100 yıllık ısınma potansiyeli). ",
      "Dolu nokta ve düz çizgi gözlem, içi boş nokta ve kesik çizgi ",
      "kestirimdir. Nokta üstündeki etiket, o yılın kaç aylık veriyle ",
      "hesaplandığını gösterir. Dikey noktalı çizgi slider'ın bulunduğu yıldır."));
  }

  // ===========================================================================
  // 4. SELECTED FACILITY DETAIL
  // ===========================================================================

  facilityDetail(st) {
    const V = this.V;
    const fid = this.validSelection(st);
    if (fid == null) return h("p", { style: "color:var(--ink-3);" }, "Ayrıntı için haritadan bir tesis seçin.");
    const f = this.byId.get(fid);
    const row = (label, value) => h("tr", h("td", { style: "color:var(--ink-2); white-space:nowrap;" }, label),
                                         h("td", { style: "font-weight:600;" }, value));
    const out = [
      h("h4", { style: "margin-top:0;" }, f.facility_name_tr),
      h("span", { class: "sector-chip", style: "background:" + V.sector_colours[f.sector] + ";" }, V.sector_labels[f.sector]),
      h("table", { class: "kv", style: "margin-top:14px; width:100%;" },
        row("Varlık sınıfı", V.asset_class_labels[f.asset_class]),
        row("İşletmeci", isNA(f.operator_name) ? "—" : f.operator_name),
        row("Teknoloji", isNA(f.technology) ? "—" : f.technology),
        row("Devreye giriş", isNA(f.commissioning_year) ? "bilinmiyor" : rChr(f.commissioning_year) + " (" + f.commissioning_source + ")"),
        row("İl", f.province_name_tr + " (" + f.province_code + ")"),
        row("İBBS-2", f.nuts2_name_tr + " (" + f.nuts2_code + ")"),
        row("Koordinat", f.lat.toFixed(4) + ", " + f.lon.toFixed(4)),
        row("Gaz tabanı", V.gas_labels[f.gas_basis]),
        row("Kaynak", "Climate TRACE " + V.release_by_gas[f.gas_basis]),
        row("Kaynak ID", f.source_id)),
    ];

    const p = this.panelAt.get(fid + "|" + st.year);
    if (!p) {
      out.push(h("p", { style: "font-size:12px; color:var(--ink-3); margin-top:10px;" }, st.year, " için panel kaydı yok."));
    } else {
      out.push(h("div", { style: "margin-top:12px; padding:10px; background:var(--panel); border:1px solid var(--line);" },
        h("div", { style: "font-size:12px; color:var(--ink-2); margin-bottom:6px;" },
          h("b", st.year),
          h("span", { class: "yr-badge " + (p.value_type === "projected" ? "is-projected" : "is-live"), style: "margin-left:8px;" },
            V.value_type_labels[p.value_type]),
          !isNA(p.months_covered) && p.months_covered < 12
            ? h("span", { style: "margin-left:8px; color:var(--ink-3);" }, p.months_covered + "/12 ay") : null),
        h("table", { class: "kv", style: "width:100%;" },
          row("Emisyon", isNA(p.emissions_reported_t) ? "veri yok" : fmtTr(p.emissions_reported_t / 1000, 1) + " kt " + V.gas_labels[p.gas_basis]),
          row("Üretim", isNA(p.production_activity) ? "yayımlanmıyor"
            : fmtTr(p.production_activity) + " " + (isNA(p.activity_units) ? "" : p.activity_units)),
          row("Yoğunluk", isNA(p.emission_intensity) ? "hesaplanamıyor" : fmtTr(p.emission_intensity, 3)),
          row("Güven", isNA(p.confidence_emissions) ? "—" : p.confidence_emissions),
          row("Sürüm", p.vintage)),
        h("p", { style: "font-size:11px; color:var(--ink-3); margin:8px 0 0 0;" },
          h("b", "SKDM maruziyeti hesaplanmıyor."), " Doğrudan/dolaylı ",
          "ayrıştırma yapılmadan bu tesise bir maliyet baskısı rakamı ",
          "atanamaz; boş bırakmak, uydurmaktan iyidir.")));
    }

    // --- process route
    if (!isNA(f.process_route)) {
      const col = V.route_colours[f.process_route];
      out.push(h("div", { style: "margin-top:12px; padding:10px 12px; border-left:4px solid " + col + "; background:var(--panel);" },
        h("div", { style: "font-weight:600; font-size:13px; color:" + col + ";" }, V.route_labels[f.process_route]),
        h("div", { style: "font-size:12px; color:var(--ink-2); margin-top:4px;" }, V.route_notes[f.process_route]),
        f.sector === "iron-and-steel" && !isNA(f.cap_crude_kt)
          ? h("div", { style: "font-size:12px; margin-top:6px; color:var(--ink-2);" },
              h("b", "Kapasite: "), fmtTr(f.cap_crude_kt), " kt ham çelik",
              !isNA(f.cap_eaf_kt) ? " · EAF " + fmtTr(f.cap_eaf_kt) + " kt" : null,
              !isNA(f.cap_bof_kt) ? " · BOF " + fmtTr(f.cap_bof_kt) + " kt" : null) : null,
        f.sector === "cement" && !isNA(f.cap_clinker_mtpa)
          ? h("div", { style: "font-size:12px; margin-top:6px; color:var(--ink-2);" },
              h("b", "Klinker kapasitesi: "), fmtTr(f.cap_clinker_mtpa, 1), " Mt/yıl",
              !isNA(f.clinker_substitution)
                ? tagList(h("br"), h("b", "Klinker ikamesi: "), f.clinker_substitution,
                    h("span", { style: "color:var(--ink-3);" }, " (GEM bunu bant/derece olarak yayımlar, oran olarak değil)"))
                : null) : null,
        h("div", { style: "font-size:11px; color:var(--ink-3); margin-top:6px;" }, "Kaynak: Global Energy Monitor, koordinat eşleştirmesiyle")));
    }

    // --- TR-ETS threshold
    if (f.asset_class === "industrial") {
      const e = this.trEts.filter((r) => r.facility_id === fid);
      if (e.length === 1) {
        const above = e[0].above_threshold === true;
        out.push(h("div", { style: "margin-top:12px; padding:8px 10px; font-size:12px; border-left:4px solid " +
                              (above ? "var(--live)" : "var(--ink-2)") + "; background:var(--panel);" },
          h("b", above ? "TR-ETS eşiğinin üstünde" : "TR-ETS eşiğinin altında"),
          " — ", e[0].year, " emisyonu ", fmtTr(e[0].emissions_t / 1000, 1),
          " kt, eşik ", fmtTr(V.tr_ets_threshold_t / 1000), " kt.",
          h("div", { style: "color:var(--ink-3); margin-top:4px;" },
            "Yaklaşımdır: mevzuat eşiği ", h("i", "izinli yıllık emisyon ", "kapasitesine"),
            " uygular, burada gerçekleşen emisyon ", "karşılaştırılıyor.")));
      }
    }

    // --- ownership
    const rowsO = this.ownership.filter((r) => r.facility_id === fid);
    if (rowsO.length === 0) {
      out.push(h("div", { style: "margin-top:12px; padding:8px 10px; font-size:12px; background:var(--panel); color:var(--ink-3);" },
        h("b", "Sahiplik kaydı yok."), " Bu tesis için ana şirket ",
        "yayımlanmamış — Türk sahipli sayılmadı, bilinmiyor olarak duruyor."));
    } else {
      const named = rowsO.map((r, i) => [r, i]).filter(([r]) => r.is_named_entity)
        .sort(([a, ia], [b, ib]) => (a.path_terminal_unknown - b.path_terminal_unknown) ||
          ((-(isNA(a.share_pct_unreliable) ? -1 : a.share_pct_unreliable)) - (-(isNA(b.share_pct_unreliable) ? -1 : b.share_pct_unreliable))) ||
          ia - ib).map(([r]) => r);
      out.push(h("div", { style: "margin-top:12px; padding:10px 12px; background:var(--panel); border:1px solid var(--line);" },
        h("div", { style: "font-size:12px; color:var(--ink-2); margin-bottom:6px;" },
          h("b", "Sahiplik zinciri"), " — ", rowsO.length, " kayıt, ", rowsO.filter((r) => r.is_named_entity).length, " isimli şirket"),
        named.length > 0 ? tagList(...named.slice(0, 6).map((r) => {
          const unk = r.path_terminal_unknown === true;
          return h("div", { style: "font-size:12.5px; padding:3px 0;" + (unk ? " opacity:.7;" : "") },
            h("span", { style: "font-weight:600;" }, r.parent_name),
            !isNA(r.parent_hq_country) ? h("span", { style: "color:var(--ink-3);" }, " · ", r.parent_hq_country) : null,
            !isNA(r.share_pct_unreliable) ? h("span", { style: "color:var(--ink-3);" }, " · %", fmtTr(r.share_pct_unreliable, 1)) : null,
            unk ? h("span", { style: "color:var(--ink); font-size:11px;" }, " · son halka nicelendirilmemiş") : null);
        })) : null,
        rowsO.some((r) => r.is_eu)
          ? h("div", { style: "margin-top:8px; padding:6px 8px; font-size:12px; background:transparent; border-left:3px solid var(--ink-2);" },
              h("b", "AB27 merkezli bir sahibi var."),
              rowsO.some((r) => r.is_eu && !r.path_terminal_unknown)
                ? " Zincirin son halkası nicelendirilmiş."
                : tagList(" ", h("span", { style: "color:var(--ink);" }, "Ancak son halka nicelendirilmemiş — bu iddia zayıf.")))
          : null,
        h("div", { style: "font-size:11px; color:var(--ink-3); margin-top:8px;" },
          "Paylar bir ", h("b", "yol çarpımıdır"), ", tesisin bölüşümü ",
          "değil; tesis başına toplamları %342'ye kadar çıkar. ",
          "Bu yüzden burada hiçbir sahiplik yüzdesi hesaplanmaz.")));
    }

    out.push(h("div", { style: "margin-top:12px; padding:8px 10px; background:var(--panel); font-size:12px;" },
      h("b", "Yükümlülük sınıfı: "), V.liability_labels[f.liability_class]));

    if (!isNA(f.is_captive) && f.is_captive) {
      out.push(h("div", { style: "margin-top:8px; padding:8px 10px; background:transparent; border-left:4px solid var(--ink-2); font-size:12px;" },
        h("b", "Kendi tesisini besleyen santral"),
        !isNA(f.captive_industry) ? " — " + f.captive_industry : null, ". ",
        "Şebekeyi beslemediği için şebeke emisyon faktörünün hem payından ",
        "hem paydasından çıkarılır."));
    }

    out.push(h("div", { style: "margin-top:12px; padding:8px 10px; border-left:4px solid " + V.geocode_badge[f.geocode_quality] +
                                 "; background:var(--panel); font-size:12px;" },
      h("b", "Konum ataması: "), V.geocode_labels[f.geocode_quality]));
    return tagList(...out);
  }

  // ===========================================================================
  // 5. QUALITY SUMMARIES
  // ===========================================================================

  ownershipPanel(st) {
    const ids = new Set(this.selectedFacilities(st).map((f) => f.facility_id));
    const s = this.ownSummary.filter((r) => ids.has(r.facility_id));
    if (!s.length) return h("p", "Seçili tesis yok.");
    const t = (v) => !isNA(v) && v;
    const known = s.filter((r) => r.ownership_known).length;
    const stat = (label, anyN, certainN, colour) => h("div", { style: "margin-bottom:10px;" },
      h("div", { style: "display:flex; justify-content:space-between; font-size:13px;" },
        h("span", label),
        h("span", { style: "font-weight:600;" }, anyN, " / ", h("span", { style: "color:" + colour + ";" }, certainN))),
      h("div", { style: "background:var(--panel); height:6px; border-radius:2px;" },
        h("div", { style: "background:" + colour + "; height:6px; border-radius:2px; width:" +
                          (known > 0 ? rRound(100 * certainN / known) : 0) + "%;" })));
    const top = this.ownByParent.filter((r) => r.facilities_certain > 0).slice(0, 8);
    return tagList(
      h("p", { style: "font-size:13px; margin:0 0 12px;" },
        h("b", known), " / ", s.length, " tesiste ana şirket kaydı var. ",
        h("span", { style: "color:var(--ink-3);" }, "Kaydı olmayan ", s.length - known, " tesis Türk sahipli sayılmadı — bilinmiyor.")),
      stat("AB27 merkezli sahibi olan", s.filter((r) => t(r.has_eu_parent)).length,
           s.filter((r) => t(r.has_eu_parent_certain)).length, "var(--ink-2)"),
      stat("Yabancı sahibi olan", s.filter((r) => t(r.has_foreign_parent)).length,
           s.filter((r) => t(r.has_foreign_parent_certain)).length, "var(--ink)"),
      h("p", { style: "font-size:12px; color:var(--ink-2); margin-top:4px; border-top:1px solid var(--line); padding-top:10px;" },
        h("b", "İki sayı, iki güç. "), "Soldaki herhangi bir sahiplik zinciri, ",
        "sağdaki ", h("b", "son halkası nicelendirilmiş"), " olanlar. Aradaki ",
        "fark, tesise giden bağın payı bilinmeyen zincirlerdir — ve isim ",
        "çakışmalarının saklandığı yer orası."),
      tagList(
        h("div", { style: "font-weight:600; font-size:13px; margin-top:14px;" }, "En çok tesise sahip şirketler"),
        h("div", { style: "font-size:11px; color:var(--ink-3); margin-bottom:6px;" }, "Zinciri kesin olan tesis sayısına göre sıralı"),
        h("div", { style: "font-size:11px; color:var(--ink); margin-bottom:8px; padding:5px 7px; background:transparent;" },
          h("b", "Bu liste iki farklı şeyi karıştırıyor"), " ve veri onları ",
          "ayıramıyor: tesisi ", h("i", "işleten"), " sanayi grubu ile o ",
          "gruba ", h("i", "hisse tutan"), " fon aynı alanda ",
          "\"legal entity\" olarak geçiyor. BlackRock ve Vanguard portföy ",
          "yatırımcısıdır; Heidelberg ve Çimsa işletmecidir. Ayrımı biz ",
          "uydurmadık, çünkü kaynak yapmıyor."),
        h("table", { style: "width:100%; font-size:12.5px;" }, ...top.map((r) => h("tr",
          h("td", { style: "padding:3px 0;" }, r.parent_name),
          h("td", { style: "text-align:right; color:var(--ink-3); width:44px;" }, r.parent_hq_country),
          h("td", { style: "text-align:right; font-weight:600; width:34px;" }, r.facilities_certain))))),
      h("p", { style: "font-size:11.5px; color:var(--ink-3); margin-top:12px;" },
        h("b", "Burada hiçbir yüzde yok, ve bu kasıtlı. "),
        "Climate TRACE'in pay alanı bir yol çarpımıdır, tesisin bölüşümü ",
        "değil — tesis başına toplamları %342'ye çıkıyor. Emisyonu bu paya ",
        "göre ağırlıklandırmak, pay gibi davranmayan bir büyüklükle aritmetik ",
        "yapmak olurdu."));
  }

  geocodeSummary(st) {
    const df = this.selectedFacilities(st);
    if (!df.length) return h("p", "Seçili tesis yok.");
    const tally = countBy(df, "geocode_quality");
    return tagList(
      h("table", { style: "width:100%; font-size:13px;" }, ...tally.map(([q, n]) => h("tr",
        h("td", { style: "padding:5px 0; border-left:4px solid " + this.V.geocode_badge[q] + "; padding-left:8px;" }, this.V.geocode_labels[q]),
        h("td", { style: "text-align:right; font-weight:600;" }, n)))),
      h("p", { style: "margin-top:10px; font-size:12px; color:var(--ink-2);" },
        "İl sınırları Natural Earth 10m katmanından türetilmiştir. Bu ",
        "çözünürlük, il sınırına çok yakın veya kıyı dolgusu üzerindeki ",
        "tesisleri kesin olarak ayırt edemez. Tesis bazında mesafeler ",
        h("code", "data/processed/facilities_geocode_report.csv"), " dosyasındadır."));
  }

  commissioningSummary(st) {
    const df = this.selectedFacilities(st);
    if (!df.length) return h("p", "Seçili tesis yok.");
    const by = countBy(df, "asset_class").map(([cls]) => {
      const g = df.filter((f) => f.asset_class === cls);
      return [cls, g.length, g.filter((f) => !isNA(f.commissioning_year)).length];
    });
    return tagList(
      h("table", { style: "width:100%; font-size:13px;" }, ...by.map(([cls, n, known]) => h("tr",
        h("td", this.V.asset_class_labels[cls]),
        h("td", { style: "text-align:right; font-weight:600;" }, known + " / " + n)))),
      h("p", { style: "margin-top:10px; font-size:12px; color:var(--ink-2);" },
        "Devreye giriş yılı Global Energy Monitor'den, koordinat yakınlığıyla ",
        "eşleştirilerek alınmıştır — Climate TRACE 2021'de başlar ve bu alanı ",
        "taşımaz. Yılı bilinmeyen tesisler, 2021 öncesi filo animasyonundan ",
        h("b", "görünür şekilde dışlanmalıdır"), "; her zaman var oldukları ",
        "varsayılmamalıdır."));
  }

  fleetSummary() {
    const V = this.V;
    const byFuel = countBy(this.renewables, "fuel_type").map(([ft, n]) => [ft, n,
      sum(this.renewables.filter((r) => r.fuel_type === ft && !isNA(r.capacity_mw)).map((r) => r.capacity_mw)) / 1000])
      .sort((a, b) => b[2] - a[2]);
    const td = "text-align:right; padding-top:8px; border-top:1px solid var(--line);";
    return tagList(
      h("table", { style: "width:100%; font-size:13px;" },
        ...byFuel.map(([ft, n, gw]) => h("tr",
          h("td", { style: "padding:4px 0; border-left:4px solid " + V.fleet_colours[ft] + "; padding-left:8px;" }, V.fleet_labels[ft]),
          h("td", { style: "text-align:right;" }, n),
          h("td", { style: "text-align:right; font-weight:600;" }, fmtTr(gw, 1) + " GW"))),
        h("tr",
          h("td", { style: "padding-top:8px; border-top:1px solid var(--line);" }, h("b", "Toplam")),
          h("td", { style: td }, h("b", this.renewables.length)),
          h("td", { style: td }, h("b", fmtTr(sum(byFuel.map((r) => r[2])), 1) + " GW")))),
      h("p", { style: "margin-top:10px; font-size:12px; color:var(--ink-2);" },
        h("b", "Bu tesisler modellenen 300 kaydın parçası değildir. "),
        "Global Energy Monitor'den gelirler, emisyon üretmezler ve emisyon ",
        "tablolarında yer almazlar. Haritada bulunma sebepleri tek bir soruyu ",
        "cevaplamaktır: Climate TRACE'in elektrik kütüğünün göremediği üretim ",
        "nerede? Kütük ulusal üretimin yaklaşık yarısını görüyor ve görmediği ",
        "yarı, büyük ölçüde burada duruyor."));
  }

  // ===========================================================================
  // 5b. FLEET DEVELOPMENT, 2000–2026
  // ===========================================================================

  #buildFleetPoints() {
    const V = this.V;
    const pts = [
      ...this.facilities.map((f) => ({
        name: f.facility_name_tr, lat: f.lat, lon: f.lon, commissioning_year: f.commissioning_year,
        detail: V.sector_labels[f.sector],
        tl_group: f.asset_class === "industrial" ? "industrial" : f.sector === "electricity-generation" ? "ct_combustion" : "energy_other",
        mw: null })),
      ...this.renewables.map((r) => ({
        name: r.plant_name, lat: r.lat, lon: r.lon, commissioning_year: r.commissioning_year,
        detail: V.fleet_labels[r.fuel_type], tl_group: "renewable", mw: r.capacity_mw })),
    ];
    for (const p of pts) p.r = isNA(p.mw) ? 5 : Math.max(2.5, Math.min(10, Math.sqrt(Math.max(p.mw, 0)) / 2.6));
    // arrange(desc(r)) is stable
    const order = pts.map((p, i) => i).sort((a, b) => pts[b].r - pts[a].r || a - b);
    this.fleetPoints = order.map((i) => pts[i]);
    this.fleetDated = this.fleetPoints.filter((p) => !isNA(p.commissioning_year));
    this.fleetUndated = this.fleetPoints.filter((p) => isNA(p.commissioning_year));
  }

  /** The fleet map's two marker layers, sent once (server.R observeEvent(input$tab)). */
  fleetMarkers() {
    const V = this.V, d = this.fleetDated, u = this.fleetUndated;
    return {
      fleet_years: {
        group: d.map((p) => "y" + rChr(p.commissioning_year)), lng: d.map((p) => p.lon), lat: d.map((p) => p.lat),
        radius: d.map((p) => p.r), fillColor: d.map((p) => V.tl_colours[p.tl_group]), fillOpacity: 0.8,
        color: "#11161A", weight: 0.6, opacity: 0.5, fill: true, dashArray: null,
        label: d.map((p) => p.name + " · " + rChr(p.commissioning_year)),
        popup: d.map((p) => "<strong>" + esc(p.name) + "</strong><br/>" + "<em>" + esc(p.detail) + "</em><br/><br/>" +
          "<b>Devreye giriş:</b> " + rChr(p.commissioning_year) + "<br/>" + "<b>Kapasite:</b> " +
          (isNA(p.mw) ? "bu görünümde ölçülmüyor" : fmtTr(p.mw, 1) + " MW")),
        year: d.map((p) => p.commissioning_year), tl_group: d.map((p) => p.tl_group),
      },
      undated: {
        group: "undated", lng: u.map((p) => p.lon), lat: u.map((p) => p.lat), radius: 4.5, fillColor: null,
        fillOpacity: 0, color: "#7C8A94", weight: 1.6, opacity: 0.9, fill: true, dashArray: null,
        label: u.map((p) => p.name + " — devreye giriş yılı bilinmiyor"),
        popup: u.map((p) => "<strong>" + esc(p.name) + "</strong><br/>" + "<em>" + esc(p.detail) + "</em><br/><br/>" +
          "<b>Devreye giriş yılı bilinmiyor.</b><br/>" +
          "<span style='color:#93A1AB;'>Bu tesis hiçbir yıla atanmadı. " +
          "Zaman çizelgesinin dışındadır ve her yılda aynı şekilde " +
          "görünür — var olduğu varsayılmadığı için gizlenmedi, " +
          "bilinmediği için de bir yıla yazılmadı.</span>"),
      },
    };
  }

  fleetYearStatus(st) {
    const yr = st.fleet_year;
    const arrived = this.fleetDated.filter((p) => p.commissioning_year <= yr).length;
    const later = this.fleetDated.filter((p) => p.commissioning_year > yr).length;
    return h("p", { style: "margin:-6px 0 0; font-size:12.5px; color:var(--ink-2);" },
      h("b", yr), " itibarıyla devreye alınmış: ", h("b", fmtTr(arrived)), " tesis. ",
      h("span", { style: "color:var(--ink-2);" }, fmtTr(this.fleetUndated.length), " tesis tarihsiz ve hiçbir yıla ait değil."),
      later > 0 ? h("span", { style: "color:#8B99A3;" }, " · ", fmtTr(later), " tesis daha sonra.") : null);
  }

  fleetMapTitle(st) { return "Filo — " + st.fleet_year + "'e kadar devreye alınanlar"; }

  #tlPick(d, grp, col) { const r = d.find((x) => x.group === grp); return r ? r[col] : null; }

  fleetStrip(st) {
    const d = this.timeline.filter((r) => r.year === st.fleet_year);
    const comb = this.#tlPick(d, "ct_combustion", "cum_mw"), ren = this.#tlPick(d, "renewable", "cum_mw");
    const pct = isNA(comb) || isNA(ren) || comb + ren === 0 ? null : rRound(100 * ren / (comb + ren));
    const gw = (mw) => (isNA(mw) ? "—" : fmtTr(mw / 1000, 1) + " GW");
    const seen = new Set(); let undated = 0;
    for (const r of this.timeline) { const k = r.group + "|" + r.undated_n; if (!seen.has(k)) { seen.add(k); undated += r.undated_n; } }
    return readoutStrip(
      readout("Yanma · " + rChr(this.#tlPick(d, "ct_combustion", "cum_n")) + " tesis", gw(comb)),
      readout("Yenilenebilir · " + fmtTr(this.#tlPick(d, "renewable", "cum_n")) + " tesis", gw(ren)),
      readout("Yenilenebilirin güçteki payı", isNA(pct) ? "—" : "%" + pct),
      readout("Tarihsiz — hiçbir yılda yok", fmtTr(undated), "null"));
  }

  fleetPlotNote(st) {
    const yrs = this.timeline.map((r) => r.year);
    const lo = Math.min(...yrs), hi = Math.max(...yrs);
    const ev = this.policyEvents;
    return h("div", { style: "margin-top:10px;" },
      foldNote(tagList(h("b", "Kalın düz çizgi GW,"), " ince kesik çizgi tesis sayısı."),
        "Sol eksen GW, sağ eksen adet. Yenilenebilirin iki eğrisinin açılması ",
        "bir bulgudur: çok sayıda, çok küçük santral. Sanayi ve kömür/petrol-gaz ",
        "yalnızca sayılır — kapasiteleri ton ve varil cinsinden olduğu için ",
        "megawatt eksenine girmez. Noktalı gri çizgi Ember'in gerçek ulusal ",
        "kurulu gücüdür."),
      st.show_policy && ev.length ? foldNote(
        tagList(h("b", "Dikey çizgiler politika olaylarıdır."), " Hiçbiri eğrideki kırılmaları açıklamıyor."),
        "Takvimdeki ", ev.length, " olaydan yalnızca ",
        h("b", ev.filter((e) => e.x >= lo && e.x <= hi).length), " tanesi bu pencereye düşüyor; kalanı ",
        hi, " sonrası. Onları açıklayacak Türkiye ",
        "enerji politikası takvimi henüz derlenmedi. Noktalı olanlar henüz ",
        "gerçekleşmemiş planlanan tarihler.") : null);
  }

  policyPanel(st) {
    const V = this.V, yr = st.fleet_year, ev = this.policyEvents;
    const rowUi = (e) => {
      const col = V.policy_category_colours[e.category];
      return h("details", { class: "ev", style: "border-left:2px solid " + col + ";" + (e.year > yr ? " opacity:.68;" : "") },
        h("summary",
          h("span", { class: "ev-date" }, e.date),
          h("span", { class: "ev-cat", style: "color:" + col + "; border-color:" + col + ";" }, V.policy_category_labels[e.category]),
          h("span", { class: "ev-title" }, e.title_tr),
          e.value_type === "scheduled" ? h("span", { class: "ev-flag" }, "planlanan") : null,
          e.granularity === "year" ? h("span", { class: "ev-flag" }, "yıl hassasiyeti") : null),
        h("div", { class: "ev-body" }, e.summary_tr,
          h("div", { style: "font-size:11px; color:var(--ink-3); margin-top:6px;" }, "Kaynak: ",
            !isNA(e.source_url) ? h("a", { href: e.source_url, target: "_blank", rel: "noopener" }, "bağlantı") : "—",
            " · türetildiği dosya: ", h("code", e.derived_from))));
    };
    return tagList(
      foldNote(tagList(h("b", "Bu takvim eksik ve eksikliği rastgele değil."), " ", ev.length, " olayın tamamı 2023 ve sonrası."),
        "Buradaki olayların tamamı AB SKDM ve Türkiye ETS mevzuatı. Filo eğrisi ",
        "2000'de başlıyor, yani bu işaretler grafiğin sağ ucunda duruyor ve ",
        h("b", "arkalarındaki eğriyi açıklamıyorlar"), " — 2015-2024 yenilenebilir ",
        "atılımı bu mevzuatın hiçbiri yokken çoktan olmuştu.",
        h("br"), h("br"),
        "Eğriyi açıklayacak olan Türkiye enerji politikası — YEKDEM, kapasite ",
        "mekanizması, kömür teşvikleri, lisans rejimi — burada ",
        h("b", "yok"), ", çünkü açık ve makine okunur bir kütüğü yok; her madde ",
        "birincil kaynaktan okunup kaynaklandırılmalı."),
      ...ev.map(rowUi),
      h("p", { style: "font-size:11.5px; color:var(--ink-3); margin-top:12px; border-top:1px solid var(--line); padding-top:10px;" },
        "Hiçbir olay bu proje için yeniden araştırılmadı; hepsi ",
        h("code", "policies/"), " altındaki mevcut parametre dosyalarından ",
        "türetildi ve kaynağı taşındı. Solmuş satırlar slider'ın henüz ",
        "ulaşmadığı yıllardır."));
  }

  fleetCoveragePanel() {
    const V = this.V;
    const cv = this.coverage.map((r, i) => [r, i]).sort(([a, ia], [b, ib]) => (b.share - a.share) || ia - ib).map(([r]) => r);
    const pct = (x) => rRound(100 * x);
    const spread = pct(Math.max(...cv.map((r) => r.share))) - pct(Math.min(...cv.map((r) => r.share)));
    const comb = cv.find((r) => r.group === "ct_combustion"), ren = cv.find((r) => r.group === "renewable");
    const combPct = comb ? pct(comb.share) : null, renPct = ren ? pct(ren.share) : null;
    return tagList(
      h("p", { style: "font-size:13px; margin:0 0 12px;" },
        "Bir tesis ancak devreye giriş yılı biliniyorsa bir yıla ",
        "atanabilir. Bu oranlar gruplar arasında ", h("b", spread, " puan"),
        " fark ediyor, ve bu fark eğrilerin ", "karşılaştırılabilirliğini doğrudan sınırlıyor."),
      ...cv.map((r) => h("div", { style: "margin-bottom:11px;" },
        h("div", { style: "display:flex; justify-content:space-between; font-size:13px;" },
          h("span", V.tl_labels[r.group]),
          h("span", { style: "font-weight:600;" }, r.n_dated + " / " + r.n_total + " · %" + rRound(100 * r.share))),
        h("div", { style: "background:var(--panel); height:7px; border-radius:2px; width:100%;" },
          h("div", { style: "background:" + V.tl_colours[r.group] + "; height:7px; border-radius:2px; width:" + rRound(100 * r.share) + "%;" })))),
      h("p", { style: "font-size:12px; color:var(--ink-2); margin-top:14px; border-top:1px solid var(--line); padding-top:10px;" },
        h("b", "Yanma %", combPct, ", yenilenebilir %", renPct, ". "),
        combPct != null && renPct != null && combPct < renPct
          ? "İki eğriyi ham hâlde karşılaştırmak, yanmayı olduğundan küçük ve geçişi olduğundan keskin gösterir. " : null,
        "Kapsama oranı burada gösteriliyor ",
        "ki okuyucu kendi indirimini yapabilsin — dipnot yerine bant, çünkü ",
        "dipnot okunmuyor."));
  }

  // ===========================================================================
  // 6. GRID INTENSITY
  // ===========================================================================

  gridPanel() {
    const g = this.grid.filter((r) => r.year >= 2021);
    const td = "padding:6px; border-bottom:1px solid var(--line);";
    return tagList(
      h("p", "Sanayi tesislerinin ", h("b", "dolaylı"), " emisyonu, tükettikleri ",
        "elektriğin karbon yoğunluğuyla çarpılarak bulunur. O yoğunluk için üç ",
        "bağımsız tahmin var ve aradaki fark başlı başına bir sonuçtur."),
      h("table", { style: "width:100%; margin-top:12px; font-size:13px; border-collapse:collapse;" },
        h("thead", h("tr", ...["Yıl", "Ember", "Climate TRACE", "CT filosu (naif)", "CT kapsaması", "Yenilenebilir"]
          .map((x) => h("th", { style: "text-align:left; padding:6px; border-bottom:2px solid var(--line);" }, x)))),
        h("tbody", ...g.map((r) => h("tr",
          h("td", { style: td }, r.year),
          h("td", { style: td + " font-weight:600;" }, rChr(rRound(r.ember_g_per_kwh))),
          h("td", { style: td + " font-weight:600;" }, rChr(rRound(r.ct_reported_g_per_kwh))),
          h("td", { style: td + " color:var(--ink-3); text-decoration:line-through; text-decoration-thickness:1px;" }, rChr(rRound(r.ct_naive_g_per_kwh))),
          h("td", { style: td }, "%" + rChr(rRound(100 * r.ct_coverage_share))),
          h("td", { style: td }, "%" + rChr(rRound(100 * r.renewable_share))))))),
      h("p", { style: "font-size:12px; color:var(--ink-2); margin-top:6px;" }, "gCO₂/kWh"),
      h("div", { style: "margin-top:16px; padding:10px 14px; background:transparent; border-left:4px solid var(--ink); font-size:13px;" },
        h("b", "Üçüncü sütun neden yanlış? "),
        "Climate TRACE'in Türkiye elektrik kütüğü yalnızca yanma tesislerini ",
        "içeriyor — hidro, rüzgâr, güneş, jeotermal ve nükleer yok. Ulusal ",
        "üretimin yaklaşık yarısını görüyor ve görmediği yarı neredeyse tam ",
        "olarak yenilenebilir olan yarı. Aritmetik doğru, payda eksik. Sütun ",
        "silinmedi çünkü birinin ileride aynı hesabı yapıp doğru sanmasını ",
        "engellemek, hatayı göstermekten geçiyor."),
      h("p", { style: "margin-top:14px; font-size:13px;" },
        h("b", "İlk iki sütun bağımsız yöntemlerden geliyor ve uyuşuyor. "),
        "Hangisinin hesaba gireceği ve kendi tesisini besleyen santrallerin ",
        "nasıl netleştirileceği metodolojik bir karardır; ",
        h("code", "policies/grid_emission_factor.json"), " içinde ",
        h("code", "selection.chosen"), " bilerek boş bırakılmıştır."));
  }

  // ===========================================================================
  // 7. SOURCES TAB
  // ===========================================================================
  // The Shiny tab names Esri as the basemap. This version has no Esri tiles —
  // its ground is drawn from Natural Earth — so that paragraph is replaced by
  // one that says what the ground is (sourcesBasemapNote). Everything else is
  // the app's text, and the test compares it.

  sourcesPanel({ forWeb = true } = {}) {
    const ccBy = h("a", { href: "https://creativecommons.org/licenses/by/4.0/deed.tr", target: "_blank", rel: "noopener" }, "CC BY 4.0");
    const attribution = (title, creator, url, changes, extra) => tagList(
      h("h4", title),
      h("p", creator, " — ", h("a", { href: url, target: "_blank", rel: "noopener" }, url), ". Lisans: ", ccBy, ".", extra),
      h("p", { style: "font-size:12px; color:var(--ink-2);" }, h("b", "Değiştirilmiştir: "), changes));
    const R = this.V.release_by_gas;
    return tagList(
      attribution("Climate TRACE — tesis düzeyinde emisyon tahminleri", "Climate TRACE", "https://climatetrace.org",
        "Türkiye kayıtlarına filtrelendi; aylık değerler yıllığa " +
        "toplandı; sütunlar bu projenin şemasına göre yeniden adlandırıldı; " +
        "Global Energy Monitor kayıtlarıyla birleştirildi; il ve İBBS-2 " +
        "bölgesi koordinatlardan türetildi.",
        tagList(" Sürüm: ", h("code", R.co2), " (sanayi, CO₂) ve ", h("code", R.co2e_100yr), " (enerji, CO₂e). İki gaz ",
          "paketi aynı gün indirildi ama farklı sürümlerdir; rakamlar ",
          "karşılaştırılırken bu ayrım taşınmalıdır.")),
      attribution("Global Energy Monitor — devreye giriş yılları ve filo",
        "Global Energy Monitor (Global Integrated Power Tracker, Global Coal Mine Tracker)", "https://globalenergymonitor.org",
        "Türkiye kayıtlarına filtrelendi; sütunlar yeniden adlandırıldı " +
        "ve bir kısmı alındı; Climate TRACE kayıtlarıyla ad ve koordinat " +
        "yakınlığıyla eşleştirildi; il ve İBBS-2 bölgesi koordinatlardan " +
        "türetildi."),
      attribution("Ember — ulusal üretim ve şebeke yoğunluğu", "Ember (Ember Energy Research CIC)",
        "https://ember-energy.org/data/yearly-electricity-data/",
        "Türkiye'ye ve 2000 sonrasına filtrelendi; yakıt bazlı üretim ve " +
        "enerji sektörü CO₂ yoğunluğu serileriyle sınırlandı; toplamlar " +
        "yakıt satırlarından yeniden hesaplandı; Climate TRACE değerleriyle " +
        "karşılaştırmak için birleştirildi."),
      h("h4", "Natural Earth — idari sınırlar"),
      h("p", "Made with Natural Earth — ", h("a", { href: "https://www.naturalearthdata.com", target: "_blank", rel: "noopener" },
        "https://www.naturalearthdata.com"), ". ", h("b", "Kamu malı"), "."),
      h("p", { style: "font-size:12px; color:var(--ink-2);" }, h("b", "Garanti reddi ve onay yokluğu: "),
        "Kaynak veriler lisanslarının 5. maddesi uyarınca \"olduğu gibi\" ",
        "ve hiçbir garanti olmaksızın sunulur. Climate TRACE, Global Energy ",
        "Monitor ve Ember bu projeyi onaylamamaktadır; böyle bir onay ",
        "ima edilmemelidir."),
      forWeb ? this.sourcesBasemapNote() : null,
      h("p", { style: "font-size:12px; color:var(--ink-2);" }, "Atıf, CC BY 4.0'ın ", h("b", "hukuki koşuludur"),
        "; nezaket değildir. Hiçbir kaynak bu projeyi onaylamamaktadır."),
      h("hr"),
      h("h4", "Kapsam dışı kalanlar"),
      h("ul",
        h("li", h("b", "Gübre: "), "Climate TRACE'te gübre üretimi alt sektörü yoktur. Benzer adlı ",
          h("code", "synthetic-fertilizer-application"), " tarımsal topraklardan salınan N₂O'yu kapsar — farklı bir ",
          "emisyon kaynağıdır ve SKDM'nin düzenlediği şey değildir."),
        h("li", h("b", "Alüminyum PFC: "), "SKDM alüminyumda CO₂ ile birlikte PFC'leri de kapsar. PFC ülke ",
          "paketi yayımlanmadığı için alüminyum maruziyeti eksik tahmin ",
          "edilmektedir. Boşluk doldurulmamış, işaretlenmiştir."),
        h("li", h("b", "Yenilenebilir santraller: "), "Climate TRACE'in elektrik kütüğünde hidro, rüzgâr, güneş, ",
          "jeotermal ve nükleer yoktur. Bu haritadaki enerji varlıkları ",
          "yalnızca yanma tesisleri, kömür ocakları ve petrol-gaz ", "tesisleridir."),
        h("li", h("b", "Elektrik ve hidrojen: "), "SKDM'nin altı mal grubundan ikisi kapsam dışıdır. Elektrik ",
          h("i", "üretim varlıkları"), " kapsamdadır; elektrik ", h("i", "ithal bir SKDM malı"), " olarak kapsam dışıdır.")),
      h("hr"),
      h("h4", "Lisanslar"),
      h("ul", h("li", "Kaynak kod: MIT"), h("li", "Belgeler ve türetilmiş veri: CC BY 4.0"), h("li", "Kaynak veriler kendi lisanslarını korur")),
      h("p", { style: "margin-top:16px; font-size:12px; color:var(--ink-2);" },
        "Tam atıf zinciri, sürüm etiketleri ve SHA-256 özetleri için: ",
        h("code", "data/processed/SOURCES.md"), ", ", h("code", "SOURCES_GEM.md"), ", ", h("code", "SOURCES_EMBER.md")));
  }

  /** What replaces the Shiny tab's Esri paragraph in the web version. */
  sourcesBasemapNote() {
    return tagList(
      h("h4", "Altlık harita"),
      h("p", { style: "font-size:12px; color:var(--ink-2);" },
        "Bu sürümde altlık, Natural Earth il ve ülke sınırlarından çizilir; ",
        "başka bir sunucudan karo yüklenmez. Shiny uygulamasındaki Esri karoları ",
        "burada kullanılmaz."));
  }

  // ===========================================================================
  // 9. DOWNLOAD — the selection as data
  // ===========================================================================

  csvFilename(st, now = new Date()) {
    const p = (n) => String(n).padStart(2, "0");
    return "karbon-atlasi_" + st.year + "_" + now.getFullYear() + p(now.getMonth() + 1) + p(now.getDate()) + ".csv";
  }

  /** The CSV the Shiny download writes, as text (the caller adds the UTF-8 BOM). */
  csv(st, now = new Date()) {
    const V = this.V, d = this.selectedYearData(st), yr = st.year;
    const p = (n) => String(n).padStart(2, "0");
    const stamp = now.getFullYear() + "-" + p(now.getMonth() + 1) + "-" + p(now.getDate()) + " " + p(now.getHours()) + ":" + p(now.getMinutes());
    const notice = [
      "# Türkiye Karbon Atlası — " + yr + (this.yearIsProjected(yr) ? " (KESTİRİM yılı, gözlem değil)" : "") + ". İndirildi: " + stamp,
      "# Emisyonlar modellenmiş tahmindir, doğrulanmış tesis raporu değildir.",
      "# İki gaz tabanı toplanmaz: sanayi = CO2, enerji = CO2e (100 yıl). Bkz. gas_basis.",
      "# Kaynaklar: Climate TRACE (https://climatetrace.org), Global Energy Monitor",
      "# (https://globalenergymonitor.org) — CC BY 4.0, https://creativecommons.org/licenses/by/4.0/",
      "# Değiştirilmiştir: Türkiye'ye filtrelendi, yıllığa toplandı, yeniden adlandırıldı,",
      "# kayıtlar birleştirildi, il ve İBBS-2 koordinatlardan türetildi.",
      "# Kaynaklar bu çalışmayı onaylamaz; veri garanti olmaksızın sunulur (CC BY 4.0 md. 5).",
      "# Okurken: read.csv(dosya, comment.char = \"#\")",
    ];
    // [name, value(row), is character]
    const cols = [
      ["facility_id", (r) => r.facility_id, true], ["facility_name", (r) => r.facility_name_tr, true],
      ["operator", (r) => r.operator_name, true], ["asset_class", (r) => r.asset_class, true],
      ["sector", (r) => r.sector, true], ["sector_tr", (r) => V.sector_labels[r.sector], true],
      ["province", (r) => r.province_name_tr, true], ["nuts2_code", (r) => r.nuts2_code, true],
      ["lat", (r) => r.lat, false], ["lon", (r) => r.lon, false], ["year", () => yr, false],
      ["value_type", (r) => r.value_type, true], ["months_covered", (r) => r.months_covered, false],
      ["gas_basis", (r) => r.gas_basis, true], ["emissions_t", (r) => r.emissions_reported_t, false],
      ["production_activity", (r) => r.production_activity, false], ["emission_intensity", (r) => r.emission_intensity, false],
      ["confidence_emissions", (r) => r.confidence_emissions, true], ["commissioning_year", (r) => r.commissioning_year, false],
      ["process_route", (r) => r.process_route, true], ["liability_class", (r) => r.liability_class, true],
      ["geocode_quality", (r) => r.geocode_quality, true],
      ["source", (r) => "Climate TRACE " + V.release_by_gas[r.gas_basis], true],
    ];
    // A text cell starting with = + @ tab or CR would run as a formula in a
    // spreadsheet; the apostrophe makes it text (server.R section 9).
    const cell = (v, chr) => {
      if (isNA(v)) return "";
      if (!chr) return r15(v);
      let s = String(v);
      if (/^[=+@\t\r]/.test(s)) s = "'" + s;
      return '"' + s.replace(/"/g, '""') + '"';
    };
    const lines = [cols.map(([n]) => '"' + n + '"').join(",")];
    for (const r of d) lines.push(cols.map(([, f, chr]) => cell(f(r), chr)).join(","));
    return notice.join("\n") + "\n" + lines.join("\n") + "\n";
  }
}

/** dplyr::count(): groups in C-locale order, with their sizes. */
function countBy(arr, key) {
  const m = new Map();
  for (const x of arr) m.set(x[key], (m.get(x[key]) || 0) + 1);
  return [...m.entries()].sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0));
}
