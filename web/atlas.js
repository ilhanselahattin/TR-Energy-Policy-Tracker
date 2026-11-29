// =============================================================================
// atlas.js — the web atlas's interface
// -----------------------------------------------------------------------------
// The page around web/atlas-core.js: tabs, filters, the two maps, the two
// charts, the panels. It mirrors app/ui.R — same tabs, same controls in the
// same order, same Turkish labels — and draws what the core returns.
//
// Embedding (any page, no build step, nothing loaded from another server):
//
//   <div data-atlas></div>
//   <script type="module" src="web/atlas.js"></script>
//
// The data is read from ./data/ next to this file; the stylesheet atlas.css is
// added to the page if it is not there already. A link can open a given view,
// as the Shiny app's query string does: ?tab=fleet&year=2025&fleet_year=2010
// &facility=<facility_id>.
//
// THE MAP. Leaflet and Esri's tiles are replaced by an SVG map drawn here, in
// Web Mercator, from Natural Earth outlines (web/data/basemap.json). Its zoom
// levels are Leaflet's (scale = 2^zoom), so the app's thresholds keep their
// meaning: the 4-14 zoom range, quarter-step fitting, and symbols from zoom 8.
//
// Copyright (c) 2026 Selahattin İlhan · MIT License (see LICENSE)
// =============================================================================

import { createAtlas, fmtTr, h, tagList, atlasPanel, foldNote, isNA, raw } from "./atlas-core.js";

const BASE = new URL("./", import.meta.url);
const escAttr = (s) => String(s).replace(/&/g, "&amp;").replace(/"/g, "&quot;").replace(/</g, "&lt;");
const SVGNS = "http://www.w3.org/2000/svg";
const AZ_HAREKET = matchMedia("(prefers-reduced-motion: reduce)").matches;

// =============================================================================
// THE MAP
// =============================================================================

const TILE = 256;
function project(lon, lat) {
  const s = Math.sin((Math.max(-85, Math.min(85, lat)) * Math.PI) / 180);
  return [((lon + 180) / 360) * TILE, (0.5 - Math.log((1 + s) / (1 - s)) / (4 * Math.PI)) * TILE];
}
const svg = (tag, a = {}) => { const e = document.createElementNS(SVGNS, tag); for (const k in a) e.setAttribute(k, a[k]); return e; };

class AtlasMap {
  /**
   * @param el       container (.at-map)
   * @param basemap  web/data/basemap.json
   * @param opt      { bounds, minZoom, maxZoom, snap, iconMinZoom, label, onSelect }
   */
  constructor(el, basemap, opt) {
    this.el = el; this.opt = opt;
    this.layers = [];
    el.tabIndex = 0;
    el.setAttribute("role", "application");
    el.setAttribute("aria-label", opt.label + ". Kaydırmak için ok tuşları, yakınlaştırmak için + ve −.");
    el.setAttribute("aria-roledescription", "harita");

    this.svgEl = svg("svg", { "aria-hidden": "true" });
    this.ground = svg("g");
    this.labels = svg("g");
    this.markGroup = svg("g");
    this.svgEl.append(this.ground, this.labels, this.markGroup);
    el.append(this.svgEl);

    // basemap: neighbours first, then provinces, each one path
    const path = (rings) => rings.map((r) => {
      let d = "";
      for (let i = 0; i < r.length; i += 2) { const [x, y] = project(r[i], r[i + 1]); d += (i ? "L" : "M") + x.toFixed(3) + " " + y.toFixed(3); }
      return d + "Z";
    }).join("");
    for (const n of basemap.neighbours) this.ground.append(svg("path", { d: path(n.rings), class: "komsu", "fill-rule": "evenodd" }));
    for (const p of basemap.provinces) this.ground.append(svg("path", { d: path(p.rings), class: "kara", "fill-rule": "evenodd" }));
    this.provinceLabels = basemap.provinces.map((p) => {
      const t = svg("text", { class: "il-adi" }); t.textContent = p.name;
      this.labels.append(t);
      return { el: t, w: project(p.label[0], p.label[1]) };
    });

    // controls drawn over the map
    const zoom = document.createElement("div");
    zoom.className = "at-zoom";
    zoom.innerHTML = '<button type="button" aria-label="Yakınlaştır">+</button><button type="button" aria-label="Uzaklaştır">−</button><button type="button" aria-label="Türkiye\'nin tamamını göster" title="Türkiye\'nin tamamı">⤢</button>';
    const [zi, zo, zr] = zoom.querySelectorAll("button");
    zi.onclick = () => this.zoomBy(1); zo.onclick = () => this.zoomBy(-1); zr.onclick = () => this.fit(true);
    this.tip = document.createElement("div"); this.tip.className = "at-etiket"; this.tip.hidden = true;
    this.hint = document.createElement("div"); this.hint.className = "at-ipucu";
    this.hint.textContent = /Mac|iPhone|iPad/.test(navigator.platform) ? "Yakınlaştırmak için ⌘ tuşuna basılı tutup kaydırın" : "Yakınlaştırmak için Ctrl tuşuna basılı tutup kaydırın";
    this.popup = document.createElement("div"); this.popup.className = "at-popup"; this.popup.hidden = true;
    this.popup.setAttribute("role", "dialog"); this.popup.setAttribute("aria-label", "Tesis bilgisi");
    const attrib = document.createElement("div"); attrib.className = "at-attrib";
    attrib.textContent = "Altlık: Natural Earth · Veri: Climate TRACE, GEM";
    el.append(zoom, this.tip, this.hint, this.popup, attrib);

    this.view = { k: 1, tx: 0, ty: 0 };
    this.#bindEvents();
    new ResizeObserver(() => { if (!this.fitted || !this.userMoved) this.fit(); else this.#apply(); }).observe(el);
  }

  get zoom() { return Math.log2(this.view.k); }

  /** Leaflet's fitBounds with zoomSnap: the largest snapped zoom that shows the box. */
  fit(animate = false) {
    const W = this.el.clientWidth, H = this.el.clientHeight;
    if (!W || !H) return;
    const b = this.opt.bounds;
    const [x0, y1] = project(b.lng1, b.lat1), [x1, y0] = project(b.lng2, b.lat2);
    let z = Math.log2(Math.min(W / (x1 - x0), H / (y1 - y0)));
    z = Math.floor(z / this.opt.snap) * this.opt.snap;
    z = Math.max(this.opt.minZoom, Math.min(this.opt.maxZoom, z));
    const k = 2 ** z, cx = (x0 + x1) / 2, cy = (y0 + y1) / 2;
    this.fitted = true; this.userMoved = false;
    this.#to({ k, tx: W / 2 - cx * k, ty: H / 2 - cy * k }, animate);
  }

  /** Centre on a point at a zoom (server.R apply_view: setView(..., zoom = 9)). */
  setView(lon, lat, z, animate = true) {
    const W = this.el.clientWidth, H = this.el.clientHeight, k = 2 ** Math.min(this.opt.maxZoom, z);
    const [x, y] = project(lon, lat);
    this.userMoved = true; this.fitted = true;   // the first resize must not refit over it
    this.#to({ k, tx: W / 2 - x * k, ty: H / 2 - y * k }, animate);
  }

  zoomBy(dz, sx = this.el.clientWidth / 2, sy = this.el.clientHeight / 2, animate = true) {
    const z = Math.max(this.opt.minZoom, Math.min(this.opt.maxZoom, this.zoom + dz));
    const k = 2 ** z, f = k / this.view.k;
    this.userMoved = true;
    this.#to({ k, tx: sx - (sx - this.view.tx) * f, ty: sy - (sy - this.view.ty) * f }, animate);
  }

  // Panning is held inside the app's maxBounds (the fit box with 1.5° / 1° slack).
  #clamp(v) {
    const W = this.el.clientWidth, H = this.el.clientHeight, b = this.opt.bounds;
    const [x0, y1] = project(b.lng1 - 1.5, b.lat1 - 1), [x1, y0] = project(b.lng2 + 1.5, b.lat2 + 1);
    const bw = (x1 - x0) * v.k, bh = (y1 - y0) * v.k;
    const tx = bw <= W ? (W - bw) / 2 - x0 * v.k : Math.min(-x0 * v.k, Math.max(W - x1 * v.k, v.tx));
    const ty = bh <= H ? (H - bh) / 2 - y0 * v.k : Math.min(-y0 * v.k, Math.max(H - y1 * v.k, v.ty));
    return { k: v.k, tx, ty };
  }

  #to(v, animate) {
    v = this.#clamp(v);
    cancelAnimationFrame(this.anim);
    if (!animate || AZ_HAREKET) { this.view = v; this.#apply(); return; }
    const a = { ...this.view }, t0 = performance.now(), dur = 260;
    const step = (t) => {
      const p = Math.min(1, (t - t0) / dur), e = 1 - (1 - p) ** 3;
      // zoom interpolates in log space so the motion feels even
      const k = 2 ** (Math.log2(a.k) + (Math.log2(v.k) - Math.log2(a.k)) * e);
      const f = (k - a.k) / ((v.k - a.k) || 1);
      this.view = Math.abs(v.k - a.k) < 1e-9
        ? { k, tx: a.tx + (v.tx - a.tx) * e, ty: a.ty + (v.ty - a.ty) * e }
        : { k, tx: a.tx + (v.tx - a.tx) * f, ty: a.ty + (v.ty - a.ty) * f };
      this.#apply();
      if (p < 1) this.anim = requestAnimationFrame(step);
    };
    this.anim = requestAnimationFrame(step);
  }

  #apply() {
    const { k, tx, ty } = this.view, z = this.zoom;
    this.ground.setAttribute("transform", `translate(${tx},${ty}) scale(${k})`);
    this.markGroup.setAttribute("transform", `translate(${tx},${ty})`);
    const showLabels = z >= 6.5;
    this.labels.style.display = showLabels ? "" : "none";
    if (showLabels) for (const l of this.provinceLabels) { l.el.setAttribute("x", (l.w[0] * k + tx).toFixed(1)); l.el.setAttribute("y", (l.w[1] * k + ty).toFixed(1)); }
    if (k !== this.lastK) { this.lastK = k; for (const L of this.layers) L.position(k); }
    for (const L of this.layers) L.zoomed?.(z);
    if (this.popupAt) this.#placePopup();
  }

  /** A layer is { g, position(k), zoomed?(z) }; markers carry world coordinates. */
  addLayer(layer) {
    this.layers.push(layer);
    this.markGroup.append(layer.g);
    layer.position(this.view.k);
    layer.zoomed?.(this.zoom);
  }
  screenOf(w) { return [w[0] * this.view.k + this.view.tx, w[1] * this.view.k + this.view.ty]; }

  showTip(text, w) {
    if (text == null) { this.tip.hidden = true; return; }
    const [x, y] = this.screenOf(w);
    this.tip.textContent = text; this.tip.hidden = false;
    this.tip.style.left = x + "px"; this.tip.style.top = y + "px";
  }

  /** The popup is the app's popup HTML. It is built by atlas-core from escaped
   *  data (the same escaping the Shiny server applies), never from raw names. */
  openPopup(html, w) {
    this.popup.innerHTML = '<button type="button" class="kapat" aria-label="Kapat">×</button>' + html;
    this.popup.querySelector(".kapat").onclick = () => this.closePopup();
    this.popup.hidden = false; this.popupAt = w; this.#placePopup();
  }
  closePopup() { this.popup.hidden = true; this.popupAt = null; }
  #placePopup() {
    const [x, y] = this.screenOf(this.popupAt), W = this.el.clientWidth, H = this.el.clientHeight;
    const pw = this.popup.offsetWidth, ph = this.popup.offsetHeight;
    let left = x + 14, top = y - ph / 2;
    if (left + pw > W - 8) left = x - pw - 14;
    left = Math.max(8, Math.min(W - pw - 8, left)); top = Math.max(8, Math.min(H - ph - 8, top));
    this.popup.style.left = left + "px"; this.popup.style.top = top + "px";
  }

  #bindEvents() {
    const el = this.el, pts = new Map();
    let start = null, moved = false;
    el.addEventListener("pointerdown", (e) => {
      if (e.target.closest(".at-zoom, .at-popup, .at-legend")) return;
      el.setPointerCapture(e.pointerId);
      pts.set(e.pointerId, [e.offsetX, e.offsetY]);
      start = { v: { ...this.view }, pts: new Map(pts) }; moved = false;
    });
    el.addEventListener("pointermove", (e) => {
      if (!pts.has(e.pointerId)) return;
      pts.set(e.pointerId, [e.offsetX, e.offsetY]);
      const p0 = [...start.pts.values()], p1 = [...pts.values()];
      if (p1.length === 1 && p0.length === 1) {
        const dx = p1[0][0] - p0[0][0], dy = p1[0][1] - p0[0][1];
        if (Math.hypot(dx, dy) > 3) { moved = true; el.classList.add("surukle"); }
        if (moved) { this.userMoved = true; this.view = this.#clamp({ k: start.v.k, tx: start.v.tx + dx, ty: start.v.ty + dy }); this.#apply(); }
      } else if (p1.length >= 2 && p0.length >= 2) {           // pinch
        moved = true; this.userMoved = true;
        const c0 = [(p0[0][0] + p0[1][0]) / 2, (p0[0][1] + p0[1][1]) / 2], c1 = [(p1[0][0] + p1[1][0]) / 2, (p1[0][1] + p1[1][1]) / 2];
        const d0 = Math.hypot(p0[0][0] - p0[1][0], p0[0][1] - p0[1][1]) || 1, d1 = Math.hypot(p1[0][0] - p1[1][0], p1[0][1] - p1[1][1]);
        const z = Math.max(this.opt.minZoom, Math.min(this.opt.maxZoom, Math.log2(start.v.k * d1 / d0))), k = 2 ** z;
        const f = k / start.v.k;
        this.view = this.#clamp({ k, tx: c1[0] - (c0[0] - start.v.tx) * f, ty: c1[1] - (c0[1] - start.v.ty) * f });
        this.#apply();
      }
    });
    const end = (e) => {
      if (!pts.has(e.pointerId)) return;
      pts.delete(e.pointerId); el.classList.remove("surukle");
      start = { v: { ...this.view }, pts: new Map(pts) };
      if (!moved && pts.size === 0 && e.type === "pointerup") {
        const hit = document.elementFromPoint(e.clientX, e.clientY);
        const m = hit && hit.closest("[data-i]");
        if (m && el.contains(m)) this.onHit?.(m); else { this.closePopup(); }
      }
    };
    el.addEventListener("pointerup", end); el.addEventListener("pointercancel", end);
    el.addEventListener("dblclick", (e) => { e.preventDefault(); this.zoomBy(e.shiftKey ? -1 : 1, e.offsetX, e.offsetY); });
    let hintT;
    el.addEventListener("wheel", (e) => {
      if (!(e.ctrlKey || e.metaKey)) {
        this.hint.classList.add("gor"); clearTimeout(hintT);
        hintT = setTimeout(() => this.hint.classList.remove("gor"), 1400);
        return;                                   // the page scrolls as usual
      }
      e.preventDefault();
      const r = el.getBoundingClientRect();
      this.zoomBy(-e.deltaY * (e.deltaMode ? 0.05 : 0.0025), e.clientX - r.left, e.clientY - r.top, false);
    }, { passive: false });
    el.addEventListener("pointerover", (e) => { const m = e.target.closest?.("[data-i]"); if (m) this.onHover?.(m); });
    el.addEventListener("pointerout", (e) => { if (e.target.closest?.("[data-i]")) this.showTip(null); });
    el.addEventListener("keydown", (e) => {
      const step = 80, map = { ArrowLeft: [step, 0], ArrowRight: [-step, 0], ArrowUp: [0, step], ArrowDown: [0, -step] };
      if (map[e.key]) {
        e.preventDefault(); this.userMoved = true;
        this.#to({ k: this.view.k, tx: this.view.tx + map[e.key][0], ty: this.view.ty + map[e.key][1] }, true);
      } else if (e.key === "+" || e.key === "=") { e.preventDefault(); this.zoomBy(1); }
      else if (e.key === "-" || e.key === "_") { e.preventDefault(); this.zoomBy(-1); }
      else if (e.key === "Escape") this.closePopup();
    });
  }
}

/** Circles in screen units at world positions — Leaflet's circle markers.
 *  `m` is a marker set from atlas-core (one array per argument). */
function circleLayer(m, { cls = "nokta", ids } = {}) {
  const g = svg("g");
  const n = m.lng.length, at = (v, i) => (Array.isArray(v) ? v[i] : v);
  const items = [];
  for (let i = 0; i < n; i++) {
    const r = at(m.radius, i);
    if (isNA(r)) continue;                       // Leaflet drops a circle with no radius
    const c = svg("circle", {
      r, class: cls, "data-i": i,
      fill: at(m.fill, i) === false ? "none" : at(m.fillColor, i) ?? "none",
      "fill-opacity": at(m.fillOpacity, i) ?? 0.2,
      stroke: at(m.color, i), "stroke-width": at(m.weight, i), "stroke-opacity": at(m.opacity, i) ?? 0.5,
    });
    const da = at(m.dashArray, i); if (da) c.setAttribute("stroke-dasharray", da.replace(",", " "));
    if (ids) c.dataset.id = ids[i];
    g.append(c);
    items.push({ c, w: project(m.lng[i], m.lat[i]) });
  }
  return { g, items, position(k) { for (const it of items) { it.c.setAttribute("cx", (it.w[0] * k).toFixed(2)); it.c.setAttribute("cy", (it.w[1] * k).toFixed(2)); } } };
}

// =============================================================================
// CHARTS — the two base-graphics plots, as SVG
// =============================================================================

/** R's pretty(): about five round breaks covering [lo, hi]. */
function pretty(lo, hi, n = 5) {
  if (hi <= lo) hi = lo + 1;
  const raw0 = (hi - lo) / n, p = 10 ** Math.floor(Math.log10(raw0)), m = raw0 / p;
  const step = (m < 1.5 ? 1 : m < 3 ? 2 : m < 7 ? 5 : 10) * p;
  const out = [];
  for (let v = Math.floor(lo / step) * step; v <= hi + step * 1e-9; v += step) out.push(Number(v.toFixed(10)));
  return out;
}

function chartFrame(el, W, H) {
  el.innerHTML = "";
  el.setAttribute("viewBox", `0 0 ${W} ${H}`);
  return el;
}

/** server.R output$trend_plot: industrial CO₂ left, energy CO₂e right, never one axis. */
function drawTrend(el, series, year, V) {
  const W = Math.max(280, el.clientWidth || 360), H = 220, M = { l: 46, r: 46, t: 12, b: 26 };
  chartFrame(el, W, H);
  if (!series || !series.length) {
    const t = svg("text", { x: W / 2, y: H / 2, "text-anchor": "middle" }); t.textContent = "Seçili tesis yok"; el.append(t); return;
  }
  const yrs = [...new Set(series.map((r) => r.year))].sort((a, b) => a - b);
  const X = (y) => M.l + ((y - yrs[0]) / Math.max(1, yrs[yrs.length - 1] - yrs[0])) * (W - M.l - M.r);
  el.append(svg("line", { x1: M.l, x2: W - M.r, y1: H - M.b, y2: H - M.b, class: "eksen" }));
  for (const y of yrs) { const t = svg("text", { x: X(y), y: H - 8, "text-anchor": "middle" }); t.textContent = y; el.append(t); }
  let first = true;
  for (const basis of ["co2", "co2e_100yr"]) {
    const d = series.filter((r) => r.gas_basis === basis).sort((a, b) => a.year - b.year);
    if (!d.length) continue;
    const col = V.gas_colours[basis], side = first ? "l" : "r";
    const top = Math.max(...d.map((r) => r.mt)) * 1.15 || 1;
    const Y = (v) => H - M.b - (v / top) * (H - M.t - M.b);
    const ticks = pretty(0, top).filter((v) => v <= top);
    const dec = ticks.every((v) => v === Math.round(v)) ? 0 : 2;
    for (const v of ticks) {
      if (first) el.append(svg("line", { x1: M.l, x2: W - M.r, y1: Y(v), y2: Y(v), class: "izgara" }));
      const t = svg("text", { x: side === "l" ? M.l - 6 : W - M.r + 6, y: Y(v) + 4, "text-anchor": side === "l" ? "end" : "start", fill: col, style: `fill:${col}` });
      t.textContent = fmtTr(v, dec); el.append(t);
    }
    const lab = svg("text", { x: side === "l" ? 10 : W - 10, y: H / 2, "text-anchor": "middle", style: `fill:${col}`,
                              transform: `rotate(${side === "l" ? -90 : 90} ${side === "l" ? 10 : W - 10} ${H / 2})` });
    lab.textContent = basis === "co2" ? "CO₂ (Mt)" : "CO₂e (Mt)"; el.append(lab);
    const obs = d.filter((r) => r.value_type === "observed"), proj = d.filter((r) => r.value_type === "projected");
    const line = (pts, dash, w) => pts.length > 1 && el.append(svg("polyline", {
      points: pts.map((r) => X(r.year) + "," + Y(r.mt)).join(" "), fill: "none", stroke: col, "stroke-width": w, ...(dash ? { "stroke-dasharray": "5 4" } : {}) }));
    line(obs, false, 2.4);
    if (proj.length) line([...(obs.length ? [obs[obs.length - 1]] : []), ...proj], true, 2);
    for (const r of obs) el.append(svg("circle", { cx: X(r.year), cy: Y(r.mt), r: 3.4, fill: col }));
    for (const r of proj) el.append(svg("circle", { cx: X(r.year), cy: Y(r.mt), r: 3.4, style: "fill:var(--atlas-surface)", stroke: col, "stroke-width": 1.8 }));
    for (const r of d) if (!isNA(r.months) && r.months < 12) {
      const t = svg("text", { x: X(r.year), y: Y(r.mt) - 8, "text-anchor": "middle", style: "fill:#FF9F1C;font-weight:700" });
      t.textContent = r.months + "a"; el.append(t);
    }
    first = false;
  }
  el.append(svg("line", { x1: X(year), x2: X(year), y1: M.t, y2: H - M.b, style: "stroke:var(--atlas-ink-3)", "stroke-dasharray": "2 3", "stroke-width": 1.5 }));
}

/** server.R output$fleet_plot: GW left (thick), plant counts right (thin dashed). */
function drawFleet(el, A, st) {
  const V = A.V, tl = A.timeline, W = Math.max(300, el.clientWidth || 420), H = 300, M = { l: 48, r: 52, t: 14, b: 26 };
  chartFrame(el, W, H);
  const yrs = [...new Set(tl.map((r) => r.year))].sort((a, b) => a - b);
  const X = (y) => M.l + ((y - yrs[0]) / (yrs[yrs.length - 1] - yrs[0])) * (W - M.l - M.r);
  const cum = st.fleet_chart_mode === "cum", mwCol = cum ? "cum_mw" : "added_mw", nCol = cum ? "cum_n" : "added_n";
  const mwRows = tl.filter((r) => V.tl_has_mw.includes(r.group));
  const ymax = Math.max(...mwRows.map((r) => r[mwCol]).filter((v) => !isNA(v)), ...tl.map((r) => (isNA(r.ember_total_gw) ? -Infinity : r.ember_total_gw * 1000)));
  const Y = (v) => H - M.b - (v / (ymax * 1.08)) * (H - M.t - M.b);
  el.append(svg("line", { x1: M.l, x2: W - M.r, y1: H - M.b, y2: H - M.b, class: "eksen" }));
  for (let y = yrs[0]; y <= yrs[yrs.length - 1]; y += 4) { const t = svg("text", { x: X(y), y: H - 8, "text-anchor": "middle" }); t.textContent = y; el.append(t); }
  for (const v of pretty(0, ymax)) {
    el.append(svg("line", { x1: M.l, x2: W - M.r, y1: Y(v), y2: Y(v), class: "izgara" }));
    const t = svg("text", { x: M.l - 6, y: Y(v) + 4, "text-anchor": "end" }); t.textContent = fmtTr(v / 1000); el.append(t);
  }
  const yl = svg("text", { x: 11, y: H / 2, "text-anchor": "middle", transform: `rotate(-90 11 ${H / 2})` });
  yl.textContent = cum ? "Kümülatif GW" : "Yıllık eklenen GW"; el.append(yl);
  if (cum) {
    const e = [...new Map(tl.filter((r) => !isNA(r.ember_total_gw)).map((r) => [r.year, r.ember_total_gw])).entries()].sort((a, b) => a[0] - b[0]);
    if (e.length) {
      el.append(svg("polyline", { points: e.map(([y, g]) => X(y) + "," + Y(g * 1000)).join(" "), fill: "none", stroke: "#8B99A3", "stroke-width": 2, "stroke-dasharray": "2 3" }));
      const t = svg("text", { x: X(e[e.length - 1][0]) - 4, y: Y(Math.max(...e.map((x) => x[1])) * 1000) - 6, "text-anchor": "end", style: "fill:#8B99A3;font-style:italic" });
      t.textContent = "Ember kurulu güç"; el.append(t);
    }
  }
  for (const g of V.tl_has_mw) {
    const d = tl.filter((r) => r.group === g).sort((a, b) => a.year - b.year);
    el.append(svg("polyline", { points: d.map((r) => X(r.year) + "," + Y(r[mwCol])).join(" "), fill: "none", stroke: V.tl_colours[g], "stroke-width": 2.6 }));
  }
  const nmax = Math.max(...tl.map((r) => r[nCol]).filter((v) => !isNA(v))) * 1.08;
  const Yn = (v) => H - M.b - (v / nmax) * (H - M.t - M.b);
  for (const v of pretty(0, nmax).filter((v) => v <= nmax)) {
    const t = svg("text", { x: W - M.r + 6, y: Yn(v) + 4, "text-anchor": "start" }); t.textContent = fmtTr(v); el.append(t);
  }
  const yr = svg("text", { x: W - 10, y: H / 2, "text-anchor": "middle", transform: `rotate(90 ${W - 10} ${H / 2})` });
  yr.textContent = cum ? "Kümülatif tesis sayısı" : "Yıllık eklenen tesis"; el.append(yr);
  for (const g of Object.keys(V.tl_labels)) {
    const d = tl.filter((r) => r.group === g).sort((a, b) => a.year - b.year);
    el.append(svg("polyline", { points: d.map((r) => X(r.year) + "," + Yn(r[nCol])).join(" "), fill: "none", stroke: V.tl_colours[g], "stroke-width": 1.4, "stroke-dasharray": "5 4" }));
  }
  if (st.show_policy) {
    for (const e of A.policyEvents.filter((e) => e.x >= yrs[0] && e.x <= yrs[yrs.length - 1])) {
      const col = V.policy_category_colours[e.category];
      el.append(svg("line", { x1: X(e.x), x2: X(e.x), y1: M.t, y2: H - M.b, stroke: col, "stroke-opacity": 0.67, "stroke-width": 1.6,
                              ...(e.value_type === "scheduled" ? { "stroke-dasharray": "2 3" } : {}) }));
      el.append(svg("path", { d: `M${X(e.x) - 4} ${M.t} L${X(e.x) + 4} ${M.t} L${X(e.x)} ${M.t + 6} Z`, fill: col }));
    }
  }
  el.append(svg("line", { x1: X(st.fleet_year), x2: X(st.fleet_year), y1: M.t, y2: H - M.b, style: "stroke:var(--atlas-ink-3)", "stroke-dasharray": "2 3", "stroke-width": 1.5 }));
}

// =============================================================================
// THE PAGE
// =============================================================================

// ui.R's ownership choices (written there, not in global.R).
const OWNERSHIP_CHOICES = [
  ["Tümü", "all"], ["AB27 merkezli sahibi olanlar", "eu"], ["AB27 — zinciri kesin olanlar", "eu_certain"],
  ["Yabancı sahibi olanlar", "foreign"], ["Yabancı — zinciri kesin", "foreign_certain"], ["Sahiplik kaydı olmayanlar", "unknown"],
];

async function mount(root) {
  root.classList.add("atlas");
  root.innerHTML = '<p class="at-yukleniyor" role="status">Atlas yükleniyor…</p>';
  if (!document.querySelector('link[data-atlas-css]')) {
    const l = document.createElement("link");
    l.rel = "stylesheet"; l.href = new URL("atlas.css", BASE).href; l.dataset.atlasCss = "";
    document.head.append(l);
  }
  const load = async (n) => { const r = await fetch(new URL("data/" + n, BASE)); if (!r.ok) throw new Error(n); return r.json(); };
  let A, basemap;
  try { [A, basemap] = await Promise.all([createAtlas(load), load("basemap.json")]); }
  catch (e) { root.innerHTML = '<p class="at-yukleniyor" role="alert">Atlas verisi yüklenemedi.</p>'; throw e; }
  const V = A.V;
  const st = A.defaults();

  // --- a link can open a given view (server.R section 8) ---------------------------
  const q = new URLSearchParams(location.search);
  if (["map", "fleet", "grid", "sources"].includes(q.get("tab"))) st.tab = q.get("tab");
  if (V.panel_years.includes(+q.get("year"))) st.year = +q.get("year");
  if (V.timeline_years.includes(+q.get("fleet_year"))) st.fleet_year = +q.get("fleet_year");
  const linked = A.byId.has(q.get("facility")) ? q.get("facility") : null;
  if (linked) { st.selected = linked; st.tab = "map"; }

  // --- skeleton ---------------------------------------------------------------------
  const TABS = [["map", "Tesis Haritası", "2021–26"], ["fleet", "Filo Gelişimi", "2000–26"], ["grid", "Şebeke Yoğunluğu"], ["sources", "Veri Kaynakları"]];
  root.innerHTML = "";
  const tabs = document.createElement("div");
  tabs.className = "at-tabs"; tabs.setAttribute("role", "tablist"); tabs.setAttribute("aria-label", "Atlas görünümleri");
  const panes = {};
  for (const [id, label, sub] of TABS) {
    const b = document.createElement("button");
    b.type = "button"; b.className = "at-tab"; b.id = "at-tab-" + id; b.setAttribute("role", "tab");
    b.setAttribute("aria-controls", "at-pane-" + id);
    b.innerHTML = label + (sub ? ` <small>${sub}</small>` : "");
    b.onclick = () => { st.tab = id; showTab(); };
    tabs.append(b);
    const p = document.createElement("div");
    p.id = "at-pane-" + id; p.setAttribute("role", "tabpanel"); p.setAttribute("aria-labelledby", b.id);
    panes[id] = p;
  }
  tabs.addEventListener("keydown", (e) => {
    const i = TABS.findIndex(([id]) => id === st.tab), d = e.key === "ArrowRight" ? 1 : e.key === "ArrowLeft" ? -1 : 0;
    if (!d) return;
    e.preventDefault(); st.tab = TABS[(i + d + TABS.length) % TABS.length][0]; showTab(); tabs.querySelector('[aria-selected="true"]').focus();
  });
  root.append(tabs, ...Object.values(panes));

  // ============================ MAP TAB ============================
  const P = panes.map;
  P.innerHTML = tagList(
    foldNote(tagList(h("b", "Bu veriler modellenmiş tahmindir."), " Ölçüm değildir."),
      "Tesis düzeyinde doğrulanmış sera gazı raporları Türkiye'de kamuya ",
      "açık değildir. Konumlar ve tesis bilgileri Climate TRACE ", "kestirimlerine dayanır."),
    foldNote(tagList(h("b", "İki popülasyon, iki gaz tabanı."), " Bu iki taban toplanmaz."),
      "Sanayi tesisleri CO₂ cinsinden (SKDM bir CO₂ aracıdır); enerji ",
      "varlıkları CO₂e cinsinden, çünkü kömür ocaklarının ayak izinin ", "yalnızca %18'i CO₂'dir.")).toString() + `
    <div class="at-bar">
      <div class="at-year">
        <label class="at-label" for="at-yil" style="margin:0">Yıl</label>
        <output data-yil-goster></output>
        <input type="range" id="at-yil" min="${Math.min(...V.panel_years)}" max="${Math.max(...V.panel_years)}" step="1">
        <button type="button" class="at-btn" data-oynat aria-pressed="false">▶ Oynat</button>
      </div>
      <div data-out="year_status"></div>
    </div>
    <div data-out="year_warning"></div>
    <details class="at-filters">
      <summary>Filtreler <span class="at-sayac" data-filtre-ozet></span></summary>
      <div class="at-filter-grid">
        <fieldset><legend>Varlık sınıfı</legend><div data-f="asset_classes"></div>
          <label class="at-label" for="at-ara" style="display:block;margin-top:.9rem">Tesis ara</label>
          <input type="search" id="at-ara" list="at-ara-liste" placeholder="Tesis adı" autocomplete="off">
          <datalist id="at-ara-liste"></datalist>
        </fieldset>
        <fieldset><legend>Sektör</legend><div data-f="sectors"></div></fieldset>
        <fieldset><legend>İl</legend>
          <input type="search" data-il-ara placeholder="İl ara (boşsa tüm iller)" aria-label="İl ara">
          <div class="at-province-list" data-f="provinces"></div>
        </fieldset>
        <fieldset>
          <label class="at-label" for="at-sahip">Sahiplik</label>
          <select id="at-sahip" data-f="ownership_filter">${OWNERSHIP_CHOICES.map(([l, v]) => `<option value="${v}">${l}</option>`).join("")}</select>
          <label class="at-label" for="at-rota" style="display:block;margin-top:.8rem">Proses rotası</label>
          <select id="at-rota" data-f="route_filter">${V.route_choices.map((c) => `<option value="${c.value}">${h("span", c.label).toString().replace(/<\/?span>/g, "")}</option>`).join("")}</select>
          <div style="margin-top:.9rem">
            <label class="at-check"><input type="checkbox" data-f="show_fleet"> Yenilenebilir filoyu göster (GEM, emisyon dışı)</label>
            <label class="at-check"><input type="checkbox" data-f="flag_uncertain"> Konum ataması belirsiz olanları vurgula</label>
            <label class="at-check"><input type="checkbox" data-f="only_captive"> Yalnızca kendi tesisini besleyen santraller</label>
          </div>
        </fieldset>
      </div>
      <div class="at-filter-actions">
        <button type="button" class="at-btn" data-sifirla>Filtreleri sıfırla</button>
        <button type="button" class="at-btn birincil" data-csv>Seçili veriyi indir (CSV)</button>
      </div>
    </details>
    <div data-out="status_strip"></div>
    <div class="at-cols">
      <div class="at-sticky">
        <section class="pnl"><div class="pnl-head"><span class="pnl-label" data-out="map_title"></span><span class="pnl-rule"></span><span class="pnl-num">01</span></div>
          <div class="at-map" data-map="facilities"><div class="map-tag tr" data-out="map_tag_year"></div><div class="map-tag bl" data-out="map_tag_n"></div></div>
        </section>
      </div>
      <div>
        ${atlasPanel({ label: "Seçili Tesis", num: "02", tone: "live" }, raw('<div data-out="facility_detail" aria-live="polite"></div>'))}
        ${atlasPanel({ label: "Emisyon Serisi", num: "03" }, raw('<svg class="at-chart" data-chart="trend" role="img" aria-label="Seçili tesislerin yıllık emisyon serisi"></svg><div data-out="trend_note"></div>'))}
        ${atlasPanel({ label: "Sahiplik — Karbon Kimin Elinde", num: "04", fold: true }, raw('<div data-out="ownership_panel"></div>'))}
        ${atlasPanel({ label: "Konum Ataması Güvenilirliği", num: "05", fold: true }, raw('<div data-out="geocode_summary"></div>'))}
        ${atlasPanel({ label: "Devreye Giriş Yılı Kapsaması", num: "06", fold: true }, raw('<div data-out="commissioning_summary"></div>'))}
        ${atlasPanel({ label: "Yenilenebilir Filo — Bağlam", num: "07", fold: true }, raw('<div data-out="fleet_summary"></div>'))}
      </div>
    </div>`;
  const $ = (sel, el = root) => el.querySelector(sel);

  // filter controls, built from the vocabulary (counts and order as in global.R)
  const fAsset = $('[data-f="asset_classes"]', P);
  fAsset.innerHTML = Object.entries(V.asset_class_labels).map(([v, l]) =>
    `<label class="at-check"><input type="checkbox" value="${v}"> ${l}</label>`).join("");
  $('[data-f="sectors"]', P).innerHTML = V.sector_choices.map((g) =>
    `<div class="at-group-title">${g.group}</div>` + g.options.map((o) =>
      `<label class="at-check"><input type="checkbox" value="${o.value}"> ${o.label}</label>`).join("")).join("") +
    '<div style="margin-top:.4rem;display:flex;gap:.4rem"><button type="button" class="at-btn" data-sektor="hepsi">Tümü</button><button type="button" class="at-btn" data-sektor="hicbiri">Hiçbiri</button></div>';
  $('[data-f="provinces"]', P).innerHTML = V.province_choices.map((o) =>
    `<label class="at-check" data-il="${o.value.toLocaleLowerCase("tr")}"><input type="checkbox" value="${o.value}"> ${o.label}</label>`).join("");
  $("#at-ara-liste", P).innerHTML = A.facilities.map((f) => `<option value="${escAttr(f.facility_name_tr)}"></option>`).join("");

  const yearIn = $("#at-yil", P);
  const readFilters = () => {
    st.asset_classes = [...fAsset.querySelectorAll("input:checked")].map((i) => i.value);
    st.sectors = [...$('[data-f="sectors"]', P).querySelectorAll("input:checked")].map((i) => i.value);
    st.provinces = [...$('[data-f="provinces"]', P).querySelectorAll("input:checked")].map((i) => i.value);
    st.ownership_filter = $('[data-f="ownership_filter"]', P).value;
    st.route_filter = $('[data-f="route_filter"]', P).value;
    for (const k of ["show_fleet", "flag_uncertain", "only_captive"]) st[k] = $(`[data-f="${k}"]`, P).checked;
  };
  const writeFilters = () => {
    for (const i of fAsset.querySelectorAll("input")) i.checked = st.asset_classes.includes(i.value);
    for (const i of $('[data-f="sectors"]', P).querySelectorAll("input")) i.checked = st.sectors.includes(i.value);
    for (const i of $('[data-f="provinces"]', P).querySelectorAll("input")) i.checked = st.provinces.includes(i.value);
    $('[data-f="ownership_filter"]', P).value = st.ownership_filter;
    $('[data-f="route_filter"]', P).value = st.route_filter;
    for (const k of ["show_fleet", "flag_uncertain", "only_captive"]) $(`[data-f="${k}"]`, P).checked = st[k];
    yearIn.value = st.year;
  };
  writeFilters();
  P.querySelector(".at-filters").addEventListener("change", (e) => { if (e.target.matches("input[type=checkbox], select")) { readFilters(); renderMap(); } });
  P.querySelectorAll("[data-sektor]").forEach((b) => b.onclick = () => {
    st.sectors = b.dataset.sektor === "hepsi" ? [...V.all_sectors] : []; writeFilters(); renderMap();
  });
  $("[data-il-ara]", P).addEventListener("input", (e) => {
    const q = e.target.value.trim().toLocaleLowerCase("tr");
    for (const l of $('[data-f="provinces"]', P).children) l.hidden = q && !l.dataset.il.includes(q);
  });
  $("[data-sifirla]", P).onclick = () => {
    const d = A.defaults();
    Object.assign(st, { asset_classes: d.asset_classes, sectors: d.sectors, provinces: [], only_captive: false,
                        ownership_filter: "all", route_filter: "all", show_fleet: false, flag_uncertain: false });
    writeFilters(); renderMap();
  };
  $("#at-ara", P).addEventListener("change", (e) => {
    const f = A.facilities.find((x) => x.facility_name_tr === e.target.value);
    if (f) { selectFacility(f.facility_id, true); e.target.value = ""; }
  });
  $("[data-csv]", P).onclick = () => {
    const blob = new Blob(["﻿" + A.csv(st)], { type: "text/csv;charset=utf-8" });
    const a = document.createElement("a");
    a.href = URL.createObjectURL(blob); a.download = A.csvFilename(st);
    document.body.append(a); a.click(); a.remove(); setTimeout(() => URL.revokeObjectURL(a.href), 1000);
  };

  // year slider and its animation (ui.R: animate, 1400 ms)
  const player = (btn, years, get, set, ms) => {
    let t = null;
    const stop = () => { clearInterval(t); t = null; btn.textContent = "▶ Oynat"; btn.setAttribute("aria-pressed", "false"); };
    btn.onclick = () => {
      if (t) return stop();
      let i = years.indexOf(get()); if (i >= years.length - 1) i = -1;
      btn.textContent = "❚❚ Durdur"; btn.setAttribute("aria-pressed", "true");
      const stepFn = () => { i += 1; set(years[i]); if (i >= years.length - 1) stop(); };
      stepFn(); t = setInterval(stepFn, ms);
    };
    return stop;
  };
  const stopMapPlay = player($("[data-oynat]", P), V.panel_years, () => st.year, (y) => { st.year = y; yearIn.value = y; renderMap(); }, 1400);
  yearIn.addEventListener("input", () => { stopMapPlay(); st.year = +yearIn.value; renderMap(); });

  // the facility map
  const fmapEl = $('[data-map="facilities"]', P);
  const fmap = new AtlasMap(fmapEl, basemap, {
    bounds: V.map_bounds, minZoom: V.map_min_zoom, maxZoom: V.map_max_zoom, snap: V.map_zoom_snap,
    label: "Tesis haritası",
  });
  const counts = Object.fromEntries(V.sector_choices.flatMap((g) => g.options.map((o) => [o.value, (o.label.match(/\((\d+)\)$/) || [])[1]])));
  const legend = document.createElement("details");
  legend.className = "at-legend"; legend.open = !matchMedia("(max-width: 767.98px)").matches;
  legend.innerHTML = "<summary>Sektör</summary>" + Object.keys(V.sector_icons).map((s) =>
    `<div class="at-legend-row"><img src="${new URL(V.sector_icons[s], BASE).href}" alt=""> ${V.sector_labels[s]} <span class="at-legend-n">(${counts[s] ?? 0})</span></div>`).join("") +
    '<div class="at-legend-note">Uzakta nokta, yakında sembol. Büyüklük emisyonla orantılı.</div>';
  fmapEl.append(legend);

  let layerSet = [];
  const markerInfo = new Map();          // "dot|i" / "ico|i" / "ren|i" -> {id, label, popup, w}
  fmap.onHover = (m) => { const info = markerInfo.get(m.dataset.key); if (info) fmap.showTip(info.label, info.w); };
  fmap.onHit = (m) => {
    const info = markerInfo.get(m.dataset.key); if (!info) return;
    fmap.showTip(null);
    fmap.openPopup(info.popup, info.w);
    if (info.id) selectFacility(info.id, false);
  };

  function drawFacilityLayers() {
    for (const L of layerSet) { L.g.remove(); fmap.layers.splice(fmap.layers.indexOf(L), 1); }
    layerSet = []; markerInfo.clear();
    const ren = A.renewableMarkers(st);
    if (ren) {
      const L = circleLayer(ren);
      L.items.forEach((it, j) => { const i = +it.c.dataset.i; it.c.dataset.key = "ren|" + i; markerInfo.set("ren|" + i, { id: null, label: ren.label[i], popup: ren.popup[i], w: it.w }); });
      layerSet.push(L);
    }
    const m = A.markers(st);
    if (m.facilities) {
      const d = m.facilities, ids = m.facility_icons.layerId;
      const dots = circleLayer(d);
      dots.items.forEach((it) => { const i = +it.c.dataset.i; it.c.dataset.key = "dot|" + i; markerInfo.set("dot|" + i, { id: ids[i], label: d.label[i], popup: d.popup[i], w: it.w }); });
      dots.zoomed = (z) => { dots.g.style.display = z < V.icon_min_zoom ? "" : "none"; };
      layerSet.push(dots);
      // symbols, from zoom 8: anchored with the app's sideways fan-out
      const ic = m.facility_icons, g = svg("g"), items = [];
      for (let i = 0; i < ic.layerId.length; i++) {
        const w = ic.iconWidth[i];
        const im = svg("image", { href: new URL(ic.iconUrl[i], BASE).href, width: w, height: w, class: ic.className[i].trim().replace(/\s+/g, " "), "data-i": i });
        im.dataset.key = "ico|" + i;
        g.append(im);
        const it = { im, w: project(ic.lng[i], ic.lat[i]), ax: ic.iconAnchorX[i], ay: ic.iconAnchorY[i] };
        items.push(it);
        markerInfo.set("ico|" + i, { id: ic.layerId[i], label: ic.label[i], popup: ic.popup[i], w: it.w });
      }
      layerSet.push({ g, items, position(k) { for (const it of items) { it.im.setAttribute("x", (it.w[0] * k - it.ax).toFixed(2)); it.im.setAttribute("y", (it.w[1] * k - it.ay).toFixed(2)); } },
                      zoomed: (z) => { g.style.display = z >= V.icon_min_zoom ? "" : "none"; } });
    }
    const ring = A.selectionRing(st);
    if (ring) {
      const L = circleLayer({ ...ring, lng: [ring.lng], lat: [ring.lat] }, { cls: "halka" });
      L.g.style.pointerEvents = "none";
      layerSet.push(L);
    }
    for (const L of layerSet) fmap.addLayer(L);
  }

  function selectFacility(id, fly) {
    if (!A.selectedFacilities(st).some((f) => f.facility_id === id)) {
      // server.R apply_view: open the filters up first, or the selection is dropped at once
      const d = A.defaults();
      Object.assign(st, { asset_classes: d.asset_classes, sectors: d.sectors, provinces: [], ownership_filter: "all", route_filter: "all", only_captive: false });
      writeFilters();
    }
    st.selected = id;
    renderMap();
    if (fly) { const f = A.byId.get(id); fmap.setView(f.lon, f.lat, 9); }
  }

  const out = (name, html, pane = P) => { const el = pane.querySelector(`[data-out="${name}"]`); if (el) el.innerHTML = html == null ? "" : String(html); };
  let trendEl = $('[data-chart="trend"]', P);
  function renderMap() {
    if (st.selected != null && A.validSelection(st) == null) { st.selected = null; fmap.closePopup(); }
    $("[data-yil-goster]", P).textContent = st.year;
    yearIn.setAttribute("aria-valuetext", st.year + (A.yearIsProjected(st.year) ? ", kestirim" : ""));
    out("year_status", A.yearStatus(st)); out("year_warning", A.yearWarning(st));
    out("status_strip", A.statusStrip(st)); out("map_title", A.mapTitle(st));
    out("map_tag_year", A.mapTagYear(st)); out("map_tag_n", A.mapTagN(st));
    out("facility_detail", A.facilityDetail(st)); out("trend_note", A.trendNote(st));
    keepOpen(() => {
      out("ownership_panel", A.ownershipPanel(st)); out("geocode_summary", A.geocodeSummary(st));
      out("commissioning_summary", A.commissioningSummary(st)); out("fleet_summary", A.fleetSummary());
    });
    const nf = (st.provinces.length ? 1 : 0) + (st.asset_classes.length < 2 ? 1 : 0) + (st.sectors.length < V.all_sectors.length ? 1 : 0) +
      (st.ownership_filter !== "all") + (st.route_filter !== "all") + st.only_captive + st.show_fleet + st.flag_uncertain;
    $("[data-filtre-ozet]", P).textContent = nf ? `· ${nf} etkin` : "";
    drawFacilityLayers();
    drawTrend(trendEl, A.trendSeries(st), st.year, V);
  }
  const keepOpen = (fn) => fn();   // panels keep their open/closed state: only their bodies are replaced

  // ============================ FLEET TAB ============================
  const F = panes.fleet;
  const tlYears = V.timeline_years;
  F.innerHTML = foldNote(tagList(h("b", "Bu eğri kümülatif devreye alıştır,"), " çalışan filo değildir."),
      "Global Energy Monitor 4.174 Türkiye kaydının yalnızca ikisinde ",
      "kapanış yılı veriyor, dolayısıyla 2015'te kapanmış bir santral bu ",
      "eğride sonsuza kadar durur. Ember'in gerçek kurulu gücü referans ", "çizgisi olarak yanında duruyor: ",
      h("b", "aradaki fark, eksik kapsama eksi modellenmemiş emekliliktir"),
      " ve ikisi ters yönde çalıştığı için birine atfedilemez.").toString() +
    atlasPanel({ label: "Yıl", num: "01" }, raw(`<div class="at-year"><output data-fyil-goster></output>
      <input type="range" id="at-fyil" min="${Math.min(...tlYears)}" max="${Math.max(...tlYears)}" step="1" aria-label="Filo yılı">
      <button type="button" class="at-btn" data-foynat aria-pressed="false">▶ Oynat</button></div><div data-out="fleet_year_status"></div>`)) + `
    <div data-out="fleet_strip"></div>
    <div class="at-cols esit">
      <div class="at-sticky"><section class="pnl"><div class="pnl-head"><span class="pnl-label" data-out="fleet_map_title"></span><span class="pnl-rule"></span><span class="pnl-num">02</span></div>
        <div class="at-map kisa" data-map="fleet"></div></section></div>
      <div>
        ${atlasPanel({ label: "Kümülatif Kurulu Güç ve Tesis Sayısı", num: "03" }, raw(`
          <div class="at-radios" role="radiogroup" aria-label="Grafik görünümü"><button type="button" role="radio" data-mod="cum">Kümülatif</button><button type="button" role="radio" data-mod="add">Yıllık ekleme</button></div>
          <svg class="at-chart" data-chart="fleet" role="img" aria-label="Filo gelişimi grafiği"></svg>
          <label class="at-check"><input type="checkbox" data-politika> Politika olaylarını göster</label>
          <div data-out="fleet_plot_note"></div>`))}
        ${atlasPanel({ label: "Politika Takvimi", num: "04", fold: true, open: true }, raw('<div data-out="policy_panel"></div>'))}
        ${atlasPanel({ label: "Kapsama — bu eğriler ne kadarını görüyor", num: "05", fold: true }, raw('<div data-out="fleet_coverage_panel"></div>'))}
      </div>
    </div>`;
  const fyIn = $("#at-fyil", F);
  fyIn.value = st.fleet_year;
  const stopFleetPlay = player($("[data-foynat]", F), tlYears, () => st.fleet_year, (y) => { st.fleet_year = y; fyIn.value = y; renderFleet(); }, 900);
  fyIn.addEventListener("input", () => { stopFleetPlay(); st.fleet_year = +fyIn.value; renderFleet(); });
  F.querySelectorAll("[data-mod]").forEach((b) => b.onclick = () => { st.fleet_chart_mode = b.dataset.mod; renderFleet(); });
  const pol = $("[data-politika]", F); pol.checked = st.show_policy;
  pol.onchange = () => { st.show_policy = pol.checked; renderFleet(); };

  let fleetMap = null, fleetDots = null;
  function ensureFleetMap() {
    // Built the first time the tab is opened, as the app sends its markers then.
    if (fleetMap) return;
    const el = $('[data-map="fleet"]', F);
    fleetMap = new AtlasMap(el, basemap, { bounds: V.map_bounds, minZoom: V.map_min_zoom, maxZoom: 12, snap: V.map_zoom_snap, label: "Filo haritası" });
    const lg = document.createElement("details");
    lg.className = "at-legend"; lg.open = !matchMedia("(max-width: 767.98px)").matches;
    lg.innerHTML = "<summary>Filo</summary>" + Object.keys(V.tl_labels).map((g) =>
      `<div class="at-legend-row"><i style="background:${V.tl_colours[g]}"></i> ${V.tl_labels[g]}</div>`).join("") +
      '<div class="at-legend-row"><i style="border:1.6px solid #7C8A94;box-sizing:border-box"></i> Tarihi bilinmiyor</div>';
    el.append(lg);
    const fm = A.fleetMarkers(), info = new Map();
    const und = circleLayer(fm.undated), dat = circleLayer(fm.fleet_years);
    und.items.forEach((it) => { const i = +it.c.dataset.i; it.c.dataset.key = "u|" + i; info.set("u|" + i, { label: fm.undated.label[i], popup: fm.undated.popup[i], w: it.w }); });
    dat.items.forEach((it) => { const i = +it.c.dataset.i; it.c.dataset.key = "y|" + i; it.year = fm.fleet_years.year[i]; info.set("y|" + i, { label: fm.fleet_years.label[i], popup: fm.fleet_years.popup[i], w: it.w }); });
    fleetMap.addLayer(dat); fleetMap.addLayer(und);
    fleetMap.onHover = (m) => { const x = info.get(m.dataset.key); if (x) fleetMap.showTip(x.label, x.w); };
    fleetMap.onHit = (m) => { const x = info.get(m.dataset.key); if (x) { fleetMap.showTip(null); fleetMap.openPopup(x.popup, x.w); } };
    fleetDots = dat;
  }
  function renderFleet() {
    $("[data-fyil-goster]", F).textContent = st.fleet_year;
    out("fleet_year_status", A.fleetYearStatus(st), F); out("fleet_strip", A.fleetStrip(st), F);
    out("fleet_map_title", A.fleetMapTitle(st), F); out("fleet_plot_note", A.fleetPlotNote(st), F);
    out("policy_panel", A.policyPanel(st), F); out("fleet_coverage_panel", A.fleetCoveragePanel(), F);
    F.querySelectorAll("[data-mod]").forEach((b) => b.setAttribute("aria-checked", String(b.dataset.mod === st.fleet_chart_mode)));
    if (fleetDots) for (const it of fleetDots.items) it.c.style.display = it.year <= st.fleet_year ? "" : "none";
    drawFleet($('[data-chart="fleet"]', F), A, st);
  }

  // ============================ GRID & SOURCES ============================
  panes.grid.innerHTML = atlasPanel({ label: "Şebeke Karbon Yoğunluğu — Üç Bağımsız Tahmin", num: "01" }, A.gridPanel()).toString();
  panes.sources.innerHTML = atlasPanel({ label: "Veri Kaynakları ve Atıf", num: "01" }, A.sourcesPanel()).toString();

  function showTab() {
    for (const [id] of TABS) {
      const on = id === st.tab, b = root.querySelector("#at-tab-" + id);
      b.setAttribute("aria-selected", String(on)); b.tabIndex = on ? 0 : -1;
      panes[id].hidden = !on;
    }
    if (st.tab === "fleet") { ensureFleetMap(); renderFleet(); }
    if (st.tab === "map") requestAnimationFrame(() => drawTrend(trendEl, A.trendSeries(st), st.year, V));
  }

  renderMap();
  showTab();
  if (linked) { const f = A.byId.get(linked); requestAnimationFrame(() => fmap.setView(f.lon, f.lat, 9, false)); }

  // charts follow the width of their panel
  let rz;
  new ResizeObserver(() => { cancelAnimationFrame(rz); rz = requestAnimationFrame(() => {
    if (st.tab === "map") drawTrend(trendEl, A.trendSeries(st), st.year, V);
    if (st.tab === "fleet") drawFleet($('[data-chart="fleet"]', F), A, st);
  }); }).observe(root);
}

for (const el of document.querySelectorAll("[data-atlas]")) mount(el).catch((e) => console.error("atlas:", e));
