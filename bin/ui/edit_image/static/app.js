"use strict";
const $ = (id) => document.getElementById(id);
const canvases = { orig: $("orig"), clean: $("clean") };

// Photo coordinates are pixels of the original photo, (0, 0) at its top-left
// corner. A crop quad is four photo points: the output's top-left, top-right,
// bottom-right and bottom-left corners. `angle` turns the photo clockwise (in
// degrees) about its centre on screen; the output is upright as shown.

let spec = {};            // setting name -> {default, min, max, step, help} or {default, choices, help}
let figures = [];         // [{name, cleaned}]
let current = null;       // current figure name
// name -> {settings, win, saved, angle, crop: quad or null,
//          erase: [{box: [x0, y0, x1, y1]} or {lasso: [[x, y], ...]}],
//          keep: [{width, points: [[x, y], ...], erase}] (highlight strokes, see Highlights),
//          pen: [{width, color, points: [[x, y], ...], erase}] (pen strokes, see Pen),
//          history: {undo, redo, last} (see Undo and redo)}
const perFigure = {};
let selectToken = 0;      // latest figure selection, to drop stale ones
let origImg = null, cleanImg = null;
// What cleanImg shows: the effective crop quad it was made with, the size of
// the whole cleaned image and the part [x0, y0, x1, y1] of it that cleanImg is
// (the server sends only what is in view, no finer than the screen).
let cleanQuad = null, cleanSize = null, cleanRegion = null;
let view = null;          // {s, tx, ty}: screen = s * R(angle) (p - centre) + t (CSS pixels)
let drag = null;          // active pointer gesture
let hover = -1;           // erase area highlighted from the list
let modeNow = "keep";     // what dragging on the images does: "keep", "erase", "pen" or "crop"
let tool = "brush";       // in Highlight mode: "brush" or "eraser"
let brushSize = 40;       // brush width on screen (CSS pixels)
let picked = -1;          // highlight stroke selected (index into st().keep)
let hoverKeep = -1;       // highlight stroke pointed at in the list
let pointer = null;       // where the mouse is over an image (CSS pixels)
let pointerPane = null;   // ... and which one: "orig" or "clean"
let stopped = false;      // after Quit

function st() { return perFigure[current]; }

// The status line: one line, with the whole of a longer text as its tooltip.
function setStatus(text, more = "") { $("status").textContent = text; $("status").title = more; }

// A colour of the theme (see theme.css and style.css), for drawing on a canvas.
const themeColor = (name) => getComputedStyle(document.documentElement).getPropertyValue(name).trim();

async function api(path, body) {
  const res = await fetch(path, body === undefined ? {} : {
    method: "POST", headers: { "Content-Type": "application/json" },
    body: JSON.stringify(body),
  });
  if (!res.ok) {
    let msg = res.statusText;
    try { msg = (await res.json()).error || msg; } catch (e) {}
    throw new Error(msg);
  }
  return res;
}

const decimals = (step) => (String(step).split(".")[1] || "").length;
const roundStep = (v, step) => Number((Math.round(v / step) * step).toFixed(decimals(step)));
const clamp = (v, lo, hi) => Math.min(Math.max(v, lo), hi);

// ---- Settings panel -------------------------------------------------------

// Settings with `choices` (such as background), shown as radio buttons by
// the Commit button; the others are numbers, with a slider.
const isChoice = (key) => Array.isArray(spec[key].choices);

function buildChoices() {
  const box = $("choices");
  box.innerHTML = "";
  for (const [key, s] of Object.entries(spec)) {
    if (!isChoice(key)) continue;
    const div = document.createElement("div");
    div.className = "field";
    div.innerHTML = `<div class="field-head">${key.replace("_", " ")}</div>
      <div class="choices">${s.choices.map((c) =>
        `<label><input type="radio" name="c-${key}" value="${c}"> ${c[0].toUpperCase() + c.slice(1)}</label>`).join("")}</div>
      <p class="note">${s.help}</p>`;
    box.appendChild(div);
    for (const r of div.querySelectorAll("input")) {
      r.addEventListener("change", () => {
        if (r.checked && st().settings[key] !== r.value) { st().settings[key] = r.value; schedulePreview(); }
      });
    }
  }
}

function buildSettings() {
  buildChoices();
  const box = $("settings");
  box.innerHTML = "";
  for (const [key, s] of Object.entries(spec)) {
    if (isChoice(key)) continue;
    const div = document.createElement("div");
    div.className = "field";
    div.innerHTML = `<div class="field-head"><label for="s-${key}">${key.replace("_", " ")}</label>
        <input type="number" id="n-${key}" step="${s.step}" title="Type a value, then Enter"></div>
      <input type="range" id="s-${key}" min="${s.min}" max="${s.max}" step="${s.step}">
      ${key === "min_area" ? `<canvas id="hist" title="Drag to set the slider's range; drag the range to move it, or its edges to resize it. Double-click for the full range."></canvas>
        <div class="hist-axis"><span>1</span><span id="hist-max"></span></div>
        <p class="note" id="hist-info"></p>` : ""}
      <p class="note">${s.help}${key === "min_area" ? "; the slider steps through the blob sizes present" : ""}</p>`;
    box.appendChild(div);
    const range = $("s-" + key), num = $("n-" + key);
    range.addEventListener("input", () => {
      const stops = key === "min_area" && areaStops();
      setSetting(key, stops ? stops[Number(range.value)] : Number(range.value));
    });
    const typed = () => setSetting(key, num.value === "" ? NaN : Number(num.value));
    num.addEventListener("change", typed);
    num.addEventListener("keydown", (e) => {
      if (e.key === "Enter") typed();
      else if (e.key === "Escape") { showSettings(true); num.blur(); }
    });
  }
  setupHistogram();
}

// Range the slider of setting `key` covers (for min_area: the histogram window).
function sliderRange(key) {
  return key === "min_area" ? areaWindow() : [spec[key].min, spec[key].max];
}

// Set a setting from the slider or the number box.
function setSetting(key, v) {
  if (!st()) return;
  const s = spec[key];
  if (!Number.isFinite(v)) { showSettings(true); return; }
  const top = key === "min_area" ? histMax() : s.max;
  v = roundStep(clamp(v, s.min, top), s.step);
  if (key === "min_area") {  // a typed value outside the window widens it
    const [lo, hi] = areaWindow();
    if (v < lo || v > hi) st().win = [Math.min(lo, v), Math.max(hi, v)];
  }
  const changed = v !== st().settings[key];
  st().settings[key] = v;
  showSettings(true);
  if (key === "min_area") drawHist();
  if (changed) {
    schedulePreview();
    if (key === "core" || key === "paper_px") scheduleHist();
  }
}

// The mouse wheel only scrolls the panel: it changes no setting on its way.
// (A number box that has focus would otherwise step with it.)
document.addEventListener("wheel", (e) => {
  const el = document.activeElement;
  if (el && el.type === "number" && el === e.target) el.blur();
}, { passive: true, capture: true });

// `force` also rewrites number boxes that have focus (mid-typing otherwise).
function showSettings(force) {
  if (!st()) return;
  for (const key of Object.keys(spec)) {
    if (isChoice(key)) {
      for (const r of document.getElementsByName("c-" + key)) r.checked = r.value === st().settings[key];
      continue;
    }
    const v = st().settings[key], [lo, hi] = sliderRange(key);
    const range = $("s-" + key), num = $("n-" + key);
    const stops = key === "min_area" && areaStops();
    if (stops) {  // slider positions are the blob sizes present
      range.min = 0; range.max = stops.length - 1; range.step = 1;
      range.value = Math.min(stopIndex(stops, v), stops.length - 1);
    } else {
      range.min = lo; range.max = hi; range.step = spec[key].step; range.value = v;
    }
    num.min = spec[key].min;
    num.max = key === "min_area" ? histMax() : spec[key].max;
    if (force || document.activeElement !== num) num.value = v.toFixed(decimals(spec[key].step));
  }
}

// ---- Blob-size histogram (under min area) ---------------------------------
// Sizes of the solid blobs in the crop at the current core, ignoring min
// area. The x axis is log(area) from 1 px to the 95th percentile D; larger
// blobs are off the axis, and min area cannot exceed D, so they are always
// kept. Bar heights are log(1 + count). The window [lo, hi] drawn on it is the
// min-area slider's range.

let hist = null;  // {name, sizes, counts, D}: distinct areas, their counts, x axis max
let histTimer = null, histCtrl = null, histDrag = null;

function histMax() { return hist && hist.name === current ? hist.D : spec.min_area.max; }

function areaWindow() { return st().win || [spec.min_area.min, spec.min_area.max]; }

// The distinct blob sizes in the window: the min-area values that make a
// difference (min area v acts like the first of them that is >= v).
function areaStops() {
  if (!hist || hist.name !== current) return null;
  const [lo, hi] = areaWindow();
  const stops = hist.sizes.filter((a) => a >= lo && a <= hi && a <= hist.D);
  return stops.length ? stops : null;
}

// Index of the stop that min area `v` acts like (stops.length if past all).
function stopIndex(stops, v) {
  const i = stops.findIndex((a) => a >= v);
  return i < 0 ? stops.length : i;
}

// Set the min-area window and clamp min area into it. During a drag, `base`
// is min area from the drag's start, so a window that sweeps past it does not
// leave it moved.
function setWindow(lo, hi, base = st().settings.min_area) {
  if (!st()) return;
  const D = histMax();
  lo = Math.round(clamp(lo, spec.min_area.min, D - 1));
  hi = Math.round(clamp(hi, lo + 1, D));
  st().win = [lo, hi];
  noteChange();
  const c = clamp(base, lo, hi);
  if (c !== st().settings.min_area) { st().settings.min_area = c; schedulePreview(); }
  showSettings();
  drawHist();
}

function scheduleHist() {
  clearTimeout(histTimer);
  histTimer = setTimeout(loadHist, 150);
}

async function loadHist() {
  if (histCtrl) histCtrl.abort();
  const ctrl = histCtrl = new AbortController();
  const name = current;
  if (!name) return;
  try {
    const res = await fetch("/api/blobs", {
      method: "POST", headers: { "Content-Type": "application/json" },
      body: JSON.stringify(request()), signal: ctrl.signal,
    });
    if (!res.ok) throw new Error((await res.json()).error);
    const data = await res.json();
    if (name !== current || ctrl.signal.aborted) return;
    hist = { name, sizes: data.sizes, counts: data.counts, D: Math.max(data.p95, 2) };
    quietHistory = true;
    try { setWindow(...areaWindow()); } finally { quietHistory = false; }
    if (!historyTimer) st().history.last = snapshot();
  } catch (e) {
    if (e.name !== "AbortError") setStatus("Error: " + e.message);
  } finally {
    if (histCtrl === ctrl) histCtrl = null;
  }
}

// Histogram x coordinate (CSS pixels) of an area, and back.
function histX(v, w) { return w * Math.log(Math.max(v, 1)) / Math.log(histMax()); }
function histArea(x, w) { return Math.exp(clamp(x / w, 0, 1) * Math.log(histMax())); }

function drawHist() {
  const c = $("hist");
  if (!c || !current || !st()) return;
  const { w, h, dpr } = sizeCanvas(c);
  const ctx = c.getContext("2d");
  ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
  const col = themeColor;
  ctx.fillStyle = col("--surface-2");
  ctx.fillRect(0, 0, w, h);
  $("hist-max").textContent = histMax().toLocaleString();
  if (!hist || hist.name !== current) {
    ctx.fillStyle = col("--muted");
    ctx.font = "12px system-ui, sans-serif"; ctx.textAlign = "center"; ctx.textBaseline = "middle";
    ctx.fillText("Measuring blobs…", w / 2, h / 2);
    $("hist-info").textContent = "";
    return;
  }
  // Bin by x pixel column groups; split each bin into removed and kept blobs.
  const nb = Math.max(1, Math.floor(w / 3)), bw = w / nb, L = Math.log(hist.D);
  const kept = new Float64Array(nb), cut = new Float64Array(nb);
  const min = st().settings.min_area;
  let total = 0, nKept = 0, nBig = 0;
  hist.sizes.forEach((a, i) => {
    const n = hist.counts[i];
    total += n;
    if (a >= min) nKept += n;
    if (a > hist.D) { nBig += n; return; }
    const b = Math.min(nb - 1, Math.floor(Math.log(a) / L * nb));
    (a >= min ? kept : cut)[b] += n;
  });
  let top = 1;
  for (let b = 0; b < nb; b++) top = Math.max(top, kept[b] + cut[b]);
  for (let b = 0; b < nb; b++) {
    const n = kept[b] + cut[b];
    if (!n) continue;
    const bh = Math.max(1, (h - 4) * Math.log1p(n) / Math.log1p(top)), hk = bh * kept[b] / n;
    ctx.fillStyle = col("--muted");
    ctx.fillRect(b * bw, h - bh, Math.max(bw - 0.5, 1), bh - hk);
    ctx.fillStyle = col("--accent");
    ctx.fillRect(b * bw, h - hk, Math.max(bw - 0.5, 1), hk);
  }
  // Dim outside the window; draw its edges and the min-area threshold.
  const [lo, hi] = areaWindow(), xl = histX(lo, w), xh = histX(hi, w);
  ctx.globalAlpha = 0.65;
  ctx.fillStyle = col("--surface");
  ctx.fillRect(0, 0, xl, h);
  ctx.fillRect(xh, 0, w - xh, h);
  ctx.globalAlpha = 1;
  ctx.fillStyle = col("--text-1");
  for (const x of [xl, xh]) {
    ctx.fillRect(x - 1, 0, 2, h);
    ctx.fillRect(x - 3, h / 2 - 8, 6, 16);
  }
  ctx.strokeStyle = col("--erase");
  ctx.lineWidth = 1.5;
  const xm = histX(min, w);
  ctx.beginPath(); ctx.moveTo(xm, 0); ctx.lineTo(xm, h); ctx.stroke();
  $("hist-info").textContent = `${lo.toLocaleString()}–${hi.toLocaleString()} px · ` +
    `${nKept.toLocaleString()} of ${total.toLocaleString()} blobs kept` +
    (nBig ? ` (${nBig.toLocaleString()} larger, off the axis)` : "");
}

function setupHistogram() {
  const c = $("hist");
  const EDGE = 6;  // CSS pixels from a window edge that grab it
  const at = (e) => {
    const r = c.getBoundingClientRect();
    return { x: e.clientX - r.left, w: r.width };
  };
  // What a press at x would grab: "lo"/"hi" edge, "pan" inside, "new" outside.
  const target = (x, w) => {
    const [lo, hi] = areaWindow(), xl = histX(lo, w), xh = histX(hi, w);
    const dl = Math.abs(x - xl), dh = Math.abs(x - xh);
    if (Math.min(dl, dh) <= EDGE) return dl < dh || (dl === dh && x < xl) ? "lo" : "hi";
    return x > xl && x < xh ? "pan" : "new";
  };
  c.addEventListener("pointerdown", (e) => {
    if (e.button !== 0 || !st() || !hist || hist.name !== current) return;
    c.setPointerCapture(e.pointerId);
    const { x, w } = at(e), [lo, hi] = areaWindow();
    histDrag = { kind: target(x, w), x, xl: histX(lo, w), xh: histX(hi, w), v: st().settings.min_area };
  });
  c.addEventListener("pointermove", (e) => {
    const { x, w } = at(e);
    if (!st()) return;
    if (!histDrag) {
      const t = hist && hist.name === current ? target(x, w) : "new";
      c.style.cursor = t === "pan" ? "grab" : t === "new" ? "crosshair" : "ew-resize";
      return;
    }
    const [lo, hi] = areaWindow(), d = histDrag;
    if (d.kind === "lo") setWindow(Math.min(histArea(x, w), hi - 1), hi, d.v);
    else if (d.kind === "hi") setWindow(lo, Math.max(histArea(x, w), lo + 1), d.v);
    else if (d.kind === "pan") {
      const dx = clamp(x - d.x, -d.xl, w - d.xh);  // keep the window on the axis
      setWindow(histArea(d.xl + dx, w), histArea(d.xh + dx, w), d.v);
    } else {
      setWindow(histArea(Math.min(d.x, x), w), histArea(Math.max(d.x, x), w), d.v);
    }
    if (d.kind === "pan") c.style.cursor = "grabbing";
  });
  const end = () => { histDrag = null; c.style.cursor = ""; };
  c.addEventListener("pointerup", end);
  c.addEventListener("pointercancel", end);
  c.addEventListener("dblclick", () => { if (st()) setWindow(1, histMax()); });
}

// ---- Geometry -------------------------------------------------------------

const rad = (deg) => deg * Math.PI / 180;
const boxQuad = ([x0, y0, x1, y1]) => [[x0, y0], [x1, y0], [x1, y1], [x0, y1]];
// Angle in (-180, 180], to 0.01 degrees.
const normAngle = (a) => { a = Math.round(a * 100) / 100 % 360; return a > 180 ? a - 360 : a <= -180 ? a + 360 : a; };

function centre() { return [origImg.width / 2, origImg.height / 2]; }

// Photo point to screen (CSS pixels in a pane) and back.
function toScreen([x, y]) {
  const a = rad(st().angle), c = Math.cos(a), s = Math.sin(a), [cx, cy] = centre();
  const dx = x - cx, dy = y - cy;
  return [view.tx + view.s * (c * dx - s * dy), view.ty + view.s * (s * dx + c * dy)];
}

function fromScreen(sx, sy) {
  const a = rad(st().angle), c = Math.cos(a), s = Math.sin(a), [cx, cy] = centre();
  const u = (sx - view.tx) / view.s, v = (sy - view.ty) / view.s;
  return [cx + c * u + s * v, cy - s * u + c * v];
}

// Photo point `p` turned clockwise by `deg` about the photo centre.
function rotateAbout([x, y], deg) {
  const a = rad(deg), c = Math.cos(a), s = Math.sin(a), [cx, cy] = centre();
  const dx = x - cx, dy = y - cy;
  return [cx + c * dx - s * dy, cy + s * dx + c * dy];
}

// Crop points are whole pixels while the photo is turned by a multiple of
// 90 degrees (so an upright box is a plain crop). Otherwise they keep full
// precision, so that straightening back and forth does not distort the box.
function roundPt([x, y]) {
  return st().angle % 90 === 0 ? [Math.round(x) + 0, Math.round(y) + 0] : [x, y];
}

// The whole photo as a quad that is upright on screen (its turned outline's box).
function fullQuad() {
  const a = rad(st().angle), c = Math.cos(a), s = Math.sin(a), [cx, cy] = centre();
  const W = origImg.width, H = origImg.height;
  const hw = (Math.abs(W * c) + Math.abs(H * s)) / 2, hh = (Math.abs(W * s) + Math.abs(H * c)) / 2;
  return [[-hw, -hh], [hw, -hh], [hw, hh], [-hw, hh]].map(([u, v]) => roundPt([cx + c * u + s * v, cy - s * u + c * v]));
}

// The crop the server gets: the crop quad, or the whole photo if the photo is
// turned, or null for the whole photo as is.
function effectiveQuad() {
  if (st().crop) return st().crop;
  return st().angle && origImg ? fullQuad() : null;
}

// Output size of a crop quad: its mean edge lengths (as on the server).
function quadSize(q) {
  const d = (i, j) => Math.hypot(q[j][0] - q[i][0], q[j][1] - q[i][1]);
  return [Math.max(1, Math.round((d(0, 1) + d(3, 2)) / 2)), Math.max(1, Math.round((d(0, 3) + d(1, 2)) / 2))];
}

function inPolygon([x, y], pts) {
  let inside = false;
  for (let i = 0, j = pts.length - 1; i < pts.length; j = i++) {
    const [xi, yi] = pts[i], [xj, yj] = pts[j];
    if ((yi > y) !== (yj > y) && x < (xj - xi) * (y - yi) / (yj - yi) + xi) inside = !inside;
  }
  return inside;
}

const shapePoints = (item) => item.box ? boxQuad(item.box) : item.lasso;

// Whether crop quad `q` is a rectangle that is upright as the photo is shown
// (so the output is a plain rotated crop, not a perspective correction).
function isUpright(q) {
  const u = q.map((p) => { const [x, y] = toScreenDir(p); return [x, y]; });
  const tol = 0.05;
  return Math.abs(u[0][1] - u[1][1]) < tol && Math.abs(u[3][1] - u[2][1]) < tol &&
         Math.abs(u[0][0] - u[3][0]) < tol && Math.abs(u[1][0] - u[2][0]) < tol;
}

// Photo point in the turned frame (photo pixels, relative to the centre).
function toScreenDir([x, y]) {
  const a = rad(st().angle), c = Math.cos(a), s = Math.sin(a), [cx, cy] = centre();
  return [c * (x - cx) - s * (y - cy), s * (x - cx) + c * (y - cy)];
}

// ---- The cleaned image on screen ------------------------------------------
// The cleaned image is upright, centred on its crop quad in the view and at
// the view's scale, so it lines up with the original. With a perspective crop
// or a turned photo, a photo point is elsewhere in it: the same perspective
// map as the server's takes photo points to its pixels, and back.

// Whether crop quad `q` is a whole-pixel box that is upright in the photo:
// the server takes it as a plain crop.
const isBoxQuad = (q) => q.every((p) => Number.isInteger(p[0]) && Number.isInteger(p[1])) &&
  q[0][1] === q[1][1] && q[3][1] === q[2][1] && q[0][0] === q[3][0] && q[1][0] === q[2][0] &&
  q[1][0] > q[0][0] && q[3][1] > q[0][1];

// Coefficients [a..h] of the perspective map that takes the four points `src`
// to `dst`: X = (a x + b y + c) / (g x + h y + 1), Y = (d x + e y + f) / (same).
function perspective(src, dst) {
  const A = [];
  src.forEach(([x, y], i) => {
    const [X, Y] = dst[i];
    A.push([x, y, 1, 0, 0, 0, -X * x, -X * y, X], [0, 0, 0, x, y, 1, -Y * x, -Y * y, Y]);
  });
  for (let i = 0; i < 8; i++) {  // Gauss-Jordan elimination, with pivoting
    let p = i;
    for (let r = i + 1; r < 8; r++) if (Math.abs(A[r][i]) > Math.abs(A[p][i])) p = r;
    [A[i], A[p]] = [A[p], A[i]];
    const d = A[i][i] || 1e-12;
    for (let r = 0; r < 8; r++) {
      if (r === i) continue;
      const f = A[r][i] / d;
      for (let k = i; k < 9; k++) A[r][k] -= f * A[i][k];
    }
  }
  return A.map((row, i) => row[8] / (row[i] || 1e-12));
}

function mapPoint([a, b, c, d, e, f, g, h], [x, y]) {
  const w = g * x + h * y + 1;
  return [(a * x + b * y + c) / w, (d * x + e * y + f) / w];
}

// Where the cleaned image for crop quad `quad` (null: the whole photo) is:
// its `size` in pixels (as given, or as the server will make it), its screen
// rectangle `rect` [x, y, w, h], and the maps between photo points and its
// pixels (`to` it and `from` it).
function outGeom(quad, size) {
  const W = origImg.width, H = origImg.height;
  let q = quad || boxQuad([0, 0, W, H]);
  const box = isBoxQuad(q);
  if (box) q = boxQuad([clamp(q[0][0], 0, W), clamp(q[0][1], 0, H), clamp(q[2][0], 0, W), clamp(q[2][1], 0, H)]);
  if (!size) size = box ? [Math.max(q[1][0] - q[0][0], 1), Math.max(q[3][1] - q[0][1], 1)] : quadSize(q);
  const out = boxQuad([0, 0, size[0], size[1]]), at = q.map(toScreen);
  const mx = at.reduce((t, p) => t + p[0], 0) / 4, my = at.reduce((t, p) => t + p[1], 0) / 4;
  return { size, rect: [mx - size[0] * view.s / 2, my - size[1] * view.s / 2, size[0] * view.s, size[1] * view.s],
           to: perspective(q, out), from: perspective(out, q) };
}

// ... for the cleaned image that is shown (or, before there is one, to come).
function cleanGeom() {
  return cleanImg ? outGeom(cleanQuad, cleanSize) : outGeom(effectiveQuad());
}

// Photo point to screen in pane `name` ("orig" or "clean"), and back.
function paneTo(name) {
  if (name === "orig") return toScreen;
  const g = cleanGeom();
  return (p) => { const [x, y] = mapPoint(g.to, p); return [g.rect[0] + x * view.s, g.rect[1] + y * view.s]; };
}

function paneFrom(name) {
  if (name === "orig") return fromScreen;
  const g = cleanGeom();
  return (sx, sy) => mapPoint(g.from, [(sx - g.rect[0]) / view.s, (sy - g.rect[1]) / view.s]);
}

// ---- Erase areas and crop panel -------------------------------------------

function showShapes() {
  const ul = $("shapes");
  ul.innerHTML = "";
  if (!st()) return;
  st().erase.forEach((item, i) => {
    const li = document.createElement("li");
    const pts = shapePoints(item), xs = pts.map((p) => p[0]), ys = pts.map((p) => p[1]);
    const size = `${Math.round(Math.max(...xs) - Math.min(...xs))} × ${Math.round(Math.max(...ys) - Math.min(...ys))} px`;
    li.innerHTML = `<span>${item.box ? "Box" : "Lasso"} ${i + 1} · ${size}</span>`;
    const del = document.createElement("button");
    del.textContent = "×";
    del.title = "Remove this erase area";
    del.onclick = () => { st().erase.splice(i, 1); hover = -1; shapesChanged(); };
    li.appendChild(del);
    li.onmouseenter = () => { hover = i; li.classList.add("hover"); draw(); };
    li.onmouseleave = () => { hover = -1; li.classList.remove("hover"); draw(); };
    ul.appendChild(li);
  });
  if (!st().erase.length) ul.innerHTML = '<li class="none">None</li>';
}

function shapesChanged() { showShapes(); draw(); schedulePreview(); }

function showCrop() {
  if (!st()) return;
  const a = st().angle, straight = a - 90 * Math.round(a / 90);
  $("straighten").value = straight;
  if (document.activeElement !== $("straighten-n")) $("straighten-n").value = straight.toFixed(1);
  const q = origImg ? effectiveQuad() : st().crop;
  if (!q) { $("crop-box").textContent = "None (whole photo)"; return; }
  const [w, h] = quadSize(q);
  const parts = [`Output ${w} × ${h} px`];
  if (a) parts.push(`turned ${a}°`);
  if (origImg && !isUpright(q)) parts.push("perspective");
  $("crop-box").textContent = parts.join(" · ");
}

function cropChanged() { showCrop(); draw(); schedulePreview(); scheduleHist(); }

// Turn the photo to `a` degrees. Straightening keeps the crop box where it is
// on screen (the photo turns under it); a 90-degree turn (`turn`) takes the
// crop box along, relabelling its corners so the output turns too.
function setAngle(a, turn) {
  a = normAngle(a);
  const old = st().angle;
  if (a === old) { showCrop(); return; }
  const q = st().crop;
  st().angle = a;
  if (q && turn) {
    const steps = ((Math.round((a - old) / 90) % 4) + 4) % 4;  // clockwise quarter turns
    st().crop = q.map((_, i) => q[(i - steps + 4) % 4]);
  } else if (q) {
    st().crop = q.map((p) => roundPt(rotateAbout(p, old - a)));
  }
  if (turn) fit(); else draw();
  cropChanged();
}

function mode() { return modeNow; }

function setMode(m) {
  modeNow = m;
  for (const b of $("mode").querySelectorAll("button")) b.setAttribute("aria-pressed", b.dataset.mode === m);
  canvases.orig.style.cursor = "";
  // The cleaned image is drawn on in these modes; otherwise a drag pans it.
  canvases.clean.classList.toggle("draws", m === "erase" || m === "pen");
  draw();
}

function setTool(t) {
  tool = t;
  for (const b of $("tool").querySelectorAll("button")) b.setAttribute("aria-pressed", b.dataset.tool === t);
  setMode("keep");
}

function showFigures() {
  const sel = $("figure");
  sel.innerHTML = "";
  // The image being edited stays listed if its file is gone.
  const gone = current && !figures.some((f) => f.name === current) ? [{ name: current, gone: true }] : [];
  for (const f of [...figures, ...gone]) {
    const opt = document.createElement("option");
    opt.value = f.name;
    opt.textContent = f.name + (f.gone ? "  (file gone)" : f.cleaned ? "  ✓ cleaned" : "");
    sel.appendChild(opt);
  }
  if (!sel.options.length) sel.innerHTML = '<option value="">No images yet</option>';
  sel.disabled = !current && !figures.length;
  if (current) sel.value = current;
}

// Take a new list of the directory's images from the server. Images that
// appear while the page is open are added (and, with `announce`, named in the
// status line); the first one is opened if nothing is.
function updateFigures(list, announce) {
  const had = new Set(figures.map((f) => f.name));
  const fresh = list.filter((f) => !had.has(f.name)).map((f) => f.name);
  const changed = JSON.stringify(list) !== JSON.stringify(figures);
  figures = list;
  if (changed) showFigures();
  if (!current && figures.length) selectFigure(figures[0].name);
  else if (announce && fresh.length) {
    setStatus(fresh.length === 1 ? `New image: ${fresh[0]}` : `${fresh.length} new images: ${fresh.join(", ")}`);
  }
}

async function pollFigures() {
  if (stopped || document.hidden) return;
  try {
    updateFigures((await (await api("/api/figures")).json()).figures, true);
  } catch (e) {}  // the server is busy or gone: the next round tries again
}

// ---- Drawing --------------------------------------------------------------

function sizeCanvas(c) {
  const r = c.getBoundingClientRect(), dpr = window.devicePixelRatio || 1;
  const w = Math.round(r.width * dpr), h = Math.round(r.height * dpr);
  if (c.width !== w || c.height !== h) { c.width = w; c.height = h; }
  return { w: r.width, h: r.height, dpr };
}

function fit() {
  if (!origImg) return;
  const { w, h } = sizeCanvas(canvases.orig);
  const a = rad(st().angle), W = origImg.width, H = origImg.height;
  const bw = Math.abs(W * Math.cos(a)) + Math.abs(H * Math.sin(a));
  const bh = Math.abs(W * Math.sin(a)) + Math.abs(H * Math.cos(a));
  view = { s: Math.min(w / bw, h / bh) * 0.96, tx: w / 2, ty: h / 2 };
  draw();
}

let checker = null;
function checkerPattern(ctx) {
  if (!checker) {
    const t = document.createElement("canvas");
    t.width = t.height = 16;
    const g = t.getContext("2d");
    g.fillStyle = themeColor("--paper"); g.fillRect(0, 0, 16, 16);
    g.fillStyle = themeColor("--paper-check"); g.fillRect(0, 0, 8, 8); g.fillRect(8, 8, 8, 8);
    checker = t;
  }
  return ctx.createPattern(checker, "repeat");
}

function polyPath(ctx, screenPts, close = true) {
  ctx.beginPath();
  screenPts.forEach(([x, y], i) => (i ? ctx.lineTo(x, y) : ctx.moveTo(x, y)));
  if (close) ctx.closePath();
}

function drawPane(c, isOrig) {
  const { w, h, dpr } = sizeCanvas(c);
  const ctx = c.getContext("2d");
  ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
  ctx.clearRect(0, 0, w, h);
  if (!view || !origImg || !st()) return;
  const col = themeColor, name = isOrig ? "orig" : "clean";
  const quad = effectiveQuad(), to = paneTo(name);
  ctx.imageSmoothingQuality = "high";
  if (isOrig) {
    const [cx, cy] = centre();
    ctx.imageSmoothingEnabled = view.s < 2;
    ctx.save();
    ctx.translate(view.tx, view.ty);
    ctx.rotate(rad(st().angle));
    ctx.scale(view.s, view.s);
    ctx.drawImage(origImg, -cx, -cy);
    ctx.restore();
    drawKeep(ctx, c, w, h, dpr);
    if (quad) {  // dim what the crop removes
      ctx.fillStyle = col("--shade");
      polyPath(ctx, quad.map(toScreen));
      ctx.rect(0, 0, w, h);
      ctx.fill("evenodd");
    }
  } else {
    const r = cleanGeom().rect;
    const bg = document.querySelector('input[name="bg"]:checked').value;
    ctx.fillStyle = bg === "white" ? col("--paper") : checkerPattern(ctx);
    ctx.fillRect(...r);
    if (cleanImg) {
      const [x0, y0, x1, y1] = cleanRegion, s = view.s;
      ctx.imageSmoothingEnabled = s * (x1 - x0) / cleanImg.width < 2;
      ctx.drawImage(cleanImg, r[0] + x0 * s, r[1] + y0 * s, (x1 - x0) * s, (y1 - y0) * s);
    }
    // What is drawn over the cleaned image stays inside it.
    ctx.save();
    ctx.beginPath(); ctx.rect(...r); ctx.clip();
  }
  drawPen(ctx, c, w, h, dpr, to, name);
  // Erase areas (the hovered one filled), and a lasso being drawn.
  ctx.strokeStyle = col("--erase");
  st().erase.forEach((item, i) => {
    polyPath(ctx, shapePoints(item).map(to));
    if (i === hover) {
      ctx.globalAlpha = 0.3; ctx.fillStyle = col("--erase"); ctx.fill(); ctx.globalAlpha = 1;
      ctx.lineWidth = 2.5; ctx.setLineDash([]);
    } else {
      ctx.lineWidth = 1.5; ctx.setLineDash([5, 4]);
    }
    ctx.stroke();
  });
  ctx.setLineDash([]);
  if (drag && drag.kind === "lasso") {
    ctx.lineWidth = 1.5;
    polyPath(ctx, drag.pts.map(to), false);
    ctx.stroke();
  }
  if (!isOrig) ctx.restore();
  if (isOrig && quad) {
    const sq = quad.map(toScreen);
    ctx.strokeStyle = col("--crop");
    ctx.lineWidth = 2;
    polyPath(ctx, sq);
    ctx.stroke();
    if (mode() === "crop") {
      // Thirds grid (follows the perspective), corner and edge handles.
      const at = (u, v) => [0, 1].map((k) => (1 - u) * (1 - v) * sq[0][k] + u * (1 - v) * sq[1][k] + u * v * sq[2][k] + (1 - u) * v * sq[3][k]);
      ctx.lineWidth = 1;
      ctx.globalAlpha = 0.6;
      for (const t of [1 / 3, 2 / 3]) {
        polyPath(ctx, [at(t, 0), at(t, 1)], false); ctx.stroke();
        polyPath(ctx, [at(0, t), at(1, t)], false); ctx.stroke();
      }
      ctx.globalAlpha = 1;
      ctx.fillStyle = col("--handle");
      ctx.lineWidth = 2;
      for (const [x, y] of sq) { ctx.fillRect(x - 5, y - 5, 10, 10); ctx.strokeRect(x - 5, y - 5, 10, 10); }
      for (const [x, y] of edgeMids(sq)) {
        ctx.beginPath(); ctx.arc(x, y, 4.5, 0, 2 * Math.PI); ctx.fill(); ctx.stroke();
      }
    }
  }
  // The box that selects pen strokes, while it is dragged.
  if (drag && drag.kind === "pick" && drag.pane === name) {
    ctx.strokeStyle = col("--select"); ctx.lineWidth = 1; ctx.setLineDash([4, 3]);
    ctx.strokeRect(drag.m[0], drag.m[1], drag.at[0] - drag.m[0], drag.at[1] - drag.m[1]);
    ctx.setLineDash([]);
  }
  // The brush or pen, as large as it paints.
  const size = mode() === "keep" && isOrig ? brushSize
    : mode() === "pen" && penTool !== "select" ? Math.max(toolSize() * view.s, 3) : 0;
  if (size && pointer && pointerPane === name && !(drag && drag.kind === "pan")) {
    for (const [colour, width] of [["--page", 3], ["--handle", 1.25]]) {
      ctx.strokeStyle = col(colour); ctx.lineWidth = width;
      ctx.beginPath(); ctx.arc(pointer[0], pointer[1], size / 2, 0, 2 * Math.PI); ctx.stroke();
    }
  }
}

const edgeMids = (sq) => sq.map((p, i) => [(p[0] + sq[(i + 1) % 4][0]) / 2, (p[1] + sq[(i + 1) % 4][1]) / 2]);

function draw() {
  drawPane(canvases.orig, true);
  drawPane(canvases.clean, false);
  // Once the view has settled: more of the cleaned image, if it now shows.
  clearTimeout(viewTimer);
  viewTimer = setTimeout(() => { if (viewStale()) schedulePreview(false); }, 80);
}

// ---- Interaction ----------------------------------------------------------

function screenPos(c, e) {
  const r = c.getBoundingClientRect();
  return [e.clientX - r.left, e.clientY - r.top];
}

// What a press at screen point m grabs in Crop & rotate mode.
function cropTarget(m) {
  const q = effectiveQuad();
  if (!q) return { kind: "new" };
  const sq = q.map(toScreen), near = (p) => Math.hypot(p[0] - m[0], p[1] - m[1]) <= 9;
  const corner = sq.findIndex(near);
  if (corner >= 0) return { kind: "corner", i: corner };
  const edge = edgeMids(sq).findIndex(near);
  if (edge >= 0) return { kind: "edge", i: edge };
  if (inPolygon(m, sq)) return { kind: "move" };
  // Just outside a corner: turn the photo.
  if (sq.some((p) => Math.hypot(p[0] - m[0], p[1] - m[1]) <= ROTATE_REACH)) return { kind: "rotate" };
  return { kind: "new" };
}

const ROTATE_REACH = 30;  // CSS pixels from a corner, outside the box, that turn the photo
// A turning arrow, in the theme's colours.
const ROTATE_CURSOR = ((ink, rim) => `url("data:image/svg+xml,${encodeURIComponent(
  '<svg xmlns="http://www.w3.org/2000/svg" width="24" height="24" viewBox="0 0 24 24">' +
  `<g fill="none" stroke-linecap="round"><path d="M18 6.5A8 8 0 1 0 20 12" stroke="${rim}" stroke-width="4.5"/>` +
  `<path d="M18 6.5A8 8 0 1 0 20 12" stroke="${ink}" stroke-width="2"/></g>` +
  `<path d="M20.5 2.5v6h-6z" fill="${ink}" stroke="${rim}" stroke-width="1.2" stroke-linejoin="round"/></svg>`)}") 12 12, alias`
)(themeColor("--page"), themeColor("--handle"));
const cursors = { new: "crosshair", corner: "grab", edge: "grab", move: "move", rotate: ROTATE_CURSOR };

for (const [name, c] of Object.entries(canvases)) {
  c.addEventListener("wheel", (e) => {
    if (!view) return;
    e.preventDefault();
    const [mx, my] = screenPos(c, e);
    const f = Math.exp(-e.deltaY * 0.0015);
    const s = Math.min(Math.max(view.s * f, 0.02), 40);
    view.tx = mx - (mx - view.tx) * (s / view.s);
    view.ty = my - (my - view.ty) * (s / view.s);
    view.s = s;
    draw();
  }, { passive: false });

  c.addEventListener("pointerdown", (e) => {
    if (!view || !origImg || e.button === 2) return;
    c.setPointerCapture(e.pointerId);
    const m = screenPos(c, e), from = paneFrom(name);
    // Erasing and the pen work on both images; the rest on the original, and
    // a drag on the cleaned image pans then.
    const draws = mode() === "erase" || mode() === "pen" || name === "orig";
    if (!draws || e.shiftKey || e.button === 1) {
      if (e.button === 1) e.preventDefault();
      drag = { kind: "pan", x: e.clientX, y: e.clientY, tx: view.tx, ty: view.ty };
      c.classList.add("panning");
    } else if (mode() === "pen" && penTool === "select") {
      drag = { kind: "pick", pane: name, m, at: m, add: e.ctrlKey || e.metaKey };
    } else if (mode() === "pen") {
      drag = { kind: "pen", pane: name, erase: penTool === "eraser", width: toolSize(),
               color: palette[penColor], pts: [from(...m)], last: m };
      draw();
    } else if (mode() === "keep") {
      // The brush keeps its size on screen: zoom in for a finer one.
      drag = { kind: "keep", erase: tool === "eraser", width: brushSize / view.s,
               pts: [fromScreen(...m)], last: m, start: m, moved: false };
      draw();
    } else if (mode() === "erase") {
      drag = { kind: "lasso", pane: name, pts: [from(...m)], last: m };
    } else {
      // Crop gestures work on the quad's screen corners as they were at the start.
      const q = effectiveQuad();
      drag = { ...cropTarget(m), m, sq: q && q.map(toScreen), prev: st().crop };
      if (drag.kind === "rotate") {
        // Turn about the box centre: the photo point under it stays put.
        const mc = [0, 1].map((k) => drag.sq.reduce((t, p) => t + p[k], 0) / 4);
        Object.assign(drag, { mc, pc: fromScreen(...mc), a0: st().angle,
                              phi0: Math.atan2(m[1] - mc[1], m[0] - mc[0]) });
      }
    }
  });

  c.addEventListener("pointermove", (e) => {
    const m = screenPos(c, e);
    pointer = m; pointerPane = name;
    if (!drag) {
      if (st() && (mode() === "pen" || (name === "orig" && mode() === "keep"))) drawPane(c, name === "orig");
      if (name === "orig" && origImg && view && mode() === "crop" && !e.shiftKey) {
        c.style.cursor = cursors[cropTarget(m).kind];
      } else c.style.cursor = "";
      return;
    }
    const d = drag, dx = m[0] - (d.m ? d.m[0] : 0), dy = m[1] - (d.m ? d.m[1] : 0);
    const toPhoto = (sq) => sq.map(([x, y]) => roundPt(fromScreen(x, y)));
    if (d.kind === "pan") {
      view.tx = d.tx + e.clientX - d.x;
      view.ty = d.ty + e.clientY - d.y;
    } else if (d.kind === "lasso") {
      if (Math.hypot(m[0] - d.last[0], m[1] - d.last[1]) >= 3) {
        d.pts.push(paneFrom(d.pane)(...m));
        d.last = m;
      }
    } else if (d.kind === "pen") {
      if (Math.hypot(m[0] - d.last[0], m[1] - d.last[1]) >= 1.5) {
        d.pts.push(paneFrom(d.pane)(...m));
        d.last = m;
      }
    } else if (d.kind === "pick") {
      d.at = m;
    } else if (d.kind === "keep") {
      if (Math.hypot(m[0] - d.start[0], m[1] - d.start[1]) > 3) d.moved = true;
      if (Math.hypot(m[0] - d.last[0], m[1] - d.last[1]) >= 2) {
        d.pts.push(fromScreen(...m));
        d.last = m;
      }
    } else if (d.kind === "new") {
      const [x0, x1] = [Math.min(d.m[0], m[0]), Math.max(d.m[0], m[0])];
      const [y0, y1] = [Math.min(d.m[1], m[1]), Math.max(d.m[1], m[1])];
      st().crop = x1 - x0 >= 4 && y1 - y0 >= 4 ? toPhoto(boxQuad([x0, y0, x1, y1])) : d.prev;
      showCrop();
    } else if (d.kind === "corner") {
      st().crop = toPhoto(d.sq.map((p, i) => (i === d.i ? [p[0] + dx, p[1] + dy] : p)));
      showCrop();
    } else if (d.kind === "edge") {
      // Slide the edge along its normal (on screen).
      const a = d.sq[d.i], b = d.sq[(d.i + 1) % 4];
      const len = Math.hypot(b[0] - a[0], b[1] - a[1]) || 1;
      const n = [-(b[1] - a[1]) / len, (b[0] - a[0]) / len], t = dx * n[0] + dy * n[1];
      st().crop = toPhoto(d.sq.map((p, i) => (i === d.i || i === (d.i + 1) % 4 ? [p[0] + t * n[0], p[1] + t * n[1]] : p)));
      showCrop();
    } else if (d.kind === "move") {
      st().crop = toPhoto(d.sq.map((p) => [p[0] + dx, p[1] + dy]));
      showCrop();
    } else if (d.kind === "rotate") {
      // The photo follows the pointer around the box centre; the box stays
      // where it is on screen.
      const phi = Math.atan2(m[1] - d.mc[1], m[0] - d.mc[0]);
      const a = d.a0 + (phi - d.phi0) * 180 / Math.PI;
      st().angle = normAngle(e.shiftKey ? Math.round(a) : Math.round(a * 10) / 10);
      const r = rad(st().angle), c = Math.cos(r), s = Math.sin(r), [cx, cy] = centre();
      const px = d.pc[0] - cx, py = d.pc[1] - cy;
      view.tx = d.mc[0] - view.s * (c * px - s * py);
      view.ty = d.mc[1] - view.s * (s * px + c * py);
      st().crop = toPhoto(d.sq);
      showCrop();
    }
    // The cleaned image follows the crop box while it is dragged.
    if ("prev" in d && st().crop !== d.prev) schedulePreview(false);
    draw();
  });

  const end = () => {
    if (!drag) return;
    c.classList.remove("panning");
    const d = drag;
    drag = null;
    if (d.kind === "keep") {
      endKeep(d);
    } else if (d.kind === "pen") {
      endPen(d);
    } else if (d.kind === "pick") {
      endPick(d);
    } else if (d.kind === "lasso") {
      const pts = d.pts.map(([x, y]) => [Math.round(x * 10) / 10, Math.round(y * 10) / 10]);
      // Keep it if it encloses some area (shoelace formula, photo pixels).
      let area = 0;
      pts.forEach((p, i) => { const q = pts[(i + 1) % pts.length]; area += p[0] * q[1] - q[0] * p[1]; });
      if (pts.length >= 3 && Math.abs(area) / 2 >= 4) { st().erase.push({ lasso: pts }); shapesChanged(); }
      else draw();
    } else if (d.kind !== "pan" && st().crop !== d.prev) {
      cropChanged();
    } else draw();
  };
  c.addEventListener("pointerup", end);
  c.addEventListener("pointercancel", end);
  c.addEventListener("dblclick", fit);
  c.addEventListener("contextmenu", (e) => {
    e.preventDefault();
    if (!view || !origImg) return;
    const p = paneFrom(name)(...screenPos(c, e)), items = st().erase;
    if (mode() === "pen") {  // a right-click removes the pen stroke under it
      const hit = penAt(p);
      if (hit >= 0) deletePen([hit]);
      return;
    }
    if (mode() === "keep" && name === "orig") {  // ... or the highlight stroke
      const hit = strokeAt(p);
      if (hit >= 0) deleteStroke(hit);
      return;
    }
    for (let i = items.length - 1; i >= 0; i--) {
      if (inPolygon(p, shapePoints(items[i]))) { items.splice(i, 1); hover = -1; shapesChanged(); return; }
    }
  });
}

for (const c of Object.values(canvases)) c.addEventListener("pointerleave", () => { pointer = null; draw(); });

new ResizeObserver(() => { draw(); drawHist(); }).observe(document.querySelector("main"));
document.querySelectorAll('input[name="bg"]').forEach((r) => r.addEventListener("change", draw));
for (const b of $("mode").querySelectorAll("button")) b.onclick = () => setMode(b.dataset.mode);
for (const b of $("tool").querySelectorAll("button")) b.onclick = () => setTool(b.dataset.tool);
document.addEventListener("keydown", (e) => {
  if ((e.target.matches && e.target.matches("input[type=range], input[type=number], input[type=color], select")) || e.ctrlKey || e.metaKey || e.altKey) return;
  const k = e.key.toLowerCase();
  const pen = mode() === "pen", up = k === "]";
  if (k === "h") setMode("keep");
  else if (k === "e") setMode("erase");
  else if (k === "p") setMode("pen");
  else if (k === "c") setMode("crop");
  // Brush and eraser are of the pen in Pen mode, else of the highlights.
  else if (k === "b") { if (pen) setPenTool("pen"); else setTool("brush"); }
  else if (k === "x") { if (pen) setPenTool("eraser"); else setTool("eraser"); }
  else if (k === "v") setPenTool("select");
  else if ((k === "[" || k === "]") && pen) setToolSize(up ? Math.max(toolSize() * 1.15, toolSize() + 1) : Math.min(toolSize() / 1.15, toolSize() - 1));
  else if (k === "[" || k === "]") setBrush(brushSize * (up ? 1.15 : 1 / 1.15));
  else if ((k === "delete" || k === "backspace") && st() && pen && pickedPen.size) deletePen([...pickedPen]);
  else if ((k === "delete" || k === "backspace") && st() && !pen && picked >= 0) deleteStroke(picked);
  else return;
  e.preventDefault();
});

// ---- Highlights -----------------------------------------------------------
// Brush strokes over the parts of the photo to keep, in the order they were
// made: {width, points, erase}, the width and centre line in photo pixels.
// One with `erase` is of the eraser and takes away from the strokes before it
// (so a stroke painted later covers it again). With any, the server keeps
// only what is under them, and suggests the settings that suit that.

// The highlight strokes on a canvas the size of `c`, in one colour: all of
// them, or only stroke `only` (with what the eraser took from it).
function keepLayer(layer, c, dpr, strokes, colour, only) {
  if (layer.width !== c.width || layer.height !== c.height) { layer.width = c.width; layer.height = c.height; }
  const g = layer.getContext("2d");
  g.setTransform(dpr, 0, 0, dpr, 0, 0);
  g.globalCompositeOperation = "source-over";
  g.clearRect(0, 0, c.width, c.height);
  g.lineCap = g.lineJoin = "round";
  g.strokeStyle = colour;
  strokes.forEach((k, i) => {
    if (only >= 0 && (k.erase ? i < only : i !== only)) return;
    g.globalCompositeOperation = k.erase ? "destination-out" : "source-over";
    g.lineWidth = k.width * view.s;
    const pts = k.points.map(toScreen);
    g.beginPath();
    g.moveTo(...pts[0]);
    for (const p of pts.slice(1)) g.lineTo(...p);
    if (pts.length === 1) g.lineTo(pts[0][0] + 0.01, pts[0][1]);  // a dot
    g.stroke();
  });
}

const keepLayers = [document.createElement("canvas"), document.createElement("canvas")];

// Tint the highlighted parts of the original, and the selected stroke in
// another colour.
function drawKeep(ctx, c, w, h, dpr) {
  const strokes = drag && drag.kind === "keep"
    ? [...st().keep, { width: drag.width, points: drag.pts, erase: drag.erase }] : st().keep;
  if (!strokes.length) return;
  keepLayer(keepLayers[0], c, dpr, strokes, themeColor("--keep"), -1);
  ctx.globalAlpha = 0.45;
  ctx.drawImage(keepLayers[0], 0, 0, w, h);
  const lit = hoverKeep >= 0 ? hoverKeep : picked;
  if (lit >= 0 && st().keep[lit]) {
    keepLayer(keepLayers[1], c, dpr, strokes, themeColor("--keep-picked"), lit);
    ctx.globalAlpha = 0.7;
    ctx.drawImage(keepLayers[1], 0, 0, w, h);
  }
  ctx.globalAlpha = 1;
}

// Distance from point p to the line through points `pts`.
function lineDistance([x, y], pts) {
  let best = Math.hypot(x - pts[0][0], y - pts[0][1]);
  for (let i = 1; i < pts.length; i++) {
    const [ax, ay] = pts[i - 1], [bx, by] = pts[i], dx = bx - ax, dy = by - ay;
    const t = clamp(((x - ax) * dx + (y - ay) * dy) / (dx * dx + dy * dy || 1), 0, 1);
    best = Math.min(best, Math.hypot(x - ax - t * dx, y - ay - t * dy));
  }
  return best;
}

// The topmost brush stroke that is highlighted at photo point p (so not
// where the eraser has been since), or -1.
function strokeAt(p) {
  const strokes = st().keep, under = (k) => lineDistance(p, k.points) <= k.width / 2;
  for (let i = strokes.length - 1; i >= 0; i--) {
    if (strokes[i].erase) { if (under(strokes[i])) return -1; continue; }
    if (under(strokes[i])) return i;
  }
  return -1;
}

// A brush or eraser gesture ends. A click selects the stroke under it (or
// unselects); otherwise it is a new stroke.
function endKeep(d) {
  if (!d.moved) {
    const hit = strokeAt(d.pts[0]);
    if (hit >= 0 || picked >= 0) {
      picked = hit === picked ? -1 : hit;
      showStrokes(); draw();
      return;
    }
  }
  const r1 = (v) => Math.round(v * 10) / 10;
  // The eraser only has something to do after a brush stroke.
  if (d.erase && !st().keep.some((k) => !k.erase)) { draw(); return; }
  st().keep.push({ width: Math.max(r1(d.width), 1), erase: d.erase,
                   points: (d.moved ? d.pts : d.pts.slice(0, 1)).map(([x, y]) => [r1(x), r1(y)]) });
  picked = -1;
  keepChanged();
}

function deleteStroke(i) {
  const strokes = st().keep;
  strokes.splice(i, 1);
  while (strokes.length && strokes[0].erase) strokes.shift();  // nothing left for these to erase
  picked = hoverKeep = -1;
  keepChanged();
}

function keepChanged() { showStrokes(); draw(); schedulePreview(); scheduleOptimize(); }

function showStrokes() {
  const ul = $("strokes");
  ul.innerHTML = "";
  if (!st()) return;
  let n = 0;
  st().keep.forEach((k, i) => {
    if (k.erase) return;
    const li = document.createElement("li");
    const xs = k.points.map((p) => p[0]), ys = k.points.map((p) => p[1]);
    const size = `${Math.round(Math.max(...xs) - Math.min(...xs) + k.width)} × ${Math.round(Math.max(...ys) - Math.min(...ys) + k.width)} px`;
    li.innerHTML = `<span>Stroke ${++n} · ${size}</span>`;
    if (i === picked) li.classList.add("picked");
    const del = document.createElement("button");
    del.textContent = "×";
    del.title = "Delete this stroke";
    del.onclick = (e) => { e.stopPropagation(); deleteStroke(i); };
    li.appendChild(del);
    li.onclick = () => { picked = picked === i ? -1 : i; showStrokes(); draw(); };
    li.onmouseenter = () => { hoverKeep = i; draw(); };
    li.onmouseleave = () => { hoverKeep = -1; draw(); };
    ul.appendChild(li);
  });
  if (!n) ul.innerHTML = '<li class="none">Nothing highlighted: the whole photo is kept</li>';
  $("keep-delete").disabled = picked < 0;
  $("keep-clear").disabled = !n;
  $("optimize").disabled = !n;
}

function setBrush(v) {
  if (!Number.isFinite(v)) v = brushSize;
  brushSize = Math.round(clamp(v, Number($("brush").min), Number($("brush").max)));
  $("brush").value = brushSize;
  if (document.activeElement !== $("brush-n")) $("brush-n").value = brushSize;
  draw();
}
$("brush").addEventListener("input", (e) => setBrush(Number(e.target.value)));
$("brush-n").addEventListener("change", (e) => setBrush(e.target.value === "" ? NaN : Number(e.target.value)));
$("keep-delete").onclick = () => { if (st() && picked >= 0) deleteStroke(picked); };
$("keep-clear").onclick = () => { if (!st()) return; st().keep = []; picked = hoverKeep = -1; keepChanged(); };
$("optimize").onclick = () => { if (st()) scheduleOptimize(true); };

// Settings from the highlights: after each change to them (if the box is
// ticked) or on request, ask the server for the settings that suit what is
// highlighted, and take them over. The change of the highlights and of the
// settings is one step to undo.
let optimizing = false, optTimer = null, optCtrl = null;

function cancelOptimize() {
  clearTimeout(optTimer);
  if (optCtrl) optCtrl.abort();
  optCtrl = null;
  optimizing = false;
}

function scheduleOptimize(asked) {
  cancelOptimize();
  if (!asked && !$("auto-opt").checked) return;
  if (!st().keep.some((k) => !k.erase)) { $("opt-note").textContent = ""; return; }
  optimizing = true;
  optTimer = setTimeout(optimize, asked ? 0 : 250);
}

async function optimize() {
  const ctrl = optCtrl = new AbortController(), name = current;
  try {
    const res = await fetch("/api/optimize", {
      method: "POST", headers: { "Content-Type": "application/json" },
      body: JSON.stringify(request()), signal: ctrl.signal,
    });
    const data = await res.json();
    if (!res.ok) throw new Error(data.error);
    if (name !== current || ctrl.signal.aborted) return;
    Object.assign(st().settings, data.settings);
    const [lo, hi] = areaWindow(), a = st().settings.min_area;
    if (a < lo || a > hi) st().win = [Math.min(lo, a), Math.max(hi, a)];
    $("opt-note").textContent = "Set " + Object.entries(data.settings).map(([k, v]) => `${k.replace("_", " ")} to ${v}`).join(" and ") + `: ${data.what}.`;
    showSettings(true); drawHist(); schedulePreview(); scheduleHist();
  } catch (e) {
    if (e.name !== "AbortError" && name === current) $("opt-note").textContent = "No settings from the highlights: " + e.message + ".";
  } finally {
    if (optCtrl === ctrl) { optCtrl = null; optimizing = false; }
  }
}

// ---- Pen ------------------------------------------------------------------
// Strokes drawn over the cleaned image, in the order they were made:
// {width, color, points, erase}, the width and centre line in photo pixels
// (so they stay on what they were drawn on when the crop changes) and the
// colour as "#rrggbb". One with `erase` is of the eraser and takes away from
// the strokes before it. They are drawn here, on both images; the server
// draws them into the image only when it is committed.

const PEN_KEY = "edit_image.pen";  // what the browser remembers: palette, colour, sizes
const defaultPalette = () => [1, 2, 3, 4, 5, 6, 7, 8].map((i) => themeColor("--pen-" + i));
let palette = defaultPalette();
let penColor = 0;               // index into palette
let penTool = "pen";            // "pen", "eraser" or "select"
const penSizes = { pen: 8, eraser: 40 };  // widths in photo pixels
const pickedPen = new Set();    // pen strokes selected (indexes into st().pen)

(function loadPen() {
  try {
    const saved = JSON.parse(localStorage.getItem(PEN_KEY)) || {};
    const isColour = (c) => typeof c === "string" && /^#[0-9a-f]{6}$/i.test(c);
    if (Array.isArray(saved.palette) && saved.palette.length === palette.length && saved.palette.every(isColour)) palette = saved.palette;
    if (Number.isInteger(saved.color) && saved.color >= 0 && saved.color < palette.length) penColor = saved.color;
    for (const k of Object.keys(penSizes)) if (Number.isFinite(saved.sizes && saved.sizes[k])) penSizes[k] = clamp(Math.round(saved.sizes[k]), 1, 300);
  } catch (e) {}  // nothing remembered, or no storage: the defaults
})();

function savePen() {
  try { localStorage.setItem(PEN_KEY, JSON.stringify({ palette, color: penColor, sizes: penSizes })); } catch (e) {}
}

const toolSize = () => penSizes[penTool === "eraser" ? "eraser" : "pen"];

function setToolSize(v) {
  const which = penTool === "eraser" ? "eraser" : "pen";
  if (Number.isFinite(v)) penSizes[which] = Math.round(clamp(v, 1, 300));
  $("pen-size-label").textContent = `${which} size (px of the image)`;
  $("pen-size").value = penSizes[which];
  if (document.activeElement !== $("pen-size-n")) $("pen-size-n").value = penSizes[which];
  savePen();
  draw();
}

function setPenTool(t) {
  penTool = t;
  for (const b of $("pen-tool").querySelectorAll("button")) b.setAttribute("aria-pressed", b.dataset.tool === t);
  setToolSize();
  setMode("pen");
}

function showPalette() {
  const box = $("palette");
  box.innerHTML = "";
  palette.forEach((c, i) => {
    const b = document.createElement("button");
    b.type = "button"; b.className = "swatch"; b.title = c;
    b.style.setProperty("--c", c);
    b.setAttribute("aria-pressed", i === penColor);
    b.setAttribute("aria-label", "Colour " + (i + 1));
    b.onclick = () => {
      penColor = i;
      savePen(); showPalette();
      // Selected strokes take the colour.
      if (st() && pickedPen.size) {
        for (const k of pickedPen) if (st().pen[k] && !st().pen[k].erase) st().pen[k].color = c;
        penChanged();
      }
    };
    box.appendChild(b);
  });
  $("pen-color").value = palette[penColor];
}

// The topmost pen stroke at photo point p (within a few screen pixels), or -1.
function penAt(p) {
  const strokes = st().pen, slack = 4 / view.s;
  for (let i = strokes.length - 1; i >= 0; i--) {
    if (!strokes[i].erase && lineDistance(p, strokes[i].points) <= strokes[i].width / 2 + slack) return i;
  }
  return -1;
}

// The pen strokes over pane `name` (`to` takes photo points to its screen),
// through a layer of their own that the eraser's strokes cut into.
const penLayers = { orig: document.createElement("canvas"), clean: document.createElement("canvas") };

function drawPen(ctx, c, w, h, dpr, to, name) {
  const strokes = drag && drag.kind === "pen"
    ? [...st().pen, { width: drag.width, color: drag.color, erase: drag.erase, points: drag.pts }] : st().pen;
  if (!strokes.length) return;
  const layer = penLayers[name];
  if (layer.width !== c.width || layer.height !== c.height) { layer.width = c.width; layer.height = c.height; }
  const g = layer.getContext("2d");
  g.setTransform(dpr, 0, 0, dpr, 0, 0);
  g.globalCompositeOperation = "source-over";
  g.clearRect(0, 0, c.width, c.height);
  g.lineCap = g.lineJoin = "round";
  const path = (target, k) => {
    const pts = k.points.map(to);
    target.beginPath();
    target.moveTo(...pts[0]);
    for (const p of pts.slice(1)) target.lineTo(...p);
    if (pts.length === 1) target.lineTo(pts[0][0] + 0.01, pts[0][1]);  // a dot
  };
  for (const k of strokes) {
    g.globalCompositeOperation = k.erase ? "destination-out" : "source-over";
    g.strokeStyle = k.erase ? themeColor("--page") : k.color;
    g.lineWidth = k.width * view.s;
    path(g, k);
    g.stroke();
  }
  ctx.drawImage(layer, 0, 0, w, h);
  // Selected strokes: a dashed line along them.
  ctx.lineCap = ctx.lineJoin = "round";
  for (const i of pickedPen) {
    if (!st().pen[i]) continue;
    path(ctx, st().pen[i]);
    ctx.setLineDash([]); ctx.strokeStyle = themeColor("--page"); ctx.lineWidth = 3.5; ctx.stroke();
    ctx.setLineDash([5, 4]); ctx.strokeStyle = themeColor("--handle"); ctx.lineWidth = 1.5; ctx.stroke();
  }
  ctx.setLineDash([]);
  ctx.lineCap = "butt"; ctx.lineJoin = "miter";
}

// A pen or eraser gesture ends: a new stroke (a click is a dot).
function endPen(d) {
  const r1 = (v) => Math.round(v * 10) / 10;
  // The eraser only has something to do after a pen stroke.
  if (d.erase && !st().pen.some((k) => !k.erase)) { draw(); return; }
  st().pen.push({ width: d.width, erase: d.erase, ...(d.erase ? {} : { color: d.color }),
                  points: d.pts.map(([x, y]) => [r1(x), r1(y)]) });
  pickedPen.clear();
  penChanged();
}

// A selection gesture ends: a click picks the stroke under it, a drag those
// with a point in its box. With Ctrl, they are added to (or, by a click,
// taken from) the selection.
function endPick(d) {
  if (!d.add) pickedPen.clear();
  if (Math.hypot(d.at[0] - d.m[0], d.at[1] - d.m[1]) < 4) {
    const hit = penAt(paneFrom(d.pane)(...d.m));
    if (hit >= 0 && d.add && pickedPen.has(hit)) pickedPen.delete(hit);
    else if (hit >= 0) pickedPen.add(hit);
  } else {
    const to = paneTo(d.pane);
    const x0 = Math.min(d.m[0], d.at[0]), x1 = Math.max(d.m[0], d.at[0]);
    const y0 = Math.min(d.m[1], d.at[1]), y1 = Math.max(d.m[1], d.at[1]);
    st().pen.forEach((k, i) => {
      if (!k.erase && k.points.some((p) => { const [x, y] = to(p); return x >= x0 && x <= x1 && y >= y0 && y <= y1; })) pickedPen.add(i);
    });
  }
  showPen(); draw();
}

function deletePen(which) {
  const gone = new Set(which), strokes = st().pen.filter((_, i) => !gone.has(i));
  while (strokes.length && strokes[0].erase) strokes.shift();  // nothing left for these to erase
  st().pen = strokes.some((k) => !k.erase) ? strokes : [];
  pickedPen.clear();
  penChanged();
}

// The pen strokes are drawn here, so the cleaned image need not be made again.
// Each change to them is a step of its own to undo.
function penChanged() { showPen(); draw(); recordHistory(); }

function showPen() {
  if (!st()) return;
  for (const i of [...pickedPen]) if (!st().pen[i] || st().pen[i].erase) pickedPen.delete(i);
  const n = st().pen.filter((k) => !k.erase).length;
  $("pen-info").textContent = (n ? `${n} stroke${n === 1 ? "" : "s"}` : "No pen strokes") +
    (pickedPen.size ? ` · ${pickedPen.size} selected` : "");
  $("pen-delete").disabled = !pickedPen.size;
  $("pen-clear").disabled = !st().pen.length;
}

for (const b of $("pen-tool").querySelectorAll("button")) b.onclick = () => setPenTool(b.dataset.tool);
$("pen-size").addEventListener("input", (e) => setToolSize(Number(e.target.value)));
$("pen-size-n").addEventListener("change", (e) => setToolSize(e.target.value === "" ? NaN : Number(e.target.value)));
$("pen-color").addEventListener("input", (e) => {
  palette[penColor] = e.target.value.toLowerCase();
  savePen();
  const b = $("palette").children[penColor];
  if (b) { b.style.setProperty("--c", palette[penColor]); b.title = palette[penColor]; }
});
$("palette-reset").onclick = () => { palette = defaultPalette(); savePen(); showPalette(); };
$("pen-delete").onclick = () => { if (st() && pickedPen.size) deletePen([...pickedPen]); };
$("pen-clear").onclick = () => { if (!st()) return; st().pen = []; pickedPen.clear(); penChanged(); };

// Straighten: -45..45 degrees on top of the 90-degree turns.
function setStraighten(v) {
  if (!st()) return;
  if (!Number.isFinite(v)) { showCrop(); return; }
  setAngle(90 * Math.round(st().angle / 90) + clamp(v, -45, 45));
}
$("straighten").addEventListener("input", (e) => setStraighten(Number(e.target.value)));
$("straighten-n").addEventListener("change", (e) => setStraighten(e.target.value === "" ? NaN : Number(e.target.value)));
$("straighten-n").addEventListener("keydown", (e) => {
  if (e.key === "Enter") setStraighten(Number(e.target.value));
  else if (e.key === "Escape") { e.target.blur(); showCrop(); }
});
$("rot-left").onclick = () => { if (st()) setAngle(st().angle - 90, true); };
$("rot-right").onclick = () => { if (st()) setAngle(st().angle + 90, true); };

// ---- Undo and redo --------------------------------------------------------
// Each figure keeps snapshots of what the user edits: settings, min-area
// window, highlights, erase areas, pen strokes, crop and rotation (not zoom or pan). Changes are
// recorded once they settle (a slider drag, a burst of wheel notches or a
// mouse drag is one step); `last` is the state at the latest step.

let historyTimer = null;
let quietHistory = false;  // changes the app makes on its own, not steps

function snapshot(s = st()) {
  return JSON.parse(JSON.stringify({ settings: s.settings, win: s.win, angle: s.angle,
                                     crop: s.crop, erase: s.erase, keep: s.keep, pen: s.pen }));
}

const sameSnap = (a, b) => JSON.stringify(a) === JSON.stringify(b);

function noteChange() {
  if (quietHistory || !st()) return;
  clearTimeout(historyTimer);
  historyTimer = setTimeout(recordHistory, 400);
}

function recordHistory() {
  clearTimeout(historyTimer);
  historyTimer = null;
  if (!st()) return;
  if (drag || histDrag || optimizing) { historyTimer = setTimeout(recordHistory, 400); return; }
  const h = st().history, now = snapshot();
  if (sameSnap(now, h.last)) return;
  h.undo.push(h.last);
  if (h.undo.length > 200) h.undo.shift();
  h.redo = [];
  h.last = now;
}

function applySnapshot(snap) {
  const s = st(), turned = s.angle !== snap.angle;
  Object.assign(s, JSON.parse(JSON.stringify(snap)));
  hover = picked = hoverKeep = -1;
  pickedPen.clear();
  quietHistory = true;
  try {
    showSettings(true); showShapes(); showStrokes(); showPen(); showCrop();
    if (turned) fit(); else draw();
    drawHist(); schedulePreview(); scheduleHist();
  } finally {
    quietHistory = false;
  }
}

function undoRedo(redo) {
  if (!st() || drag || histDrag) return;
  cancelOptimize();
  recordHistory();  // pending changes become a step first
  const h = st().history, from = redo ? h.redo : h.undo, to = redo ? h.undo : h.redo;
  if (!from.length) { setStatus(redo ? "Nothing to redo" : "Nothing to undo"); return; }
  to.push(h.last);
  h.last = from.pop();
  applySnapshot(h.last);
  setStatus(redo ? "Redone" : "Undone");
}

document.addEventListener("keydown", (e) => {
  if (!(e.ctrlKey || e.metaKey) || e.altKey) return;
  const k = e.key.toLowerCase();
  if (k !== "z" && k !== "y") return;
  if (e.target.matches && e.target.matches("input[type=number]")) return;  // the box's own text undo
  e.preventDefault();
  undoRedo(k === "y" || e.shiftKey);
});

// ---- Server calls ---------------------------------------------------------

function request() {
  const s = st();
  return {
    name: current, settings: s.settings,
    erase: s.erase.filter((x) => x.box).map((x) => x.box),
    erase_lassos: s.erase.filter((x) => x.lasso).map((x) => x.lasso),
    keep_strokes: s.keep, pen_strokes: s.pen,
    crop_quad: effectiveQuad(), angle: s.angle,
    gui: { min_area_window: s.win, crop_angle: s.angle },
  };
}

// Editing state from what a figure was committed with (`saved`, from the
// server, already made valid for this version), or the defaults if null.
function stateFrom(saved) {
  const settings = {};
  for (const [k, s] of Object.entries(spec)) {
    const v = saved && saved.settings[k];
    settings[k] = (isChoice(k) ? s.choices.includes(v) : typeof v === "number") ? v : s.default;
  }
  const w = saved && saved.gui.min_area_window;
  const win = Array.isArray(w) && w.length === 2 && w.every(Number.isFinite) && w[0] < w[1]
    ? [w[0], w[1]] : null;
  const quad = saved && saved.crop_quad;
  const a = quad && saved.gui.crop_angle;
  return {
    settings, win, saved,
    angle: Number.isFinite(a) ? normAngle(a) : 0,
    crop: quad ? quad.map((p) => p.slice()) : saved && saved.crop ? boxQuad(saved.crop) : null,
    erase: saved ? [...saved.erase.map((b) => ({ box: b.slice() })),
                    ...(saved.erase_lassos || []).map((p) => ({ lasso: p.map((q) => q.slice()) }))] : [],
    keep: saved ? (saved.keep_strokes || []).map((k) => ({ width: k.width, erase: !!k.erase, points: k.points.map((p) => p.slice()) })) : [],
    pen: saved ? (saved.pen_strokes || []).map((k) => ({ width: k.width, erase: !!k.erase, ...(k.erase ? {} : { color: k.color }), points: k.points.map((p) => p.slice()) })) : [],
  };
}

function showSaved() {
  if (!st()) return;
  const saved = st().saved;
  $("revert").disabled = !saved;
  $("result").textContent = !saved ? "Not committed yet."
    : "Last committed" + (saved.committed ? ` ${new Date(saved.committed).toLocaleString()}.` : ".");
}

// ---- The cleaned image ------------------------------------------------------
// The server makes only the part of the cleaned image that shows (and some
// more around it), no finer than the screen, which is much faster than all
// of it. So a new one is also needed when zooming in or panning shows more.
// One request is under way at a time: a change meanwhile is asked for as
// soon as it is back, with whatever the state is then.

let busy = false, wanted = false, viewTimer = null;
let askedView = null;  // the view the latest request was for

// What of the cleaned image for crop quad `quad` shows in its pane: the scale
// (device pixels per image pixel) and the box of it in view, in its pixels.
function viewOf(quad) {
  const g = outGeom(quad), r = canvases.clean.getBoundingClientRect(), s = view.s;
  const x0 = clamp(-g.rect[0] / s, 0, g.size[0]), x1 = clamp((r.width - g.rect[0]) / s, 0, g.size[0]);
  const y0 = clamp(-g.rect[1] / s, 0, g.size[1]), y1 = clamp((r.height - g.rect[1]) / s, 0, g.size[1]);
  return { scale: s * (window.devicePixelRatio || 1), box: [x0, y0, x1, y1].map(Math.round) };
}

// Whether the view shows more of the cleaned image than there is of it:
// parts that were out of view, or finer detail.
function viewStale() {
  if (!st() || !origImg || !view || !cleanImg || busy || wanted) return false;
  if (JSON.stringify(effectiveQuad()) !== JSON.stringify(cleanQuad)) return false;  // one is on its way
  const v = viewOf(cleanQuad), [x0, y0, x1, y1] = v.box, [rx0, ry0, rx1, ry1] = cleanRegion;
  if (x1 <= x0 || y1 <= y0 || JSON.stringify(v) === askedView) return false;
  const k = (rx1 - rx0) / cleanImg.width, want = Math.max(1, Math.floor(1 / v.scale));
  return x0 < rx0 || y0 < ry0 || x1 > rx1 || y1 > ry1 || want < Math.round(k);
}

// `step`: the change is one to undo (not just more of the same image).
function schedulePreview(step = true) {
  if (step) noteChange();
  wanted = true;
  if (!busy) setTimeout(preview, 0);
}

async function preview() {
  if (busy || !wanted || !st() || !origImg || !view) return;
  busy = true; wanted = false;
  const name = current, body = request();
  body.view = viewOf(body.crop_quad);
  askedView = JSON.stringify(body.view);
  setStatus("Updating…");
  try {
    const res = await fetch("/api/preview", {
      method: "POST", headers: { "Content-Type": "application/json" },
      body: JSON.stringify(body),
    });
    if (!res.ok) throw new Error((await res.json()).error);
    // (A server started before it sent only a part answers with the whole image.)
    const numbers = (h) => res.headers.get(h) && res.headers.get(h).split(",").map(Number);
    const region = numbers("X-Region"), size = numbers("X-Size");
    const img = await createImageBitmap(await res.blob());
    if (name === current) {
      cleanImg = img; cleanQuad = body.crop_quad;
      cleanSize = size || [img.width, img.height]; cleanRegion = region || [0, 0, img.width, img.height];
      draw();
      if (!wanted) setStatus("Up to date");
    }
  } catch (e) {
    if (name === current) setStatus("Error: " + e.message);
  } finally {
    busy = false;
    if (wanted) preview();
  }
}

function showAll() {
  showSettings(true); showShapes(); showStrokes(); showPen(); showCrop(); showSaved();
}

async function selectFigure(name) {
  const token = ++selectToken;
  if (historyTimer) recordHistory();  // file a pending step under its own figure
  if (!perFigure[name]) {
    // First visit this session: start from what it was committed with.
    let saved = null;
    try {
      saved = await (await api("/api/saved/" + encodeURIComponent(name))).json();
    } catch (e) {
      setStatus("Could not load saved settings: " + e.message);
    }
    if (token !== selectToken) return;
    perFigure[name] = stateFrom(saved);
    perFigure[name].history = { undo: [], redo: [], last: snapshot(perFigure[name]) };
  }
  if (token !== selectToken) return;
  cancelOptimize();
  current = name;
  hover = picked = hoverKeep = -1;
  pickedPen.clear();
  origImg = cleanImg = cleanQuad = cleanSize = cleanRegion = null;
  $("opt-note").textContent = "";
  $("figure").value = name;
  showAll();
  draw(); drawHist();
  setStatus("Loading…");
  const res = await api("/api/original/" + encodeURIComponent(name));
  const img = await createImageBitmap(await res.blob());
  if (name !== current) return;
  origImg = img;
  showCrop();
  fit();
  schedulePreview(false);
  loadHist();
}

$("figure").addEventListener("change", (e) => { if (e.target.value) selectFigure(e.target.value); });

$("reset").onclick = () => {
  if (!st()) return;
  for (const [k, s] of Object.entries(spec)) st().settings[k] = s.default;
  st().win = null;
  showSettings(true); drawHist(); schedulePreview(); scheduleHist();
};

$("revert").onclick = () => {
  if (!st() || !st().saved) return;
  cancelOptimize();
  perFigure[current] = { ...stateFrom(st().saved), history: st().history };
  hover = picked = hoverKeep = -1;
  pickedPen.clear();
  showAll(); fit(); drawHist(); schedulePreview(); scheduleHist();
};

$("clear").onclick = () => { if (!st()) return; st().erase = []; hover = -1; shapesChanged(); };

$("crop-clear").onclick = () => { if (!st()) return; st().crop = null; st().angle = 0; fit(); cropChanged(); };

$("crop-ink").onclick = async () => {
  const name = current;
  if (!st()) return;
  try {
    const { quad } = await (await api("/api/inkbox", request())).json();
    if (name !== current) return;
    if (!quad) { setStatus("No ink to crop to"); return; }
    st().crop = quad.map(roundPt);
    cropChanged();
  } catch (e) {
    setStatus("Error: " + e.message);
  }
};

$("commit").onclick = async () => {
  const btn = $("commit");
  if (!st()) return;
  const name = current;
  btn.disabled = true;
  btn.textContent = "Committing…";
  try {
    const data = await (await api("/api/commit", request())).json();
    perFigure[name].saved = data.saved;
    if (data.name !== name) {
      // A photo that was not a PNG is now its cleaned PNG: the same image, renamed.
      perFigure[data.name] = perFigure[name];
      delete perFigure[name];
      if (hist && hist.name === name) hist.name = data.name;
      if (current === name) current = data.name;
    }
    figures = data.figures; showFigures();
    if (current === data.name) showSaved();
    setStatus(data.message.split(". ")[0] + ".", data.message);
  } catch (e) {
    setStatus("Commit failed: " + e.message, e.message);
  } finally {
    btn.disabled = false;
    btn.textContent = "Commit";
  }
};

$("quit").onclick = async () => {
  stopped = true;
  try { await api("/api/quit", {}); } catch (e) {}
  document.body.className = "";
  document.body.innerHTML = '<header class="top"><div><h1>Edit image</h1><p class="meta">Stopped. You can close this tab.</p></div></header>';
};

(async function init() {
  try {
    const data = await (await api("/api/state")).json();
    spec = data.settings; figures = data.figures;
    buildSettings(); showFigures(); showStrokes(); setBrush(brushSize);
    showPalette(); setToolSize();
    setInterval(pollFigures, 2000);
    if (!figures.length) { setStatus("No images here yet. Any that appear are listed."); return; }
    await selectFigure(figures.some((f) => f.name === data.start) ? data.start : figures[0].name);
  } catch (e) {
    setStatus("Error: " + e.message);
  }
})();
