"use strict";
const $ = (id) => document.getElementById(id);
const canvases = { orig: $("orig"), clean: $("clean") };

// Photo coordinates are pixels of the original photo, (0, 0) at its top-left
// corner. A crop quad is four photo points: the output's top-left, top-right,
// bottom-right and bottom-left corners. `angle` is how far the output is the
// photo turned clockwise (in degrees): the original is shown as it is, with
// the crop box turned on it the other way; the scanned image is upright.

let spec = {};            // setting name -> {default, min, max, step, help} or {default, choices, help}
let figures = [];         // [{name, cleaned, modified, added, size}], by name
// How the list of them is sorted: by what, and whether the other way around.
// Each starts with what is looked for first: the newest, A, the largest.
const SORTS = {
  modified: ["Modified", "Modified Date", '<circle cx="10" cy="10" r="6.5"/><path d="M10 6.5V10l2.500 1.500"/>'],
  added: ["Added", "Added Date", '<rect x="3.500" y="4.500" width="13" height="12" rx="1.500"/><path d="M3.500 8.500h13M7 3v3M13 3v3"/>'],
  name: ["Name", "Name", '<path d="M3.500 15.500l3.500-10 3.500 10M4.700 12.500h4.600M12 9.500h4.500l-4.500 6h4.500"/>'],
  size: ["Size", "Size", '<path d="M4 16V11M8 16V8M12 16V5.500M16 16V3.500"/>'],
};
let sortBy = "modified", sortReversed = false;
let newFigures = false;   // whether an image has appeared that "Latest" has not opened yet
let current = null;       // current figure name
// name -> {settings, win, saved, angle, crop: quad or null,
//          erase: [{box: [x0, y0, x1, y1]} or {lasso: [[x, y], ...]}],
//          hl: [{width, points: [[x, y], ...], erase}] (highlight strokes, see Highlights),
//          own, todo, notes: the settings of the highlighted parts (see there),
//          keepAreas: [[[x, y], ...]] (see Keep areas), legacy: strokes like hl (see there),
//          pen: [{width, color, points: [[x, y], ...], erase}] (pen strokes, see Pen),
//          moves: [{points: [[x, y], ...], matrix} or {points, erase}] (see Move areas),
//          history: {undo, redo, last} (see Undo and redo)}
const perFigure = {};
let selectToken = 0;      // latest figure selection, to drop stale ones
let origImg = null, cleanImg = null;
// What cleanImg shows: the effective crop quad it was made with, the size of
// the whole cleaned image and the part [x0, y0, x1, y1] of it that cleanImg is
// (the server sends only what is in view, no finer than the screen).
let cleanQuad = null, cleanSize = null, cleanRegion = null;
let view = null;          // {s, tx, ty}: screen = s * (p - centre) + t (CSS pixels)
let drag = null;          // active pointer gesture
let hover = -1;           // erase area highlighted from the list
// It starts as "pan" in a new page, and stays what it is when the page is
// reloaded (sessionStorage: of this tab only).
const MODES = ["pan", "select", "crop", "hl", "pen", "erase", "keep", "move"];
// The key of each. (Escape is Pan's too, from any other tool: see the keys.)
const TOOL_KEYS = { p: "pan", x: "select", c: "crop", h: "hl", d: "pen", e: "erase", k: "keep", m: "move" };
let modeNow = "pan";     // what dragging on the images does: "pan", "select", "crop", "hl" (highlight), "pen", "erase", "keep" or "move"
// The Select and Move tools both have the frame that moves, scales and turns what is selected.
const moving = (m = modeNow) => m === "move" || m === "select";
// What is drawn around what to select, to keep, to erase and to move: "rect",
// "ellipse" or "lasso" (to select: "rect" or "lasso"). To erase, it can be
// "eraser" instead: a brush that rubs out pen strokes and highlights.
const shapes = { select: "rect", keep: "lasso", erase: "lasso", move: "lasso" };
let hoverKeep = -1;       // keep area pointed at in the list (-2: the strokes of before)
let pickedErase = -1;     // erase area selected (index into eraseItems())
let pickedKeep = -1;      // keep area selected (index into st().keepAreas)
let copied = null;        // what Ctrl+C took (see Move areas)
let pickedMove = -1;      // moved area selected (index into st().moves)
let pickedLink = -1;      // added image selected (index into st().links), instead
let hoverLink = -1;       // added image pointed at in the list
let pendingArea = null;   // {points, matrix}: an area drawn in Move mode, not moved yet
let hoverMove = -1;       // moved area pointed at in the list
let hlKind = "add";       // what the Highlight tool paints: "add" or "sub" (see Highlights)
let glow = false;         // whether the highlights show how far they fade out
let viewBg = "white";     // what transparency is shown on: "white" or "checker"
// The brushes: the highlighter ("hl"), the pen and the eraser. Their widths,
// in photo pixels: a brush covers as much of the image at any zoom. And how
// far their strokes fade out around the edge, in percent of the width.
const sizes = { hl: 160, pen: 8, eraser: 60 };
const SIZES = { hl: [4, 1000], pen: [1, 300], eraser: [2, 1000] };
const feathers = { hl: 20, pen: 0, eraser: 0 };  // (the eraser is hard: it has none to set)
let rubKind = "pixels";   // what the eraser rubs out: "pixels" (of the image) or "strokes" (of pen and highlighter)
// What shows over the scanned image with every tool (see the View menu): the
// highlights, the erase, keep and moved areas' outlines, the pen strokes and
// the added images. What does not, still shows with its own tool.
const VIEW_ITEMS = [["hl", "Highlights"], ["erase", "Erase areas"], ["keep", "Keep areas"], ["move", "Moved areas"],
                    ["pen", "Pen strokes"], ["links", "Added images"]];
const vis = { hl: false, erase: true, keep: true, move: false, pen: true, links: true };
let multi = [];           // what the Select tool has selected, but pen strokes: [{kind, i}] (see Select)
let batching = false;     // several changes that are one step to undo
let picked = -1;          // highlight stroke selected (index into st().hl)
let hoverHl = -1;       // highlight stroke pointed at in the list
let pointer = null;       // where the mouse is over an image (CSS pixels)
let pointerPane = null;   // ... and which one: "orig" or "clean"

function st() { return perFigure[current]; }

// The status line, by the title: one line, with the whole of a longer text as
// its tooltip. It is empty when there is nothing to say: a message goes
// again after a while, unless something is wrong (`stays`).
let statusTimer = null;
function setStatus(text, more = "", stays = /^(Error|Could not|No images)/.test(text)) {
  $("status").textContent = text; $("status").dataset.tip = more;
  clearTimeout(statusTimer);
  if (text && !stays) statusTimer = setTimeout(() => setStatus(""), 8000);
}

// A colour of the theme (see theme.css and style.css), for drawing on a canvas.
// (Each is read once: the theme does not change while the page is open, and
// a drawing asks for the same few of them many times over.)
const themeColors = new Map();
function themeColor(name) {
  let c = themeColors.get(name);
  if (c === undefined) themeColors.set(name, c = getComputedStyle(document.documentElement).getPropertyValue(name).trim());
  return c;
}

// An image that is not shown any more gives its memory back at once.
const shut = (img) => { if (img && img.close) img.close(); };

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

// Settings with `choices` (such as background) are a .seg of buttons, after
// the view's; the others are numbers, with a slider. What a setting is for
// is the help of the "i" after its name.
const esc = (t) => String(t).replace(/&/g, "&amp;").replace(/"/g, "&quot;").replace(/</g, "&lt;");
const infoHtml = (tip, id) => `<button type="button" class="info"${id ? ` id="${id}"` : ""} aria-label="Help" data-tip="${esc(tip)}"></button>`;

// The help of an .info (see theme.css) shows in #tip while it is pointed at
// or has focus; so does what anything else says of itself (its data-tip too:
// nothing on the page has a `title`, whose tooltip is the browser's own and
// looks otherwise), after the mouse has been on it for a moment. A tip
// starts with the shortcut of what it is on, if that has one, in parentheses;
// with several, all of them, with commas between: "(P, Esc) ...".
// (#tip is a popover: in the top layer, where an open dialog is, and shown
// again each time, so over the dialog too.)
function showTip(el) {
  const tip = $("tip");
  if (tip.matches(":popover-open")) tip.hidePopover();
  if (!el || !el.isConnected) { tip.hidden = true; return; }
  tip.textContent = el.dataset.tip;
  tip.hidden = false;
  tip.showPopover();
  const r = el.getBoundingClientRect(), w = tip.offsetWidth, h = tip.offsetHeight;
  if (el.matches("li") && r.right + 8 + w <= window.innerWidth - 8) {
    // (Of an entry of a list: beside it, clear of the entries after it.)
    tip.style.left = r.right + 8 + "px";
    tip.style.top = clamp(r.top, 8, window.innerHeight - h - 8) + "px";
    return;
  }
  tip.style.left = clamp(r.left + r.width / 2 - w / 2, 8, window.innerWidth - w - 8) + "px";
  tip.style.top = (r.bottom + 8 + h > window.innerHeight - 8 ? r.top - h - 8 : r.bottom + 8) + "px";
}
let tipTimer = 0;
document.addEventListener("mouseover", (e) => {
  const el = e.target.closest ? e.target.closest('[data-tip]:not([data-tip=""])') : null;
  clearTimeout(tipTimer);
  if (el && !el.matches(".info")) { if ($("tip").hidden) tipTimer = setTimeout(() => showTip(el), 500); else showTip(el); }
  else showTip(el);
});
document.addEventListener("pointerdown", () => { clearTimeout(tipTimer); showTip(null); }, true);
document.addEventListener("focusin", (e) => { if (e.target.matches && e.target.matches(".info")) showTip(e.target); });
document.addEventListener("focusout", () => showTip(null));
const isChoice = (key) => Array.isArray(spec[key].choices);

function buildChoices() {
  const box = $("choices");
  box.innerHTML = "";
  for (const [key, s] of Object.entries(spec)) {
    if (!isChoice(key)) continue;
    const name = key === "background" ? "Output" : key.replace("_", " ");
    box.insertAdjacentHTML("beforeend", `<span class="lbl">${name}${infoHtml(s.help, key === "background" ? "output-info" : "")}</span>
      <span class="seg" id="c-${key}" role="group" aria-label="${name}">${s.choices.map((c) =>
        `<button type="button" data-value="${c}" data-label="${c[0].toUpperCase() + c.slice(1)}" aria-pressed="false">${c[0].toUpperCase() + c.slice(1)}</button>`).join("")}</span>`);
    for (const b of $("c-" + key).children) {
      b.onclick = () => {
        if (!st() || st().settings[key] === b.dataset.value) return;
        st().settings[key] = b.dataset.value;
        showSettings(); schedulePreview();
      };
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
    const help = s.help + (key === "min_area" ? "; the slider steps through the blob sizes present" : "");
    div.innerHTML = `<div class="field-head"><span class="lbl"><label for="s-${key}">${key.replace("_", " ")}</label>${infoHtml(help[0].toUpperCase() + help.slice(1) + ".")}</span>
        <input type="number" id="n-${key}" step="${s.step}" data-tip="Type a value, then Enter"></div>
      <input type="range" id="s-${key}" min="${s.min}" max="${s.max}" step="${s.step}">
      ${key === "min_area" ? `<canvas id="hist" data-tip="Drag to set the slider's range; drag the range to move it, or its edges to resize it. Double-click for the full range."></canvas>
        <div class="hist-axis"><span>1</span><span id="hist-max"></span></div>
        <p class="note" id="hist-info"></p>` : ""}`;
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
      for (const b of $("c-" + key).children) b.setAttribute("aria-pressed", b.dataset.value === st().settings[key]);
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

// Photo point to screen (CSS pixels in the original's pane) and back. The
// photo shows turned there by `turn` degrees clockwise, about its centre:
// as far as the image itself was turned (see setAngle), which is not as far
// as the output is turned if the crop box was turned on it too.
function toScreen([x, y]) {
  const [cx, cy] = centre(), a = rad(st().turn), c = Math.cos(a), s = Math.sin(a);
  return [view.tx + view.s * (c * (x - cx) - s * (y - cy)), view.ty + view.s * (s * (x - cx) + c * (y - cy))];
}

function fromScreen(sx, sy) {
  const [cx, cy] = centre(), a = rad(st().turn), c = Math.cos(a), s = Math.sin(a);
  const u = (sx - view.tx) / view.s, v = (sy - view.ty) / view.s;
  return [cx + c * u + s * v, cy - s * u + c * v];
}

// Show the photo turned by `to` degrees, about photo point `at`, which stays
// where it is on screen.
function turnView(to, at) {
  const was = toScreen(at);
  st().turn = normAngle(to);
  const now = toScreen(at);
  view.tx += was[0] - now[0]; view.ty += was[1] - now[1];
}

// Photo point in the frame of the output: turned by `angle` about the photo's
// centre, in CSS pixels at the view's scale. A crop box that is not a
// perspective one is upright there, and that is where it is drawn and
// dragged. And back.
function toTurned(p) {
  const [u, v] = toScreenDir(p);
  return [u * view.s, v * view.s];
}

function fromTurned([u, v]) {
  const a = rad(st().angle), c = Math.cos(a), s = Math.sin(a), [cx, cy] = centre();
  u /= view.s; v /= view.s;
  return [cx + c * u + s * v, cy - s * u + c * v];
}

// Photo point `p` turned clockwise by `deg` about photo point `at`.
function rotateAround([x, y], deg, [px, py]) {
  const a = rad(deg), c = Math.cos(a), s = Math.sin(a), dx = x - px, dy = y - py;
  return [px + c * dx - s * dy, py + s * dx + c * dy];
}

// The middle of a quad.
const quadCentre = (q) => [0, 1].map((k) => q.reduce((t, p) => t + p[k], 0) / 4);

// Crop points are whole pixels while the output is turned by a multiple of
// 90 degrees (so an upright box is a plain crop). Otherwise they keep full
// precision, so that straightening back and forth does not distort the box.
function roundPt([x, y]) {
  return st().angle % 90 === 0 ? [Math.round(x) + 0, Math.round(y) + 0] : [x, y];
}

// The whole photo as a quad that is upright in the output (its turned outline's box).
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

// All erase areas, as the list shows them: those of the photo, then those
// drawn on the cleaned image after areas of it were moved (see Move areas).
// Each with the points around it, `put` to give it others (a box is a lasso
// from then on) and `remove` to take it out.
function eraseItems() {
  const s = st();
  return [...s.erase.map((item, i) => ({ pts: shapePoints(item), put: (pts) => { s.erase[i] = { lasso: pts }; },
                                         remove: () => s.erase.splice(i, 1) })),
          ...s.moves.flatMap((o, i) => (o.erase ? [{ pts: o.points, put: (pts) => { o.points = pts; },
                                                     remove: () => { s.moves.splice(i, 1); pickedMove = -1; } }] : []))];
}

// Whether crop quad `q` is a rectangle that is upright in the output (so the
// output is a plain rotated crop, not a perspective correction).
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
  if (!st()) return;
  const n = eraseItems().length;
  $("erase-info").textContent = n ? `${n} erase area${n === 1 ? "" : "s"}` : "No erase areas";
  $("clear").disabled = !n;
  showSel();
}

// The size of the box around photo points, for a list.
function pointsSize(pts) {
  const xs = pts.map((p) => p[0]), ys = pts.map((p) => p[1]);
  return `${Math.round(Math.max(...xs) - Math.min(...xs))} × ${Math.round(Math.max(...ys) - Math.min(...ys))} px`;
}

function shapesChanged() { showShapes(); draw(); schedulePreview(); }

function showCrop() {
  if (!st()) return;
  // (The control is of the image's turn, not of the crop box's on it. Half a
  // turn is the same either way: the slider stays at the end it is at.)
  const a = st().turn, shown = a === 180 && Number($("straighten").value) < 0 ? -180 : a;
  $("straighten").value = shown;
  if (document.activeElement !== $("straighten-n")) $("straighten-n").value = shown.toFixed(1);
  $("turn-clear").dataset.tip = a ? `The image is turned ${Math.abs(a)}° ${a > 0 ? "clockwise" : "counter-clockwise"}` : "The image is not turned";
  $("turn-clear").disabled = !a;
  const q = origImg ? effectiveQuad() : st().crop;
  $("crop-clear").disabled = !st().crop;
  if (!q) { $("crop-box").textContent = "None (whole photo)"; return; }
  const [w, h] = quadSize(q);
  const parts = [st().crop ? `Output ${w} × ${h} px` : `None (whole photo, ${w} × ${h} px)`];
  if (origImg && st().crop && !isUpright(q)) parts.push("perspective");
  $("crop-box").textContent = parts.join(" · ");
}

function cropChanged() { showCrop(); draw(); schedulePreview(); scheduleHist(); }

// Turn the image to where the output is turned by `a` degrees: it turns on
// the original too. Straightening turns the crop box on the photo, the other
// way, about its middle, so that it stays as it is on screen while the image
// turns under it; a 90-degree turn (`turn`) leaves it where it is on the
// photo and relabels its corners, so that it turns with the image.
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
    const at = quadCentre(q);
    st().crop = q.map((p) => roundPt(rotateAround(p, old - a, at)));
  }
  // The image turns on the original as far, under the crop box.
  if (origImg && view) turnView(st().turn + a - old, q && !turn ? quadCentre(q) : centre());
  cropChanged();
}

function mode() { return modeNow; }

function setMode(m) {
  const was = modeNow;
  modeNow = m;
  try { sessionStorage.setItem("edit_image_mode", m); } catch (e) {}
  for (const b of $("mode").querySelectorAll("button[data-mode]")) b.setAttribute("aria-pressed", b.dataset.mode === m);
  for (const k of Object.keys(shapes)) $(k + "-shape-top").classList.toggle("on", k === m);
  canvases.orig.style.cursor = canvases.clean.style.cursor = "";
  if (m !== "move") pendingArea = null;
  if (!moving(m) && (pickedMove >= 0 || pickedLink >= 0)) pickedMove = pickedLink = -1;
  if (m !== "select") { multi = []; pickedPen.clear(); }
  else if (was !== "select") {
    // What was selected with another tool stays so.
    const one = [["hl", picked], ["erase", pickedErase], ["keep", pickedKeep], ["move", pickedMove], ["link", pickedLink]].find((t) => t[1] >= 0);
    multi = one ? [{ kind: one[0], i: one[1] }] : [];
  }
  showMoves(); showLinks(false); showOptions();
  draw();
}

// The options of the tool in use, in the top line (see .options in theme.css).
function showOptions() {
  const m = mode();
  for (const g of $("options").children) {
    const f = g.dataset.for.split(" ");
    // (The palette is also there to give selected pen strokes another colour.)
    g.hidden = !(f.includes(m) || (f.includes("recolour") && m === "select" && pickedPen.size > 0));
  }
  $("opt-eraser-size").hidden = $("eraser-kind").hidden = brushOf() !== "eraser";
  showSel();
  // (At once: what is drawn next is drawn for the images' panes as they then are.)
  if (layoutTop) layoutTop();
}
let layoutTop = null;  // lays the top line out for the options that show (see "The top line")

// The brush that the tool in use paints with: "hl", "pen" or "eraser"; or null.
function brushOf(m = mode()) {
  return m === "hl" || m === "pen" ? m : m === "erase" && shapes.erase === "eraser" ? "eraser" : null;
}
// Its width in photo pixels, and how far a stroke that wide fades out (the
// sigma of a Gaussian, in photo pixels).
const brushWidth = (which) => sizes[which];
const brushFeather = (which, width) => Math.round(feathers[which] / 100 * width * 10) / 10;

// A number among a tool's options (an .opt, see theme.css): its name, a
// slider and a number box. Returns the function that shows a value in it.
function optNumber(id, name, title, min, max, set) {
  const el = $(id);
  el.dataset.tip = title;
  el.innerHTML = `<label for="${id}-r">${name}</label><input type="range" id="${id}-r" min="${min}" max="${max}" step="1"><input type="number" id="${id}-n" min="${min}" max="${max}" step="1" aria-label="${name}">`;
  const range = el.children[1], num = el.children[2];
  range.addEventListener("input", () => set(Number(range.value)));
  num.addEventListener("change", () => set(num.value === "" ? NaN : Number(num.value)));
  return (v) => { range.value = v; if (document.activeElement !== num) num.value = v; };
}

const optShow = {};
function setSize(which, v) {
  if (Number.isFinite(v)) sizes[which] = Math.round(clamp(v, ...SIZES[which]));
  optShow[which + "-size"](sizes[which]);
  savePrefs();
  draw();
}
function setFeather(which, v) {
  if (Number.isFinite(v)) feathers[which] = Math.round(clamp(v, 0, 100));
  optShow[which + "-feather"](feathers[which]);
  savePrefs();
  draw();
}
function setHlKind(kind) {
  hlKind = kind;
  for (const b of $("hl-kind").children) b.setAttribute("aria-pressed", b.dataset.kind === kind);
  savePrefs();
}
function setViewBg(bg) {
  viewBg = bg;
  for (const b of $("bg").children) b.setAttribute("aria-pressed", b.dataset.value === bg);
  savePrefs();
  draw();
}

function buildOptions() {
  const names = { hl: "brush", pen: "pen", eraser: "eraser" };
  for (const k of Object.keys(sizes)) {
    optShow[k + "-size"] = optNumber(`opt-${k}-size`, "size", `([ ]) Width of the ${names[k]}, in pixels of the image: it covers as much of it at any zoom.`, ...SIZES[k], (v) => setSize(k, v));
    if (k !== "eraser") optShow[k + "-feather"] = optNumber(`opt-${k}-feather`, "feather", `How far a stroke of the ${names[k]} fades out around its edge, in percent of its size`
      + (k === "hl" ? ": how softly a highlight blends into the rest of the image" : ""), 0, 100, (v) => setFeather(k, v));
    optShow[k + "-size"](sizes[k]);
    if (optShow[k + "-feather"]) optShow[k + "-feather"](feathers[k]);
  }
  for (const b of $("hl-kind").children) { b.onclick = () => setHlKind(b.dataset.kind); b.setAttribute("aria-pressed", b.dataset.kind === hlKind); }
  for (const b of $("eraser-kind").children) {
    b.onclick = () => { rubKind = b.dataset.kind; for (const o of $("eraser-kind").children) o.setAttribute("aria-pressed", o === b); savePrefs(); draw(); };
    b.setAttribute("aria-pressed", b.dataset.kind === rubKind);
  }
  for (const b of $("bg").children) { b.onclick = () => setViewBg(b.dataset.value); b.setAttribute("aria-pressed", b.dataset.value === viewBg); }
  $("glow").checked = glow;
  $("glow").onchange = () => { glow = $("glow").checked; savePrefs(); draw(); };
}


// The list of images, by the title: a click on one edits it, and one can be
// dragged onto the scanned image to add it to this one (see Added images).
// Pointing at one (or going to it with the arrow keys) shows it, as it is
// now, over the scanned image, and its photo over the original.
const PEN_ICON = '<path d="M13.5 3.5l3 3L7 16l-4 1 1-4z"/><path d="M11.5 5.5l3 3"/>';
let figuresOpen = false;
let dirs = [];            // the directories whose images are listed, as the server names them

// What to call image `name` in the list: its file name, if no other has it.
// (How many images have each file name is counted once for a list of them.)
let baseCount = new Map(), baseCountOf = null;
function shortName(name) {
  const base = name.split("/").pop();
  if (baseCountOf !== figures) {
    baseCount = new Map();
    for (const f of figures) { const b = f.name.split("/").pop(); baseCount.set(b, (baseCount.get(b) || 0) + 1); }
    baseCountOf = figures;
  }
  return baseCount.get(base) > 1 ? name : base;
}

function peek(name) {
  const box = $("peek"), first = $("peek-orig");
  box.hidden = first.hidden = !name;
  if (!name) return;
  // (Its photo over the original, as it is now over the scanned image.)
  const of = (el, path) => { const src = `/api/${path}/${encodeURIComponent(name)}?v=${peekRound}`; if (el.getAttribute("src") !== src) el.src = src; };
  of(first.firstChild, "original"); of(box.firstChild, "image");
  first.lastChild.textContent = shortName(name) + " (original)";
  box.lastChild.textContent = shortName(name) + (name === current ? " (as saved)" : "");
}
let peekRound = 0;

// The list of images takes the place of the tools in the side panel, with the
// buttons for the directory and the order above it, and Commit gone.
function openFigures(on) {
  const list = $("files-list"), btn = $("figure").firstChild;
  if (!btn) return;
  figuresOpen = on;
  $("files").hidden = $("files-foot").hidden = !on;
  $("cards").hidden = $("tools-foot").hidden = on;
  $("commit-note").hidden = on || !$("commit-note").textContent;
  btn.setAttribute("aria-expanded", on);
  showNav();
  if (on) {
    peekRound++;
    const at = list.querySelector('[aria-selected="true"]');
    if (at) { at.scrollIntoView({ block: "center" }); at.focus(); }
  } else {
    peek(null);
    if ($("side").contains(document.activeElement) && document.activeElement !== btn) btn.focus();
  }
}

// The images in the order the list has them (see SORTS): those that are the
// same in what it is sorted by, by name.
function sortedFigures() {
  const byName = (a, b) => a.name.localeCompare(b.name, undefined, { numeric: true, sensitivity: "base" }) || (a.name < b.name ? -1 : a.name > b.name ? 1 : 0);
  const order = sortBy === "name" ? byName : (a, b) => (b[sortBy] || 0) - (a[sortBy] || 0) || byName(a, b);
  const out = figures.slice().sort(order);
  return sortReversed ? out.reverse() : out;
}

// The button that says how the list is sorted, and its list: what to sort
// by, and the other way around.
const SORT_DOWN = '<path d="M10 4v12M5.500 11.500L10 16l4.500-4.500"/>', SORT_UP = '<path d="M10 16V4M5.500 8.500L10 4l4.500 4.500"/>';
const SWAP_ICON = '<path d="M6.500 16V4M3.500 7l3-3 3 3M13.500 4v12M10.500 13l3 3 3-3"/>';

function showSort() {
  const el = $("sort"), btn = el.firstChild, list = el.lastChild;
  const [short, long] = SORTS[sortBy];
  btn.innerHTML = `<span class="lead">Sort By</span><span>${short}</span>` + lineIcon(sortReversed ? SORT_UP : SORT_DOWN, 14) + lineIcon('<path d="M5.5 8l4.5 4.5 4.5-4.5"/>', 12);
  btn.setAttribute("aria-label", `Sort by ${long}${sortReversed ? ", reversed" : ""}`);
  for (const li of list.children) {
    if (li.dataset.value) li.setAttribute("aria-selected", li.dataset.value === sortBy);
    else if (li.dataset.reverse) li.setAttribute("aria-checked", sortReversed);
  }
}

function setupSort() {
  const el = $("sort");
  el.innerHTML = '<button type="button" aria-haspopup="listbox" aria-expanded="false" data-tip="How the list is sorted"></button><ul role="listbox" aria-label="Sort by" hidden></ul>';
  const btn = el.firstChild, list = el.lastChild;
  const open = (on) => { list.hidden = !on; btn.setAttribute("aria-expanded", on); };
  const changed = () => { showSort(); savePrefs(); showFigures(); $("files-list").scrollTop = 0; };
  const item = (html, run) => {
    const li = document.createElement("li");
    li.setAttribute("role", "option"); li.tabIndex = -1;
    li.innerHTML = html;
    li.onclick = () => { run(); open(false); btn.focus(); changed(); };
    list.appendChild(li);
    return li;
  };
  for (const [key, [, long, icon]] of Object.entries(SORTS)) item(lineIcon(icon) + `<span>${long}</span>`, () => { sortBy = key; }).dataset.value = key;
  const rule = document.createElement("li");
  rule.setAttribute("role", "separator");
  list.appendChild(rule);
  const rev = item(lineIcon(SWAP_ICON) + "<span>Reverse Sort</span>", () => { sortReversed = !sortReversed; });
  rev.dataset.reverse = "1";
  rev.dataset.tip = "The same order, from its other end";
  btn.onclick = () => {
    open(list.hidden);
    if (!list.hidden) list.querySelector('[aria-selected="true"]').focus();
  };
  el.addEventListener("keydown", (e) => {
    const items = [...list.children].filter((li) => li.tabIndex === -1), at = items.indexOf(document.activeElement);
    if (e.key === "Escape" && !list.hidden) { open(false); btn.focus(); }
    else if (e.key === "ArrowDown" || e.key === "ArrowUp") {
      open(true);
      items[clamp(at < 0 ? items.findIndex((li) => li.dataset.value === sortBy) : at + (e.key === "ArrowDown" ? 1 : -1), 0, items.length - 1)].focus();
    } else if ((e.key === "Enter" || e.key === " ") && at >= 0) items[at].click();
    else return;
    e.preventDefault(); e.stopPropagation();
  });
  document.addEventListener("pointerdown", (e) => { if (!el.contains(e.target)) open(false); });
  showSort();
}

function showFigures() {
  const el = $("figure"), list = $("files-list");
  // The image being edited stays listed if its file is gone.
  const gone = current && !figures.some((f) => f.name === current) ? [{ name: current, gone: true }] : [];
  const all = [...sortedFigures(), ...gone];
  const mark = (on) => (on ? lineIcon(PEN_ICON, 14).replace("<svg", '<svg class="mark"') : "");
  el.innerHTML = '<button type="button" aria-haspopup="listbox" aria-expanded="false" data-tip="(O) The image to edit: click for the list of them; ↑ ↓ and Enter choose. Drag one from the list onto the scanned image to add it to this one."></button>';
  const btn = el.firstChild;
  btn.innerHTML = '<i class="state" hidden></i><span></span>' + lineIcon('<path d="M5.5 8l4.5 4.5 4.5-4.5"/>', 14);
  btn.querySelector("span").textContent = current ? shortName(current) : all.length ? "Choose an image" : "No images yet";
  btn.disabled = !all.length;
  btn.onclick = () => openFigures(!figuresOpen);
  $("files-dir").textContent = dirs.join(", ");
  $("files-dir").dataset.tip = dirs.join("\n");
  const top = list.scrollTop;
  list.textContent = "";
  for (const f of all) {
    const li = document.createElement("li");
    li.setAttribute("role", "option"); li.tabIndex = -1; li.dataset.name = f.name;
    li.setAttribute("aria-selected", f.name === current);
    li.tipParts = [f.name + (f.gone ? " (the file is gone)" : f.cleaned ? " (edited)" : ""), f.name === current || f.gone ? "" : "\nDrag it onto the scanned image to add it to this one"];
    if (f.gone) li.classList.add("gone");
    // (A column for each icon, also without it: they stand under one another.)
    li.innerHTML = '<span></span><i class="mark"></i>' + (mark(f.cleaned) || '<i class="mark"></i>');
    markUnsaved(li, changed(f.name));
    li.firstChild.textContent = shortName(f.name);
    li.onclick = () => { openFigures(false); if (f.name !== current) selectFigure(f.name); };
    li.onmouseenter = () => { if (!dragName) peek(f.name); };
    li.onmouseleave = () => peek(null);
    li.onfocus = () => { if (!dragName) peek(f.name); };  // (so with the arrow keys)
    li.draggable = !f.gone && f.name !== current;
    li.ondragstart = (e) => startFigureDrag(e, f.name);
    li.ondragend = endFigureDrag;
    list.appendChild(li);
  }
  list.scrollTop = top;
  btn.setAttribute("aria-expanded", figuresOpen);
  showState();
}

// The entry of an image with changes that are not saved has an icon that
// says so (a crossed-out Save), before the pen of those that were edited.
const UNSAVED_ICON = '<path d="M7.500 3.500h5.500l3.500 3.500v5.500M16.500 16.500h-12a.500.500 0 0 1-.500-.500v-12"/><path d="M6.500 16.500v-5.500h4.500"/><path d="M3 3l14 14"/>';
function markUnsaved(li, on) {
  li.children[1].outerHTML = on ? lineIcon(UNSAVED_ICON, 14).replace("<svg", '<svg class="mark unsaved"') : '<i class="mark"></i>';
  li.dataset.tip = li.tipParts[0] + (on ? " (changes not saved)" : "") + li.tipParts[1];
}

// The circle before the image's name (a .state, see theme.css): filled while
// the image is as it was last saved (or opened), a ring once it is changed.
function showState() {
  const el = $("figure").querySelector(".state");
  if (!el) return;
  const is = !!st() && changed(current);
  el.hidden = !st();
  el.classList.toggle("changed", is);
  el.dataset.tip = is ? "Changed since it was last saved" : st() && st().saved ? "As it was last saved" : "Not changed since it was opened";
  for (const li of $("files-list").children) if (li.dataset.name === current && li.tipParts) markUnsaved(li, is);
}

// A list longer than its box has no scrollbar: it follows the mouse, from its
// first entry with the mouse at the top of the box to its last at the bottom,
// catching up smoothly. (The wheel and the arrow keys still move it.)
function glide(list) {
  let want = null, frame = 0;
  const step = () => {
    frame = 0;
    if (want === null) return;
    const left = want - list.scrollTop;
    if (Math.abs(left) < 1) { list.scrollTop = want; return; }
    list.scrollTop += Math.sign(left) * Math.max(1, Math.abs(left) * 0.2);
    frame = requestAnimationFrame(step);
  };
  list.addEventListener("pointermove", (e) => {
    const more = list.scrollHeight - list.clientHeight;
    if (more <= 0) return;
    // (Half a row from either end is the end: the first and last entries
    // are reached before the mouse leaves the box.)
    const box = list.getBoundingClientRect(), edge = Math.min(20, box.height / 4);
    want = Math.round(more * clamp((e.clientY - box.top - edge) / (box.height - 2 * edge), 0, 1));
    if (!frame) frame = requestAnimationFrame(step);
  });
  list.addEventListener("wheel", (e) => { want = null; list.scrollTop += e.deltaY; e.preventDefault(); }, { passive: false });
  list.addEventListener("keydown", () => { want = null; });
}
glide($("files-list"));

$("side").addEventListener("keydown", (e) => {
  if (!figuresOpen && !$("figure").contains(e.target)) return;
  const items = [...$("files-list").children], at = items.indexOf(document.activeElement);
  if (e.key === "Escape" && figuresOpen) openFigures(false);
  else if (e.key === "ArrowDown" || e.key === "ArrowUp") {
    if (!figuresOpen) openFigures(true);
    else if (items.length) items[clamp(at + (e.key === "ArrowDown" ? 1 : -1), 0, items.length - 1)].focus();
  } else if ((e.key === "Enter" || e.key === " ") && at >= 0) items[at].click();
  else return;
  e.preventDefault(); e.stopPropagation();
});
document.addEventListener("pointerdown", (e) => { if (figuresOpen && !$("side").contains(e.target)) openFigures(false); });

// Show another directory's images: the server asks which with the desktop's
// dialog, or, where there is none, the page asks for its path.
// `what` says which: {} asks for a directory and {image: true} for an image
// (the image's directory is shown then, and the image opened); {path} is
// the directory or image itself, and {name} an image that was listed
// before. `nav`: by Previous or Next (see selectFigure). Returns the image
// that was asked for, if it is the one opened; else null.
async function openPlace(what, nav, asked) {
  // (Before the directory is another one: see mayLeave.)
  if (!asked && !(await mayLeave())) return null;
  try {
    let data = await (await api("/api/chdir", what)).json();
    if (data.ask) {
      const path = await ask(what.image ? { title: "Open Image", icon: IMAGE_ICON, label: "Path of the image", value: (dirs[0] || "") + "/", ok: "Open" }
        : { title: "Open Folder", icon: FOLDER_ICON, label: "Directory of images", value: dirs[0] || "", ok: "Open" });
      if (!path) return null;
      data = await (await api("/api/chdir", { path })).json();
    }
    if (!data.figures) return null;  // the dialog was closed
    dirs = data.dirs; figures = data.figures;
    $("files-list").scrollTop = 0;
    openFigures(false);
    const there = data.start && listed(data.start) ? data.start : null;
    setStatus(`${figures.length} image${figures.length === 1 ? "" : "s"} in ${dirs[0]}`);
    await selectFigure(there || sortedFigures()[0].name, nav && !!there, true);
    return there;
  } catch (e) {
    setStatus("Error: " + e.message);
    return null;
  }
}

$("chdir").onclick = async () => {
  const btn = $("chdir");
  btn.disabled = true;
  try { await openPlace({}); } finally { btn.disabled = false; }
};

// An image is dragged out of the list: what goes with the mouse is its name,
// and the scanned image shows that it can be dropped there.
const DRAG_TYPE = "application/x-edit-image";
let dragName = null;

function startFigureDrag(e, name) {
  dragName = name;
  e.dataTransfer.setData(DRAG_TYPE, name);
  e.dataTransfer.setData("text/plain", name);
  e.dataTransfer.effectAllowed = "copy";
  // What goes with the mouse: the image, small, with its name under it. (The
  // image is the one that pointing at it in the list has loaded, see peek;
  // without it, the name alone.)
  const chip = document.createElement("div"), shown = $("peek").firstChild;
  chip.className = "drag-chip";
  if (shown.complete && shown.naturalWidth && shown.getAttribute("src") === `/api/image/${encodeURIComponent(name)}?v=${peekRound}`) {
    const thumb = document.createElement("canvas"), k = Math.min(1, 180 / shown.naturalWidth, 140 / shown.naturalHeight);
    const w = Math.max(1, Math.round(shown.naturalWidth * k)), h = Math.max(1, Math.round(shown.naturalHeight * k)), dpr = window.devicePixelRatio || 1;
    thumb.width = Math.round(w * dpr); thumb.height = Math.round(h * dpr);
    thumb.style.width = w + "px"; thumb.style.height = h + "px";
    const g = thumb.getContext("2d");
    g.fillStyle = themeColor("--paper"); g.fillRect(0, 0, thumb.width, thumb.height);  // (it can be transparent)
    g.imageSmoothingQuality = "high";
    g.drawImage(shown, 0, 0, thumb.width, thumb.height);
    chip.appendChild(thumb);
  }
  const label = document.createElement("span");
  label.textContent = "＋ " + shortName(name);
  chip.appendChild(label);
  document.body.appendChild(chip);
  e.dataTransfer.setDragImage(chip, 12, 16);
  setTimeout(() => { chip.remove(); openFigures(false); $("drop-hint").hidden = false; }, 0);
}

function endFigureDrag() {
  dragName = null;
  $("drop-hint").hidden = true;
  $("drop-hint").classList.remove("over");
}

{
  const stage = $("clean-stage"), ours = (e) => dragName && [...e.dataTransfer.types].includes(DRAG_TYPE);
  // (Files from elsewhere: pictures to paste in, see addPastes.)
  const files = (e) => !dragName && [...e.dataTransfer.types].includes("Files");
  stage.addEventListener("dragover", (e) => {
    if (files(e) && st()) { e.preventDefault(); e.dataTransfer.dropEffect = "copy"; return; }
    if (!ours(e)) return;
    e.preventDefault();
    e.dataTransfer.dropEffect = "copy";
    $("drop-hint").classList.add("over");
  });
  stage.addEventListener("dragleave", (e) => { if (!stage.contains(e.relatedTarget)) $("drop-hint").classList.remove("over"); });
  stage.addEventListener("drop", (e) => {
    if (files(e)) {
      e.preventDefault();
      const pictures = picturesIn(e.dataTransfer);
      if (pictures.length) addPastes(pictures, screenPos(canvases.clean, e), "clean");
      else setStatus("Only pictures can be dropped into the image");
      return;
    }
    if (!ours(e)) return;
    e.preventDefault();
    const name = dragName;
    endFigureDrag();
    addLink(name, screenPos(canvases.clean, e));
  });
}

// The latest image: the one whose photo is the newest (see `added`); or null.
// Whether image `name` is in the list (an image that is added to this one
// need not be: it may have been deleted since, see the server's keep_for_others).
const listed = (name) => figures.some((f) => f.name === name);

function latestFigure() {
  return figures.reduce((best, f) => (!best || f.added > best.added || (f.added === best.added && f.modified > best.modified) ? f : best), null);
}

// Take a new list of the directory's images from the server. Images that
// appear while the page is open are added (and, with `announce`, the "Latest"
// button says that there is a new one, until the latest is opened);
// the first one is opened if nothing is.
function updateFigures(list, announce) {
  const had = new Set(figures.map((f) => f.name));
  const fresh = list.filter((f) => !had.has(f.name)).map((f) => f.name);
  const changed = JSON.stringify(list) !== JSON.stringify(figures);
  figures = list;
  if (announce && fresh.length && current) newFigures = true;
  // (Only then: a list built again loses the focus and the place of the mouse in it.)
  if (changed) { showFigures(); showNav(); }
  if (!current && figures.length) selectFigure(sortedFigures()[0].name);
}

// (Only while the page is in use: its tab shows, in the window that has the keyboard.)
async function pollFigures() {
  if (document.hidden || !document.hasFocus()) return;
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

// The view of an image (how far it is zoomed, and where it is) is the user's:
// only they change it, by panning and zooming (or with Fit to Window, in the
// View menu). The page sets it only when an image is opened for the first
// time, to all of it (fit). From then on each image keeps the view it was
// left with: through undo and redo, a turn, images added to it, going to
// another image and back, and a reload of the page (sessionStorage: of this
// tab only).
const VIEWS_KEY = "edit_image_views";
let views = {};  // image name -> {s, tx, ty}, as `view`
try {
  const kept = JSON.parse(sessionStorage.getItem(VIEWS_KEY)) || {};
  for (const [name, v] of Object.entries(kept)) {
    if (v && [v.s, v.tx, v.ty].every(Number.isFinite) && v.s > 0) views[name] = { s: v.s, tx: v.tx, ty: v.ty };
  }
} catch (e) {}  // none kept, or no storage
let viewsTimer = 0;

// Take note of the view of the image that shows.
function keepView() {
  if (!current || !origImg || !view) return;
  const was = views[current];
  if (was && was.s === view.s && was.tx === view.tx && was.ty === view.ty) return;
  views[current] = { s: view.s, tx: view.tx, ty: view.ty };
  clearTimeout(viewsTimer);
  viewsTimer = setTimeout(storeViews, 300);
}

function storeViews() {
  clearTimeout(viewsTimer);
  try { sessionStorage.setItem(VIEWS_KEY, JSON.stringify(views)); } catch (e) {}
}
window.addEventListener("pagehide", storeViews);

function fit() {
  if (!origImg) return;
  const { w, h } = sizeCanvas(canvases.orig);
  // (As it shows: turned.)
  const a = rad(st() ? st().turn : 0), c = Math.abs(Math.cos(a)), s = Math.abs(Math.sin(a));
  const W = origImg.width, H = origImg.height;
  view = { s: Math.min(w / (W * c + H * s), h / (W * s + H * c)) * 0.96, tx: w / 2, ty: h / 2 };
  fitOutput(true);
  draw();
}

// With images added to it: zoom out and pan so that all of the output shows
// in the edited pane (`always`: also if it does already).
function fitOutput(always) {
  if (!st() || !st().links.length || !view || !origImg) return;
  const { w, h } = sizeCanvas(canvases.clean), r = cleanGeom().rect;
  const u = outputRect(r);
  if (u[2] <= r[2] + 0.5 && u[3] <= r[3] + 0.5) return;  // nothing sticks out of the image
  if (!always && u[0] >= 0 && u[1] >= 0 && u[0] + u[2] <= w && u[1] + u[3] <= h) return;
  const f = Math.min(w / u[2], h / u[3]) * 0.96;
  view.s *= f;
  view.tx = view.tx * f + w / 2 - (u[0] + u[2] / 2) * f;
  view.ty = view.ty * f + h / 2 - (u[1] + u[3] / 2) * f;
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
  // (The crop box, if one was drawn: a photo that is only turned has none to show.)
  const quad = st().crop, to = paneTo(name);
  ctx.imageSmoothingQuality = "high";
  if (isOrig) {
    const [cx, cy] = centre();
    ctx.imageSmoothingEnabled = view.s < 2;
    ctx.save();
    ctx.translate(view.tx, view.ty);
    ctx.rotate(rad(st().turn));
    ctx.scale(view.s, view.s);
    ctx.drawImage(origImg, -cx, -cy);
    ctx.restore();
    drawHl(ctx, c, w, h, dpr, name, to);
    drawLegacy(ctx, c, w, h, dpr);
    if (quad) {  // dim what the crop removes
      ctx.fillStyle = col("--shade");
      polyPath(ctx, quad.map(toScreen));
      ctx.rect(0, 0, w, h);
      ctx.fill("evenodd");
    }
  } else {
    const r = cleanGeom().rect;
    ctx.fillStyle = viewBg === "white" ? col("--paper") : checkerPattern(ctx);
    ctx.fillRect(...outputRect(r));  // the paper under it and the images added to it
    if (cleanImg) {
      const [x0, y0, x1, y1] = cleanRegion, s = view.s;
      ctx.imageSmoothingEnabled = s * (x1 - x0) / cleanImg.width < 2;
      ctx.drawImage(cleanImg, r[0] + x0 * s, r[1] + y0 * s, (x1 - x0) * s, (y1 - y0) * s);
    }
    if (vis.links || pickedLink >= 0 || hoverLink >= 0) drawLinks(ctx);
    // What is drawn over the cleaned image stays inside it.
    ctx.save();
    ctx.beginPath(); ctx.rect(...r); ctx.clip();
    // The highlights, while they are worked on (else they would be in the way).
    if (vis.hl || mode() === "hl" || (brushOf() === "eraser" && rubKind === "strokes") || (moving() && (picked >= 0 || multi.some((t) => t.kind === "hl")))) drawHl(ctx, c, w, h, dpr, name, to);
  }
  // (On the scanned image, as the View menu says; or with the tool that is for them.)
  const shows = (kind, tool = kind) => isOrig || vis[kind] || mode() === tool;
  if (shows("pen") || brushOf() === "eraser" || pickedPen.size) drawPen(ctx, c, w, h, dpr, to, name);
  if (shows("keep") || hoverKeep >= 0) drawKeepAreas(ctx, to);
  // Erase areas (the hovered one filled), and a lasso being drawn.
  ctx.strokeStyle = col("--erase");
  eraseItems().forEach((item, i) => {
    if (!shows("erase") && i !== hover) return;
    polyPath(ctx, item.pts.map(to));
    if (i === hover) {
      ctx.globalAlpha = 0.3; ctx.fillStyle = col("--erase"); ctx.fill(); ctx.globalAlpha = 1;
      ctx.lineWidth = 2.5; ctx.setLineDash([]);
    } else {
      ctx.lineWidth = 1.5; ctx.setLineDash([5, 4]);
    }
    ctx.stroke();
  });
  ctx.setLineDash([]);
  drawMoves(ctx, to, vis.move, isOrig);
  if (drag && drag.kind === "wipe") {  // what the eraser is rubbing out of the image
    ctx.strokeStyle = col("--erase"); ctx.globalAlpha = 0.4;
    ctx.lineCap = ctx.lineJoin = "round"; ctx.lineWidth = drag.width * view.s;
    const pts = drag.pts.map(to);
    polyPath(ctx, pts.length > 1 ? pts : [pts[0], [pts[0][0] + 0.01, pts[0][1]]], false);
    ctx.stroke();
    ctx.globalAlpha = 1; ctx.lineCap = "butt"; ctx.lineJoin = "miter";
  }
  if (drag && drag.kind === "shape") {
    ctx.strokeStyle = col("--" + drag.for);
    ctx.lineWidth = 1.5;
    polyPath(ctx, dragPoints(drag).map(to), drag.shape !== "lasso");
    ctx.stroke();
  }
  if (!isOrig) ctx.restore();
  drawActiveArea(ctx, to, name);
  drawSel(ctx, to, name);
  if (quad && isOrig) {
    // The crop box, on the original: turned there as far as the output is, the other way.
    const sq = quad.map(to);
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
      // An arrow out of the edge that is the output's top.
      const [mx, my] = edgeMids(sq)[0], len = Math.hypot(sq[1][0] - sq[0][0], sq[1][1] - sq[0][1]) || 1;
      const tx = (sq[1][0] - sq[0][0]) / len, ty = (sq[1][1] - sq[0][1]) / len;
      polyPath(ctx, [[mx + ty * 17, my - tx * 17], [mx + ty * 9 + tx * 5.5, my - tx * 9 + ty * 5.5], [mx + ty * 9 - tx * 5.5, my - tx * 9 - ty * 5.5]]);
      ctx.fillStyle = col("--crop"); ctx.fill();
    }
  }
  // The angle the output is turned by, next to the mouse that turns it.
  if (drag && drag.kind === "rotate" && drag.pane === name && pointer) {
    pointerLabel(ctx, w, h, `${st().angle.toFixed(1).replace("-", "−")}°`);
  }
  // The settings of the highlighted part that the mouse is over.
  if (!drag && mode() === "hl" && pointer && pointerPane === name) {
    const i = strokeAt(paneFrom(name)(...pointer));
    if (i >= 0) pointerLabel(ctx, w, h, partNote(i), sizes.hl * view.s / 2);
  }
  // The brush or pen, as large as it paints.
  const which = brushOf(), size = !which ? 0 : Math.max(sizes[which] * view.s, 3);
  // (While the brush is being sized with the mouse, it stays where that began.)
  const sizing = drag && drag.kind === "size", ringAt = sizing ? drag.m : pointer, ringPane = sizing ? drag.pane : pointerPane;
  if (size && ringAt && ringPane === name && !(drag && (drag.kind === "pan" || drag.kind === "rotate"))) {
    for (const [colour, width] of [["--page", 3], ["--handle", 1.25]]) {
      ctx.strokeStyle = col(colour); ctx.lineWidth = width;
      ctx.beginPath(); ctx.arc(ringAt[0], ringAt[1], size / 2, 0, 2 * Math.PI); ctx.stroke();
    }
    // ... and as far as its stroke fades out (a highlight's around itself,
    // over four sigmas; a pen's or its eraser's to either side of its edge, over two).
    const soft = (which === "pen" ? 2 : 4) * feathers[which] / 100 * size;
    if (soft >= 2) {
      // Dashes with a dark rim, like the brush's circle: they show on white and on dark.
      ctx.setLineDash([4, 4]);
      for (const [colour, width] of [["--page", 3], ["--handle", 1.25]]) {
        ctx.strokeStyle = col(colour); ctx.lineWidth = width;
        ctx.beginPath(); ctx.arc(ringAt[0], ringAt[1], size / 2 + soft, 0, 2 * Math.PI); ctx.stroke();
      }
      ctx.setLineDash([]);
    }
  }
}

// A line of text next to the mouse (clear of something `r` around it).
function pointerLabel(ctx, w, h, text, r = 0) {
  ctx.font = "600 12.5px system-ui, sans-serif"; ctx.textAlign = "left"; ctx.textBaseline = "middle";
  const bw = ctx.measureText(text).width + 16, bh = 24, off = Math.max(18, r * 0.71 + 8);
  const x = clamp(pointer[0] + off, 4, w - bw - 4), y = clamp(pointer[1] + off + 2, 4, h - bh - 4);
  ctx.beginPath(); ctx.roundRect(x, y, bw, bh, 6);
  ctx.fillStyle = themeColor("--surface-2"); ctx.fill();
  ctx.strokeStyle = themeColor("--axis"); ctx.lineWidth = 1; ctx.stroke();
  ctx.fillStyle = themeColor("--text-1"); ctx.fillText(text, x + 8, y + bh / 2 + 0.5);
}

const edgeMids = (sq) => sq.map((p, i) => [(p[0] + sq[(i + 1) % 4][0]) / 2, (p[1] + sq[(i + 1) % 4][1]) / 2]);

function draw() {
  keepView();
  drawPane(canvases.orig, true);
  drawPane(canvases.clean, false);
  // Once the view has settled: more of the cleaned image, if it now shows.
  clearTimeout(viewTimer);
  viewTimer = setTimeout(() => { if (viewStale()) schedulePreview(false); refreshLinks(); }, 80);
}

// ---- Interaction ----------------------------------------------------------

function screenPos(c, e) {
  const r = c.getBoundingClientRect();
  return [e.clientX - r.left, e.clientY - r.top];
}

// What a press at screen point m on the original grabs in Crop mode.
function cropTarget(m) {
  const q = st().crop;
  if (!q) return { kind: "new" };
  const sq = q.map(toScreen), near = (p) => Math.hypot(p[0] - m[0], p[1] - m[1]) <= 9;
  const corner = sq.findIndex(near);
  if (corner >= 0) return { kind: "corner", i: corner };
  const edge = edgeMids(sq).findIndex(near);
  if (edge >= 0) return { kind: "edge", i: edge };
  if (inPolygon(m, sq)) return { kind: "move" };
  return { kind: "new" };
}

const ROTATE_REACH = 30;  // CSS pixels from a corner, outside it, that turn the output

// What a press at screen point m in pane `name` turns, if anything. "image":
// it is just outside a corner of the photo on the original, or of the
// scanned image, with any tool; the image turns, on the original too.
// "crop": in Crop mode, it is just outside a corner of the crop box on the
// original; the crop box turns on the photo, which stays as it is.
function turnTarget(m, name) {
  if (!origImg || !view || !st() || moveTarget(m, name)) return null;
  const near = (pts) => !inPolygon(m, pts) && pts.some((p) => Math.hypot(p[0] - m[0], p[1] - m[1]) <= ROTATE_REACH);
  if (name === "clean") {
    const [x, y, w, h] = cleanGeom().rect;
    return near(boxQuad([x, y, x + w, y + h])) ? "image" : null;
  }
  const free = mode() !== "crop" || cropTarget(m).kind === "new";
  if (mode() === "crop" && st().crop && free && near(st().crop.map(toScreen))) return "crop";
  return free && near(boxQuad([0, 0, origImg.width, origImg.height]).map(toScreen)) ? "image" : null;
}

// The output starts to turn, by a drag from screen point m in pane `name`,
// about the middle of the crop box (the photo's without one). `what` turns
// with the mouse (see turnTarget): the image, under the crop box, which
// stays as it is on screen; or the crop box, on the photo, which stays as it
// is (the scanned image, which is upright, then turns the other way).
function startTurn(m, name, what) {
  const q = st().crop, pc = q ? quadCentre(q) : centre(), mc = paneTo(name)(pc);
  return { kind: "rotate", pane: name, m, q, pc, mc, a0: st().angle, sign: what === "crop" ? -1 : 1,
           image: what === "image", t0: st().turn, v0: [view.tx, view.ty],
           phi0: Math.atan2(m[1] - mc[1], m[0] - mc[0]) };
}

// A turning arrow, in the theme's colours.
const ROTATE_CURSOR = ((ink, rim) => `url("data:image/svg+xml,${encodeURIComponent(
  '<svg xmlns="http://www.w3.org/2000/svg" width="24" height="24" viewBox="0 0 24 24">' +
  `<g fill="none" stroke-linecap="round"><path d="M18 6.5A8 8 0 1 0 20 12" stroke="${rim}" stroke-width="4.5"/>` +
  `<path d="M18 6.5A8 8 0 1 0 20 12" stroke="${ink}" stroke-width="2"/></g>` +
  `<path d="M20.5 2.5v6h-6z" fill="${ink}" stroke="${rim}" stroke-width="1.2" stroke-linejoin="round"/></svg>`)}") 12 12, alias`
)(themeColor("--page"), themeColor("--handle"));
const cursors = { new: "crosshair", corner: "grab", edge: "grab", move: "move" };

for (const [name, c] of Object.entries(canvases)) {
  c.addEventListener("wheel", (e) => {
    if (!view) return;
    e.preventDefault();
    // With Ctrl, a notch is one more or less of the brush's size; with Shift
    // too, of its feather. (Shift can make the wheel's turn a sideways one.)
    if (e.ctrlKey || e.metaKey) {
      const which = brushOf(), step = -Math.sign(e.deltaY || e.deltaX);
      if (!which || !step) return;
      if (!e.shiftKey) setSize(which, sizes[which] + step);
      else if (optShow[which + "-feather"]) setFeather(which, feathers[which] + step);
      return;
    }
    const [mx, my] = screenPos(c, e);
    const f = Math.exp(-e.deltaY * 0.0015);
    const s = Math.min(Math.max(view.s * f, 0.02), 40);
    view.tx = mx - (mx - view.tx) * (s / view.s);
    view.ty = my - (my - view.ty) * (s / view.s);
    view.s = s;
    draw();
  }, { passive: false });

  c.addEventListener("pointerdown", (e) => {
    if (!view || !origImg) return;
    if (e.button === 2) {
      // A drag with the right button sizes the brush, from the size it has:
      // its circle stays where the drag began, and grows by as much as the
      // mouse goes to the right of there, or shrinks by as much as it goes to
      // the left. (Without a drag it is a right-click: see `end`.)
      if (drag || !st() || !brushOf()) return;
      c.setPointerCapture(e.pointerId);
      closeMenu();
      drag = { kind: "size", pane: name, which: brushOf(), m: screenPos(c, e), at: [e.clientX, e.clientY], moved: false,
               r: sizes[brushOf()] * view.s / 2 };  // (its radius on screen as the drag begins)
      return;
    }
    c.setPointerCapture(e.pointerId);
    const m = screenPos(c, e), from = paneFrom(name);
    // Every tool works on both images; Shift or the middle button pans.
    if (e.button === 0 && turnTarget(m, name)) {
      drag = startTurn(m, name, turnTarget(m, name));
    } else if (e.shiftKey || e.button === 1 || mode() === "pan") {
      if (e.button === 1) e.preventDefault();
      // (With the Pan tool, a click is on what is there: see activateAt.)
      drag = { kind: "pan", x: e.clientX, y: e.clientY, tx: view.tx, ty: view.ty,
               click: mode() === "pan" && e.button === 0 && !e.shiftKey ? { m, pane: name } : null };
      c.classList.add("panning");
      c.style.cursor = "grabbing";  // the hand closes
    } else if (mode() === "select") {
      // A grab of the selected thing's frame, or of several things selected;
      // or a shape around what to select (a click: what is there).
      const t = moveTarget(m, name), p = from(...m), add = e.ctrlKey || e.metaKey;
      drag = t ? startXf(t, name, m)
        : !add && selGroup() && selHit(p, name) ? startGroup(m, name)
        : { kind: "shape", for: "select", shape: shapes.select, pane: name, m, at: m, pts: [p], last: m, add };
      draw();
    } else if (brushOf() === "pen" || brushOf() === "eraser") {
      const which = brushOf(), width = brushWidth(which);
      drag = { kind: which === "pen" ? "pen" : rubKind === "pixels" ? "wipe" : "rub", pane: name, erase: which === "eraser", width,
               feather: brushFeather(which, width), color: palette[penColor], pts: [from(...m)], last: m };
      draw();
    } else if (mode() === "hl" && moveTarget(m, name)) {
      drag = startXf(moveTarget(m, name), name, m);  // the selected stroke, by its frame
      draw();
    } else if (mode() === "hl") {
      const width = brushWidth("hl");
      drag = { kind: "hl", pane: name, erase: false, subtract: hlKind === "sub", width, feather: brushFeather("hl", width),
               pts: [from(...m)], last: m, start: m, moved: false };
      draw();
    } else if (mode() === "keep" || mode() === "erase" || mode() === "move") {
      // A shape around what to keep, to erase or to move; or, in Move mode, a grab of
      // the selected area or one of its handles.
      const t = moveTarget(m, name);
      drag = t ? startXf(t, name, m)
        : { kind: "shape", for: mode(), shape: shapes[mode()], pane: name, m, at: m, pts: [from(...m)], last: m };
      draw();
    } else if (name === "clean") {
      // The crop box is set on the original: a drag on the scanned image moves the view.
      drag = { kind: "pan", x: e.clientX, y: e.clientY, tx: view.tx, ty: view.ty };
      c.classList.add("panning");
      c.style.cursor = "grabbing";
    } else {
      // Crop gestures work on the quad's corners as they were at the start,
      // in the output's frame (see toTurned): a new box is upright there.
      const q = effectiveQuad();
      drag = { ...cropTarget(m), pane: name, m: toTurned(fromScreen(...m)), sq: q && q.map(toTurned), prev: st().crop };
    }
  });

  c.addEventListener("pointermove", (e) => {
    const m = screenPos(c, e);
    pointer = m; pointerPane = name;
    if (!drag) {
      if (st() && brushOf()) drawPane(c, name === "orig");
      if (turnTarget(m, name)) {
        c.style.cursor = ROTATE_CURSOR;
      } else if (origImg && view && st() && mode() === "crop" && !e.shiftKey) {
        c.style.cursor = name === "orig" ? cursors[cropTarget(m).kind] : "grab";
      } else if (origImg && view && st() && mode() === "pan") {
        c.style.cursor = "grab";
      } else if (origImg && view && st() && activeArea() && !e.shiftKey) {
        const t = moveTarget(m, name);
        c.style.cursor = t ? xfCursors[t.what] : "";
      } else c.style.cursor = "";
      return;
    }
    if (drag.kind === "size") {
      if (Math.hypot(m[0] - drag.m[0], m[1] - drag.m[1]) >= 4) drag.moved = true;
      if (drag.moved) setSize(drag.which, 2 * Math.max(0, drag.r + m[0] - drag.m[0]) / view.s);
      return;
    }
    // (A crop gesture is in the output's frame, as its start is.)
    const d = drag, mt = "prev" in d ? toTurned(fromScreen(...m)) : m;
    const dx = mt[0] - (d.m ? d.m[0] : 0), dy = mt[1] - (d.m ? d.m[1] : 0);
    const toPhoto = (sq) => sq.map((p) => roundPt(fromTurned(p)));
    if (d.kind === "pan") {
      view.tx = d.tx + e.clientX - d.x;
      view.ty = d.ty + e.clientY - d.y;
    } else if (d.kind === "shape") {
      d.at = m;
      if (d.shape === "lasso" && Math.hypot(m[0] - d.last[0], m[1] - d.last[1]) >= 3) {
        d.pts.push(paneFrom(d.pane)(...m));
        d.last = m;
      }
    } else if (d.kind === "xf") {
      dragXf(d, m, e.shiftKey);
      schedulePreview(false);  // the cleaned image follows
    } else if (d.kind === "pen" || d.kind === "rub" || d.kind === "wipe") {
      if (Math.hypot(m[0] - d.last[0], m[1] - d.last[1]) >= 1.5) {
        d.pts.push(paneFrom(d.pane)(...m));
        d.last = m;
      }
    } else if (d.kind === "group") {
      dragGroup(d, m);
      schedulePreview(false);
    } else if (d.kind === "hl") {
      if (Math.hypot(m[0] - d.start[0], m[1] - d.start[1]) > 3) d.moved = true;
      if (Math.hypot(m[0] - d.last[0], m[1] - d.last[1]) >= 2) {
        d.pts.push(paneFrom(d.pane)(...m));
        d.last = m;
      }
    } else if (d.kind === "new") {
      const [x0, x1] = [Math.min(d.m[0], mt[0]), Math.max(d.m[0], mt[0])];
      const [y0, y1] = [Math.min(d.m[1], mt[1]), Math.max(d.m[1], mt[1])];
      st().crop = x1 - x0 >= 4 && y1 - y0 >= 4 ? toPhoto(boxQuad([x0, y0, x1, y1])) : d.prev;
      showCrop();
    } else if (d.kind === "corner") {
      st().crop = toPhoto(d.sq.map((p, i) => (i === d.i ? [p[0] + dx, p[1] + dy] : p)));
      showCrop();
    } else if (d.kind === "edge") {
      // Slide the edge along its normal.
      const a = d.sq[d.i], b = d.sq[(d.i + 1) % 4];
      const len = Math.hypot(b[0] - a[0], b[1] - a[1]) || 1;
      const n = [-(b[1] - a[1]) / len, (b[0] - a[0]) / len], t = dx * n[0] + dy * n[1];
      st().crop = toPhoto(d.sq.map((p, i) => (i === d.i || i === (d.i + 1) % 4 ? [p[0] + t * n[0], p[1] + t * n[1]] : p)));
      showCrop();
    } else if (d.kind === "move") {
      st().crop = toPhoto(d.sq.map((p) => [p[0] + dx, p[1] + dy]));
      showCrop();
    } else if (d.kind === "rotate") {
      // The crop box follows the pointer around its middle (on the edited
      // image: the image does). With Shift, in steps of 5 degrees.
      const phi = Math.atan2(m[1] - d.mc[1], m[0] - d.mc[0]);
      const a = d.a0 + d.sign * (phi - d.phi0) * 180 / Math.PI;
      st().angle = normAngle(e.shiftKey ? Math.round(a / 5) * 5 : Math.round(a * 10) / 10);
      if (d.q) st().crop = d.q.map((p) => roundPt(rotateAround(p, d.a0 - st().angle, d.pc)));
      if (d.image) {  // the photo turns as far on the original, about the same point
        [view.tx, view.ty] = d.v0; st().turn = d.t0;
        turnView(d.t0 + st().angle - d.a0, d.pc);
      }
      showCrop();
      schedulePreview(false);
    }
    // The cleaned image follows the crop box while it is dragged on the original.
    if ("prev" in d && d.pane === "orig" && st().crop !== d.prev) schedulePreview(false);
    draw();
  });

  const end = () => {
    if (!drag) return;
    c.classList.remove("panning");
    const d = drag;
    if (d.kind === "pan") c.style.cursor = mode() === "pan" || (mode() === "crop" && name === "clean") ? "grab" : "";
    drag = null;
    if (d.kind === "size") {
      // (Not dragged: a right-click, which opens the menu of what is there.)
      const found = d.moved ? null : menuFor(paneFrom(name)(...d.m), name);
      if (found) openMenu(d.at[0], d.at[1], found.items, found.lit);
      draw();
    } else if (d.kind === "pan" && d.click && Math.hypot(view.tx - d.tx, view.ty - d.ty) < 4) {
      view.tx = d.tx; view.ty = d.ty;
      if (!activateAt(d.click.m, d.click.pane)) draw();
    } else if (d.kind === "hl") {
      endHl(d);
    } else if (d.kind === "pen") {
      endPen(d);
    } else if (d.kind === "rub") {
      endRub(d);
    } else if (d.kind === "wipe") {
      endWipe(d);
    } else if (d.kind === "group") {
      endGroup(d);
    } else if (d.kind === "shape") {
      const pts = dragPoints(d).map(([x, y]) => [Math.round(x * 10) / 10, Math.round(y * 10) / 10]);
      // It counts if it encloses some area (shoelace formula, photo pixels).
      let area = 0;
      pts.forEach((p, i) => { const q = pts[(i + 1) % pts.length]; area += p[0] * q[1] - q[0] * p[1]; });
      const ok = pts.length >= 3 && Math.abs(area) / 2 >= 4;
      if (d.for === "select") endSelect(d, ok ? pts : null);
      else if (d.for === "move") endMoveShape(d, ok ? pts : null);
      else if (Math.hypot(d.at[0] - d.m[0], d.at[1] - d.m[1]) < 4) pickThing(thingAt(paneFrom(d.pane)(...d.m), d.pane, [d.for]));  // a click: the area there
      else if (ok && d.for === "keep") { st().keepAreas.push(pts); keepChanged(); }
      else if (ok) addErase(pts, d.pane);
      else draw();
    } else if (d.kind === "xf") {
      endXf(d);
    } else if (d.kind === "rotate") {
      if (st().angle !== d.a0) cropChanged(); else draw();
    } else if (d.kind !== "pan" && st().crop !== d.prev) {
      cropChanged();
    } else draw();
  };
  c.addEventListener("pointerup", end);
  c.addEventListener("pointercancel", end);
  c.addEventListener("dblclick", fit);
  // A right-click changes nothing: it opens the menu of what is there.
  c.addEventListener("contextmenu", (e) => {
    e.preventDefault();
    // (With a brush, the right button's own gesture opens the menu: this
    // comes when the button goes down on some systems, when it is let go on others.)
    if (brushOf() && st() && origImg) return;
    closeMenu();
    if (!view || !origImg || !st() || drag) return;
    const found = menuFor(paneFrom(name)(...screenPos(c, e)), name);
    if (found) openMenu(e.clientX, e.clientY, found.items, found.lit);
  });
}

// ---- The menu of a right-click ---------------------------------------------
// What can be done with the thing under the mouse (see .menu in theme.css):
// items of {label, icon, run, danger}. While it is open, the thing shows as
// one pointed at in its list does.

const TRASH_ICON = '<path d="M4 6h12"/><path d="M8 6V4h4v2"/><path d="M5.5 6l.7 10.500h7.600l.700-10.500"/><path d="M8.500 9v4.500M11.500 9v4.500"/>';
const BACK_ICON = '<path d="M7 5L3.500 8.500 7 12"/><path d="M3.500 8.500H12a4 4 0 0 1 0 8H9"/>';
let menuLit = null;  // undoes the showing of the thing

// The menu for photo point p of pane `name`: {items, lit}, or null for nothing there.
function menuFor(p, name) {
  const s = st(), del = (run) => ({ label: "Delete", icon: TRASH_ICON, danger: true, run });
  const pen = penAt(p);
  if (pen >= 0) return { items: [del(() => deletePen([pen]))] };
  const link = name === "clean" ? linkAt(p) : -1;
  if (link >= 0) {
    const other = s.links[link].name;
    // (One whose image was deleted since still shows, but cannot be opened.)
    return { items: [...(listed(other) ? [{ label: "Edit original", icon: PEN_ICON, run: () => selectFigure(other) }] : []), del(() => removeLink(link))],
             lit: () => { hoverLink = link; return () => { hoverLink = -1; }; } };
  }
  const moved = moveAt(p, name);
  if (moved >= 0) {
    return { items: [s.moves[moved].copy || s.moves[moved].paste ? del(() => deleteMove(moved)) : { label: "Put back", icon: BACK_ICON, run: () => deleteMove(moved) }],
             lit: () => { hoverMove = moved; return () => { hoverMove = -1; }; } };
  }
  const hit = thingAt(p, name, ["erase", "hl", "keep"]);
  if (!hit) return null;
  return { items: [del(() => deleteThing(thingArea(hit.kind, hit.i)))],
           lit: () => {
             if (hit.kind === "erase") hover = hit.i; else if (hit.kind === "keep") hoverKeep = hit.i; else hoverHl = hit.i;
             return () => { hover = hoverKeep = hoverHl = -1; };
           } };
}

function openMenu(x, y, items, lit) {
  const menu = $("menu");
  menu.textContent = "";
  for (const item of items) {
    const b = document.createElement("button");
    b.type = "button"; b.setAttribute("role", "menuitem");
    if (item.danger) b.className = "danger";
    b.innerHTML = lineIcon(item.icon) + "<span></span>";
    b.lastChild.textContent = item.label;
    b.onclick = () => { closeMenu(); item.run(); };
    menu.appendChild(b);
  }
  menu.hidden = false;
  // At the mouse, inside the window.
  menu.style.left = clamp(x, 4, window.innerWidth - menu.offsetWidth - 4) + "px";
  menu.style.top = clamp(y, 4, window.innerHeight - menu.offsetHeight - 4) + "px";
  if (lit) { menuLit = lit(); draw(); }
}

let escTaken = null;  // the Escape keydown that closed a menu: not also one for the tool
function closeMenu() {
  if ($("menu").hidden) return;
  $("menu").hidden = true;
  if (menuLit) { menuLit(); menuLit = null; if (st() && origImg && view) draw(); }
}

document.addEventListener("pointerdown", (e) => { if (!$("menu").contains(e.target)) closeMenu(); }, true);
// (An Escape that closes a menu does only that: see escTaken.)
document.addEventListener("keydown", (e) => {
  if (e.key === "Escape" && !$("menu").hidden) escTaken = e;
  if (e.key === "Escape" || !$("menu").contains(e.target)) closeMenu();
}, true);
window.addEventListener("blur", closeMenu);
window.addEventListener("resize", closeMenu);
document.addEventListener("wheel", closeMenu, { capture: true, passive: true });
$("menu").addEventListener("contextmenu", (e) => e.preventDefault());

// ---- The top line ----------------------------------------------------------------
// The options of the tool in use are on the top line while they fit there, and
// a line of their own over the images (.wrapped, see theme.css) only where
// they do not; the side panel stays right under the title. Room for that line
// is kept over the images, empty, for the tools whose options do fit, as long
// as those of any tool do not (.reserve): the images stay where they are from
// tool to tool.
(() => {
  const top = document.querySelector("header.top"), options = $("options"), tools = top.querySelector(".controls");
  // How far to the right the top line can go: to the window's edge, less the
  // line's padding. (The line itself can be wider than the window.)
  const room = () => document.documentElement.clientWidth - parseFloat(getComputedStyle(top).paddingRight) + 0.5;
  // Whether the options showing fit on the top line. Too little room shows as
  // their breaking into lines, as the line being too long, or as the options,
  // which keep to the right, reaching over the title and what is after it.
  const fits = () => {
    const groups = [...options.children].filter((el) => !el.hidden && el.offsetWidth);
    if (!groups.length) return true;
    const brand = Math.max(...[...top.querySelector(".brand").children].map((el) => (el.offsetWidth ? el.getBoundingClientRect().right : 0)));
    return options.offsetHeight <= tools.offsetHeight + 6
      && Math.min(...groups.map((g) => g.getBoundingClientRect().left)) >= brand + 16 && tools.getBoundingClientRect().right <= room();
  };
  let frame = 0, seen = null;
  const check = () => {
    frame = 0;
    top.classList.remove("wrapped", "reserve", "stack");
    const groups = [...options.children], shown = groups.map((el) => el.hidden);
    // (A window too narrow even for the title and the tools on one line has
    // the tools under the title, .stack, and no options beside them.)
    groups.forEach((el) => { el.hidden = true; });
    const tight = tools.getBoundingClientRect().right > room();
    groups.forEach((el, i) => { el.hidden = shown[i]; });
    top.classList.toggle("stack", tight);
    const now = !tight && fits();
    // Those of each tool in turn, as they would show at their longest: with
    // what only shows at times (the eraser's, what is for a selection).
    const parts = [...options.querySelectorAll("[data-for] [hidden]")];
    const only = (m) => groups.forEach((el) => { const f = el.dataset.for.split(" "); el.hidden = !(f.includes(m) || (m === "select" && f.includes("recolour"))); });
    parts.forEach((el) => { el.hidden = false; });
    let all = now;
    for (const m of MODES) {
      if (!all) break;
      only(m);
      all = fits();
    }
    // The line that they need under the top one is as high as the highest of them there.
    if (!all) {
      top.classList.add("wrapped");
      let high = 0;
      for (const m of MODES) {
        only(m);
        high = Math.max(high, options.offsetHeight);
      }
      document.body.style.setProperty("--options-h", high + "px");
    }
    parts.forEach((el) => { el.hidden = true; });
    groups.forEach((el, i) => { el.hidden = shown[i]; });
    top.classList.toggle("wrapped", !now);
    top.classList.toggle("reserve", !all);
    seen.takeRecords();  // (what this changed and put back is not news)
  };
  const soon = () => { if (!frame) frame = requestAnimationFrame(check); };
  new ResizeObserver(soon).observe(top);
  window.addEventListener("resize", soon);
  seen = new MutationObserver(soon);
  seen.observe(options, { subtree: true, childList: true, characterData: true, attributes: true, attributeFilter: ["hidden"] });
  new MutationObserver(soon).observe($("status"), { childList: true, characterData: true, subtree: true });
  layoutTop = check;
  check();
})();

// ---- The side panel's cards ----------------------------------------------------
// They are as wide as the panel, and make room for their scrollbar (.scrolls,
// see theme.css) only while there is more of them than fits.
(() => {
  const cards = $("cards");
  const check = () => cards.classList.toggle("scrolls", cards.scrollHeight > cards.clientHeight + 1);
  const seen = new ResizeObserver(check);
  seen.observe(cards);
  for (const card of cards.children) seen.observe(card);
  check();
})();

// ---- The menus by the title ---------------------------------------------------
// As a program's menu bar has them (see .menubar in theme.css). The View menu
// has what shows over the scanned image (see `vis`): an entry to tick for
// each, which stays open while they are ticked, and one to show and one to
// hide them all.
const CHECK_ICON = '<path d="M4.500 10.500l3.500 3.500 7.500-8"/>';

function showViewMenu() {
  const menu = $("viewmenu");
  menu.textContent = "";
  const entry = (label, run, checked) => {
    const b = document.createElement("button");
    b.type = "button";
    b.setAttribute("role", checked === undefined ? "menuitem" : "menuitemcheckbox");
    if (checked !== undefined) b.setAttribute("aria-checked", checked);
    b.innerHTML = lineIcon(checked === undefined ? "" : CHECK_ICON) + "<span></span>";  // (no mark: its place)
    b.lastChild.textContent = label;
    b.onclick = () => { run(); savePrefs(); showViewMenu(); if (st() && origImg && view) draw(); };
    menu.appendChild(b);
  };
  for (const [key, label] of VIEW_ITEMS) entry(label, () => { vis[key] = !vis[key]; }, vis[key]);
  menu.appendChild(document.createElement("hr"));
  const all = (on) => () => { for (const k of Object.keys(vis)) vis[k] = on; };
  entry("Show All", all(true));
  entry("Hide All", all(false));
  menu.appendChild(document.createElement("hr"));
  entry("Fit to Window (F)", () => { if (st() && origImg) fit(); });
}

// The File menu: another image, or another directory's images.
const IMAGE_ICON = '<rect x="3" y="4" width="14" height="12" rx="1.500"/><circle cx="7.500" cy="8.500" r="1.300"/><path d="M3.500 14.500l4-4 3 3 2.500-2.500 3.500 3.500"/>';
function showFileMenu() {
  const menu = $("filemenu");
  menu.textContent = "";
  for (const [label, icon, what] of [["Open Image", IMAGE_ICON, { image: true }], ["Open Folder", FOLDER_ICON, {}]]) {
    const b = document.createElement("button");
    b.type = "button"; b.setAttribute("role", "menuitem");
    b.innerHTML = lineIcon(icon) + "<span></span>";
    b.lastChild.textContent = label;
    b.onclick = () => { openFileMenu(false); openPlace(what); };
    menu.appendChild(b);
  }
}

// A menu of the bar: its button `btn` opens `menu` under it, which `fill`
// fills; with one open, pointing at another's button opens that one instead.
// Returns the function that opens or closes it.
const barMenus = [];
function barMenu(btn, menu, fill) {
  const open = (on) => {
    menu.hidden = !on;
    btn.setAttribute("aria-expanded", on);
    if (!on) return;
    for (const o of barMenus) if (o.open !== open) o.open(false);
    showTip(null);
    fill();
    const r = btn.getBoundingClientRect();
    menu.style.left = r.left + "px"; menu.style.top = r.bottom + 4 + "px";
  };
  btn.onclick = () => open(menu.hidden);
  btn.addEventListener("mouseenter", () => { if (menu.hidden && barMenus.some((o) => !o.menu.hidden)) open(true); });
  document.addEventListener("pointerdown", (e) => { if (!menu.contains(e.target) && !btn.contains(e.target)) open(false); }, true);
  document.addEventListener("keydown", (e) => { if (e.key === "Escape" && !menu.hidden) { open(false); btn.focus(); escTaken = e; } }, true);
  window.addEventListener("blur", () => open(false));
  window.addEventListener("resize", () => open(false));
  barMenus.push({ open, menu });
  return open;
}
const openFileMenu = barMenu($("menu-file"), $("filemenu"), showFileMenu);
const openViewMenu = barMenu($("menu-view"), $("viewmenu"), showViewMenu);

// ---- Previous and next image -------------------------------------------------
// The images that were edited, in the order they were opened, as a browser
// keeps its pages (also those of other directories, which are shown again
// to go to them): Previous goes back in it and Next forward again (Alt+Left
// and Alt+Right); an image opened otherwise comes after the one that shows,
// in place of those after it.

const visited = [];
let visitAt = -1;
// name -> the directories that were shown when it was last opened: one of
// another directory than is shown now is gone to by showing its directory.
const homeOf = {};
const placeNow = () => dirs.join("\n");
const elsewhere = (name) => homeOf[name] !== undefined && homeOf[name] !== placeNow();

function noteVisit(name) {
  if (visited[visitAt] !== name) {
    visited.splice(visitAt + 1);
    visited.push(name);
    visitAt = visited.length - 1;
  }
  showNav();
}

// The place in `visited`, `step` (-1 or 1) from here, of an image that is
// still listed, or was in another directory; or -1.
function visitFrom(step) {
  for (let i = visitAt + step; i >= 0 && i < visited.length; i += step) {
    if (listed(visited[i]) || elsewhere(visited[i])) return i;
  }
  return -1;
}

// Each button is greyed out without an image to go to; the row gives way to
// the list of images while that is open.
function showNav() {
  $("nav-prev").disabled = visitFrom(-1) < 0;
  $("nav-next").disabled = visitFrom(1) < 0;
  const latest = latestFigure(), btn = $("nav-latest"), there = !!latest && latest.name === current;
  if (there) newFigures = false;
  btn.disabled = !latest || there;
  btn.classList.toggle("fresh", newFigures);
  btn.dataset.tip = "(Shift+O) " + (!latest ? "The newest image." : there ? "This is the newest image." : `${newFigures ? "A new image is here. " : ""}Open the newest image: ${shortName(latest.name)}`);
  $("nav").hidden = figuresOpen;
}

async function goVisit(step) {
  let i = visitFrom(step);
  if (i < 0) return;
  const name = visited[i];
  if (!(await mayLeave())) return;
  // (Saved as another version meanwhile, that one was gone to: the place of
  // `name` is then another, or, after it, gone.)
  i = step < 0 ? visited.lastIndexOf(name, visitAt) : visited.indexOf(name, Math.max(visitAt, 0));
  if (i < 0) return;
  visitAt = i;
  showNav();
  if (listed(name)) { selectFigure(name, true, true); return; }
  // In another directory: that one is shown again. (An image that is gone
  // from there meanwhile is not one to go to any more.)
  openPlace({ name }, true, true).then((there) => {
    if (there === name) return;
    delete homeOf[name];
    for (let k = visited.length - 1; k >= 0; k--) if (visited[k] === name) { visited.splice(k, 1); if (k <= visitAt) visitAt--; }
    if (current) noteVisit(current);
    setStatus(`${name.split("/").pop()} is not there any more`);
  });
}

$("nav-prev").onclick = () => goVisit(-1);
$("nav-next").onclick = () => goVisit(1);
$("nav-latest").onclick = () => { const f = latestFigure(); if (f && f.name !== current) selectFigure(f.name); };
document.addEventListener("keydown", (e) => {
  if (!e.altKey || e.ctrlKey || e.metaKey || e.shiftKey || (e.key !== "ArrowLeft" && e.key !== "ArrowRight")) return;
  e.preventDefault();
  if (!asking()) goVisit(e.key === "ArrowLeft" ? -1 : 1);
});

for (const c of Object.values(canvases)) c.addEventListener("pointerleave", () => { pointer = null; draw(); });

new ResizeObserver(() => { draw(); drawHist(); }).observe(document.querySelector("main"));
// (The images' panes can change in size on their own: redrawn at once, so
// that no frame shows them stretched.)
{
  const panes = new ResizeObserver(() => { if (st() && origImg && view) draw(); });
  for (const c of Object.values(canvases)) panes.observe(c);
}
for (const b of $("mode").querySelectorAll("button[data-mode]")) b.onclick = () => setMode(b.dataset.mode);
document.addEventListener("keydown", (e) => {
  if ((e.target.matches && e.target.matches("input[type=range], input[type=number], input[type=color], input[type=text], select")) || asking() || e.ctrlKey || e.metaKey || e.altKey) return;
  const k = (e.key || "").toLowerCase();
  const up = k === "]", which = brushOf();
  const del = k === "delete" || k === "backspace";
  // The arrows go from tool to tool (left, right) and through the shapes of
  // the one in use (up, down), and stop at the ends. Not where they move
  // within a list or a menu, or with the list of images open.
  const arrow = k.startsWith("arrow") && !e.shiftKey && !figuresOpen && !drag
    && !(e.target.closest && e.target.closest('[role="listbox"], [role="menu"], .dropdown')) ? k.slice(5) : "";
  const kinds = arrow === "up" || arrow === "down" ? Object.keys(shapeOptions(mode()) || {}) : [];
  // (With Shift, S and D are of the image: save it as another, delete it.)
  if (e.shiftKey && k === "s") saveFigure(true);
  else if (e.shiftKey && k === "d") deleteFigure();
  // (O: the list of images, open at the one that shows, to go through with
  // the arrows; with Shift, the latest image.)
  else if (e.shiftKey && k === "o") $("nav-latest").click();
  else if (k === "o") { if ($("figure").firstChild && !$("figure").firstChild.disabled) openFigures(!figuresOpen); }
  else if (TOOL_KEYS[k]) setMode(TOOL_KEYS[k]);
  else if (k === "f" && !e.shiftKey && st() && origImg) fit();  // (the View menu's Fit to Window)
  else if (k === "s") saveFigure();
  else if (arrow === "left" || arrow === "right") setMode(MODES[clamp(MODES.indexOf(mode()) + (arrow === "right" ? 1 : -1), 0, MODES.length - 1)]);
  else if (kinds.length) {
    const to = kinds[clamp(kinds.indexOf(shapes[mode()]) + (arrow === "down" ? 1 : -1), 0, kinds.length - 1)];
    if (to !== shapes[mode()]) setShape(mode(), to);
  }
  else if ((k === "[" || k === "]") && which) setSize(which, up ? Math.max(sizes[which] * 1.15, sizes[which] + 1) : Math.min(sizes[which] / 1.15, sizes[which] - 1));
  // (Escape goes to the Pan tool, with nothing selected any more. In the
  // Pan tool it only unselects, as below.)
  else if (k === "escape" && mode() !== "pan" && !drag && escTaken !== e) { setSel([]); setMode("pan"); }
  else if (k === "escape" && moving() && (pendingArea || pickedMove >= 0 || pickedLink >= 0 || selItems().length)) { pendingArea = null; setSel([]); showMoves(); showLinks(false); }
  else if (del && st() && selGroup()) deleteSel();
  else if (del && st() && moving() && pickedLink >= 0 && !pendingArea) removeLink(pickedLink);
  else if (del && st() && moving() && pickedMove >= 0) deleteMove(pickedMove);
  else if (del && mode() === "move" && pendingArea) { pendingArea = null; showMoves(); draw(); }
  else if (del && st() && pickedThing()) deleteThing(pickedThing());
  else if (del && st() && picked >= 0) deleteStroke(picked);
  else if (k === "escape" && pickedThing()) pickThing(null);
  else return;
  e.preventDefault();
});

// ---- Keep areas -----------------------------------------------------------
// Polygons of photo points around the parts to keep, drawn like erase areas.
// With any, the server leaves out everything outside them; the erase areas
// take away from what is kept. They are of the photo, like the erase areas
// drawn on it: what was moved is kept if it comes from inside one.
//
// `legacy` are brush strokes that keep what is under them, too: those of the
// Highlight tool of before, which cut away what was not highlighted. An image
// committed then still has them, so that it comes out as it did; they can
// only be removed here, all at once.

function keepChanged() { showKeeps(); draw(); schedulePreview(); }

function showKeeps() {
  if (!st()) return;
  const painted = st().legacy.filter((k) => !k.erase).length, n = st().keepAreas.length;
  $("keep-info").textContent = [n ? `${n} keep area${n === 1 ? "" : "s"}` : "", painted ? "what was highlighted before is kept" : ""]
    .filter(Boolean).join(" · ") || "None: the whole photo is kept";
  $("keep-clear").disabled = !painted && !n;
  showSel();
}

// The keep areas over a pane (`to` takes photo points to its screen), the
// one pointed at in the list filled.
function drawKeepAreas(ctx, to) {
  ctx.strokeStyle = ctx.fillStyle = themeColor("--keep");
  st().keepAreas.forEach((pts, i) => {
    polyPath(ctx, pts.map(to));
    if (i === hoverKeep) {
      ctx.globalAlpha = 0.25; ctx.fill(); ctx.globalAlpha = 1;
      ctx.lineWidth = 2.5; ctx.setLineDash([]);
    } else {
      ctx.lineWidth = 1.5; ctx.setLineDash([5, 4]);
    }
    ctx.stroke();
  });
  ctx.setLineDash([]);
}

// The strokes of before that keep what is under them, tinted on the original.
const legacyLayer = document.createElement("canvas");
function drawLegacy(ctx, c, w, h, dpr) {
  if (!st().legacy.length) return;
  hlLayer(legacyLayer, c, dpr, st().legacy, themeColor("--keep"), () => true);
  ctx.globalAlpha = hoverKeep === -2 ? 0.55 : 0.3;
  ctx.drawImage(legacyLayer, 0, 0, w, h);
  ctx.globalAlpha = 1;
}

$("keep-clear").onclick = () => {
  if (!st()) return;
  st().keepAreas = []; st().legacy = [];
  hoverKeep = -1;
  keepChanged();
};

// ---- Shapes ---------------------------------------------------------------
// What is drawn around an area to keep, to erase or to move: a rectangle or an ellipse
// (upright on screen, from corner to corner of the drag) or a lasso. All end
// up as the photo points around the area.

// name -> [label, the paths of its icon (20 x 20, drawn with lines)]
const SHAPES = {
  rect: ["Rectangle", '<rect x="3" y="5" width="14" height="10" rx="1"/>'],
  ellipse: ["Ellipse", '<ellipse cx="10" cy="10" rx="7.5" ry="5.5"/>'],
  lasso: ["Lasso", '<path d="M9.5 3.5c4 0 7.5 1.9 7.5 4.6s-3.3 4.7-7.3 4.7S3 11 3 8.2 5.5 3.5 9.5 3.5z" stroke-dasharray="2.6 2.4"/><path d="M6.6 12.3c-1.7.9-1.6 2.9.1 3.3 1.3.3 2-.8 1.2-1.6s-2.3-.2-2.4 1.1.5 2 1.3 2.4"/>'],
};
const ERASER_ICON = '<path d="M8.500 16.500l-4.700-4.700a1.200 1.200 0 0 1 0-1.700l6.500-6.500a1.200 1.200 0 0 1 1.700 0l4.200 4.200a1.200 1.200 0 0 1 0 1.700l-7 7z"/><path d="M7 7.500l5.500 5.500"/><path d="M8.500 16.500h8"/>';
// What tool `k` can draw (see `shapes`).
const shapeOptions = (k) => (!Object.hasOwn(shapes, k) ? null : k === "select" ? { rect: SHAPES.rect, lasso: SHAPES.lasso }
  : k === "erase" ? { ...SHAPES, eraser: ["Eraser", ERASER_ICON] } : SHAPES);
const shapeSet = {};  // tool -> the function that shows a shape in its dropdown
function setShape(k, v) {
  shapes[k] = v;
  if (shapeSet[k]) shapeSet[k](v);
  savePrefs();
  if (k === "erase" && v === "eraser" && pickedErase >= 0) pickThing(null);
  setMode(k);
}
const lineIcon = (paths, size = 16) => `<svg viewBox="0 0 20 20" width="${size}" height="${size}" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">${paths}</svg>`;

// Make `el` a dropdown (see theme.css) of `options` (value -> [label, icon
// paths]) that shows `value`; `pick` gets the value chosen. `what` names the
// choice for a screen reader. A `compact` one shows only the icon, with the
// label as its tooltip. Returns the function that sets the value it shows.
function setupDropdown(el, options, value, what, pick, compact) {
  el.classList.add("dropdown");
  el.innerHTML = `<button type="button" aria-haspopup="listbox" aria-expanded="false"></button><ul role="listbox" aria-label="${what}" hidden></ul>`;
  const btn = el.firstChild, list = el.lastChild;
  const open = (on) => { list.hidden = !on; btn.setAttribute("aria-expanded", on); };
  const show = () => {
    if (compact) btn.dataset.tip = `${what}: ${options[value][0]}`;
    btn.innerHTML = lineIcon(options[value][1]) + (compact ? "" : `<span>${options[value][0]}</span>`) + lineIcon('<path d="M5.5 8l4.5 4.5 4.5-4.5"/>', 12);
    btn.setAttribute("aria-label", `${what}: ${options[value][0]}`);
    for (const li of list.children) li.setAttribute("aria-selected", li.dataset.value === value);
  };
  for (const [key, [label, paths]] of Object.entries(options)) {
    const li = document.createElement("li");
    li.setAttribute("role", "option"); li.tabIndex = -1; li.dataset.value = key;
    li.innerHTML = lineIcon(paths) + `<span>${label}</span>`;
    // (preventDefault: inside a <label>, the click would press its first button too.)
    li.onclick = (e) => { e.preventDefault(); value = key; show(); open(false); btn.focus(); pick(key); };
    list.appendChild(li);
  }
  btn.onclick = () => {
    open(list.hidden);
    if (!list.hidden) list.querySelector('[aria-selected="true"]').focus();
  };
  el.addEventListener("keydown", (e) => {
    const items = [...list.children], at = items.indexOf(document.activeElement);
    if (e.key === "Escape" && !list.hidden) { open(false); btn.focus(); }
    else if (e.key === "ArrowDown" || e.key === "ArrowUp") {
      open(true);
      items[clamp((at < 0 ? items.findIndex((li) => li.dataset.value === value) : at) + (e.key === "ArrowDown" ? 1 : -1) * (at >= 0), 0, items.length - 1)].focus();
    } else if ((e.key === "Enter" || e.key === " ") && at >= 0) items[at].click();
    else return;
    e.preventDefault(); e.stopPropagation();
  });
  document.addEventListener("pointerdown", (e) => { if (!el.contains(e.target)) open(false); });
  show();
  return (v) => { value = v; show(); };
}

// The photo points of the shape that drag `d` has drawn so far in its pane.
function dragPoints(d) {
  if (d.shape === "lasso") return d.pts;
  const from = paneFrom(d.pane), [x0, y0] = d.m, [x1, y1] = d.at;
  if (d.shape === "rect") return boxQuad([x0, y0, x1, y1]).map(([x, y]) => from(x, y));
  const cx = (x0 + x1) / 2, cy = (y0 + y1) / 2, rx = Math.abs(x1 - x0) / 2, ry = Math.abs(y1 - y0) / 2;
  const n = clamp(Math.round((rx + ry) / 3), 24, 96);  // enough points for a smooth outline
  return Array.from({ length: n }, (_, i) => {
    const t = 2 * Math.PI * i / n;
    return from(cx + rx * Math.cos(t), cy + ry * Math.sin(t));
  });
}

// Whether polygons a and b (lists of points) have a point in common.
function polysOverlap(a, b) {
  const side = (p, q, r) => Math.sign((q[0] - p[0]) * (r[1] - p[1]) - (q[1] - p[1]) * (r[0] - p[0]));
  const cross = (p, q, r, t) => side(p, q, r) !== side(p, q, t) && side(r, t, p) !== side(r, t, q);
  for (let i = 0; i < a.length; i++) {
    for (let j = 0; j < b.length; j++) {
      if (cross(a[i], a[(i + 1) % a.length], b[j], b[(j + 1) % b.length])) return true;
    }
  }
  return inPolygon(a[0], b) || inPolygon(b[0], a);
}

// Whether erase area `pts` has to do with moved area `o`: it is over where
// that came from or where it is now.
// (A pasted image comes from nowhere in the photo.)
const eraseMeets = (pts, o) => (!o.paste && polysOverlap(pts, o.points)) || polysOverlap(pts, o.points.map((p) => applyM(o.matrix, p)));

// A new erase area around photo points `pts`, drawn in pane `pane`. It takes
// out what is there when it is drawn, and nothing that is moved there (or
// drawn there with the pen) later. One drawn on the photo erases the photo.
// One drawn on the cleaned image after areas of it were moved erases what
// shows there: it goes among the moved areas, after the last one that it has
// to do with (see eraseMeets), so that those after it are not erased by it;
// with none, it erases the photo too.
function addErase(pts, pane) {
  const moves = st().moves;
  let at = pane === "clean" ? moves.length : 0;
  while (at > 0 && (moves[at - 1].erase || !eraseMeets(pts, moves[at - 1]))) at--;
  if (at > 0) {
    moves.splice(at, 0, { points: pts, erase: true });
    if (pickedMove >= at) pickedMove++;
  } else st().erase.push({ lasso: pts });
  shapesChanged();
}

// ---- Move areas -----------------------------------------------------------
// Parts of the cleaned image that are moved, in the order they were made:
// {points, matrix}, the photo points around the area and the matrix
// [a, b, c, d, e, f] that takes each photo point (x, y) of it to where it
// goes, (a x + b y + c, d x + e y + f). The server takes the ink inside the
// points out and puts it down there, each area working on the image as the
// ones before it left it. Among them, {points, erase: true} is an erase area
// drawn on the cleaned image over something that was moved, or over where it
// came from: it blanks out what is there then (see addErase).
//
// An area is drawn like an erase area, on either image, and is then selected:
// drag inside its frame to move it, the frame's corners to scale it (Shift:
// each side by itself), its edges to stretch it, and the round handle above
// it (or just outside a corner) to turn it. Pen strokes that are wholly
// inside it go along.
//
// A pasted image is among them too: {paste, size, points, matrix}, the name
// the server keeps its picture under, its size [w, h], its corners in its
// own pixels and the matrix that takes those to photo points. The server
// puts the picture down there as it is, uncleaned, over what the areas
// before it left; what comes after it (erase areas, moved areas, the pen,
// the crop) works on it as on the rest of the image. It is selected, moved,
// scaled and turned like a moved area (see addPaste).

const IDENT = [1, 0, 0, 0, 1, 0];
const applyM = ([a, b, c, d, e, f], [x, y]) => [a * x + b * y + c, d * x + e * y + f];
// A after B.
const composeM = (A, B) => [A[0] * B[0] + A[1] * B[3], A[0] * B[1] + A[1] * B[4], A[0] * B[2] + A[1] * B[5] + A[2],
                            A[3] * B[0] + A[4] * B[3], A[3] * B[1] + A[4] * B[4], A[3] * B[2] + A[4] * B[5] + A[5]];
function invertM([a, b, c, d, e, f]) {
  const det = a * e - b * d, ia = e / det, ib = -b / det, id = -d / det, ie = a / det;
  return [ia, ib, -(ia * c + ib * f), id, ie, -(id * c + ie * f)];
}
const scaleOfM = (M) => Math.sqrt(Math.abs(M[0] * M[4] - M[1] * M[3]));
const sameM = (A, B) => A.every((v, i) => Math.abs(v - B[i]) < 1e-9);

const ROT_STEM = 26;  // CSS pixels from the frame's top edge to the handle that turns it
const xfCursors = { move: "move", corner: "grab", edge: "grab", rotate: ROTATE_CURSOR };

// The area that is selected: one drawn and not moved yet, a moved one, an
// added image, or else a highlight stroke, erase area or keep area (a
// "thing", see pickedThing).
function activeArea() {
  return pendingArea || (st() && pickedMove >= 0 && st().moves[pickedMove])
    || (st() && pickedLink >= 0 && st().links[pickedLink] && linkArea(pickedLink)) || pickedThing();
}

// A highlight stroke, an erase area or a keep area that is selected has the
// Move tool's frame too, in Move mode and with its own tool: it is moved,
// scaled and turned by it, which changes its points (a stroke's width too).
// As an area: its points, as they are (`pad`: half a stroke's width, which
// the frame is around), and what it is (`thing`: "hl", "erase" or "keep";
// `i`: which).
function thingArea(kind, i) {
  const s = st();
  if (kind === "hl") return { points: s.hl[i].points, matrix: IDENT, pad: s.hl[i].width / 2, thing: kind, i };
  return { points: kind === "keep" ? s.keepAreas[i] : eraseItems()[i].pts, matrix: IDENT, pad: 0, thing: kind, i };
}

function pickedThing() {
  const s = st(), m = mode(), can = (kind) => moving() || m === kind;
  if (!s) return null;
  if (can("hl") && picked >= 0 && s.hl[picked] && !s.hl[picked].erase) return thingArea("hl", picked);
  if (can("erase") && pickedErase >= 0 && eraseItems()[pickedErase]) return thingArea("erase", pickedErase);
  if (can("keep") && pickedKeep >= 0 && s.keepAreas[pickedKeep]) return thingArea("keep", pickedKeep);
  return null;
}

// Select thing `hit` ({kind, i}; null: none).
function pickThing(hit) {
  picked = hit && hit.kind === "hl" ? hit.i : -1;
  pickedErase = hit && hit.kind === "erase" ? hit.i : -1;
  pickedKeep = hit && hit.kind === "keep" ? hit.i : -1;
  multi = hit && mode() === "select" ? [hit] : [];
  showStrokes(); showShapes(); showKeeps(); draw();
}

// The topmost thing of `kinds` that photo point p, of pane `name`, is on:
// {kind, i}, or null. (Highlights count where they show.)
function thingAt(p, name, kinds) {
  const s = st(), last = (list, pts) => { for (let i = list.length - 1; i >= 0; i--) if (inPolygon(p, pts(list[i]))) return i; return -1; };
  if (kinds.includes("erase")) { const i = last(eraseItems(), (e) => e.pts); if (i >= 0) return { kind: "erase", i }; }
  if (kinds.includes("hl") && (name === "orig" || mode() === "hl")) { const i = strokeAt(p); if (i >= 0) return { kind: "hl", i }; }
  if (kinds.includes("keep")) { const i = last(s.keepAreas, (a) => a); if (i >= 0) return { kind: "keep", i }; }
  return null;
}

// Whether photo point p is on thing `area` itself (not just in its frame).
const onThing = (area, p) => (area.thing === "hl" ? lineDistance(p, area.points) <= area.pad : inPolygon(p, area.points));

function putThing(area, pts, width, feather) {
  const s = st();
  if (area.thing === "hl") {
    s.hl[area.i].points = pts; s.hl[area.i].width = width;
    if (Number.isFinite(feather)) s.hl[area.i].feather = feather;
  }
  else if (area.thing === "keep") s.keepAreas[area.i] = pts;
  else eraseItems()[area.i].put(pts);
}

function thingChanged(kind) {
  if (kind === "hl") hlChanged();
  else if (kind === "keep") keepChanged();
  else { showMoves(); shapesChanged(); }
  recordHistory();  // each gesture is a step of its own to undo
}

function deleteThing(area) {
  if (area.thing === "hl") { deleteStroke(area.i); return; }
  multi = [];
  if (area.thing === "keep") st().keepAreas.splice(area.i, 1);
  else eraseItems()[area.i].remove();
  pickedErase = pickedKeep = hover = hoverKeep = -1;
  thingChanged(area.thing);
}

// A click with the Pan tool at screen point m of pane `name`: what is there
// is selected, with the tool that edits it. Whether anything was.
function activateAt(m, name) {
  if (!st() || !origImg || !view) return false;
  const p = paneFrom(name)(...m);
  const pen = penAt(p), link = name === "clean" ? linkAt(p) : -1, moved = link >= 0 ? -1 : moveAt(p, name);
  if (pen >= 0) {
    setMode("select"); setSel([{ kind: "pen", i: pen }]);
  } else if (link >= 0 || moved >= 0) {
    pendingArea = null; pickedLink = link; pickedMove = moved;
    setMode("move"); showMoves(); showLinks(false); draw();
  } else {
    const hit = thingAt(p, name, ["erase", "hl", "keep"]);
    if (!hit) return false;
    setMode(hit.kind); pickThing(hit);
  }
  return true;
}

// The frame of an area: the box around its points that is upright as the
// photo is shown, as four photo points (top-left, top-right, bottom-right,
// bottom-left). The area's matrix takes it to where its handles are.
function areaFrame(area) {
  if (area.paste) return area.points.map((p) => p.slice());  // its own corners
  if (area.out) {  // an added image, in the output's pixels: upright there as it is
    const xs = area.points.map((p) => p[0]), ys = area.points.map((p) => p[1]);
    return boxQuad([Math.min(...xs), Math.min(...ys), Math.max(...xs), Math.max(...ys)]);
  }
  const uv = area.points.map(toScreenDir), us = uv.map((p) => p[0]), vs = uv.map((p) => p[1]), pad = area.pad || 0;
  const u0 = Math.min(...us) - pad, u1 = Math.max(...us) + pad, v0 = Math.min(...vs) - pad, v1 = Math.max(...vs) + pad;
  const a = rad(st().angle), c = Math.cos(a), s = Math.sin(a), [cx, cy] = centre();
  return [[u0, v0], [u1, v0], [u1, v1], [u0, v1]].map(([u, v]) => [cx + c * u + s * v, cy - s * u + c * v]);
}

// Where an area's handles are on screen (`to` takes photo points there): the
// frame's corners, the middles of its edges, and the handle that turns it.
function areaHandles(area, to) {
  if (area.out) to = outTo();
  const corners = areaFrame(area).map((p) => to(applyM(area.matrix, p))), edges = edgeMids(corners);
  const mid = [0, 1].map((k) => (corners[0][k] + corners[2][k]) / 2);
  let up = [edges[0][0] - mid[0], edges[0][1] - mid[1]];
  const len = Math.hypot(...up);
  up = len > 1e-6 ? [up[0] / len, up[1] / len] : [0, -1];
  return { corners, edges, rot: [edges[0][0] + up[0] * ROT_STEM, edges[0][1] + up[1] * ROT_STEM] };
}

// What a press at screen point m in pane `name` grabs of the selected area:
// {what: "move", "corner", "edge" or "rotate", i}, or null for none of it (a
// new shape is drawn then).
function moveTarget(m, name) {
  const area = activeArea();
  if (!area || ((area.link !== undefined || area.paste) && name !== "clean")) return null;
  const h = areaHandles(area, paneTo(name)), near = (p, r = 9) => Math.hypot(p[0] - m[0], p[1] - m[1]) <= r;
  if (near(h.rot)) return { what: "rotate" };
  const corner = h.corners.findIndex((p) => near(p));
  if (corner >= 0) return { what: "corner", i: corner };
  const edge = h.edges.findIndex((p) => near(p));
  if (edge >= 0) return { what: "edge", i: edge };
  // With its own tool, a thing is moved by a drag on itself: the rest of its
  // frame, and around it, is for the tool to paint or draw on.
  const own = area.thing && !moving();
  if (inPolygon(m, h.corners) && (!own || onThing(area, paneFrom(name)(...m)))) return { what: "move" };
  if (!own && h.corners.some((p) => near(p, ROTATE_REACH))) return { what: "rotate" };
  return null;
}

// The topmost moved area that photo point p of pane `name` is in: where it
// is now, or on the original where it was taken from (as it shows there); or -1.
function moveAt(p, name) {
  const moves = st().moves;
  for (let i = moves.length - 1; i >= 0; i--) {
    if (moves[i].erase || (moves[i].paste && name === "orig")) continue;  // (a pasted image is not of the photo)
    if (inPolygon(p, name === "orig" ? moves[i].points : moves[i].points.map((q) => applyM(moves[i].matrix, q)))) return i;
  }
  return -1;
}

// The pen strokes that are wholly inside photo polygon `outline`, as they are.
function pensInside(outline) {
  return st().pen.flatMap((k, j) => (k.points.every((p) => inPolygon(p, outline)) ? [{ j, points: k.points, width: k.width, feather: k.feather }] : []));
}

// Take pen strokes `pens` (see pensInside) through matrix D.
function movePens(pens, D, round) {
  const r1 = (v) => (round ? Math.round(v * 10) / 10 : v), k = scaleOfM(D);
  for (const pen of pens) {
    const stroke = st().pen[pen.j];
    stroke.points = pen.points.map((q) => applyM(D, q).map(r1));
    stroke.width = round ? Math.max(r1(pen.width * k), 1) : pen.width * k;
    if (Number.isFinite(pen.feather)) stroke.feather = Math.round(pen.feather * k * 10) / 10;
  }
}

// A gesture on the selected area (moved area `n` from here on) begins: `t` is
// what was grabbed (see moveTarget), at screen point m of pane `name`. An area that was only drawn
// so far joins the moved areas now.
function startXf(t, name, m) {
  const thing = activeArea();
  if (thing && thing.thing) {  // its points are all there is to it
    return { kind: "xf", ...t, pane: name, n: -1, link: -1, thing, pts0: thing.points.map((p) => p.slice()), w0: thing.pad * 2,
             f0: thing.thing === "hl" ? st().hl[thing.i].feather : undefined,
             fresh: false, again: -1, M0: IDENT.slice(), inv: IDENT.slice(), F: areaFrame(thing), p0: paneFrom(name)(...m), pens: [] };
  }
  if (!pendingArea && pickedLink >= 0) {  // an added image: its matrix is all there is to it
    const area = linkArea(pickedLink), M0 = area.matrix.slice();
    return { kind: "xf", ...t, pane: name, n: -1, link: pickedLink, fresh: false, again: -1, M0,
             was: st().links[pickedLink].matrix.slice(),
             inv: invertM(M0), F: areaFrame(area), p0: outFrom()(...m), pens: [] };
  }
  const fresh = !!pendingArea, moves = st().moves;
  let again = -1;
  if (fresh) {
    moves.push({ points: pendingArea.points, matrix: IDENT.slice() });
    pickedMove = moves.length - 1;
    pendingArea = null;
  } else if (moves.some((e, i) => i > pickedMove && e.erase && eraseMeets(e.points, moves[pickedMove]))) {
    // Something of this area, or of where it came from, was erased since it
    // was moved. To move it again is then a new move, of what is there now:
    // what was erased of it stays so, and no erase area takes anything out
    // of it where it goes.
    const was = moves[again = pickedMove];
    moves.push({ points: was.points.map((p) => applyM(was.matrix, p).map((v) => Math.round(v * 10) / 10)), matrix: IDENT.slice() });
    pickedMove = moves.length - 1;
  }
  const o = moves[pickedMove], M0 = o.matrix.slice();
  return { kind: "xf", ...t, pane: name, n: pickedMove, fresh, again, M0, inv: invertM(M0), F: areaFrame(o),
           p0: paneFrom(name)(...m), pens: pensInside(o.points.map((p) => applyM(M0, p))) };
}

// ... goes on, with the pointer at screen point m. `free`: Shift is down.
function dragXf(d, m, free) {
  // (An added image is handled in the output's pixels.)
  const p = (d.link >= 0 ? outFrom() : paneFrom(d.pane))(...m), F = d.F;
  let M;
  if (d.what === "move") {
    M = composeM([1, 0, p[0] - d.p0[0], 0, 1, p[1] - d.p0[1]], d.M0);
  } else if (d.what === "rotate") {
    // About the middle of the frame, where it is now.
    const C = applyM(d.M0, [(F[0][0] + F[2][0]) / 2, (F[0][1] + F[2][1]) / 2]);
    let t = Math.atan2(p[1] - C[1], p[0] - C[0]) - Math.atan2(d.p0[1] - C[1], d.p0[0] - C[0]);
    if (free) t = Math.round(t / (Math.PI / 12)) * Math.PI / 12;
    const c = Math.cos(t), s = Math.sin(t);
    M = composeM([c, -s, C[0] - c * C[0] + s * C[1], s, c, C[1] - s * C[0] - c * C[1]], d.M0);
  } else {
    // Scale the area as it was drawn, along its frame, away from the corner
    // or edge opposite the handle (A), which stays where it is: the handle
    // (H) follows the pointer.
    const mid = (i) => [(F[i][0] + F[(i + 1) % 4][0]) / 2, (F[i][1] + F[(i + 1) % 4][1]) / 2];
    const corner = d.what === "corner";
    const H = corner ? F[d.i] : mid(d.i), A = corner ? F[(d.i + 2) % 4] : mid((d.i + 2) % 4);
    const unit = (a, b) => { const v = [b[0] - a[0], b[1] - a[1]], n = Math.hypot(...v) || 1; return [v[0] / n, v[1] / n]; };
    const eu = unit(F[0], F[1]), ev = unit(F[0], F[3]);
    const q0 = applyM(d.inv, d.p0), q = applyM(d.inv, p);
    const at = [q[0] - q0[0] + H[0] - A[0], q[1] - q0[1] + H[1] - A[1]], was = [H[0] - A[0], H[1] - A[1]];
    const dot = (a, b) => a[0] * b[0] + a[1] * b[1];
    const ratio = (e) => (Math.abs(dot(was, e)) < 1e-6 ? 1 : Math.max(dot(at, e) / dot(was, e), 0.02));
    let su = 1, sv = 1;
    if (corner && !free) su = sv = Math.max(dot(at, was) / (dot(was, was) || 1), 0.02);
    else if (corner) { su = ratio(eu); sv = ratio(ev); }
    else if (d.i % 2) su = ratio(eu);  // the right or left edge
    else sv = ratio(ev);
    const L = [su * eu[0] * eu[0] + sv * ev[0] * ev[0], su * eu[0] * eu[1] + sv * ev[0] * ev[1],
               su * eu[1] * eu[1] + sv * ev[1] * ev[1]];
    M = composeM(d.M0, [L[0], L[1], A[0] - L[0] * A[0] - L[1] * A[1], L[1], L[2], A[1] - L[1] * A[0] - L[2] * A[1]]);
  }
  if (d.thing) {
    d.M = M;
    putThing(d.thing, d.pts0.map((q) => applyM(M, q)), d.w0 * scaleOfM(M), d.f0 * scaleOfM(M));
    return;
  }
  if (d.link >= 0) st().links[d.link].matrix = linkFromOut(M);
  else st().moves[d.n].matrix = M;
  movePens(d.pens, composeM(M, d.inv));
  showMoves();
}

// ... and ends. An area that was only drawn and is still where it was stays
// just selected.
function endXf(d) {
  if (d.thing) {
    if (!d.M || sameM(d.M, IDENT)) {
      // A click: on what is there (which can be something else, inside this one).
      putThing(d.thing, d.pts0, d.w0, d.f0);
      if (moving()) selectAt(d.p0, d.pane);
      else pickThing(thingAt(d.p0, d.pane, [d.thing.thing]));
      return;
    }
    const r1 = (v) => Math.round(v * 10) / 10;
    putThing(d.thing, d.pts0.map((q) => applyM(d.M, q).map(r1)), Math.max(r1(d.w0 * scaleOfM(d.M)), 1), r1(d.f0 * scaleOfM(d.M)));
    thingChanged(d.thing.thing);
    return;
  }
  const o = d.link >= 0 ? st().links[d.link] : st().moves[d.n];
  if (sameM(o.matrix, d.link >= 0 ? d.was : d.M0)) {
    if (d.fresh) { st().moves.splice(d.n, 1); pickedMove = -1; pendingArea = { points: o.points, matrix: IDENT }; }
    else if (d.again >= 0) { st().moves.splice(d.n, 1); pickedMove = d.again; }
    showMoves(); draw();
    return;
  }
  o.matrix = o.matrix.map((v) => Math.round(v * 1e6) / 1e6);
  movePens(d.pens, composeM(o.matrix, d.inv), true);
  movesChanged();
}

// A click in Move mode at photo point p of pane `name` selects what is there:
// an added image (they are over the rest), a moved area, or else an erase
// area, a highlight or a keep area; or nothing.
function selectAt(p, name) {
  if (mode() === "select") { const hit = hitAt(p, name); setSel(hit ? [hit] : []); return; }
  pendingArea = null;
  pickedLink = name === "clean" ? linkAt(p) : -1;
  pickedMove = pickedLink >= 0 ? -1 : moveAt(p, name);
  pickThing(pickedLink >= 0 || pickedMove >= 0 ? null : thingAt(p, name, ["erase", "hl", "keep"]));
  showMoves(); showLinks();
}

// A shape drawn in Move mode ends: the area inside `pts` is selected (null:
// too small to be one). A click instead selects the moved area under it, or
// none.
function endMoveShape(d, pts) {
  if (Math.hypot(d.at[0] - d.m[0], d.at[1] - d.m[1]) < 4) {
    selectAt(paneFrom(d.pane)(...d.m), d.pane);
    return;
  } else if (pts) {
    pendingArea = { points: pts, matrix: IDENT };
    pickedMove = pickedLink = picked = pickedErase = pickedKeep = -1;
    showStrokes(); showShapes(); showKeeps();
  }
  showMoves(); showLinks(); draw();
}

// Put moved area i back where it was, with the pen strokes inside it (a copy
// just goes, and so does a pasted image).
function deleteMove(i) {
  const o = st().moves[i];
  if (!o.copy && !o.paste) movePens(pensInside(o.points.map((p) => applyM(o.matrix, p))), invertM(o.matrix), true);
  st().moves.splice(i, 1);
  pickedMove = hoverMove = -1;
  multi = [];
  movesChanged();
}

function movesChanged() {
  showLinks();
  // Erase areas that no moved area comes before any more erase the photo.
  const moves = st().moves;
  while (moves.length && moves[0].erase) { st().erase.push({ lasso: moves.shift().points }); pickedMove--; }
  if (pickedMove < 0) pickedMove = -1;
  showMoves(); showShapes(); showPen(); draw(); schedulePreview();
  recordHistory();  // each gesture is a step of its own to undo
}

// How far a moved area has gone, been turned and scaled, in words.
function describeMove(o) {
  // (A pasted image: as it is in the output, where it was put upright.)
  const [a, b, , d, e] = o.paste ? linkOut(o.matrix) : o.matrix, F = areaFrame(o);
  if (o.paste) {
    const turn = normAngle(Math.atan2(d, a) * 180 / Math.PI), sx = Math.hypot(a, d), sy = Math.hypot(b, e), pc = (v) => Math.round(v * 100) + "%";
    return `pasted image, ${o.size[0]} × ${o.size[1]} px` + (Math.abs(turn) >= 0.05 ? ` · turned ${turn.toFixed(1)}°` : "")
      + (Math.abs(sx - 1) >= 0.005 || Math.abs(sy - 1) >= 0.005 ? " · scaled " + (Math.abs(sx - sy) < 0.005 ? pc(sx) : `${pc(sx)} × ${pc(sy)}`) : "");
  }
  const c0 = [(F[0][0] + F[2][0]) / 2, (F[0][1] + F[2][1]) / 2], c1 = applyM(o.matrix, c0);
  const parts = [], dx = Math.round(c1[0] - c0[0]), dy = Math.round(c1[1] - c0[1]);
  if (dx || dy) parts.push(`moved ${dx}, ${dy} px`);
  const turn = normAngle(Math.atan2(d, a) * 180 / Math.PI);
  if (Math.abs(turn) >= 0.05) parts.push(`turned ${turn.toFixed(1)}°`);
  const sx = Math.hypot(a, d), sy = Math.hypot(b, e), pc = (v) => Math.round(v * 100) + "%";
  if (Math.abs(sx - 1) >= 0.005 || Math.abs(sy - 1) >= 0.005) parts.push("scaled " + (Math.abs(sx - sy) < 0.005 ? pc(sx) : `${pc(sx)} × ${pc(sy)}`));
  return (o.copy ? "copy, " : "") + (parts.join(" · ") || "not moved");
}

function showMoves() {
  if (!st()) return;
  const n = st().moves.filter((o) => !o.erase).length;
  $("move-delete").disabled = pickedMove < 0;
  $("move-clear").disabled = !n;
  const o = pickedMove >= 0 && st().moves[pickedMove];
  $("move-info").textContent = pendingArea ? "Area selected: drag it, or its handles"
    : o && !o.erase && origImg ? describeMove(o)[0].toUpperCase() + describeMove(o).slice(1)
    : n ? `${n} moved area${n === 1 ? "" : "s"}` : "Nothing moved";
  showSel();
}

// The moved areas over a pane (`to` takes photo points to its screen). On
// the scanned image, where they are now: with the Move or Select tool, or if
// they `always` show, or the one pointed at. On the original (`origin`),
// which shows the photo as it is, where each was taken from: all of them.
function drawMoves(ctx, to, always, origin) {
  ctx.strokeStyle = ctx.fillStyle = themeColor("--move");
  st().moves.forEach((o, i) => {
    if (o.erase || (origin && o.paste) || (!origin && (i === pickedMove || (!always && !moving() && i !== hoverMove)))) return;
    polyPath(ctx, o.points.map((p) => to(origin ? p : applyM(o.matrix, p))));
    if (i === hoverMove) {
      ctx.globalAlpha = 0.25; ctx.fill(); ctx.globalAlpha = 1;
      ctx.lineWidth = 2.5; ctx.setLineDash([]);
    } else {
      ctx.lineWidth = 1.5; ctx.setLineDash([5, 4]);
    }
    ctx.stroke();
  });
  ctx.setLineDash([]);
}

// The selected area: where it was taken from, its outline where it is now,
// and its frame with the handles.
function drawActiveArea(ctx, to, name) {
  const area = activeArea();
  if (!area || (!area.thing && !moving()) || ((area.link !== undefined || area.paste) && name !== "clean")) return;
  if (area.thing === "hl" && name === "clean" && mode() !== "hl" && !moving()) return;
  const col = themeColor, h = areaHandles(area, to);
  if (area.out) to = outTo();
  ctx.strokeStyle = col({ hl: "--highlight-picked", erase: "--erase", keep: "--keep" }[area.thing] || "--move");
  if (area.link === undefined && !area.paste && !sameM(area.matrix, IDENT)) {
    ctx.lineWidth = 1; ctx.setLineDash([2, 4]);
    polyPath(ctx, area.points.map(to)); ctx.stroke();
  }
  ctx.lineWidth = 2; ctx.setLineDash([]);
  if (area.thing !== "hl") { polyPath(ctx, area.points.map((p) => to(applyM(area.matrix, p)))); ctx.stroke(); }
  ctx.lineWidth = 1; ctx.setLineDash([4, 3]);
  polyPath(ctx, h.corners); ctx.stroke();
  ctx.setLineDash([]);
  polyPath(ctx, [h.edges[0], h.rot], false); ctx.stroke();
  ctx.fillStyle = col("--handle");
  ctx.lineWidth = 2;
  for (const [x, y] of h.corners) { ctx.fillRect(x - 5, y - 5, 10, 10); ctx.strokeRect(x - 5, y - 5, 10, 10); }
  for (const [x, y] of [...h.edges, h.rot]) {
    ctx.beginPath(); ctx.arc(x, y, 4.5, 0, 2 * Math.PI); ctx.fill(); ctx.stroke();
  }
}

// ---- Select ---------------------------------------------------------------
// The Select tool selects anything that was drawn or put on the images: a
// click selects what is there, a rectangle or a lasso (see `shapes`) all that
// has a point inside it; with Ctrl, they are added to (or, by a click, taken
// from) what is selected. `multi` has them as {kind, i}: "hl" (a highlight
// stroke), "erase", "keep", "move" (a moved area) or "link" (an added
// image), with the index that kind has elsewhere; pen strokes are in
// pickedPen. One thing that is not a pen stroke is selected as with its own
// tool, and has the Move tool's frame. Several things, or pen strokes, are
// moved together by a drag on one of them, and deleted together.

const selItems = () => [...multi, ...[...pickedPen].map((i) => ({ kind: "pen", i }))];
const selGroup = () => mode() === "select" && (pickedPen.size > 0 || multi.length > 1);

// Select `items` (of any kind, pen strokes too).
function setSel(items) {
  multi = items.filter((t) => t.kind !== "pen");
  pickedPen.clear();
  for (const t of items) if (t.kind === "pen") pickedPen.add(t.i);
  const one = multi.length === 1 && !pickedPen.size ? multi[0] : null, is = (kind) => (one && one.kind === kind ? one.i : -1);
  pendingArea = null;
  picked = is("hl"); pickedErase = is("erase"); pickedKeep = is("keep"); pickedMove = is("move"); pickedLink = is("link");
  showStrokes(); showMoves(); showLinks(false); showOptions();
  draw();
}

function showSel() {
  const n = mode() === "select" ? selItems().length : 0;
  $("sel-info").textContent = n ? `${n} selected` : "Nothing selected";
  $("sel-delete").disabled = !n;
}

// The topmost thing of any kind at photo point p of pane `name`: {kind, i}, or null.
function hitAt(p, name) {
  const pen = penAt(p);
  if (pen >= 0) return { kind: "pen", i: pen };
  const link = name === "clean" ? linkAt(p) : -1;
  if (link >= 0) return { kind: "link", i: link };
  const moved = moveAt(p, name);
  if (moved >= 0) return { kind: "move", i: moved };
  return thingAt(p, name, ["erase", "hl", "keep"]);
}

// The photo points of selected thing t, where it is now (an added image: its
// corners in the output's pixels, see linkArea).
function selPoints(t, name) {
  const s = st();
  if (t.kind === "move" && name === "orig") return s.moves[t.i].paste ? [] : s.moves[t.i].points;
  if (t.kind === "pen") return s.pen[t.i].points;
  if (t.kind === "hl") return s.hl[t.i].points;
  if (t.kind === "keep") return s.keepAreas[t.i];
  if (t.kind === "erase") return eraseItems()[t.i].pts;
  if (t.kind === "move") return s.moves[t.i].points.map((q) => applyM(s.moves[t.i].matrix, q));
  const area = linkArea(t.i);
  return area ? area.points.map((q) => applyM(area.matrix, q)) : [];
}

// Whether photo point p of pane `name` is on something that is selected.
function selHit(p, name) {
  const s = st(), slack = 4 / view.s;
  return selItems().some((t) => {
    if (t.kind === "pen") return lineDistance(p, s.pen[t.i].points) <= s.pen[t.i].width / 2 + slack;
    if (t.kind === "hl") return lineDistance(p, s.hl[t.i].points) <= s.hl[t.i].width / 2;
    if (t.kind === "link") return name === "clean" && inPolygon(mapPoint(cleanGeom().to, p), selPoints(t));
    return inPolygon(p, selPoints(t, name));
  });
}

// All that has a point inside photo polygon `poly`, drawn in pane `name`.
// (Highlights only on the original, where they show.)
function thingsIn(poly, name) {
  const s = st(), found = [], inside = (pts) => pts.some((q) => inPolygon(q, poly));
  const add = (kind, i) => { if (inside(selPoints({ kind, i }, name))) found.push({ kind, i }); };
  if (name === "orig") s.hl.forEach((k, i) => { if (!k.erase) add("hl", i); });
  eraseItems().forEach((_, i) => add("erase", i));
  s.keepAreas.forEach((_, i) => add("keep", i));
  s.moves.forEach((o, i) => { if (!o.erase) add("move", i); });
  if (name === "clean") {
    const out = poly.map((q) => mapPoint(cleanGeom().to, q));
    s.links.forEach((_, i) => { if (selPoints({ kind: "link", i }).some((q) => inPolygon(q, out))) found.push({ kind: "link", i }); });
  }
  s.pen.forEach((k, i) => { if (!k.erase) add("pen", i); });
  return found;
}

// A gesture of the Select tool ends: a click (on what is there), or a shape
// around photo points `pts` (null: too small to be one).
function endSelect(d, pts) {
  const same = (a, b) => a.kind === b.kind && a.i === b.i, had = d.add ? selItems() : [];
  if (Math.hypot(d.at[0] - d.m[0], d.at[1] - d.m[1]) < 4) {
    const hit = hitAt(paneFrom(d.pane)(...d.m), d.pane);
    if (hit && had.some((t) => same(t, hit))) setSel(had.filter((t) => !same(t, hit)));
    else setSel(hit ? [...had, hit] : had);
  } else if (pts) {
    setSel([...had, ...thingsIn(pts, d.pane).filter((t) => !had.some((k) => same(k, t)))]);
  } else draw();
}

// A drag on one of several selected things begins, at screen point m of pane
// `name`: they all go with it, as they are (`was`: the points, or the matrix,
// of each).
function startGroup(m, name) {
  const s = st();
  return { kind: "group", pane: name, m, p0: paneFrom(name)(...m), moved: false,
           items: selItems().map((t) => ({ ...t, was: t.kind === "move" ? s.moves[t.i].matrix.slice()
             : t.kind === "link" ? s.links[t.i].matrix.slice() : selPoints(t).map((q) => q.slice()) })) };
}

// ... goes on, with the pointer at screen point m (`round`: for good).
function dragGroup(d, m, round) {
  const s = st(), p = paneFrom(d.pane)(...m), dx = p[0] - d.p0[0], dy = p[1] - d.p0[1];
  const r = (v, n = 10) => (round ? Math.round(v * n) / n : v), shift = (pts) => pts.map(([x, y]) => [r(x + dx), r(y + dy)]);
  if (Math.hypot(m[0] - d.m[0], m[1] - d.m[1]) >= 4) d.moved = true;
  d.at = m;
  for (const t of d.items) {
    if (t.kind === "pen") s.pen[t.i].points = shift(t.was);
    else if (t.kind === "hl") s.hl[t.i].points = shift(t.was);
    else if (t.kind === "keep") s.keepAreas[t.i] = shift(t.was);
    else if (t.kind === "erase") eraseItems()[t.i].put(shift(t.was));
    else {
      // (Both matrices end in a photo point: see Move areas and Added images.)
      const M = t.was.slice();
      M[2] = r(M[2] + dx, 1e6); M[5] = r(M[5] + dy, 1e6);
      (t.kind === "move" ? s.moves[t.i] : s.links[t.i]).matrix = M;
    }
  }
}

// ... and ends: one step to undo. A click instead selects what is there.
function endGroup(d) {
  if (!d.moved) {
    dragGroup(d, d.m);
    const hit = hitAt(d.p0, d.pane);
    setSel(hit ? [hit] : []);
    return;
  }
  dragGroup(d, d.at, true);
  const has = (kind) => d.items.some((t) => t.kind === kind);
  batching = true;
  try {
    if (has("hl")) hlChanged();
    if (has("keep")) keepChanged();
    if (has("erase")) shapesChanged();
    if (has("move")) movesChanged();
    if (has("link")) linksChanged();
    if (has("pen")) penChanged();
  } finally { batching = false; }
  draw(); schedulePreview(false);
  recordHistory();
}

// Delete all that is selected (a moved area goes back): one step to undo.
function deleteSel() {
  const s = st(), of = (kind) => multi.filter((t) => t.kind === kind).map((t) => t.i).sort((a, b) => b - a);
  const hl = new Set(of("hl")), erase = of("erase"), keep = of("keep"), moves = of("move"), links = of("link"), pens = [...pickedPen];
  batching = true;
  try {
    // (The last of each kind first, so that the others keep their numbers;
    // the moved areas before the erase areas, some of which are among them.)
    for (const i of moves) deleteMove(i);
    for (const i of erase) eraseItems()[i].remove();
    for (const i of keep) s.keepAreas.splice(i, 1);
    for (const i of links) removeLink(i);
    if (pens.length) deletePen(pens);
    if (hl.size) {
      s.hl = s.hl.filter((_, i) => !hl.has(i));
      while (s.hl.length && s.hl[0].erase) s.hl.shift();  // nothing left for these to erase
    }
    hover = hoverKeep = hoverHl = -1;
    setSel([]);
    if (hl.size) hlChanged();
    if (keep.length) keepChanged();
    if (erase.length) { showMoves(); shapesChanged(); }
  } finally { batching = false; }
  recordHistory();
}

// Several selected things, in pane `name` (`to` takes photo points to its
// screen): a dashed line around each. (Pen strokes have theirs, see drawPen.)
function drawSel(ctx, to, name) {
  if (mode() !== "select" || !(multi.length > 1 || (multi.length && pickedPen.size))) return;
  ctx.strokeStyle = themeColor("--select"); ctx.lineWidth = 2; ctx.setLineDash([6, 4]);
  ctx.lineCap = ctx.lineJoin = "round";
  for (const t of multi) {
    if (t.kind === "link" && name !== "clean") continue;
    polyPath(ctx, selPoints(t, name).map(t.kind === "link" ? outTo() : to), t.kind !== "hl");
    ctx.stroke();
  }
  ctx.setLineDash([]);
  ctx.lineCap = "butt"; ctx.lineJoin = "miter";
}

// ---- Added images ---------------------------------------------------------
// Other images that are added to this one: st().links, [{name, matrix}], in
// the order they were added. Each shows as its own state leaves it (edited
// under its own name in the list: what changes there shows here), and its
// matrix takes a pixel of that cleaned image to a photo point of this one,
// so that it can be put anywhere by this one, turned and scaled, with the
// Move tool's frame. The output is as large as it takes to hold them all.
//
// An added image is not bent by a perspective crop: it goes into the output
// by the crop's map as that is at the photo point of its top-left pixel (as
// on the server, see link_corners there). So on screen it is handled in the
// output's pixels, where it is put down by a matrix too (linkOut), and its
// matrix is worked out from that one (linkFromOut).

// The map with matrix [a..f] that perspective map `co` is at photo point p.
function linAt(co, p) {
  const [a, b, , d, e, , g, h] = co, [X, Y] = mapPoint(co, p), w = g * p[0] + h * p[1] + 1;
  const jx = [(a - g * X) / w, (b - h * X) / w], jy = [(d - g * Y) / w, (e - h * Y) / w];
  return [jx[0], jx[1], X - jx[0] * p[0] - jx[1] * p[1], jy[0], jy[1], Y - jy[0] * p[0] - jy[1] * p[1]];
}

// The matrix that takes a pixel of an added image to a pixel of the output,
// from its `matrix`; and that matrix from this one.
function linkOut(matrix) {
  return composeM(linAt(cleanGeom().to, [matrix[2], matrix[5]]), matrix);
}

function linkFromOut(A) {
  const g = cleanGeom();
  return composeM(invertM(linAt(g.to, mapPoint(g.from, [A[2], A[5]]))), A);
}

// Output pixel to screen in the edited pane, and back.
function outTo() {
  const r = cleanGeom().rect;
  return (p) => [r[0] + p[0] * view.s, r[1] + p[1] * view.s];
}

function outFrom() {
  const r = cleanGeom().rect;
  return (sx, sy) => [(sx - r[0]) / view.s, (sy - r[1]) / view.s];
}

const linkShown = {};  // name -> {key, img, size: [w, h] of all of it, busy, again, error}
const dimsOf = {};     // name -> [w, h] of its photo, once that was loaded

// Added image i as an area of the Move tool: its outline is its own pixels,
// and its matrix takes them to the output's (`out`), not to the photo.
function linkArea(i) {
  const k = st().links[i], e = linkShown[k.name];
  if (!e || !e.size) return null;
  const [w, h] = e.size;
  return { points: [[0, 0], [w, 0], [w, h], [0, h]], matrix: linkOut(k.matrix), link: i, out: true };
}

// The topmost added image that photo point p shows in (in the edited pane), or -1.
function linkAt(p) {
  const o = mapPoint(cleanGeom().to, p);
  for (let i = st().links.length - 1; i >= 0; i--) {
    const area = linkArea(i);
    if (area && inPolygon(o, area.points.map((q) => applyM(area.matrix, q)))) return i;
  }
  return -1;
}

// The screen rectangle of the whole output in the edited pane: that of the
// image itself, `r`, and the images added to it.
function outputRect(r) {
  const xs = [r[0], r[0] + r[2]], ys = [r[1], r[1] + r[3]], to = outTo();
  st().links.forEach((_, i) => {
    const area = linkArea(i);
    if (area) for (const q of area.points) { const [x, y] = to(applyM(area.matrix, q)); xs.push(x); ys.push(y); }
  });
  const x0 = Math.min(...xs), y0 = Math.min(...ys);
  return [x0, y0, Math.max(...xs) - x0, Math.max(...ys) - y0];
}

function drawLinks(ctx) {
  const to = outTo();
  st().links.forEach((k, i) => {
    const area = linkArea(i), e = linkShown[k.name];
    if (!area) return;
    const [w, h] = e.size, [P0, P1, , P3] = area.points.map((q) => to(applyM(area.matrix, q)));
    ctx.save();
    ctx.transform((P1[0] - P0[0]) / w, (P1[1] - P0[1]) / w, (P3[0] - P0[0]) / h, (P3[1] - P0[1]) / h, P0[0], P0[1]);
    ctx.imageSmoothingEnabled = true;
    ctx.drawImage(e.img, 0, 0, w, h);
    ctx.restore();
    if (i === pickedLink && moving()) return;  // (its frame is drawn)
    if (!moving() && i !== hoverLink) return;
    ctx.strokeStyle = ctx.fillStyle = themeColor("--move");
    polyPath(ctx, area.points.map((q) => to(applyM(area.matrix, q))));
    if (i === hoverLink) { ctx.globalAlpha = 0.2; ctx.fill(); ctx.globalAlpha = 1; ctx.lineWidth = 2.5; ctx.setLineDash([]); }
    else { ctx.lineWidth = 1.5; ctx.setLineDash([5, 4]); }
    ctx.stroke();
    ctx.setLineDash([]);
  });
}

// The editing state of image `name`, from what it was committed with if it
// was not opened yet.
async function ensureState(name) {
  if (perFigure[name]) return;
  let saved = null;
  try { saved = await (await api("/api/saved/" + encodeURIComponent(name))).json(); } catch (e) {}
  if (perFigure[name]) return;
  perFigure[name] = stateFrom(saved);
  perFigure[name].history = { undo: [], redo: [], last: snapshot(perFigure[name]) };
  perFigure[name].base = perFigure[name].history.last;
}

// What the server is asked to make of image `name` (see request), which need
// not be the one that is edited.
function requestOf(name) {
  if (name === current) return request();
  const was = [current, origImg];
  current = name;
  origImg = dimsOf[name] ? { width: dimsOf[name][0], height: dimsOf[name][1] } : null;
  try { return request(); } finally { [current, origImg] = was; }
}

// Whether image `name` was changed here since it was committed (or opened):
// whether it is another than its `base`, the snapshot of it as it was opened,
// committed or reverted to. (Not what its saved settings come to when they
// are read again: a turned image without a crop box is saved with one.)
function changed(name) {
  const s = perFigure[name];
  // (Not by the range of the min-area slider, which opening an image sets.)
  const what = (snap) => JSON.stringify({ ...snap, win: null });
  return !!s && what(snapshot(s)) !== what(s.base);
}

// Get the cleaned image of added image `name` from the server, if what there
// is of it is not as its state is now, or too coarse for how large it shows.
async function loadLink(name) {
  const e = linkShown[name] || (linkShown[name] = {});
  if (e.busy) { e.again = true; return; }
  e.busy = true;
  try {
    await ensureState(name);
    const body = requestOf(name), dpr = window.devicePixelRatio || 1;
    const scale = Math.max(...st().links.filter((k) => k.name === name).map((k) => scaleOfM(k.matrix)), 0.01) * (view ? view.s : 1) * dpr;
    body.settings = { ...body.settings, background: "transparent" };
    // (With its pen strokes, which here only show.)
    body.view = { scale: 1 / clamp(Math.floor(1 / scale), 1, 64), box: null, pen: true };
    body.linked_images = [];
    const key = JSON.stringify(body);
    if (key !== e.key) {
      const res = await fetch("/api/preview", { method: "POST", headers: { "Content-Type": "application/json" }, body: key });
      if (!res.ok) throw new Error((await res.json()).error);
      const size = res.headers.get("X-Size").split(",").map(Number);
      const first = !e.size;
      const was = e.img;
      e.img = await createImageBitmap(await res.blob());
      shut(was);
      e.size = size; e.key = key; e.error = null;
      showLinks(false); draw();
    }
  } catch (err) {
    e.error = err.message;
    showLinks(false);
  } finally {
    e.busy = false;
    if (e.again) { e.again = false; loadLink(name); }
  }
}

function refreshLinks() {
  if (!st()) return;
  for (const name of new Set(st().links.map((k) => k.name))) loadLink(name);
}

// Add image `name` to this one, with its top left corner at screen point m
// of the edited pane; it is then selected, to be put in its place.
function addLink(name, m) {
  if (!st() || !origImg || !view) return;
  if (name === current) { setStatus("An image cannot be added to itself"); return; }
  // Upright in the output, at its scale.
  const o = outFrom()(...m), r6 = (v) => Math.round(v * 1e6) / 1e6;
  st().links.push({ name, matrix: linkFromOut([1, 0, o[0], 0, 1, o[1]]).map(r6) });
  pendingArea = null; pickedMove = -1;
  pickedLink = st().links.length - 1;
  setMode("move");
  linksChanged();
  setStatus(`Added ${shortName(name)}: drag it, or its handles`);
}

function removeLink(i) {
  st().links.splice(i, 1);
  pickedLink = hoverLink = -1;
  multi = [];
  linksChanged();
}

function linksChanged() { showLinks(); showMoves(); draw(); recordHistory(); }

// `load`: also see that each one's image is as its state is now.
function showLinks(load = true) {
  const ul = $("links");
  ul.innerHTML = "";
  // (The card is only there while the image has some.)
  $("links-card").hidden = !st() || !st().links.length;
  if (!st()) return;
  st().links.forEach((k, i) => {
    const li = document.createElement("li"), e = linkShown[k.name] || {};
    li.innerHTML = "<span></span>";
    const orphan = !listed(k.name);
    li.firstChild.textContent = shortName(k.name) + (e.error ? " · not shown" : e.size ? ` · ${e.size[0]} × ${e.size[1]} px` : " · loading…") + (orphan ? " · deleted" : "");
    li.dataset.tip = (e.error ? `${k.name}: ${e.error}` : k.name) + (orphan ? "\nIts image was deleted: it still shows here, but cannot be opened or edited any more" : "");
    if (orphan) li.classList.add("gone");
    li.style.cursor = "pointer";
    if (i === pickedLink) li.classList.add("picked");
    const del = document.createElement("button");
    del.textContent = "×";
    del.dataset.tip = "Take this image out";
    del.onclick = (ev) => { ev.stopPropagation(); removeLink(i); };
    li.appendChild(del);
    li.onclick = () => { pendingArea = null; pickedMove = -1; pickedLink = pickedLink === i ? -1 : i; setMode("move"); showMoves(); showLinks(false); draw(); };
    li.onmouseenter = () => { hoverLink = i; draw(); };
    li.onmouseleave = () => { hoverLink = -1; draw(); };
    ul.appendChild(li);
  });
  if (load) refreshLinks();
}

// Ctrl+C: take note of the selected area, to paste copies of what is in it.
function copyArea() {
  const area = activeArea();
  if (!area || area.link !== undefined || area.thing) return false;
  copied = { name: current, area, points: area.points.map((p) => applyM(area.matrix, p)) };
  setStatus("Copied the selected area. Ctrl+V pastes it under the mouse.");
  return true;
}

// Ctrl+V: a copy of what is in the area now (where the area has moved to
// since, if it has), put down with its middle under the mouse (or a little
// off from where it is, with the mouse elsewhere) and selected, in Move mode.
function pasteArea() {
  if (!copied || !st() || !origImg || !view) return false;
  if (copied.name !== current) { setStatus("Nothing is copied from this image"); return true; }
  const from = copied.area, live = from === pendingArea || st().moves.includes(from);
  if (from.paste) {  // a pasted image: another one of it
    const F = from.points.map((p) => applyM(from.matrix, p)), mid = [(F[0][0] + F[2][0]) / 2, (F[0][1] + F[2][1]) / 2];
    const at = pointer ? paneFrom(pointerPane)(...pointer) : paneFrom("clean")(...paneTo("clean")(mid).map((v) => v + 24));
    const M = from.matrix.slice(), r6 = (v) => Math.round(v * 1e6) / 1e6;
    M[2] = r6(M[2] + at[0] - mid[0]); M[5] = r6(M[5] + at[1] - mid[1]);
    putPaste({ paste: from.paste, size: from.size.slice(), points: from.points.map((p) => p.slice()), matrix: M });
    return true;
  }
  const points = (live ? from.points.map((p) => applyM(from.matrix, p)) : copied.points)
    .map(([x, y]) => [Math.round(x * 10) / 10, Math.round(y * 10) / 10]);
  const F = areaFrame({ points }), mid = [(F[0][0] + F[2][0]) / 2, (F[0][1] + F[2][1]) / 2];
  const pane = pointer ? pointerPane : "clean", at = paneTo(pane)(mid);
  const to = pointer ? paneFrom(pane)(...pointer) : paneFrom(pane)(at[0] + 24, at[1] + 24);
  const r6 = (v) => Math.round(v * 1e6) / 1e6;
  st().moves.push({ points, matrix: [1, 0, r6(to[0] - mid[0]), 0, 1, r6(to[1] - mid[1])], copy: true });
  pendingArea = null;
  pickedLink = -1;
  pickedMove = st().moves.length - 1;
  setMode("move");
  movesChanged();
  setStatus("Pasted: drag it, or its handles");
  return true;
}

// A pasted image `o` (see Move areas) joins the image, selected, to be put in
// its place.
function putPaste(o) {
  st().moves.push(o);
  pendingArea = null;
  pickedLink = -1;
  pickedMove = st().moves.length - 1;
  setMode("move");
  movesChanged();
  setStatus("Pasted: drag it, or its handles");
}

// Pictures (image files or blobs) are pasted or dropped into the image: each
// goes to the server, which keeps it, and is put down as it is (see Move
// areas), upright in the output and at its scale (smaller, if it is larger
// than the output), with its middle at screen point m of pane `pane` (none:
// in the middle of what shows of the scanned image).
async function addPastes(files, m, pane) {
  if (!st() || !origImg || !view) return;
  const name = current;
  for (const [n, file] of files.entries()) {
    setStatus("Pasting…");
    let got;
    try {
      const res = await fetch("/api/paste", { method: "POST", headers: { "Content-Type": file.type || "application/octet-stream" }, body: file });
      got = await res.json();
      if (!res.ok) throw new Error(got.error);
    } catch (err) { setStatus("Could not paste: " + err.message); return; }
    if (current !== name || !st() || !view) return;  // another image is edited by now
    const g = cleanGeom(), [w, h] = got.size, c = canvases.clean;
    const at = m ? paneFrom(pane)(...m) : paneFrom("clean")(c.clientWidth / 2, c.clientHeight / 2);
    const o = mapPoint(g.to, at), k = Math.min(1, 0.9 * g.rect[2] / view.s / w, 0.9 * g.rect[3] / view.s / h);
    const r6 = (v) => Math.round(v * 1e6) / 1e6, off = 24 * n / view.s;
    putPaste({ paste: got.file, size: [w, h], points: [[0, 0], [w, 0], [w, h], [0, h]],
               matrix: linkFromOut([k, 0, o[0] - k * w / 2 + off, 0, k, o[1] - k * h / 2 + off]).map(r6) });
  }
}

// The pictures among what is pasted or dropped (a DataTransfer).
const picturesIn = (data) => [...((data && data.files) || [])].filter((f) => /^image\//.test(f.type));

// Copy and paste of the Move tool's selection, and paste of pictures from
// the clipboard, unless text is meant. (The clipboard's own events, not the
// keys: what was copied last, here or elsewhere, is what is pasted.)
const forText = (e) => asking() || drag || (e.target.matches && e.target.matches("input, textarea, select")) || String(window.getSelection());
document.addEventListener("copy", (e) => {
  if (forText(e) || mode() !== "move" || !copyArea()) return;
  e.clipboardData.setData("text/plain", "Area of " + current);  // (so that no picture copied before is pasted instead)
  e.preventDefault();
});
document.addEventListener("paste", (e) => {
  if (forText(e)) return;
  const pictures = picturesIn(e.clipboardData);
  if (pictures.length) { e.preventDefault(); addPastes(pictures, pointer, pointerPane); }
  else if (pasteArea()) e.preventDefault();
});

$("move-delete").onclick = () => { if (st() && pickedMove >= 0) deleteMove(pickedMove); };
$("move-clear").onclick = () => {
  if (!st()) return;
  // The last one first: each goes back from where it is now.
  for (let i = st().moves.length - 1; i >= 0; i--) if (!st().moves[i].erase) deleteMove(i);
  pendingArea = null;
  showMoves(); draw();
};

// ---- Highlights -----------------------------------------------------------
// Brush strokes over the parts of the photo that should come out better (where
// specks show, say), in the order they were made: {width, points, erase,
// subtract, feather}, the width and centre line in photo pixels. One with
// `subtract` is over a part that has nothing to show, only specks; the others
// add. One with `erase` is of the eraser (see endRub) and takes away from the
// strokes before it (so a stroke painted later covers it again). `feather`
// is how far the stroke fades out around itself (see strokeSigma). Each highlighted part gets settings of its own (see hlParts);
// the rest of the image keeps those of the panel, and nothing is cut away.

// The highlight strokes on a canvas the size of `c`, in one colour: those
// that `show` says (which gets a stroke and its index), each as soft at its
// edge as it is in the image if the feather is to show (`glow`).
function hlLayer(layer, c, dpr, strokes, colour, show, to = toScreen) {
  // What is to be drawn: of each stroke, how it goes onto the layer, its blur
  // (a filter's lengths are in the canvas's own pixels), its width (one with a
  // feather counts fully where it was painted, and fades out around that) and
  // its points on screen.
  const todo = [];
  strokes.forEach((k, i) => {
    if (!show(k, i)) return;
    todo.push([k.erase ? "destination-out" : "source-over",
               glow ? `blur(${(strokeSigma(k) * view.s * dpr).toFixed(2)}px)` : "none",
               (k.width + (glow && Number.isFinite(k.feather) ? 4 * k.feather : 0)) * view.s, k.points.map(to)]);
  });
  if (layerKept(layer, c, [dpr, colour, todo])) return;
  const g = layer.getContext("2d");
  g.setTransform(dpr, 0, 0, dpr, 0, 0);
  g.globalCompositeOperation = "source-over";
  g.filter = "none";
  g.clearRect(0, 0, c.width, c.height);
  g.lineCap = g.lineJoin = "round";
  g.strokeStyle = colour;
  for (const [op, filter, width, pts] of todo) {
    g.globalCompositeOperation = op;
    g.filter = filter;
    g.lineWidth = width;
    g.beginPath();
    g.moveTo(...pts[0]);
    for (const p of pts.slice(1)) g.lineTo(...p);
    if (pts.length === 1) g.lineTo(pts[0][0] + 0.01, pts[0][1]);  // a dot
    g.stroke();
  }
  g.filter = "none";
}

// A layer of strokes is drawn again only if it would come out otherwise:
// most drawings (the mouse moves, with a brush's circle at it) leave the
// strokes as they are, and those with a soft edge take long to draw. Makes
// `layer` the size of canvas `c`, and says whether it has what `what` (all
// that its drawing depends on) describes already.
function layerKept(layer, c, what) {
  const key = JSON.stringify(what);
  if (layer.width !== c.width || layer.height !== c.height) { layer.width = c.width; layer.height = c.height; }
  else if (layer.drawn === key) return true;
  layer.drawn = key;
  return false;
}

// How far highlight stroke k fades out: the sigma of a Gaussian, in photo
// pixels. One with a feather counts fully where it was painted and fades out
// around that, over about four sigmas; one of before strokes had a feather
// fades to either side of its edge (by about what the server takes for it).
const strokeSigma = (k) => (Number.isFinite(k.feather) ? k.feather : Math.max(0.2 * k.width, 2));

const hlLayers = { orig: [0, 1, 2].map(() => document.createElement("canvas")),
                   clean: [0, 1, 2].map(() => document.createElement("canvas")) };

// Tint the highlighted parts of the image in pane `name` (`to` takes photo
// points to its screen): what adds and what subtracts each in its colour,
// and the selected stroke in another.
function drawHl(ctx, c, w, h, dpr, name, to) {
  const layers = hlLayers[name], d = drag;
  const strokes = d && (d.kind === "hl" || d.kind === "rub")
    ? [...st().hl, { width: d.width, points: d.pts, erase: d.erase, subtract: d.subtract, feather: d.feather }] : st().hl;
  if (!strokes.length) return;
  // Those that add in one colour, those that subtract in another; the eraser cuts into both.
  [["--hl-add", false], ["--hl-sub", true]].forEach(([colour, sub], n) => {
    if (!strokes.some((k) => !k.erase && !!k.subtract === sub)) return;
    hlLayer(layers[n], c, dpr, strokes, themeColor(colour), (k) => k.erase || !!k.subtract === sub, to);
    ctx.globalAlpha = 0.45;
    ctx.drawImage(layers[n], 0, 0, w, h);
  });
  const lit = hoverHl >= 0 ? hoverHl : picked;
  if (lit >= 0 && st().hl[lit]) {
    hlLayer(layers[2], c, dpr, strokes, themeColor("--highlight-picked"), (k, i) => (k.erase ? i > lit : i === lit), to);
    ctx.globalAlpha = 0.7;
    ctx.drawImage(layers[2], 0, 0, w, h);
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
  const strokes = st().hl, under = (k) => lineDistance(p, k.points) <= k.width / 2;
  for (let i = strokes.length - 1; i >= 0; i--) {
    if (strokes[i].erase) { if (under(strokes[i])) return -1; continue; }
    if (under(strokes[i])) return i;
  }
  return -1;
}

// A brush gesture ends. A click selects the stroke under it (or unselects);
// otherwise it is a new stroke.
function endHl(d) {
  if (!d.moved) {
    const hit = strokeAt(d.pts[0]);
    if (hit >= 0 || picked >= 0) {
      picked = hit === picked ? -1 : hit;
      showStrokes(); draw();
      return;
    }
  }
  const r1 = (v) => Math.round(v * 10) / 10;
  st().hl.push({ width: Math.max(r1(d.width), 1), erase: false, ...(d.subtract ? { subtract: true } : {}), feather: d.feather,
                   points: (d.moved ? d.pts : d.pts.slice(0, 1)).map(([x, y]) => [r1(x), r1(y)]) });
  picked = -1;
  hlChanged();
}

// The outline of a brush stroke (its `points` and `width`, in photo pixels)
// as one polygon of photo points, for an area: what the stroke covers,
// however it crosses itself. It is drawn, and the edge of what was drawn is
// followed. Where the stroke goes around something it has a hole: the hole's
// edge is part of the polygon, joined to the outer edge by a line there and
// back, which leaves the hole out of what the polygon fills.
function strokeOutline(points, width) {
  const xs = points.map((p) => p[0]), ys = points.map((p) => p[1]);
  const x0 = Math.min(...xs) - width / 2, y0 = Math.min(...ys) - width / 2;
  const w = Math.max(...xs) - Math.min(...xs) + width, h = Math.max(...ys) - Math.min(...ys) + width;
  // Finer than the photo for a thin stroke, coarser for one that is large.
  const k = Math.min(clamp(24 / width, 1, 4), 2000 / Math.max(w, h)), pad = 2;
  const W = Math.ceil(w * k) + 2 * pad, H = Math.ceil(h * k) + 2 * pad;
  const c = document.createElement("canvas");
  c.width = W; c.height = H;
  const g = c.getContext("2d", { willReadFrequently: true });
  g.lineCap = g.lineJoin = "round"; g.lineWidth = width * k; g.strokeStyle = themeColor("--handle");
  g.beginPath();
  points.forEach(([x, y], i) => (i ? g.lineTo((x - x0) * k + pad, (y - y0) * k + pad) : g.moveTo((x - x0) * k + pad, (y - y0) * k + pad)));
  if (points.length === 1) g.lineTo((points[0][0] - x0) * k + pad + 0.01, (points[0][1] - y0) * k + pad);
  g.stroke();
  const a = g.getImageData(0, 0, W, H).data;
  const on = (x, y) => x >= 0 && y >= 0 && x < W && y < H && a[(y * W + x) * 4 + 3] >= 128;
  // The sides of the pixels drawn that have a pixel not drawn across them,
  // each from one corner to the next around its pixel, by the corner they start at.
  const from = new Map(), add = (ax, ay, bx, by) => {
    const key = ay * (W + 1) + ax;
    if (!from.has(key)) from.set(key, []);
    from.get(key).push([bx, by]);
  };
  for (let y = 0; y < H; y++) {
    for (let x = 0; x < W; x++) {
      if (!on(x, y)) continue;
      if (!on(x, y - 1)) add(x, y, x + 1, y);
      if (!on(x + 1, y)) add(x + 1, y, x + 1, y + 1);
      if (!on(x, y + 1)) add(x + 1, y + 1, x, y + 1);
      if (!on(x - 1, y)) add(x, y + 1, x, y);
    }
  }
  // They join into closed loops: the outer edge, and one around each hole.
  const loops = [];
  while (from.size) {
    const start = from.keys().next().value, loop = [];
    let at = [start % (W + 1), Math.floor(start / (W + 1))], key = start;
    do {
      const ends = from.get(key), to = ends.pop();
      if (!ends.length) from.delete(key);
      loop.push(at);
      at = to; key = at[1] * (W + 1) + at[0];
    } while (key !== start);
    loops.push(loop);
  }
  // Fewer points: without those no further than a pixel from the line through the ones kept.
  const thin = (pts) => {
    const keep = new Uint8Array(pts.length), todo = [[0, pts.length - 1]];
    keep[0] = keep[pts.length - 1] = 1;
    while (todo.length) {
      const [i, j] = todo.pop(), [ax, ay] = pts[i], [bx, by] = pts[j], len = Math.hypot(bx - ax, by - ay) || 1;
      let far = -1, most = 1;
      for (let m = i + 1; m < j; m++) {
        const d = Math.abs((bx - ax) * (pts[m][1] - ay) - (by - ay) * (pts[m][0] - ax)) / len;
        if (d > most) { most = d; far = m; }
      }
      if (far >= 0) { keep[far] = 1; todo.push([i, far], [far, j]); }
    }
    return pts.filter((_, i) => keep[i]);
  };
  const area = (pts) => pts.reduce((t, p, i) => { const q = pts[(i + 1) % pts.length]; return t + p[0] * q[1] - q[0] * p[1]; }, 0) / 2;
  // (A loop is thinned in two halves, so that both its ends stay.)
  const tidy = loops.map((loop) => { const m = loop.length >> 1; return [...thin(loop.slice(0, m + 1)).slice(0, -1), ...thin([...loop.slice(m), loop[0]]).slice(0, -1)]; })
    .filter((loop) => loop.length >= 3).sort((p, q) => Math.abs(area(q)) - Math.abs(area(p)));
  if (!tidy.length) return [];
  const outer = tidy[0], out = outer.slice();
  for (const hole of tidy.slice(1)) {
    if (Math.abs(area(hole)) < 4) continue;  // a pixel or two
    let best = Infinity, hi = 0, oj = 0;
    hole.forEach((p, i) => outer.forEach((q, j) => { const d = (p[0] - q[0]) ** 2 + (p[1] - q[1]) ** 2; if (d < best) { best = d; hi = i; oj = j; } }));
    const at = out.indexOf(outer[oj]);
    out.splice(at + 1, 0, ...hole.slice(hi), ...hole.slice(0, hi), hole[hi], outer[oj]);
  }
  const r1 = (v) => Math.round(v * 10) / 10;
  return out.map(([x, y]) => [r1((x - pad) / k + x0), r1((y - pad) / k + y0)]);
}

// An eraser gesture that rubs out pixels ends: what it went over is an erase
// area, like one that is drawn around something (see addErase).
function endWipe(d) {
  const pts = strokeOutline(d.pts, d.width);
  if (pts.length >= 3) addErase(pts, d.pane); else draw();
}

// An eraser gesture that rubs out strokes ends (see the Erase tool's shapes):
// its stroke takes away from the highlights and from the pen strokes, where
// it touches any.
function endRub(d) {
  const r1 = (v) => Math.round(v * 10) / 10, s = st();
  const k = { width: Math.max(r1(d.width), 1), erase: true, points: d.pts.map(([x, y]) => [r1(x), r1(y)]) };
  const meets = (list) => list.some((o) => !o.erase && strokesTouch(o, k));
  const hl = meets(s.hl), pen = meets(s.pen);
  if (hl) s.hl.push({ ...k, feather: d.feather });
  if (pen) s.pen.push({ ...k, ...(d.feather ? { feather: d.feather } : {}), points: k.points.map((p) => p.slice()) });
  if (!hl && !pen) { draw(); return; }
  batching = true;
  try {
    if (hl) hlChanged();
    if (pen) penChanged();
  } finally { batching = false; }
  recordHistory();
}

function deleteStroke(i) {
  multi = [];
  const strokes = st().hl;
  strokes.splice(i, 1);
  while (strokes.length && strokes[0].erase) strokes.shift();  // nothing left for these to erase
  picked = hoverHl = -1;
  hlChanged();
}

function hlChanged() { settleParts(st(), true); showStrokes(); draw(); schedulePreview(); scheduleOptimize(); }

function showStrokes() {
  if (!st()) return;
  const of = (sub) => st().hl.filter((k) => !k.erase && !!k.subtract === sub).length, a = of(false), b = of(true);
  $("hl-info").textContent = picked >= 0 && st().hl[picked] ? "Selected: " + partNote(picked)
    : a + b ? [a ? `${a} added` : "", b ? `${b} subtracted` : ""].filter(Boolean).join(" · ") : "Nothing highlighted";
  $("hl-clear").disabled = !st().hl.length;
  showSel();
}

$("hl-clear").onclick = () => { if (!st()) return; st().hl = []; picked = hoverHl = -1; multi = []; hlChanged(); };

// Each highlighted part (the strokes that touch each other) has a floor, core
// and min area of its own, which hold under it and blend into the rest of the
// image around its edge. The server works them out, after each change to the
// part: those that take the specks out there and show the ink best.
//   st().own: {part's key: {floor, core, min_area}}, what the image is made with
//   st().todo: the keys of the parts whose settings are being worked out
//   st().notes: {part's key: why it has no settings}
const strokeKey = (k) => JSON.stringify([k.width, k.erase ? 1 : 0, k.points, k.subtract ? 1 : 0, Number.isFinite(k.feather) ? k.feather : null]);
// Whether brush strokes a and b touch.
function strokesTouch(a, b) {
  const reach = (a.width + b.width) / 2;
  return a.points.some((p) => lineDistance(p, b.points) <= reach) || b.points.some((p) => lineDistance(p, a.points) <= reach);
}
const partKey = (strokes) => JSON.stringify(strokes.map(strokeKey));

// The highlighted parts of state `s`: [{idx: the indices of its strokes in
// s.hl, in order, key, sub}]. A part is of strokes that add or (`sub`) of
// strokes that subtract: one that subtracts has nothing to show, and gets the
// settings with which nothing shows there. An eraser stroke is of the parts
// it touches (and joins what it touches of one kind into one part); one that
// touches nothing is of none.
function hlParts(s = st()) {
  if (s.parts && s.partsOf === s.hl && s.partsN === s.hl.length) return s.parts;
  const hl = s.hl, parts = [];
  for (const sub of [false, true]) {
    const of = hl.map((_, i) => i), mine = (k) => k.erase || !!k.subtract === sub;
    const find = (i) => { while (of[i] !== i) i = of[i] = of[of[i]]; return i; };
    for (let i = 0; i < hl.length; i++) {
      for (let j = 0; j < i; j++) if (mine(hl[i]) && mine(hl[j]) && find(i) !== find(j) && strokesTouch(hl[i], hl[j])) of[find(i)] = find(j);
    }
    const groups = new Map();
    hl.forEach((k, i) => { if (!mine(k)) return; const r = find(i); if (!groups.has(r)) groups.set(r, []); groups.get(r).push(i); });
    for (const idx of groups.values()) if (idx.some((i) => !hl[i].erase)) parts.push({ idx, sub, key: partKey(idx.map((i) => hl[i])) });
  }
  s.parts = parts.sort((a, b) => a.idx[0] - b.idx[0]);
  s.partsOf = hl; s.partsN = hl.length;
  return s.parts;
}

// After the highlights of state `s` changed: each part keeps its settings,
// or, until its own are worked out (`ask`), has those of a part that one of
// its strokes was in before.
function settleParts(s, ask) {
  const before = new Map();
  // (Not by an eraser's stroke, which can be in a part of either kind.)
  for (const [key, own] of Object.entries(s.own)) for (const k of JSON.parse(key)) if (!JSON.parse(k)[1]) before.set(k, own);
  s.parts = null;
  const own = {};
  for (const part of hlParts(s)) {
    if (s.own[part.key]) { own[part.key] = s.own[part.key]; continue; }
    const k = JSON.parse(part.key).find((k) => before.has(k));
    if (k) own[part.key] = { ...before.get(k) };
    if (ask) s.todo.add(part.key);
  }
  s.own = own;
}

// What to say of the part that stroke i is in.
function partNote(i) {
  const part = hlParts().find((p) => p.idx.includes(i));
  if (!part) return "";
  const own = st().own[part.key];
  if (st().todo.has(part.key) || (optimizing && !own)) return "working out its settings…";
  if (own) return (part.sub ? "specks only: " : "") + `floor ${own.floor} · core ${own.core} · min area ${own.min_area}`;
  return "no settings of its own" + (st().notes[part.key] ? `: ${st().notes[part.key]}` : "");
}

let optimizing = false, optTimer = null, optCtrl = null;

function cancelOptimize() {
  clearTimeout(optTimer);
  if (optCtrl) optCtrl.abort();
  optCtrl = null;
  optimizing = false;
}

function scheduleOptimize() {
  cancelOptimize();
  if (!st() || !st().todo.size) return;
  optimizing = true;
  optTimer = setTimeout(optimize, 250);
}

async function optimize() {
  const ctrl = optCtrl = new AbortController(), name = current, s = st();
  try {
    for (const key of [...s.todo]) {
      const part = hlParts(s).find((p) => p.key === key);
      if (!part) { s.todo.delete(key); continue; }
      const res = await fetch("/api/optimize", {
        method: "POST", headers: { "Content-Type": "application/json" },
        body: JSON.stringify({ ...request(), highlight_strokes: part.idx.map((i) => s.hl[i]), highlight_areas: [] }),
        signal: ctrl.signal,
      });
      const data = await res.json();
      if (name !== current || ctrl.signal.aborted) return;
      s.todo.delete(key);
      if (res.ok) { s.own[key] = data.settings; delete s.notes[key]; }
      else { delete s.own[key]; s.notes[key] = data.error; }
      showStrokes(); schedulePreview();
    }
  } catch (e) {
    if (e.name !== "AbortError" && name === current) setStatus("Error: " + e.message);
  } finally {
    if (optCtrl === ctrl) { optCtrl = null; optimizing = false; draw(); }
  }
}

// ---- Pen ------------------------------------------------------------------
// Strokes drawn over the cleaned image, in the order they were made:
// {width, color, points, erase, feather}, the width and centre line in photo
// pixels (so they stay on what they were drawn on when the crop changes) and
// the colour as "#rrggbb". One with `erase` is of the eraser (see endRub) and
// takes away from the strokes before it. One with a `feather` fades out to
// either side of its edge (the sigma of a Gaussian, in photo pixels). They
// are drawn here, on both images; the server
// draws them into the image only when it is committed.

// The tab's icon: the logo, with the colours that the theme gives it written
// into it (an icon is a file of its own, which does not see the page's CSS).
(function tabIcon() {
  const logo = document.querySelector(".logo"), icon = document.querySelector('link[rel="icon"]');
  if (!logo || !icon) return;
  const copy = logo.cloneNode(true), parts = logo.querySelectorAll("[class]");
  copy.setAttribute("xmlns", "http://www.w3.org/2000/svg");
  copy.querySelectorAll("[class]").forEach((el, i) => {
    const css = getComputedStyle(parts[i]);
    for (const name of ["fill", "stroke", "opacity"]) el.setAttribute(name, css[name]);
    el.removeAttribute("class");
  });
  icon.type = "image/svg+xml";
  icon.href = "data:image/svg+xml," + encodeURIComponent(new XMLSerializer().serializeToString(copy));
})();

// The tools' options are the same for every image, and the browser remembers
// them in a cookie: the palette, the pen's colour and the sizes of pen,
// eraser and brush, the shapes to erase and to move with, and the view's
// options. (A cookie, not localStorage, which is kept per port: the page is
// on another port when the usual one is taken.)
// (The names are from when the script was edit_image; they stay, so that what
// is remembered does too.)
const PREFS_COOKIE = "edit_image_tools";
const PEN_KEY = "edit_image.pen";  // localStorage, where the pen's part was kept before
const defaultPalette = () => [1, 2, 3, 4, 5, 6, 7, 8].map((i) => themeColor("--pen-" + i));
let palette = defaultPalette();
let penColor = 0;               // index into palette
const pickedPen = new Set();    // pen strokes selected, with the Select tool (indexes into st().pen)

(function loadPrefs() {
  let saved = {};
  try {
    const m = document.cookie.match(new RegExp("(?:^|; )" + PREFS_COOKIE + "=([^;]*)"));
    saved = JSON.parse(m ? decodeURIComponent(m[1]) : localStorage.getItem(PEN_KEY)) || {};
  } catch (e) {}  // nothing remembered, or no storage: the defaults
  const isColour = (c) => typeof c === "string" && /^#[0-9a-f]{6}$/i.test(c);
  if (Array.isArray(saved.palette) && saved.palette.length === palette.length && saved.palette.every(isColour)) palette = saved.palette;
  if (Number.isInteger(saved.color) && saved.color >= 0 && saved.color < palette.length) penColor = saved.color;
  // (The highlighter's and the eraser's are `widths`: what was kept of them before, as
  // `brush` and in `sizes`, was their width on screen.)
  const size = { pen: saved.sizes && saved.sizes.pen, eraser: saved.widths && saved.widths.eraser, hl: saved.widths && saved.widths.hl };
  for (const k of Object.keys(sizes)) if (Number.isFinite(size[k])) sizes[k] = clamp(Math.round(size[k]), ...SIZES[k]);
  for (const k of Object.keys(feathers)) if (Number.isFinite(saved.feather && saved.feather[k])) feathers[k] = clamp(Math.round(saved.feather[k]), 0, 100);
  if (saved.hl === "sub") hlKind = "sub";
  if (saved.rub === "strokes") rubKind = "strokes";
  if (saved.sort && Object.hasOwn(SORTS, saved.sort.by)) { sortBy = saved.sort.by; sortReversed = saved.sort.reversed === true; }
  feathers.eraser = 0;
  for (const k of Object.keys(vis)) if (saved.show && typeof saved.show[k] === "boolean") vis[k] = saved.show[k];
  glow = saved.glow === true;
  // ("draw", not the "shapes" of before Move started on the lasso too.)
  for (const k of Object.keys(shapes)) if (saved.draw && Object.hasOwn(shapeOptions(k), saved.draw[k])) shapes[k] = saved.draw[k];
  if (saved.bg === "checker") viewBg = "checker";
})();

function savePrefs() {
  const prefs = { palette, color: penColor, sizes: { pen: sizes.pen }, widths: { hl: sizes.hl, eraser: sizes.eraser },
                  feather: feathers, draw: shapes, bg: viewBg, hl: hlKind, rub: rubKind, glow, show: vis,
                  sort: { by: sortBy, reversed: sortReversed } };
  // (Browsers keep a cookie for about a year at most; each change renews it.)
  try {
    document.cookie = `${PREFS_COOKIE}=${encodeURIComponent(JSON.stringify(prefs))}; max-age=${400 * 86400}; path=/; SameSite=Lax`;
  } catch (e) {}
}

function showPalette() {
  const box = $("palette");
  box.innerHTML = "";
  palette.forEach((c, i) => {
    const b = document.createElement("button");
    b.type = "button"; b.className = "swatch"; b.dataset.tip = c;
    b.style.setProperty("--c", c);
    b.setAttribute("aria-pressed", i === penColor);
    b.setAttribute("aria-label", "Colour " + (i + 1));
    b.onclick = () => {
      penColor = i;
      savePrefs(); showPalette();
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
  const strokes = drag && (drag.kind === "pen" || drag.kind === "rub")
    ? [...st().pen, { width: drag.width, color: drag.color, erase: drag.erase, points: drag.pts, feather: drag.feather }] : st().pen;
  if (!strokes.length) return;
  const layer = penLayers[name];
  const path = (target, pts) => {
    target.beginPath();
    target.moveTo(...pts[0]);
    for (const p of pts.slice(1)) target.lineTo(...p);
    if (pts.length === 1) target.lineTo(pts[0][0] + 0.01, pts[0][1]);  // a dot
  };
  // Of each stroke: how it goes onto the layer, its colour, its blur (as soft
  // at its edge as the server draws it; a filter's lengths are in the canvas's
  // own pixels), its width and its points on screen.
  const todo = strokes.map((k) => [k.erase ? "destination-out" : "source-over", k.erase ? themeColor("--page") : k.color,
                                   k.feather ? `blur(${(k.feather * view.s * dpr).toFixed(2)}px)` : "none",
                                   k.width * view.s, k.points.map(to)]);
  if (!layerKept(layer, c, [dpr, todo])) {  // (see there)
    const g = layer.getContext("2d");
    g.setTransform(dpr, 0, 0, dpr, 0, 0);
    g.globalCompositeOperation = "source-over";
    g.filter = "none";
    g.clearRect(0, 0, c.width, c.height);
    g.lineCap = g.lineJoin = "round";
    for (const [op, colour, filter, width, pts] of todo) {
      g.globalCompositeOperation = op;
      g.strokeStyle = colour;
      g.filter = filter;
      g.lineWidth = width;
      path(g, pts);
      g.stroke();
    }
    g.filter = "none";
  }
  ctx.drawImage(layer, 0, 0, w, h);
  // Selected strokes: a dashed line along them.
  ctx.lineCap = ctx.lineJoin = "round";
  for (const i of pickedPen) {
    if (!st().pen[i]) continue;
    path(ctx, st().pen[i].points.map(to));
    ctx.setLineDash([]); ctx.strokeStyle = themeColor("--page"); ctx.lineWidth = 3.5; ctx.stroke();
    ctx.setLineDash([5, 4]); ctx.strokeStyle = themeColor("--handle"); ctx.lineWidth = 1.5; ctx.stroke();
  }
  ctx.setLineDash([]);
  ctx.lineCap = "butt"; ctx.lineJoin = "miter";
}

// A pen gesture ends: a new stroke (a click is a dot).
function endPen(d) {
  const r1 = (v) => Math.round(v * 10) / 10;
  st().pen.push({ width: d.width, erase: false, color: d.color, ...(d.feather ? { feather: d.feather } : {}),
                  points: d.pts.map(([x, y]) => [r1(x), r1(y)]) });
  pickedPen.clear();
  penChanged();
}

function deletePen(which) {
  const gone = new Set(which), strokes = st().pen.filter((_, i) => !gone.has(i));
  while (strokes.length && strokes[0].erase) strokes.shift();  // nothing left for these to erase
  st().pen = strokes.some((k) => !k.erase) ? strokes : [];
  pickedPen.clear();
  multi = [];
  penChanged();
}

// The pen strokes are drawn here, so the cleaned image need not be made again.
// Each change to them is a step of its own to undo.
function penChanged() { showPen(); draw(); recordHistory(); }

function showPen() {
  if (!st()) return;
  for (const i of [...pickedPen]) if (!st().pen[i] || st().pen[i].erase) pickedPen.delete(i);
  const n = st().pen.filter((k) => !k.erase).length;
  $("pen-info").textContent = n ? `${n} stroke${n === 1 ? "" : "s"}` : "No pen strokes";
  $("pen-clear").disabled = !st().pen.length;
  showOptions();
}

$("pen-color").addEventListener("input", (e) => {
  palette[penColor] = e.target.value.toLowerCase();
  savePrefs();
  const b = $("palette").children[penColor];
  if (b) { b.style.setProperty("--c", palette[penColor]); b.dataset.tip = palette[penColor]; }
  // Selected strokes take the colour, as they do a swatch's that is clicked.
  if (st() && pickedPen.size) {
    for (const k of pickedPen) if (st().pen[k] && !st().pen[k].erase) st().pen[k].color = palette[penColor];
    draw();
  }
});
$("pen-color").addEventListener("change", () => { if (st() && pickedPen.size) penChanged(); });  // one step to undo
$("palette-reset").onclick = () => { palette = defaultPalette(); savePrefs(); showPalette(); };
$("pen-clear").onclick = () => { if (!st()) return; st().pen = []; pickedPen.clear(); penChanged(); };
$("sel-delete").onclick = () => { if (st() && selItems().length) deleteSel(); };

// The image's turn, from how the photo is (0): -180..180 degrees.
function setStraighten(v) {
  if (!st()) return;
  if (!Number.isFinite(v)) { showCrop(); return; }
  setTurn(clamp(v, -180, 180));
}

// Turn the image to `t` degrees, as it shows on the original (see setAngle):
// the output turns as far, on top of how far the crop box is turned on the
// photo, which stays so.
function setTurn(t, quarter) {
  setAngle(st().angle + normAngle(t - st().turn), quarter);
}
$("straighten").addEventListener("input", (e) => setStraighten(Number(e.target.value)));
$("straighten-n").addEventListener("change", (e) => setStraighten(e.target.value === "" ? NaN : Number(e.target.value)));
$("straighten-n").addEventListener("keydown", (e) => {
  if (e.key === "Enter") setStraighten(e.target.value === "" ? NaN : Number(e.target.value));
  else if (e.key === "Escape") { e.target.blur(); showCrop(); }
});
$("rot-left").onclick = () => { if (st()) { setTurn(st().turn - 90, true); draw(); } };
$("rot-right").onclick = () => { if (st()) { setTurn(st().turn + 90, true); draw(); } };

// ---- Undo and redo --------------------------------------------------------
// Each figure keeps snapshots of what the user edits: settings, min-area
// window, highlights, keep and erase areas, moved areas, pen strokes, crop and rotation
// (not zoom or pan, nor the tools' options). Changes are
// recorded once they settle (a slider drag, a burst of wheel notches or a
// mouse drag is one step); `last` is the state at the latest step.

let historyTimer = null;
let quietHistory = false;  // changes the app makes on its own, not steps

function snapshot(s = st()) {
  return JSON.parse(JSON.stringify({ settings: s.settings, win: s.win, angle: s.angle, turn: s.turn,
                                     crop: s.crop, erase: s.erase, hl: s.hl, own: s.own, pen: s.pen, links: s.links,
                                     keepAreas: s.keepAreas, legacy: s.legacy,
                                     moves: s.moves }));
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
  if (!st() || batching) return;
  if (drag || histDrag || optimizing) { historyTimer = setTimeout(recordHistory, 400); return; }
  const h = st().history, now = snapshot();
  if (sameSnap(now, h.last)) return;
  h.undo.push(h.last);
  if (h.undo.length > 200) h.undo.shift();
  h.redo = [];
  h.last = now;
  showState();
}

function applySnapshot(snap) {
  const s = st();
  Object.assign(s, JSON.parse(JSON.stringify(snap)));
  s.todo.clear();
  hover = picked = pickedErase = pickedKeep = hoverHl = hoverKeep = pickedMove = hoverMove = pickedLink = hoverLink = -1;
  pendingArea = null;
  pickedPen.clear();
  multi = [];
  quietHistory = true;
  try {
    showSettings(true); showKeeps(); showShapes(); showMoves(); showLinks(); showStrokes(); showPen(); showCrop();
    draw();  // (in the view as it is, also if the image is turned again: see fit)
    drawHist(); schedulePreview(); scheduleHist();
  } finally {
    quietHistory = false;
  }
  showState();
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
  if (!(e.ctrlKey || e.metaKey) || e.altKey || asking()) return;
  const k = (e.key || "").toLowerCase();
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
    keep_strokes: s.legacy, keep_areas: s.keepAreas, highlight_strokes: s.hl,
    highlight_areas: hlParts(s).filter((p) => s.own[p.key]).map((p) => ({ strokes: p.idx.map((i) => s.hl[i]), ...s.own[p.key], ...(p.sub ? { subtract: true } : {}) })),
    pen_strokes: s.pen, move_areas: s.moves.filter((o) => !o.paste),
    // (Each with how many of the moved areas come before it.)
    pasted_images: s.moves.flatMap((o, i) => (o.paste ? [{ file: o.paste, size: o.size, matrix: o.matrix, after: s.moves.slice(0, i).filter((k) => !k.paste).length }] : [])),
    linked_images: s.links.map((k) => ({ name: k.name, matrix: k.matrix })),
    crop_quad: effectiveQuad(), angle: s.angle,
    gui: { min_area_window: s.win, crop_angle: s.angle, view_angle: s.turn },
  };
}

// Editing state from what a figure was committed with (`saved`, from the
// server, already made valid for this version), or the defaults if null.
const strokeCopy = (k) => ({ width: k.width, erase: !!k.erase, points: k.points.map((p) => p.slice()),
                             ...(Number.isFinite(k.feather) ? { feather: k.feather } : {}), ...(k.subtract && !k.erase ? { subtract: true } : {}) });

// The moved areas of what was committed, with the pasted images among them,
// each where it comes (see Move areas).
function movesFrom(saved) {
  const moves = (saved.move_areas || []).map((o) => ({ points: o.points.map((p) => p.slice()), ...(o.erase ? { erase: true } : { matrix: o.matrix.slice(), ...(o.copy ? { copy: true } : {}) }) }));
  const n = moves.length, at = (k) => Math.min(k.after, n);
  // (From the last one: those before it keep their places.)
  [...(saved.pasted_images || [])].map((k, i) => [k, i]).sort((a, b) => at(b[0]) - at(a[0]) || b[1] - a[1]).forEach(([k]) => {
    const [w, h] = k.size;
    moves.splice(at(k), 0, { paste: k.file, size: [w, h], points: [[0, 0], [w, 0], [w, h], [0, h]], matrix: k.matrix.slice() });
  });
  return moves;
}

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
  // The highlight strokes, and the settings of the parts that have their own.
  const hl = saved ? (saved.highlight_strokes || []).map(strokeCopy) : [], own = {};
  for (const part of (saved && saved.highlight_areas) || []) {
    const strokes = part.strokes.map(strokeCopy), have = new Set(hl.map(strokeKey));
    hl.push(...strokes.filter((k) => !have.has(strokeKey(k))));
    own[partKey(strokes)] = { floor: part.floor, core: part.core, min_area: part.min_area };
  }
  const state = { hl, own, todo: new Set(), notes: {} };
  settleParts(state, false);
  return {
    settings, win, saved, ...state,
    angle: Number.isFinite(a) ? normAngle(a) : 0,
    // (An image of before the photo could show turned has its crop box turned on it instead.)
    turn: Number.isFinite(a) && Number.isFinite(saved.gui.view_angle) ? normAngle(saved.gui.view_angle) : 0,
    crop: quad ? quad.map((p) => p.slice()) : saved && saved.crop ? boxQuad(saved.crop) : null,
    erase: saved ? [...saved.erase.map((b) => ({ box: b.slice() })),
                    ...(saved.erase_lassos || []).map((p) => ({ lasso: p.map((q) => q.slice()) }))] : [],
    legacy: saved ? (saved.keep_strokes || []).map(strokeCopy) : [],
    keepAreas: saved ? (saved.keep_areas || []).map((p) => p.map((q) => q.slice())) : [],
    links: saved ? (saved.linked_images || []).map((k) => ({ name: k.name, matrix: k.matrix.slice() })) : [],
    moves: saved ? movesFrom(saved) : [],
    pen: saved ? (saved.pen_strokes || []).map((k) => ({ ...strokeCopy(k), ...(k.erase ? {} : { color: k.color }) })) : [],
  };
}

function showSaved() {
  showState();
  if (!st()) return;
  const saved = st().saved;
  $("revert").disabled = !saved;
  const help = spec.background.help;
  $("output-info").dataset.tip = help[0].toUpperCase() + help.slice(1) + ".\n" + (!saved ? "Not saved yet."
    : "Last saved" + (saved.committed ? ` ${new Date(saved.committed).toLocaleString()}.` : "."));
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
  if (!st() || !origImg || !view || !cleanImg || busy || wanted || (drag && "prev" in drag)) return false;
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
    if (name !== current) shut(img);
    else {
      shut(cleanImg);
      cleanImg = img; cleanQuad = body.crop_quad;
      cleanSize = size || [img.width, img.height]; cleanRegion = region || [0, 0, img.width, img.height];
      draw();
      // (Nothing to say once it shows, but that a problem is over.)
      if (/^(Loading|Error)/.test($("status").textContent)) setStatus("");
    }
  } catch (e) {
    if (name === current) setStatus("Error: " + e.message);
  } finally {
    busy = false;
    if (wanted) preview();
  }
}

function showAll() {
  showSettings(true); showKeeps(); showShapes(); showMoves(); showLinks(); showStrokes(); showPen(); showCrop(); showSaved();
  showActions();
}

// The image that is edited stays the same when the page is reloaded
// (sessionStorage: of this tab only, as the tool is).
function rememberFigure() {
  try { sessionStorage.setItem("edit_image_figure", current); } catch (e) {}
}

// `nav`: by Previous or Next, which keep their place among the images edited.
// `asked`: what to do with the changes of the image that shows was asked
// already (see mayLeave); else it is asked here, which can leave it showing.
async function selectFigure(name, nav, asked) {
  // (Only waited for with changes: without, the image is the current one at once.)
  if (!asked && st() && changed(current) && !(await mayLeave())) return;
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
    perFigure[name].base = perFigure[name].history.last;
  }
  if (token !== selectToken) return;
  cancelOptimize();
  current = name;
  homeOf[name] = placeNow();
  // (What a save on the way here came to still shows: see mayLeave.)
  if (keepNote) keepNote = false; else commitNote("");
  showNav();
  rememberFigure();
  if (!nav) noteVisit(name);
  hover = picked = pickedErase = pickedKeep = hoverHl = hoverKeep = pickedMove = hoverMove = pickedLink = hoverLink = -1;
  pendingArea = null;
  pickedPen.clear();
  multi = [];
  shut(origImg); shut(cleanImg);
  origImg = cleanImg = cleanQuad = cleanSize = cleanRegion = null;
  showFigures();
  showAll();
  draw(); drawHist();
  setStatus("Loading…", "", true);
  let img;
  try {
    const res = await api("/api/original/" + encodeURIComponent(name));
    img = await createImageBitmap(await res.blob());
  } catch (e) {
    // (Not left at "Loading…": most callers do not wait for this.)
    if (name === current) setStatus("Error: " + e.message);
    return;
  }
  if (name !== current || origImg) { shut(img); return; }  // another image meanwhile, or this one twice
  origImg = img;
  dimsOf[name] = [img.width, img.height];
  showCrop();
  // All of it the first time, and from then on as it was left (see fit).
  if (views[name]) { view = { ...views[name] }; draw(); } else fit();
  schedulePreview(false);
  loadHist();
}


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
  st().base = snapshot();
  hover = picked = pickedErase = pickedKeep = hoverHl = hoverKeep = pickedMove = hoverMove = pickedLink = hoverLink = -1;
  pendingArea = null;
  pickedPen.clear();
  multi = [];
  showAll(); draw(); drawHist(); schedulePreview(); scheduleHist();
};

$("clear").onclick = () => {
  if (!st()) return;
  st().erase = [];
  st().moves = st().moves.filter((o) => !o.erase);
  hover = pickedMove = -1;
  showMoves(); shapesChanged();
};

$("crop-clear").onclick = () => { if (!st()) return; st().crop = null; cropChanged(); };
$("turn-clear").onclick = () => { if (!st()) return; setTurn(0); draw(); };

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

// Commit image `name` as its state is, with the images added to it as theirs
// are. Returns the server's answer.
async function commitFigure(name, as) {
  const body = requestOf(name);
  for (const k of body.linked_images) {
    await ensureState(k.name);
    k.state = { ...requestOf(k.name), linked_images: [] };
  }
  if (as !== undefined) body.save_as = as;
  const base = snapshot(perFigure[name]);  // (as it is committed: it can be edited on meanwhile)
  const data = await (await api("/api/commit", body)).json();
  perFigure[name].saved = data.saved;
  perFigure[name].base = base;
  if (as !== undefined) {
    // Another version of the image: what was edited is that one's from now
    // on, and it is the one that shows. The image itself is as it was last
    // saved (when it is opened again: from what it was saved with).
    perFigure[data.name] = perFigure[name];
    delete perFigure[name];
    if (dimsOf[name]) dimsOf[data.name] = dimsOf[name];
    if (views[name]) views[data.name] = { ...views[name] };  // (the same photo, as it shows)
    figures = data.figures;
    if (current === name) selectFigure(data.name);
    else showNav();
    return data;
  }
  if (data.name !== name) {
    // A photo that was not a PNG is now its cleaned PNG: the same image, renamed.
    perFigure[data.name] = perFigure[name];
    delete perFigure[name];
    for (const of of [linkShown, dimsOf, homeOf, views]) if (of[name] !== undefined) { of[data.name] = of[name]; delete of[name]; }
    for (const s of Object.values(perFigure)) {
      const all = [s.links, s.saved && s.saved.linked_images, s.history.last.links,
                   ...[...s.history.undo, ...s.history.redo].map((snap) => snap.links)];
      for (const links of all) for (const k of links || []) if (k.name === name) k.name = data.name;
    }
    if (hist && hist.name === name) hist.name = data.name;
    if (current === name) { current = data.name; rememberFigure(); }
    visited.forEach((v, i) => { if (v === name) visited[i] = data.name; });
  }
  figures = data.figures;
  showNav();
  return data;
}

// What a commit came to, above its button: for a while if it went well, or
// until the next one or another image if it failed.
let commitNoteTimer = 0;
function commitNote(text, more = "", failed = false) {
  const el = $("commit-note");
  el.textContent = text; el.dataset.tip = more;
  el.classList.toggle("failed", failed);
  el.hidden = !text || figuresOpen;
  clearTimeout(commitNoteTimer);
  if (text && !failed) commitNoteTimer = setTimeout(() => commitNote(""), 8000);
}

// ---- Save, Save As and Delete ---------------------------------------------------
// The buttons under the panel, and their keys (S, Shift+S, Shift+D). Save
// commits the image as it is edited; Save As asks for a name and commits it
// as another version of the image, which is then the one that shows; Delete
// moves the image to the trash, once it is pressed again (see armDelete).

const SAVE_AS_ICON = '<path d="M9.500 16.500H4.500a.500.500 0 0 1-.500-.500v-12a.500.500 0 0 1 .500-.500h8.500l3.500 3.500v2"/><path d="M7 3.500v4h5.500v-4"/><path d="M15.300 11.200l2 2-4.300 4.300-2.500.500.500-2.500z"/>';
const FOLDER_ICON = '<path d="M3 15.500V5a1 1 0 0 1 1-1h3.500l2 2H16a1 1 0 0 1 1 1v8.500a1 1 0 0 1-1 1H4a1 1 0 0 1-1-1z"/>';

// Ask for a line of text, in a dialog over the page (see .dialog in
// theme.css): its `title` (with an `icon`), what the text is (`label`), what
// it starts as (`value`) and what the button that goes on says (`ok`).
// `check` says what is wrong with a text, if anything: that shows under it,
// and the button waits. The text, or null if the dialog was closed without one.
function ask({ title, icon, label, value = "", ok = "OK", check = () => "" }) {
  const box = $("ask"), input = $("ask-input");
  if (box.open) return Promise.resolve(null);
  $("ask-title").innerHTML = (icon ? lineIcon(icon, 18) : "") + "<span></span>";
  $("ask-title").lastChild.textContent = title;
  $("ask-label").textContent = label;
  $("ask-ok").textContent = ok;
  input.value = value;
  const look = () => {
    const v = input.value.trim(), problem = v ? check(v) : "";
    $("ask-problem").textContent = problem;
    $("ask-ok").disabled = !v || !!problem;
  };
  return new Promise((resolve) => {
    input.oninput = look;
    $("ask-cancel").onclick = () => box.close("");
    box.onclose = () => { showTip(null); resolve(box.returnValue === "ok" ? input.value.trim() : null); };
    box.querySelector("form").onsubmit = (e) => { e.preventDefault(); look(); if (!$("ask-ok").disabled) box.close("ok"); };
    box.returnValue = "";
    showTip(null); closeMenu(); openViewMenu(false);
    box.showModal();
    look();
    input.focus(); input.select();
  });
}

// A dialog is open: the keys are its own.
const asking = () => $("ask").open || $("unsaved").open || $("closing").open;

// Going to another image from one with changes that are not saved asks first
// (the dialog #unsaved): to go on without saving them (they stay as they are
// for when the image is opened again, until the page is closed; C), to save
// them (S), or to save them as another version (Shift+S), which asks for its
// name as Save As does. Escape stays at the image. Whether to go on.
function askUnsaved() {
  const box = $("unsaved");
  return new Promise((resolve) => {
    for (const way of ["continue", "save", "save-as"]) $("unsaved-" + way).onclick = () => box.close(way);
    box.onkeydown = (e) => {
      const k = (e.key || "").toLowerCase();
      if (e.ctrlKey || e.metaKey || e.altKey || !(k === "s" || (k === "c" && !e.shiftKey))) return;
      // (Not also the page's S or C, once the dialog is closed.)
      e.preventDefault(); e.stopPropagation();
      box.close(k === "c" ? "continue" : e.shiftKey ? "save-as" : "save");
    };
    box.onclose = () => { showTip(null); resolve(box.returnValue || null); };
    box.returnValue = "";
    showTip(null); closeMenu(); for (const o of barMenus) o.open(false);
    box.showModal();
    $("unsaved-save").focus();
  });
}

let leaving = false;  // the dialog is up, or what it was answered is under way
let keepNote = false; // the image was saved on the way to another: its note stays there
async function mayLeave() {
  if (!st() || !changed(current)) return true;
  if (leaving || asking()) return false;
  leaving = true;
  try {
    if (figuresOpen) openFigures(false);
    for (;;) {
      const way = await askUnsaved();
      if (!way) return false;
      if (way === "continue") return true;
      const done = await saveFigure(way === "save-as");
      // (Save As closed without a name: asked again. A save that failed says so, at the image.)
      if (done === true) keepNote = true;
      if (done !== null || way === "save") return done === true;
    }
  } finally {
    leaving = false;
  }
}

// Closing the page (or loading it again) with images whose changes are not
// saved: a page cannot ask about that itself, only have the browser ask, in
// its own words, whether to leave. If the answer is to stay, the page asks
// what it would have (the dialog #closing): it lists those images, and
// closes the page without saving them, or after saving them all, or leaves
// it open. (A page can close its own tab only if the tab has shown nothing
// else: where it cannot, it says that the tab can be closed now.)
const unsaved = () => Object.keys(perFigure).filter(changed);
let exiting = false;  // the page is closed on purpose: the browser does not ask
window.addEventListener("beforeunload", (e) => {
  if (historyTimer) recordHistory();
  if (exiting || !unsaved().length) return;
  e.preventDefault(); e.returnValue = "";
  // (Run once the browser's question is answered, and only if the page stays.)
  setTimeout(askClosing, 0);
});
// Loading the page again with its keys (F5, Ctrl+R) asks in the dialog at
// once, without the browser's question: the page is then loaded again, not
// closed. (The browser's own button for it cannot be told from closing.)
window.addEventListener("keydown", (e) => {
  const k = (e.key || "").toLowerCase();
  if (e.altKey || !(k === "f5" || ((e.ctrlKey || e.metaKey) && k === "r"))) return;
  if (historyTimer) recordHistory();
  if (!unsaved().length) return;
  e.preventDefault(); e.stopPropagation();
  askClosing(true);
}, true);

// `reload`: the page is to be loaded again, not closed.
function askClosing(reload) {
  reload = reload === true;
  const box = $("closing"), names = unsaved();
  if (box.open || !names.length) return;
  const list = $("closing-list");
  $("closing-say").textContent = names.length === 1 ? "This image has changes that have not been saved:" : "These images have changes that have not been saved:";
  list.textContent = "";
  // (Pointed at, an image shows beside the dialog as it would be saved.)
  const aside = $("closing-aside"), shown = {};
  let pointed = null;
  const point = async (name) => {
    pointed = name;
    if (!name) { aside.hidden = true; return; }
    try {
      if (!shown[name]) shown[name] = thumbOf(name);
      const url = await shown[name];
      if (pointed !== name) return;
      // (Ready before it shows, in the place of the one before it: the panel
      // is never empty, nor gone, between two images.)
      const img = new Image();
      img.alt = "";
      img.src = url;
      await img.decode();
      if (pointed !== name) return;
      // As high as the dialog; less, if the window has no room for it that wide.
      const r = box.getBoundingClientRect(), room = window.innerWidth - r.right - 12 - 16 - 22;
      const k = Math.min((r.height - 22) / img.naturalHeight, room / img.naturalWidth);
      if (k <= 0) return;
      img.style.width = Math.round(img.naturalWidth * k) + "px";
      img.style.height = Math.round(img.naturalHeight * k) + "px";
      aside.replaceChildren(img);
      aside.hidden = false;
    } catch (e) {
      delete shown[name];
      if (pointed === name) aside.hidden = true;
    }
  };
  aside.hidden = true;
  for (const name of names) {
    const li = document.createElement("li");
    li.textContent = shortName(name);
    li.onmouseenter = () => point(name);
    list.appendChild(li);
  }
  // (It goes when the mouse leaves the list, not between two entries.)
  list.onmouseleave = () => point(null);
  list.hidden = false;
  for (const id of ["exit", "save"]) { $("closing-" + id).hidden = false; $("closing-" + id).disabled = false; }
  // The page is closed; where it cannot close itself, it says what is left to do.
  $("closing-exit").textContent = reload ? "Refresh Without Saving" : "Exit Without Saving";
  $("closing-exit").dataset.tip = (reload ? "Load the page again." : "Close the page.") + " The changes of these images are lost.";
  $("closing-save").dataset.tip = "(S) Save each of these images, then " + (reload ? "load the page again." : "close the page.");
  const exit = (said) => {
    exiting = true;
    if (reload) { location.reload(); return; }
    window.close();
    setTimeout(() => {
      $("closing-say").textContent = said + "The tab can be closed now: it will not ask again.";
      point(null);
      list.hidden = $("closing-exit").hidden = $("closing-save").hidden = true;
      $("closing-stay").focus();
    }, 300);
  };
  const saveAll = async () => {
    if (saving) return;
    $("closing-exit").disabled = $("closing-save").disabled = true;
    const n = await saveAllFigures();
    if (!box.open) return;
    if (n === null) { box.close(); return; }  // (it says what failed, at the image)
    exit(`Saved ${n} image${n === 1 ? "" : "s"}. `);
  };
  $("closing-exit").onclick = () => exit("");
  $("closing-save").onclick = saveAll;
  $("closing-stay").onclick = () => box.close();
  box.onkeydown = (e) => {
    if (e.ctrlKey || e.metaKey || e.altKey || e.shiftKey || (e.key || "").toLowerCase() !== "s" || $("closing-save").hidden) return;
    e.preventDefault(); e.stopPropagation();
    saveAll();
  };
  box.onclose = () => {
    showTip(null); exiting = false;
    point(null);
    for (const url of Object.values(shown)) url.then((u) => URL.revokeObjectURL(u), () => {});
  };
  showTip(null); closeMenu(); for (const o of barMenus) o.open(false);
  box.showModal();
  $("closing-save").focus();
}

// A small picture of image `name` as it would be saved now, with its changes
// (the URL of it, to be revoked): at most some 700 pixels a side.
async function thumbOf(name) {
  await ensureState(name);
  const body = requestOf(name), dims = dimsOf[name] || [0, 0];
  body.view = { scale: 1 / clamp(Math.floor(Math.max(...dims) / 700), 1, 64), box: null, pen: true };
  const res = await fetch("/api/preview", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify(body) });
  if (!res.ok) throw new Error((await res.json()).error);
  return URL.createObjectURL(await res.blob());
}

// Saves every image with changes that are not saved (the images added to
// one first, as Save does). How many were saved; null if one could not be.
async function saveAllFigures() {
  const nameOf = (s) => Object.keys(perFigure).find((k) => perFigure[k] === s);
  let n = 0;
  commitNote("");
  saving = true; showActions();
  try {
    for (const s of unsaved().map((name) => perFigure[name])) {
      if (!nameOf(s) || !changed(nameOf(s))) continue;  // (saved as one added to another)
      for (const other of new Set(s.links.map((k) => k.name))) {
        await ensureState(other);
        if (changed(other)) { await commitFigure(other); n++; }
      }
      await commitFigure(nameOf(s));
      n++;
    }
    showFigures(); showLinks(); showSaved();
    commitNote(`Saved ${n} image${n === 1 ? "" : "s"}.`);
    return n;
  } catch (e) {
    showFigures(); showSaved();
    commitNote("Save failed: " + e.message, e.message, true);
    return null;
  } finally {
    saving = false; showActions();
  }
}

const WARN_ICON = '<path d="M10 3.500l7 12.500H3z"/><path d="M10 8.500v3.500M10 14.200v.010"/>';
let saving = false;      // a save or a delete is under way
let deleteArmed = false; // Delete was pressed once: again deletes

function showActions() {
  for (const id of ["save", "save-as", "delete"]) $(id).disabled = !st() || saving;
}

// The name that Save As offers: the image's, with the first number after it
// that no image has yet.
function versionName() {
  const stem = (n) => n.split("/").pop().replace(/\.[^.]+$/, "");
  const taken = new Set(figures.map((f) => stem(f.name))), [, base, n] = stem(current).match(/^(.*?)(?:-(\d+))?$/);
  let i = n ? Number(n) + 1 : 2;
  while (taken.has(`${base}-${i}`)) i++;
  return `${base}-${i}`;
}

// `as`: under another name, which is asked for. Whether it was saved: null
// if nothing was done (no name was given, or it cannot be saved now).
async function saveFigure(as) {
  if (!st() || saving || figuresOpen) return null;
  let name;
  if (as) {
    const dir = current.slice(0, current.lastIndexOf("/") + 1), stem = (n) => n.replace(/\.(png|jpe?g|webp)$/i, "");
    name = await ask({ title: "Save As", icon: SAVE_AS_ICON, label: `Save another version of ${shortName(current)} as`, value: versionName(), ok: "Save",
                       check: (v) => (/^\.|\//.test(v) ? "A name has no / and does not start with a dot"
                         : figures.some((f) => f.name.startsWith(dir) && stem(f.name.slice(dir.length)) === stem(v)) ? "There is an image with this name already" : "") });
    if (name === null || !st() || saving) return null;
  }
  const label = $(as ? "save-as" : "save").lastChild, said = label.textContent;
  commitNote("");
  saving = true; showActions();
  label.textContent = "Saving…";
  try {
    // The added images that were changed here go first: this one is then
    // made of what they were committed as.
    // (`mine`: it stays that one if another is opened meanwhile.)
    let also = 0;
    const mine = st();
    for (const other of new Set(mine.links.map((k) => k.name))) {
      await ensureState(other);
      if (changed(other)) { await commitFigure(other); also++; }
    }
    const data = await commitFigure(Object.keys(perFigure).find((k) => perFigure[k] === mine), name);
    showFigures(); showLinks(); showSaved();
    commitNote(`Saved ${data.name.split("/").pop()}.` + (also ? ` Also saved ${also} added image${also === 1 ? "" : "s"}.` : ""), data.message);
    return true;
  } catch (e) {
    showFigures();
    commitNote("Save failed: " + e.message, e.message, true);
    return false;
  } finally {
    saving = false; showActions();
    label.textContent = said;
  }
}

// Delete asks to be pressed again: it then says "Confirm", until it is (the
// image goes) or anything else is pressed or clicked (it is Delete again, and
// that key or click does what it always does).
function armDelete(on) {
  const btn = $("delete");
  deleteArmed = on;
  btn.classList.toggle("armed", on);
  btn.innerHTML = lineIcon(on ? WARN_ICON : TRASH_ICON) + `<span>${on ? "Confirm" : "Delete"}</span>`;
  btn.dataset.tip = on ? "(Shift+D) Press again to move this image to the trash. Anything else leaves it."
    : "(Shift+D) Move this image to the trash, with its original and saved settings. Press twice.";
}

// No image is open (the last one was deleted).
function closeFigure() {
  cancelOptimize();
  current = null;
  try { sessionStorage.removeItem("edit_image_figure"); } catch (e) {}
  shut(origImg); shut(cleanImg);
  origImg = cleanImg = cleanQuad = cleanSize = cleanRegion = null;
  hover = picked = pickedErase = pickedKeep = hoverHl = hoverKeep = pickedMove = hoverMove = pickedLink = hoverLink = -1;
  pendingArea = null;
  pickedPen.clear();
  multi = [];
  showFigures(); showNav(); showActions(); showLinks(false); showOptions();
  draw();
  setStatus("No images here yet. Any that appear are listed.");
}

async function deleteFigure() {
  if (!st() || saving || figuresOpen) return;
  if (!deleteArmed) { armDelete(true); return; }
  armDelete(false);
  const name = current, order = sortedFigures().map((f) => f.name), at = order.indexOf(name);
  commitNote("");
  saving = true; showActions();
  try {
    // (With the images that are added to any here: one of them that is
    // deleted is kept for those, out of the list.)
    const linked = [...new Set(Object.entries(perFigure).flatMap(([n, s]) => (n === name ? [] : s.links.map((k) => k.name))))];
    const data = await (await api("/api/delete", { name, linked })).json();
    delete perFigure[name];
    delete views[name];
    for (let i = visited.length - 1; i >= 0; i--) if (visited[i] === name) { visited.splice(i, 1); if (i <= visitAt) visitAt--; }
    figures = data.figures;
    // The image after it in the list shows next (the one before it, for the last).
    const next = [...order.slice(at + 1), ...order.slice(0, Math.max(at, 0)).reverse()].find((n) => figures.some((f) => f.name === n));
    if (current !== name) { showFigures(); showNav(); }
    else if (next) selectFigure(next);
    else closeFigure();
    commitNote(`Moved ${name.split("/").pop()} to the trash.` + (data.kept ? " It still shows in the images it is added to." : ""), name);
    showLinks(false);
  } catch (e) {
    commitNote("Delete failed: " + e.message, e.message, true);
  } finally {
    saving = false; showActions();
  }
}

$("save").onclick = () => saveFigure();
$("save-as").onclick = () => saveFigure(true);
$("delete").onclick = deleteFigure;
// (Before anything else sees the key or the click. Not the keys that only go
// with others, nor what presses the button itself.)
document.addEventListener("keydown", (e) => {
  if (!deleteArmed || ["Shift", "Control", "Alt", "Meta"].includes(e.key)) return;
  const again = e.shiftKey && !e.ctrlKey && !e.metaKey && !e.altKey && (e.key || "").toLowerCase() === "d";
  if (!again && !(e.target === $("delete") && (e.key === "Enter" || e.key === " "))) armDelete(false);
}, true);
document.addEventListener("pointerdown", (e) => { if (deleteArmed && !$("delete").contains(e.target)) armDelete(false); }, true);
window.addEventListener("blur", () => { if (deleteArmed) armDelete(false); });

(async function init() {
  try {
    const data = await (await api("/api/state")).json();
    spec = data.settings; figures = data.figures; dirs = data.dirs || [];
    buildSettings(); buildOptions(); setupSort(); showFigures(); showPalette();
    for (const k of Object.keys(shapes)) {
      // By the tool's button at the top.
      shapeSet[k] = setupDropdown($(k + "-shape-top"), shapeOptions(k), shapes[k], k === "select" ? "Select with" : `Shape to ${k} with`,
                                  (v) => setShape(k, v), true);
    }
    // The tool: Pan in a page that is opened, the same one in a page that is reloaded.
    // So with the image: the one the page is opened for, or the one that was edited.
    let m = "pan", first = figures.some((f) => f.name === data.start) ? data.start : figures.length ? sortedFigures()[0].name : null;
    try {
      const nav = performance.getEntriesByType("navigation")[0], was = sessionStorage.getItem("edit_image_mode");
      const shown = sessionStorage.getItem("edit_image_figure");
      if (nav && nav.type === "reload" && MODES.includes(was)) m = was;
      if (nav && nav.type === "reload" && figures.some((f) => f.name === shown)) first = shown;
    } catch (e) {}
    setMode(m);
    // (Only while the page is in use, see pollFigures: nothing is asked of the server
    // otherwise, which then stops. At once when it is in use again.)
    let polling = 0;
    const watch = (now) => {
      clearInterval(polling);
      polling = 0;
      if (document.hidden || !document.hasFocus()) return;
      if (now) pollFigures();
      polling = setInterval(pollFigures, 2000);
    };
    watch(false);
    document.addEventListener("visibilitychange", () => watch(true));
    window.addEventListener("focus", () => watch(true));
    window.addEventListener("blur", () => watch(true));
    if (!figures.length) { setStatus("No images here yet. Any that appear are listed."); return; }
    await selectFigure(first);
  } catch (e) {
    setStatus("Error: " + e.message);
  }
})();
