// The control plots page: the Bode plot, the Nyquist plot and the Nichols chart of the
// transfer functions that Julia sent (see ../server.py). The plots are BokehJS figures
// (vendor/), which draw the axes and the lines and do the panning and zooming; everything
// else is this page's own: which points a line goes through, the list of the transfer
// functions, what shows when something is pointed at.
//
// A curve is not a set of points that was sent: the page knows the transfer function (its
// zeros, poles, gain and delay), and works the curve out again for the part of the plot that
// shows, each time the view changes, as finely as the screen can show it. So a curve has no
// gaps and no corners however far it is zoomed in.
"use strict";

// (What the gui tools' pages share is in ../../ui.js: the tip, the menus, what is remembered.)
const { $, clamp, SVG, el, keyDot, themeColor, lineIcon, tip } = ui;
const TAU = 2 * Math.PI, DB = 20 / Math.LN10, DEG = 180 / Math.PI;
const EYE_ICON = '<path d="M2 10s3-5.500 8-5.500S18 10 18 10s-3 5.500-8 5.500S2 10 2 10z"/><circle cx="10" cy="10" r="2.300"/>';
const EYE_SOME_ICON = '<path stroke-dasharray="2 2.2" d="M2 10s3-5.500 8-5.500S18 10 18 10s-3 5.500-8 5.500S2 10 2 10z"/><circle cx="10" cy="10" r="2.300"/>';
const EYE_OFF_ICON = '<path d="M4.300 6.800C2.800 8.200 2 10 2 10s3 5.500 8 5.500c1.300 0 2.500-.400 3.500-.900M8 4.800c.600-.200 1.300-.300 2-.300 5 0 8 5.500 8 5.500s-.700 1.400-2.100 2.800"/><path d="M3.500 3.500l13 13"/>';
const FIT_ICON = '<path d="M3.500 7.500v-4h4M16.500 7.500v-4h-4M3.500 12.500v4h4M16.500 12.500v4h-4"/><rect x="7" y="7" width="6" height="6" rx="1"/>';
const X_ICON = '<path d="M5.500 5.500l9 9M14.500 5.500l-9 9"/>';
const LOCUS_ICON = '<path d="M10 2.500v15M2.500 10h15"/><path d="M4 10c2.500 0 3.500-1 4.500-3s2-3.500 4-4.500"/><path d="M4 10c2.500 0 3.500 1 4.500 3s2 3.500 4 4.500"/>';
// (A margin: the room between two lines.)
// (Stable, but only just: a wave.)
const MARGINAL_ICON = '<path d="M3 10c1.800-4 3.600-4 5.400 0s3.600 4 5.400 0c.700-1.600 1.500-2.600 2.200-3"/>';
const MARGINS_ICON = '<path d="M3.500 4.500h13M3.500 15.500h13"/><path d="M10 7v6M7.800 9.200L10 7l2.200 2.200M7.800 10.800L10 13l2.200-2.200"/>';
const TIME_ICON = '<path d="M3 3v14h14"/><path d="M4.500 14.500c2-9 3.500-9.500 5.500-6.500s3 1 6 1"/>';
const GEAR_ICON = '<path d="M8.67 4.46L8.88 2.48L11.12 2.48L11.33 4.46L12.98 5.14L14.52 3.89L16.11 5.48L14.86 7.02L15.54 8.67L17.52 8.88L17.52 11.12L15.54 11.33L14.86 12.98L16.11 14.52L14.52 16.11L12.98 14.86L11.33 15.54L11.12 17.52L8.88 17.52L8.67 15.54L7.02 14.86L5.48 16.11L3.89 14.52L5.14 12.98L4.46 11.33L2.48 11.12L2.48 8.88L4.46 8.67L5.14 7.02L3.89 5.48L5.48 3.89L7.02 5.14z"/><circle cx="10" cy="10" r="2.400"/>';
const KIND_ICONS = { imp: '<path d="M3 3v14h14"/><path d="M4.500 14.500V5.500c2 4 4 7.500 11.500 8.500"/>', step: '<path d="M3 3v14h14"/><path d="M4.500 14.500c2-9 3.500-9.500 5.500-6.500s3 1 6 1"/>', ramp: '<path d="M3 3v14h14"/><path d="M4.500 14.500c3 0 4-1 11.500-9"/>' };
const SAVE_ICON = '<path d="M4 3.500h9.500l2.500 2.500v10.500H4z"/><path d="M7 3.500v4h5.500v-4M7 16.500v-5h6v5"/>';
const ONLY_ICON = '<circle cx="10" cy="10" r="6.500"/><circle cx="10" cy="10" r="2" fill="currentColor"/>';
const PLOTS_ICON = '<rect x="3" y="3" width="6" height="14" rx="1"/><rect x="11" y="3" width="6" height="6" rx="1"/><rect x="11" y="11" width="6" height="6" rx="1"/>';

// A number as it is read: `sig` figures, a real minus sign.
function num(v, sig = 4) {
  if (!Number.isFinite(v)) return Number.isNaN(v) ? "–" : v > 0 ? "∞" : "−∞";
  if (v === 0) return "0";
  const a = Math.abs(v);
  const s = a >= 1e5 || a < 1e-3 ? v.toExponential(sig - 1).replace(/\.?0+e/, "e").replace("e+", "e") : String(Number(v.toPrecision(sig)));
  return s.replace(/-/g, "−");
}

// ---- What is remembered ---------------------------------------------------------------
// The options are the same whatever is plotted, and the browser remembers them (in a cookie,
// see ui.js).
const remembered = ui.cookie("control_plots_tools");
// (`split` is which plots show, and where: see "The plots that show".)
// (`kind` is which time response its button of the top line is of, `custom` the name of the
// saved layout that its button is of.)
// (The most that the margins a loop should keep can be set to: dB, °.)
const NEED = { gm: 40, pm: 90 };
const prefs = { hz: false, mirror: true, circle: true, grid: true, sync: true, split: null, tool: "pan", kind: "step", custom: "", input: {}, margins: true, factored: true, need: { show: true, gm: 8, pm: 45 } };
const KINDS = ["imp", "step", "ramp"], PLOTS = ["bode", "nyq", "nic", "rl", ...KINDS], TOOLS = ["pan", "zoom"];
(function loadPrefs() {
  const saved = remembered.read();
  for (const k of ["hz", "mirror", "circle", "grid", "sync"]) if (typeof saved[k] === "boolean") prefs[k] = saved[k];
  // (A cookie of before the plots could be split has the one plot that showed, as `layout`.)
  prefs.split = readSplit(saved.split) || (PLOTS.includes(saved.layout) ? { plot: saved.layout } : defaultSplit());
  if (TOOLS.includes(saved.tool)) prefs.tool = saved.tool;
  if (KINDS.includes(saved.kind)) prefs.kind = saved.kind;
  if (saved.margins === false) prefs.margins = false;
  if (saved.factored === false) prefs.factored = false;
  // (The margins that a loop should keep, for the Nichols chart's box.)
  if (saved.need && typeof saved.need === "object") {
    if (saved.need.show === false) prefs.need.show = false;
    if (Number.isFinite(saved.need.gm)) prefs.need.gm = clamp(saved.need.gm, 0, NEED.gm);
    if (Number.isFinite(saved.need.pm)) prefs.need.pm = clamp(saved.need.pm, 0, NEED.pm);
  }
  // (Whether a time response shows what goes in too: it does, unless that was turned off.)
  for (const kind of KINDS) if (saved.input && saved.input[kind] === false) prefs.input[kind] = false;
  if (typeof saved.custom === "string") prefs.custom = saved.custom;
})();
const savePrefs = () => remembered.write(prefs);

// Which plots show is a tree: a plot, { plot }, or a split, { dir: "row" or "col", kids: its
// parts, sizes: what share of it each has }. A plot is in it once at most.
function defaultSplit() {
  return { dir: "row", sizes: [0.5, 0.5], kids: [{ plot: "bode" }, { dir: "col", sizes: [0.5, 0.5], kids: [{ plot: "nyq" }, { plot: "nic" }] }] };
}
// What was saved, as far as it is such a tree (or nothing).
function readSplit(t, seen = new Set(), depth = 0) {
  if (!t || typeof t !== "object" || depth > 8) return null;
  if (typeof t.plot === "string") {
    if (!PLOTS.includes(t.plot) || seen.has(t.plot)) return null;
    seen.add(t.plot);
    return { plot: t.plot };
  }
  if ((t.dir !== "row" && t.dir !== "col") || !Array.isArray(t.kids)) return null;
  const kids = [], sizes = [];
  t.kids.forEach((k, i) => {
    const kid = readSplit(k, seen, depth + 1), size = Array.isArray(t.sizes) ? Number(t.sizes[i]) : NaN;
    if (kid) { kids.push(kid); sizes.push(size > 0 && Number.isFinite(size) ? size : 1); }
  });
  if (!kids.length) return null;
  if (kids.length === 1) return kids[0];
  const sum = sizes.reduce((a, b) => a + b, 0);
  return { dir: t.dir, kids, sizes: sizes.map((s) => s / sum) };
}
const plotsOf = (t) => (t.plot ? [t.plot] : t.kids.flatMap(plotsOf));
// The tree without a plot (nothing, if that was all of it): the others share what it had.
function without(t, plot) {
  if (t.plot) return t.plot === plot ? null : t;
  const kids = [], sizes = [];
  t.kids.forEach((k, i) => { const kid = without(k, plot); if (kid) { kids.push(kid); sizes.push(t.sizes[i]); } });
  if (!kids.length) return null;
  if (kids.length === 1) return kids[0];
  const sum = sizes.reduce((a, b) => a + b, 0);
  return { dir: t.dir, kids, sizes: sizes.map((s) => s / sum) };
}
// The tree with `plot` put beside the plot `target`, at its `side`: the two share what
// the target had.
function beside(t, target, plot, side) {
  if (t.plot) {
    if (t.plot !== target) return t;
    const first = side === "left" || side === "top";
    return { dir: side === "left" || side === "right" ? "row" : "col", sizes: [0.5, 0.5], kids: first ? [{ plot }, t] : [t, { plot }] };
  }
  return { dir: t.dir, sizes: t.sizes, kids: t.kids.map((k) => beside(k, target, plot, side)) };
}
const sameShape = (a, b) => (a.plot || b.plot ? a.plot === b.plot : a.dir === b.dir && a.kids.length === b.kids.length && a.kids.every((k, i) => sameShape(k, b.kids[i])));

// The view of the plots is the user's: the page fits a plot to its curves only until they
// move it (it is then no longer `auto`), and for a new run of Julia. A reload leaves the
// views, and what is hidden, as they were (sessionStorage).
const SESSION_KEY = "control_plots_view";
let session = { run: null, shown: {}, views: {}, time: {}, span: {}, plots: {}, margins: {} };
try {
  const s = JSON.parse(sessionStorage.getItem(SESSION_KEY));
  if (s && typeof s === "object" && s.shown && s.views) session = s;
  if (!session.time || typeof session.time !== "object") session.time = {};
  if (!session.plots || typeof session.plots !== "object") session.plots = {};
  if (!session.margins || typeof session.margins !== "object") session.margins = {};
  if (!session.span || typeof session.span !== "object") session.span = {};
} catch (e) {}
let sessionTimer = 0;
function saveSession() {
  clearTimeout(sessionTimer);
  sessionTimer = setTimeout(() => {
    session.views = {};
    for (const g of groups) if (!g.auto) session.views[g.name] = g.panes.map((p) => [p.xr.start, p.xr.end, p.yr.start, p.yr.end]);
    session.hz = prefs.hz;
    try { sessionStorage.setItem(SESSION_KEY, JSON.stringify(session)); } catch (e) {}
  }, 200);
}

// ---- The transfer functions -----------------------------------------------------------
// A system answers `at(w)`: the natural logarithm of its gain and its phase in rad at the
// frequency w (rad/s), in LM and PH. The phase is not wrapped: it is a continuous function
// of w.
let LM = 0, PH = 0;

// The angle of a factor (jw - r), with dx = -Re r and dy = w - Im r, continuous in w: from
// -90° to 90° for a root in the left half plane, from 270° down to 90° for one in the right.
const angle = (dx, dy) => (dx >= 0 ? Math.atan2(dy, dx) : Math.PI - Math.atan2(dy, -dx));

function zpkSystem(s) {
  const roots = (v) => (Array.isArray(v) ? v.filter((r) => Array.isArray(r) && Number.isFinite(r[0]) && Number.isFinite(r[1])) : []);
  const z = roots(s.zeros), p = roots(s.poles), k = Number(s.gain);
  const tau = Number.isFinite(s.delay) && s.delay > 0 ? s.delay : 0;
  if (!Number.isFinite(k)) return null;
  const n = z.length + p.length, re = new Float64Array(n), im = new Float64Array(n), sg = new Float64Array(n);
  z.concat(p).forEach((r, i) => { re[i] = r[0]; im[i] = r[1]; sg[i] = i < z.length ? 1 : -1; });
  // Where the phase starts: each root at the origin turns it by 90°, and what the rest
  // comes to at w = 0 is taken into -180° to 180° (a negative gain is 180°, a pole in the
  // right half plane -180°).
  let rest = k < 0 ? Math.PI : 0;
  const own = [], crit = [];
  let unbounded = z.length > p.length;
  for (let i = 0; i < n; i++) {
    const size = Math.hypot(re[i], im[i]);
    if (size > 0) { rest += sg[i] * angle(-re[i], -im[i]); own.push(size); }
    if (sg[i] < 0 && Math.abs(re[i]) <= 1e-9 * size) unbounded = true;  // a pole on the imaginary axis
    // (Where this root's peak or notch is, and the frequencies around it that show its width.)
    if (im[i] > 0) for (const d of [0, 1, -1, 3, -3, 10, -10]) { const w = im[i] + d * Math.abs(re[i]); if (w > 0) crit.push(w); }
  }
  const f = rest / TAU;
  const turns = Math.abs(Math.abs(f - Math.trunc(f)) - 0.5) < 1e-9 ? Math.trunc(f) : Math.round(f);
  const base = (k < 0 ? Math.PI : 0) - TAU * turns, lk = Math.log(Math.abs(k));
  if (tau) own.push(1 / tau);
  return {
    at(w) {
      let lm = lk, ph = base - w * tau;
      for (let i = 0; i < n; i++) {
        const dx = -re[i], dy = w - im[i];
        lm += sg[i] * 0.5 * Math.log(dx * dx + dy * dy);
        ph += sg[i] * angle(dx, dy);
      }
      LM = lm; PH = ph;
    },
    own, crit, unbounded,
    // (A delay has no root locus that is of so many branches.)
    locus: tau ? null : makeLocus(z, p, k),
    time: makeTime(z, p, k, tau),
    rational: { z, p, k, tau },
    // How far beyond its own frequencies a curve of it is followed (a delay turns the phase
    // without end, so not as far up).
    reach: [1e6, tau ? 1e3 : 1e6],
  };
}

// A system that was sent as samples of its response: read between them, along a smooth
// curve through them (a cubic, with the slope at each sample that its neighbours give).
function sampledSystem(s) {
  const ok = (v) => Array.isArray(v) && v.length >= 2 && v.every(Number.isFinite);
  if (!ok(s.w) || !ok(s.mag) || !ok(s.phase) || s.w.length !== s.mag.length || s.w.length !== s.phase.length) return null;
  const n = s.w.length, lw = new Float64Array(n), lm = new Float64Array(n), ph = Float64Array.from(s.phase);
  for (let i = 0; i < n; i++) {
    if (!(s.w[i] > 0) || (i && s.w[i] <= s.w[i - 1]) || !(s.mag[i] >= 0)) return null;
    lw[i] = Math.log(s.w[i]); lm[i] = Math.log(s.mag[i]);
  }
  const crit = [];
  for (let i = 1; i < n - 1 && crit.length < 400; i++) if ((lm[i] - lm[i - 1]) * (lm[i + 1] - lm[i]) < 0) crit.push(s.w[i]);
  const k = Math.min(10, n - 1);
  const slope = (a, b) => (lm[b] - lm[a]) / (lw[b] - lw[a]);
  const slopes = (y) => {
    const d = new Float64Array(n);
    for (let i = 0; i < n; i++) {
      const a = Math.max(i - 1, 0), b = Math.min(i + 1, n - 1);
      if (a === i || b === i) { d[i] = (y[b] - y[a]) / (lw[b] - lw[a]); continue; }
      const h0 = lw[i] - lw[a], h1 = lw[b] - lw[i];
      d[i] = ((y[i] - y[a]) / h0 * h1 + (y[b] - y[i]) / h1 * h0) / (h0 + h1);
    }
    return d;
  };
  const dlm = slopes(lm), dph = slopes(ph);
  const between = (y, d, a, b, t, h) => {
    const t2 = t * t, t3 = t2 * t;
    return (2 * t3 - 3 * t2 + 1) * y[a] + (t3 - 2 * t2 + t) * h * d[a] + (-2 * t3 + 3 * t2) * y[b] + (t3 - t2) * h * d[b];
  };
  // (The system's own frequencies, which Julia says: the samples go well beyond them.)
  const own = Array.isArray(s.span) && s.span.length === 2 && s.span.every((w) => Number.isFinite(w) && w >= s.w[0] && w <= s.w[n - 1]) && s.span[0] <= s.span[1]
    ? s.span : [s.w[0], s.w[n - 1]];
  return {
    // (Beyond the samples there is nothing to say: the curve ends.)
    at(w) {
      const u = Math.log(w);
      if (!(u >= lw[0] && u <= lw[n - 1])) { LM = NaN; PH = NaN; return; }
      let a = 0, b = n - 1;
      while (b - a > 1) { const m = (a + b) >> 1; if (lw[m] <= u) a = m; else b = m; }
      const h = lw[b] - lw[a], t = (u - lw[a]) / h;
      LM = between(lm, dlm, a, b, t, h); PH = between(ph, dph, a, b, t, h);
    },
    own: own.slice(),
    crit,
    unbounded: slope(0, k) < -0.5 || slope(n - 1 - k, n - 1) > 0.5,
    reach: [own[0] / s.w[0], s.w[n - 1] / own[1]],
    sampled: true,
  };
}

// A colour as BokehJS takes it, of anything that CSS takes; nothing if it is not a colour.
const inks = document.createElement("canvas").getContext("2d");
function cssColor(c) {
  if (typeof c !== "string" || !c || !CSS.supports("color", c)) return null;
  inks.fillStyle = "#000"; inks.fillStyle = c;
  return inks.fillStyle;
}
const CATS = 6;
const DASHES = { solid: [], dash: [9, 5], dot: [2, 4], dashdot: [9, 4, 2, 4] };

// What Julia wrote, as the page uses it: nothing of it is trusted to be there or to be right.
function readSystems(doc) {
  const out = [], names = new Set();
  const list = doc && Array.isArray(doc.systems) ? doc.systems : [];
  list.forEach((s, i) => {
    if (!s || typeof s !== "object") return;
    const sys = s.kind === "samples" ? sampledSystem(s) : s.kind === "zpk" ? zpkSystem(s) : null;
    if (!sys) return;
    let label = typeof s.label === "string" && s.label.trim() ? s.label.trim() : `G${i + 1}`;
    while (names.has(label)) label += "′";
    names.add(label);
    const cat = Number.isInteger(s.color) ? s.color - 1 : out.length;
    sys.label = label;
    sys.description = typeof s.description === "string" ? s.description : "";
    sys.text = typeof s.text === "string" ? s.text : "";
    sys.tex = typeof s.tex === "string" && s.tex.length <= 20000 ? s.tex : "";
    sys.color = cssColor(s.color) || cssColor(themeColor(`--cat-${((cat % CATS) + CATS) % CATS + 1}`));
    sys.style = Object.hasOwn(DASHES, s.style) ? s.style : "solid";
    sys.width = Number.isFinite(s.width) && s.width > 0 ? clamp(s.width, 0.5, 12) : 2;
    sys.hidden = s.hidden === true;
    sys.plots = Array.isArray(s.plots) ? PARTS.filter((p) => s.plots.some((name) => PART_OF[name] === p)) : PARTS.slice();
    const own = sys.own.filter((w) => Number.isFinite(w) && w > 0);
    sys.span = own.length ? [Math.min(...own), Math.max(...own)] : [1, 1];
    sys.crit = Float64Array.from(sys.crit.filter((w) => Number.isFinite(w) && w > 0)).sort();
    sys.margins = margins(sys);
    sys.stable = closedLoopStable(sys);
    sys.peak = loopPeaks(sys);
    // (Stable, but only just: a pole of the closed loop with next to no damping, or the
    // curve next to −1. The table says so.)
    sys.marginal = sys.stable === true && ((sys.least && sys.least.damping < 1e-3) || (sys.peak && sys.peak.s.value > 50));
    sys.wantsLocus = s.root_locus === true;
    sys.wantsTime = s.time_response === true;
    sys.wantsMargins = s.margins !== false;
    out.push(sys);
  });
  return out;
}

let systems = [];
let lit = null;   // the transfer function pointed at (in the list, or on a curve): the others are dim
// (In the time responses: those that Julia said, or that the list has switched on.)
const inTime = (sys) => !!sys.time && (Object.hasOwn(session.time, sys.label) ? session.time[sys.label] : sys.wantsTime);
const isShown = (sys) => (Object.hasOwn(session.shown, sys.label) ? session.shown[sys.label] : !sys.hidden);
const shownSystems = () => systems.filter(isShown);
// (Whether its margins are said: in the panel's table and in the Bode plot. They are, unless
// Julia or the list's icon says not: one that is no loop gain has none that mean anything.)
const inMargins = (sys) => (Object.hasOwn(session.margins, sys.label) ? session.margins[sys.label] : sys.wantsMargins);
// One that shows need not show in every plot: which of the Bode plot, the Nyquist plot and
// the Nichols chart it is in is what Julia said (`plots`: all of them, if it said nothing)
// until the list's eye, held, says otherwise. (The root locus and the time responses have
// icons of their own.)
const PARTS = ["bode", "nyq", "nic"], PART_OF = { bode: "bode", nyquist: "nyq", nichols: "nic" };
const partsOf = (sys) => (Array.isArray(session.plots[sys.label]) ? session.plots[sys.label] : sys.plots);
const inPlot = (sys, plot) => isShown(sys) && partsOf(sys).includes(plot);
const shownIn = (plot) => systems.filter((sys) => inPlot(sys, plot));
function setPart(sys, plot, on) {
  const parts = PARTS.filter((p) => (p === plot ? on : partsOf(sys).includes(p)));
  if (parts.join() === sys.plots.join()) delete session.plots[sys.label]; else session.plots[sys.label] = parts;
  if (lit === sys) light(null);
  showList();
  for (const g of groups) if (g.auto && laidOut(g)) g.fit();
  saveSession();
  invalidate();
}

// Frequencies in `n` equal steps of the logarithm from a to b, with those of `crit` between.
function grid(a, b, n, crit) {
  const la = Math.log(a), lb = Math.log(b), out = [];
  for (let i = 0; i <= n; i++) out.push(la + (lb - la) * i / n);
  for (const w of crit) { const u = Math.log(w); if (u > la && u < lb) out.push(u); }
  return Float64Array.from(out).sort();
}

// The root of f between a and b, where it changes sign.
function bisect(f, a, b) {
  let fa = f(a);
  for (let i = 0; i < 70; i++) {
    const m = (a + b) / 2, fm = f(m);
    if ((fm > 0) === (fa > 0)) { a = m; fa = fm; } else b = m;
  }
  return (a + b) / 2;
}

// The gain margin (dB) and the phase margin (°) of a system as a loop gain, each with its
// frequency: the smallest of them, where there are several crossings. null without one.
// `all` has every crossing, for the Bode plot: with what the curve is at there (`at`, in dB
// or °) and the line it is measured from (`ref`: 0 dB, or −180° and a number of turns).
function margins(sys) {
  const us = grid(sys.span[0] / Math.min(sys.reach[0], 1e4), sys.span[1] * Math.min(sys.reach[1], 1e4), 4000, sys.crit);
  let gm = null, pm = null, lm0 = 0, ph0 = 0;
  const all = { gm: [], pm: [] };
  const gain = (u) => { sys.at(Math.exp(u)); return LM; };
  for (let i = 0; i < us.length; i++) {
    sys.at(Math.exp(us[i]));
    const lm = LM, ph = PH;
    if (i && Number.isFinite(lm) && Number.isFinite(lm0)) {
      if ((lm > 0) !== (lm0 > 0)) {
        const u = bisect(gain, us[i - 1], us[i]);
        sys.at(Math.exp(u));
        let m = (PH * DEG + 180) % 360;
        if (m > 180) m -= 360; else if (m <= -180) m += 360;
        const one = { value: m, w: Math.exp(u), at: PH * DEG, ref: PH * DEG - m };
        all.pm.push(one);
        if (!pm || Math.abs(m) < Math.abs(pm.value)) pm = one;
      }
      const k = Math.floor((ph + Math.PI) / TAU), k0 = Math.floor((ph0 + Math.PI) / TAU);
      if (k !== k0 && Math.abs(k - k0) === 1) {
        const at = Math.max(k, k0) * TAU - Math.PI;
        const u = bisect((v) => { sys.at(Math.exp(v)); return PH - at; }, us[i - 1], us[i]);
        sys.at(Math.exp(u));
        if (Number.isFinite(LM)) {
          const one = { value: -LM * DB, w: Math.exp(u), at: LM * DB, ref: 0 };
          all.gm.push(one);
          if (!gm || Math.abs(LM) < Math.abs(gm.value / DB)) gm = one;
        }
      }
    }
    lm0 = lm; ph0 = ph;
  }
  // The phase can be −180° at the ends too, without crossing it: at no frequency at all, if
  // the gain there is a number below 0 (no pole or zero at 0), and at an endless one, if as
  // many zeros as poles leave a gain below 0. The gain margin is measured there as well.
  const R = sys.rational;
  if (R) {
    const ends = [];
    if (!R.z.some(([a, b]) => a === 0 && b === 0) && !R.p.some(([a, b]) => a === 0 && b === 0)) {
      // (k times the product of −z over that of −p, which is real: its size and its sign.)
      let size = Math.log(Math.abs(R.k)), turn = R.k < 0 ? Math.PI : 0;
      for (const [a, b] of R.z) { size += Math.log(Math.hypot(a, b)); turn += Math.atan2(-b, -a); }
      for (const [a, b] of R.p) { size -= Math.log(Math.hypot(a, b)); turn -= Math.atan2(-b, -a); }
      if (Math.cos(turn) < 0) ends.push({ lm: size, w: 0 });
    }
    if (!R.tau && R.z.length === R.p.length && R.k < 0) ends.push({ lm: Math.log(Math.abs(R.k)), w: Infinity });
    for (const end of ends) {
      if (!Number.isFinite(end.lm)) continue;
      const one = { value: -end.lm * DB, w: end.w, at: end.lm * DB, ref: 0 };
      all.gm.push(one);
      if (!gm || Math.abs(one.value) < Math.abs(gm.value)) gm = one;
    }
  }
  // (Each way: how far the gain can fall, where it is above 0 dB at −180°, and how far it
  // can rise, where it is below: the smallest of each.)
  let down = null, up = null;
  for (const one of all.gm) {
    if (one.value < 0) { if (!down || one.value > down.value) down = one; }
    else if (!up || one.value < up.value) up = one;
  }
  return { gm, pm, all, down, up };
}

// ---- The time responses ---------------------------------------------------------------
// Of G(s) = gain N(s) / D(s) with a delay: what comes out for an impulse, a unit step or a
// unit ramp going in. G is taken as first and second order parts one after another (a real
// pole each, or a pair of complex ones, with zeros shared out among them), whose states x
// follow x' = A x + B u. With the input u as a state too (constant: the step), and the
// integral q of the output as another, all of it is w' = M w, so that w(t) = exp(M t) w(0):
// the step response is the output for w(0) = u alone, the ramp response is q of that, and
// the impulse response is the output with no input from the states that the impulse leaves.

function makeTime(zeros, poles, gain, tau) {
  if (zeros.length > poles.length || poles.length > 40) return null;   // (more zeros: no response that is a function)
  const part = (roots) => {
    const real = [], pairs = [];
    for (const [a, b] of roots) {
      if (Math.abs(b) <= 1e-9 * Math.hypot(a, b)) real.push(a); else if (b > 0) pairs.push([a, b]);
    }
    return { real, pairs };
  };
  const P = part(poles), Z = part(zeros);
  if (2 * P.pairs.length + P.real.length !== poles.length || 2 * Z.pairs.length + Z.real.length !== zeros.length) return null;
  // The parts, each { d: its denominator without the highest power (s + d0, or s^2 + d1 s +
  // d0), n: its numerator, from the constant up }.
  const parts = P.pairs.map(([a, b]) => ({ d: [a * a + b * b, -2 * a] }));
  while (parts.length < Z.pairs.length) { const a = P.real.pop(), b = P.real.pop(); parts.push({ d: [a * b, -a - b] }); }
  for (const a of P.real) parts.push({ d: [-a] });
  for (const s of parts) {
    if (s.d.length === 2 && Z.pairs.length) { const [a, b] = Z.pairs.pop(); s.n = [a * a + b * b, -2 * a, 1]; }
    else if (s.d.length === 2 && Z.real.length > 1) { const a = Z.real.pop(), b = Z.real.pop(); s.n = [a * b, -a - b, 1]; }
    else if (Z.real.length) s.n = s.d.length === 2 ? [-Z.real.pop(), 1, 0] : [-Z.real.pop(), 1];
    else s.n = s.d.length === 2 ? [1, 0, 0] : [1, 0];
  }
  if (Z.real.length || Z.pairs.length) return null;
  const size = 2 + poles.length, M = Array.from({ length: size }, () => new Float64Array(size));
  let out = new Float64Array(size), at = 1;
  out[0] = 1;   // (what goes into the next part: at first the input)
  for (const s of parts) {
    const next = new Float64Array(size);
    if (s.d.length === 1) {
      M[at].set(out); M[at][at] -= s.d[0];
      for (let i = 0; i < size; i++) next[i] = s.n[1] * out[i];
      next[at] += s.n[0] - s.n[1] * s.d[0];
      at += 1;
    } else {
      M[at][at + 1] = 1;
      M[at + 1].set(out); M[at + 1][at] -= s.d[0]; M[at + 1][at + 1] -= s.d[1];
      for (let i = 0; i < size; i++) next[i] = s.n[2] * out[i];
      next[at] += s.n[0] - s.n[2] * s.d[0]; next[at + 1] += s.n[1] - s.n[2] * s.d[1];
      at += 2;
    }
    out = next;
  }
  for (let i = 0; i < size; i++) out[i] *= gain;
  M[size - 1].set(out);
  // How long it takes to show what it does: some time constants of its slowest part, or of
  // its fastest growth if it is not stable.
  let slow = 0, grows = 0, fast = Infinity;
  for (const [a, b] of poles) {
    const far = Math.hypot(a, b);
    if (far > 0) fast = Math.min(fast, 1 / far);
    if (a > 1e-9 * far) grows = Math.max(grows, a);
    else if (-a > 1e-9 * far) slow = Math.max(slow, 1 / -a);
    else if (far > 0) slow = Math.max(slow, 2 * TAU / far);
  }
  const least = grows ? 6 / grows : slow ? 7 * slow : 10;
  return { M, out, size, tau, grows, least, fast: Number.isFinite(fast) ? fast : least / 100, horizons: {} };
}
// How long a response of `kind` is of interest: until it has settled, into a line (a level,
// or the slope of a ramp), or, if it grows without end, until it is clearly on its way.
// Found from the response itself, over twice the time again and again: its last third is
// a line, to a hundredth of how far it ever is from that line.
function horizonOf(T, kind) {
  if (T.horizons[kind]) return T.horizons[kind];
  const now = Object.assign({}, T, { tau: 0 });
  let found = T.least, before = 0, once = false, span = Math.min(2 * T.fast, T.least);
  for (let turn = 0; turn < 60 && span <= 40 * T.least; turn++, span *= 2) {
    const { t, y } = timePoints(now, kind, 0, span, 400), n = y.length, from = Math.floor(0.7 * n);
    let st = 0, sy = 0, stt = 0, sty = 0, peak = 0, ok = true;
    for (let i = 0; i < n; i++) { peak = Math.max(peak, Math.abs(y[i])); if (!Number.isFinite(y[i])) ok = false; }
    if (!ok) break;
    for (let i = from; i < n; i++) { st += t[i]; sy += y[i]; stt += t[i] * t[i]; sty += t[i] * y[i]; }
    const m = n - from, slope = (m * sty - st * sy) / (m * stt - st * st), level = (sy - slope * st) / m;
    let scale = 0, rest = 0, settled = 0;
    for (let i = 0; i < n; i++) { const off = Math.abs(y[i] - level - slope * t[i]); scale = Math.max(scale, off); if (i >= from) rest = Math.max(rest, off); }
    // (Twice in a row: a stretch of it can look like a line before it has settled.)
    const line = rest <= 0.01 * scale + 1e-9 * peak;
    if (line && !once) { once = true; before = peak; continue; }
    once = line;
    if (line) {
      for (let i = 0; i < n; i++) if (Math.abs(y[i] - level - slope * t[i]) > 0.02 * scale) settled = t[i];
      found = Math.max(1.6 * settled, span / 12);
      break;
    }
    // (Not stable, and several times what it was in the first half: far enough.)
    if (T.grows && span * T.grows >= 2 && before > 0 && peak > 6 * before) {
      found = span;
      for (let i = 0; i < n; i++) if (Math.abs(y[i]) > 3 * before) { found = t[i]; break; }
      break;
    }
    before = peak;
  }
  return T.horizons[kind] = found + T.tau;
}
// exp(A t), of a small matrix (rows of Float64Array): its series, of A t halved until it is
// small, and the result squared as often.
function expm(A, t) {
  const n = A.length;
  let norm = 0;
  for (const row of A) { let sum = 0; for (let j = 0; j < n; j++) sum += Math.abs(row[j]); norm = Math.max(norm, sum); }
  const halvings = Math.max(0, Math.ceil(Math.log2(norm * Math.abs(t) / 0.5 || 1))), scale = t / Math.pow(2, halvings);
  const mul = (X, Y) => {
    const Z = Array.from({ length: n }, () => new Float64Array(n));
    for (let i = 0; i < n; i++) for (let k = 0; k < n; k++) {
      const x = X[i][k];
      if (x === 0) continue;
      const y = Y[k], z = Z[i];
      for (let j = 0; j < n; j++) z[j] += x * y[j];
    }
    return Z;
  };
  const B = A.map((row) => row.map((v) => v * scale));
  let E = Array.from({ length: n }, (_, i) => { const r = new Float64Array(n); r[i] = 1; return r; }), term = E;
  for (let k = 1; k <= 18; k++) {
    term = mul(term, B);
    for (let i = 0; i < n; i++) for (let j = 0; j < n; j++) { term[i][j] /= k; }
    E = E.map((row, i) => row.map((v, j) => v + term[i][j]));
  }
  for (let h = 0; h < halvings; h++) E = mul(E, E);
  return E;
}
// The response of `kind` ("imp", "step" or "ramp") from t0 to t1 at n times, evenly: { t, y }.
// (Nothing comes out before time 0, nor before the delay is over.)
function timePoints(T, kind, t0, t1, n) {
  const t = [], y = [], size = T.size, start = Math.max(t0, T.tau);
  if (t0 < T.tau) { t.push(t0, Math.min(t1, T.tau)); y.push(0, 0); }
  if (t1 <= start) return { t: Float64Array.from(t), y: Float64Array.from(y) };
  const step = (t1 - start) / n, E = expm(T.M, step), first = expm(T.M, start - T.tau);
  let w = new Float64Array(size);
  const w0 = new Float64Array(size);
  if (kind === "imp") for (let i = 1; i < size - 1; i++) w0[i] = T.M[i][0]; else w0[0] = 1;
  for (let i = 0; i < size; i++) { let sum = 0; for (let j = 0; j < size; j++) sum += first[i][j] * w0[j]; w[i] = sum; }
  for (let q = 0; q <= n; q++) {
    let v = 0;
    if (kind === "ramp") v = w[size - 1]; else for (let j = 0; j < size - 1; j++) v += T.out[j] * w[j];
    t.push(start + q * step); y.push(v);
    const next = new Float64Array(size);
    for (let i = 0; i < size; i++) { let sum = 0; const row = E[i]; for (let j = 0; j < size; j++) sum += row[j] * w[j]; next[i] = sum; }
    w = next;
  }
  return { t: Float64Array.from(t), y: Float64Array.from(y) };
}

// ---- Whether the closed loop is stable ------------------------------------------------
// Of a unity negative feedback loop with the transfer function as its loop gain. For a
// rational one: whether all roots of D(s) + gain N(s) are in the left half plane. For one
// with a delay: by Nyquist's criterion, from how often 1 + L(jw) goes around the origin
// (not worked out with a pole on the imaginary axis). Nothing, if it is not known.
// (It also notes how often the Nyquist curve goes around −1 clockwise, `sys.around`: as many
// times as the closed loop has more poles in the right half plane than the open one. null
// where that is not known, or the curve goes through −1.)
function closedLoopStable(sys) {
  const R = sys.rational;
  sys.around = null; sys.least = null;
  if (!R) return null;
  if (!R.tau) {
    if (!R.p.length && !R.z.length) { if (R.k !== -1) sys.around = 0; return R.k !== -1; }
    const L = sys.locus, r = L && solveLocus(L, 1, null);
    if (!r) return null;
    let worst = -Infinity, right = 0, on = false;
    for (let i = 0; i < L.n; i++) {
      const c = r.re[i] / (Math.hypot(r.re[i], r.im[i]) || 1);
      // (The pole of the closed loop that is damped the least: how near the loop is to not
      // being stable.)
      if (c > worst) sys.least = { re: r.re[i], im: Math.abs(r.im[i]), damping: -c };
      worst = Math.max(worst, c);
      if (Math.abs(c) <= 1e-9) on = true; else if (c > 0) right++;
    }
    if (!on) sys.around = right - facts(sys).unstable;
    return worst < -1e-9;
  }
  let unstable = 0;
  for (const [a, b] of R.p) {
    const far = Math.hypot(a, b);
    if (Math.abs(a) <= 1e-9 * far || far === 0) return null;
    if (a > 0) unstable++;
  }
  const arg = (u) => { sys.at(Math.exp(u)); const r = Math.exp(LM); return Math.atan2(r * Math.sin(PH), 1 + r * Math.cos(PH)); };
  const wrap = (d) => d - TAU * Math.round(d / TAU);
  let total = 0, count = 0;
  const add = (ua, a, ub, b, depth) => {
    const d = wrap(b - a);
    if (Math.abs(d) > 0.3 && depth < 40 && count++ < 400000) { const um = (ua + ub) / 2, m = arg(um); add(ua, a, um, m, depth + 1); add(um, m, ub, b, depth + 1); }
    else total += d;
  };
  const u0 = Math.log(sys.span[0]) - 18, u1 = Math.log(sys.span[1]) + 12, n = 3000;
  let prev = arg(u0);
  // (From no frequency at all, where L is real, to the lowest one here.)
  total += wrap(prev - (Math.cos(prev) < 0 ? Math.PI : 0));
  for (let i = 1; i <= n; i++) { const u = u0 + (u1 - u0) * i / n, a = arg(u); add(u - (u1 - u0) / n, prev, u, a, 0); prev = a; }
  sys.at(Math.exp(u1));
  if (!(LM < -0.05)) return null;   // (not small at the top: it goes around without end)
  const turns = total / Math.PI;
  if (!Number.isFinite(turns) || Math.abs(turns - Math.round(turns)) > 0.1) return null;
  sys.around = -Math.round(turns);
  return unstable - Math.round(turns) === 0;
}
// The most that the sensitivity S = 1 / (1 + L) and the complementary one T = L / (1 + L) of
// the closed loop are over all frequencies, each with its frequency: their H∞ norms, if the
// closed loop is stable (and without end if it is not). 1 over that of S is how near the
// Nyquist curve comes to −1. null where the closed loop is not known.
function loopPeaks(sys) {
  if (sys.stable === null) return null;
  if (sys.stable === false) return { s: { value: Infinity, w: NaN }, t: { value: Infinity, w: NaN } };
  // (A peak is by a pole of the closed loop: those frequencies are among the ones looked at.)
  const near = [...sys.crit];
  const L = sys.locus, r = L && solveLocus(L, 1, null);
  if (r) for (let i = 0; i < L.n; i++) { const w = Math.hypot(r.re[i], r.im[i]); if (w > 0 && Number.isFinite(w)) near.push(w, Math.abs(r.im[i]) || w); }
  const us = grid(sys.span[0] * 1e-6, sys.span[1] * 1e6, 6000, near.filter((w) => w > 0)), n = us.length;
  const out = {};
  for (const which of ["s", "t"]) {
    // (In dB, so that a sharp peak is one to look for as well as a wide one.)
    const size = (u) => {
      sys.at(Math.exp(u));
      if (!Number.isFinite(LM)) return LM > 0 ? (which === "s" ? -Infinity : 0) : (which === "s" ? 0 : -Infinity);
      const g = Math.exp(LM), re = 1 + g * Math.cos(PH), im = g * Math.sin(PH);
      return (which === "s" ? 0 : LM) - 0.5 * Math.log(re * re + im * im);
    };
    const v = new Float64Array(n);
    let best = 0;
    for (let i = 0; i < n; i++) { v[i] = size(us[i]); if (v[i] > v[best]) best = i; }
    let top = v[best], at = us[best];
    // (Every top is looked at more closely: the highest may be a narrow one.)
    for (let i = 1; i < n - 1; i++) {
      if (!(v[i] >= v[i - 1] && v[i] >= v[i + 1]) || v[i] < top - 3) continue;
      let lo = us[i - 1], hi = us[i + 1];
      for (let k = 0; k < 80; k++) { const p = lo + (hi - lo) / 3, q = hi - (hi - lo) / 3; if (size(p) < size(q)) lo = p; else hi = q; }
      const u = (lo + hi) / 2, here = size(u);
      if (here > top) { top = here; at = u; }
    }
    out[which] = { value: Math.exp(top), w: best === 0 && at === us[0] ? 0 : best === n - 1 && at === us[n - 1] ? Infinity : Math.exp(at) };
  }
  return out;
}
// What a transfer function that is a rational one is, in numbers: how many zeros and poles,
// how many of them in the right half plane, and how many integrators (poles at 0 that no
// zero there takes away). null of one that was sent as samples.
function facts(sys) {
  const R = sys.rational;
  if (!R) return null;
  const count = (roots) => {
    let right = 0, origin = 0;
    for (const [a, b] of roots) {
      const far = Math.hypot(a, b);
      if (far === 0) origin++; else if (a > 1e-9 * far) right++;
    }
    return { right, origin };
  };
  const z = count(R.z), p = count(R.p);
  return { zeros: R.z.length, poles: R.p.length, degree: R.p.length - R.z.length, type: Math.max(p.origin - z.origin, 0), nonMinimum: z.right, unstable: p.right, peaks: peaksOf(sys) };
}
// The frequencies (rad/s) of the resonant peaks of a transfer function: where its gain is
// the most of all the frequencies about it, by a tenth of a dB at least (a pole on the
// imaginary axis, where it is without end, is one too).
function peaksOf(sys) {
  if (sys.peaks) return sys.peaks;
  const us = grid(sys.span[0] / 1e3, sys.span[1] * 1e3, 6000, sys.crit), n = us.length, lm = new Float64Array(n);
  const gain = (u) => { sys.at(Math.exp(u)); return LM === LM ? LM * DB : -Infinity; };
  for (let i = 0; i < n; i++) lm[i] = gain(us[i]);
  const peaks = [];
  for (let i = 1; i < n - 1; i++) {
    if (!(lm[i] > lm[i - 1] && lm[i] >= lm[i + 1])) continue;
    // (How far it stands out: down to the lowest point before a higher one, on either side.)
    let left = lm[i], right = lm[i], a = i, b = i;
    while (a > 0 && lm[a - 1] <= lm[i]) { a--; left = Math.min(left, lm[a]); }
    while (b < n - 1 && lm[b + 1] <= lm[i]) { b++; right = Math.min(right, lm[b]); }
    if (lm[i] - Math.max(left, right) < 0.1) continue;
    // (Its top, between the points at either side of it.)
    let lo = us[i - 1], hi = us[i + 1];
    for (let k = 0; k < 60 && lm[i] !== Infinity; k++) { const p = lo + (hi - lo) / 3, q = hi - (hi - lo) / 3; if (gain(p) < gain(q)) lo = p; else hi = q; }
    peaks.push(lm[i] === Infinity ? Math.exp(us[i]) : Math.exp((lo + hi) / 2));
  }
  return (sys.peaks = peaks);
}

// ---- The root locus -------------------------------------------------------------------
// Of L(s) = gain N(s) / D(s): where the poles of the closed loop of a unity negative
// feedback are for each k >= 0, the roots of D(s) + k gain N(s). They are found for one k
// after another, each time from where they were, which is also what makes a branch of them.

// (The coefficients of the polynomial with these roots, from the constant up. The roots
// are real or in conjugate pairs, so they are real.)
function polynomial(roots) {
  let re = [1], im = [0];
  for (const [a, b] of roots) {
    const nr = new Array(re.length + 1).fill(0), ni = nr.slice();
    for (let i = 0; i < re.length; i++) {
      nr[i + 1] += re[i]; ni[i + 1] += im[i];
      nr[i] -= re[i] * a - im[i] * b; ni[i] -= re[i] * b + im[i] * a;
    }
    re = nr; im = ni;
  }
  return re;
}
function makeLocus(zeros, poles, gain) {
  const n = Math.max(zeros.length, poles.length);
  if (!n || gain === 0 || n > 60) return null;
  const pad = (c) => Float64Array.from({ length: n + 1 }, (_, i) => c[i] || 0);
  const d = pad(polynomial(poles)), nn = pad(polynomial(zeros).map((c) => c * gain));
  const scale = Math.max(...poles.concat(zeros).map((r) => Math.hypot(r[0], r[1]))) || 1;
  // The gain at which the two parts are as large as each other, at a point as far out as the
  // poles and zeros are: around it, the branches are on their way.
  const size = (c) => { let re = 0, im = 0; const x = 0.55 * scale, y = 1.4 * scale; for (let i = n; i >= 0; i--) { const t = re * x - im * y + c[i]; im = re * y + im * x; re = t; } return Math.hypot(re, im); };
  const k0 = size(d) / size(nn), more = Math.abs(poles.length - zeros.length);
  if (!(k0 > 0) || !Number.isFinite(k0)) return null;
  return { n, d, nn, scale, poles, zeros, start: poles.length === n, kmin: k0 * 1e-6, kmax: k0 * Math.pow(10, Math.max(6, 4 * more)) };
}
// The roots for the gain k: { re, im }, each next to where it was in `prev` (the roots of a
// gain near it), if that is given. Nothing, if the polynomial loses its degree there.
function solveLocus(L, k, prev) {
  const n = L.n, c = new Float64Array(n + 1);
  let most = 0;
  for (let i = 0; i <= n; i++) { c[i] = L.d[i] + k * L.nn[i]; most = Math.max(most, Math.abs(c[i])); }
  if (!(Math.abs(c[n]) > 1e-12 * most)) return null;
  for (let i = 0; i < n; i++) c[i] /= c[n];
  const re = new Float64Array(n), im = new Float64Array(n), s = L.scale;
  for (let i = 0; i < n; i++) {
    if (prev) { re[i] = prev.re[i]; im[i] = prev.im[i]; }
    else { const a = 0.7 + 2.4 * i; re[i] = 1.3 * s * Math.cos(a); im[i] = 1.3 * s * Math.sin(a); }
  }
  // (Two that start at one place, as the poles of a double integrator, could not part.)
  for (let i = 1; i < n; i++) for (let j = 0; j < i; j++) {
    if (Math.abs(re[i] - re[j]) + Math.abs(im[i] - im[j]) < 1e-7 * s) { re[i] += 1e-5 * s * Math.cos(1 + 2.4 * i); im[i] += 1e-5 * s * Math.sin(1 + 2.4 * i); }
  }
  for (let turn = 0; turn < 400; turn++) {
    let moved = 0;
    for (let i = 0; i < n; i++) {
      let pr = 1, pi = 0;
      for (let q = n - 1; q >= 0; q--) { const t = pr * re[i] - pi * im[i] + c[q]; pi = pr * im[i] + pi * re[i]; pr = t; }
      let qr = 1, qi = 0;
      for (let j = 0; j < n; j++) {
        if (j === i) continue;
        const dr = re[i] - re[j], di = im[i] - im[j], t = qr * dr - qi * di;
        qi = qr * di + qi * dr; qr = t;
      }
      const den = qr * qr + qi * qi;
      if (!(den > 0)) continue;
      const er = (pr * qr + pi * qi) / den, ei = (pi * qr - pr * qi) / den;
      re[i] -= er; im[i] -= ei;
      moved = Math.max(moved, (Math.abs(er) + Math.abs(ei)) / (Math.abs(re[i]) + Math.abs(im[i]) + 1e-3 * s));
    }
    if (!(moved > 1e-13)) break;
  }
  for (let i = 0; i < n; i++) if (!Number.isFinite(re[i]) || !Number.isFinite(im[i])) return null;
  if (prev) {
    // Each where the nearest one of before was (they are found in that order as a rule).
    const to = new Int32Array(n).fill(-1), used = new Uint8Array(n);
    let same = true;
    for (let i = 0; i < n; i++) {
      let best = -1, bd = Infinity;
      for (let j = 0; j < n; j++) {
        if (used[j]) continue;
        const dist = Math.hypot(re[j] - prev.re[i], im[j] - prev.im[i]);
        if (dist < bd) { bd = dist; best = j; }
      }
      to[i] = best; used[best] = 1;
      if (best !== i) same = false;
    }
    if (!same) return { re: Float64Array.from(to, (j) => re[j]), im: Float64Array.from(to, (j) => im[j]) };
  }
  return { re, im };
}
// The branches for the view of `pane`: the roots at gains so near each other that no root
// moves more than a few pixels between two of them where it shows.
const STEP = 4, SETS = 40000;
function locusPoints(L, pane) {
  const n = L.n, fr = pane.frame(), kx = fr.width / (pane.xr.end - pane.xr.start), ky = fr.height / (pane.yr.end - pane.yr.start);
  const mx = (pane.xr.start + pane.xr.end) / 2, my = (pane.yr.start + pane.yr.end) / 2;
  const hx = (pane.xr.end - pane.xr.start), hy = (pane.yr.end - pane.yr.start);   // (the view and half of it again around it)
  const ks = [], res = [], ims = [], gaps = [];
  const push = (k, r, gap) => { ks.push(k); res.push(r.re); ims.push(r.im); gaps.push(gap); };
  // How far a root goes between two sets, in pixels, of those that are in or near the view.
  const step = (a, b) => {
    let far = 0;
    for (let i = 0; i < n; i++) {
      const lox = Math.min(a.re[i], b.re[i]), hix = Math.max(a.re[i], b.re[i]), loy = Math.min(a.im[i], b.im[i]), hiy = Math.max(a.im[i], b.im[i]);
      if (hix < mx - hx || lox > mx + hx || hiy < my - hy || loy > my + hy) continue;
      far = Math.max(far, Math.hypot((b.re[i] - a.re[i]) * kx, (b.im[i] - a.im[i]) * ky));
    }
    return far;
  };
  let prev = null, gap = false;
  if (L.start) {
    prev = { re: Float64Array.from(L.poles, (r) => r[0]), im: Float64Array.from(L.poles, (r) => r[1]) };
    push(0, prev, false);
  }
  const last = Math.log(L.kmax), at = solveLocus(L, L.kmin, prev);
  if (at) { push(L.kmin, at, !prev); prev = at; } else gap = true;
  let u = Math.log(L.kmin), h = 0.1;
  while (u < last && ks.length < SETS) {
    const next = Math.min(u + h, last), r = solveLocus(L, Math.exp(next), prev);
    if (!r) { u = next; gap = true; continue; }
    const far = prev ? step(prev, r) : 0;
    if (far > STEP && h > 1e-9) { h /= 2; continue; }
    push(Math.exp(next), r, gap || !prev);
    gap = false; prev = r; u = next;
    if (far < STEP / 2.5) h = Math.min(h * 1.6, 0.35);
  }
  // The lines, one of each branch. (A point far outside is drawn where the canvas still
  // can, in its direction.)
  const count = ks.length, re = new Float64Array(count * n), im = new Float64Array(count * n);
  const farx = FAR / kx, fary = FAR / ky, xs = [], ys = [];
  for (let j = 0; j < n; j++) {
    const x = new Float64Array(2 * count), y = new Float64Array(2 * count);
    let o = 0;
    for (let q = 0; q < count; q++) {
      if (j === 0) for (let i = 0; i < n; i++) { re[q * n + i] = res[q][i]; im[q * n + i] = ims[q][i]; }
      if (gaps[q] && q) { x[o] = NaN; y[o] = NaN; o++; }
      x[o] = clamp(res[q][j], mx - farx, mx + farx); y[o] = clamp(ims[q][j], my - fary, my + fary); o++;
    }
    xs.push(x.subarray(0, o)); ys.push(y.subarray(0, o));
  }
  return { n, count, k: Float64Array.from(ks), gap: gaps, re, im, xs, ys };
}

// ---- The curves -----------------------------------------------------------------------

// The Bode plot's points of a system, for frequencies x0 to x1 as the axis has them (rad/s
// times `f`) on `width` pixels: two to a pixel, and those where a peak or a notch is, also
// half a view beyond either edge (so that a pan shows a curve there at once).
function bodePoints(sys, x0, x1, width, f) {
  const d = Math.log(x1 / x0);
  const us = grid(x0 * f * Math.exp(-d / 2), x1 * f * Math.exp(d / 2), Math.ceil(clamp(width, 50, 6000)) * 3, sys.crit);
  const n = us.length, x = new Float64Array(n), m = new Float64Array(n), p = new Float64Array(n);
  for (let i = 0; i < n; i++) {
    const w = Math.exp(us[i]);
    sys.at(w);
    x[i] = w / f;
    m[i] = Number.isFinite(LM) ? LM * DB : NaN;
    p[i] = PH * DEG;
  }
  return { x, m, p };
}

// The points of a system's curve that is drawn against something other than the frequency
// (Nyquist: real and imaginary part; Nichols: phase and gain), for the view of `pane`. The
// frequency is halved between two points for as long as the curve between them, on the
// screen, is not a straight piece shorter than a few pixels; where it is outside the view
// (and half a view around it), it stays coarse.
const FLAT = 0.2, PIECE = 14, MOST = 60000, FAR = 1e5;
function curvePoints(sys, nyquist, pane, mirror) {
  const fr = pane.frame(), xs = pane.xr.start, ys = pane.yr.start, ye = pane.yr.end;
  const ax = fr.width / (pane.xr.end - xs), ay = fr.height / (ye - ys);
  const L = -fr.width / 2, R = fr.width * 1.5, T = -fr.height / 2, B = fr.height * 1.5;
  const flip = 2 * ye * ay;  // (the mirror image's y on the screen is this less the curve's)
  const cx = fr.width / 2, cy = fr.height / 2;
  let X = 0, Y = 0, PX = 0, PY = 0;
  const point = (u) => {
    sys.at(Math.exp(u));
    if (nyquist) {
      const r = Math.exp(Math.min(LM, 600));
      X = r * Math.cos(PH); Y = r * Math.sin(PH);
    } else {
      X = PH * DEG; Y = LM * DB;
    }
    PX = (X - xs) * ax; PY = (ye - Y) * ay;
    if (!Number.isFinite(PX) || !Number.isFinite(PY)) return false;
    // (A point far outside the view is drawn nearer, in the same direction: a canvas does
    // not draw lines to where the numbers get too large.)
    const far = Math.max(Math.abs(PX - cx), Math.abs(PY - cy));
    if (far > FAR) {
      PX = cx + (PX - cx) * FAR / far; PY = cy + (PY - cy) * FAR / far;
      X = xs + PX / ax; Y = ye - PY / ay;
    }
    return true;
  };
  const U = [], XS = [], YS = [];
  const inView = (x0, y0, x1, y1) => !(x1 < L || x0 > R || y1 < T || y0 > B);
  const refine = (ua, xa, ya, ub, xb, yb, depth) => {
    if (depth > 44 || U.length > MOST) return;
    const um = (ua + ub) / 2;
    if (!point(um)) return;
    const xm = PX, ym = PY, dataX = X, dataY = Y;
    const x0 = Math.min(xa, xb, xm), x1 = Math.max(xa, xb, xm), y0 = Math.min(ya, yb, ym), y1 = Math.max(ya, yb, ym);
    if (!inView(x0, y0, x1, y1) && !(mirror && inView(x0, flip - y1, x1, flip - y0))) return;
    const dx = xb - xa, dy = yb - ya, len2 = dx * dx + dy * dy;
    const t = len2 > 1e-12 ? clamp(((xm - xa) * dx + (ym - ya) * dy) / len2, 0, 1) : 0;
    const ex = xm - xa - t * dx, ey = ym - ya - t * dy;
    if (depth >= 2 && ex * ex + ey * ey < FLAT * FLAT && len2 < PIECE * PIECE) return;
    refine(ua, xa, ya, um, xm, ym, depth + 1);
    U.push(um); XS.push(dataX); YS.push(dataY);
    refine(um, xm, ym, ub, xb, yb, depth + 1);
  };
  const us = grid(sys.span[0] / sys.reach[0], sys.span[1] * sys.reach[1], 800, sys.crit);
  let was = false, xa = 0, ya = 0;
  for (let i = 0; i < us.length; i++) {
    const ok = point(us[i]), x = PX, y = PY, dataX = X, dataY = Y;
    if (ok && was) {
      // (One of the first points that is where the one before it is, to a third of a pixel,
      // is left out: where a curve comes to rest there are hundreds of them in one place,
      // which the browser would draw each time anything of the plot changes.)
      if (i < us.length - 1 && Math.abs(x - xa) < 0.33 && Math.abs(y - ya) < 0.33) continue;
      refine(us[i - 1], xa, ya, us[i], x, y, 0);
    }
    U.push(us[i]); XS.push(ok ? dataX : NaN); YS.push(ok ? dataY : NaN);
    was = ok; xa = x; ya = y;
  }
  return { u: Float64Array.from(U), x: Float64Array.from(XS), y: Float64Array.from(YS) };
}

// ---- The plots ------------------------------------------------------------------------
// A pane is one BokehJS figure in a .stage, with its two ranges. A group is the panes of one
// plot: the Bode plot has two (gain and phase, over the same frequencies), the others one.

const FONT = getComputedStyle(document.documentElement).fontFamily;
const groups = [];
let bode, nyq, nic, rl;
let drawPending = false;
// Draw again soon: before the browser paints, so a view that changes shows its curves at once.
function invalidate() {
  if (drawPending) return;
  drawPending = true;
  queueMicrotask(() => { drawPending = false; draw(); });
}

function makePane(stage, group, o) {
  const B = Bokeh;
  const xr = new B.Range1d(o.logx ? { start: 0.1, end: 10 } : { start: -1, end: 1 });
  const yr = new B.Range1d({ start: -1, end: 1 });
  const fig = B.Plotting.figure({
    x_range: xr, y_range: yr, x_axis_type: o.logx ? "log" : "linear", sizing_mode: "stretch_both",
    toolbar_location: null, tools: "", min_border_left: 70, min_border_right: 18, min_border_top: 8,
    min_border_bottom: o.xlabel ? 44 : 6,
    background_fill_color: themeColor("--page"), border_fill_color: themeColor("--surface"),
    outline_line_color: themeColor("--axis"),
    // (BokehJS frames a plot that has the keyboard, with dots: nothing here is done with the
    // keyboard in a plot.)
    stylesheets: [".bk-Canvas { --outline-width: 0px; }"],
    // (Nor does it draw a curve of many points coarser, and grey, while its plot is moved.)
    lod_threshold: null,
  });
  const axes = fig.below.concat(fig.left).filter((a) => a instanceof B.Axis);
  for (const a of axes) {
    a.axis_line_color = null;
    a.major_tick_line_color = themeColor("--axis"); a.minor_tick_line_color = themeColor("--axis");
    a.major_tick_in = 0; a.minor_tick_in = 0; a.major_tick_out = 4; a.minor_tick_out = 2;
    a.major_label_text_color = themeColor("--muted"); a.major_label_text_font = FONT; a.major_label_text_font_size = "11px";
    a.axis_label_text_color = themeColor("--text-2"); a.axis_label_text_font = FONT;
    a.axis_label_text_font_size = "12px"; a.axis_label_text_font_style = "normal"; a.axis_label_standoff = 8;
  }
  const xaxis = fig.below.find((a) => a instanceof B.Axis), yaxis = fig.left.find((a) => a instanceof B.Axis);
  if (o.xlabel) xaxis.axis_label = o.xlabel; else xaxis.visible = false;  // (the plot under it has the axis)
  yaxis.axis_label = o.ylabel;
  const grids = fig.center.filter((g) => g instanceof B.Grid);
  for (const g of grids) {
    g.grid_line_color = themeColor("--grid");
    if (o.logx && g.dimension === 0) { g.minor_grid_line_color = themeColor("--grid"); g.minor_grid_line_alpha = 0.45; }
  }
  const pan = new B.PanTool(), wheel = new B.WheelZoomTool({ zoom_on_axis: true });
  fig.add_tools(pan, wheel);
  fig.toolbar.active_scroll = wheel;
  const over = document.createElementNS(SVG, "svg");
  over.setAttribute("class", "over");
  const pane = {
    stage, group, fig, xr, yr, over, logx: !!o.logx, square: !!o.square, view: null, setting: false, lines: [],
    xaxis, yaxis, xgrid: grids.find((g) => g.dimension === 0), ygrid: grids.find((g) => g.dimension === 1), ticks: {},
    setTool(tool) { fig.toolbar.active_drag = tool === "zoom" ? null : pan; },
    // Where the data is drawn, in pixels of the stage. (Not laid out yet, or not shown: no size.)
    frame() { const b = !group.el.hidden && this.view && this.view.frame.bbox; return b && b.width > 1 && b.height > 1 ? b : null; },
    // Set the view from here (not the user's doing: it stays `auto` if it was).
    set(x0, x1, y0, y1) {
      this.setting = true;
      if (x0 !== xr.start || x1 !== xr.end) xr.setv({ start: x0, end: x1 });
      if (y0 !== undefined && (y0 !== yr.start || y1 !== yr.end)) yr.setv({ start: y0, end: y1 });
      this.setting = false;
    },
    // Screen position (in the stage) of a point of the data, and the other way.
    sx(x) { const f = this.frame(); return f.left + (this.logx ? Math.log(x / xr.start) / Math.log(xr.end / xr.start) : (x - xr.start) / (xr.end - xr.start)) * f.width; },
    sy(y) { const f = this.frame(); return f.top + (yr.end - y) / (yr.end - yr.start) * f.height; },
    dx(px) { const f = this.frame(), t = (px - f.left) / f.width; return this.logx ? xr.start * Math.pow(xr.end / xr.start, t) : xr.start + t * (xr.end - xr.start); },
    dy(py) { const f = this.frame(); return yr.end - (py - f.top) / f.height * (yr.end - yr.start); },
  };
  pane.setTool(prefs.tool);
  const moved = () => {
    // (A plot over time starts at 0, whatever is done to its view: only how long a time
    // it is of changes.)
    if (o.from0 && xr.start !== 0) { xr.setv({ start: 0, end: Math.max(xr.end - xr.start, 1e-12) }); return; }
    if (!pane.setting) { group.auto = false; if (o.moved) o.moved(pane); saveSession(); }
    invalidate();
  };
  xr.change.connect(moved);
  yr.change.connect(moved);
  // The Zoom tool: a box is dragged, and the view becomes what is in it. With Ctrl the box
  // has the plot's shape (so that what was a circle stays one), with Shift it grows about
  // where the drag starts, not from its corner there. (The page's own, before BokehJS has
  // the press: its box does not do the two together.)
  stage.addEventListener("pointerdown", (e) => {
    const fr = pane.frame();
    if (prefs.tool !== "zoom" || e.button !== 0 || !fr) return;
    const r = stage.getBoundingClientRect(), x0 = e.clientX - r.left, y0 = e.clientY - r.top;
    if (x0 < fr.left || x0 > fr.left + fr.width || y0 < fr.top || y0 > fr.top + fr.height) return;
    e.preventDefault(); e.stopPropagation();
    stage.setPointerCapture(e.pointerId);
    pointer = null; pointed();
    const zoom = el("div", "zoombox");
    stage.append(zoom);
    let rect = null;
    const move = (m) => {
      const x = clamp(m.clientX - r.left, fr.left, fr.left + fr.width), y = clamp(m.clientY - r.top, fr.top, fr.top + fr.height);
      let w = Math.abs(x - x0), h = Math.abs(y - y0);
      if (m.ctrlKey || m.metaKey) { if (w * fr.height > h * fr.width) h = w * fr.height / fr.width; else w = h * fr.width / fr.height; }
      const right = x >= x0, down = y >= y0;
      rect = m.shiftKey ? [x0 - w, y0 - h, 2 * w, 2 * h] : [right ? x0 : x0 - w, down ? y0 : y0 - h, w, h];
      Object.assign(zoom.style, { left: rect[0] + "px", top: rect[1] + "px", width: rect[2] + "px", height: rect[3] + "px" });
    };
    const done = (u) => {
      stage.removeEventListener("pointermove", move);
      stage.removeEventListener("pointerup", done);
      stage.removeEventListener("pointercancel", done);
      zoom.remove();
      if (u.type !== "pointerup" || !rect || rect[2] < 4 || rect[3] < 4) return;
      const xa = pane.dx(rect[0]), xb = pane.dx(rect[0] + rect[2]), ya = pane.dy(rect[1] + rect[3]), yb = pane.dy(rect[1]);
      xr.setv(o.from0 ? { start: 0, end: xb } : { start: xa, end: xb });
      yr.setv({ start: ya, end: yb });
    };
    stage.addEventListener("pointermove", move);
    stage.addEventListener("pointerup", done);
    stage.addEventListener("pointercancel", done);
  }, true);
  return pane;
}

// A line of the page's own in a pane: of a transfer function, or something the plot has.
function addLine(pane, data, props) {
  const source = new Bokeh.ColumnDataSource({ data });
  const line = pane.fig.line({ field: "x" }, { field: "y" }, { source, line_join: "round", ...props });
  dimmable(line, props.line_alpha);
  return { source, line };
}
// A curve is dim while another one stands out. That is BokehJS's `muted`, with a glyph of
// its own for it: to tell a glyph another alpha has BokehJS go through all its points
// again (some 100 ms for the curves of seven transfer functions), to mute it does not.
const DIM = 0.16;
function dimmable(renderer, alpha = 1) {
  const dim = renderer.glyph.clone();
  dim.line_alpha = alpha * DIM;
  renderer.muted_glyph = dim;
}
function rule(pane, dimension, location) {
  const span = new Bokeh.Span({ location, dimension, line_color: themeColor("--plot-rule"), line_width: 1, level: "underlay" });
  pane.fig.add_layout(span);
  return span;
}

// Ticks of an axis in degrees: at steps that divide a turn, which a decimal axis does not find.
const DEGREE_STEPS = [1, 2, 5, 10, 15, 30, 45, 90, 180, 360];
function degreeTicks(pane, axis, grid, lo, hi, key) {
  let step = 0;
  const span = hi - lo;
  if (span > 8 * 360 || span < 8) {  // (decimal steps beyond these)
    const p = Math.pow(10, Math.floor(Math.log10(span / 6)));
    step = [1, 2, 5, 10].map((m) => m * p).find((s) => span / s <= 7);
  } else step = DEGREE_STEPS.find((s) => span / s <= 7);
  const first = Math.ceil(lo / step), last = Math.floor(hi / step);
  const id = `${step}:${first}:${last}`;
  if (pane.ticks[key] === id || last - first > 50) return;
  pane.ticks[key] = id;
  const ticks = [];
  for (let i = first - 1; i <= last + 1; i++) ticks.push(Number((i * step).toPrecision(12)));
  const ticker = new Bokeh.FixedTicker({ ticks });
  axis.ticker = ticker; grid.ticker = ticker;
}

// The Nichols chart's grid: where a unity feedback loop around the curve has the same
// closed loop gain (a line for each of M, in dB) or closed loop phase (N, in degrees), for
// one turn of the phase, from -360° to 0°.
const NICHOLS_M = [-40, -20, -12, -6, -3, -1, -0.5, 0, 0.25, 0.5, 1, 3, 6, 12];
const NICHOLS_N = [-1, -2, -5, -10, -20, -30, -60, -90, -120, -150, -180, -210, -240, -270, -300, -330, -340, -350, -355, -358, -359];
const nicholsGrid = (() => {
  // (`phase`: which of the lines, and of the names, are of a closed loop phase.)
  const xs = [], ys = [], labels = [], phase = [];
  for (const M of NICHOLS_M) {
    const m = Math.pow(10, M / 20), x = [], y = [];
    let last = 0, turn = 0, mid = 0;
    // (More of its points at the ends of the turn, where the closed loop is near 1 and the
    // open one far up the chart: the line would have corners there.)
    const steps = 2880, angle = (i) => -TAU * (1 + Math.cos(Math.PI * i / steps)) / 2, nearest = (to) => Math.round(Math.acos(-2 * to / TAU - 1) / Math.PI * steps) - 1;
    for (let i = 1; i < steps; i++) {
      const th = angle(i);
      const re = 1 - m * Math.cos(th), im = -m * Math.sin(th);
      let a = Math.atan2(im, re);
      if (i > 1) turn += Math.round((last - a) / TAU) * TAU;  // (not wrapped along the line)
      last = a; a += turn;
      if (i === steps / 2) mid = (th - a) * DEG + 180;
      x.push((th - a) * DEG); y.push(20 * Math.log10(m / Math.hypot(re, im)));
    }
    xs.push(x.map((v) => v - mid)); ys.push(y); phase.push(false);
    // (Its name where it is easy to find: at a quarter of the turn, 0 dB's higher up, or on top
    // of a closed line.)
    const at = m < 1 ? nearest(-0.75 * TAU) : m === 1 ? nearest(-TAU * 11 / 12) : y.indexOf(Math.max(...y));
    // (The ones between 0 and −3 dB at the other side, apart: there they are not on top of
    // each other.)
    if (M < 0 && M > -3) { const to = nearest(-TAU * (M === -1 ? 0.25 : 0.14)); labels.push({ x: x[to] - mid, y: y[to], text: `${String(M).replace("-", "−")} dB` }); }
    else labels.push({ x: x[at] - mid, y: y[at], text: `${M > 0 ? "+" : ""}${String(M).replace("-", "−")} dB` });
  }
  for (const N of NICHOLS_N) {
    const ph = N / DEG, x = [], y = [];
    // (More of its points where the closed loop's gain is near 1, for the same reason.)
    for (let i = 0; i <= 2000; i++) {
      const t = 2 * i / 2000 - 1, r = Math.exp(18.4 * t * t * t);
      const re = 1 - r * Math.cos(ph), im = -r * Math.sin(ph);
      x.push(N - Math.atan2(im, re) * DEG); y.push(20 * Math.log10(r / Math.hypot(re, im)));
    }
    // (Far down, where the loop's gain is small, it is a line straight down, without end.)
    // Its name: of one near 0° where those fan out, up where the closed loop's gain is 1
    // (the middle of the line), of the others low down, where they are a way apart.
    const near = Math.min(-N, 360 + N) < 20, to = near ? x.length >> 1 : y.findIndex((v) => v >= -30);
    if (to >= 0) labels.push({ x: x[to], y: y[to], text: `${N < -180 ? "+" + (N + 360) : String(N).replace("-", "−")}°`, phase: true });
    x.unshift(x[0]); y.unshift(-1e5);
    xs.push(x); ys.push(y); phase.push(true);
  }
  // The lines were followed finely, to find their bends; drawn, each needs only the points
  // that it is not straight between (to 0.004 of a degree or a dB: a third of a pixel in a
  // view of 5° across). The browser draws every point of them whenever the chart changes.
  for (let k = 0; k < xs.length; k++) {
    const x = xs[k], y = ys[k], keep = new Uint8Array(x.length), todo = [[0, x.length - 1]];
    keep[0] = keep[x.length - 1] = 1;
    while (todo.length) {
      const [a, b] = todo.pop();
      const dx = x[b] - x[a], dy = y[b] - y[a], len = Math.hypot(dx, dy) || 1;
      let far = 0, at = -1;
      for (let i = a + 1; i < b; i++) {
        const d = len > 1e-12 ? Math.abs((x[i] - x[a]) * dy - (y[i] - y[a]) * dx) / len : Math.hypot(x[i] - x[a], y[i] - y[a]);
        if (d > far) { far = d; at = i; }
      }
      if (far > 0.004) { keep[at] = 1; todo.push([a, at], [at, b]); }
    }
    xs[k] = x.filter((_, i) => keep[i]); ys[k] = y.filter((_, i) => keep[i]);
  }
  return { xs, ys, labels, phase };
})();

async function makePlots() {
  Bokeh.set_log_level("warn");
  const dim = { line_color: themeColor("--plot-contour"), line_width: 1 };
  // The Bode plot: gain over phase.
  bode = { name: "bode", el: $("pane-bode"), auto: true, panes: [], fit: fitBode };
  const both = (pane) => { const other = bode.panes[pane === bode.panes[0] ? 1 : 0]; other.set(pane.xr.start, pane.xr.end); };
  bode.panes.push(makePane($("bode-mag"), bode, { logx: true, ylabel: "Magnitude (dB)", moved: both }));
  bode.panes.push(makePane($("bode-phase"), bode, { logx: true, xlabel: "Frequency", ylabel: "Phase (°)", moved: both }));
  rule(bode.panes[0], "width", 0);
  rule(bode.panes[1], "width", -180);
  // The Nyquist plot: the axes, the unit circle and the point -1.
  nyq = { name: "nyq", el: $("pane-nyq"), auto: true, panes: [], fit: fitNyquist };
  const ny = makePane($("nyq"), nyq, { square: true, xlabel: "Real", ylabel: "Imaginary" });
  nyq.panes.push(ny);
  rule(ny, "width", 0); rule(ny, "height", 0);
  const turn = Array.from({ length: 361 }, (_, i) => i / DEG);
  nyq.circle = addLine(ny, { x: turn.map(Math.cos), y: turn.map(Math.sin) }, { ...dim, line_dash: [4, 4] }).line;
  ny.fig.scatter({ value: -1 }, { value: 0 }, { marker: "cross", size: 11, line_color: themeColor("--critical-point"), line_width: 2 });
  // The Nichols chart: its grid, and the points (-180° + a turn, 0 dB).
  nic = { name: "nic", el: $("pane-nic"), auto: true, panes: [], fit: fitNichols, turns: "" };
  const nc = makePane($("nic"), nic, { xlabel: "Phase (°)", ylabel: "Magnitude (dB)" });
  nic.panes.push(nc);
  nic.gridSource = new Bokeh.ColumnDataSource({ data: { xs: [], ys: [], color: [], alpha: [] } });
  nic.grid = nc.fig.multi_line({ field: "xs" }, { field: "ys" }, { source: nic.gridSource, line_width: 1, line_color: { field: "color" }, line_alpha: { field: "alpha" } });
  // (The lines of a gain and those of a phase, each kind in its colour, as their names are;
  // a name is in its line, which is not drawn behind it.)
  nic.colors = { line: [themeColor("--plot-contour-gain"), themeColor("--plot-contour-phase")], alpha: [0.16, 0.2] };
  // (The names of the two kinds apart: BokehJS's text takes one colour for all of it.)
  nic.labelSources = [0, 1].map(() => new Bokeh.ColumnDataSource({ data: { x: [], y: [], text: [] } }));
  nic.labels = nic.labelSources.map((source, kind) => nc.fig.text({ field: "x" }, { field: "y" }, { field: "text" }, {
    source, text_color: nic.colors.line[kind], text_alpha: 0.6, text_font: FONT, text_font_size: "10px", text_align: "center", text_baseline: "middle",
    background_fill_color: themeColor("--page"), padding: 2,
  }));
  // (The margins that a loop should keep, as a box about each of those points: a curve
  // that stays out of it has them.)
  nic.needSource = new Bokeh.ColumnDataSource({ data: { left: [], right: [], bottom: [], top: [] } });
  nic.need = nc.fig.quad({ field: "left" }, { field: "right" }, { field: "bottom" }, { field: "top" }, {
    source: nic.needSource, line_color: themeColor("--plot-need"), line_width: 1.5, fill_color: themeColor("--plot-need"), fill_alpha: 0.1,
  });
  nic.pointSource = new Bokeh.ColumnDataSource({ data: { x: [], y: [] } });
  nc.fig.scatter({ field: "x" }, { field: "y" }, { source: nic.pointSource, marker: "cross", size: 11, line_color: themeColor("--critical-point"), line_width: 2 });
  // The root locus: the axes, of which the imaginary one parts the stable from the unstable.
  rl = { name: "rl", el: $("pane-rl"), auto: true, panes: [], fit: fitLocus };
  const rp = makePane($("rl"), rl, { square: true, xlabel: "Real", ylabel: "Imaginary" });
  rl.panes.push(rp);
  rule(rp, "width", 0); rule(rp, "height", 0);
  groups.push(bode, nyq, nic, rl);
  // The time responses: what comes out over time, for an impulse, a step and a ramp.
  for (const kind of KINDS) {
    const g = { name: kind, el: $("pane-" + kind), auto: true, panes: [], time: kind, fit: () => fitTime(g) };
    const pane = makePane($(kind), g, { xlabel: "Time (s)", ylabel: "Amplitude", from0: true });
    g.panes.push(pane);
    rule(pane, "width", 0);
    // (What goes in, faint: the impulse at 0, the step to 1, or the ramp.)
    g.input = addLine(pane, { x: [], y: [] }, { line_color: themeColor("--plot-input"), line_width: 1.5, line_dash: [6, 5] });
    g.input.line.visible = false;
    groups.push(g);
  }
  for (const g of groups) for (const pane of g.panes) {
    pane.view = await Bokeh.Plotting.show(pane.fig, pane.stage);
    pane.stage.appendChild(pane.over);
    new ResizeObserver(() => { resized(g); }).observe(pane.stage);
    listen(pane);
  }
}

// The lines of the transfer functions, in every plot: made again when Julia sends others.
function makeLines() {
  for (const g of groups) for (const pane of g.panes) {
    if (g === rl) continue;   // (its lines are of one transfer function: makeLocusLines)
    const old = new Set(pane.lines.flatMap((l) => [l.line, l.mirror && l.mirror.line]).concat((pane.marks || []).flatMap((m) => [m.all.line, m.main.line])));
    pane.fig.renderers = pane.fig.renderers.filter((r) => !old.has(r));
    pane.lines = systems.map((sys) => {
      const props = { line_color: sys.color, line_width: sys.width, line_dash: DASHES[sys.style] };
      const l = addLine(pane, { x: [], y: [] }, props);
      // (The Nyquist plot's other half, for negative frequencies: the same line, fainter.)
      if (g === nyq) l.mirror = addLine(pane, { x: [], y: [] }, { ...props, line_alpha: 0.45 });
      return l;
    });
    // The Bode plot's margins, of each: where they are measured, from the line they are
    // measured from to the curve. All of them thin and dotted, the one that counts (the
    // smallest: the one of the panel's table) solid and wider.
    if (g === bode) {
      const mark = (props) => {
        const source = new Bokeh.ColumnDataSource({ data: { x: [], y0: [], y1: [] } });
        const line = pane.fig.segment({ field: "x" }, { field: "y0" }, { field: "x" }, { field: "y1" }, { source, ...props });
        dimmable(line);
        return { source, line };
      };
      pane.marks = systems.map((sys) => ({
        all: mark({ line_color: sys.color, line_width: 1, line_dash: { value: "dotted" } }),
        main: mark({ line_color: sys.color, line_width: 2.5, line_cap: "round" }),
      }));
      bode.marked = "";
    }
  }
  makeLocusLines();
}

// The root locus is of one transfer function, the one chosen in the list (or the first that
// has one): a line for each of its branches, each in a colour of its own, from a pole (a
// cross) to a zero (a ring) of that colour. The two branches from a pair of complex poles
// have one colour, the lower one in dots.
// (The one chosen in the list, else the last that Julia said, else the first that has one.)
const locusSystem = () => systems.find((s) => s.locus && s.label === session.locus) || systems.filter((s) => s.locus && s.wantsLocus).pop() || systems.find((s) => s.locus) || null;
function makeLocusLines() {
  const pane = rl.panes[0], sys = locusSystem();
  const old = new Set((rl.branches || []).map((l) => l.line).concat(rl.marks || []));
  pane.fig.renderers = pane.fig.renderers.filter((r) => !old.has(r));
  rl.sys = sys; rl.branches = []; rl.marks = []; rl.sets = null;
  $("rl-of").textContent = sys ? sys.label : "";
  if (!sys) return;
  const L = sys.locus, cat = (i) => cssColor(themeColor(`--cat-${i % CATS + 1}`));
  // (A branch starts at the pole of its number, if there are as many poles as branches.)
  const colors = new Array(L.n).fill(null), dotted = new Array(L.n).fill(false);
  let next = 0;
  for (let i = 0; i < L.n; i++) {
    if (colors[i]) continue;
    colors[i] = cat(next++);
    const p = L.start && L.poles[i];
    if (!p || p[1] === 0) continue;
    let pair = -1, best = 1e-6 * L.scale;
    for (let j = i + 1; j < L.n; j++) {
      const d = Math.hypot(L.poles[j][0] - p[0], L.poles[j][1] + p[1]);
      if (!colors[j] && d < best) { best = d; pair = j; }
    }
    if (pair < 0) continue;
    colors[pair] = colors[i];
    dotted[p[1] > 0 ? pair : i] = true;
  }
  rl.colors = colors;
  rl.branches = colors.map((color, i) => addLine(pane, { x: [], y: [] }, { line_color: color, line_width: sys.width, line_dash: dotted[i] ? DASHES.dot : [] }));
  const marks = (roots, color, props) => {
    const source = new Bokeh.ColumnDataSource({ data: { x: roots.map((r) => r[0]), y: roots.map((r) => r[1]), color } });
    rl.marks.push(pane.fig.scatter({ field: "x" }, { field: "y" }, { source, line_color: { field: "color" }, line_width: 2, ...props }));
    return source;
  };
  marks(L.poles, L.poles.map((_, i) => (L.start ? colors[i] : sys.color)), { marker: "x", size: 10 });
  rl.zeros = marks(L.zeros, L.zeros.map(() => sys.color), { marker: "circle", size: 9, fill_color: null });
}
// A transfer function into the time responses, or out of them.
function setMargined(sys, on) {
  if (on === sys.wantsMargins) delete session.margins[sys.label]; else session.margins[sys.label] = on;
  saveSession();
  showList();
  invalidate();
}
function setTimed(sys, on) {
  if (on === sys.wantsTime) delete session.time[sys.label]; else session.time[sys.label] = on;
  saveSession();
  showList();
  for (const g of groups) if (g.time && g.auto && laidOut(g)) g.fit();
  invalidate();
}
// Another transfer function for the root locus: all of it in view.
function setLocus(sys) {
  if (!sys.locus) return;
  session.locus = sys.label;
  rl.auto = true;
  saveSession();
  makeLocusLines();
  showList();
  if (laidOut(rl)) rl.fit();
  invalidate();
}

// Fit the view of a plot to its curves again: all of them, as far as they are of interest.
const decade = (v, up) => Math.pow(10, up ? Math.ceil(Math.log10(v) - 1e-9) + 1 : Math.floor(Math.log10(v) + 1e-9) - 1);
function bodeSpan() {
  const shown = shownIn("bode"), f = prefs.hz ? TAU : 1;
  if (!shown.length) return [0.1, 10];
  return [decade(Math.min(...shown.map((s) => s.span[0])) / f, false), decade(Math.max(...shown.map((s) => s.span[1])) / f, true)];
}
const padded = (lo, hi, least, by = 0.07) => {
  if (!(lo <= hi)) { lo = -least / 2; hi = least / 2; }
  if (hi - lo < least) { const m = (lo + hi) / 2; lo = m - least / 2; hi = m + least / 2; }
  const pad = (hi - lo) * by;
  return [lo - pad, hi + pad];
};
// (A delay turns the phase without end: only so many turns of it, from its highest, are fitted.)
const TURNS = 3;
function fitBode() {
  const [x0, x1] = bodeSpan(), f = prefs.hz ? TAU : 1;
  let m0 = Infinity, m1 = -Infinity, p0 = Infinity, p1 = -Infinity;
  for (const sys of shownIn("bode")) {
    const us = grid(x0 * f, x1 * f, 600, sys.crit);
    for (let i = 0; i < us.length; i++) {
      sys.at(Math.exp(us[i]));
      const m = LM * DB, p = PH * DEG;
      if (Number.isFinite(m)) { m0 = Math.min(m0, Math.max(m, -400)); m1 = Math.max(m1, Math.min(m, 400)); }
      if (Number.isFinite(p)) { p0 = Math.min(p0, p); p1 = Math.max(p1, p); }
    }
  }
  p0 = Math.max(p0, p1 - TURNS * 360);
  if (p0 <= p1) { p0 = Math.floor((p0 + 1e-6) / 45) * 45; p1 = Math.ceil((p1 - 1e-6) / 45) * 45; }
  bode.panes[0].set(x0, x1, ...padded(m0, m1, 20));
  bode.panes[1].set(x0, x1, ...padded(p0, p1, 90));
}
// (The same scale along both axes, for the frame that the plot has now: the smaller of the
// two is made longer about its middle.)
function squared(pane, x0, x1, y0, y1) {
  const fr = pane.frame();
  if (!fr) return [x0, x1, y0, y1];
  const sx = (x1 - x0) / fr.width, sy = (y1 - y0) / fr.height;
  if (sx > sy) { const m = (y0 + y1) / 2, h = sx * fr.height / 2; return [x0, x1, m - h, m + h]; }
  const m = (x0 + x1) / 2, h = sy * fr.width / 2;
  return [m - h, m + h, y0, y1];
}
function fitNyquist() {
  // The point -1 and the origin always show. A curve that goes off without end (a pole on
  // the imaginary axis) counts only as far as a few units from the origin.
  let x0 = -1, x1 = 0, y0 = 0, y1 = 0;
  for (const sys of shownIn("nyq")) {
    const us = grid(sys.span[0] / 1e3, sys.span[1] * 1e3, 2000, sys.crit), most = sys.unbounded ? Math.log(3) : 600;
    for (let i = 0; i < us.length; i++) {
      sys.at(Math.exp(us[i]));
      if (!(LM <= most) || !Number.isFinite(PH)) continue;
      const r = Math.exp(LM), x = r * Math.cos(PH), y = r * Math.sin(PH);
      x0 = Math.min(x0, x); x1 = Math.max(x1, x); y0 = Math.min(y0, y, prefs.mirror ? -y : y); y1 = Math.max(y1, y, prefs.mirror ? -y : y);
    }
  }
  const pane = nyq.panes[0];
  pane.set(...squared(pane, ...padded(x0, x1, 0.5, 0.1), ...padded(y0, y1, 0.5, 0.1)));
}
function fitNichols() {
  let x0 = Infinity, x1 = -Infinity, y0 = Infinity, y1 = -Infinity;
  const found = [];
  for (const sys of shownIn("nic")) {
    const us = grid(decade(sys.span[0], false), decade(sys.span[1], true), 1200, sys.crit);
    for (let i = 0; i < us.length; i++) {
      sys.at(Math.exp(us[i]));
      const x = PH * DEG, y = LM * DB;
      if (!Number.isFinite(y) || !Number.isFinite(x)) continue;
      found.push(x, y);
      x1 = Math.max(x1, x);
    }
  }
  // (Of a phase that a delay turns on and on, the first turns from its highest count.)
  for (let i = 0; i < found.length; i += 2) {
    if (found[i] < x1 - (TURNS - 1) * 360) continue;
    x0 = Math.min(x0, found[i]); y0 = Math.min(y0, Math.max(found[i + 1], -400)); y1 = Math.max(y1, Math.min(found[i + 1], 400));
  }
  if (!(x0 <= x1)) { x0 = -270; x1 = -90; y0 = -40; y1 = 40; }
  nic.panes[0].set(...padded(x0, x1, 90), ...padded(y0, y1, 20));
}
// A time response: from the start to where the slowest of them has done what it does.
function fitTime(g) {
  const those = systems.filter(inTime);
  let end = 0, y0 = 0, y1 = 0;
  for (const sys of those) end = Math.max(end, horizonOf(sys.time, g.time));
  if (!(end > 0)) end = 10;
  // (Or as long as its settings say.)
  g.found = end;
  if (session.span[g.name] > 0) end = session.span[g.name];
  showSettings(g);
  for (const sys of those) {
    const pts = timePoints(sys.time, g.time, 0, end, 500);
    for (const v of pts.y) if (Number.isFinite(v)) { y0 = Math.min(y0, v); y1 = Math.max(y1, v); }
  }
  // (With what goes in, if that shows: the step's 1, the ramp as far as the time goes.)
  if (those.length && prefs.input[g.time] !== false) y1 = Math.max(y1, g.time === "step" ? 1 : g.time === "ramp" ? end : 0);
  g.panes[0].set(0, end, ...padded(y0, y1, 1e-9 + 1e-3 * Math.max(Math.abs(y0), Math.abs(y1), 1e-300), 0.08));
}
// The root locus: the poles and zeros show, and of the branches what is not far beyond them.
function fitLocus() {
  let x0 = 0, x1 = 0, y0 = 0, y1 = 0, far = 0, any = false;
  const take = (x, y) => { x0 = Math.min(x0, x); x1 = Math.max(x1, x); y0 = Math.min(y0, y); y1 = Math.max(y1, y); };
  for (const sys of rl.sys ? [rl.sys] : []) {
    const L = sys.locus;
    any = true;
    const reach = 1.6 * L.scale;
    far = Math.max(far, L.scale);
    for (const [x, y] of L.poles.concat(L.zeros)) take(x, y);
    let prev = null;
    for (let i = 0; i <= 120; i++) {
      const r = solveLocus(L, L.kmin * Math.pow(L.kmax / L.kmin, i / 120), prev);
      if (!r) continue;
      prev = r;
      for (let j = 0; j < L.n; j++) if (Math.hypot(r.re[j], r.im[j]) <= reach) take(r.re[j], r.im[j]);
    }
  }
  if (!any) { x0 = -2; x1 = 1; y0 = -1.5; y1 = 1.5; far = 1; }
  const pane = rl.panes[0];
  pane.set(...squared(pane, ...padded(x0, x1, far, 0.1), ...padded(y0, y1, far, 0.1)));
}
const laidOut = (g) => g.panes.every((p) => p.frame());
function fit(g, byUser) {
  if (byUser) { g.auto = true; saveSession(); }
  if (laidOut(g)) g.fit();
  invalidate();
}
const fitAll = () => { for (const g of groups) fit(g, true); };

// A plot has another size: one that is fitted is fitted again. (The Nyquist plot and the
// root locus are fitted with one scale along both axes; after that, the view is the user's,
// who can zoom one axis without the other.)
function resized(g) {
  if (!laidOut(g)) return;
  // (Only those two are fitted to their shape: the others have the same view at any size,
  // unless they show something else than when they were fitted last.)
  const of = `${version}|${prefs.hz}|${systems.map((sys) => +isShown(sys) + 2 * inTime(sys)).join("")}|${session.span[g.name] || 0}`;
  if (g.auto && (g === nyq || g === rl || g.fittedOf !== of)) { g.fittedOf = of; g.fit(); }
  invalidate();
}

// The frame of a plot gets another size without its stage doing so, when the numbers at
// its axis get longer or shorter: looked for once the browser has laid the plot out again.
let settling = false;
function settle() {
  if (settling) return;
  settling = true;
  requestAnimationFrame(() => {
    settling = false;
    for (const g of groups) {
      if (!laidOut(g)) continue;
      const size = g.panes.map((p) => `${p.frame().width}x${p.frame().height}`).join();
      if (size !== g.size) { g.size = size; resized(g); }
    }
  });
}

// The points of a plot's curves are worked out for a view and half of it again on every
// side, so they do for the views near it too: while the plot is panned, zoomed a little or
// given another size, nothing is worked out and nothing handed to BokehJS, which only draws
// again (that is what keeps it smooth: new points for every curve cost more than a frame
// has). They are worked out again once the view has gone too far from the one they are
// for, and, to be exact for the view that is left, when the mouse is let go and it rests.
let version = 0;       // of the transfer functions: another one with each that are read
let mouseDown = false, resting = 0;
function rest() {
  clearTimeout(resting);
  resting = setTimeout(() => {
    if (mouseDown) return;
    let some = false;
    for (const g of groups) if (g.rough) { g.drawn = null; some = true; }
    if (some) invalidate();
  }, 140);
}
window.addEventListener("pointerdown", () => { mouseDown = true; }, true);
for (const type of ["pointerup", "pointercancel", "blur"]) window.addEventListener(type, () => { mouseDown = false; rest(); }, true);
// Whether the points that `g` has drawn still do, for what it shows (`content`) and its
// view (`both`: of both axes, not only of x). If not, they are noted as drawn for this one.
function kept(g, content, both) {
  const pane = g.panes[0], f = pane.frame(), log = pane.logx;
  const x0 = log ? Math.log(pane.xr.start) : pane.xr.start, x1 = log ? Math.log(pane.xr.end) : pane.xr.end;
  const now = { content, x0, x1, y0: pane.yr.start, y1: pane.yr.end, w: f.width, h: f.height }, d = g.drawn;
  const near = (a0, a1, b0, b1, size, sized) => {
    const span = b1 - b0, scale = (size / (a1 - a0)) / (sized / span);
    // (Zoomed in up to four times, while it goes on: exact again when it rests.)
    return scale > 0.5 && scale < 4 && a0 >= b0 - 0.45 * span && a1 <= b1 + 0.45 * span;
  };
  // (While a gap between plots is dragged, they always do: the plots only get another size,
  // and are exact again when it is let go.)
  if (d && d.content === content && (held || (near(x0, x1, d.x0, d.x1, now.w, d.w) && (!both || near(now.y0, now.y1, d.y0, d.y1, now.h, d.h))))) {
    g.rough = x0 !== d.x0 || x1 !== d.x1 || now.w !== d.w || (both && (now.y0 !== d.y0 || now.y1 !== d.y1 || now.h !== d.h));
    if (g.rough) rest();
    return true;
  }
  g.drawn = now; g.rough = false;
  return false;
}

// Whether a curve shows, and how faint: told to BokehJS only when it is another than before
// (told again, it goes through all the curve's points again, the same or not).
function look(l, on, dim) {
  if (l.on !== on) { l.on = on; l.line.visible = on; }
  if (l.dim !== dim) { l.dim = dim; l.line.muted = dim; }
}

// Draw the curves for the views as they are now.
function draw() {
  const f = prefs.hz ? TAU : 1;
  const alpha = (sys) => !!lit && lit !== sys;   // (whether it is dim: another one stands out)
  const shows = `${version}|${prefs.hz}|${prefs.mirror}|${systems.map((sys) => (isShown(sys) ? partsOf(sys).join("") + +inMargins(sys) : "-")).join("|")}`;
  if (laidOut(bode)) {
    const [mag, phase] = bode.panes, width = mag.frame().width, same = kept(bode, shows, false);
    systems.forEach((sys, i) => {
      const on = inPlot(sys, "bode");
      for (const pane of bode.panes) { look(pane.lines[i], on, alpha(sys)); }
      if (!on || same) return;
      const pts = bodePoints(sys, mag.xr.start, mag.xr.end, width, f);
      mag.lines[i].source.data = { x: pts.x, y: pts.m };
      phase.lines[i].source.data = { x: pts.x, y: pts.p };
    });
    // (The margins are where they are whatever the view: told again only for other ones.)
    const marked = `${version}|${prefs.hz}`, again = bode.marked !== marked;
    bode.marked = marked;
    systems.forEach((sys, i) => {
      const on = inPlot(sys, "bode") && prefs.margins !== false && !!sys.margins && inMargins(sys);
      [[mag, "gm"], [phase, "pm"]].forEach(([pane, which]) => {
        const m = pane.marks[i];
        look(m.all, on, alpha(sys)); look(m.main, on, alpha(sys));
        if (!again || !sys.margins) return;
        const data = (every) => { const list = every.filter((c) => c.w > 0 && Number.isFinite(c.w)); return { x: list.map((c) => c.w / f), y0: list.map((c) => c.ref), y1: list.map((c) => c.at) }; };
        m.all.source.data = data(sys.margins.all ? sys.margins.all[which] : []);
        m.main.source.data = data(sys.margins[which] && sys.margins[which].ref !== undefined ? [sys.margins[which]] : []);
      });
    });
    degreeTicks(phase, phase.yaxis, phase.ygrid, phase.yr.start, phase.yr.end, "y");
  }
  for (const g of [nyq, nic]) {
    if (!laidOut(g)) continue;
    const pane = g.panes[0], same = kept(g, shows, true);
    systems.forEach((sys, i) => {
      const on = inPlot(sys, g.name), l = pane.lines[i];
      look(l, on, alpha(sys));
      if (l.mirror) look(l.mirror, on && prefs.mirror, alpha(sys));
      if (!on) { l.points = null; return; }
      if (same) return;
      const pts = l.points = curvePoints(sys, g === nyq, pane, g === nyq && prefs.mirror);
      l.source.data = { x: pts.x, y: pts.y };
      if (l.mirror && prefs.mirror) l.mirror.source.data = { x: pts.x, y: pts.y.map((v) => -v) };
    });
  }
  if (laidOut(rl)) {
    const pane = rl.panes[0];
    if (rl.sys && !kept(rl, `${version}|${rl.sys.label}`, true)) {
      const L = rl.sys.locus, s = rl.sets = locusPoints(L, pane);
      rl.branches.forEach((l, j) => { l.source.data = { x: s.xs[j], y: s.ys[j] }; });
      // (A zero has the colour of the branch that ends nearest to it.)
      const end = (s.count - 1) * s.n, taken = new Set(), color = L.zeros.map(() => rl.sys.color);
      L.zeros.forEach((z, q) => {
        let best = -1, bd = Infinity;
        for (let j = 0; j < s.n && s.count; j++) {
          const d = Math.hypot(s.re[end + j] - z[0], s.im[end + j] - z[1]);
          if (!taken.has(j) && d < bd) { bd = d; best = j; }
        }
        if (best >= 0) { taken.add(best); color[q] = rl.colors[best]; }
      });
      if (color.join() !== rl.zeros.data.color.join()) rl.zeros.data = { ...rl.zeros.data, color };
    }
  }
  for (const g of groups) {
    if (!g.time) continue;
    g.el.querySelector(".hint").hidden = systems.some(inTime);
    if (!laidOut(g)) continue;
    const pane = g.panes[0], width = pane.frame().width, same = kept(g, `${version}|${systems.map((sys) => +inTime(sys)).join("")}`, false);
    systems.forEach((sys, i) => {
      const on = inTime(sys), l = pane.lines[i];
      look(l, on, alpha(sys));
      if (!on) { l.points = null; return; }
      if (same) return;
      // (Two to a pixel, and half a view more at each side, for a pan.)
      const span = pane.xr.end - pane.xr.start, pts = l.points = timePoints(sys.time, g.time, pane.xr.start - span / 2, pane.xr.end + span / 2, 4 * Math.ceil(width));
      l.source.data = { x: pts.t, y: pts.y };
    });
    const input = g.input, on = prefs.input[g.time] !== false && systems.some(inTime);
    if (input.line.visible !== on) input.line.visible = on;
    // (Drawn to beyond the view, each time that has become another.)
    const of = `${pane.xr.end}|${pane.yr.end}`;
    if (on && input.of !== of) {
      input.of = of;
      const far = 3 * pane.xr.end, high = 3 * Math.max(pane.yr.end, 1);
      input.source.data = g.time === "imp" ? { x: [0, 0], y: [0, high] } : g.time === "step" ? { x: [0, 0, far], y: [0, 1, 1] } : { x: [0, far], y: [0, far] };
    }
  }
  if (laidOut(nic)) {
    const pane = nic.panes[0];
    degreeTicks(pane, pane.xaxis, pane.xgrid, pane.xr.start, pane.xr.end, "x");
    // The grid, for each turn of the phase that shows (not for so many that it is all lines).
    const first = Math.floor(pane.xr.start / 360) + 1, last = Math.ceil(pane.xr.end / 360);
    const some = prefs.grid && last - first < 4, need = prefs.need, turns = `${first}:${last}:${some}:${need.show}:${need.gm}:${need.pm}`;
    if (nic.need.visible !== need.show) nic.need.visible = need.show;
    if (nic.grid.visible !== some) nic.grid.visible = some;
    // (The chart's grid is in the place of the plot's own, not over it.)
    for (const own of [pane.xgrid, pane.ygrid]) if (own.visible !== !some) own.visible = !some;
    for (const names of nic.labels) if (names.visible !== (some && last - first < 3)) names.visible = some && last - first < 3;
    if (turns !== nic.turns) {
      nic.turns = turns;
      const xs = [], ys = [], px = [], color = [], alpha = [], names = [0, 1].map(() => ({ x: [], y: [], text: [] }));
      for (let k = first; k <= last && some; k++) {
        for (let i = 0; i < nicholsGrid.xs.length; i++) {
          xs.push(nicholsGrid.xs[i].map((v) => v + 360 * k)); ys.push(nicholsGrid.ys[i]);
          color.push(nic.colors.line[+nicholsGrid.phase[i]]); alpha.push(nic.colors.alpha[+nicholsGrid.phase[i]]);
        }
        for (const l of nicholsGrid.labels) { const to = names[+!!l.phase]; to.x.push(l.x + 360 * k); to.y.push(l.y); to.text.push(l.text); }
      }
      for (let k = first - 1; k <= last + 1 && last - first < 40; k++) px.push(-180 + 360 * k);
      nic.needSource.data = { left: px.map((x) => x - need.pm), right: px.map((x) => x + need.pm), bottom: px.map(() => -need.gm), top: px.map(() => need.gm) };
      nic.gridSource.data = { xs, ys, color, alpha };
      nic.labelSources.forEach((source, kind) => { source.data = names[kind]; });
      nic.pointSource.data = { x: px, y: px.map(() => 0) };
    }
  }
  settle();
  if (nyq.circle.visible !== prefs.circle) nyq.circle.visible = prefs.circle;
  const hz = prefs.hz ? "Frequency (Hz)" : "Frequency (rad/s)";
  if (bode.panes[1].xaxis.axis_label !== hz) bode.panes[1].xaxis.axis_label = hz;
  pointed();
}

// ---- What is pointed at ---------------------------------------------------------------
// Over the Bode plot: the frequency under the mouse, with every curve's value there. Over the
// other two: the nearest point of a curve, with its frequency. Shown in #tip, by the mouse,
// with marks on the curves (drawn by the page, over the plot).

let pointer = null;  // { pane, x, y } in the stage, and clientX, clientY

function listen(pane) {
  const stage = pane.stage;
  stage.addEventListener("pointermove", (e) => {
    const r = stage.getBoundingClientRect();
    pointer = e.buttons ? null : { pane, x: e.clientX - r.left, y: e.clientY - r.top, cx: e.clientX, cy: e.clientY };
    pointed();
  });
  // (The curve that was pointed at when the button went down: the one that a menu is of.)
  let picked = null;
  stage.addEventListener("pointerdown", () => { picked = litBy === "plot" ? lit : null; pointer = null; pointed(); });
  stage.addEventListener("pointerleave", () => { if (pointer && pointer.pane === pane) { pointer = null; pointed(); } });
  stage.addEventListener("dblclick", () => fit(pane.group, true));
  // (Before BokehJS gets it, which keeps it to itself.)
  stage.addEventListener("contextmenu", (e) => {
    e.preventDefault(); e.stopPropagation();
    const g = pane.group, one = !!prefs.split.plot, parted = PARTS.includes(g.name);
    ui.openMenu(e.clientX, e.clientY, [
      // (The same as the list's eye, held, sets: which plots a transfer function shows in.)
      ...(parted && picked && inPlot(picked, g.name) ? [{ label: `Hide ${picked.label} in This Plot`, icon: EYE_OFF_ICON, run: ((sys) => () => setPart(sys, g.name, false))(picked) }] : []),
      { label: "Fit This Plot", icon: FIT_ICON, run: () => fit(g, true) },
      { label: "Fit All Plots (F)", icon: FIT_ICON, run: fitAll },
      ...(one ? [] : [
        { label: "Show Only This Plot", icon: ONLY_ICON, run: () => setLayout(g.name) },
        { label: "Hide This Plot", icon: X_ICON, run: () => setSplit(without(prefs.split, g.name)) },
      ]),
      { label: "Default Plots (1)", icon: PLOTS_ICON, run: () => setLayout("default") },
    ]);
  }, true);
}

function clearMarks() {
  for (const g of groups) for (const p of g.panes) p.over.textContent = "";
  tip.unmark();
}
// A dot on a curve, at a point of the data (if that is in the plot's view, and the plot shows).
// With `value`, the plot is not the one pointed at: a small tip by the dot says the value.
function mark(pane, x, y, sys, value) {
  const fr = pane.frame(), color = sys.color;
  if (!fr) return;
  const px = pane.sx(x), py = pane.sy(y);
  if (!(px >= fr.left && px <= fr.left + fr.width && py >= fr.top && py <= fr.top + fr.height)) return;
  // (Rows: all that the plot's own tip would say of the point, under the name.)
  if (value) { const r = pane.stage.getBoundingClientRect(), whole = Array.isArray(value); tip.mark(r.left + px, r.top + py, whole ? value : [[named(sys), value]], whole ? named(sys) : null); }
  const c = document.createElementNS(SVG, "circle");
  c.setAttribute("cx", px); c.setAttribute("cy", py); c.setAttribute("r", 4.5); c.setAttribute("fill", color);
  pane.over.appendChild(c);
}
// The line of a frequency (as the axis has it) across both parts of the Bode plot.
function frequencyLine(x) {
  for (const pane of bode.panes) {
    const f = pane.frame();
    if (!f) return;
    const px = pane.sx(x);
    if (!(px >= f.left && px <= f.left + f.width)) continue;
    const line = document.createElementNS(SVG, "line");
    line.setAttribute("x1", px); line.setAttribute("x2", px); line.setAttribute("y1", f.top); line.setAttribute("y2", f.top + f.height);
    pane.over.appendChild(line);
  }
}
// The dots of `sys` at the frequency w (rad/s) in the plots `where`, with its values there
// by those of the plots that are not `from`, the one pointed at; `sign` -1 for the Nyquist
// plot's other half, the negative frequencies.
function markAt(sys, w, where, from, sign = 1) {
  sys.at(w);
  if (!Number.isFinite(PH)) return;
  const lm = LM, ph = PH, r = Math.exp(lm), re = r * Math.cos(ph), im = sign * r * Math.sin(ph);
  // (By each dot of another plot, what that plot's own tip says of the point.)
  const says = (g) => (g === from ? null : pointRows(sys, w, sign, g === nyq)), x = w / (prefs.hz ? TAU : 1);
  if (where.includes(nyq) && inPlot(sys, "nyq")) mark(nyq.panes[0], re, im, sys, says(nyq));
  if (where.includes(nic) && inPlot(sys, "nic")) mark(nic.panes[0], ph * DEG, lm * DB, sys, says(nic));
  if (where.includes(bode) && inPlot(sys, "bode")) {
    const rows = says(bode);
    mark(bode.panes[0], x, lm * DB, sys, rows);
    mark(bode.panes[1], x, ph * DEG, sys, rows);
  }
}
// What a tip says of a transfer function at a frequency: in the Nyquist plot also where the
// point is, and how often the curve has gone around −1 by then, and does in all.
function pointRows(sys, w, sign, nyquist) {
  sys.at(w);
  const lm = LM, ph = PH, r = Math.exp(lm), rows = [["Frequency", frequency(w, sign)]];
  if (nyquist) rows.push(["Real", num(r * Math.cos(ph))], ["Imaginary", num(sign * r * Math.sin(ph))]);
  rows.push(["Magnitude", `${num(lm * DB)} dB`], ["Phase", `${num(sign * ph * DEG)}°`]);
  if (nyquist) {
    const turns = (n, digits) => (n == null || !Number.isFinite(n) ? "–" : Math.abs(n) < 0.005 ? "0" : `${Math.abs(n).toFixed(digits)} ${n > 0 ? "clockwise" : "counterclockwise"}`);
    // The curve is gone along from the frequency −∞, through 0, to ∞. What is left of it
    // after the point at a frequency w goes around −1 as much as the part before −w did.
    const left = around(sys, w);
    rows.push(["Current encirclements of −1", turns(left == null ? null : sign < 0 ? left : sys.around == null ? null : sys.around - left, 2)],
      ["Total encirclements of −1", turns(sys.around, 0)]);
  }
  return rows;
}
// How often the Nyquist curve of `sys` goes around −1, clockwise, from the frequency w on
// (to ∞): from the angle of 1 + L along it, which is followed finely enough once, and read
// between after that. null if it does not come to rest.
function around(sys, w) {
  const arg = (u) => { sys.at(Math.exp(u)); const r = Math.exp(LM); return Math.atan2(r * Math.sin(PH), 1 + r * Math.cos(PH)); };
  const wrap = (d) => d - TAU * Math.round(d / TAU);
  let count = 0;
  const along = (ua, a, ub, b, depth) => {
    const d = wrap(b - a);
    if (Math.abs(d) > 0.3 && depth < 40 && count++ < 400000) { const um = (ua + ub) / 2, m = arg(um); return along(ua, a, um, m, depth + 1) + along(um, m, ub, b, depth + 1); }
    return d;
  };
  if (sys.winding === undefined) {
    sys.winding = null;
    const us = grid(sys.span[0] * Math.exp(-18), sys.span[1] * Math.exp(12), 3000, sys.crit), angles = new Float64Array(us.length), sum = new Float64Array(us.length);
    for (let i = 0; i < us.length; i++) {
      angles[i] = arg(us[i]);
      if (i) sum[i] = sum[i - 1] + along(us[i - 1], angles[i - 1], us[i], angles[i], 0);
    }
    sys.at(Math.exp(us[us.length - 1]));
    if (LM < -0.05 && sum.every(Number.isFinite)) sys.winding = { us, angles, sum };
  }
  const W = sys.winding;
  if (!W) return null;
  const u = clamp(Math.log(w), W.us[0], W.us[W.us.length - 1]);
  let lo = 0, hi = W.us.length - 1;
  while (hi - lo > 1) { const mid = (lo + hi) >> 1; if (W.us[mid] <= u) lo = mid; else hi = mid; }
  const here = W.sum[lo] + along(W.us[lo], W.angles[lo], u, arg(u), 0);
  // (Counterclockwise is the way that an angle grows.)
  return -(W.sum[W.sum.length - 1] - here) / TAU;
}

// The frequency `w` (rad/s), in the unit that the page shows, with the other one after it.
// (In the unit that the Bode plot's axis has: rad/s, or Hz if the View menu says so.)
const frequency = (w, sign = 1) => (prefs.hz ? `${num(sign * w / TAU)} Hz` : `${num(sign * w)} rad/s`);
const named = (sys) => { const s = el("span", "tag"); s.append(keyDot(sys.color), sys.label); return s; };
const nothingPointed = () => { tip.hide("plot"); if (litBy === "plot") light(null); };

// With Sync on, what is pointed at in one plot shows in the others too: the frequency under
// the mouse in the Bode plot is a dot on every curve of the other two, and the point of a
// curve there is a dot on that curve in the other plots, on the line of its frequency.
function pointed() {
  clearMarks();
  const at = pointer, fr = at && at.pane.frame();
  if (!fr || !ui.menusClosed() || at.x < fr.left || at.x > fr.left + fr.width || at.y < fr.top || at.y > fr.top + fr.height) {
    nothingPointed();
    return;
  }
  const shown = shownSystems(), others = prefs.sync ? groups : [at.pane.group];
  if (at.pane.group.time) {
    // A time: what each response is then, also in the other time responses that show.
    if (litBy === "plot") light(null);
    const t = at.pane.dx(at.x), rows = [];
    for (const g of prefs.sync ? groups.filter((o) => o.time) : [at.pane.group]) {
      const pane = g.panes[0], f = pane.frame();
      if (!f) continue;
      if (g === at.pane.group) {
        const line = document.createElementNS(SVG, "line");
        line.setAttribute("x1", at.x); line.setAttribute("x2", at.x); line.setAttribute("y1", f.top); line.setAttribute("y2", f.top + f.height);
        pane.over.appendChild(line);
      }
      systems.forEach((sys, i) => {
        const pts = pane.lines[i] && pane.lines[i].points;
        if (!pts || !inTime(sys)) return;
        // (Read between the two points of the line around it.)
        let lo = 0, hi = pts.t.length - 1;
        if (!(t >= pts.t[lo] && t <= pts.t[hi])) return;
        while (hi - lo > 1) { const mid = (lo + hi) >> 1; if (pts.t[mid] <= t) lo = mid; else hi = mid; }
        const v = pts.y[lo] + (pts.y[hi] - pts.y[lo]) * (pts.t[hi] > pts.t[lo] ? (t - pts.t[lo]) / (pts.t[hi] - pts.t[lo]) : 0);
        if (!Number.isFinite(v)) return;
        if (g === at.pane.group) rows.push([named(sys), num(v)]);
        mark(pane, t, v, sys, g === at.pane.group ? null : num(v));
      });
    }
    if (rows.length) tip.at(at.cx, at.cy, "plot", `${num(t)} s`, rows); else tip.hide("plot");
    return;
  }
  if (at.pane.group === bode) {
    // At the frequency under the mouse, the curve that is nearest to it (up or down, in the
    // part that the mouse is in): it stands out, and the tips are of it alone.
    const x = at.pane.dx(at.x), w = x * (prefs.hz ? TAU : 1), phase = at.pane === bode.panes[1];
    let best = null;
    for (const sys of shownIn("bode")) {
      sys.at(w);
      const d = Math.abs(at.pane.sy(phase ? PH * DEG : LM * DB) - at.y);
      if (Number.isFinite(d) && (!best || d < best.d)) best = { d, sys };
    }
    if (!best) { nothingPointed(); return; }
    frequencyLine(x);
    light(best.sys, "plot");
    tip.at(at.cx, at.cy, "plot", named(best.sys), pointRows(best.sys, w, 1, false));
    markAt(best.sys, w, others, bode);
    return;
  }
  if (at.pane.group === rl) { pointedLocus(at); return; }
  // The nearest point of a curve, within reach of the mouse.
  const pane = at.pane, nyquist = pane.group === nyq;
  let best = null;
  // (Where a point of the data is on the screen, worked out here once: these plots' axes
  // are plain ones, and there are thousands of points to go through at each move.)
  const box = pane.frame(), x0 = pane.xr.start, y1 = pane.yr.end;
  const ax = box.width / (pane.xr.end - x0), ay = box.height / (y1 - pane.yr.start), fx = box.left, fy = box.top;
  systems.forEach((sys, i) => {
    const pts = inPlot(sys, pane.group.name) && pane.lines[i].points;
    if (!pts) return;
    for (const sign of nyquist && prefs.mirror ? [1, -1] : [1]) {
      let xa = 0, ya = 0, was = false;
      for (let j = 0; j < pts.u.length; j++) {
        const ok = pts.x[j] === pts.x[j], xb = ok ? fx + (pts.x[j] - x0) * ax : 0, yb = ok ? fy + (y1 - sign * pts.y[j]) * ay : 0;
        if (ok && was) {
          const dx = xb - xa, dy = yb - ya, len2 = dx * dx + dy * dy;
          const t = len2 > 1e-12 ? clamp(((at.x - xa) * dx + (at.y - ya) * dy) / len2, 0, 1) : 0;
          const d = Math.hypot(at.x - xa - t * dx, at.y - ya - t * dy);
          if (!best || d < best.d) best = { d, sys, sign, u: pts.u[j - 1] + t * (pts.u[j] - pts.u[j - 1]) };
        }
        xa = xb; ya = yb; was = ok;
      }
    }
  });
  if (!best || best.d > 28) { nothingPointed(); return; }
  const w = Math.exp(best.u), sys = best.sys;
  if (prefs.sync) frequencyLine(w / (prefs.hz ? TAU : 1));
  sys.at(w);
  const r = Math.exp(LM), re = r * Math.cos(PH), im = best.sign * r * Math.sin(PH);
  light(sys, "plot");
  tip.at(at.cx, at.cy, "plot", named(sys), pointRows(sys, w, best.sign, nyquist));
  markAt(sys, w, others, pane.group, best.sign);
}

// Over the root locus: the nearest point of a branch, with the gain that puts a pole of the
// closed loop there, and a dot on every branch where its pole is at that gain.
function pointedLocus(at) {
  const pane = at.pane;
  let best = null;
  for (const sys of rl.sys ? [rl.sys] : []) {
    const s = rl.sets;
    if (!s) continue;
    for (let j = 0; j < s.n; j++) {
      let xa = 0, ya = 0;
      for (let q = 0; q < s.count; q++) {
        const xb = pane.sx(s.re[q * s.n + j]), yb = pane.sy(s.im[q * s.n + j]);
        if (q && !s.gap[q]) {
          const dx = xb - xa, dy = yb - ya, len2 = dx * dx + dy * dy;
          const t = len2 > 1e-12 ? clamp(((at.x - xa) * dx + (at.y - ya) * dy) / len2, 0, 1) : 0;
          const d = Math.hypot(at.x - xa - t * dx, at.y - ya - t * dy);
          if (!(best && d >= best.d)) best = { d, sys, s, q, t, j };
        }
        xa = xb; ya = yb;
      }
    }
  }
  if (!best || !(best.d <= 28)) { nothingPointed(); return; }
  const { sys, s, q, t, j } = best, a = (q - 1) * s.n, b = q * s.n;
  const k = s.k[q - 1] > 0 ? s.k[q - 1] * Math.pow(s.k[q] / s.k[q - 1], t) : s.k[q] * t;
  let re = 0, im = 0;
  for (let i = 0; i < s.n; i++) {
    const x = s.re[a + i] + t * (s.re[b + i] - s.re[a + i]), y = s.im[a + i] + t * (s.im[b + i] - s.im[a + i]);
    if (i === j) { re = x; im = y; }
    mark(pane, x, y, { color: rl.colors[i] });
  }
  if (litBy === "plot") light(null);
  const size = Math.hypot(re, im);
  tip.at(at.cx, at.cy, "plot", named({ color: rl.colors[j], label: sys.label }), [
    ["Gain", num(k)], ["Pole", `${num(re)} ${im < 0 ? "−" : "+"} ${num(Math.abs(im))}j`],
    ["Damping", size > 0 ? num(-re / size) : "–"], ["Frequency", frequency(size)],
  ]);
}

// What a transfer function is, for people: typeset, from the TeX that Julia sent, once the
// MathJax that comes with BokehJS is there (it is loaded when the page is up, as nothing
// needs it before); else, or of one without TeX, as Julia prints it, without the lines
// that say what kind of thing it is.
let mathjax = null;
function loadMathjax() {
  const script = document.createElement("script");
  script.src = "vendor/bokeh-mathjax-3.9.1.min.js";
  script.onload = () => { try { mathjax = Bokeh.require("models/text/mathjax"); } catch (e) {} };
  document.head.append(script);
}
// A rational transfer function as its factors, in TeX: the gain, then over each other a
// factor for each zero and each pole, (s + a) for a real one, s for one at 0 and a quadratic
// for a pair of complex ones, those that are alike as one with a power; then its delay.
function factored(sys) {
  const R = sys.rational;
  if (!R) return "";
  const n = (v) => {
    if (v === 0) return "0";
    const a = Math.abs(v), [m, e] = a >= 1e5 || a < 1e-3 ? a.toExponential(3).split("e") : [String(Number(a.toPrecision(4))), "0"];
    return (v < 0 ? "-" : "") + (e === "0" ? m : `${Number(m)} \\times 10^{${Number(e)}}`);
  };
  const plus = (v) => (v < 0 ? ` - ${n(-v)}` : ` + ${n(v)}`);
  const side = (roots) => {
    const parts = new Map();   // (a factor, and how many of it)
    const add = (key, size) => { const p = parts.get(key); if (p) p.count++; else parts.set(key, { count: 1, size }); };
    for (const [a, b] of roots) {
      const far = Math.hypot(a, b);
      if (far === 0) add("s", -1);
      else if (Math.abs(b) <= 1e-9 * far) add(`(s${plus(-a)})`, far);
      else if (b > 0) add(`(s^{2}${Number((2 * a).toPrecision(4)) === 0 ? "" : plus(-2 * a) + "s"}${plus(far * far)})`, far);
    }
    return [...parts].sort((p, q) => p[1].size - q[1].size).map(([key, p]) => (p.count > 1 ? `${key}^{${p.count}}` : key)).join("");
  };
  const top = side(R.z), bottom = side(R.p), k = Number(R.k.toPrecision(4));
  const delay = R.tau ? `e^{-${n(R.tau)}s}` : "";
  // (A gain of 1 is not written, nor one of −1 but for its sign, where there is something else.)
  const gain = (top || !bottom) && Math.abs(k) === 1 ? (k < 0 ? "-" : "") : n(R.k);
  if (!bottom) return `${gain}${top || (gain === "" || gain === "-" ? "1" : "")}${delay}`;
  return top ? `${gain}\\frac{${top}}{${bottom}}${delay}` : `\\frac{${gain}}{${bottom}}${delay}`;
}
function written(sys) {
  // (As its factors, unless the View menu says as Julia wrote it.)
  const tex = (prefs.factored !== false && factored(sys)) || sys.tex;
  if (tex && mathjax) {
    try {
      const math = el("div", "math wide");
      // (Typeset once: a copy of that each time the tip shows.)
      if (!sys.typeset || sys.typeset.tex !== tex) sys.typeset = { tex, node: mathjax.tex2svg(tex) };
      math.append(sys.typeset.node.cloneNode(true));
      return [math];
    } catch (e) {}
  }
  const lines = sys.text.split("\n");
  if (/^[\w.]+\{/.test(lines[0])) lines.shift();
  while (lines.length && !lines[0].trim()) lines.shift();
  while (lines.length && (!lines[lines.length - 1].trim() || /^(continuous|sample)[- ]time .*model$/i.test(lines[lines.length - 1].trim()))) lines.pop();
  return lines.length ? [el("pre", "", lines.join("\n"))] : [];
}

// A transfer function of the list has a tip too: its description, and what it is, as Julia
// prints it.
tip.also = "#systems li:not(.none)";
tip.content = (target) => {
  const sys = target.system;
  if (!sys) return null;
  // (Not its name again: the entry it is beside has that.)
  const nodes = [...(sys.description ? [el("div", "d", sys.description)] : []), ...written(sys)];
  // (Under it, what it is in numbers: a table without lines.)
  const f = facts(sys);
  if (f) {
    const table = el("div", "facts");
    for (const [name, value] of [["Zeros", f.zeros], ["Poles", f.poles], ["Non-minimum phase zeros", f.nonMinimum], ["Unstable poles", f.unstable], ["Relative degree", f.degree], ["System type", f.type]]) {
      table.append(el("span", "", name), el("span", "n", String(value).replace("-", "−")));
    }
    // (Where its resonant peaks are, in the unit of the Bode plot's axis.)
    // (How many, then where: to three digits each.)
    const at = f.peaks.map((w) => num(prefs.hz ? w / TAU : w, 3)).join(", ");
    table.append(el("span", "", "Resonant peaks"), el("span", "all", f.peaks.length ? `${f.peaks.length} @ ${at} ${prefs.hz ? "Hz" : "rad/s"}` : "0"));
    nodes.push(table);
  }
  return nodes.length ? nodes : null;
};

// ---- The list of the transfer functions -----------------------------------------------

let litBy = null;
// The transfer function that stands out: its curves as they are, the others dim.
function light(sys, by) {
  if (lit === sys) return;
  lit = sys; litBy = sys ? by : null;
  for (const li of $("systems").children) li.classList.toggle("hover", !!sys && li.system === sys);
  invalidate();
}

function setShown(change) {
  for (const sys of systems) {
    const on = change(sys);
    if (on === !sys.hidden) delete session.shown[sys.label]; else session.shown[sys.label] = on;
  }
  if (lit && !isShown(lit)) light(null);
  showList();
  // (A plot that is fitted follows what shows.)
  for (const g of groups) if (g.auto && laidOut(g)) g.fit();
  saveSession();
  invalidate();
}
let eyeHold = 0, eyeHeld = false;
// The plots that a transfer function shows in, as a menu under its eye, which stays open
// while they are ticked.
function partsMenu(sys) {
  const li = [...$("systems").children].find((l) => l.system === sys), eye = li && li.querySelector(".eye");
  if (!eye) return;
  const r = eye.getBoundingClientRect();
  ui.openMenu(r.left, r.bottom + 4, PARTS.map((plot) => ({
    label: PLOT_NAMES[plot], checked: partsOf(sys).includes(plot),
    run: () => { if (!isShown(sys)) toggle(sys); setPart(sys, plot, !partsOf(sys).includes(plot)); partsMenu(sys); },
  })));
}
const toggle = (sys) => setShown((s) => (s === sys ? !isShown(s) : isShown(s)));

function showList() {
  const list = $("systems");
  list.textContent = "";
  for (const sys of systems) {
    const on = isShown(sys), li = el("li", on ? "" : "off");
    li.system = sys;
    const key = document.createElementNS(SVG, "svg");
    key.setAttribute("class", "key"); key.setAttribute("width", 26); key.setAttribute("height", 10); key.setAttribute("viewBox", "0 0 26 10");
    const stroke = document.createElementNS(SVG, "line");
    stroke.setAttribute("x1", 1); stroke.setAttribute("x2", 25); stroke.setAttribute("y1", 5); stroke.setAttribute("y2", 5);
    stroke.setAttribute("stroke", sys.color); stroke.setAttribute("stroke-width", Math.min(sys.width, 4));
    stroke.setAttribute("stroke-dasharray", DASHES[sys.style].map((d) => d * 0.6).join(" "));
    key.append(stroke);
    const eye = el("button");
    // (Dashed, if it shows in some of the plots only.)
    const some = on && partsOf(sys).length < PARTS.length;
    eye.type = "button"; eye.className = "eye"; eye.innerHTML = lineIcon(!on ? EYE_OFF_ICON : some ? EYE_SOME_ICON : EYE_ICON);
    eye.dataset.tip = `${on ? "Hide it" : "Show it"}. Hold, for the plots that it shows in.`;
    // Held: the list of the plots, to tick the ones it shows in. (The click that the hold
    // ends with is not one.)
    eye.onpointerdown = (e) => {
      if (e.button !== 0) return;
      clearTimeout(eyeHold);
      eyeHold = setTimeout(() => { eyeHeld = true; partsMenu(sys); }, 400);
    };
    eye.onpointerup = eye.onpointerleave = () => clearTimeout(eyeHold);
    eye.setAttribute("aria-label", `${on ? "Hide" : "Show"} ${sys.label}`); eye.setAttribute("aria-pressed", on);
    // (Which one the root locus is of: one at a time.)
    const locus = el("button", "locus"), chosen = rl && rl.sys === sys;
    locus.type = "button"; locus.innerHTML = lineIcon(LOCUS_ICON);
    locus.setAttribute("aria-label", `Root locus of ${sys.label}`); locus.setAttribute("aria-pressed", chosen);
    locus.disabled = !sys.locus;
    locus.dataset.tip = !sys.locus ? "No root locus: it has a delay, or was sent as samples."
      : chosen ? "The root locus is of this one." : "Show the root locus of this one.";
    locus.onclick = (e) => { e.stopPropagation(); setLocus(sys); };
    // (Whether it is in the time responses: any number of them.)
    const time = el("button", "time"), timed = inTime(sys);
    time.type = "button"; time.innerHTML = lineIcon(TIME_ICON);
    time.setAttribute("aria-label", `Time responses of ${sys.label}`); time.setAttribute("aria-pressed", timed);
    time.disabled = !sys.time;
    time.dataset.tip = !sys.time ? "No time response: it was sent as samples, or has more zeros than poles."
      : timed ? "It is in the time responses. Click to take it out." : "Show it in the time responses.";
    time.onclick = (e) => { e.stopPropagation(); setTimed(sys, !timed); };
    // (Whether its margins are in the panel's table.)
    const margins = el("button", "time"), margined = inMargins(sys);
    margins.type = "button"; margins.innerHTML = lineIcon(MARGINS_ICON);
    margins.setAttribute("aria-label", `Stability margins of ${sys.label}`); margins.setAttribute("aria-pressed", margined);
    margins.dataset.tip = margined ? "Its stability margins are in the table below. Click to take them out." : "Show its stability margins in the table below.";
    margins.onclick = (e) => { e.stopPropagation(); setMargined(sys, !margined); };
    li.append(key, el("span", "name", sys.label), margins, time, locus, eye);
    li.onclick = () => { if (eyeHeld) { eyeHeld = false; return; } toggle(sys); };
    li.onmouseenter = () => { if (isShown(sys)) light(sys, "list"); };
    li.onmouseleave = () => { if (litBy === "list") light(null); };
    li.oncontextmenu = (e) => {
      e.preventDefault();
      ui.openMenu(e.clientX, e.clientY, [
        { label: isShown(sys) ? "Hide" : "Show", icon: isShown(sys) ? EYE_OFF_ICON : EYE_ICON, run: () => toggle(sys) },
        { label: "Show Only This", icon: ONLY_ICON, run: () => setShown((s) => s === sys) },
        { label: "Show All", icon: EYE_ICON, run: () => setShown(() => true) },
        ...(sys.locus && rl.sys !== sys ? [{ label: "Root Locus of This", icon: LOCUS_ICON, run: () => setLocus(sys) }] : []),
      ]);
    };
    list.append(li);
  }
  if (!systems.length) list.append(el("li", "none", "None yet."));
  $("show-all").disabled = !systems.length || systems.every(isShown);
  $("hide-all").disabled = !systems.some(isShown);
  showMargins();
  const cards = $("cards");
  cards.classList.toggle("scrolls", cards.scrollHeight > cards.clientHeight);
}

function showMargins() {
  const body = $("margins").tBodies[0], shown = shownSystems().filter(inMargins);
  body.textContent = "";
  for (const sys of shown) {
    const tr = el("tr"), name = el("td"), tag = el("span");
    tag.append(keyDot(sys.color), sys.label);
    name.append(tag);
    tr.append(name);
    // (Red only where it is what is wrong. A margin below zero is none of that in a loop
    // that is stable all the same: one of a plant that is not stable needs it so, and it
    // is then how far the gain can fall.)
    const where = (m) => (m.w === 0 ? "at zero frequency" : m.w === Infinity ? "at an endless frequency" : "at " + frequency(m.w));
    // The gain margin, each way where there are both: how far the gain can fall, and rise.
    const M = sys.margins, both = sys.stable === true && M.down && M.up, gains = both ? [M.down, M.up] : M.gm ? [M.gm] : [];
    const gain = el("td", "num");
    gains.forEach((m, k) => { if (k) gain.append(el("br")); gain.append((both && m.value > 0 ? "+" : "") + num(m.value, 3) + " dB"); });
    if (!gains.length) gain.textContent = "∞";
    if (M.gm && M.gm.value < 0 && sys.stable !== true) gain.classList.add("bad");
    gain.dataset.tip = !gains.length ? "No crossing: its phase is nowhere −180°."
      : gains.map((m) => `Its phase is −180° ${where(m)}: ${sys.stable === true ? (m.value < 0 ? `the gain can fall by ${num(-m.value, 3)} dB` : `the gain can rise by ${num(m.value, 3)} dB`) : `${num(m.value, 3)} dB`}.`).join("\n");
    const phase = el("td", "num", M.pm ? num(M.pm.value, 3) + "°" : "∞");
    if (M.pm && M.pm.value < 0 && sys.stable !== true) phase.classList.add("bad");
    phase.dataset.tip = M.pm ? "Its gain crosses 0 dB at " + frequency(M.pm.w) : "No crossing";
    tr.append(gain, phase);
    // The peaks of S and T: what the loop does at most to a disturbance and to noise.
    for (const [which, name] of [["s", "S = 1 / (1 + L)"], ["t", "T = L / (1 + L)"]]) {
      const p = sys.peak && sys.peak[which], td = el("td", "num", p ? num(p.value, 3) : "–");
      td.dataset.tip = !p ? "Not known: whether the closed loop is stable is not."
        : !Number.isFinite(p.value) ? `${name} is without end: the closed loop is not stable.`
        : `The most that ${name} is, ${where(p)}: ${num(DB * Math.log(p.value), 3)} dB.` + (which === "s" ? `\nThe Nyquist curve comes as near as ${num(1 / p.value, 3)} to −1.` : "");
      tr.append(td);
    }
    // (Whether the closed loop is stable: a check mark, a cross, a wave if it is only just,
    // or a dash if that is not known.)
    const stable = el("td", "stable " + (sys.stable === null ? "unknown" : !sys.stable ? "no" : sys.marginal ? "marginal" : "yes"));
    if (sys.stable === null) stable.textContent = "–"; else stable.innerHTML = lineIcon(!sys.stable ? ui.CROSS_ICON : sys.marginal ? MARGINAL_ICON : ui.CHECK_ICON);
    stable.dataset.tip = sys.stable === null ? "Not known: it was sent as samples, or has a delay and a pole on the imaginary axis."
      : !sys.stable ? "The closed loop is not stable."
      : sys.marginal ? "The closed loop is stable, but only just: " + (sys.least && sys.least.damping < 1e-3
        ? `its poles at ${num(sys.least.re, 3)} ± ${num(sys.least.im, 3)}j have a damping of ${num(sys.least.damping, 3)}.`
        : `the Nyquist curve comes as near as ${num(1 / sys.peak.s.value, 3)} to −1.`)
      : "The closed loop is stable.";
    tr.append(stable);
    body.append(tr);
  }
  if (!shown.length) {
    const tr = el("tr", "none"), td = el("td", "", systems.length ? "Nothing shows." : "None yet.");
    td.colSpan = 6; tr.append(td); body.append(tr);
  }
}

// ---- The menus ------------------------------------------------------------------------
// A right-click opens the menu of what can be done with the thing under the mouse; the View
// menu, by the title, has what the plots show.

const ticked = (key, label) => ({ label, checked: option(key), run: () => setOption(key, !option(key)) });
// Whether an option is on: one of `prefs`, or "need" (the Nichols chart's box of the margins
// that a loop should keep), or "input:step" (what goes in, in that time response).
const option = (key) => (key === "need" ? prefs.need.show : key.startsWith("input:") ? prefs.input[key.slice(6)] !== false : prefs[key] !== false && !!prefs[key]);
// (What shows an option elsewhere than in the menu: told when one is set.)
const optionShown = [];
const viewItems = () => [
  ticked("hz", "Frequency in Hz"),
  ticked("factored", "Transfer Functions as Factors"),
  // (The same as in the settings of each plot, which its gear shows.)
  { label: "Bode", items: () => [ticked("margins", "Margins")] },
  { label: "Nyquist", items: () => [ticked("mirror", "Negative Frequencies"), ticked("circle", "Unit Circle")] },
  { label: "Nichols", items: () => [ticked("grid", "Grid"), ticked("need", "Required Margins")] },
  { label: "Time Response", items: () => KINDS.map((kind) => ticked("input:" + kind, `${KIND_NAMES[kind]} Input`)) },
  null,
  { label: "Fit to Window (F)", icon: FIT_ICON, run: fitAll },
];
function setOption(key, on) {
  if (key === "hz" && on !== prefs.hz) {
    // (The same frequencies show, under the other unit.)
    const by = on ? 1 / TAU : TAU;
    for (const p of bode.panes) p.set(p.xr.start * by, p.xr.end * by);
  }
  if (key === "need") prefs.need.show = on;
  else if (key.startsWith("input:")) {
    const kind = key.slice(6), g = groups.find((o) => o.name === kind);
    if (on) delete prefs.input[kind]; else prefs.input[kind] = false;
    if (g && g.auto && laidOut(g)) g.fit();
  } else prefs[key] = on;
  savePrefs(); saveSession();
  for (const show of optionShown) show();
  if (key === "hz") showMargins();   // (its tips say frequencies)
  if (key === "mirror" && nyq.auto && laidOut(nyq)) nyq.fit();
  nic.turns = null;
  ui.press("sync", "sync", String(prefs.sync));
  invalidate();
}
// ---- The top line ---------------------------------------------------------------------

// ---- The plots that show --------------------------------------------------------------
// The plots are laid out by the tree `prefs.split`, each where the tree puts it in the work
// area, with the bars between them that are dragged to give one more room than another.

const GAP = 16, LEAST = 220;
let places = {};   // of each plot that shows: its rectangle in the work area
let held = null;   // the bar that is being dragged
let parting = 0;   // the wait until a bar that is held still comes out of its line
// Whether the gaps of the split `t` each cross one line of gaps: its parts are all split
// the other way, alike. It is then the same picture as that line's split with these gaps in
// each of its parts, which `transpose` makes of it (so that each gap of them is its own).
function crossed(t) {
  const first = t.kids[0];
  return !!first.kids && first.dir !== t.dir && t.kids.every((k) => k.kids && k.dir === first.dir && k.kids.length === first.kids.length && k.sizes.every((v, n) => Math.abs(v - first.sizes[n]) < 0.004));
}
function transpose(t) {
  const first = t.kids[0], dir = t.dir, sizes = t.sizes;
  const kids = first.kids.map((_, n) => ({ dir, sizes: sizes.slice(), kids: t.kids.map((k) => k.kids[n]) }));
  t.dir = first.dir; t.sizes = first.sizes.slice(); t.kids = kids;
}
let pressed = null;   // the bar that was pressed last, and when
let shownBars = [];   // the bars of the gaps, as they were laid out last
const SNAP = 10;
const same = (a, b) => a.t === b.t && a.i === b.i;
// Of a bar: where it starts and how long it is, and where it is across that.
const along = (b) => (b.row ? [b.y, b.h, b.x] : [b.x, b.w, b.y]);
// Whether two bars go the same way, one starting a gap after the other ends.
function inLine(a, b) {
  if (a.row !== b.row || same(a, b)) return false;
  const [s, l] = along(a), [t, m] = along(b);
  return Math.abs(t - (s + l + GAP)) < 1 || Math.abs(s - (t + m + GAP)) < 1;
}
function place(t, x, y, w, h, bars) {
  if (t.plot) { places[t.plot] = { x, y, w, h }; return; }
  const row = t.dir === "row", room = (row ? w : h) - GAP * (t.kids.length - 1);
  let at = row ? x : y;
  t.kids.forEach((kid, i) => {
    const size = room * t.sizes[i];
    if (row) place(kid, at, y, size, h, bars); else place(kid, x, at, w, size, bars);
    at += size;
    if (i < t.kids.length - 1) bars.push({ t, i, row, room, x: row ? at : x, y: row ? y : at, w: row ? GAP : w, h: row ? h : GAP });
    at += GAP;
  });
}
function showSplit() {
  const work = $("work"), bars = [];
  places = {};
  place(prefs.split, 0, 0, work.clientWidth, work.clientHeight, bars);
  for (const g of groups.length ? groups : PLOTS.map((name) => ({ name, el: $("pane-" + name) }))) {
    const r = places[g.name];
    g.el.hidden = !r;
    if (r) Object.assign(g.el.style, { left: r.x + "px", top: r.y + "px", width: r.w + "px", height: r.h + "px" });
  }
  work.classList.toggle("one", !!prefs.split.plot);
  // The bars: one in each gap, and where the end of one meets the side of another, a corner
  // that moves the two at once. Two in one line, on the two sides of a bar that crosses them,
  // are one bar: dragged together, and at their crossing all three are. One that is dragged
  // gets into such a line when it is nearly in it. (With Shift held, a bar is dragged alone,
  // out of its line, and is not drawn into one.)
  // (They are made again each time. One that was lit, held or under the mouse is lit from
  // the start, so it does not go out and come on again.)
  const lit = [];
  for (const old of work.querySelectorAll(".bar")) {
    if (old === held) continue;
    if (old.own && (old.matches(".lit, .held, :hover"))) lit.push(old);
    old.remove();
  }
  shownBars = bars;
  for (const b of bars) b.line = [b];
  for (const b of bars) for (const o of bars) {
    if (b.line === o.line || !inLine(b, o) || Math.abs(along(b)[2] - along(o)[2]) > 0.75) continue;
    const line = b.line.concat(o.line);
    for (const m of line) m.line = line;
  }
  // (`own` of the parts are what it is: a bar, or the two bars of a corner. The others are
  // what is in line with them.)
  const add = (cls, own, parts, x, y, w, h) => {
    const mine = held && held.own.length === own.length && own.every((p, n) => same(p, held.own[n]));
    const bar = mine ? held : el("div", "bar " + cls);
    if (!mine && lit.some((o) => o.className.includes(cls) && o.own.length === own.length && own.every((p, n) => same(p, o.own[n])))) bar.classList.add("lit");
    Object.assign(bar.style, { left: x + "px", top: y + "px", width: w + "px", height: h + "px" });
    if (mine) return bar;
    bar.own = own;
    const light = (on) => { for (const b of parts) if (b.el) b.el.classList.toggle("lit", on); };
    bar.onpointerenter = () => { if (!held) light(true); };
    bar.onpointerleave = () => { if (!held) light(false); };
    bar.onpointerdown = (e) => {
      if (e.button !== 0) return;
      e.preventDefault();
      let moving = parts, alone = false;
      // A double click: the two sides get the same room. (The bar is made again when it is
      // let go, so the browser does not see the two clicks as on one thing.)
      const now = performance.now(), twice = pressed && now - pressed.time < 400 && pressed.own.length === own.length && own.every((p, n) => same(p, pressed.own[n]));
      pressed = twice ? null : { time: now, own };
      if (twice) {
        for (const b of moving) { const half = (b.t.sizes[b.i] + b.t.sizes[b.i + 1]) / 2; b.t.sizes[b.i] = half; b.t.sizes[b.i + 1] = half; }
        savePrefs(); showSplit();
        return;
      }
      bar.setPointerCapture(e.pointerId);
      bar.classList.add("held");
      held = bar;
      bar.moving = moving;
      tip.hide();
      let from = moving.map((b) => ({ at: b.row ? e.clientX : e.clientY, a: b.t.sizes[b.i], c: b.t.sizes[b.i + 1] }));
      // Held for half a second without moving, or with Shift, it comes out of its line: dashed,
      // and dragged alone from then on (which is how two that were drawn into one line are
      // parted again). One bar that crosses a line of gaps comes apart there, into its piece
      // at either side of the line, and the piece under the mouse is the one dragged.
      const part = () => {
        if (held !== bar || alone) return;
        if (moving.length > own.length) moving = bar.moving = own;
        else if (own.length === 1 && crossed(own[0].t)) {
          const t = own[0].t, at = own[0].i, r = work.getBoundingClientRect(), px = e.clientX - r.left, py = e.clientY - r.top;
          transpose(t);
          showSplit();
          const piece = shownBars.find((b) => t.kids.includes(b.t) && b.i === at && (b.row ? py >= b.y - GAP && py <= b.y + b.h + GAP : px >= b.x - GAP && px <= b.x + b.w + GAP));
          if (!piece) return;
          bar.own = [piece]; moving = bar.moving = [piece];
        } else return;
        alone = true;
        from = moving.map((b) => ({ at: b.row ? e.clientX : e.clientY, a: b.t.sizes[b.i], c: b.t.sizes[b.i + 1] }));
        bar.classList.add("alone");
        showSplit();
      };
      clearTimeout(parting);
      if (e.shiftKey) part(); else parting = setTimeout(part, 500);
      bar.onpointermove = (m) => {
        if (!alone && Math.hypot(m.clientX - e.clientX, m.clientY - e.clientY) > 3) clearTimeout(parting);
        // How far, across and down: to the line of a bar beside one of these, if that is near.
        const by = [true, false].map((row) => {
          const mine = moving.filter((b) => b.row === row);
          if (!mine.length) return 0;
          let d = (row ? m.clientX : m.clientY) - (row ? e.clientX : e.clientY);
          if (m.shiftKey || alone) return d;
          const at = along(mine[0])[2] + d;
          let best = SNAP;
          for (const o of shownBars) {
            if (o.row !== row || moving.some((b) => same(b, o)) || !mine.some((b) => inLine(b, o))) continue;
            const off = along(o)[2] - at;
            if (Math.abs(off) < Math.abs(best)) best = off;
          }
          return Math.abs(best) < SNAP ? d + best : d;
        });
        moving.forEach((b, n) => {
          const { a, c } = from[n], least = Math.min(LEAST / b.room, (a + c) / 2);
          const size = clamp(a + by[b.row ? 0 : 1] / b.room, least, a + c - least);
          b.t.sizes[b.i] = size; b.t.sizes[b.i + 1] = a + c - size;
        });
        showSplit();
      };
      bar.onpointerup = bar.onpointercancel = () => { clearTimeout(parting); held = null; savePrefs(); showSplit(); };
    };
    work.appendChild(bar);
    return bar;
  };
  for (const b of bars) b.el = add(b.row ? "row" : "col", [b], b.line, b.x, b.y, b.w, b.h);
  const near = (a, b) => Math.abs(a - b) < 1, corners = [];
  for (const r of bars.filter((b) => b.row)) for (const c of bars.filter((b) => !b.row)) {
    // (The bar across ends at the upright one, or the upright one at the bar across.)
    const ends = (near(c.x, r.x + GAP) || near(c.x + c.w, r.x)) && c.y > r.y && c.y < r.y + r.h;
    const stands = (near(r.y, c.y + GAP) || near(r.y + r.h, c.y)) && r.x > c.x && r.x < c.x + c.w;
    if ((!ends && !stands) || corners.some((p) => near(p[0], r.x) && near(p[1], c.y))) continue;
    corners.push([r.x, c.y]);
    add("both", [r, c], [...new Set(r.line.concat(c.line))], r.x - 4, c.y - 4, GAP + 8, GAP + 8);
  }
  if (held) for (const b of bars) b.el.classList.toggle("lit", held.moving.some((p) => same(p, b)));
  // Two bars of one line are drawn as one, through the gap that crosses them: each reaches
  // half across it. (Not one that was taken out of its line, nor the one it was beside.)
  const parted = held && held.classList.contains("alone") ? held.own : [];
  for (const b of bars) {
    const [s, l] = along(b), free = parted.some((p) => same(p, b));
    let before = false, after = false;
    for (const o of b.line) {
      if (o === b || free || parted.some((p) => same(p, o))) continue;
      const [t, m] = along(o);
      if (Math.abs(s - (t + m + GAP)) < 1) before = true;
      if (Math.abs(t - (s + l + GAP)) < 1) after = true;
    }
    b.el.classList.toggle("joins-before", before);
    b.el.classList.toggle("joins-after", after);
  }
  const split = prefs.split;
  // Which button of the top line that is: a plot alone, the plots as at first, or a layout
  // that was saved (the one of the Custom button, if it is that).
  if (KINDS.includes(split.plot) && split.plot !== prefs.kind) { prefs.kind = split.plot; savePrefs(); }
  const saved = !split.plot && ([layouts.find((l) => l.name === prefs.custom)].concat(layouts)).find((l) => l && sameShape(l.split, split));
  if (saved && saved.name !== prefs.custom) { prefs.custom = saved.name; savePrefs(); }
  const which = split.plot ? (KINDS.includes(split.plot) ? "time" : split.plot) : sameShape(split, defaultSplit()) ? "default" : saved ? "custom" : "";
  ui.press("layout", "layout", which);
  $("time-kind").classList.toggle("on", which === "time");
  $("custom-list").classList.toggle("on", which === "custom");
  const timeButton = $("layout").querySelector('[data-layout="time"]');
  if (kindList) kindList.show();
  for (const g of groups) showSettings(g);
  timeButton.dataset.tip = `(6) Only the ${PLOT_NAMES[prefs.kind].toLowerCase()}. Drag it onto a plot to show it beside that one.`;
  // (The plots that show now are laid out by the time the browser has drawn them: see resized.)
}
// (A bar that is lit without the mouse on any, after it was made again somewhere else, goes out.)
window.addEventListener("pointermove", (e) => {
  if (held || !e.target.closest || e.target.closest(".bar")) return;
  for (const b of document.querySelectorAll(".bar.lit")) b.classList.remove("lit");
});
function setSplit(split) {
  if (!split) return;
  prefs.split = split;
  savePrefs();
  showSplit();
  invalidate();
}
// The plots as they are at first ("default"), or one plot alone.
function setLayout(layout) {
  if (layout === "custom") {
    const saved = layouts.find((l) => l.name === prefs.custom) || layouts[0];
    if (saved) useLayout(saved); else saveLayout();
    return;
  }
  setSplit(layout === "default" ? defaultSplit() : { plot: layout === "time" ? prefs.kind : layout });
}
// The time response that the button of the top line is of: another one takes the place of
// the one that shows, where it shows (alone, if none does).
function setKind(kind) {
  const was = prefs.kind, shown = plotsOf(prefs.split);
  prefs.kind = kind;
  savePrefs();
  if (shown.includes(kind)) showSplit();
  else if (shown.includes(was)) setSplit(JSON.parse(JSON.stringify(prefs.split).replace(`"plot":"${was}"`, `"plot":"${kind}"`)));
  else setSplit({ plot: kind });
}

// The layouts that were saved under a name: kept by the server (in the directory that Julia
// writes to), so for good, and for any browser. The Custom button of the top line shows the
// one used last, and its list the others.
let layouts = [];
async function loadLayouts() {
  try {
    const doc = await (await fetch("api/layouts", { cache: "no-store" })).json();
    layouts = (Array.isArray(doc.layouts) ? doc.layouts : [])
      .map((l) => (l && typeof l.name === "string" && l.name.trim() ? { name: l.name.trim(), split: readSplit(l.split) } : null))
      .filter((l) => l && l.split);
  } catch (e) {}
  showSplit();
}
async function storeLayouts() {
  try {
    const res = await fetch("api/layouts", { method: "PUT", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ layouts }) });
    if (!res.ok) throw new Error(await res.text());
  } catch (e) {
    setStatus("Could not save the layouts.", String(e.message || e));
  }
}
function useLayout(saved) {
  prefs.custom = saved.name;
  setSplit(JSON.parse(JSON.stringify(saved.split)));
}
async function saveLayout() {
  const name = await ui.ask({
    title: "Save Layout", icon: SAVE_ICON, label: "Name of this layout of the plots",
    value: layouts.some((l) => l.name === prefs.custom) ? "" : prefs.custom,
    ok: (v) => (layouts.some((l) => l.name === v) ? "Replace" : "Save"),
    check: (v) => (v.length > 40 ? "At most 40 characters." : ""),
  });
  if (!name) return;
  const saved = { name, split: JSON.parse(JSON.stringify(prefs.split)) }, at = layouts.findIndex((l) => l.name === name);
  if (at < 0) layouts.push(saved); else layouts[at] = saved;
  prefs.custom = name;
  savePrefs();
  await storeLayouts();
  showSplit();
}
async function deleteLayout(saved) {
  const yes = await ui.choose({
    title: "Delete Layout", icon: X_ICON, say: `Delete the layout “${saved.name}”? The plots that show stay as they are.`,
    buttons: [{ label: "Cancel" }, { label: "Delete", value: true, cls: "danger", icon: X_ICON }],
  });
  if (!yes) return;
  layouts = layouts.filter((l) => l !== saved);
  await storeLayouts();
  showSplit();
}
const customItems = () => [
  ...layouts.map((l) => ({
    label: l.name, selected: l.name === prefs.custom && sameShape(l.split, prefs.split), run: () => useLayout(l),
    remove: { tip: `Delete the layout “${l.name}”`, run: () => deleteLayout(l) },
  })),
  ...(layouts.length ? [null] : []),
  { label: "Save Layout As…", icon: SAVE_ICON, run: saveLayout },
];

// A plot is carried to where it is to show: by its button of the top line or, one that
// shows, by its title. Over another plot, the half of that plot that it would get shows
// (the one whose edge the mouse is nearest to); let go there, the two share the place.
const PLOT_NAMES = { bode: "Bode Plot", nyq: "Nyquist Plot", nic: "Nichols Chart", rl: "Root Locus", imp: "Impulse Response", step: "Step Response", ramp: "Ramp Response" };
let kindList = null;

// The settings of a time response: a card of the panel, which the gear by the plot's title
// shows. In it, how long a time the plot is of: as found (see horizonOf), until it is set
// here, with the slider (from a hundredth of that to a hundred times it) or as a number.
const SLIDER = 1000;
function makeSettings() {
  for (const g of groups) {
    if (!g.time) continue;
    const card = el("section", "card settings"), field = el("div", "field"), head = el("div", "field-head");
    card.id = "settings-" + g.name;
    const label = el("label", "", "Time range (s)"), number = el("input"), slider = el("input"), row = el("div", "buttons"), auto = el("button", "", "Auto");
    number.type = "number"; number.min = 0; number.step = "any"; number.id = `span-${g.name}-n`; number.dataset.tip = "Type a time in seconds, then Enter";
    slider.type = "range"; slider.min = 0; slider.max = SLIDER; slider.step = 1; slider.id = `span-${g.name}`;
    label.htmlFor = slider.id;
    auto.type = "button"; auto.dataset.tip = "As long as it takes to settle (or, of one that is not stable, to be on its way)";
    head.append(label, number); row.append(auto); field.append(head, slider, row);
    // Whether what goes in shows too.
    const pairs = paired(showOrHide("Input", "Whether the input shows", "Draw what goes in too, dashed: " + { imp: "the impulse at 0", step: "the step to 1", ramp: "the ramp" }[g.name], "Only what comes out", "input:" + g.name));
    card.append(cardTitle(g.name), field, pairs);
    $("cards").append(card);
    const set = (span) => {
      if (span > 0 && Number.isFinite(span)) session.span[g.name] = span; else delete session.span[g.name];
      g.auto = true;
      saveSession();
      if (laidOut(g)) g.fit(); else showSettings(g);
      invalidate();
    };
    slider.oninput = () => set(g.found * Math.pow(10, 4 * slider.value / SLIDER - 2));
    number.onchange = () => set(Number(number.value));
    auto.onclick = () => set(0);
    // (The wheel scrolls the panel: it does not change these.)
    for (const input of [slider, number]) input.addEventListener("wheel", () => input.blur(), { passive: true });
    const gear = g.el.querySelector("button.gear");
    gear.onclick = () => { session.settings = Object.assign({}, session.settings, { [g.name]: !(session.settings || {})[g.name] }); saveSession(); showSettings(g); };
    g.settings = { card, slider, number, auto, gear };
    showSettings(g);
  }
  // The Bode plot's: whether its margins show.
  const card = el("section", "card settings"), gear = bode.el.querySelector("button.gear");
  card.id = "settings-bode";
  card.append(cardTitle("bode"), paired(showOrHide("Margins", "Whether the margins show", "Mark where the gain and phase margins are measured: dotted, and the one that counts solid", "Only the curves", "margins")));
  $("cards").append(card);
  gear.onclick = () => { session.settings = Object.assign({}, session.settings, { bode: !(session.settings || {}).bode }); saveSession(); showSettings(bode); };
  bode.settings = { card, gear };
  showSettings(bode);
  // The Nyquist plot's: what shows in it.
  {
    const card = el("section", "card settings"), gear = nyq.el.querySelector("button.gear");
    card.id = "settings-nyq";
    card.append(cardTitle("nyq"), paired(
      showOrHide("Negative frequencies", "Whether the half of negative frequencies shows", "The curve's other half too, fainter", "Only the half of positive frequencies", "mirror"),
      showOrHide("Unit circle", "Whether the unit circle shows", "The circle of gain 1 about 0", "No circle", "circle")));
    $("cards").append(card);
    gear.onclick = () => { session.settings = Object.assign({}, session.settings, { nyq: !(session.settings || {}).nyq }); saveSession(); showSettings(nyq); };
    nyq.settings = { card, gear };
    showSettings(nyq);
  }
  // The Nichols chart's: the margins that a loop should keep, and whether their box shows.
  {
    const card = el("section", "card settings"), gear = nic.el.querySelector("button.gear");
    card.id = "settings-nic";
    const number = (name, key, step, says) => {
      const field = el("div", "field"), head = el("div", "field-head"), label = el("label", "", name), box = el("input"), slider = el("input");
      box.type = "number"; box.min = 0; box.max = NEED[key]; box.step = "any"; box.id = `need-${key}-n`; box.dataset.tip = says;
      slider.type = "range"; slider.min = 0; slider.max = NEED[key]; slider.step = step; slider.id = `need-${key}`; slider.dataset.tip = says;
      label.htmlFor = slider.id;
      const show = () => { slider.value = prefs.need[key]; if (document.activeElement !== box) box.value = String(prefs.need[key]); };
      const set = (v) => {
        if (!Number.isFinite(v)) { show(); return; }
        prefs.need[key] = clamp(Number(v.toPrecision(4)), 0, NEED[key]);
        savePrefs(); show(); invalidate();
      };
      slider.oninput = () => set(Number(slider.value));
      box.onchange = () => { set(box.value === "" ? NaN : Number(box.value)); box.value = String(prefs.need[key]); };
      // (The wheel scrolls the panel: it does not change these.)
      for (const input of [slider, box]) input.addEventListener("wheel", () => input.blur(), { passive: true });
      show();
      head.append(label, box); field.append(head, slider);
      return field;
    };
    card.append(cardTitle("nic"),
      paired(showOrHide("Grid", "Whether the chart's grid shows", "The lines of the same closed loop gain and phase, in the place of the plot's own grid", "The plot's own grid", "grid"),
      showOrHide("Required margins", "Whether the box of the required margins shows", "Draw a box about the point (−180°, 0 dB): a loop whose curve stays out of it has the margins below", "No box", "need")),
      number("Gain margin (dB)", "gm", 0.5, "The gain margin that a loop should keep: the box is this far up and down"),
      number("Phase margin (°)", "pm", 1, "The phase margin that a loop should keep: the box is this far left and right"));
    $("cards").append(card);
    gear.onclick = () => { session.settings = Object.assign({}, session.settings, { nic: !(session.settings || {}).nic }); saveSession(); showSettings(nic); };
    nic.settings = { card, gear };
    showSettings(nic);
  }
}
// A line of a settings card that shows something of the plot or hides it: its name, then a
// `.seg` of the two.
// The title of a plot's settings card, with a × that closes the card (as the plot's gear does).
function cardTitle(name) {
  const h = el("h2", "", PLOT_NAMES[name]), x = el("button", "icon hide");
  x.type = "button"; x.setAttribute("aria-label", "Close"); x.dataset.tip = "Close these settings. The gear by the plot's title shows them again.";
  x.innerHTML = lineIcon(ui.CROSS_ICON);
  x.onclick = () => {
    const g = groups.find((o) => o.name === name);
    session.settings = Object.assign({}, session.settings, { [name]: false });
    saveSession(); showSettings(g);
  };
  h.append(x);
  return h;
}
// (Those of a card are the lines of one `.pairs`: paired.)
const paired = (...lines) => { const pairs = el("div", "pairs"); pairs.append(...lines); return pairs; };
function showOrHide(name, what, shows, hides, key) {
  const pairs = el("div"), seg = el("span", "seg");
  seg.setAttribute("role", "group"); seg.setAttribute("aria-label", what);
  const press = () => { for (const b of seg.children) b.setAttribute("aria-pressed", (b.dataset.value === "show") === option(key)); };
  for (const [value, text, says] of [["show", "Show", shows], ["hide", "Hide", hides]]) {
    const b = el("button", "", text);
    b.type = "button"; b.dataset.value = value; b.dataset.label = text; b.dataset.tip = says;
    b.onclick = () => setOption(key, value === "show");
    seg.append(b);
  }
  press();
  // (The View menu sets the same: it is told.)
  optionShown.push(press);
  pairs.append(el("span", "lbl", name), seg);
  return pairs;
}
function showSettings(g) {
  const s = g.settings;
  if (!s) return;
  const open = !!(session.settings || {})[g.name] && !!places[g.name], span = session.span[g.name] > 0 ? session.span[g.name] : g.found || 10;
  s.card.hidden = !open;
  s.gear.setAttribute("aria-pressed", open);
  const cards = $("cards");
  if (!s.number) { cards.classList.toggle("scrolls", cards.scrollHeight > cards.clientHeight); return; }
  if (document.activeElement !== s.number) s.number.value = String(Number(span.toPrecision(4)));
  s.slider.value = clamp(Math.round((Math.log10(span / (g.found || 10)) + 2) / 4 * SLIDER), 0, SLIDER);
  s.auto.disabled = !(session.span[g.name] > 0);
  cards.classList.toggle("scrolls", cards.scrollHeight > cards.clientHeight);
}
const KIND_NAMES = { imp: "Impulse", step: "Step", ramp: "Ramp" };
// (`started` is told when it is carried off: a list it was in closes.)
function carry(handle, which, started) {
  handle.addEventListener("pointerdown", (e) => {
    const plot = typeof which === "function" ? which() : which;
    if (e.button !== 0 || e.target.closest("button.hide, .info")) return;
    const x0 = e.clientX, y0 = e.clientY, work = $("work");
    let chip = null, drop = null, into = null;
    const move = (m) => {
      if (!chip) {
        if (Math.hypot(m.clientX - x0, m.clientY - y0) < 6) return;
        chip = el("div", "carried", PLOT_NAMES[plot]);
        drop = el("div", "drop");
        drop.hidden = true;
        document.body.append(chip);
        work.append(drop);
        document.body.classList.add("carrying");
        tip.hide(); pointer = null; pointed();
        if (started) started();
      }
      chip.style.left = m.clientX + 12 + "px"; chip.style.top = m.clientY + 14 + "px";
      const r = work.getBoundingClientRect(), x = m.clientX - r.left, y = m.clientY - r.top;
      into = null;
      for (const [name, p] of Object.entries(places)) {
        if (name === plot || x < p.x || x > p.x + p.w || y < p.y || y > p.y + p.h) continue;
        const dx = (x - p.x) / p.w - 0.5, dy = (y - p.y) / p.h - 0.5;
        const side = Math.abs(dx) > Math.abs(dy) ? (dx < 0 ? "left" : "right") : (dy < 0 ? "top" : "bottom");
        const row = side === "left" || side === "right", w = row ? p.w / 2 : p.w, h = row ? p.h : p.h / 2;
        into = { name, side };
        Object.assign(drop.style, { left: p.x + (side === "right" ? p.w / 2 : 0) + "px", top: p.y + (side === "bottom" ? p.h / 2 : 0) + "px", width: w + "px", height: h + "px" });
      }
      drop.hidden = !into;
    };
    const done = (u) => {
      window.removeEventListener("pointermove", move);
      window.removeEventListener("pointerup", done);
      window.removeEventListener("pointercancel", done);
      if (!chip) return;
      chip.remove(); drop.remove();
      document.body.classList.remove("carrying");
      // (Not a click of the button: that would show the plot alone.)
      const swallow = (c) => { c.stopPropagation(); c.preventDefault(); };
      window.addEventListener("click", swallow, { capture: true, once: true });
      setTimeout(() => window.removeEventListener("click", swallow, true), 0);
      if (into && u.type === "pointerup") setSplit(beside(without(prefs.split, plot) || { plot: into.name }, into.name, plot, into.side));
    };
    window.addEventListener("pointermove", move);
    window.addEventListener("pointerup", done);
    window.addEventListener("pointercancel", done);
  });
}
function setTool(tool) {
  prefs.tool = tool;
  ui.press("tool", "tool", tool);
  for (const g of groups) for (const p of g.panes) p.setTool(tool);
  savePrefs();
}

function setStatus(text, more = "") { $("status").textContent = text; $("status").dataset.tip = more; }

// ---- What Julia sent ------------------------------------------------------------------

let tag = null;      // of what the server sent last (its ETag)
let asking = false;

// Ask the server for what Julia wrote, and show it if it is not what shows already.
async function poll() {
  if (asking) return;
  asking = true;
  try {
    const res = await fetch("api/plots", { cache: "no-store", headers: tag ? { "If-None-Match": tag } : {} });
    if (res.status === 304) return;
    if (!res.ok) throw new Error(res.statusText);
    const next = res.headers.get("ETag");
    let doc = null;
    try { doc = await res.json(); } catch (e) {}  // (half a file: never, see write_state in Julia)
    tag = next;
    show(doc);
  } catch (e) {
    setStatus("Could not ask for the transfer functions.", String(e.message || e));
  } finally {
    asking = false;
  }
}

function show(doc) {
  systems = readSystems(doc);
  version++;
  lit = null;
  const run = doc && typeof doc.run === "string" ? doc.run : "";
  if (run !== session.run) {
    // Another run of Julia: its own transfer functions, all of them in view.
    session = { run, shown: {}, views: {}, time: {}, span: {}, plots: {}, margins: {}, settings: session.settings };
    for (const g of groups) g.auto = true;
  }
  const sent = doc && Array.isArray(doc.systems) ? doc.systems.length : 0;
  const source = doc && typeof doc.source === "string" ? doc.source : "";
  setStatus(
    (systems.length === 1 ? "1 transfer function" : `${systems.length} transfer functions`) +
      (source ? ` from ${source.split("/").pop()}` : "") + (sent > systems.length ? ` (${sent - systems.length} could not be read)` : ""),
    source);
  $("empty").hidden = systems.length > 0;
  makeLines();
  showList();
  for (const g of groups) if (g.auto && laidOut(g)) g.fit();
  saveSession();
  invalidate();
}

(async function start() {
  ui.tabIcon();
  showSplit();
  ui.press("sync", "sync", String(prefs.sync));
  ui.press("tool", "tool", prefs.tool);
  try {
    await makePlots();
  } catch (e) {
    setStatus("Error: the plots could not be made.", String(e && e.stack || e));
    return;
  }
  // The views that a reload left (for the frequencies' unit of then).
  for (const g of groups) {
    const v = session.views[g.name];
    if (!Array.isArray(v) || v.length !== g.panes.length || !v.every((r) => Array.isArray(r) && r.length === 4 && r.every(Number.isFinite) && r[0] < r[1] && r[2] < r[3])) continue;
    const by = g === bode && typeof session.hz === "boolean" && session.hz !== prefs.hz ? (prefs.hz ? 1 / TAU : TAU) : 1;
    if (g === bode && !(v[0][0] > 0)) continue;
    g.panes.forEach((p, i) => p.set(v[i][0] * by, v[i][1] * by, v[i][2], v[i][3]));
    g.auto = false;
  }
  const restored = groups.filter((g) => !g.auto);
  const was = session.run;
  await poll();
  // (show() made the views `auto` again if this is another run than the one they were of.)
  if (session.run === was) for (const g of restored) g.auto = false;

  ui.barMenu($("menu-view"), $("viewmenu"), viewItems);
  $("sync").onclick = () => setOption("sync", !prefs.sync);
  for (const b of $("layout").querySelectorAll("button")) {
    b.onclick = () => setLayout(b.dataset.layout);
    if (PLOTS.includes(b.dataset.layout)) carry(b, b.dataset.layout);
    if (b.dataset.layout === "time") carry(b, () => prefs.kind);
  }
  for (const g of groups) {
    carry(g.el.querySelector("h2"), g.name);
    g.el.querySelector("button.hide").onclick = () => setSplit(without(prefs.split, g.name));
  }
  new ResizeObserver(showSplit).observe($("work"));
  kindList = ui.dropdown($("time-kind"), {
    label: "Which time response", tip: "Which time response this is: of an impulse, a unit step or a unit ramp.", icon: () => KIND_ICONS[prefs.kind],
    items: () => [["imp", "Impulse"], ["step", "Unit Step"], ["ramp", "Unit Ramp"]].map(([kind, label]) => ({
      label, icon: KIND_ICONS[kind], selected: kind === prefs.kind, run: () => setKind(kind),
      // (Each of them can be dragged onto a plot from here, to show beside that one.)
      tip: "Click to choose it. Drag it onto a plot to show it beside that one.", made: (li) => carry(li, kind, () => kindList.open(false)),
    })),
  });
  makeSettings();
  showSplit();
  ui.dropdown($("custom-list"), { label: "Saved layouts", tip: "The layouts that were saved, and saving the plots as they show now as one.", items: customItems });
  loadLayouts();
  for (const b of $("tool").querySelectorAll("button")) b.onclick = () => setTool(b.dataset.tool);
  $("fit").onclick = fitAll;
  $("show-all").onclick = () => setShown(() => true);
  $("hide-all").onclick = () => setShown(() => false);
  document.addEventListener("keydown", (e) => {
    if (e.ctrlKey || e.metaKey || e.altKey || ui.asking() || e.target.matches("input, textarea, select")) return;
    const key = e.key.length === 1 ? e.key.toLowerCase() : e.key;
    if (key === "Escape") setTool("pan");
    else if (key === "f") fitAll();
    else if (key === "p") setTool("pan");
    else if (key === "z") setTool("zoom");
    else if (key === "s") setShown(() => true);
    else if (key === "h") setShown(() => false);
    else if (key === "y") setOption("sync", !prefs.sync);
    else if ("123456".includes(key)) setLayout(["default", "bode", "nyq", "nic", "rl", "time"][Number(key) - 1]);
    else return;
    e.preventDefault();
  });

  // The page asks for what Julia sent about once a second, while its tab shows, with or
  // without the keyboard: Julia is run from another window, with this page beside it.
  ui.whileInUse(poll, 1000, { unfocused: true });
  setTimeout(loadMathjax, 300);
})();
