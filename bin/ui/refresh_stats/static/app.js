// Refresh stats page: draws what collector.py recorded (see server.py) on canvases, no libraries,
// so it works offline and stays quick with ten hours of per-second rows. It keeps the rows it has
// and only asks the server for the ones after them.
"use strict";

const $ = (sel, root = document) => root.querySelector(sel);
const esc = (s) =>
  String(s ?? "").replace(
    /[&<>"]/g,
    (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" })[c],
  );
const css = ui.themeColor; // (ui: what the pages share, bin/ui/ui.js)

const HOUR = 3600;
const KEEP_SECONDS = 36000; // The rows by the second kept: as many as collector.py keeps.
// The kinds of events: `one` and `many` name a count of them.
const EVENTS = {
  sleep: { name: "Sleep", color: "--ev-sleep", one: "sleep", many: "sleeps" },
  hibernate: {
    name: "Hibernation",
    color: "--ev-hibernate",
    one: "hibernation",
    many: "hibernations",
  },
  provision: {
    name: "Provision run",
    color: "--ev-provision",
    one: "provision run",
    many: "provision runs",
  },
  screen_off: {
    name: "Screen off",
    color: "--ev-screen_off",
    one: "screen-off",
    many: "screen-offs",
  },
  locked: {
    name: "Locked, screen on",
    color: "--ev-locked",
    one: "lock with the screen on",
    many: "locks with the screen on",
  },
  locked_off: {
    name: "Locked, screen off",
    color: "--ev-locked_off",
    one: "lock with the screen off",
    many: "locks with the screen off",
  },
  logged_out: { name: "Logged out", color: "--ev-logged_out", one: "logout", many: "logouts" },
};
// The modes of the recording, see collector.py.
const MODES = {
  always: { name: "Always", color: "--mode-always" },
  efficient: { name: "Efficient", color: "--mode-efficient" },
  off: { name: "Off", color: "--mode-off" },
};
const CLOCKS = ["CLOCK_MONOTONIC", "CLOCK_MONOTONIC_RAW", "an unknown clock"];

const state = {
  boots: [], // From /api/boots
  boot: null, // The boot shown: its id
  preset: HOUR, // The span shown while not zoomed: the last so many seconds, 0 the whole boot.
  data: { sec: [], min: [] }, // The rows by the second (the last 10 hours with frames) and by
  // the minute (the whole boot), each an array of numbers, in time order
  // The rows drawn: by the second where the span shown is two hours at most and lies in those
  // kept so, by the minute elsewhere.
  get res() {
    return resFor(span());
  },
  get rows() {
    return state.filtered[state.res];
  },
  info: null, // The last /api/update answer, less its rows
  cols: {}, // Column name -> index in a row
  gaps: [], // The listed gaps: [t, gap_ms, skipped, moving, kind]
  switches: [], // Alt+Tab and virtual desktop switch spans: [start, end, kind]
  filter: { alt_tab: false, desktop_switch: false }, // Which switch kinds to exclude
  filtered: { sec: [], min: [] }, // Rows with excluded switch seconds left out
  excludedSpans: [], // Merged [start, end] spans currently excluded
  droppedSpans: [], // Merged [t0, t1] second-ranges dropped from sec by switch filters
  zoom: null, // [t0, t1] when zoomed in
  every: 5, // Seconds between updates, 0 for never
  mode: null, // Recording mode on this machine: 'always', 'efficient', or 'off'
  timer: null,
  hover: null, // The time under the pointer
  hoverY: null, // and how far down the charts the pointer is, in pixels
  drag: null, // [x0, x1] of a zoom being dragged (with Shift)
  pan: null, // A drag that pans: where it began, { x, at0, at1 }
  quiet: "include", // The quiet periods, when nothing was recorded: "include" or "exclude"
  tool: "pan", // What a drag over the charts does: 'pan', or 'select' a span to zoom in on
};

// ---- Updating the page ----

// An update must not disturb what is being done on the page: text that is selected stays
// selected, a row or control that has the focus keeps it, an open list stays open. So the page's
// elements are never built anew. setHTML and setText change what is there into what is wanted,
// and leave alone all that is the same already.

// Run `change`, which rewrites text, and put the ends of the text selection back where they
// were: rewriting the text that one lies in moves it to the start of that text.
function keepSelection(change) {
  const s = getSelection();
  const was = s && s.rangeCount ? [s.anchorNode, s.anchorOffset, s.focusNode, s.focusOffset] : null;
  change();
  if (!was) return;
  const [an, ao, fn, fo] = was;
  if (!an.isConnected || !fn.isConnected) return;
  // Only an end in a text. One between elements is kept by the browser as they come and go.
  const a = an.nodeType === 3 ? Math.min(ao, an.nodeValue.length) : s.anchorOffset;
  const f = fn.nodeType === 3 ? Math.min(fo, fn.nodeValue.length) : s.focusOffset;
  if (s.anchorNode !== an || s.anchorOffset !== a || s.focusNode !== fn || s.focusOffset !== f)
    s.setBaseAndExtent(an, a, fn, f);
}

const keyOf = (n) => (n.nodeType === 1 ? n.getAttribute("data-key") : null);

// Make the children of `parent` like those of `want`, keeping the nodes that are there: one is
// matched with the one wanted at its place, or with the one of its data-key where it has one (a
// row of a table that rows are added to and dropped from), and only what differs is changed.
function morph(parent, want) {
  const wanted = new Set(),
    keyed = new Map();
  for (const n of want.childNodes) if (keyOf(n) != null) wanted.add(keyOf(n));
  for (const n of parent.childNodes) if (keyOf(n) != null) keyed.set(keyOf(n), n);
  let at = parent.firstChild;
  for (const n of [...want.childNodes]) {
    while (at && keyOf(at) != null && !wanted.has(keyOf(at))) {
      const gone = at;
      at = at.nextSibling;
      gone.remove();
    }
    const key = keyOf(n);
    let have = key != null ? keyed.get(key) : at;
    if (
      have &&
      (have.nodeType !== n.nodeType || have.nodeName !== n.nodeName || keyOf(have) !== key)
    )
      have = null;
    if (!have) {
      parent.insertBefore(n, at);
      continue;
    }
    if (key != null) keyed.delete(key);
    if (have === at) at = at.nextSibling;
    else parent.insertBefore(have, at);
    if (n.nodeType === 1) {
      for (const a of [...have.attributes])
        if (!n.hasAttribute(a.name)) have.removeAttribute(a.name);
      for (const a of n.attributes)
        if (have.getAttribute(a.name) !== a.value) have.setAttribute(a.name, a.value);
      morph(have, n);
    } else if (have.nodeValue !== n.nodeValue) {
      have.nodeValue = n.nodeValue;
    }
  }
  while (at) {
    const gone = at;
    at = at.nextSibling;
    gone.remove();
  }
}

// Have `el` hold `html`. A table's rows are given in their <tbody>, as they are in the page.
const shown = new WeakMap();
function setHTML(el, html) {
  if (shown.get(el) === html) return;
  shown.set(el, html);
  const t = document.createElement("template");
  t.innerHTML = html;
  keepSelection(() => morph(el, t.content));
}

function setText(el, text) {
  if (el.textContent === text) return;
  const only = el.childNodes.length === 1 && el.firstChild.nodeType === 3 ? el.firstChild : null;
  keepSelection(() => {
    if (only) only.nodeValue = text;
    else el.textContent = text;
  });
}

// ---- Formatting ----

const num = (v, d = 0) =>
  v.toLocaleString(undefined, { minimumFractionDigits: d, maximumFractionDigits: d });
function pct(part, whole) {
  if (!whole) return "–";
  const p = (100 * part) / whole;
  return (p === 0 ? "0" : p < 0.01 ? p.toFixed(4) : p < 1 ? p.toFixed(2) : p.toFixed(1)) + " %";
}
function dur(s) {
  s = Math.round(s);
  if (s < 120) return s + " s";
  const m = Math.round(s / 60);
  if (m < 120) return m + " min";
  const h = Math.floor(m / 60);
  if (h < 48) return `${h} h ${String(m % 60).padStart(2, "0")} min`;
  return `${Math.floor(h / 24)} d ${h % 24} h`;
}
// A duration in hours and minutes, however long.
function hm(s) {
  const m = Math.round(s / 60);
  return m < 60 ? `${m} min` : `${Math.floor(m / 60)} h ${String(m % 60).padStart(2, "0")} min`;
}
const ms = (v) =>
  v < 1
    ? (v * 1000).toFixed(0) + " µs"
    : v < 100
      ? v.toFixed(2) + " ms"
      : v < 10000
        ? v.toFixed(0) + " ms"
        : (v / 1000).toFixed(1) + " s";
const clock = (t, secs) =>
  new Date(t * 1000).toLocaleTimeString(undefined, {
    hour: "2-digit",
    minute: "2-digit",
    second: secs ? "2-digit" : undefined,
  });
const day = (t) =>
  new Date(t * 1000).toLocaleDateString(undefined, { month: "short", day: "numeric" });
const stamp = (t) => `${day(t)}, ${clock(t, true)}`;
// A span, with the days where it isn't all in one.
const fromTo = ([t0, t1], secs) =>
  [t0, t1].map((t) => (day(t0) === day(t1) ? "" : day(t) + ", ") + clock(t, secs)).join(" to ");

// ---- Data ----

function parse(text) {
  const lines = text.split("\n");
  const header = lines[0] ? lines[0].split(",") : [];
  const rows = [];
  for (let i = 1; i < lines.length; i++) {
    if (!lines[i]) continue;
    const f = lines[i].split(",");
    const row = new Array(f.length);
    for (let j = 0; j < f.length; j++) row[j] = f[j] === "" ? NaN : +f[j];
    if (f.length >= header.length) rows.push(row);
  }
  return { header, rows };
}

async function api(path) {
  const r = await fetch(path, { cache: "no-store" });
  if (!r.ok) throw new Error(`${path}: ${r.status}`);
  return r.json();
}

const step = () => (state.res === "sec" ? 1 : 60);

// Which rows show the span `zoom`: those by the second, if it lies within them and isn't longer
// than they are drawn well for.
function resFor(zoom) {
  const sec = state.data.sec;
  if (!sec.length || lengthOf(zoom) > 2 * HOUR || zoom[1] <= sec[0][0]) return "min";
  // Also where it starts before them, as long as no minute recorded is left out by it.
  const min = state.data.min;
  return zoom[0] >= sec[0][0] - 60 || lowerIn(min, zoom[0] - 60) === lowerIn(min, sec[0][0] - 60)
    ? "sec"
    : "min";
}

// All that there is to see, which zooming out and panning stop at: the whole boot, from when it
// booted (or its first row) to now (or its last row).
function fullSpan() {
  const info = state.info,
    { sec, min } = state.data;
  const last = Math.max(
    sec.length ? sec[sec.length - 1][0] + 1 : -Infinity,
    min.length ? min[min.length - 1][0] + 60 : -Infinity,
  );
  const end = info.current ? info.now : isFinite(last) ? last : info.last;
  const first = Math.min(
    sec.length ? sec[0][0] : Infinity,
    min.length ? min[0][0] : Infinity,
    info.meta.booted || info.first,
  );
  return [isFinite(first) ? first : info.first, end];
}

// ---- Quiet periods ----

// With the quiet periods excluded (state.quiet), the charts' axis has only the time that was
// recorded, its parts one right after the other, and a span is as long as what was recorded in
// it. So lengths and places along the charts are worked out in "axis seconds": `toAxis` of a
// Unix time, and back with `toTime`. With the quiet periods included the two are the same.
// Spans (state.zoom, span()) are always in Unix time.
let parts = []; // Kept spans on the axis: { a, b, at, cut } (`cut`: quiet period before it).
const excluding = () => parts.length > 0;

// Subtract sorted non-overlapping `holes` ([a, b]) from `list` ({ a, b, cut }), marking pieces
// split by a hole with cut = false so collapsed switches stitch cleanly without a quiet-period cut.
function subtractHoles(list, holes) {
  if (!holes.length) return list;
  const out = [];
  let hi = 0;
  for (const p of list) {
    let a = p.a,
      cut = p.cut;
    while (hi < holes.length && holes[hi][1] <= a) hi++;
    for (let j = hi; j < holes.length && holes[j][0] < p.b; j++) {
      if (holes[j][0] > a) out.push({ a, b: holes[j][0], at: 0, cut });
      a = Math.max(a, holes[j][1]);
      cut = false;
    }
    if (a < p.b) out.push({ a, b: p.b, at: 0, cut });
  }
  return out;
}

// Whether the unrecorded gap [from, to] is a real quiet-period cut (to mark with a dashed line
// and x-axis triangle) rather than a routine `efficient`-mode idle pause with no event.
function isQuietCut(from, to) {
  const info = state.info;
  if (!info || !info.modes || !info.modes.length) return true;
  // If any non-desktop event overlaps [from, to], it's a real quiet-period cut.
  const offKinds = new Set(["sleep", "hibernate", "screen_off", "locked", "locked_off", "logged_out"]);
  for (const [ea, eb0, kind] of info.events) {
    if (!offKinds.has(kind)) continue;
    const eb = eb0 ?? info.now;
    if (eb > from && ea < to) return true;
  }
  // Check whether the midpoint of the gap was in `efficient` mode.
  const mid = (from + to) / 2;
  let mode = "always";
  for (const [since, m] of info.modes) {
    if (since <= mid) mode = m;
    else break;
  }
  return mode !== "efficient";
}

// Find the parts again: when quiet periods are excluded, the recorded spans (minus any dropped
// switch spans); when quiet periods are included, the whole boot minus dropped switch spans and
// `efficient`-mode idle stretches; otherwise empty (raw Unix time).
function findParts() {
  const { sec, min } = state.data,
    c = state.cols,
    was = parts,
    holes = state.droppedSpans;
  parts = [];
  if (state.quiet !== "exclude") {
    if (!state.info) return;
    const [f0, f1] = fullSpan();
    const effIdle = efficientIdleSpans(f0, f1);
    const allHoles = holes.concat(effIdle);
    if (!allHoles.length) return;
    allHoles.sort((a, b) => a[0] - b[0]);
    const merged = [allHoles[0]];
    for (let i = 1; i < allHoles.length; i++) {
      const last = merged[merged.length - 1];
      if (allHoles[i][0] <= last[1] + 0.5) last[1] = Math.max(last[1], allHoles[i][1]);
      else merged.push([allHoles[i][0], allHoles[i][1]]);
    }
    parts = subtractHoles([{ a: f0, b: f1, at: 0, cut: false }], merged);
  } else {
    const add = (a, b, slack) => {
      const last = parts[parts.length - 1];
      if (last && a - last.b <= slack) last.b = Math.max(last.b, b);
      else parts.push({ a, b, at: 0, cut: last ? isQuietCut(last.b, a) : false });
    };
    const bySecond = sec.length ? sec[0][0] : Infinity;
    for (let i = 0; i < min.length && min[i][0] < bySecond; i++) {
      let a = min[i][0],
        b = a + 60;
      const length = Math.max(1, min[i][c.span] || 0);
      if (length < 55) {
        const before = i > 0 && min[i - 1][0] === a - 60,
          after = i + 1 < min.length && min[i + 1][0] === b;
        if (after && !before) a = b - length;
        else b = a + length;
      }
      if (min[i][0] + 60 > bySecond) {
        // The minute that the rows by the second begin in: what it has more than they do.
        const more = length - lowerIn(sec, min[i][0] + 60);
        if (more < 1) continue;
        b = bySecond;
        a = Math.max(min[i][0], b - more);
      }
      add(a, b, 5);
    }
    // (A single second missing is no quiet period: the charts' lines go on over it too.)
    for (const row of sec) add(row[0], row[0] + 1, 1.5);
    parts = subtractHoles(parts, holes);
  }
  let at = parts.length ? parts[0].a : 0;
  for (const p of parts) {
    p.at = at;
    at += p.b - p.a;
  }
  // The rows by the second are cut at their start as new ones come, which can make what is
  // recorded before them a little longer or shorter: what was here keeps its place on the axis.
  if (was.length && parts.length) {
    const t = was[was.length - 1].b,
      off = placeIn(was, t) - placeIn(parts, t);
    for (const p of parts) p.at += off;
  }
}

// The first of the parts for which `is` holds (it does for all after it too), else their number.
function firstPart(list, is) {
  let lo = 0,
    hi = list.length;
  while (lo < hi) {
    const mid = (lo + hi) >> 1;
    if (is(list[mid])) hi = mid;
    else lo = mid + 1;
  }
  return lo;
}

function placeIn(list, t) {
  const p = list[Math.max(0, firstPart(list, (q) => q.a > t) - 1)];
  return p.at + Math.max(0, Math.min(p.b, t) - p.a);
}
const toAxis = (t) => (excluding() ? placeIn(parts, t) : t);

// Where one part ends and the next begins, the axis is at two times: the start of the later
// part, or with `end` (for the end of a span) the end of the earlier one.
function toTime(at, end) {
  if (!excluding()) return at;
  const near = 1e-4; // (Unix times are only good to some 1e-7 s.)
  const i = end
    ? firstPart(parts, (p) => p.at + p.b - p.a >= at - near)
    : firstPart(parts, (p) => p.at > at + near) - 1;
  const p = parts[Math.max(0, Math.min(parts.length - 1, i))];
  return Math.max(p.a, Math.min(p.b, p.a + at - p.at));
}
const spanAt = (at0, at1) => [toTime(at0), toTime(at1, true)];
const lengthOf = ([t0, t1]) => toAxis(t1) - toAxis(t0);

// The quiet periods left out within the span shown: { at, from, to }.
function cuts() {
  if (state.quiet !== "exclude" || !parts.length) return [];
  const out = [];
  for (let i = 1; i < parts.length; i++)
    if (parts[i].cut && parts[i].at > view.at0 && parts[i].at < view.at1)
      out.push({ at: parts[i].at, from: parts[i - 1].b, to: parts[i].a });
  return out;
}

// Whether a real quiet-period cut falls strictly between Unix times a and b.
function hasQuietCut(a, b) {
  if (state.quiet !== "exclude" || !parts.length) return false;
  for (let i = firstPart(parts, (p) => p.a > a); i < parts.length && parts[i].a <= b; i++)
    if (parts[i].cut) return true;
  return false;
}

// Include or exclude the quiet periods. A zoomed-in span stays, if something was recorded in it.
function setQuiet(quiet) {
  state.quiet = quiet === "exclude" ? "exclude" : "include";
  const btn = $("#quiet");
  if (btn) {
    const off = state.quiet === "exclude";
    btn.setAttribute("aria-pressed", String(off));
    btn.dataset.tip = off
      ? "Quiet periods (asleep, screen off) are hidden: Show and the figures are of what was recorded. Click to show them."
      : "Quiet periods (asleep, screen off) are shown: they count towards Show. Click to hide them.";
    const use = btn.querySelector("use");
    if (use) use.setAttribute("href", off ? "icons/eye-off.svg#i" : "icons/eye.svg#i");
  }
  if (!state.info) return;
  findParts();
  if (state.zoom) {
    const at = toAxis(state.zoom[0]),
      length = lengthOf(state.zoom);
    if (length >= 10) zoomTo(at, length);
    else state.zoom = null;
  }
  held.clear();
  render();
}

// ---- Excluding Alt+Tab / virtual desktop switches ----

const filterActive = () => state.filter.alt_tab || state.filter.desktop_switch;

// Merge overlapping [start, end] spans for the currently-excluded switch kinds.
function buildExcludedSpans() {
  if (!filterActive() || !state.switches.length) return [];
  const raw = [];
  for (const s of state.switches) if (state.filter[s[2]]) raw.push([s[0], s[1]]);
  if (!raw.length) return [];
  raw.sort((a, b) => a[0] - b[0]);
  const out = [raw[0]];
  for (let i = 1; i < raw.length; i++) {
    const last = out[out.length - 1];
    if (raw[i][0] <= last[1]) last[1] = Math.max(last[1], raw[i][1]);
    else out.push(raw[i]);
  }
  return out;
}

// Whether Unix time t falls inside a currently-excluded switch span.
function isExcludedTime(t) {
  const sp = state.excludedSpans;
  if (!sp.length) return false;
  let lo = 0,
    hi = sp.length;
  while (lo < hi) {
    const mid = (lo + hi) >> 1;
    if (sp[mid][1] < t) lo = mid + 1;
    else hi = mid;
  }
  return lo < sp.length && sp[lo][0] <= t;
}

// Aggregate filtered per-second rows into per-minute rows (matching Bucket.add in collector.py).
function aggregateMinutes(secRows) {
  const c = state.cols,
    nCols = Object.keys(c).length;
  if (!secRows.length || !nCols) return [];
  const sumIdx = [
    "span",
    "frames",
    "refreshes",
    "skipped",
    "long_gaps",
    "discarded",
    "pauses",
    "pause_s",
    "err_sum_ms",
    "off_grid",
    "m_refreshes",
    "m_skipped",
  ]
    .map((k) => c[k])
    .filter((i) => i !== undefined);
  for (let j = 0; j < 5; j++) if (c.g1 !== undefined) sumIdx.push(c.g1 + j);
  for (let j = 0; j < 22; j++) if (c.e0 !== undefined) sumIdx.push(c.e0 + j);
  for (let j = 0; j < 10; j++) if (c.s0 !== undefined) sumIdx.push(c.s0 + j);
  for (let j = 0; j < 10; j++) if (c.f0 !== undefined) sumIdx.push(c.f0 + j);
  const maxIdx = ["worst_ms", "err_max_ms", "clock"].map((k) => c[k]).filter((i) => i !== undefined);
  const minIdx = ["lag_mono_ms", "lag_raw_ms", "smooth", "feel"]
    .map((k) => c[k])
    .filter((i) => i !== undefined);
  const lastIdx = ["mono_raw_s", "period_ms"].map((k) => c[k]).filter((i) => i !== undefined);
  const out = [];
  let cur = null,
    curMin = -1;
  for (const r of secRows) {
    const m = Math.floor(r[0] / 60) * 60;
    if (m !== curMin) {
      cur = new Array(nCols).fill(0);
      cur[0] = m;
      for (const i of minIdx) cur[i] = NaN;
      out.push(cur);
      curMin = m;
    }
    for (const i of sumIdx) cur[i] += r[i] || 0;
    for (const i of maxIdx) if (r[i] > cur[i]) cur[i] = r[i];
    for (const i of minIdx) if (!isNaN(r[i]) && !(cur[i] <= r[i])) cur[i] = r[i];
    for (const i of lastIdx) if (r[i]) cur[i] = r[i];
  }
  return out;
}

// Recompute state.filtered and state.droppedSpans from state.data and state.switches.
function applyFilters() {
  state.excludedSpans = buildExcludedSpans();
  state.droppedSpans = [];
  if (!state.excludedSpans.length) {
    state.filtered = { sec: state.data.sec, min: state.data.min };
    return;
  }
  const sp = state.excludedSpans,
    sec = state.data.sec,
    keptSec = [],
    dropped = [];
  let si = 0;
  for (let i = 0; i < sec.length; i++) {
    const r = sec[i],
      t0 = r[0],
      // collector.py names each monotonic-second bucket int(int(mono) + wall_offset()), so its
      // frames can span [t0 + frac(wall_offset), t0 + 1 + frac(wall_offset)) within [t0, t0 + 2).
      t1 = t0 + 2;
    while (si < sp.length && sp[si][1] <= t0) si++;
    if (si < sp.length && sp[si][0] < t1) {
      const last = dropped[dropped.length - 1];
      if (last && t0 <= last[1] + 0.5) last[1] = Math.max(last[1], t0 + 1);
      else dropped.push([t0, t0 + 1]);
      continue;
    }
    keptSec.push(r);
  }
  state.droppedSpans = dropped;
  const secMinStart = sec.length ? Math.floor(sec[0][0] / 60) * 60 : Infinity;
  const oldMin = state.data.min.filter((r) => r[0] < secMinStart);
  state.filtered = { sec: keptSec, min: oldMin.concat(aggregateMinutes(keptSec)) };
}

function setFilter(kind, on) {
  state.filter[kind] = !!on;
  const btn = $(`#exclude-switches button[data-filter="${kind}"]`);
  if (btn) btn.setAttribute("aria-pressed", String(state.filter[kind]));
  if (!state.info) return;
  applyFilters();
  findParts();
  held.clear();
  render();
}

// The span of a preset: the last `preset` seconds of the boot, or all of it for 0 (with the
// quiet periods excluded: of what was recorded). Less while the boot is younger than that, but
// no less than two minutes.
function presetSpan(preset) {
  const [first, end] = fullSpan().map(toAxis);
  if (!preset) return spanAt(first, end);
  return spanAt(Math.max(end - preset, Math.min(first, end - 120)), end);
}

// The span of time shown: [t0, t1].
function span() {
  return state.zoom || presetSpan(state.preset);
}

// Show `width` seconds from t0 (both of the axis, see toAxis), kept within the boot. No less than
// ten rows, and all of the boot is no zoom at all, so that the running boot is followed again.
function zoomTo(t0, width) {
  const [f0, f1] = fullSpan().map(toAxis);
  width = Math.max(width, 10);
  if (width >= f1 - f0 - 1e-6) {
    state.zoom = null;
    state.preset = 0;
  } else {
    t0 = Math.max(f0, Math.min(f1 - width, t0));
    if (resFor(spanAt(t0, t0 + width)) === "min" && width < 600) {
      // By the minute: ten of them at least, around the same middle.
      t0 = Math.max(f0, Math.min(f1 - 600, t0 + width / 2 - 300));
      width = 600;
    }
    state.zoom = spanAt(t0, t0 + width);
  }
  renderSoon();
}

// Draw at the next frame: once for all the wheel and pointer events until then.
let renderQueued = false;
function renderSoon() {
  if (renderQueued) return;
  renderQueued = true;
  requestAnimationFrame(() => {
    renderQueued = false;
    render();
  });
}

// The index of the first row at or after time t.
function lowerIn(rows, t) {
  let lo = 0,
    hi = rows.length;
  while (lo < hi) {
    const mid = (lo + hi) >> 1;
    if (rows[mid][0] < t) lo = mid + 1;
    else hi = mid;
  }
  return lo;
}
const lower = (t) => lowerIn(state.rows, t);

// How smooth the screen was over a row, 1 to 0, as the recording rates each second (see
// rate_smoothness in collector.py): 1 less how much longer than a refresh period a picture
// stays on screen at a moment picked at random, reaching 0 at 1.5 periods. Worked out here from
// the row's gap lengths, counted in refresh periods, for a minute and for the seconds recorded
// before the rating was: the gaps of 5 periods and more as one of the longest gap's length and
// the rest alike. Two gaps of two periods (a single skipped refresh each) per second count as if
// their frame had come: nobody sees them.
function smoothness(r) {
  const c = state.cols,
    n = r[c.refreshes];
  if (!(n > 0) || !(r[c.period_ms] > 0)) return NaN;
  const g = (j) => r[c.g1 + j] || 0;
  const forgiven = Math.min(g(1), 2 * Math.max(1, Math.round(r[c.span])));
  let sq = g(0) + 4 * g(1) - 2 * forgiven + 9 * g(2) + 16 * g(3);
  const k = g(4);
  if (k > 0) {
    const periods = Math.max(5 * k, r[c.skipped] - g(1) - 2 * g(2) - 3 * g(3) + k);
    const longest = Math.max(
      5,
      Math.min(periods - 5 * (k - 1), Math.round(r[c.worst_ms] / r[c.period_ms])),
    );
    sq += longest ** 2 + (k > 1 ? (periods - longest) ** 2 / (k - 1) : 0);
  }
  return Math.max(0, Math.min(1, 1 - (sq / n - 1) / 0.5));
}
// A second's own rating, where it was recorded.
const rated = (r) => (isNaN(r[state.cols.smooth]) ? NaN : r[state.cols.smooth]);

// How smooth a row felt to somebody at the machine, 1 to 0, as the recording rates each second
// (see rate_feel in collector.py: the row of a minute has the one of its seconds that felt
// worst). For the rows recorded before that was, roughly: from the refreshes skipped while the
// mouse moved, the only use of the machine known of them, as one hitch no longer than the row's
// longest gap, and as judder.
const ramp = (x, a, b) => {
  x = Math.max(0, Math.min(1, (x - a) / (b - a)));
  return x * x * (3 - 2 * x);
};
const feltRated = (r) => !isNaN(r[state.cols.feel]);
function feel(r) {
  const c = state.cols;
  if (feltRated(r)) return r[c.feel];
  if (!(r[c.refreshes] > 0) || !(r[c.period_ms] > 0)) return NaN;
  const skipped = r[c.m_skipped] || 0;
  if (!skipped) return 1;
  const held = Math.min(
    skipped * r[c.period_ms],
    Math.max(0, (r[c.worst_ms] || 0) - r[c.period_ms]),
  );
  const whole = Math.max(1, Math.round(r[c.span])) * Math.round(1000 / r[c.period_ms]);
  return (
    (1 - ramp(held, 10, 100)) * (1 - ramp(skipped / Math.max(r[c.refreshes], whole), 0.03, 0.2))
  );
}

// The sums (or largest, least, last) of the rows in the span shown.
function totals(t0, t1) {
  const c = state.cols,
    T = {};
  const sums = [
    "span",
    "frames",
    "refreshes",
    "skipped",
    "long_gaps",
    "discarded",
    "pauses",
    "pause_s",
    "err_sum_ms",
    "off_grid",
    "m_refreshes",
    "m_skipped",
  ];
  for (const k of sums) T[k] = 0;
  Object.assign(T, {
    worst_ms: 0,
    err_max_ms: 0,
    clock: 0,
    lag_mono_ms: NaN,
    lag_raw_ms: NaN,
    mono_raw_s: NaN,
    period_ms: NaN,
    rows: 0,
    last: NaN,
  });
  T.gaps = [0, 0, 0, 0, 0];
  T.errs = new Array(22).fill(0);
  T.smooths = new Array(10).fill(0); // Seconds by their smoothness, in tenths.
  T.feels = new Array(10).fill(0); // And by how smooth they felt.
  T.est_refreshes = 0;
  const g1 = c.g1,
    e0 = c.e0;
  for (let i = lower(t0); i < state.rows.length && state.rows[i][0] < t1; i++) {
    const r = state.rows[i];
    for (const k of sums) T[k] += r[c[k]] || 0;
    T.worst_ms = Math.max(T.worst_ms, r[c.worst_ms] || 0);
    T.err_max_ms = Math.max(T.err_max_ms, r[c.err_max_ms] || 0);
    T.clock = Math.max(T.clock, r[c.clock] || 0);
    if (!(T.lag_mono_ms <= r[c.lag_mono_ms])) T.lag_mono_ms = r[c.lag_mono_ms];
    if (!(T.lag_raw_ms <= r[c.lag_raw_ms])) T.lag_raw_ms = r[c.lag_raw_ms];
    if (r[c.period_ms]) {
      T.period_ms = r[c.period_ms];
      T.mono_raw_s = r[c.mono_raw_s];
    }
    for (let j = 0; j < 5; j++) T.gaps[j] += r[g1 + j] || 0;
    for (let j = 0; j < 22; j++) T.errs[j] += r[e0 + j] || 0;
    if (!isNaN(r[c.s0])) for (let j = 0; j < 10; j++) T.smooths[j] += r[c.s0 + j] || 0;
    else if (state.res === "sec" && !isNaN(smoothness(r)))
      T.smooths[Math.min(9, Math.floor(smoothness(r) * 10))]++;
    if (!isNaN(r[c.f0])) for (let j = 0; j < 10; j++) T.feels[j] += r[c.f0 + j] || 0;
    else if (!isNaN(feel(r))) {
      // A row from before seconds were rated so: one of its seconds felt as it does, roughly,
      // and the others of a minute's row were smooth.
      T.feels[Math.min(9, Math.floor(feel(r) * 10))]++;
      if (state.res !== "sec") T.feels[9] += Math.max(0, Math.round(r[c.span]) - 1);
    }
    T.rows++;
    T.last = r[0];
  }
  if (T.period_ms > 0) {
    const idleS = efficientIdleSeconds(t0, t1);
    if (idleS > 0) {
      T.est_refreshes = Math.round(idleS / (T.period_ms / 1000));
      T.refreshes += T.est_refreshes;
    }
  }
  return T;
}

// [a, b] spans in [t0, t1] during which recording mode was `efficient` and the screen was on,
// awake, unlocked and idle (so the probe paused). Used both to estimate idle refreshes for the
// skip-rate denominator and to collapse idle stretches seamlessly on the timeline.
function efficientIdleSpans(t0, t1) {
  const info = state.info;
  if (!info || !info.modes || !info.modes.length) return [];
  const end = info.current ? info.now : info.last;
  const hi = Math.min(t1, end);
  if (hi <= t0) return [];
  // Collect [a, b] spans in [t0, hi] where mode was "efficient".
  let eff = [];
  for (let i = 0; i < info.modes.length; i++) {
    if (info.modes[i][1] !== "efficient") continue;
    const a = Math.max(t0, info.modes[i][0]);
    const b = Math.min(hi, i + 1 < info.modes.length ? info.modes[i + 1][0] : hi);
    if (b > a) eff.push({ a, b, cut: false });
  }
  if (!eff.length) return [];
  // Subtract non-desktop events (sleep, hibernate, screen_off, locked, locked_off, logged_out).
  const offKinds = new Set(["sleep", "hibernate", "screen_off", "locked", "locked_off", "logged_out"]);
  const holes = [];
  for (const [ea, eb, kind] of info.events) {
    if (!offKinds.has(kind)) continue;
    const a = Math.max(t0, ea),
      b = Math.min(hi, eb ?? hi);
    if (b > a) holes.push([a, b]);
  }
  // Subtract excluded switch spans and actually-recorded seconds/minutes.
  for (const [a, b] of state.droppedSpans)
    if (b > t0 && a < hi) holes.push([Math.max(t0, a), Math.min(hi, b)]);
  const { sec, min } = state.data,
    c = state.cols;
  const bySecond = sec.length ? sec[0][0] : Infinity;
  for (let i = lowerIn(min, t0 - 60); i < min.length && min[i][0] < Math.min(hi, bySecond); i++) {
    const a = min[i][0],
      b = Math.min(a + Math.max(1, min[i][c.span] || 0), bySecond);
    if (b > t0 && a < hi) holes.push([Math.max(t0, a), Math.min(hi, b)]);
  }
  for (let i = lowerIn(sec, t0 - 1); i < sec.length && sec[i][0] < hi; i++) {
    const a = sec[i][0],
      b = a + 1;
    if (b > t0) holes.push([Math.max(t0, a), Math.min(hi, b)]);
  }
  if (holes.length) {
    holes.sort((x, y) => x[0] - y[0]);
    const merged = [holes[0]];
    for (let i = 1; i < holes.length; i++) {
      const last = merged[merged.length - 1];
      if (holes[i][0] <= last[1] + 0.5) last[1] = Math.max(last[1], holes[i][1]);
      else merged.push(holes[i]);
    }
    eff = subtractHoles(eff, merged);
  }
  return eff.filter((p) => p.b - p.a > 0.5).map((p) => [p.a, p.b]);
}

function efficientIdleSeconds(t0, t1) {
  const info = state.info;
  if (!info || !info.modes || !info.modes.length) return 0;
  const end = info.current ? info.now : info.last;
  const hi = Math.min(t1, end);
  if (hi <= t0) return 0;
  let eff = [];
  for (let i = 0; i < info.modes.length; i++) {
    if (info.modes[i][1] !== "efficient") continue;
    const a = Math.max(t0, info.modes[i][0]);
    const b = Math.min(hi, i + 1 < info.modes.length ? info.modes[i + 1][0] : hi);
    if (b > a) eff.push({ a, b, cut: false });
  }
  if (!eff.length) return 0;
  const offKinds = new Set(["sleep", "hibernate", "screen_off", "locked", "locked_off", "logged_out"]);
  const offHoles = [];
  for (const [ea, eb, kind] of info.events) {
    if (!offKinds.has(kind)) continue;
    const a = Math.max(t0, ea),
      b = Math.min(hi, eb ?? hi);
    if (b > a) offHoles.push([a, b]);
  }
  for (const [a, b] of state.droppedSpans)
    if (b > t0 && a < hi) offHoles.push([Math.max(t0, a), Math.min(hi, b)]);
  if (offHoles.length) {
    offHoles.sort((x, y) => x[0] - y[0]);
    const merged = [offHoles[0]];
    for (let i = 1; i < offHoles.length; i++) {
      const last = merged[merged.length - 1];
      if (offHoles[i][0] <= last[1]) last[1] = Math.max(last[1], offHoles[i][1]);
      else merged.push(offHoles[i]);
    }
    eff = subtractHoles(eff, merged);
  }
  let awakeEff = 0;
  for (const p of eff) awakeEff += p.b - p.a;
  // Subtract exact recorded `span` of rows inside efficient periods (using state.rows, which
  // already excludes dropped switch spans).
  const c = state.cols,
    rows = state.rows,
    stepS = step();
  let recSpan = 0;
  for (let i = lower(t0); i < rows.length && rows[i][0] < hi; i++) {
    const rt = rows[i][0],
      mid = rt + stepS / 2;
    if (eff.some((p) => p.a <= mid && mid <= p.b)) recSpan += rows[i][c.span] || 0;
  }
  return Math.max(0, awakeEff - recSpan);
}

// ---- The verdict and its tiles ----

const RANK = { good: 0, warn: 1, bad: 2 };
const STATUS_COLOR = { good: "--good", warn: "--warn", bad: "--critical", none: "--muted" };
const dot = (level) => `<span class="dot" style="--c: var(${STATUS_COLOR[level]})"></span>`;

function checks(T) {
  const out = [];
  if (!T.refreshes) return out;
  const skip = T.skipped / T.refreshes;
  let level = skip < 0.001 ? "good" : skip < 0.01 ? "warn" : "bad";
  let text =
    T.skipped === 0
      ? `<b>A new frame at every refresh</b>: none of ${num(T.refreshes)} refreshes was skipped.`
      : `<b>${pct(T.skipped, T.refreshes)} of refreshes skipped</b>: ${num(T.skipped)} of ${num(T.refreshes)}, in ${num(T.long_gaps)} gap${T.long_gaps === 1 ? "" : "s"}.`;
  if (skip > 0.4 && skip < 0.6)
    text = `<b>Every other refresh is skipped</b>: the screen is drawn at half its refresh rate (${pct(T.skipped, T.refreshes)} skipped).`;
  out.push({ level, text });

  const off = T.off_grid / Math.max(1, T.frames);
  level = off < 0.005 ? "good" : off < 0.05 ? "warn" : "bad";
  out.push({
    level,
    text:
      T.off_grid === 0
        ? `<b>Frames are on the refresh grid</b>: none is over 0.5 ms off it (the furthest ${ms(T.err_max_ms)}).`
        : `<b>${pct(T.off_grid, T.frames)} of frames are off the refresh grid</b> by over 0.5 ms (the furthest ${ms(T.err_max_ms)}).`,
  });

  level = T.clock === 0 ? "good" : "bad";
  out.push({
    level,
    text:
      T.clock === 0
        ? `<b>Frame times are on the right clock</b>, CLOCK_MONOTONIC: they arrive ${
            T.lag_mono_ms < 0
              ? ms(-T.lag_mono_ms) +
                " before their refresh's scan-out starts, as the driver times it."
              : ms(T.lag_mono_ms) + " after their refresh."
          }`
        : `<b>Frame times are on ${CLOCKS[T.clock]}</b>, not CLOCK_MONOTONIC, which the compositor takes them to be on.`,
  });
  return out;
}

// How long the machine was awake in the boot shown, all of it whatever span is shown: the time
// since it booted (to now, or to the end of an earlier boot's recording), less its sleeps and
// hibernations.
function awake() {
  const info = state.info;
  const t0 = info.meta.booted || info.first,
    t1 = info.current ? info.now : info.last;
  let asleep = 0,
    until = t0;
  const sleeps = info.events
    .filter((e) => e[2] === "sleep" || e[2] === "hibernate")
    .sort((a, b) => a[0] - b[0]);
  for (const [a, b] of sleeps) {
    // From `until` on, so that two that overlap aren't counted twice.
    const from = Math.max(a, until),
      to = Math.min(b ?? t1, t1);
    if (to > from) {
      asleep += to - from;
      until = to;
    }
  }
  return { awake: Math.max(0, t1 - t0 - asleep), total: Math.max(0, t1 - t0) };
}

function renderVerdict(T) {
  const info = state.info;
  const list = checks(T);
  // Whether the recording is going, for the running boot.
  let fresh = null;
  if (info.current) {
    const secs = state.data.sec;
    const age = info.now - Math.max(secs.length ? secs[secs.length - 1][0] + 1 : 0, info.last);
    fresh = age < 15;
    if (!fresh && info.mode === "off") {
      list.push({
        level: "none",
        text: "<b>The recording is off</b>: turn it on with gui refresh_stats always, or gui refresh_stats efficient.",
      });
    } else if (!fresh) {
      list.push({
        level: info.mode === "efficient" ? "none" : "warn",
        text: `<b>Nothing recorded for ${dur(age)}</b>: ${info.mode === "efficient" ? "the machine is idle, which the efficient mode leaves out, or " : ""}the screen is off, or the recording isn't running (systemctl --user status refresh-monitor).`,
      });
    }
  }
  // The events of the boot shown, all of it whatever span is shown: how many of each kind, in
  // the colours that they have over the charts. A line under the verdict.
  const count = {};
  for (const e of info.events) count[e[2]] = (count[e[2]] || 0) + 1;
  const kinds = Object.keys(EVENTS).filter((k) => count[k]);
  const counts = kinds
    .map(
      (k) =>
        `<span class="count"><span class="key-band" style="--c: var(${EVENTS[k].color})"></span>${num(count[k])} ${count[k] === 1 ? EVENTS[k].one : EVENTS[k].many}</span>`,
    )
    .join(", ");
  let level = "none",
    head = "Nothing recorded in this span",
    sub = "";
  if (T.refreshes) {
    // ('none' ranks nowhere.)
    level = list.reduce((a, c) => (RANK[c.level] > RANK[a] ? c.level : a), "good");
    head = {
      good: "Refreshing properly",
      warn: "Refreshing, with hiccups",
      bad: "Not refreshing properly",
    }[level];
    sub = `Over ${dur(T.span)} of frames, ${fromTo(span(), state.res === "sec")}${state.zoom ? " (zoomed in)" : ""}.`;
  }
  setHTML(
    $("#status"),
    `${dot(level)}<div>${head}<small>${sub || "&nbsp;"}</small>${counts ? `<small>${counts}.</small>` : ""}</div>`,
  );
  const live = info.current && state.every > 0;
  const updated = {
    level: live ? "good" : "none",
    text: info.current ? `${live ? "Updated " : "As of "}${clock(info.now, true)}` : "An earlier boot",
  };
  setHTML(
    $("#checks"),
    [updated, ...list].map((c) => `<li>${dot(c.level)}<span>${c.text}</span></li>`).join(""),
  );

  const hz = T.period_ms ? 1000 / T.period_ms : NaN;
  const recRefreshes = T.refreshes - (T.est_refreshes || 0);
  const fps =
    recRefreshes > 0 && T.period_ms
      ? ((recRefreshes - T.skipped) / recRefreshes) * (1000 / T.period_ms)
      : T.span
        ? T.frames / T.span
        : NaN;
  const skipLevel = !T.refreshes
    ? ""
    : T.skipped / T.refreshes < 0.001
      ? "good"
      : T.skipped / T.refreshes < 0.01
        ? "warn"
        : "bad";
  const up = awake();
  const tiles = [
    [
      "Refresh rate",
      isNaN(hz) ? "–" : hz.toFixed(2) + " Hz",
      isNaN(fps) ? "" : `${fps.toFixed(2)} frames shown per second`,
      "",
    ],
    [
      "Skipped refreshes",
      T.refreshes ? pct(T.skipped, T.refreshes) : "–",
      `${num(T.skipped)} of ${num(T.refreshes)}` +
        (T.est_refreshes ? ` (incl. ~${num(T.est_refreshes)} idle)` : ""),
      skipLevel,
    ],
    [
      "Longest gap",
      T.worst_ms ? ms(T.worst_ms) : "–",
      T.period_ms && T.worst_ms ? `${(T.worst_ms / T.period_ms).toFixed(1)} refresh periods` : "",
      "",
    ],
    [
      "While the mouse moved",
      T.m_refreshes ? pct(T.m_skipped, T.m_refreshes) : "–",
      T.m_refreshes ? `${num(T.m_skipped)} of ${num(T.m_refreshes)} skipped` : "no motion seen",
      "",
    ],
    [
      "Timing error",
      T.frames ? ms(T.err_sum_ms / T.frames) : "–",
      T.frames ? `on average, ${ms(T.err_max_ms)} at most` : "",
      "",
    ],
    [
      "Frame time clock",
      T.rows ? (T.clock === 0 ? "Monotonic" : T.clock === 1 ? "Raw" : "Unknown") : "–",
      isNaN(T.mono_raw_s) ? "" : `the two clocks are ${T.mono_raw_s.toFixed(3)} s apart`,
      T.rows ? (T.clock === 0 ? "good" : "bad") : "",
    ],
    ["Frames never shown", num(T.discarded), "discarded by the compositor", ""],
    [
      "Awake",
      pct(up.awake, up.total),
      up.total ? `${hm(up.awake)} of this boot's ${hm(up.total)}` : "",
      "",
    ],
  ];
  setHTML(
    $("#tiles"),
    tiles
      .map(
        ([label, value, detail, cls]) =>
          `<div class="tile"><div class="label">${label}</div><div class="value ${cls}">${value}</div><div class="detail">${detail}</div></div>`,
      )
      .join(""),
  );
}

// ---- The charts over time ----

// Each chart: its title, unit, series (a value per row, or NaN) and the least that its axis spans
// (floor), unless that is fixed. A series may go by another name in the tooltip (tip), which stands
// on its own there, and by another value (tipGet): the skipped refreshes are drawn as all of them
// with those while the mouse moved over them, and told as the two parts.
function charts() {
  const c = state.cols;
  const per = state.res === "sec" ? "second" : "minute";
  const two = (v) => v.toFixed(2);
  // About, for a row from before seconds were rated so.
  const felt = (v, r) => (r && !feltRated(r) ? "≈ " : "") + v.toFixed(2);
  return [
    {
      title: "Smoothness",
      unit: "",
      floor: 1,
      fixed: 1,
      label: (v) => (v === 1 ? "smooth" : v === 0 ? "choppy" : v),
      // Two ratings: how steadily one frame followed another, whoever looked (the pacing), and
      // how smooth that felt in the use that the machine was put to. The latter on top.
      series:
        state.res === "sec"
          ? [
              {
                name: "Frame pacing",
                color: "--series-2",
                get: (r) => (isNaN(rated(r)) ? smoothness(r) : rated(r)),
                fmt: two,
              },
              { name: "Perceived smoothness", color: "--series", get: feel, fmt: felt },
            ]
          : [
              { name: "Frame pacing over the minute", color: "--muted", get: smoothness, fmt: two },
              { name: "Frame pacing, least second", color: "--series-2", get: rated, fmt: two },
              {
                name: "Perceived smoothness, least second",
                color: "--series",
                get: feel,
                fmt: felt,
              },
            ],
    },
    {
      title: "Frames shown per second",
      unit: "fps",
      floor: 1,
      ref: (T) => (T.period_ms ? [[1000 / T.period_ms, "refresh rate"]] : []),
      series: [
        {
          name: "Frames per second",
          color: "--series",
          low: true,
          get: (r) =>
            r[c.span] > 0.2
              ? r[c.refreshes] > 0 && r[c.period_ms] > 0
                ? ((r[c.refreshes] - r[c.skipped]) / r[c.refreshes]) * (1000 / r[c.period_ms])
                : r[c.frames] / r[c.span]
              : NaN,
          fmt: (v) => v.toFixed(2) + " fps",
        },
      ],
    },
    {
      title: `Skipped refreshes per ${per}`,
      unit: "",
      floor: 2,
      bars: true,
      series: [
        {
          name: "Skipped frames without mouse",
          tipGet: (r) => r[c.skipped] - r[c.m_skipped],
          color: "--critical",
          get: (r) => r[c.skipped],
          fmt: (v) => num(v),
        },
        {
          name: "Skipped frames with mouse",
          color: "--series-2",
          get: (r) => r[c.m_skipped],
          fmt: (v) => num(v),
        },
      ],
    },
    {
      title: `Longest gap between frames, each ${per}`,
      unit: "ms",
      floor: 10,
      ref: (T) =>
        T.period_ms
          ? [
              [T.period_ms, "1 period"],
              [2 * T.period_ms, "2 periods"],
            ]
          : [],
      series: [
        {
          name: "Longest gap",
          color: "--series",
          get: (r) => r[c.worst_ms] || NaN,
          fmt: (v) => ms(v),
        },
      ],
    },
    {
      title: "Timing error: distance from the refresh grid",
      unit: "ms",
      floor: 0.005,
      ref: () => [[0.5, "off the grid"]],
      series: [
        {
          name: "Largest",
          tip: "Largest timing error",
          color: "--series-2",
          get: (r) => (r[c.frames] ? r[c.err_max_ms] : NaN),
          fmt: (v) => ms(v),
        },
        {
          name: "Average",
          tip: "Average timing error",
          color: "--series",
          get: (r) => (r[c.frames] ? r[c.err_sum_ms] / r[c.frames] : NaN),
          fmt: (v) => ms(v),
        },
      ],
    },
    {
      title: "Delay of the frame times: how long after its refresh a frame time arrives",
      unit: "ms",
      floor: 0.1,
      // Under 0 where the driver's time of a frame is the start of its scan-out, and it tells of
      // the frame at the vblank before that (amdgpu): the axis goes under 0 with it.
      signed: true,
      series: [
        {
          name: "Frame delay",
          color: "--series",
          get: (r) => r[c.lag_mono_ms],
          fmt: (v) => ms(v),
          bad: (r) => r[c.clock] > 0,
        },
      ],
    },
  ];
}

// How a chart's axis leaves outliers out, see drawTimeline: it fits p1–p99 of the rows shown (of
// each series), and values outside that range run off the top or bottom with a marker. With fewer
// rows than USUAL_ROWS there is no telling the two apart, and all are fitted.
const USUAL_SHARE = 0.99;
const USUAL_ROWS = 20;
// The room left over and under the values, as a share of the axis. And an axis that would begin
// under this share of its top begins at 0.
const AXIS_ROOM = 0.1;
const ZERO_NEAR = 0.25;

const L = {
  left: 56,
  right: 14,
  lane: 26,
  modeGap: 4,
  modeLane: 26,
  laneGap: 8,
  title: 20,
  plot: 96,
  gap: 18,
  axis: 30,
};
const view = { w: 0, h: 0, x0: 0, x1: 0, t0: 0, t1: 0, panels: [], at0: 0, at1: 0, dpr: 1 };

function setup(canvas, w, h) {
  const dpr = window.devicePixelRatio || 1;
  canvas.width = Math.round(w * dpr);
  canvas.height = Math.round(h * dpr);
  canvas.style.height = h + "px";
  const g = canvas.getContext("2d");
  g.setTransform(dpr, 0, 0, dpr, 0, 0);
  return g;
}

function niceStep(spanV, n) {
  const raw = spanV / n;
  const mag = 10 ** Math.floor(Math.log10(raw));
  for (const m of [1, 2, 2.5, 5, 10]) if (m * mag >= raw * (1 - 1e-9)) return m * mag;
  return 10 * mag;
}

// Round times for the time axis, about every 110 px.
function timeTicks(t0, t1, width) {
  const want = (t1 - t0) / Math.max(2, width / 110);
  const steps = [
    1, 2, 5, 10, 15, 30, 60, 120, 300, 600, 900, 1800, 3600, 7200, 10800, 21600, 43200, 86400,
    172800, 604800,
  ];
  const s = steps.find((v) => v >= want) || steps[steps.length - 1];
  return { ticks: roundTimes(t0, t1, s), step: s };
}

// The multiples of `s` seconds from t0 to t1, on the local clock: whole hours and days fall on
// it, not on UTC's.
function roundTimes(t0, t1, s) {
  const off = new Date(t0 * 1000).getTimezoneOffset() * 60;
  const out = [];
  for (let t = Math.ceil((t0 - off) / s) * s + off; t <= t1; t += s) out.push(t);
  return out;
}

// Evenly-spaced regular ticks across the collapsed axis [at0, at1]: mapped back to Unix time via
// toTime so gridlines and labels stay evenly distributed across the chart. Collapsed periods get
// their own dedicated triangle ticks in drawTimeline.
function partTicks(t0, t1, at0, at1, width) {
  const { step: s } = timeTicks(at0, at1, width);
  const out = [];
  for (const at of roundTimes(at0, at1, s)) out.push({ at, t: toTime(at) });
  if (!out.length) out.push({ at: at0, t: t0 });
  return { ticks: out, step: s };
}

function drawTimeline() {
  const box = $("#timeline");
  const defs = charts();
  const w = box.clientWidth;
  const h =
    L.lane + L.modeGap + L.modeLane + L.laneGap + defs.length * (L.title + L.plot + L.gap) + L.axis;
  const g = setup($("#base"), w, h);
  setup($("#over"), w, h);
  const [t0, t1] = span();
  const x0 = L.left,
    x1 = w - L.right,
    pw = x1 - x0;
  const at0 = toAxis(t0),
    at1 = toAxis(t1);
  const sxAt = (at) => x0 + ((at - at0) / (at1 - at0)) * pw,
    sx = (t) => sxAt(toAxis(t));
  Object.assign(view, { w, h, x0, x1, t0, t1, at0, at1, panels: [] });
  const T = view.totals;
  const col = {
    grid: css("--grid"),
    axis: css("--axis"),
    muted: css("--muted"),
    text2: css("--text-2"),
    text1: css("--text-1"),
    surface: css("--surface"),
  };
  g.font = "11px system-ui, sans-serif";
  g.textBaseline = "middle";

  const from = Math.max(0, lower(t0) - 1),
    to = Math.min(state.rows.length, lower(t1) + 1);
  const rows = state.rows;
  const stepS = step();
  const { ticks, step: tickStep } = excluding()
    ? partTicks(t0, t1, at0, at1, pw)
    : timeTicks(t0, t1, pw);

  // The lane of events on top, then each chart.
  const laneY = 0;
  let y = L.lane + L.modeGap + L.modeLane + L.laneGap;
  for (const def of defs) {
    const top = y + L.title,
      bottom = top + L.plot;
    // The axis: from the least to the largest value shown, with a little room, so that the
    // values fill the chart. But for a few values far from the rest (one long gap in half an
    // hour of none), which would flatten all else: the axis then fits what USUAL_SHARE of the
    // rows stay within, and those run off the top or the bottom, marked there.
    let usualLo = Infinity,
      usualHi = -Infinity;
    for (const s of def.series) {
      const vals = [];
      for (let i = from; i < to; i++) {
        const v = s.get(rows[i]);
        if (Number.isFinite(v)) vals.push(v);
      }
      if (!vals.length) continue;
      const sorted = Float64Array.from(vals).sort(),
        n = sorted.length,
        few = n < USUAL_ROWS;
      usualLo = Math.min(usualLo, sorted[few ? 0 : Math.ceil((1 - USUAL_SHARE) * (n - 1))]);
      usualHi = Math.max(usualHi, sorted[few ? n - 1 : Math.floor(USUAL_SHARE * (n - 1))]);
    }
    if (usualHi < usualLo) usualLo = usualHi = 0; // Nothing to show.
    let lo = 0,
      max = def.fixed;
    if (!def.fixed) {
      max = usualHi;
      lo = usualLo;
      for (const [v] of def.ref ? def.ref(T) : [])
        if (def.unit !== "ms") {
          max = Math.max(max, v);
          lo = Math.min(lo, v);
        }
      // Not under 0, but for a chart of values that can be (`signed`).
      const under = (v) => (def.signed ? v : Math.max(0, v));
      lo = def.bars ? 0 : under(lo);
      // No shorter than the chart's floor: values that hardly differ aren't spread over it.
      if (max - lo < def.floor) {
        lo = under(lo - (def.floor - (max - lo)) / 2);
        max = lo + def.floor;
      }
      const room = (max - lo) * AXIS_ROOM;
      max += room;
      // From 0 where that is near: for bars always. Values all under 0 the same way, up to 0.
      if (max < 0) {
        lo -= room;
        if (max > ZERO_NEAR * lo) max = 0;
      } else lo = def.bars || (lo >= 0 && lo - room < ZERO_NEAR * max) ? 0 : lo - room;
    }
    // Lines at round values within the axis, which doesn't end on one itself.
    let vstep = niceStep(max - lo, 3);
    if (def.bars) vstep = Math.max(1, Math.ceil(vstep));
    const vticks = [];
    for (let v = Math.ceil(lo / vstep - 1e-9) * vstep; v <= max + vstep * 1e-9; v += vstep)
      vticks.push(+v.toFixed(6));
    const sy = (v) => bottom - ((Math.max(lo, Math.min(v, max)) - lo) / (max - lo)) * L.plot;
    // Not held at the ends, for the lines: one that goes over the top leaves the chart there.
    const syOver = (v) => bottom - ((v - lo) / (max - lo)) * L.plot;
    // Where a value is off the axis, in which colour, and at which end: [x, colour, below].
    const marks = [];
    view.panels.push({ def, top, bottom, sy, max, lo });

    g.fillStyle = col.text2;
    g.textAlign = "left";
    g.font = "600 12px system-ui, sans-serif";
    g.fillText(def.title, x0, y + 8);
    g.font = "11px system-ui, sans-serif";
    // Its series, named on the right of the title when there are two.
    if (def.series.length > 1) {
      let lx = x1;
      g.textAlign = "right";
      for (const s of [...def.series].reverse()) {
        g.fillStyle = col.muted;
        g.fillText(s.name, lx, y + 8);
        lx -= g.measureText(s.name).width + 6;
        g.fillStyle = css(s.color);
        g.fillRect(lx - 10, y + 5, 10, 6);
        lx -= 24;
      }
    }
    g.strokeStyle = col.grid;
    g.fillStyle = col.muted;
    g.textAlign = "right";
    g.lineWidth = 1;
    for (const v of vticks) {
      const yy = Math.round(sy(v)) + 0.5;
      g.strokeStyle = col.grid;
      g.beginPath();
      g.moveTo(x0, yy);
      g.lineTo(x1, yy);
      g.stroke();
      // The unit with the topmost.
      g.fillText(
        def.label
          ? def.label(v)
          : v + (v === vticks[vticks.length - 1] && def.unit ? " " + def.unit : ""),
        x0 - 8,
        yy,
      );
    }
    // The chart's bottom edge, whatever value it is at.
    g.strokeStyle = col.axis;
    g.beginPath();
    g.moveTo(x0, bottom + 0.5);
    g.lineTo(x1, bottom + 0.5);
    g.stroke();
    g.strokeStyle = col.grid;
    for (const tk of ticks) {
      const xx = Math.round(typeof tk === "number" ? sx(tk) : sxAt(tk.at)) + 0.5;
      g.beginPath();
      g.moveTo(xx, top);
      g.lineTo(xx, bottom);
      g.stroke();
    }
    // Reference lines, dashed, named at the right end.
    g.setLineDash([4, 4]);
    for (const [v, name] of def.ref ? def.ref(T) : []) {
      if (v > max || v < lo) continue;
      const yy = Math.round(sy(v)) + 0.5;
      g.strokeStyle = col.muted;
      g.beginPath();
      g.moveTo(x0, yy);
      g.lineTo(x1, yy);
      g.stroke();
      g.fillStyle = col.muted;
      g.textAlign = "right";
      g.fillText(name, x1 - 4, yy - 7);
    }
    g.setLineDash([]);

    g.save();
    g.beginPath();
    g.rect(x0, top - 1, pw, L.plot + 2);
    g.clip();
    const rowW = (stepS / (at1 - at0)) * pw;
    for (const s of def.series) {
      const color = css(s.color);
      if (def.bars) {
        // One bar per row, or per pixel where rows are closer: the largest there.
        g.fillStyle = color;
        let px = -1,
          best = 0;
        const flush = () => {
          if (best > 0) g.fillRect(px, sy(best), Math.max(1, Math.ceil(rowW)), bottom - sy(best));
          if (best > max) marks.push([px + Math.max(1, Math.ceil(rowW)) / 2, color, false]);
        };
        for (let i = from; i < to; i++) {
          const v = s.get(rows[i]);
          const xx = Math.floor(sx(rows[i][0]));
          if (xx !== px) {
            flush();
            px = xx;
            best = 0;
          }
          if (v > best) best = v;
        }
        flush();
        continue;
      }
      // A line through the rows, broken where nothing was recorded. Where rows are closer than
      // pixels, each pixel's width of time gets a stroke from the least to the largest of its
      // rows, so that none is lost: a dip of one second shows among high ones. Which rows go
      // together is set by their time, not by where the chart begins: the line stays as it is
      // while the chart moves along with new rows, where it would flicker otherwise.
      g.strokeStyle = color;
      g.lineWidth = 1.5;
      g.lineJoin = "round";
      g.beginPath();
      const perPx = (at1 - at0) / pw,
        grouped = perPx > stepS;
      let key = null,
        px = 0,
        first = NaN,
        least = NaN,
        most = NaN,
        final = NaN,
        lastT = -Infinity,
        pen = false;
      const emit = () => {
        if (key === null) return;
        if (pen) g.lineTo(px, syOver(first));
        else g.moveTo(px, syOver(first));
        if (least !== most) {
          g.lineTo(px, syOver(least));
          g.lineTo(px, syOver(most));
          g.lineTo(px, syOver(final));
        } else if (!pen) g.lineTo(px + 0.01, syOver(first));
        pen = true;
        if (most > max) marks.push([px, color, false]);
        if (least < lo) marks.push([px, color, true]);
      };
      for (let i = from; i < to; i++) {
        const t = rows[i][0],
          v = s.get(rows[i]);
        if (isNaN(v)) continue;
        const k = grouped ? Math.floor(toAxis(t + stepS / 2) / perPx) : i;
        if (toAxis(t) - toAxis(lastT) > 2.5 * stepS || hasQuietCut(lastT, t)) {
          emit();
          key = null;
          pen = false;
        }
        if (k !== key) {
          emit();
          key = k;
          px = Math.round(grouped ? sxAt((k + 0.5) * perPx) : sx(t + stepS / 2));
          first = least = most = v;
        } else {
          least = Math.min(least, v);
          most = Math.max(most, v);
        }
        final = v;
        lastT = t;
      }
      emit();
      g.stroke();
      if (s.bad) {
        g.fillStyle = css("--critical");
        for (let i = from; i < to; i++)
          if (s.bad(rows[i]))
            g.fillRect(Math.round(sx(rows[i][0])), bottom - 3, Math.max(1, Math.ceil(rowW)), 3);
      }
    }
    g.restore();
    // A small arrow on the top or bottom edge wherever a value is off it: not one on another,
    // though.
    const marked = {};
    for (const [x, color, below] of marks) {
      if (x - marked[color + below] < 9) continue;
      marked[color + below] = x;
      g.fillStyle = color;
      g.beginPath();
      if (below) {
        g.moveTo(x - 4, bottom + 3);
        g.lineTo(x + 4, bottom + 3);
        g.lineTo(x, bottom + 8);
      } else {
        g.moveTo(x - 4, top - 2);
        g.lineTo(x + 4, top - 2);
        g.lineTo(x, top - 7);
      }
      g.fill();
    }
    y = bottom + L.gap;
  }
  const plotsBottom = y - L.gap;

  // The time axis: upward-pointing colored triangles for collapsed quiet periods (showing the
  // start time after the collapse, colored by the longest event in the collapsed span), plus
  // evenly-spaced regular ticks where they don't collide with a collapsed-period label.
  const withSecs = tickStep < 60;
  const fmtAxis = (t, lastDayRef) => {
    let label = clock(t, withSecs);
    if (tickStep >= 86400) label = day(t);
    else if (t1 - t0 > 20 * HOUR && day(t) !== lastDayRef.v) {
      label = `${day(t)} ${label}`;
      lastDayRef.v = day(t);
    }
    return label;
  };
  const cutColor = (from, to) => {
    let bestKind = null,
      bestDur = 0;
    for (const [ea, eb0, kind] of state.info.events) {
      if (kind === "provision") continue;
      const eb = eb0 ?? state.info.now;
      const ov = Math.min(eb, to) - Math.max(ea, from);
      if (ov > bestDur) {
        bestDur = ov;
        bestKind = kind;
      }
    }
    return bestKind && EVENTS[bestKind] ? css(EVENTS[bestKind].color) : col.muted;
  };
  const labelRoom = t1 - t0 > 20 * HOUR ? 92 : 62;
  const cutLabelXs = [];
  let lastTriX = -Infinity;
  const cutDay = { v: null };
  g.textAlign = "center";
  for (const { at, from, to } of cuts()) {
    const x = sxAt(at);
    const color = cutColor(from, to);
    if (x - lastTriX >= 8) {
      lastTriX = x;
      g.fillStyle = color;
      g.beginPath();
      g.moveTo(x, plotsBottom + 3);
      g.lineTo(x - 4, plotsBottom + 10);
      g.lineTo(x + 4, plotsBottom + 10);
      g.closePath();
      g.fill();
    }
    if (cutLabelXs.every((lx) => Math.abs(lx - x) >= labelRoom)) {
      cutLabelXs.push(x);
      g.fillStyle = col.text2;
      g.fillText(fmtAxis(to, cutDay), x, plotsBottom + 21);
    }
  }
  g.fillStyle = col.muted;
  const regDay = { v: null };
  for (const tk of ticks) {
    const x = typeof tk === "number" ? sx(tk) : sxAt(tk.at);
    const t = typeof tk === "number" ? tk : tk.t;
    if (cutLabelXs.some((lx) => Math.abs(lx - x) < labelRoom)) continue;
    g.fillText(fmtAxis(t, regDay), x, plotsBottom + 21);
  }

  // The events: a band down all the charts, and a block with its name in the lane on top.
  const firstTop = view.panels[0].top;
  // A lane is a track a little darker than the card (halfway to the page's colour), as tall as
  // its blocks: where it shows, there was no event (or nothing is known of the mode).
  // Where a quiet period is left out, a dashed line down the charts. (Not one on another.)
  g.strokeStyle = col.muted;
  g.lineWidth = 1;
  g.setLineDash([2, 4]);
  let cutX = -Infinity;
  for (const { at } of cuts()) {
    const x = Math.round(sxAt(at)) + 0.5;
    if (x - cutX < 4) continue;
    cutX = x;
    g.beginPath();
    for (const { top, bottom } of view.panels) {
      g.moveTo(x, top);
      g.lineTo(x, bottom);
    }
    g.stroke();
  }
  g.setLineDash([]);
  g.fillStyle = css("--page");
  g.globalAlpha = 0.5;
  g.fillRect(x0, laneY + 3, pw, L.lane - 6);
  g.globalAlpha = 1;
  g.save();
  g.beginPath();
  g.rect(x0, 0, pw, h);
  g.clip();
  view.events = [];
  for (const [a, b0, kind] of state.info.events) {
    const b = b0 ?? state.info.now;
    if (b < t0 || a > t1) continue;
    // One that is left out with a quiet period, but for a few seconds at its ends.
    const kept = lengthOf([a, b]);
    if (kept < 5 && kept < (b - a) / 2) continue;
    const color = css((EVENTS[kind] || EVENTS.screen_off).color);
    const xa = Math.max(x0, sx(a)),
      xb = Math.min(x1, Math.max(sx(b), sx(a) + 2));
    g.globalAlpha = 0.16;
    g.fillStyle = color;
    g.fillRect(xa, firstTop, xb - xa, plotsBottom - firstTop);
    g.globalAlpha = 0.9;
    g.fillRect(Math.round(xa), firstTop, 1, plotsBottom - firstTop);
    g.globalAlpha = 1;
    g.fillRect(xa, laneY + 3, Math.max(3, xb - xa), L.lane - 6);
    view.events.push({ a, b, kind, xa, xb: Math.max(xb, xa + 3), on: b0 == null, color });
  }
  // The names, once all the blocks are drawn: a name is left out where it would lie over the
  // block of another event, or over a name already written. The tooltip has it all the same.
  const written = []; // The spans [from, to] of the names written beside their blocks.
  // Whether nothing is between `from` and `to`: no block from the `first` on (but for the
  // event's own, `self`), and no name.
  const clear = (from, to, first, self) => {
    for (let k = first; k < view.events.length; k++) {
      const o = view.events[k];
      if (k !== self && o.xb > from && o.xa < to) return false;
    }
    return written.every((s) => s[1] <= from || s[0] >= to);
  };
  g.font = "600 11px system-ui, sans-serif";
  view.events.forEach((e, i) => {
    const name = `${(EVENTS[e.kind] || { name: e.kind }).name} ${dur(e.b - e.a)}`;
    const nameW = g.measureText(name).width;
    const y = laneY + L.lane / 2 + 0.5;
    if (nameW + 10 < e.xb - e.xa) {
      // In its block, unless a block drawn after it covers the name.
      if (!clear(e.xa + 3, e.xa + 7 + nameW, i + 1, i)) return;
      g.fillStyle = col.text1;
      g.textAlign = "left";
      g.fillText(name, e.xa + 5, y);
      return;
    }
    // Too narrow for its name: next to it, in its colour, to the right or else to the left.
    for (const right of [true, false]) {
      const from = right ? e.xb + 3 : e.xa - 9 - nameW,
        to = from + nameW + 6;
      if (from < x0 || to > x1 || !clear(from, to, 0, i)) continue;
      g.fillStyle = e.color;
      g.textAlign = "left";
      g.fillText(name, from + 3, y);
      written.push([from, to]);
      break;
    }
  });
  g.font = "11px system-ui, sans-serif";
  g.restore();
  g.fillStyle = col.muted;
  g.textAlign = "right";
  g.fillText("Events", x0 - 8, laneY + L.lane / 2);

  // The mode that was recorded in: a lane of its own under the events, a block from each change
  // of it to the next.
  const modeY = laneY + L.lane + L.modeGap;
  g.fillStyle = css("--page");
  g.globalAlpha = 0.5;
  g.fillRect(x0, modeY + 3, pw, L.modeLane - 6);
  g.globalAlpha = 1;
  g.save();
  g.beginPath();
  g.rect(x0, modeY, pw, L.modeLane);
  g.clip();
  g.font = "600 11px system-ui, sans-serif";
  g.textAlign = "left";
  for (const [a, b, mode] of modeSpans()) {
    if (b < t0 || a > t1) continue;
    const xa = Math.max(x0, sx(a)),
      xb = Math.min(x1, sx(b));
    if (lengthOf([a, b]) < 1e-3 && excluding()) continue;
    g.fillStyle = css(MODES[mode].color);
    g.fillRect(xa, modeY + 3, Math.max(1, xb - xa - 1), L.modeLane - 6);
    if (g.measureText(MODES[mode].name).width + 10 < xb - xa) {
      g.fillStyle = col.text1;
      g.fillText(MODES[mode].name, xa + 5, modeY + L.modeLane / 2 + 0.5);
    }
  }
  g.restore();
  g.font = "11px system-ui, sans-serif";
  g.fillStyle = col.muted;
  g.textAlign = "right";
  g.fillText("Mode", x0 - 8, modeY + L.modeLane / 2);
  drawOver();
}

// The crosshair and the zoom being dragged, on the canvas above the charts.
function drawOver() {
  const canvas = $("#over");
  const g = canvas.getContext("2d");
  g.clearRect(0, 0, view.w, view.h);
  if (!view.panels.length) return;
  const top = view.panels[0].top,
    bottom = view.panels[view.panels.length - 1].bottom;
  if (state.drag) {
    const [a, b] = state.drag;
    g.fillStyle = css("--text-1");
    g.globalAlpha = 0.1;
    g.fillRect(Math.min(a, b), top, Math.abs(b - a), bottom - top);
    g.globalAlpha = 1;
    return;
  }
  if (state.hover == null) return;
  const sx = (t) =>
    view.x0 + ((toAxis(t) - view.at0) / (view.at1 - view.at0)) * (view.x1 - view.x0);
  const row = nearest(state.hover);
  const x = Math.round(sx(row ? row[0] + step() / 2 : state.hover)) + 0.5;
  g.strokeStyle = css("--text-2");
  g.lineWidth = 1;
  g.beginPath();
  g.moveTo(x, top);
  g.lineTo(x, bottom);
  g.stroke();
  if (!row) return;
  for (const p of view.panels) {
    for (const s of p.def.series) {
      const v = s.get(row);
      if (isNaN(v) || (p.def.bars && !v)) continue;
      g.fillStyle = css(s.color);
      g.strokeStyle = css("--surface");
      g.lineWidth = 2;
      g.beginPath();
      g.arc(x, p.sy(v), 4, 0, 2 * Math.PI);
      g.fill();
      g.stroke();
    }
  }
}

// The modes that the boot shown was recorded in: [from, to, mode], each until the next one, the
// last until now or the end of the boot's recording.
function modeSpans() {
  const info = state.info,
    list = (info.modes || []).filter((m) => MODES[m[1]]);
  const end = info.current ? info.now : info.last;
  return list.map(([t, mode], i) => [
    t,
    i + 1 < list.length ? list[i + 1][0] : Math.max(end, t),
    mode,
  ]);
}

// The row nearest to time t, if within two steps of it.
function nearest(t) {
  const i = lower(t - step() / 2);
  let best = null;
  for (const j of [i - 1, i]) {
    const r = state.rows[j];
    if (r && (!best || Math.abs(r[0] + step() / 2 - t) < Math.abs(best[0] + step() / 2 - t)))
      best = r;
  }
  return best && Math.abs(best[0] + step() / 2 - t) <= 2 * step() ? best : null;
}

// The series nearest to the pointer, y down the charts, among those of the chart that it is over:
// the one that the tooltip names in bold. None above the charts, over the lanes.
function nearestSeries(row, y) {
  const panels = view.panels;
  if (y == null || !panels.length || y < panels[0].top - L.title) return null;
  const p = panels.find((q) => y < q.bottom + L.gap / 2) || panels[panels.length - 1];
  let best = null,
    least = Infinity;
  for (const s of p.def.series) {
    const v = s.get(row);
    if (isNaN(v)) continue;
    const d = Math.abs(p.sy(v) - y);
    if (d < least) {
      least = d;
      best = s;
    }
  }
  return best;
}

function showTip(ev) {
  const t = state.hover;
  if (t == null || state.drag || state.pan) {
    ui.tip.hide("plot");
    return;
  }
  const row = nearest(t),
    perPx = (view.at1 - view.at0) / (view.x1 - view.x0);
  const here = (view.events || []).filter((e) => t >= e.a && t <= Math.max(e.b, e.a + 2 * perPx));
  let html = `<div class="t">${row ? stamp(row[0]) : stamp(t)}</div>`;
  // Over a lane, what it shows there is named in bold, as the nearest series is over a chart.
  const hy = state.hoverY,
    modeY = L.lane + L.modeGap;
  const overEvents = hy != null && hy < L.lane + L.modeGap / 2;
  const overMode = hy != null && !overEvents && hy < modeY + L.modeLane + L.laneGap / 2;
  for (const e of here) {
    const ev2 = EVENTS[e.kind] || { name: e.kind, color: "--ev-screen_off" };
    html += `<div class="r${overEvents ? " near" : ""}" style="--c: var(${ev2.color})"><span><span class="key-band" style="--c: var(${ev2.color})"></span>${ev2.name}</span><span>${e.on ? "for " + dur(e.b - e.a) + " so far" : dur(e.b - e.a)}</span></div>`;
  }
  // By the line of a quiet period left out: how long it was, and what it was, if that is known.
  const at = toAxis(t),
    off = (c) => Math.abs(c.at - at);
  const cut = cuts().reduce(
    (a, c) => (off(c) <= 4 * perPx && (!a || off(c) < off(a)) ? c : a),
    null,
  );
  if (cut) {
    const kinds = new Set();
    for (const [a, b, kind] of state.info.events)
      if (kind !== "provision" && a < cut.to - 1 && (b ?? state.info.now) > cut.from + 1)
        kinds.add((EVENTS[kind] || { name: kind }).name.toLowerCase());
    html += `<div class="w">Left out here: ${dur(cut.to - cut.from)}${kinds.size ? ` (${[...kinds].map(esc).join("; ")})` : ""}</div>`;
  }
  const mode = modeSpans().find((m) => t >= m[0] && t < m[1]);
  if (mode)
    html += `<div class="r${overMode ? " near" : ""}" style="--c: var(${MODES[mode[2]].color})"><span><span class="key-band" style="--c: var(${MODES[mode[2]].color})"></span>Recording mode</span><span>${MODES[mode[2]].name}</span></div>`;
  if (row) {
    const near = nearestSeries(row, state.hoverY);
    for (const p of view.panels) {
      for (const s of p.def.series) {
        const v = (s.tipGet || s.get)(row);
        if (isNaN(v)) continue;
        html += `<div class="r${s === near ? " near" : ""}" style="--c: var(${s.color})"><span><span class="key-dot" style="--c: var(${s.color})"></span>${s.tip || s.name}</span><span>${s.fmt(v, row)}</span></div>`;
      }
    }
    const c = state.cols;
    html += `<div class="w">${num(row[c.frames])} frames over ${num(row[c.refreshes])} refreshes${row[c.clock] > 0 ? ", frame times on " + CLOCKS[row[c.clock]] : ""}</div>`;
  } else if (!here.length) {
    html += `<div class="w">Nothing recorded here${mode && mode[2] === "efficient" ? ": the machine was idle, or the screen off" : ""}.</div>`;
  }
  // (The pages' own tip, ui.tip: by the mouse, on whole pixels of the screen.)
  ui.tip.html(ev.clientX, ev.clientY, "plot", html);
}

function wirePointer() {
  const over = $("#over");
  // The place on the axis (see toAxis) at x.
  const atX = (x) => view.at0 + ((x - view.x0) / (view.x1 - view.x0)) * (view.at1 - view.at0);
  const xOf = (ev) =>
    Math.max(view.x0, Math.min(view.x1, ev.clientX - over.getBoundingClientRect().left));
  over.addEventListener("pointermove", (ev) => {
    const x = xOf(ev);
    if (state.pan) {
      // The time that was grabbed stays under the pointer.
      const { at0, at1 } = state.pan;
      // Not for the few pixels that a click or a double-click moves.
      if (!state.pan.moved && Math.abs(x - state.pan.x) < 4) return;
      state.pan.moved = true;
      state.hover = null;
      zoomTo(at0 - ((x - state.pan.x) / (view.x1 - view.x0)) * (at1 - at0), at1 - at0);
      return;
    }
    if (state.drag) state.drag[1] = x;
    state.hover = toTime(atX(x));
    state.hoverY = ev.clientY - over.getBoundingClientRect().top;
    drawOver();
    showTip(ev);
  });
  // The wheel zooms in and out around the time under the pointer. Sideways (a touchpad's
  // two fingers, or with Shift), it pans.
  over.addEventListener(
    "wheel",
    (ev) => {
      ev.preventDefault();
      const unit = ev.deltaMode === 1 ? 40 : ev.deltaMode === 2 ? 800 : 1;
      // The span as it is now, not as last drawn: several events come between two frames.
      const [v0, v1] = span().map(toAxis);
      const width = v1 - v0;
      const sideways =
        Math.abs(ev.deltaX) > Math.abs(ev.deltaY) ? ev.deltaX : ev.shiftKey ? ev.deltaY : 0;
      ui.tip.hide("plot");
      if (sideways) {
        zoomTo(v0 + ((sideways * unit) / (view.x1 - view.x0)) * width, width);
        return;
      }
      let k = Math.exp(Math.max(-1, Math.min(1, ev.deltaY * unit * 0.0015)));
      const t = v0 + ((xOf(ev) - view.x0) / (view.x1 - view.x0)) * width;
      // No closer than zoomTo's least span (ten rows), and at that, zooming in does nothing: it
      // would move the span towards the pointer at the width that it has.
      if (k < 1) {
        const from = t - (t - v0) * k;
        const least = resFor(spanAt(from, from + width * k)) === "min" ? 600 : 10;
        if (width * k < least) k = Math.min(1, least / width);
        if (k === 1) return;
      }
      state.hover = null;
      zoomTo(t - (t - v0) * k, width * k);
    },
    { passive: false },
  );
  over.addEventListener("pointerleave", () => {
    state.hover = null;
    drawOver();
    ui.tip.hide("plot");
  });
  over.addEventListener("pointerdown", (ev) => {
    if (ev.button !== 0) return;
    over.setPointerCapture(ev.pointerId);
    ui.tip.hide("plot");
    // A drag pans through the boot or marks a span to zoom in on, as the tool picked above the
    // charts. With Shift, the other of the two.
    if ((state.tool === "select") !== ev.shiftKey) state.drag = [xOf(ev), xOf(ev)];
    else {
      state.pan = { x: xOf(ev), at0: view.at0, at1: view.at1 };
      over.classList.add("panning");
    }
  });
  const endPan = () => {
    state.pan = null;
    over.classList.remove("panning");
  };
  over.addEventListener("pointercancel", () => {
    endPan();
    state.drag = null;
    drawOver();
  });
  over.addEventListener("pointerup", () => {
    if (state.pan) {
      endPan();
      return;
    }
    if (!state.drag) return;
    const [a, b] = state.drag;
    state.drag = null;
    if (Math.abs(b - a) > 6) {
      zoomTo(atX(Math.min(a, b)), Math.abs(atX(b) - atX(a)));
    } else drawOver();
  });
  over.addEventListener("dblclick", () => {
    state.zoom = null;
    render();
  });
  $("#unzoom").addEventListener("click", () => {
    state.zoom = null;
    render();
  });
}

// ---- Histograms ----

// Bars on a log axis, so that a few stray frames show next to thousands of good ones.
function drawBars(
  canvas,
  bars,
  xTitle,
  counted = "frames",
  none = "Nothing recorded in this span",
) {
  const box = canvas.parentElement;
  const w = box.clientWidth,
    h = box.clientHeight;
  const g = setup(canvas, w, h);
  const m = { l: 50, r: 10, t: 22, b: 40 };
  const pw = w - m.l - m.r,
    ph = h - m.t - m.b;
  const total = bars.reduce((a, b) => a + b.n, 0);
  const max = Math.max(10, ...bars.map((b) => b.n));
  const top = Math.ceil(Math.log10(max));
  const sy = (n) =>
    n > 0 ? m.t + ph - (Math.max(0, Math.log10(n)) / top) * (ph - 6) - 6 : m.t + ph;
  g.font = "11px system-ui, sans-serif";
  g.textBaseline = "middle";
  g.lineWidth = 1;
  for (let e = 0; e <= top; e++) {
    const yy = Math.round(sy(10 ** e)) + 0.5;
    g.strokeStyle = css("--grid");
    g.beginPath();
    g.moveTo(m.l, yy);
    g.lineTo(w - m.r, yy);
    g.stroke();
    g.fillStyle = css("--muted");
    g.textAlign = "right";
    g.fillText(e < 4 ? num(10 ** e) : `10^${e}`, m.l - 8, yy);
  }
  g.strokeStyle = css("--axis");
  g.beginPath();
  g.moveTo(m.l, m.t + ph + 0.5);
  g.lineTo(w - m.r, m.t + ph + 0.5);
  g.stroke();
  const bw = pw / bars.length;
  const labelEvery = Math.ceil(bars.length / Math.max(1, Math.floor(pw / 46)));
  bars.forEach((b, i) => {
    const x = m.l + i * bw;
    if (b.n > 0) {
      g.fillStyle = css(b.color);
      const yy = sy(b.n);
      g.fillRect(x + Math.max(1, bw * 0.12), yy, bw - 2 * Math.max(1, bw * 0.12), m.t + ph - yy);
      if (bw > 34) {
        g.fillStyle = css("--text-2");
        g.textAlign = "center";
        // Its share where that is 1 % or more, its count where it is a few among many.
        g.fillText(b.n < 0.01 * total ? num(b.n) : pct(b.n, total), x + bw / 2, yy - 9);
      }
    }
    if (b.label != null && (i % labelEvery === 0 || bars.length <= 6)) {
      g.fillStyle = css("--muted");
      g.textAlign = b.edge ? "center" : "center";
      g.fillText(b.label, b.edge ? x : x + bw / 2, m.t + ph + 12);
    }
  });
  g.fillStyle = css("--muted");
  g.textAlign = "center";
  g.fillText(total ? xTitle : none, m.l + pw / 2, h - 8);
  g.textAlign = "right";
  g.fillText(counted, m.l - 8, 8);
}

function drawHists(T) {
  // Ten bins, labelled at their left edges. Under 0.5 is the choppy half.
  drawBars(
    $("#hist-smooth"),
    T.feels.map((n, i) => ({
      n,
      label: (i / 10).toString(),
      edge: true,
      color: i < 5 ? "--critical" : "--series",
    })),
    "How smooth each second felt: 0 choppy, 1 smooth",
    "seconds",
    T.rows ? "No second of this span is rated: it was recorded before they were" : undefined,
  );
  drawBars(
    $("#hist-gaps"),
    T.gaps.map((n, i) => ({
      n,
      label: i === 4 ? "5+" : String(i + 1),
      color: i === 0 ? "--series" : "--critical",
    })),
    "Refresh periods between one frame and the next",
  );
  // 22 bins: under -1 ms, twenty of 0.1 ms, 1 ms and over. Labelled at their left edges.
  drawBars(
    $("#hist-errs"),
    T.errs.map((n, i) => {
      const lo = -1 + (i - 1) * 0.1;
      const off = i === 0 || i === 21 || lo < -0.5 - 1e-9 || lo >= 0.5 - 1e-9;
      return {
        n,
        label: i === 0 ? "<" : (+lo.toFixed(1)).toString(),
        edge: i > 0,
        color: off ? "--critical" : "--series",
      };
    }),
    "ms from the refresh grid (red: over 0.5 ms off)",
  );
}

// ---- Gaps, boots ----

function renderGaps() {
  const [t0, t1] = span();
  const listed = state.gaps.filter(
    (g) => g[0] >= t0 && g[0] <= t1 && g[4] === "skip" && !isExcludedTime(g[0]),
  );
  setText(
    $("#gaps-card summary"),
    `Gaps that skipped refreshes (${num(listed.length)} listed in this span)`,
  );
  setText(
    $("#gaps-note"),
    listed.length > 300
      ? "The latest 300. At most 60 are listed for each minute."
      : "At most 60 are listed for each minute.",
  );
  if (!$("#gaps-card").open) return;
  const rows = listed
    .slice(-300)
    .reverse()
    .map(
      (g) =>
        `<tr data-key="${g[0]}"><td>${stamp(g[0])}</td><td class="num">${ms(g[1])}</td><td class="num">${num(g[2])}</td><td class="dim">${g[3] ? "mouse moving" : ""}</td></tr>`,
    );
  setHTML(
    $("#gaps"),
    '<tbody><tr><th>When</th><th class="num">Time between the frames</th><th class="num">Refreshes skipped</th><th></th></tr>' +
      (rows.join("") || '<tr><td class="dim" colspan="4">None.</td></tr>') +
      "</tbody>",
  );
}

// ---- The bar of controls ----

const RANGES = {
  300: "last 5 minutes",
  1800: "last 30 minutes",
  3600: "last 60 minutes",
  7200: "last 2 hours",
  21600: "last 6 hours",
  43200: "last 12 hours",
  86400: "last day",
  0: "whole boot",
};
const UPDATES = {
  1: "second",
  5: "5 seconds",
  10: "10 seconds",
  30: "30 seconds",
  60: "minute",
  300: "5 minutes",
  0: "never",
};
const BOOT_ICON = '<path d="M10 3v6.500"/><path d="M6 5.200a6.300 6.300 0 1 0 8 0"/>',
  RANGE_ICON = '<circle cx="10" cy="10" r="7"/><path d="M10 6v4l2.800 1.800"/>',
  EVERY_ICON =
    '<path d="M5.500 3h9M5.500 17h9M6.500 3c0 4 7 5.500 7 14M13.500 3c0 4-7 5.500-7 14"/>',
  MODE_ICON =
    '<circle cx="10" cy="10" r="6.5"/><circle cx="10" cy="10" r="2.5" fill="currentColor" stroke="none"/>';
const bootName = (b) => stamp(b.meta.booted || b.first) + (b.current ? " (running)" : "");

// A dropdown of the bar: its icon, what it is of (`lead`) and the one chosen, `chosen()`; its
// entries are `options()`, [value, label], of which `pick` gets the value. `show()` shows
// the one chosen again, and only touches the page if that is another.
function barList(id, { icon, lead, tip, options, chosen, value, pick, most }) {
  const face = () => ({
    html:
      ui.lineIcon(icon) + `<span class="lead">${lead}</span><span>${esc(chosen() || "–")}</span>`,
    label: `${lead}: ${chosen() || "–"}`,
  });
  const list = ui.dropdown($(id), {
    label: lead,
    tip,
    face,
    most,
    items: () =>
      options().map(([key, label]) => ({
        label,
        selected: key === value(),
        run: () => pick(key),
      })),
  });
  let said = face().html;
  return {
    show() {
      const now = face().html;
      if (now === said) return;
      said = now;
      list.show();
    },
  };
}

// (An object's keys that are numbers go by size: "whole boot" and "never", 0, are put last.)
const byLength = (names) =>
  Object.entries(names)
    .map(([key, name]) => [+key, name])
    .sort((a, b) => (a[0] || Infinity) - (b[0] || Infinity));

const bars = {
  boot: barList("#boot", {
    icon: BOOT_ICON,
    lead: "Boot",
    tip: "The boot to show",
    most: 12,
    options: () => state.boots.map((b) => [b.id, bootName(b)]),
    value: () => state.boot,
    chosen: () => state.boots.filter((b) => b.id === state.boot).map(bootName)[0],
    pick: (id) => {
      const b = state.boots.find((x) => x.id === id);
      pick(id, b && b.current ? HOUR : 0);
    },
  }),
  range: barList("#range", {
    icon: RANGE_ICON,
    lead: "Show",
    tip: "How much of the boot to show, up to its latest",
    options: () => byLength(RANGES),
    // A zoomed-in span is none of the list's; picking one of them again leaves it.
    value: () => (state.zoom ? null : state.preset),
    chosen: () => (state.zoom ? "a zoomed-in span" : RANGES[state.preset]),
    pick: (preset) => {
      // The rows of all of them are here already.
      state.preset = preset;
      state.zoom = null;
      const kept = ui.cookie("refresh_stats");
      kept.write({ ...kept.read(), preset });
      if (state.info) render();
    },
  }),
  every: barList("#every", {
    icon: EVERY_ICON,
    lead: "Update every",
    tip: "How often to load what was recorded since",
    options: () => byLength(UPDATES),
    value: () => state.every,
    chosen: () => UPDATES[state.every],
    pick: (every) => {
      state.every = every;
      const kept = ui.cookie("refresh_stats");
      kept.write({ ...kept.read(), every });
      schedule();
      render();
    },
  }),
  mode: barList("#mode", {
    icon: MODE_ICON,
    lead: "Record",
    tip: "When to record screen refreshes on this machine (always, efficient while in use, or off)",
    options: () => [
      ["always", "always"],
      ["efficient", "efficient"],
      ["off", "off"],
    ],
    value: () => state.mode,
    chosen: () => state.mode || "–",
    pick: async (mode) => {
      try {
        const r = await fetch("/api/mode", {
          method: "POST",
          headers: { "Content-Type": "application/json" },
          body: JSON.stringify({ mode }),
        });
        if (!r.ok) throw new Error(`/api/mode: ${r.status}`);
        state.mode = mode;
        if (state.info) state.info.mode = mode;
        bars.mode.show();
        render();
      } catch (e) {
        fail(e);
      }
    },
  }),
};

function driverOf(meta) {
  const d = (meta.display_drivers || []).join(", ") || "–";
  return meta.nvidia && d.includes("nvidia") ? `${d} ${meta.nvidia}` : d;
}

function renderBoots() {
  const head =
    '<tr><th>Booted</th><th>Recorded until</th><th class="num">Frames watched for</th><th>Kernel</th><th>Screen on</th>' +
    '<th class="num">Refreshes</th><th class="num">Skipped</th><th class="num">Longest gap</th><th>Frame time clock</th><th class="num">Events</th></tr>';
  const rows = state.boots.map((b) => {
    const T = b.totals || {};
    const skip = T.refreshes ? T.skipped / T.refreshes : 0;
    const level = !T.refreshes
      ? "none"
      : T.clock > 0 || skip >= 0.01
        ? "bad"
        : skip >= 0.001
          ? "warn"
          : "good";
    return (
      `<tr class="pick${b.id === state.boot ? " shown" : ""}" data-key="${esc(b.id)}" data-boot="${esc(b.id)}" tabindex="0">` +
      `<td><span class="tag">${dot(level)}${stamp(b.meta.booted || b.first)}${b.current ? " (running)" : ""}</span></td>` +
      `<td>${b.current ? "now" : stamp(b.last)}</td>` +
      `<td class="num">${T.span ? dur(T.span) : "–"}</td><td>${esc(b.meta.kernel || "–")}</td><td>${esc(driverOf(b.meta))}</td>` +
      `<td class="num">${num(T.refreshes || 0)}</td><td class="num">${T.refreshes ? `${num(T.skipped)} (${pct(T.skipped, T.refreshes)})` : "–"}</td>` +
      `<td class="num">${T.worst_ms ? ms(T.worst_ms) : "–"}</td><td>${T.refreshes ? (T.clock > 0 ? CLOCKS[T.clock] : "CLOCK_MONOTONIC") : "–"}</td>` +
      `<td class="num">${num(b.event_count ?? 0)}</td></tr>`
    );
  });
  setHTML(
    $("#boots"),
    "<tbody>" +
      head +
      (rows.join("") || '<tr><td class="dim" colspan="10">No boots recorded yet.</td></tr>') +
      "</tbody>",
  );
  bars.boot.show();
}

function renderMeta() {
  const info = state.info,
    m = info.meta;
  const parts = [
    m.host,
    m.kernel && "kernel " + m.kernel,
    "screen on " + driverOf(m),
    ...(m.cmdline || []),
  ].filter(Boolean);
  if (info.mode) parts.push("recording mode: " + info.mode);
  if (m.nvidia_patches)
    parts.push(
      "driver patched with " + m.nvidia_patches.replace(/-[0-9a-f]{12}$/, "").replace(/\+/g, ", "),
    );
  setText($("#meta"), parts.join(" · "));
  setText(
    $("#span-note"),
    `The boot of ${stamp(m.booted || info.first)}, one point per ${state.res === "sec" ? "second" : "minute"}.`,
  );
  // Always there, zoomed in or not, so that zooming doesn't add a line.
  const [s0, s1] = span(),
    length = lengthOf([s0, s1]);
  let filterNote = "",
    dropped = 0;
  if (filterActive()) {
    const names = [];
    if (state.filter.alt_tab) names.push("Alt+Tab");
    if (state.filter.desktop_switch) names.push("desktop switches");
    const rawInSpan = lowerIn(state.data.sec, s1) - lowerIn(state.data.sec, s0);
    const keptInSpan = lowerIn(state.filtered.sec, s1) - lowerIn(state.filtered.sec, s0);
    dropped = Math.max(0, rawInSpan - keptInSpan);
    filterNote = `, excluding ${names.join(" & ")}` + (dropped ? ` (${dur(dropped)})` : "");
  }
  const quietLeft = Math.max(0, s1 - s0 - length - dropped);
  setText(
    $("#zoom-note"),
    `${state.zoom ? "Zoomed in on" : "Showing"} ${dur(length)}${state.quiet === "exclude" ? " recorded" : ""}, ` +
      `from ${fromTo([s0, s1], true)}` +
      (quietLeft >= 1 ? `, without ${dur(quietLeft)} of quiet periods` : "") +
      filterNote +
      ".",
  );
  bars.range.show();
  bars.mode.show();
  $("#unzoom").disabled = !state.zoom;
}

// The parts whose text follows the span shown (and so wraps onto more or fewer lines, or is
// left out where nothing was recorded) keep the tallest height they had since the boot or the
// window's width was last changed: zooming and panning must not change the height of the page,
// which would move the charts under the pointer and the scrollbar.
const held = new Map();
function holdHeights() {
  for (const el of document.querySelectorAll(".verdict-head, #tiles, .row-head")) {
    // Only clear minHeight after a reset (resize / boot switch / filter change), never on routine
    // 5 s updates: clearing minHeight before reading offsetHeight causes a synchronous shrink
    // reflow that clamps window.scrollY upward when scrolled down.
    if (!held.has(el)) el.style.minHeight = "";
    const h = Math.max(held.get(el) || 0, el.offsetHeight);
    held.set(el, h);
    el.style.minHeight = h + "px";
  }
}

function render() {
  if (!state.info) return;
  const [t0, t1] = span();
  const T = totals(t0, t1);
  view.totals = T;
  renderMeta();
  renderVerdict(T);
  drawTimeline();
  drawHists(T);
  renderGaps();
  renderBoots();
  holdHeights();
  keepView();
}

// ---- Loading ----

// The view is kept for the tab (sessionStorage), so that loading the page again in it (Ctrl+R)
// shows what it showed: the boot, the span picked or zoomed in on, and whether that span
// reached the latest rows, in which case it does again, as long as it was. A new tab starts
// with the usual view. So is how far down the page is scrolled (noted when the page is left):
// the browser's own way of putting that back is off, as it does so before the page has its
// charts, at their full height, and ends up elsewhere.
const VIEW = "refresh_stats.view",
  SCROLL = "refresh_stats.scroll";
history.scrollRestoration = "manual";
addEventListener("pagehide", () => {
  try {
    sessionStorage.setItem(SCROLL, String(scrollY));
  } catch (e) {
    /* Not needed */
  }
});
let restore = null; // The view to show again, until the first rows of its boot are here.

function keepView() {
  if (!state.info || restore) return;
  const z = state.zoom,
    end = fullSpan()[1];
  const view = {
    boot: state.boot,
    preset: state.preset,
    zoom: z,
    follow: !!z && lengthOf([z[1], end]) <= Math.max(2, lengthOf(z) / 500),
  };
  try {
    sessionStorage.setItem(VIEW, JSON.stringify(view));
  } catch (e) {
    /* Not needed */
  }
}

function keptView() {
  try {
    const v = JSON.parse(sessionStorage.getItem(VIEW));
    if (!v || typeof v.boot !== "string" || !isFinite(v.preset)) return null;
    const z = v.zoom;
    if (!(Array.isArray(z) && z.length === 2 && isFinite(z[0]) && isFinite(z[1]) && z[0] < z[1]))
      v.zoom = null;
    return v;
  } catch (e) {
    return null;
  }
}

// Called once the rows of the boot are here: the span of the view to show again.
function restoreView(boot) {
  const v = restore;
  restore = null;
  if (!v || v.boot !== boot || !v.zoom) return;
  const [first, end] = fullSpan(),
    last = toAxis(end);
  const z = v.follow ? spanAt(last - lengthOf(v.zoom), last) : v.zoom;
  if (z[1] > first && z[0] < end && lengthOf(z) > 0) state.zoom = z;
}

function fail(e) {
  const box = $("#error");
  setText(box, e ? `Can't load the recordings: ${e.message}` : "");
  box.hidden = !e;
}

// Fetch the rows after the ones here (all of them when `fresh`) and draw. One update at a time:
// two at once (the timer's and the one when the tab is shown again) would both ask for the rows
// after the same one and add them twice, out of time order.
let updating = Promise.resolve();
function update(fresh) {
  const run = updating.catch(() => {}).then(() => load(fresh));
  updating = run;
  return run;
}

async function load(fresh) {
  const boot = state.boot;
  if (!boot) return;
  // A zoomed-in span that reaches the latest row moves along with the rows that come, keeping its
  // length: the data's end before this update, and whether the span is at it (within a pixel).
  const endBefore = !fresh && state.info ? toAxis(fullSpan()[1]) : null;
  const follow =
    state.zoom &&
    endBefore != null &&
    toAxis(state.zoom[1]) >=
      endBefore - Math.max(1, lengthOf(state.zoom) / Math.max(1, view.x1 - view.x0));
  const gapsSince = fresh || !state.gaps.length ? 0 : state.gaps[state.gaps.length - 1][0];
  const switchesSince =
    fresh || !state.switches.length ? 0 : state.switches[state.switches.length - 1][0];
  // Both kinds of rows, the listed gaps and switches with the first.
  const [info, byMinute] = await Promise.all(
    ["sec", "min"].map((res) => {
      const rows = state.data[res];
      const since = fresh || !rows.length ? 0 : rows[rows.length - 1][0];
      return api(
        `/api/update?boot=${encodeURIComponent(boot)}&res=${res}&since=${since}&gaps_since=${res === "sec" ? gapsSince : 1e12}&switches_since=${res === "sec" ? switchesSince : 1e12}`,
      );
    }),
  );
  if (boot !== state.boot) return; // Another boot was picked meanwhile.
  for (const [res, answer] of [
    ["sec", info],
    ["min", byMinute],
  ]) {
    const parsed = parse(answer.rows);
    if (parsed.header.length) state.cols = Object.fromEntries(parsed.header.map((n, i) => [n, i]));
    // Only rows after the last one here, as asked for: the rows stay in time order.
    const have = state.data[res],
      after = have.length ? have[have.length - 1][0] : -Infinity;
    state.data[res] = fresh ? parsed.rows : have.concat(parsed.rows.filter((r) => r[0] > after));
  }
  const gaps = info.gaps
    .split("\n")
    .slice(1)
    .filter(Boolean)
    .map((l) => {
      const f = l.split(",");
      return [+f[0], +f[1], +f[2], +f[3], f[4]];
    });
  const gapsAfter = state.gaps.length ? state.gaps[state.gaps.length - 1][0] : -Infinity;
  state.gaps = fresh ? gaps : state.gaps.concat(gaps.filter((g) => g[0] > gapsAfter));
  const switches = (info.switches || "")
    .split("\n")
    .slice(1)
    .filter(Boolean)
    .map((l) => {
      const f = l.split(",");
      return [+f[0], +f[1], f[2]];
    });
  const switchesAfter = state.switches.length ? state.switches[state.switches.length - 1][0] : -Infinity;
  state.switches = fresh
    ? switches
    : state.switches.concat(switches.filter((s) => s[0] > switchesAfter));
  // By the second, only so many rows are kept: the file has some more until it is next cut.
  if (state.data.sec.length > KEEP_SECONDS) state.data.sec = state.data.sec.slice(-KEEP_SECONDS);
  delete info.rows;
  delete info.gaps;
  delete info.switches;
  state.info = info;
  if (info.mode) state.mode = info.mode;
  applyFilters();
  findParts();
  if (restore) restoreView(boot);
  if (follow && state.zoom) {
    const [z0, z1] = state.zoom.map(toAxis),
      moved = toAxis(fullSpan()[1]) - z1;
    if (moved > 0) state.zoom = spanAt(z0 + moved, z1 + moved);
  }
  const mine = state.boots.find((b) => b.id === boot);
  if (mine)
    Object.assign(mine, {
      totals: info.totals,
      last: info.last,
      meta: info.meta,
      event_count: info.event_count,
    });
  fail(null);
  render();
}

async function loadBoots() {
  const data = await api("/api/boots");
  state.boots = data.boots;
  if (!state.boot || !state.boots.some((b) => b.id === state.boot)) {
    const first = state.boots.find((b) => b.current) || state.boots[0];
    state.boot = first ? first.id : null;
  }
  if (!state.boots.length) {
    setText($("#meta"), "Nothing recorded yet.");
    fail(
      new Error(
        "nothing is recorded yet. Start the recording with: systemctl --user enable --now refresh-monitor",
      ),
    );
    renderBoots();
  }
}

// Whether the page is in use: its tab shows, in the window that has the keyboard. While it is
// not, nothing is asked and nothing is drawn (the server then stops). Back in use, it catches up
// (see resume): the view is the one it was left with, with what came since, as it would be now
// had the page been in use all along.
const watched = ui.inUse;

function schedule() {
  clearTimeout(state.timer);
  if (!state.every || !watched()) return;
  state.timer = setTimeout(async () => {
    // Only the running boot changes.
    if (state.info && state.info.current && watched()) {
      try {
        await update(false);
      } catch (e) {
        fail(e);
      }
    }
    schedule();
  }, state.every * 1000);
}

// The list of boots again now and then: a new boot's first minute, an earlier boot's totals.
const BOOTS_EVERY = 60000;
let bootsAt = 0,
  bootsTimer = 0;
function scheduleBoots() {
  clearTimeout(bootsTimer);
  if (!watched()) return;
  bootsTimer = setTimeout(
    async () => {
      bootsAt = Date.now();
      try {
        await loadBoots();
        renderBoots();
      } catch (e) {
        /* The next round tries again. */
      }
      scheduleBoots();
    },
    Math.max(0, bootsAt + BOOTS_EVERY - Date.now()),
  );
}

// The page is in use again, or no more: the rows that came meanwhile (update takes them from
// where the ones here end, and moves a span that followed them along), the boots if their turn
// has passed, and the timers on or off.
function resume() {
  if (watched() && state.info && state.info.current && state.every) update(false).catch(fail);
  schedule();
  scheduleBoots();
}

async function pick(boot, preset) {
  state.boot = boot;
  state.preset = preset;
  state.zoom = null;
  held.clear();
  state.data = { sec: [], min: [] };
  state.filtered = { sec: [], min: [] };
  state.gaps = [];
  state.switches = [];
  state.excludedSpans = [];
  state.droppedSpans = [];
  parts = [];
  try {
    await update(true);
  } catch (e) {
    fail(e);
  }
}

async function main() {
  // All page options (except boot, which always opens to the current boot) are kept in a cookie.
  const kept = ui.cookie("refresh_stats");
  const savedPrefs = kept.read();
  const savedEvery = savedPrefs.every ?? localStorage.getItem("refresh_stats.every");
  if (savedEvery !== undefined && savedEvery !== null && !isNaN(+savedEvery))
    state.every = +savedEvery;
  if (savedPrefs.preset !== undefined && Object.prototype.hasOwnProperty.call(RANGES, savedPrefs.preset))
    state.preset = +savedPrefs.preset;
  bars.every.show();
  bars.range.show();
  setQuiet(savedPrefs.quiet);
  setFilter("alt_tab", !!savedPrefs.exclude_alt_tab);
  setFilter("desktop_switch", !!savedPrefs.exclude_desktop_switch);
  $("#quiet").addEventListener("click", () => {
    setQuiet(state.quiet === "exclude" ? "include" : "exclude");
    kept.write({ ...kept.read(), quiet: state.quiet });
  });
  $("#exclude-switches").addEventListener("click", (ev) => {
    const b = ev.target.closest("button");
    if (!b || !b.dataset.filter) return;
    const kind = b.dataset.filter;
    setFilter(kind, !state.filter[kind]);
    kept.write({ ...kept.read(), [`exclude_${kind}`]: state.filter[kind] });
  });
  // Now, whatever the updates are set to: the rows since the last ones, and the list of boots.
  $("#refresh").addEventListener("click", async (ev) => {
    const button = ev.currentTarget;
    if (button.disabled) return;
    button.disabled = true;
    button.classList.add("busy");
    try {
      await loadBoots();
      await update(false);
    } catch (e) {
      fail(e);
    }
    button.classList.remove("busy");
    button.disabled = false;
    schedule(); // The next update a full interval from now.
  });
  const open = (ev) => {
    const tr = ev.target.closest("tr.pick");
    if (!tr || (ev.type === "keydown" && ev.key !== "Enter")) return;
    const b = state.boots.find((x) => x.id === tr.dataset.boot);
    pick(tr.dataset.boot, b && b.current ? state.preset : 0);
    window.scrollTo({ top: 0 });
  };
  $("#boots").addEventListener("click", open);
  $("#boots").addEventListener("keydown", open);
  $("#gaps-card").addEventListener("toggle", renderGaps);
  wirePointer();
  const setTool = (tool) => {
    state.tool = tool === "select" ? "select" : "pan";
    ui.press("tool", "tool", state.tool);
    $("#over").classList.toggle("pans", state.tool === "pan");
  };
  setTool(savedPrefs.tool ?? localStorage.getItem("refresh_stats.tool"));
  $("#tool").addEventListener("click", (ev) => {
    const b = ev.target.closest("button");
    if (!b) return;
    setTool(b.dataset.tool);
    kept.write({ ...kept.read(), tool: state.tool });
  });
  let resizing = null;
  window.addEventListener("resize", () => {
    clearTimeout(resizing);
    resizing = setTimeout(() => {
      held.clear();
      render();
    }, 80);
  });
  document.addEventListener("visibilitychange", resume);
  window.addEventListener("focus", resume);
  window.addEventListener("blur", resume);
  try {
    // ?boot=ID opens on that boot; otherwise always open to the current boot.
    const asked = new URLSearchParams(location.search).get("boot");
    if (asked) Object.assign(state, { boot: asked, preset: 0 });
    else restore = keptView();
    await loadBoots();
    if (restore && restore.boot !== state.boot) restore = null; // Only restore zoom for the current boot.
    const again = !!restore;
    bootsAt = Date.now();
    if (state.boot) await update(true);
    if (again) scrollTo(0, +sessionStorage.getItem(SCROLL) || 0);
  } catch (e) {
    fail(e);
  }
  schedule();
  scheduleBoots();
}

ui.tabIcon();
main();
