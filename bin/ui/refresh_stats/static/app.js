// Refresh stats page: draws what collector.py recorded (see server.py) on canvases, no libraries,
// so it works offline and stays quick with ten hours of per-second rows. It keeps the rows it has
// and only asks the server for the ones after them.
'use strict';

const $ = (sel, root = document) => root.querySelector(sel);
const esc = s => String(s ?? '').replace(/[&<>"]/g, c => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]));
const css = name => getComputedStyle(document.documentElement).getPropertyValue(name).trim();

const HOUR = 3600;
const KEEP_SECONDS = 36000; // The rows by the second kept: as many as collector.py keeps.
// The kinds of events: `one` and `many` name a count of them.
const EVENTS = {
  sleep: { name: 'Sleep', color: '--ev-sleep', one: 'sleep', many: 'sleeps' },
  hibernate: { name: 'Hibernation', color: '--ev-hibernate', one: 'hibernation', many: 'hibernations' },
  provision: { name: 'Provision run', color: '--ev-provision', one: 'provision run', many: 'provision runs' },
  screen_off: { name: 'Screen off', color: '--ev-screen_off', one: 'screen-off', many: 'screen-offs' },
  logged_out: { name: 'Logged out', color: '--ev-logged_out', one: 'logout', many: 'logouts' },
};
// The modes of the recording, see collector.py.
const MODES = {
  always: { name: 'Always', color: '--mode-always' },
  efficient: { name: 'Efficient', color: '--mode-efficient' },
  off: { name: 'Off', color: '--mode-off' },
};
const CLOCKS = ['CLOCK_MONOTONIC', 'CLOCK_MONOTONIC_RAW', 'an unknown clock'];

const state = {
  boots: [],        // From /api/boots
  boot: null,       // The boot shown: its id
  preset: 'sec',    // The span shown while not zoomed: 'sec' the last hour, 'min' the whole boot.
  data: { sec: [], min: [] }, // The rows by the second (the last 10 hours with frames) and by
                    // the minute (the whole boot), each an array of numbers, in time order
  // The rows drawn: by the second where the span shown is two hours at most and lies in those
  // kept so, by the minute elsewhere.
  get res() { return resFor(state.zoom); },
  get rows() { return state.data[state.res]; },
  info: null,       // The last /api/update answer, less its rows
  cols: {},         // Column name -> index in a row
  gaps: [],         // The listed gaps: [t, gap_ms, skipped, moving, kind]
  zoom: null,       // [t0, t1] when zoomed in
  every: 5,         // Seconds between updates, 0 for never
  timer: null,
  hover: null,      // The time under the pointer
  drag: null,       // [x0, x1] of a zoom being dragged (with Shift)
  pan: null,        // A drag that pans: where it began, { x, t0, t1 }
  tool: 'pan',      // What a drag over the charts does: 'pan', or 'select' a span to zoom in on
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
  if (s.anchorNode !== an || s.anchorOffset !== a || s.focusNode !== fn || s.focusOffset !== f) s.setBaseAndExtent(an, a, fn, f);
}

const keyOf = n => (n.nodeType === 1 ? n.getAttribute('data-key') : null);

// Make the children of `parent` like those of `want`, keeping the nodes that are there: one is
// matched with the one wanted at its place, or with the one of its data-key where it has one (a
// row of a table that rows are added to and dropped from), and only what differs is changed.
function morph(parent, want) {
  const wanted = new Set(), keyed = new Map();
  for (const n of want.childNodes) if (keyOf(n) != null) wanted.add(keyOf(n));
  for (const n of parent.childNodes) if (keyOf(n) != null) keyed.set(keyOf(n), n);
  let at = parent.firstChild;
  for (const n of [...want.childNodes]) {
    while (at && keyOf(at) != null && !wanted.has(keyOf(at))) { const gone = at; at = at.nextSibling; gone.remove(); }
    const key = keyOf(n);
    let have = key != null ? keyed.get(key) : at;
    if (have && (have.nodeType !== n.nodeType || have.nodeName !== n.nodeName || keyOf(have) !== key)) have = null;
    if (!have) { parent.insertBefore(n, at); continue; }
    if (key != null) keyed.delete(key);
    if (have === at) at = at.nextSibling; else parent.insertBefore(have, at);
    if (n.nodeType === 1) {
      for (const a of [...have.attributes]) if (!n.hasAttribute(a.name)) have.removeAttribute(a.name);
      for (const a of n.attributes) if (have.getAttribute(a.name) !== a.value) have.setAttribute(a.name, a.value);
      morph(have, n);
    } else if (have.nodeValue !== n.nodeValue) {
      have.nodeValue = n.nodeValue;
    }
  }
  while (at) { const gone = at; at = at.nextSibling; gone.remove(); }
}

// Have `el` hold `html`. A table's rows are given in their <tbody>, as they are in the page.
const shown = new WeakMap();
function setHTML(el, html) {
  if (shown.get(el) === html) return;
  shown.set(el, html);
  const t = document.createElement('template');
  t.innerHTML = html;
  keepSelection(() => morph(el, t.content));
}

function setText(el, text) {
  if (el.textContent === text) return;
  const only = el.childNodes.length === 1 && el.firstChild.nodeType === 3 ? el.firstChild : null;
  keepSelection(() => { if (only) only.nodeValue = text; else el.textContent = text; });
}

// ---- Formatting ----

const num = (v, d = 0) => v.toLocaleString(undefined, { minimumFractionDigits: d, maximumFractionDigits: d });
function pct(part, whole) {
  if (!whole) return '–';
  const p = (100 * part) / whole;
  return (p === 0 ? '0' : p < 0.01 ? p.toFixed(4) : p < 1 ? p.toFixed(2) : p.toFixed(1)) + ' %';
}
function dur(s) {
  s = Math.round(s);
  if (s < 120) return s + ' s';
  const m = Math.round(s / 60);
  if (m < 120) return m + ' min';
  const h = Math.floor(m / 60);
  if (h < 48) return `${h} h ${String(m % 60).padStart(2, '0')} min`;
  return `${Math.floor(h / 24)} d ${h % 24} h`;
}
// A duration in hours and minutes, however long.
function hm(s) {
  const m = Math.round(s / 60);
  return m < 60 ? `${m} min` : `${Math.floor(m / 60)} h ${String(m % 60).padStart(2, '0')} min`;
}
const ms = v => (v < 1 ? (v * 1000).toFixed(0) + ' µs' : v < 100 ? v.toFixed(2) + ' ms' : v < 10000 ? v.toFixed(0) + ' ms' : (v / 1000).toFixed(1) + ' s');
const clock = (t, secs) => new Date(t * 1000).toLocaleTimeString(undefined, { hour: '2-digit', minute: '2-digit', second: secs ? '2-digit' : undefined });
const day = t => new Date(t * 1000).toLocaleDateString(undefined, { month: 'short', day: 'numeric' });
const stamp = t => `${day(t)}, ${clock(t, true)}`;

// ---- Data ----

function parse(text) {
  const lines = text.split('\n');
  const header = lines[0] ? lines[0].split(',') : [];
  const rows = [];
  for (let i = 1; i < lines.length; i++) {
    if (!lines[i]) continue;
    const f = lines[i].split(',');
    const row = new Array(f.length);
    for (let j = 0; j < f.length; j++) row[j] = f[j] === '' ? NaN : +f[j];
    if (f.length >= header.length) rows.push(row);
  }
  return { header, rows };
}

async function api(path) {
  const r = await fetch(path, { cache: 'no-store' });
  if (!r.ok) throw new Error(`${path}: ${r.status}`);
  return r.json();
}

const step = () => (state.res === 'sec' ? 1 : 60);

// Which rows show the span `zoom` (none: the preset's): those by the second, if it lies within
// them and isn't longer than they are drawn well for.
function resFor(zoom) {
  if (!zoom) return state.preset;
  const sec = state.data.sec;
  if (!sec.length || zoom[1] - zoom[0] > 2 * HOUR || zoom[1] <= sec[0][0]) return 'min';
  // Also where it starts before them, as long as no minute recorded is left out by it.
  const min = state.data.min;
  return zoom[0] >= sec[0][0] - 60 || lowerIn(min, zoom[0] - 60) === lowerIn(min, sec[0][0] - 60) ? 'sec' : 'min';
}

// The span of a preset: the last hour ('sec') or the whole boot ('min').
function presetSpan(preset) {
  const info = state.info, rows = state.data[preset];
  const last = rows.length ? rows[rows.length - 1][0] + (preset === 'sec' ? 1 : 60) : info.last;
  const end = info.current ? info.now : last;
  const first = rows.length ? rows[0][0] : info.first;
  // The last hour, or less of it while the recording is younger than that.
  if (preset === 'sec') return [Math.max(end - HOUR, Math.min(first - 5, end - 120)), end];
  return [Math.min(first, info.meta.booted || first), end];
}

// The span of time shown: [t0, t1].
function span() {
  return state.zoom || presetSpan(state.preset);
}

// All that there is to see, which zooming out and panning stop at: the whole boot.
function fullSpan() {
  const boot = presetSpan('min'), hour = presetSpan('sec');
  return [Math.min(boot[0], hour[0]), Math.max(boot[1], hour[1])];
}

// Show `width` seconds from time t0, kept within the boot. No less than ten rows, and all of
// the boot is no zoom at all, so that the running boot is followed again.
function zoomTo(t0, width) {
  const [f0, f1] = fullSpan();
  width = Math.max(width, 10);
  if (width >= f1 - f0 - 1e-6) {
    state.zoom = null;
    state.preset = 'min';
  } else {
    t0 = Math.max(f0, Math.min(f1 - width, t0));
    if (resFor([t0, t0 + width]) === 'min' && width < 600) {
      // By the minute: ten of them at least, around the same middle.
      t0 = Math.max(f0, Math.min(f1 - 600, t0 + width / 2 - 300));
      width = 600;
    }
    state.zoom = [t0, t0 + width];
  }
  renderSoon();
}

// Draw at the next frame: once for all the wheel and pointer events until then.
let renderQueued = false;
function renderSoon() {
  if (renderQueued) return;
  renderQueued = true;
  requestAnimationFrame(() => { renderQueued = false; render(); });
}

// The index of the first row at or after time t.
function lowerIn(rows, t) {
  let lo = 0, hi = rows.length;
  while (lo < hi) {
    const mid = (lo + hi) >> 1;
    if (rows[mid][0] < t) lo = mid + 1; else hi = mid;
  }
  return lo;
}
const lower = t => lowerIn(state.rows, t);

// How smooth the screen was over a row, 1 to 0, as the recording rates each second (see
// rate_smoothness in collector.py): 1 less how much longer than a refresh period a picture
// stays on screen at a moment picked at random, reaching 0 at 1.5 periods. Worked out here from
// the row's gap lengths, counted in refresh periods, for a minute and for the seconds recorded
// before the rating was: the gaps of 5 periods and more as one of the longest gap's length and
// the rest alike. Two gaps of two periods (a single skipped refresh each) per second count as if
// their frame had come: nobody sees them.
function smoothness(r) {
  const c = state.cols, n = r[c.refreshes];
  if (!(n > 0) || !(r[c.period_ms] > 0)) return NaN;
  const g = j => r[c.g1 + j] || 0;
  const forgiven = Math.min(g(1), 2 * Math.max(1, Math.round(r[c.span])));
  let sq = g(0) + 4 * g(1) - 2 * forgiven + 9 * g(2) + 16 * g(3);
  const k = g(4);
  if (k > 0) {
    const periods = Math.max(5 * k, r[c.skipped] - g(1) - 2 * g(2) - 3 * g(3) + k);
    const longest = Math.max(5, Math.min(periods - 5 * (k - 1), Math.round(r[c.worst_ms] / r[c.period_ms])));
    sq += longest ** 2 + (k > 1 ? (periods - longest) ** 2 / (k - 1) : 0);
  }
  return Math.max(0, Math.min(1, 1 - (sq / n - 1) / 0.5));
}
// A second's own rating, where it was recorded.
const rated = r => (isNaN(r[state.cols.smooth]) ? NaN : r[state.cols.smooth]);

// The sums (or largest, least, last) of the rows in the span shown.
function totals(t0, t1) {
  const c = state.cols, T = {};
  const sums = ['span', 'frames', 'refreshes', 'skipped', 'long_gaps', 'discarded', 'pauses', 'pause_s', 'err_sum_ms', 'off_grid', 'm_refreshes', 'm_skipped'];
  for (const k of sums) T[k] = 0;
  Object.assign(T, { worst_ms: 0, err_max_ms: 0, clock: 0, lag_mono_ms: NaN, lag_raw_ms: NaN, mono_raw_s: NaN, period_ms: NaN, rows: 0, last: NaN });
  T.gaps = [0, 0, 0, 0, 0];
  T.errs = new Array(22).fill(0);
  T.smooths = new Array(10).fill(0); // Seconds by their smoothness, in tenths.
  const g1 = c.g1, e0 = c.e0;
  for (let i = lower(t0); i < state.rows.length && state.rows[i][0] < t1; i++) {
    const r = state.rows[i];
    for (const k of sums) T[k] += r[c[k]] || 0;
    T.worst_ms = Math.max(T.worst_ms, r[c.worst_ms] || 0);
    T.err_max_ms = Math.max(T.err_max_ms, r[c.err_max_ms] || 0);
    T.clock = Math.max(T.clock, r[c.clock] || 0);
    if (!(T.lag_mono_ms <= r[c.lag_mono_ms])) T.lag_mono_ms = r[c.lag_mono_ms];
    if (!(T.lag_raw_ms <= r[c.lag_raw_ms])) T.lag_raw_ms = r[c.lag_raw_ms];
    if (r[c.period_ms]) { T.period_ms = r[c.period_ms]; T.mono_raw_s = r[c.mono_raw_s]; }
    for (let j = 0; j < 5; j++) T.gaps[j] += r[g1 + j] || 0;
    for (let j = 0; j < 22; j++) T.errs[j] += r[e0 + j] || 0;
    if (!isNaN(r[c.s0])) for (let j = 0; j < 10; j++) T.smooths[j] += r[c.s0 + j] || 0;
    else if (state.res === 'sec' && !isNaN(smoothness(r))) T.smooths[Math.min(9, Math.floor(smoothness(r) * 10))]++;
    T.rows++;
    T.last = r[0];
  }
  return T;
}

// ---- The verdict and its tiles ----

const RANK = { good: 0, warn: 1, bad: 2 };
const STATUS_COLOR = { good: '--good', warn: '--warn', bad: '--critical', none: '--muted' };
const dot = level => `<span class="dot" style="--c: var(${STATUS_COLOR[level]})"></span>`;

function checks(T) {
  const out = [];
  if (!T.refreshes) return out;
  const skip = T.skipped / T.refreshes;
  let level = skip < 0.001 ? 'good' : skip < 0.01 ? 'warn' : 'bad';
  let text = T.skipped === 0
    ? `<b>A new frame at every refresh</b>: none of ${num(T.refreshes)} refreshes was skipped.`
    : `<b>${pct(T.skipped, T.refreshes)} of refreshes skipped</b>: ${num(T.skipped)} of ${num(T.refreshes)}, in ${num(T.long_gaps)} gap${T.long_gaps === 1 ? '' : 's'}.`;
  if (skip > 0.4 && skip < 0.6) text = `<b>Every other refresh is skipped</b>: the screen is drawn at half its refresh rate (${pct(T.skipped, T.refreshes)} skipped).`;
  out.push({ level, text });

  const off = T.off_grid / Math.max(1, T.frames);
  level = off < 0.005 ? 'good' : off < 0.05 ? 'warn' : 'bad';
  out.push({
    level,
    text: T.off_grid === 0
      ? `<b>Frames are on the refresh grid</b>: none is over 0.5 ms off it (the furthest ${ms(T.err_max_ms)}).`
      : `<b>${pct(T.off_grid, T.frames)} of frames are off the refresh grid</b> by over 0.5 ms (the furthest ${ms(T.err_max_ms)}).`,
  });

  level = T.clock === 0 ? 'good' : 'bad';
  out.push({
    level,
    text: T.clock === 0
      ? `<b>Frame times are on the right clock</b>, CLOCK_MONOTONIC: they arrive ${ms(T.lag_mono_ms)} after their refresh.`
      : `<b>Frame times are on ${CLOCKS[T.clock]}</b>, not CLOCK_MONOTONIC, which the compositor takes them to be on.`,
  });
  return out;
}

// How long the machine was awake in the boot shown, all of it whatever span is shown: the time
// since it booted (to now, or to the end of an earlier boot's recording), less its sleeps and
// hibernations.
function awake() {
  const info = state.info;
  const t0 = info.meta.booted || info.first, t1 = info.current ? info.now : info.last;
  let asleep = 0, until = t0;
  const sleeps = info.events.filter(e => e[2] === 'sleep' || e[2] === 'hibernate').sort((a, b) => a[0] - b[0]);
  for (const [a, b] of sleeps) {
    // From `until` on, so that two that overlap aren't counted twice.
    const from = Math.max(a, until), to = Math.min(b ?? t1, t1);
    if (to > from) { asleep += to - from; until = to; }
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
    if (!fresh && info.mode === 'off') {
      list.push({ level: 'none', text: '<b>The recording is off</b>: turn it on with refresh_stats always, or refresh_stats efficient.' });
    } else if (!fresh) {
      list.push({
        level: info.mode === 'efficient' ? 'none' : 'warn',
        text: `<b>Nothing recorded for ${dur(age)}</b>: ${info.mode === 'efficient' ? 'the machine is idle, which the efficient mode leaves out, or ' : ''}the screen is off, or the recording isn't running (systemctl --user status refresh-monitor).`,
      });
    }
  }
  // The events of the boot shown, all of it whatever span is shown: how many of each kind, in
  // the colours that they have over the charts. A line under the verdict.
  const count = {};
  for (const e of info.events) count[e[2]] = (count[e[2]] || 0) + 1;
  const kinds = Object.keys(EVENTS).filter(k => count[k]);
  const counts = kinds.map(k =>
    `<span class="count"><span class="key-band" style="--c: var(${EVENTS[k].color})"></span>${num(count[k])} ${count[k] === 1 ? EVENTS[k].one : EVENTS[k].many}</span>`).join(', ');
  let level = 'none', head = 'Nothing recorded in this span', sub = '';
  if (T.refreshes) {
    level = list.reduce((a, c) => (RANK[c.level] > RANK[a] ? c.level : a), 'good'); // 'none' ranks nowhere.
    head = { good: 'Refreshing properly', warn: 'Refreshing, with hiccups', bad: 'Not refreshing properly' }[level];
    sub = `Over ${dur(T.span)} of frames, ${clock(span()[0], state.res === 'sec')} to ${clock(span()[1], state.res === 'sec')}${state.zoom ? ' (zoomed in)' : ''}.`;
  }
  setHTML($('#status'), `${dot(level)}<div>${head}<small>${sub || '&nbsp;'}</small>${counts ? `<small>${counts}.</small>` : ''}</div>`);
  setHTML($('#checks'), list.map(c => `<li>${dot(c.level)}<span>${c.text}</span></li>`).join(''));

  const hz = T.period_ms ? 1000 / T.period_ms : NaN;
  const fps = T.span ? T.frames / T.span : NaN;
  const skipLevel = !T.refreshes ? '' : T.skipped / T.refreshes < 0.001 ? 'good' : T.skipped / T.refreshes < 0.01 ? 'warn' : 'bad';
  const up = awake();
  const tiles = [
    ['Refresh rate', isNaN(hz) ? '–' : hz.toFixed(2) + ' Hz', isNaN(fps) ? '' : `${fps.toFixed(2)} frames shown per second`, ''],
    ['Skipped refreshes', T.refreshes ? pct(T.skipped, T.refreshes) : '–', `${num(T.skipped)} of ${num(T.refreshes)}`, skipLevel],
    ['Longest gap', T.worst_ms ? ms(T.worst_ms) : '–', T.period_ms && T.worst_ms ? `${(T.worst_ms / T.period_ms).toFixed(1)} refresh periods` : '', ''],
    ['While the mouse moved', T.m_refreshes ? pct(T.m_skipped, T.m_refreshes) : '–',
      T.m_refreshes ? `${num(T.m_skipped)} of ${num(T.m_refreshes)} skipped` : 'no motion seen', ''],
    ['Timing error', T.frames ? ms(T.err_sum_ms / T.frames) : '–', T.frames ? `on average, ${ms(T.err_max_ms)} at most` : '', ''],
    ['Frame time clock', T.rows ? (T.clock === 0 ? 'Monotonic' : T.clock === 1 ? 'Raw' : 'Unknown') : '–',
      isNaN(T.mono_raw_s) ? '' : `the two clocks are ${T.mono_raw_s.toFixed(3)} s apart`, T.rows ? (T.clock === 0 ? 'good' : 'bad') : ''],
    ['Frames never shown', num(T.discarded), 'discarded by the compositor', ''],
    ['Awake', pct(up.awake, up.total), up.total ? `${hm(up.awake)} of this boot's ${hm(up.total)}` : '', ''],
  ];
  setHTML($('#tiles'), tiles.map(([label, value, detail, cls]) =>
    `<div class="tile"><div class="label">${label}</div><div class="value ${cls}">${value}</div><div class="detail">${detail}</div></div>`).join(''));
}

// ---- The charts over time ----

// Each chart: its title, unit, series (a value per row, or NaN) and how it picks the top of its axis.
function charts() {
  const c = state.cols;
  const per = state.res === 'sec' ? 'second' : 'minute';
  const two = v => v.toFixed(2);
  return [
    {
      title: 'Smoothness: how steadily one frame follows another', unit: '', floor: 1, fixed: 1,
      label: v => (v === 1 ? 'smooth' : v === 0 ? 'choppy' : v),
      series: state.res === 'sec'
        ? [{ name: 'Smoothness', color: '--series', low: true, get: r => (isNaN(rated(r)) ? smoothness(r) : rated(r)), fmt: two }]
        : [
          { name: 'Least smooth second', color: '--series-2', low: true, get: rated, fmt: two },
          { name: 'Over the minute', color: '--series', low: true, get: smoothness, fmt: two },
        ],
    },
    {
      title: 'Frames shown per second', unit: 'fps', floor: 10,
      ref: T => (T.period_ms ? [[1000 / T.period_ms, 'refresh rate']] : []),
      top: (max, T) => (T.period_ms ? Math.max(max, 1000 / T.period_ms) * 1.12 : max * 1.12),
      series: [{ name: 'Frames per second', color: '--series', low: true, get: r => (r[c.span] > 0.2 ? r[c.frames] / r[c.span] : NaN), fmt: v => v.toFixed(2) + ' fps' }],
    },
    {
      title: `Skipped refreshes per ${per}`, unit: '', floor: 4, bars: true,
      series: [
        { name: 'Skipped', color: '--critical', get: r => r[c.skipped], fmt: v => num(v) },
        { name: 'of them, while the mouse moved', color: '--series-2', get: r => r[c.m_skipped], fmt: v => num(v) },
      ],
    },
    {
      title: `Longest gap between frames, each ${per}`, unit: 'ms', floor: 30,
      ref: T => (T.period_ms ? [[T.period_ms, '1 period'], [2 * T.period_ms, '2 periods']] : []),
      series: [{ name: 'Longest gap', color: '--series', get: r => r[c.worst_ms] || NaN, fmt: v => ms(v) }],
    },
    {
      title: 'Timing error: distance from the refresh grid', unit: 'ms', floor: 0.05,
      ref: () => [[0.5, 'off the grid']],
      series: [
        { name: 'Largest', color: '--series-2', get: r => (r[c.frames] ? r[c.err_max_ms] : NaN), fmt: v => ms(v) },
        { name: 'Average', color: '--series', get: r => (r[c.frames] ? r[c.err_sum_ms] / r[c.frames] : NaN), fmt: v => ms(v) },
      ],
    },
    {
      title: 'Delay of the frame times: how long after its refresh a frame time arrives', unit: 'ms', floor: 20,
      series: [{ name: 'Least delay', color: '--series', get: r => r[c.lag_mono_ms], fmt: v => ms(v), bad: r => r[c.clock] > 0 }],
    },
  ];
}

const L = { left: 56, right: 14, lane: 26, modeGap: 4, modeLane: 26, laneGap: 8, title: 20, plot: 96, gap: 18, axis: 24 };
const view = { w: 0, h: 0, x0: 0, x1: 0, t0: 0, t1: 0, panels: [], dpr: 1 };

function setup(canvas, w, h) {
  const dpr = window.devicePixelRatio || 1;
  canvas.width = Math.round(w * dpr);
  canvas.height = Math.round(h * dpr);
  canvas.style.height = h + 'px';
  const g = canvas.getContext('2d');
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
  const steps = [1, 2, 5, 10, 15, 30, 60, 120, 300, 600, 900, 1800, 3600, 7200, 10800, 21600, 43200, 86400, 172800, 604800];
  const s = steps.find(v => v >= want) || steps[steps.length - 1];
  // On round local times: whole hours and days fall on the local clock, not on UTC's.
  const off = new Date(t0 * 1000).getTimezoneOffset() * 60;
  const out = [];
  for (let t = Math.ceil((t0 - off) / s) * s + off; t <= t1; t += s) out.push(t);
  return { ticks: out, step: s };
}

function drawTimeline() {
  const box = $('#timeline');
  const defs = charts();
  const w = box.clientWidth;
  const h = L.lane + L.modeGap + L.modeLane + L.laneGap + defs.length * (L.title + L.plot + L.gap) + L.axis;
  const g = setup($('#base'), w, h);
  setup($('#over'), w, h);
  const [t0, t1] = span();
  const x0 = L.left, x1 = w - L.right, pw = x1 - x0;
  const sx = t => x0 + ((t - t0) / (t1 - t0)) * pw;
  Object.assign(view, { w, h, x0, x1, t0, t1, panels: [] });
  const T = view.totals;
  const col = { grid: css('--grid'), axis: css('--axis'), muted: css('--muted'), text2: css('--text-2'), text1: css('--text-1'), surface: css('--surface') };
  g.font = '11px system-ui, sans-serif';
  g.textBaseline = 'middle';

  const from = Math.max(0, lower(t0) - 1), to = Math.min(state.rows.length, lower(t1) + 1);
  const rows = state.rows;
  const stepS = step();
  const { ticks, step: tickStep } = timeTicks(t0, t1, pw);

  // The lane of events on top, then each chart.
  const laneY = 0;
  let y = L.lane + L.modeGap + L.modeLane + L.laneGap;
  for (const def of defs) {
    const top = y + L.title, bottom = top + L.plot;
    // The axis's top: the largest value shown, rounded up.
    let max = 0;
    for (const s of def.series) {
      for (let i = from; i < to; i++) { const v = s.get(rows[i]); if (v > max) max = v; }
    }
    for (const [v] of def.ref ? def.ref(T) : []) if (v > max && def.unit !== 'ms') max = v;
    max = def.fixed || Math.max(def.top ? def.top(max, T) : max * 1.1, def.floor);
    const vstep = niceStep(max, 3);
    max = Math.ceil(max / vstep - 1e-9) * vstep;
    const sy = v => bottom - (Math.min(v, max) / max) * L.plot;
    view.panels.push({ def, top, bottom, sy, max });

    g.fillStyle = col.text2;
    g.textAlign = 'left';
    g.font = '600 12px system-ui, sans-serif';
    g.fillText(def.title, x0, y + 8);
    g.font = '11px system-ui, sans-serif';
    // Its series, named on the right of the title when there are two.
    if (def.series.length > 1) {
      let lx = x1;
      g.textAlign = 'right';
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
    g.textAlign = 'right';
    g.lineWidth = 1;
    for (let v = 0; v <= max + 1e-9; v += vstep) {
      const yy = Math.round(sy(v)) + 0.5;
      g.strokeStyle = v === 0 ? col.axis : col.grid;
      g.beginPath(); g.moveTo(x0, yy); g.lineTo(x1, yy); g.stroke();
      g.fillText(def.label ? def.label(+v.toFixed(6)) : +v.toFixed(6) + (v === max && def.unit ? ' ' + def.unit : ''), x0 - 8, yy);
    }
    g.strokeStyle = col.grid;
    for (const t of ticks) {
      const xx = Math.round(sx(t)) + 0.5;
      g.beginPath(); g.moveTo(xx, top); g.lineTo(xx, bottom); g.stroke();
    }
    // Reference lines, dashed, named at the right end.
    g.setLineDash([4, 4]);
    for (const [v, name] of def.ref ? def.ref(T) : []) {
      if (v > max) continue;
      const yy = Math.round(sy(v)) + 0.5;
      g.strokeStyle = col.muted;
      g.beginPath(); g.moveTo(x0, yy); g.lineTo(x1, yy); g.stroke();
      g.fillStyle = col.muted;
      g.textAlign = 'right';
      g.fillText(name, x1 - 4, yy - 7);
    }
    g.setLineDash([]);

    g.save();
    g.beginPath(); g.rect(x0, top - 1, pw, L.plot + 2); g.clip();
    const rowW = (stepS / (t1 - t0)) * pw;
    for (const s of def.series) {
      const color = css(s.color);
      if (def.bars) {
        // One bar per row, or per pixel where rows are closer: the largest there.
        g.fillStyle = color;
        let px = -1, best = 0;
        const flush = () => { if (best > 0) g.fillRect(px, sy(best), Math.max(1, Math.ceil(rowW)), bottom - sy(best)); };
        for (let i = from; i < to; i++) {
          const v = s.get(rows[i]);
          const xx = Math.floor(sx(rows[i][0]));
          if (xx !== px) { flush(); px = xx; best = 0; }
          if (v > best) best = v;
        }
        flush();
        continue;
      }
      // A line through the rows, broken where nothing was recorded. Where rows are closer than
      // pixels, each pixel gets its extreme: the least for a rate, the largest for the rest.
      g.strokeStyle = color;
      g.lineWidth = 1.5;
      g.lineJoin = 'round';
      g.beginPath();
      let px = null, ext = NaN, lastT = -Infinity, pen = false;
      const emit = () => {
        if (px === null || isNaN(ext)) return;
        if (pen) g.lineTo(px, sy(ext)); else { g.moveTo(px, sy(ext)); g.lineTo(px + 0.01, sy(ext)); }
        pen = true;
      };
      for (let i = from; i < to; i++) {
        const t = rows[i][0], v = s.get(rows[i]);
        if (isNaN(v)) continue;
        const xx = Math.round(sx(t + stepS / 2));
        if (t - lastT > 2.5 * stepS) { emit(); px = null; ext = NaN; pen = false; }
        if (xx !== px) { emit(); px = xx; ext = v; }
        else ext = s.low ? Math.min(ext, v) : Math.max(ext, v);
        lastT = t;
      }
      emit();
      g.stroke();
      if (s.bad) {
        g.fillStyle = css('--critical');
        for (let i = from; i < to; i++) if (s.bad(rows[i])) g.fillRect(Math.round(sx(rows[i][0])), bottom - 3, Math.max(1, Math.ceil(rowW)), 3);
      }
    }
    g.restore();
    y = bottom + L.gap;
  }
  const plotsBottom = y - L.gap;

  // The time axis.
  g.fillStyle = col.muted;
  g.textAlign = 'center';
  const withSecs = tickStep < 60;
  let lastDay = null;
  for (const t of ticks) {
    let label = clock(t, withSecs);
    if (tickStep >= 86400) label = day(t);
    else if (t1 - t0 > 20 * HOUR && day(t) !== lastDay) { label = `${day(t)} ${label}`; lastDay = day(t); }
    g.fillText(label, sx(t), plotsBottom + 14);
  }

  // The events: a band down all the charts, and a block with its name in the lane on top.
  const firstTop = view.panels[0].top;
  // A lane is a track a little darker than the card (halfway to the page's colour), as tall as
  // its blocks: where it shows, there was no event (or nothing is known of the mode).
  g.fillStyle = css('--page');
  g.globalAlpha = 0.5;
  g.fillRect(x0, laneY + 3, pw, L.lane - 6);
  g.globalAlpha = 1;
  g.save();
  g.beginPath(); g.rect(x0, 0, pw, h); g.clip();
  view.events = [];
  let labelled = -Infinity; // Where the last name written beside its block ends.
  for (const [a, b0, kind] of state.info.events) {
    const b = b0 ?? state.info.now;
    if (b < t0 || a > t1) continue;
    const color = css((EVENTS[kind] || EVENTS.screen_off).color);
    const xa = Math.max(x0, sx(a)), xb = Math.min(x1, Math.max(sx(b), sx(a) + 2));
    g.globalAlpha = 0.16;
    g.fillStyle = color;
    g.fillRect(xa, firstTop, xb - xa, plotsBottom - firstTop);
    g.globalAlpha = 0.9;
    g.fillRect(Math.round(xa), firstTop, 1, plotsBottom - firstTop);
    g.globalAlpha = 1;
    g.fillRect(xa, laneY + 3, Math.max(3, xb - xa), L.lane - 6);
    const name = `${(EVENTS[kind] || { name: kind }).name} ${dur(b - a)}`;
    g.font = '600 11px system-ui, sans-serif';
    const nameW = g.measureText(name).width;
    if (nameW + 10 < xb - xa) {
      g.fillStyle = col.text1;
      g.textAlign = 'left';
      g.fillText(name, xa + 5, laneY + L.lane / 2 + 0.5);
    } else if (xb + 6 > labelled) {
      // Too narrow for its name: next to it, in its colour, unless the one before is in the way.
      const right = xb + 6 + nameW < x1;
      g.fillStyle = color;
      g.textAlign = right ? 'left' : 'right';
      if (right || xa - 6 - nameW > labelled) {
        g.fillText(name, right ? Math.max(xb, xa + 3) + 6 : xa - 6, laneY + L.lane / 2 + 0.5);
        labelled = right ? xb + 12 + nameW : xb;
      }
    }
    g.font = '11px system-ui, sans-serif';
    view.events.push({ a, b, kind, xa, xb: Math.max(xb, xa + 3), on: b0 == null });
  }
  g.restore();
  g.fillStyle = col.muted;
  g.textAlign = 'right';
  g.fillText('Events', x0 - 8, laneY + L.lane / 2);

  // The mode that was recorded in: a lane of its own under the events, a block from each change
  // of it to the next.
  const modeY = laneY + L.lane + L.modeGap;
  g.fillStyle = css('--page');
  g.globalAlpha = 0.5;
  g.fillRect(x0, modeY + 3, pw, L.modeLane - 6);
  g.globalAlpha = 1;
  g.save();
  g.beginPath(); g.rect(x0, modeY, pw, L.modeLane); g.clip();
  g.font = '600 11px system-ui, sans-serif';
  g.textAlign = 'left';
  for (const [a, b, mode] of modeSpans()) {
    if (b < t0 || a > t1) continue;
    const xa = Math.max(x0, sx(a)), xb = Math.min(x1, sx(b));
    g.fillStyle = css(MODES[mode].color);
    g.fillRect(xa, modeY + 3, Math.max(1, xb - xa - 1), L.modeLane - 6);
    if (g.measureText(MODES[mode].name).width + 10 < xb - xa) {
      g.fillStyle = col.text1;
      g.fillText(MODES[mode].name, xa + 5, modeY + L.modeLane / 2 + 0.5);
    }
  }
  g.restore();
  g.font = '11px system-ui, sans-serif';
  g.fillStyle = col.muted;
  g.textAlign = 'right';
  g.fillText('Mode', x0 - 8, modeY + L.modeLane / 2);
  drawOver();
}

// The crosshair and the zoom being dragged, on the canvas above the charts.
function drawOver() {
  const canvas = $('#over');
  const g = canvas.getContext('2d');
  g.clearRect(0, 0, view.w, view.h);
  if (!view.panels.length) return;
  const top = view.panels[0].top, bottom = view.panels[view.panels.length - 1].bottom;
  if (state.drag) {
    const [a, b] = state.drag;
    g.fillStyle = css('--text-1');
    g.globalAlpha = 0.1;
    g.fillRect(Math.min(a, b), top, Math.abs(b - a), bottom - top);
    g.globalAlpha = 1;
    return;
  }
  if (state.hover == null) return;
  const sx = t => view.x0 + ((t - view.t0) / (view.t1 - view.t0)) * (view.x1 - view.x0);
  const row = nearest(state.hover);
  const x = Math.round(sx(row ? row[0] + step() / 2 : state.hover)) + 0.5;
  g.strokeStyle = css('--text-2');
  g.lineWidth = 1;
  g.beginPath(); g.moveTo(x, top); g.lineTo(x, bottom); g.stroke();
  if (!row) return;
  for (const p of view.panels) {
    for (const s of p.def.series) {
      const v = s.get(row);
      if (isNaN(v) || (p.def.bars && !v)) continue;
      g.fillStyle = css(s.color);
      g.strokeStyle = css('--surface');
      g.lineWidth = 2;
      g.beginPath(); g.arc(x, p.sy(v), 4, 0, 2 * Math.PI); g.fill(); g.stroke();
    }
  }
}

// The modes that the boot shown was recorded in: [from, to, mode], each until the next one, the
// last until now or the end of the boot's recording.
function modeSpans() {
  const info = state.info, list = (info.modes || []).filter(m => MODES[m[1]]);
  const end = info.current ? info.now : info.last;
  return list.map(([t, mode], i) => [t, i + 1 < list.length ? list[i + 1][0] : Math.max(end, t), mode]);
}

// The row nearest to time t, if within two steps of it.
function nearest(t) {
  const i = lower(t - step() / 2);
  let best = null;
  for (const j of [i - 1, i]) {
    const r = state.rows[j];
    if (r && (!best || Math.abs(r[0] + step() / 2 - t) < Math.abs(best[0] + step() / 2 - t))) best = r;
  }
  return best && Math.abs(best[0] + step() / 2 - t) <= 2 * step() ? best : null;
}

function showTip(ev) {
  const tip = $('#tip');
  const t = state.hover;
  if (t == null || state.drag || state.pan) { tip.hidden = true; return; }
  const row = nearest(t);
  const here = (view.events || []).filter(e => t >= e.a && t <= Math.max(e.b, e.a + (2 * (view.t1 - view.t0)) / (view.x1 - view.x0)));
  let html = `<div class="t">${row ? stamp(row[0]) : stamp(t)}</div>`;
  for (const e of here) {
    const ev2 = EVENTS[e.kind] || { name: e.kind, color: '--ev-screen_off' };
    html += `<div class="r"><span><span class="key-band" style="--c: var(${ev2.color})"></span>${ev2.name}</span><span>${e.on ? 'for ' + dur(e.b - e.a) + ' so far' : dur(e.b - e.a)}</span></div>`;
  }
  const mode = modeSpans().find(m => t >= m[0] && t < m[1]);
  if (mode) html += `<div class="r"><span><span class="key-band" style="--c: var(${MODES[mode[2]].color})"></span>Recording mode</span><span>${MODES[mode[2]].name}</span></div>`;
  if (row) {
    for (const p of view.panels) {
      for (const s of p.def.series) {
        const v = s.get(row);
        if (isNaN(v)) continue;
        html += `<div class="r"><span><span class="key-dot" style="--c: var(${s.color})"></span>${s.name}</span><span>${s.fmt(v)}</span></div>`;
      }
    }
    const c = state.cols;
    html += `<div class="w">${num(row[c.frames])} frames over ${num(row[c.refreshes])} refreshes${row[c.clock] > 0 ? ', frame times on ' + CLOCKS[row[c.clock]] : ''}</div>`;
  } else if (!here.length) {
    html += `<div class="w">Nothing recorded here${mode && mode[2] === 'efficient' ? ': the machine was idle, or the screen off' : ''}.</div>`;
  }
  tip.innerHTML = html;
  tip.hidden = false;
  const r = tip.getBoundingClientRect();
  let x = ev.clientX + 16, y = ev.clientY + 16;
  if (x + r.width > innerWidth - 8) x = ev.clientX - r.width - 16;
  if (y + r.height > innerHeight - 8) y = innerHeight - r.height - 8;
  tip.style.left = Math.max(8, x) + 'px';
  tip.style.top = Math.max(8, y) + 'px';
}

function wirePointer() {
  const over = $('#over');
  const tAt = x => view.t0 + ((x - view.x0) / (view.x1 - view.x0)) * (view.t1 - view.t0);
  const xOf = ev => Math.max(view.x0, Math.min(view.x1, ev.clientX - over.getBoundingClientRect().left));
  over.addEventListener('pointermove', ev => {
    const x = xOf(ev);
    if (state.pan) {
      // The time that was grabbed stays under the pointer.
      const { t0, t1 } = state.pan;
      // Not for the few pixels that a click or a double-click moves.
      if (!state.pan.moved && Math.abs(x - state.pan.x) < 4) return;
      state.pan.moved = true;
      state.hover = null;
      zoomTo(t0 - ((x - state.pan.x) / (view.x1 - view.x0)) * (t1 - t0), t1 - t0);
      return;
    }
    if (state.drag) state.drag[1] = x;
    state.hover = tAt(x);
    drawOver();
    showTip(ev);
  });
  // The wheel zooms in and out around the time under the pointer. Sideways (a touchpad's
  // two fingers, or with Shift), it pans.
  over.addEventListener('wheel', ev => {
    ev.preventDefault();
    const unit = ev.deltaMode === 1 ? 40 : ev.deltaMode === 2 ? 800 : 1;
    // The span as it is now, not as last drawn: several events come between two frames.
    const [v0, v1] = span();
    const width = v1 - v0;
    const sideways = Math.abs(ev.deltaX) > Math.abs(ev.deltaY) ? ev.deltaX : ev.shiftKey ? ev.deltaY : 0;
    $('#tip').hidden = true;
    if (sideways) {
      zoomTo(v0 + ((sideways * unit) / (view.x1 - view.x0)) * width, width);
      return;
    }
    const k = Math.exp(Math.max(-1, Math.min(1, ev.deltaY * unit * 0.0015)));
    const t = v0 + ((xOf(ev) - view.x0) / (view.x1 - view.x0)) * width;
    state.hover = null;
    zoomTo(t - (t - v0) * k, width * k);
  }, { passive: false });
  over.addEventListener('pointerleave', () => { state.hover = null; drawOver(); $('#tip').hidden = true; });
  over.addEventListener('pointerdown', ev => {
    if (ev.button !== 0) return;
    over.setPointerCapture(ev.pointerId);
    $('#tip').hidden = true;
    // A drag pans through the boot or marks a span to zoom in on, as the tool picked above the
    // charts. With Shift, the other of the two.
    if ((state.tool === 'select') !== ev.shiftKey) state.drag = [xOf(ev), xOf(ev)];
    else {
      state.pan = { x: xOf(ev), t0: view.t0, t1: view.t1 };
      over.classList.add('panning');
    }
  });
  const endPan = () => { state.pan = null; over.classList.remove('panning'); };
  over.addEventListener('pointercancel', () => { endPan(); state.drag = null; drawOver(); });
  over.addEventListener('pointerup', () => {
    if (state.pan) { endPan(); return; }
    if (!state.drag) return;
    const [a, b] = state.drag;
    state.drag = null;
    if (Math.abs(b - a) > 6) {
      zoomTo(tAt(Math.min(a, b)), tAt(Math.max(a, b)) - tAt(Math.min(a, b)));
    } else drawOver();
  });
  over.addEventListener('dblclick', () => { state.zoom = null; render(); });
  $('#unzoom').addEventListener('click', () => { state.zoom = null; render(); });
}

// ---- Histograms ----

// Bars on a log axis, so that a few stray frames show next to thousands of good ones.
function drawBars(canvas, bars, xTitle, counted = 'frames', none = 'Nothing recorded in this span') {
  const box = canvas.parentElement;
  const w = box.clientWidth, h = box.clientHeight;
  const g = setup(canvas, w, h);
  const m = { l: 50, r: 10, t: 22, b: 40 };
  const pw = w - m.l - m.r, ph = h - m.t - m.b;
  const total = bars.reduce((a, b) => a + b.n, 0);
  const max = Math.max(10, ...bars.map(b => b.n));
  const top = Math.ceil(Math.log10(max));
  const sy = n => (n > 0 ? m.t + ph - (Math.max(0, Math.log10(n)) / top) * (ph - 6) - 6 : m.t + ph);
  g.font = '11px system-ui, sans-serif';
  g.textBaseline = 'middle';
  g.lineWidth = 1;
  for (let e = 0; e <= top; e++) {
    const yy = Math.round(sy(10 ** e)) + 0.5;
    g.strokeStyle = css('--grid');
    g.beginPath(); g.moveTo(m.l, yy); g.lineTo(w - m.r, yy); g.stroke();
    g.fillStyle = css('--muted');
    g.textAlign = 'right';
    g.fillText(e < 4 ? num(10 ** e) : `10^${e}`, m.l - 8, yy);
  }
  g.strokeStyle = css('--axis');
  g.beginPath(); g.moveTo(m.l, m.t + ph + 0.5); g.lineTo(w - m.r, m.t + ph + 0.5); g.stroke();
  const bw = pw / bars.length;
  const labelEvery = Math.ceil(bars.length / Math.max(1, Math.floor(pw / 46)));
  bars.forEach((b, i) => {
    const x = m.l + i * bw;
    if (b.n > 0) {
      g.fillStyle = css(b.color);
      const yy = sy(b.n);
      g.fillRect(x + Math.max(1, bw * 0.12), yy, bw - 2 * Math.max(1, bw * 0.12), m.t + ph - yy);
      if (bw > 34) {
        g.fillStyle = css('--text-2');
        g.textAlign = 'center';
        // Its share where that is 1 % or more, its count where it is a few among many.
        g.fillText(b.n < 0.01 * total ? num(b.n) : pct(b.n, total), x + bw / 2, yy - 9);
      }
    }
    if (b.label != null && (i % labelEvery === 0 || bars.length <= 6)) {
      g.fillStyle = css('--muted');
      g.textAlign = b.edge ? 'center' : 'center';
      g.fillText(b.label, b.edge ? x : x + bw / 2, m.t + ph + 12);
    }
  });
  g.fillStyle = css('--muted');
  g.textAlign = 'center';
  g.fillText(total ? xTitle : none, m.l + pw / 2, h - 8);
  g.textAlign = 'right';
  g.fillText(counted, m.l - 8, 8);
}

function drawHists(T) {
  // Ten bins, labelled at their left edges. Under 0.5 is the choppy half.
  drawBars($('#hist-smooth'), T.smooths.map((n, i) => ({ n, label: (i / 10).toString(), edge: true, color: i < 5 ? '--critical' : '--series' })),
    'Smoothness of each second: 0 choppy, 1 smooth', 'seconds',
    T.rows ? 'No second of this span is rated: it was recorded before they were' : undefined);
  drawBars($('#hist-gaps'), T.gaps.map((n, i) => ({ n, label: i === 4 ? '5+' : String(i + 1), color: i === 0 ? '--series' : '--critical' })),
    'Refresh periods between one frame and the next');
  // 22 bins: under -1 ms, twenty of 0.1 ms, 1 ms and over. Labelled at their left edges.
  drawBars($('#hist-errs'), T.errs.map((n, i) => {
    const lo = -1 + (i - 1) * 0.1;
    const off = i === 0 || i === 21 || lo < -0.5 - 1e-9 || lo >= 0.5 - 1e-9;
    return { n, label: i === 0 ? '<' : (+lo.toFixed(1)).toString(), edge: i > 0, color: off ? '--critical' : '--series' };
  }), 'ms from the refresh grid (red: over 0.5 ms off)');
}

// ---- Gaps, boots ----

function renderGaps() {
  const [t0, t1] = span();
  const listed = state.gaps.filter(g => g[0] >= t0 && g[0] <= t1 && g[4] === 'skip');
  setText($('#gaps-card summary'), `Gaps that skipped refreshes (${num(listed.length)} listed in this span)`);
  setText($('#gaps-note'), listed.length > 300 ? 'The latest 300. At most 60 are listed for each minute.' : 'At most 60 are listed for each minute.');
  if (!$('#gaps-card').open) return;
  const rows = listed.slice(-300).reverse().map(g =>
    `<tr data-key="${g[0]}"><td>${stamp(g[0])}</td><td class="num">${ms(g[1])}</td><td class="num">${num(g[2])}</td><td class="dim">${g[3] ? 'mouse moving' : ''}</td></tr>`);
  setHTML($('#gaps'), '<tbody><tr><th>When</th><th class="num">Time between the frames</th><th class="num">Refreshes skipped</th><th></th></tr>' +
    (rows.join('') || '<tr><td class="dim" colspan="4">None.</td></tr>') + '</tbody>');
}

function driverOf(meta) {
  const d = (meta.display_drivers || []).join(', ') || '–';
  return meta.nvidia && d.includes('nvidia') ? `${d} ${meta.nvidia}` : d;
}

function renderBoots() {
  const head = '<tr><th>Booted</th><th>Recorded until</th><th class="num">Frames watched for</th><th>Kernel</th><th>Screen on</th>' +
    '<th class="num">Refreshes</th><th class="num">Skipped</th><th class="num">Longest gap</th><th>Frame time clock</th><th class="num">Events</th></tr>';
  const rows = state.boots.map(b => {
    const T = b.totals || {};
    const skip = T.refreshes ? T.skipped / T.refreshes : 0;
    const level = !T.refreshes ? 'none' : T.clock > 0 || skip >= 0.01 ? 'bad' : skip >= 0.001 ? 'warn' : 'good';
    return `<tr class="pick${b.id === state.boot ? ' shown' : ''}" data-key="${esc(b.id)}" data-boot="${esc(b.id)}" tabindex="0">` +
      `<td><span class="tag">${dot(level)}${stamp(b.meta.booted || b.first)}${b.current ? ' (running)' : ''}</span></td>` +
      `<td>${b.current ? 'now' : stamp(b.last)}</td>` +
      `<td class="num">${T.span ? dur(T.span) : '–'}</td><td>${esc(b.meta.kernel || '–')}</td><td>${esc(driverOf(b.meta))}</td>` +
      `<td class="num">${num(T.refreshes || 0)}</td><td class="num">${T.refreshes ? `${num(T.skipped)} (${pct(T.skipped, T.refreshes)})` : '–'}</td>` +
      `<td class="num">${T.worst_ms ? ms(T.worst_ms) : '–'}</td><td>${T.refreshes ? (T.clock > 0 ? CLOCKS[T.clock] : 'CLOCK_MONOTONIC') : '–'}</td>` +
      `<td class="num">${num(b.event_count ?? 0)}</td></tr>`;
  });
  setHTML($('#boots'), '<tbody>' + head + (rows.join('') || '<tr><td class="dim" colspan="10">No boots recorded yet.</td></tr>') + '</tbody>');
  const sel = $('#boot');
  setHTML(sel, state.boots.map(b =>
    `<option value="${esc(b.id)}"${b.id === state.boot ? ' selected' : ''}>${stamp(b.meta.booted || b.first)}${b.current ? ' (running)' : ''}</option>`).join(''));
  // The list stays as it is while it is open; the boot shown is picked in it once it differs.
  if (state.boot && sel.value !== state.boot) sel.value = state.boot;
}

function renderMeta() {
  const info = state.info, m = info.meta;
  const parts = [m.host, m.kernel && 'kernel ' + m.kernel, 'screen on ' + driverOf(m), ...(m.cmdline || [])].filter(Boolean);
  if (info.mode) parts.push('recording mode: ' + info.mode);
  if (m.nvidia_patches) parts.push('driver patched with ' + m.nvidia_patches.replace(/-[0-9a-f]{12}$/, '').replace(/\+/g, ', '));
  setText($('#meta'), parts.join(' · '));
  setText($('#span-note'), `The boot of ${stamp(m.booted || info.first)}, one point per ${state.res === 'sec' ? 'second' : 'minute'}.`);
  // Always there, zoomed in or not, so that zooming doesn't add a line.
  const [s0, s1] = span();
  setText($('#zoom-note'), `${state.zoom ? 'Zoomed in on' : 'Showing'} ${dur(s1 - s0)}, from ${clock(s0, true)} to ${clock(s1, true)}.`);
  for (const b of $('#range').children) {
    b.setAttribute('aria-pressed', !state.zoom && b.dataset.res === state.preset);
    if (b.dataset.res === 'sec') b.disabled = !state.data.sec.length && state.data.min.length > 0;
  }
  $('#unzoom').disabled = !state.zoom;
  const live = info.current && state.every > 0;
  setHTML($('#live'), info.current
    ? `${dot(live ? 'good' : 'none')}${live ? 'Updated ' : 'As of '}${clock(info.now, true)}`
    : `${dot('none')}An earlier boot`);
}

// The parts whose text follows the span shown (and so wraps onto more or fewer lines, or is
// left out where nothing was recorded) keep the tallest height they had since the boot or the
// window's width was last changed: zooming and panning must not change the height of the page,
// which would move the charts under the pointer and the scrollbar.
const held = new Map();
function holdHeights() {
  for (const el of document.querySelectorAll('.verdict-head, #tiles, .row-head')) {
    el.style.minHeight = '';
    const h = Math.max(held.get(el) || 0, el.offsetHeight);
    held.set(el, h);
    el.style.minHeight = h + 'px';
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
}

// ---- Loading ----

function fail(e) {
  const box = $('#error');
  setText(box, e ? `Can't load the recordings: ${e.message}` : '');
  box.hidden = !e;
}

// Fetch the rows after the ones here (all of them when `fresh`) and draw.
async function update(fresh) {
  const boot = state.boot;
  if (!boot) return;
  const gapsSince = fresh || !state.gaps.length ? 0 : state.gaps[state.gaps.length - 1][0];
  // Both kinds of rows, the listed gaps with the first.
  const [info, byMinute] = await Promise.all(['sec', 'min'].map(res => {
    const rows = state.data[res];
    const since = fresh || !rows.length ? 0 : rows[rows.length - 1][0];
    return api(`/api/update?boot=${encodeURIComponent(boot)}&res=${res}&since=${since}&gaps_since=${res === 'sec' ? gapsSince : 1e12}`);
  }));
  if (boot !== state.boot) return; // Another boot was picked meanwhile.
  for (const [res, answer] of [['sec', info], ['min', byMinute]]) {
    const parsed = parse(answer.rows);
    if (parsed.header.length) state.cols = Object.fromEntries(parsed.header.map((n, i) => [n, i]));
    state.data[res] = fresh ? parsed.rows : state.data[res].concat(parsed.rows);
  }
  const gaps = info.gaps.split('\n').slice(1).filter(Boolean).map(l => { const f = l.split(','); return [+f[0], +f[1], +f[2], +f[3], f[4]]; });
  state.gaps = fresh ? gaps : state.gaps.concat(gaps);
  // By the second, only so many rows are kept: the file has some more until it is next cut.
  if (state.data.sec.length > KEEP_SECONDS) state.data.sec = state.data.sec.slice(-KEEP_SECONDS);
  // A boot of over a month ago has none by the second: it is shown whole.
  if (!state.data.sec.length && state.data.min.length && state.preset === 'sec') state.preset = 'min';
  delete info.rows;
  delete info.gaps;
  state.info = info;
  const mine = state.boots.find(b => b.id === boot);
  if (mine) Object.assign(mine, { totals: info.totals, last: info.last, meta: info.meta, event_count: info.event_count });
  fail(null);
  render();
}

async function loadBoots() {
  const data = await api('/api/boots');
  state.boots = data.boots;
  if (!state.boot || !state.boots.some(b => b.id === state.boot)) {
    const first = state.boots.find(b => b.current) || state.boots[0];
    state.boot = first ? first.id : null;
    state.preset = first && !first.current ? 'min' : 'sec';
  }
  if (!state.boots.length) {
    setText($('#meta'), 'Nothing recorded yet.');
    fail(new Error('nothing is recorded yet. Start the recording with: systemctl --user enable --now refresh-monitor'));
    renderBoots();
  }
}

function schedule() {
  clearTimeout(state.timer);
  if (!state.every) return;
  state.timer = setTimeout(async () => {
    // Only the running boot changes, and only a page that is looked at needs it.
    if (state.info && state.info.current && !document.hidden) {
      try { await update(false); } catch (e) { fail(e); }
    }
    schedule();
  }, state.every * 1000);
}

async function pick(boot, res) {
  state.boot = boot;
  state.preset = res;
  state.zoom = null;
  held.clear();
  state.data = { sec: [], min: [] };
  state.gaps = [];
  try { await update(true); } catch (e) { fail(e); }
}

async function main() {
  const saved = localStorage.getItem('refresh_stats.every');
  if (saved !== null && !isNaN(+saved)) state.every = +saved;
  $('#every').value = String(state.every);
  $('#every').addEventListener('change', ev => {
    state.every = +ev.target.value;
    localStorage.setItem('refresh_stats.every', String(state.every));
    schedule();
    render();
  });
  // Now, whatever the updates are set to: the rows since the last ones, and the list of boots.
  $('#refresh').addEventListener('click', async ev => {
    const button = ev.currentTarget;
    if (button.disabled) return;
    button.disabled = true;
    button.classList.add('busy');
    try {
      await loadBoots();
      await update(false);
    } catch (e) { fail(e); }
    button.classList.remove('busy');
    button.disabled = false;
    schedule(); // The next update a full interval from now.
  });
  $('#boot').addEventListener('change', ev => {
    const b = state.boots.find(x => x.id === ev.target.value);
    pick(ev.target.value, b && b.current ? 'sec' : 'min');
  });
  $('#range').addEventListener('click', ev => {
    const res = ev.target.dataset.res;
    // The rows of both are here already.
    if (res && state.info) { state.preset = res; state.zoom = null; render(); }
  });
  const open = ev => {
    const tr = ev.target.closest('tr.pick');
    if (!tr || (ev.type === 'keydown' && ev.key !== 'Enter')) return;
    const b = state.boots.find(x => x.id === tr.dataset.boot);
    pick(tr.dataset.boot, b && b.current ? 'sec' : 'min');
    window.scrollTo({ top: 0 });
  };
  $('#boots').addEventListener('click', open);
  $('#boots').addEventListener('keydown', open);
  $('#gaps-card').addEventListener('toggle', renderGaps);
  wirePointer();
  const setTool = tool => {
    state.tool = tool === 'select' ? 'select' : 'pan';
    for (const b of $('#tool').children) b.setAttribute('aria-pressed', b.dataset.tool === state.tool);
    $('#over').classList.toggle('pans', state.tool === 'pan');
  };
  setTool(localStorage.getItem('refresh_stats.tool'));
  $('#tool').addEventListener('click', ev => {
    if (!ev.target.dataset.tool) return;
    setTool(ev.target.dataset.tool);
    localStorage.setItem('refresh_stats.tool', state.tool);
  });
  let resizing = null;
  window.addEventListener('resize', () => { clearTimeout(resizing); resizing = setTimeout(() => { held.clear(); render(); }, 80); });
  document.addEventListener('visibilitychange', () => { if (!document.hidden && state.info && state.info.current && state.every) update(false).catch(fail); });
  // The list of boots again now and then: a new boot's first minute, an earlier boot's totals.
  setInterval(() => { if (!document.hidden) loadBoots().then(renderBoots).catch(() => {}); }, 60000);
  try {
    // ?boot=ID opens on that boot.
    const asked = new URLSearchParams(location.search).get('boot');
    if (asked) Object.assign(state, { boot: asked, preset: 'min' });
    await loadBoots();
    if (state.boot) await update(true);
  } catch (e) { fail(e); }
  schedule();
}

main();
