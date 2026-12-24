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
const { $, SVG, el, keyDot, themeColor, lineIcon, tip } = ui;
// (The numbers are worked out in numerics.js, which is loaded before this: what a transfer
// function is at a frequency, its curves, margins, closed loop, time responses. This file
// is the page: what shows, and what is done with the mouse and the keys.)
const EYE_ICON =
  '<path d="M2 10s3-5.500 8-5.500S18 10 18 10s-3 5.500-8 5.500S2 10 2 10z"/><circle cx="10" cy="10" r="2.300"/>';
const EYE_SOME_ICON =
  '<path stroke-dasharray="2 2.2" d="M2 10s3-5.500 8-5.500S18 10 18 10s-3 5.500-8 5.500S2 10 2 10z"/><circle cx="10" cy="10" r="2.300"/>';
const EYE_OFF_ICON =
  '<path d="M4.300 6.800C2.800 8.200 2 10 2 10s3 5.500 8 5.500c1.300 0 2.500-.400 3.500-.900M8 4.800c.600-.200 1.300-.300 2-.300 5 0 8 5.500 8 5.500s-.700 1.400-2.100 2.800"/><path d="M3.500 3.500l13 13"/>';
const FIT_ICON =
  '<path d="M3.500 7.500v-4h4M16.500 7.500v-4h-4M3.500 12.500v4h4M16.500 12.500v4h-4"/><rect x="7" y="7" width="6" height="6" rx="1"/>';
// (A card's: folded to its title or open again, all of the tab or back among the others.)
const FOLD_ICON = '<path d="M5 14.500h10"/>';
const UNFOLD_ICON = '<path d="M5 5.500h10M6.500 10.500l3.500 3.500 3.500-3.500"/>';
const MAX_ICON = '<rect x="4.500" y="4.500" width="11" height="11" rx="1.500"/>';
const UNMAX_ICON =
  '<rect x="4" y="7.500" width="8.500" height="8.500" rx="1.500"/><path d="M7.500 7.500v-2a1.500 1.500 0 0 1 1.500-1.500h5.500a1.500 1.500 0 0 1 1.500 1.500v5.500a1.500 1.500 0 0 1-1.500 1.500h-2"/>';
const X_ICON = '<path d="M5.500 5.500l9 9M14.500 5.500l-9 9"/>';
const LOCUS_ICON =
  '<path d="M10 2.500v15M2.500 10h15"/><path d="M4 10c2.500 0 3.500-1 4.500-3s2-3.500 4-4.500"/><path d="M4 10c2.500 0 3.500 1 4.500 3s2 3.500 4 4.500"/>';
// (A margin: the room between two lines.)
// (Only just stable: a warning sign. Not known: a question mark.)
const MARGINAL_ICON =
  '<path d="M10 3l7.500 13.500h-15z"/><path d="M10 8.500v3.500M10 14.300v.010"/>';
const UNKNOWN_ICON =
  '<path d="M6.500 7.500a3.500 3.500 0 1 1 5.300 3c-1.200.700-1.800 1.300-1.800 2.500"/><path d="M10 16v.010"/>';
// (A gain that falls through the 0 dB line, and its margin measured from the curve up to it.)
const MARGINS_ICON =
  '<path d="M2 6.500h16"/><path d="M2.500 3.500c5 0 6 1.500 8 6s4 7 7 7"/><path d="M14 8v6" stroke-dasharray="1.200 1.800"/>';
const VAR_ICON =
  '<path d="M4 6.500h9.500M11 4l2.500 2.500L11 9M16 13.500H6.500M9 11l-2.500 2.500L9 16"/>';
const TABS_ICON = '<path d="M3 7.500h14v9H3z"/><path d="M3 7.500v-3.500h5v3.500M8 5.500h4.500v2"/>';
const MENU_ICON = '<path d="M4 6h12M4 10h12M4 14h12"/>';
const PLUS_ICON = '<path d="M10 4.500v11M4.500 10h11"/>';
const DERIVED_ICON =
  '<circle cx="4.500" cy="7" r="2"/><path d="M6.500 7h3M15 7h2.500M16 7v6.500H4.500V9"/><rect x="9.500" y="4.500" width="5.500" height="5" rx="1"/>';
const EDIT_ICON = '<path d="M4 16l.800-3.300L13.500 4l2.500 2.500-8.700 8.700z"/>';
const TRASH_ICON = '<path d="M4.500 6h11M8 6V4h4v2M6 6l.700 10.500h6.600L14 6"/>';
// (What goes in, for where that is chosen: the impulse at 0, the step to 1, the ramp.)
const INPUT_ICONS = {
  imp: '<path d="M3 3v14h14"/><path d="M7 16.500V5.500"/><path d="M5 8l2-2.500L9 8"/>',
  step: '<path d="M3 3v14h14"/><path d="M4.500 14.500h3v-7h9"/>',
  ramp: '<path d="M3 3v14h14"/><path d="M4.500 15.500h2.500l8.500-9.500"/>',
};
const TIME_ICON =
  '<path d="M3 3v14h14"/><path d="M4.500 14.500c2-9 3.500-9.500 5.500-6.500s3 1 6 1"/>';
const GEAR_ICON =
  '<path d="M8.67 4.46L8.88 2.48L11.12 2.48L11.33 4.46L12.98 5.14L14.52 3.89L16.11 5.48L14.86 7.02L15.54 8.67L17.52 8.88L17.52 11.12L15.54 11.33L14.86 12.98L16.11 14.52L14.52 16.11L12.98 14.86L11.33 15.54L11.12 17.52L8.88 17.52L8.67 15.54L7.02 14.86L5.48 16.11L3.89 14.52L5.14 12.98L4.46 11.33L2.48 11.12L2.48 8.88L4.46 8.67L5.14 7.02L3.89 5.48L5.48 3.89L7.02 5.14z"/><circle cx="10" cy="10" r="2.400"/>';
const KIND_ICONS = {
  imp: '<path d="M3 3v14h14"/><path d="M4.500 14.500V5.500c2 4 4 7.500 11.500 8.500"/>',
  step: '<path d="M3 3v14h14"/><path d="M4.500 14.500c2-9 3.500-9.500 5.500-6.500s3 1 6 1"/>',
  ramp: '<path d="M3 3v14h14"/><path d="M4.500 14.500c3 0 4-1 11.500-9"/>',
};
const SAVE_ICON =
  '<path d="M4 3.500h9.500l2.500 2.500v10.500H4z"/><path d="M7 3.500v4h5.500v-4M7 16.500v-5h6v5"/>';
const ONLY_ICON =
  '<circle cx="10" cy="10" r="6.500"/><circle cx="10" cy="10" r="2" fill="currentColor"/>';
// (Of a layout of the plots that was saved: two over one.)
const CUSTOM_ICON =
  '<rect x="3" y="3" width="14" height="14" rx="1.500"/><path d="M3 9.500h14M10 9.500v7.500"/>';
// (Hold this one in view: the curve stands out wherever the mouse is.)
const FOCUS_ICON =
  '<circle cx="10" cy="10" r="5.500"/><circle cx="10" cy="10" r="1.800"/><path d="M10 1.500v3M10 15.500v3M1.500 10h3M15.500 10h3"/>';
const PIN_ICON = '<path d="M7 3h6M8 3v5l-2.500 3v1.500h9V11L12 8V3M10 12.500V18"/>';
// (A function that is kept as samples: values at some places, on stems.)
const SAMPLES_ICON =
  '<path d="M2.500 16.500h15M5 16.500v-4M8.500 16.500v-8.500M12 16.500v-10M15.500 16.500v-5.500"/>' +
  '<circle cx="5" cy="11" r="1.300"/><circle cx="8.500" cy="6.500" r="1.300"/>' +
  '<circle cx="12" cy="5" r="1.300"/><circle cx="15.500" cy="9.500" r="1.300"/>';
const UNFOCUS_ICON =
  '<circle cx="10" cy="10" r="5.500"/><path d="M10 1.500v3M10 15.500v3M1.500 10h3M15.500 10h3M6 6l8 8"/>';
const PLOTS_ICON =
  '<rect x="3" y="3" width="6" height="14" rx="1"/><rect x="11" y="3" width="6" height="6" rx="1"/><rect x="11" y="11" width="6" height="6" rx="1"/>';
// The icon of each plot, as in its title (index.html).
const PLOT_ICONS = {
  bode: '<path d="M3 3v14h14"/><path d="M5.500 6.500h4.500c2 0 3 5.500 6.500 5.500"/>',
  // (Low where the loop's gain is high, a hump, then 1: the sensitivity.)
  sens: '<path d="M3 3v14h14"/><path d="M4.500 14c3.500 0 5-1 6.500-5 .800-2.200 1.800-2.800 2.800-1.600.700.800 1.300 1.100 2.700 1.100"/>',
  nyq: '<path d="M10 2.500v15M2.500 10h15"/><circle cx="12.500" cy="10" r="4"/>',
  nic: '<path d="M3 3v14h14"/><path d="M6 4.500c0 6 2 8.500 9.500 9.500"/><ellipse cx="11.500" cy="8" rx="3" ry="2"/>',
  rl: LOCUS_ICON,
  ...KIND_ICONS,
};

// A number as it is read: `sig` figures, a real minus sign.
function num(v, sig = 4) {
  if (!Number.isFinite(v)) return Number.isNaN(v) ? "–" : v > 0 ? "∞" : "−∞";
  if (v === 0) return "0";
  const a = Math.abs(v);
  const s =
    a >= 1e5 || a < 1e-3
      ? v
          .toExponential(sig - 1)
          .replace(/\.?0+e/, "e")
          .replace("e+", "e")
      : String(Number(v.toPrecision(sig)));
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
// (`bodeKind` is which of the two its button is of: the Bode plot of the transfer function,
// or of its sensitivities. `unstable` and `nonminimum`: whether the sensitivity plot marks
// where the loop's poles and zeros in the right half plane are. `side`: how wide the panel
// is, if it was made another width.)
const prefs = {
  hz: false,
  mirror: true,
  circle: true,
  grid: true,
  sync: true,
  // (The parameters that show as a line in the Bode and sensitivity plots, by name.)
  paramLines: [],
  // (Whether the transfer function under the mouse stands out, the others dim.)
  highlight: true,
  split: null,
  tool: "pan",
  kind: "step",
  bodeKind: "bode",
  custom: "",
  inputs: true,
  margins: true,
  autoY: true,
  focusY: true,
  titles: {},
  per: {},
  factored: true,
  unstable: true,
  nonminimum: true,
  need: { show: true, gm: 8, pm: 45 },
  side: 0,
  plotted: {},
  tabsSeen: [],
  layoutSeen: "",
  folded: {},
  splitsSeen: {},
};
// (A plot over time is one of a kind, "imp", "step" or "ramp", or another of that kind,
// "step:2": as many of a kind as a layout has, each with the responses that are put in it.)
const kindOf = (plot) => {
  const m = /^(imp|step|ramp)(?::([2-9]|[1-9]\d))?$/.exec(typeof plot === "string" ? plot : "");
  return m ? m[1] : null;
};
// (So is any plot: one of a type, "bode", or another of that type, "bode:2", each with what
// was put in it. `typeOf` is the type of any plot, `kindOf` the kind of one over time.)
const typeOf = (plot) => {
  const m = /^([a-z]+)(?::([2-9]|[1-9]\d))?$/.exec(typeof plot === "string" ? plot : "");
  return m && PLOTS.includes(m[1]) ? m[1] : null;
};
const isPlot = (name) => !!typeOf(name);
const nameOf = (plot) => PLOT_NAMES[typeOf(plot)];
// (What its card says it is: the title it was given there, else its name.)
const TITLE_MOST = 80;
// (A plot over time says what goes in after its title, to choose there: "Response" "to Step".)
const TIME_WORDS = { imp: "Impulse", step: "Step", ramp: "Ramp" };
const baseTitle = (plot) => prefs.titles[plot] || (kindOf(plot) ? "Response" : nameOf(plot));
const titleOf = (plot) =>
  kindOf(plot) ? `${baseTitle(plot)} to ${TIME_WORDS[kindOf(plot)]}` : baseTitle(plot);
// (What a plot can have for itself of the options, `prefs.per`.)
const PER_PLOT = [
  "inputs",
  "autoY",
  "margins",
  "unstable",
  "nonminimum",
  "mirror",
  "circle",
  "grid",
];
const KINDS = ["imp", "step", "ramp"],
  BODES = ["bode", "sens"],
  PLOTS = ["bode", "sens", "nyq", "nic", "rl", ...KINDS],
  TOOLS = ["pan", "zoom"];
// (How many tabs there can be, and how long the name of one.)
const TABS_MOST = 40,
  TAB_NAME_MOST = 40;
(function loadPrefs() {
  const saved = remembered.read();
  for (const k of ["hz", "mirror", "circle", "grid", "sync", "highlight"])
    if (typeof saved[k] === "boolean") prefs[k] = saved[k];
  if (Array.isArray(saved.paramLines))
    prefs.paramLines = saved.paramLines.filter((n) => typeof n === "string").slice(0, 64);
  // (A cookie of before the plots could be split has the one plot that showed, as `layout`.)
  prefs.split =
    readSplit(saved.split) ||
    (PLOTS.includes(saved.layout) ? { plot: saved.layout } : defaultSplit());
  if (TOOLS.includes(saved.tool)) prefs.tool = saved.tool;
  if (KINDS.includes(saved.kind)) prefs.kind = saved.kind;
  if (BODES.includes(saved.bodeKind)) prefs.bodeKind = saved.bodeKind;
  for (const k of ["unstable", "nonminimum"]) if (saved[k] === false) prefs[k] = false;
  if (Number.isFinite(saved.side) && saved.side > 0) prefs.side = saved.side;
  if (saved.margins === false) prefs.margins = false;
  if (saved.autoY === false) prefs.autoY = false;
  if (saved.factored === false) prefs.factored = false;
  // (The margins that a loop should keep, for the Nichols chart's box.)
  if (saved.need && typeof saved.need === "object") {
    if (saved.need.show === false) prefs.need.show = false;
    if (Number.isFinite(saved.need.gm)) prefs.need.gm = clamp(saved.need.gm, 0, NEED.gm);
    if (Number.isFinite(saved.need.pm)) prefs.need.pm = clamp(saved.need.pm, 0, NEED.pm);
  }
  // (Whether a time response shows what goes in too: it does, unless that was turned off.)
  // (Whether what goes in shows, in every plot over time: once it was said of each kind.)
  if (
    saved.inputs === false ||
    (saved.inputs === undefined &&
      saved.input &&
      KINDS.every((kind) => saved.input[kind] === false))
  )
    prefs.inputs = false;
  if (saved.focusY === false) prefs.focusY = false;
  // (The titles that plots were given, by their names.)
  // (What is set of one plot alone, by its name: whether its input shows, and whether its y
  // range follows the curves.)
  if (saved.per && typeof saved.per === "object")
    for (const [plot, set] of Object.entries(saved.per)) {
      if (!isPlot(plot) || !set || typeof set !== "object") continue;
      const own = {};
      for (const key of PER_PLOT) if (typeof set[key] === "boolean") own[key] = set[key];
      if (Object.keys(own).length) prefs.per[plot] = own;
    }
  if (saved.titles && typeof saved.titles === "object")
    for (const [plot, title] of Object.entries(saved.titles))
      if (isPlot(plot) && typeof title === "string" && title.trim())
        prefs.titles[plot] = title.trim().slice(0, TITLE_MOST);
  if (typeof saved.custom === "string") prefs.custom = saved.custom;
  // (The tabs: a layout each, of which one shows. Without them, the one layout is the one tab.)
  const tabs = readTabs(saved.tabs, 1);
  if (tabs) {
    prefs.tabs = tabs;
    prefs.tab = clamp(Math.round(saved.tab) || 0, 0, tabs.length - 1);
    prefs.split = tabs[prefs.tab].split;
  }
  prefs.tabCount =
    Number.isInteger(saved.tabCount) && saved.tabCount > 0
      ? saved.tabCount
      : tabs
        ? tabs.length
        : 1;
  // (The plots over time that Julia named: which plot each is, and what went in when it was
  // last seen.)
  for (const key of ["placed", "declared"]) {
    prefs[key] = {};
    if (saved[key] && typeof saved[key] === "object")
      for (const [name, v] of Object.entries(saved[key]))
        if (
          typeof v === "string" &&
          kindOf(key === "placed" ? v : v === "imp" || v === "step" || v === "ramp" ? v : "")
        )
          prefs[key][name] = v;
  }
  // (The other plots that Julia declared, by their names, and the tabs that it has named.)
  prefs.plotted = {};
  if (saved.plotted && typeof saved.plotted === "object")
    for (const [name, v] of Object.entries(saved.plotted))
      if (isPlot(v) && !kindOf(v)) prefs.plotted[name] = v;
  // (The plots whose cards are folded to their titles.)
  prefs.folded = {};
  if (saved.folded && typeof saved.folded === "object")
    for (const [plot, on] of Object.entries(saved.folded))
      if (isPlot(plot) && on === true) prefs.folded[plot] = true;
  // (By the tab's name, what Julia last said of its splits, as a short sum of it.)
  prefs.splitsSeen = {};
  if (saved.splitsSeen && typeof saved.splitsSeen === "object")
    for (const [tab, sum] of Object.entries(saved.splitsSeen).slice(0, TABS_MOST + 1))
      if (typeof sum === "string") prefs.splitsSeen[tab.slice(0, TAB_NAME_MOST)] = sum.slice(0, 16);
  prefs.layoutSeen = typeof saved.layoutSeen === "string" ? saved.layoutSeen.slice(0, 80) : "";
  prefs.tabsSeen = Array.isArray(saved.tabsSeen)
    ? saved.tabsSeen.filter((name) => typeof name === "string").slice(0, TABS_MOST)
    : [];
})();
let placing = 0; // (counted on with every change to the options: see declaredIn)
const savePrefs = () => {
  placing++;
  tabsKept();
  remembered.write(prefs);
  noted();
};

// The tabs of the work area (`prefs.tabs`: a name and a layout each, `prefs.tab` the one
// that shows): each a layout of the same plots, which is set and arranged as the one layout
// was. A plot is the same plot in every tab that has it: its title, its view, what is in it.
// The layout that shows is `prefs.split`, as ever; `tabsKept` has the tab that shows be that.
function readTabs(list, least = 2) {
  if (!Array.isArray(list)) return undefined;
  const tabs = list
    .slice(0, TABS_MOST)
    .map((o) => {
      const split = o && typeof o.name === "string" && o.name.trim() ? readSplit(o.split) : null;
      // (`max`: the plot of it that fills the tab, if one does.)
      return split
        ? {
            name: o.name.replace(/\s+/g, " ").trim().slice(0, TAB_NAME_MOST),
            split,
            ...(isPlot(o.max) ? { max: o.max } : {}),
          }
        : null;
    })
    .filter(Boolean);
  return tabs.length >= least ? tabs : undefined;
}
function tabsKept() {
  if (!Array.isArray(prefs.tabs) || !prefs.tabs.length) {
    prefs.tabs = [{ name: "Layout 1", split: prefs.split }];
    prefs.tab = 0;
  }
  prefs.tab = clamp(Math.round(prefs.tab) || 0, 0, prefs.tabs.length - 1);
  prefs.tabs[prefs.tab].split = prefs.split;
  return prefs.tabs;
}
// (The plots of all the tabs, and whether one is in a tab that does not show.)
const plotsAnywhere = () => [...new Set(tabsKept().flatMap((o) => plotsOf(o.split)))];
const elsewhere = (plot) =>
  tabsKept().some((o, i) => i !== prefs.tab && plotsOf(o.split).includes(plot));

// Which plots show is a tree: a plot, { plot }, or a split, { dir: "row" or "col", kids: its
// parts, sizes: what share of it each has }. A plot is in it once at most.
function defaultSplit() {
  const usual = {
    dir: "row",
    sizes: [0.5, 0.5],
    kids: [
      { plot: "bode" },
      { dir: "col", sizes: [0.5, 0.5], kids: [{ plot: "nyq" }, { plot: "nic" }] },
    ],
  };
  // (With plots over time that Julia named: those beside it, one over the other.)
  const named = [...new Set(Object.values(prefs.placed || {}))];
  if (!named.length) return usual;
  const column =
    named.length === 1
      ? { plot: named[0] }
      : {
          dir: "col",
          sizes: named.map(() => 1 / named.length),
          kids: named.map((plot) => ({ plot })),
        };
  return {
    dir: "row",
    sizes: [0.58, 0.42],
    kids: [
      {
        dir: "col",
        sizes: [0.62, 0.38],
        kids: [
          { plot: "bode" },
          { dir: "row", sizes: [0.5, 0.5], kids: [{ plot: "nyq" }, { plot: "nic" }] },
        ],
      },
      column,
    ],
  };
}
// What was saved, as far as it is such a tree (or nothing).
// (A tab can have no plot yet: a split without parts, `emptySplit`.)
const emptySplit = () => ({ dir: "row", kids: [], sizes: [] });
const isEmpty = (t) => !t.plot && !t.kids.length;
function readSplit(t, seen = new Set(), depth = 0) {
  if (!t || typeof t !== "object" || depth > 8) return null;
  if (!depth && typeof t.plot !== "string" && Array.isArray(t.kids) && !t.kids.length)
    return emptySplit();
  if (typeof t.plot === "string") {
    if (!isPlot(t.plot) || seen.has(t.plot)) return null;
    seen.add(t.plot);
    return { plot: t.plot };
  }
  if ((t.dir !== "row" && t.dir !== "col") || !Array.isArray(t.kids)) return null;
  const kids = [],
    sizes = [];
  t.kids.forEach((k, i) => {
    const kid = readSplit(k, seen, depth + 1),
      size = Array.isArray(t.sizes) ? Number(t.sizes[i]) : NaN;
    if (kid) {
      kids.push(kid);
      sizes.push(size > 0 && Number.isFinite(size) ? size : 1);
    }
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
  const kids = [],
    sizes = [];
  t.kids.forEach((k, i) => {
    const kid = without(k, plot);
    if (kid) {
      kids.push(kid);
      sizes.push(t.sizes[i]);
    }
  });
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
    return {
      dir: side === "left" || side === "right" ? "row" : "col",
      sizes: [0.5, 0.5],
      kids: first ? [{ plot }, t] : [t, { plot }],
    };
  }
  return { dir: t.dir, sizes: t.sizes, kids: t.kids.map((k) => beside(k, target, plot, side)) };
}
const sameShape = (a, b) =>
  a.plot || b.plot
    ? a.plot === b.plot
    : a.dir === b.dir &&
      a.kids.length === b.kids.length &&
      a.kids.every((k, i) => sameShape(k, b.kids[i]));

// The view of the plots is the user's: the page fits a plot to its curves only until they
// move it (it is then no longer `auto`), and for a new run of Julia. A reload leaves the
// views, and what is hidden, as they were (sessionStorage).
const SESSION_KEY = "control_plots_view";
let session = {
  run: null,
  shown: {},
  views: {},
  time: {},
  wires: {},
  span: {},
  plots: {},
  loci: {},
  margins: {},
};
try {
  const s = JSON.parse(sessionStorage.getItem(SESSION_KEY));
  if (s && typeof s === "object" && s.shown && s.views) session = s;
  if (!session.time || typeof session.time !== "object") session.time = {};
  if (!session.loci || typeof session.loci !== "object") session.loci = {};
  if (!session.wires || typeof session.wires !== "object") session.wires = {};
  if (!session.plots || typeof session.plots !== "object") session.plots = {};
  if (!session.margins || typeof session.margins !== "object") session.margins = {};
  if (!session.span || typeof session.span !== "object") session.span = {};
} catch (e) {}
if (!session.looks || typeof session.looks !== "object") session.looks = {};
if (!session.derived || typeof session.derived !== "object") session.derived = {};
if (!session.vars || typeof session.vars !== "object") session.vars = {};
if (!session.params || typeof session.params !== "object") session.params = {};
let sessionTimer = 0;
function saveSession() {
  noted();
  clearTimeout(sessionTimer);
  sessionTimer = setTimeout(() => {
    session.views = {};
    for (const g of groups)
      if (!g.auto)
        session.views[g.name] = g.panes.map((p) => [p.xr.start, p.xr.end, p.yr.start, p.yr.end]);
    session.hz = prefs.hz;
    try {
      sessionStorage.setItem(SESSION_KEY, JSON.stringify(session));
    } catch (e) {}
  }, 200);
}

// ---- The transfer functions -----------------------------------------------------------
// A colour as BokehJS takes it, of anything that CSS takes; nothing if it is not a colour.
const inks = document.createElement("canvas").getContext("2d");
function cssColor(c) {
  if (typeof c !== "string" || !c || !CSS.supports("color", c)) return null;
  inks.fillStyle = "#000";
  inks.fillStyle = c;
  return inks.fillStyle;
}
const CATS = 6;
const DASHES = { solid: [], dash: [9, 5], dot: [2, 4], dashdot: [9, 4, 2, 4] };

// The Julia code that plots what the page shows: a call of control_plots for each transfer
// function, with what the list has set of it (whether it shows and in which plots, its
// margins, root locus, time responses and sensitivity), as far as that is not what
// control_plots does without being told. The transfer functions are taken to be there, each
// in a variable of its label's name. (Not the plots' layout, views and settings: those are
// the page's.)
const JULIA_WORDS = new Set(
  "baremodule begin break catch const continue do else elseif end export false finally for function global if import let local macro module quote return struct true try using while".split(
    " ",
  ),
);
const JULIA_SIGNALS = {
  yc: "reference",
  w: "input_error",
  v: "noise",
  y: "output",
  e: "error",
  u: "control",
};
function juliaCode() {
  const text = (s) => JSON.stringify(String(s)).replace(/\$/g, "\\$");
  const names = new Set(),
    lines = [];
  // The layout first: the tabs, and in each the plots that it has, every one declared with
  // its title (told apart by a number where two have the same) and kept in a variable,
  // which the transfer functions then say that they are in. A plot that several tabs have
  // is of the first of them. (Where each plot is in its tab, and how large, is the page's.)
  const JULIA_KINDS = { imp: ":impulse", step: ":step", ramp: ":ramp" };
  const DECLARES = {
    bode: "control_plots_declare_bode",
    sens: "control_plots_declare_sensitivity",
    nyq: "control_plots_declare_nyquist",
    nic: "control_plots_declare_nichols",
    rl: "control_plots_declare_root_locus",
  };
  const plotVars = new Map(),
    titles = new Set(),
    tabs = tabsKept();
  // (Plots over time that go together have one duration, which the call that says so has.)
  // (How long a time a plot over time is of, as it is now: the end of the time that shows,
  // which is the time that was set, or that the page found, or that the view was taken to.)
  const lasts = (plot) => {
    const g = timeGroupOf(plot),
      seen =
        g && laidOut(g)
          ? g.panes[0].xr.end
          : (session.views[plot] || [])[0]
            ? session.views[plot][0][1]
            : 0;
    const t =
      seen > 0 && Number.isFinite(seen)
        ? seen
        : session.span[plot] > 0
          ? session.span[plot]
          : g && g.found > 0
            ? g.found
            : 0;
    return t > 0 ? +t.toPrecision(4) : 0;
  };
  const inTabs = plotsAnywhere(),
    together = (plot) =>
      (session.synced || []).some(
        (set) => set.includes(plot) && set.filter((q) => inTabs.includes(q)).length > 1,
      );
  const tabbed = tabs.length > 1 || !/^Layout \d+$/.test(tabs[0].name);
  for (const tab of tabs) {
    if (tabbed) lines.push(`control_plots_tab(${text(tab.name)})`);
    // (Where the plots are in the tab: its splits, each a block, a plot of one further in,
    // as an editor that formats the code has it. Not how large each is.)
    const walk = (node, depth) => {
      const pad = "    ".repeat(depth);
      if (node.plot) {
        say(node.plot, pad);
        return;
      }
      if (!node.kids || !node.kids.length) return;
      lines.push(`${pad}@control_plots_${node.dir === "row" ? "vsplit" : "hsplit"} begin`);
      for (const kid of node.kids) walk(kid, depth + 1);
      lines.push(`${pad}end`);
    };
    const say = (plot, pad) => {
      if (plotVars.has(plot)) return;
      let title = baseTitle(plot),
        n = 1;
      while (titles.has(title)) title = `${baseTitle(plot)} ${++n}`;
      titles.add(title);
      let name =
        "plot_" +
        (title
          .toLowerCase()
          .replace(/[^a-z0-9]+/g, "_")
          .replace(/^_+|_+$/g, "") || "1");
      while (names.has(name)) name += "_";
      names.add(name);
      plotVars.set(plot, name);
      const kind = kindOf(plot),
        args = [
          ...(kind && kind !== "step" ? [`input = ${JULIA_KINDS[kind]}`] : []),
          ...(kind && !option("inputs", plot) ? ["show_input = false"] : []),
          ...(kind && lasts(plot) && !together(plot) ? [`duration = ${lasts(plot)}`] : []),
        ];
      lines.push(
        `${pad}${name} = ${kind ? "control_plots_declare_timeseries" : DECLARES[typeOf(plot)]}(${text(title)}${args.length ? "; " + args.join(", ") : ""})`,
      );
    };
    walk(tab.split, 0);
  }
  // (Those whose time axes go together, each set.)
  for (const set of session.synced || []) {
    const those = set.filter((plot) => plotVars.has(plot));
    const span = those.map(lasts).find((v) => v > 0);
    if (those.length > 1)
      lines.push(
        `control_plots_timeseries_sync(${those.map((plot) => plotVars.get(plot)).join(", ")}${span ? `; duration = ${span}` : ""})`,
      );
  }
  const layout = lines.splice(0),
    shows = [];
  for (const sys of systems) {
    // (The variable: the label, if that can be the name of one; else something like it, and
    // the label is said. control_plots finds the label from the variable only in a script.)
    let name = sys.label.replace(/[^A-Za-z0-9_]/g, "_");
    if (!/^[A-Za-z_]/.test(name)) name = "G_" + name;
    while (names.has(name) || JULIA_WORDS.has(name)) name += "_";
    names.add(name);
    const args = name === sys.label ? [] : [`label = ${text(sys.label)}`];
    if (sys.description) args.push(`description = ${text(sys.description)}`);
    // (A derived one is said by what it is made of, not from a variable.)
    // (One written with parameters cannot be said from its numbers: it is taken to be in a
    // variable, as one that was added is; one that names others is derived from that.)
    const d = sys.derived,
      v = sys.variable,
      made = !!sys.parametric && sys.parametric.refs.length > 0,
      what = d || made ? "control_plots_derive" : v ? "control_plots_var" : "control_plots_add";
    if (v) {
      names.delete(name);
      name = `${text(sys.label)}, [${v.offered.map(text).join(", ")}]`;
      args.length = 0;
      if (v.expr !== v.offered[0]) args.push(`choice = ${text(v.expr)}`);
      if (sys.description) args.push(`description = ${text(sys.description)}`);
    }
    if (d) {
      names.delete(name);
      name = text(sys.label) + (d.closed ? "" : ", " + text(d.expr.trim()));
      args.length = 0;
      if (d.closed) args.push(`direct = ${text(d.direct.trim())}`, `loop = ${text(d.loop.trim())}`);
      if (d.description) args.push(`description = ${text(d.description)}`);
    }
    if (made) {
      // (Its label is said first, not as `label`.)
      if (name !== sys.label) args.shift();
      name = `${text(sys.label)}, ${name}`;
    }
    const say = () => {
      const call = `${what}(${name}${args.length ? "; " + args.join(", ") : ""})`;
      lines.push(call.length <= 92 ? call : `${what}(${name};\n    ${args.join(",\n    ")})`);
    };
    // (One that is only there for the others: that is all there is to say of it.)
    if (!sys.listed) {
      args.push("visible = false");
      say();
      continue;
    }
    if (sys.color !== sys.sent.color) args.push(`color = ${text(sys.color)}`);
    else if (sys.said.color !== null)
      args.push(
        `color = ${typeof sys.said.color === "string" ? text(sys.said.color) : sys.said.color}`,
      );
    if (sys.style !== "solid") args.push(`linestyle = :${sys.style}`);
    if (sys.width !== sys.sent.width) args.push(`linewidth = ${sys.width}`);
    else if (sys.said.width !== null) args.push(`linewidth = ${sys.said.width}`);
    if (inMargins(sys)) args.push("margins = true");
    say();
    // Then the plots that it is in, a call for each: of those that a tab has; a root locus
    // that is of it too. One that is added from a variable is said by that, the others by
    // their labels. (Hidden for now: said in each, and only of one that is in a plot.)
    const ref = d || v || made ? text(sys.label) : name;
    const show = (plot, more) => {
      const all = [...more, ...(!isShown(sys) || hidAt(sys, plot) ? ["show = false"] : [])];
      shows.push(
        `control_plots_show(${ref}, ${plotVars.get(plot)}${all.length ? "; " + all.join(", ") : ""})`,
      );
    };
    for (const q of plotVars.keys())
      if (!kindOf(q) && (typeOf(q) === "rl" ? locusSaid(q) === sys : partsOf(sys).includes(q)))
        show(q, []);
    // (Its time responses: each in the plots over time that it was put in, with which
    // controller.)
    if (timeOn(sys)) {
      const w = wiresOf(sys);
      for (const key of w.pairs) {
        const io =
          key === "open"
            ? ":open"
            : `(${key
                .split(":")
                .map((id) => ":" + JULIA_SIGNALS[id])
                .join(" => ")})`;
        for (const q of placesOf(w, key))
          if (plotVars.has(q))
            show(q, [`io = ${io}`, ...(w.k ? [`controller = ${text(w.k)}`] : [])]);
      }
    }
  }
  // (Those that could not be made are said too: what is wrong with one may be a label that
  // is not sent yet.)
  for (const { spec: d } of systems.broken) {
    // (One written with parameters, which these values do not allow: from its variable.)
    if (d.parametric) {
      let name = d.label.replace(/[^A-Za-z0-9_]/g, "_");
      if (!/^[A-Za-z_]/.test(name)) name = "G_" + name;
      const label = name === d.label ? [] : [`label = ${text(d.label)}`],
        more = d.description ? [`description = ${text(d.description)}`] : [],
        all = d.refs.length ? more : label.concat(more),
        args = all.length ? "; " + all.join(", ") : "";
      lines.push(
        d.refs.length
          ? `control_plots_derive(${text(d.label)}, ${name}${args})`
          : `control_plots_add(${name}${args})`,
      );
      continue;
    }
    if (d.var) {
      lines.push(
        `control_plots_var(${text(d.label)}, [${(d.offered || []).map(text).join(", ")}])`,
      );
      continue;
    }
    const args = [
      ...(d.closed ? [`direct = ${text(d.direct.trim())}`, `loop = ${text(d.loop.trim())}`] : []),
      ...(d.description ? [`description = ${text(d.description)}`] : []),
    ];
    lines.push(
      `control_plots_derive(${text(d.label)}${d.closed ? "" : ", " + text(d.expr.trim())}${args.length ? "; " + args.join(", ") : ""})`,
    );
  }
  // The parameters, before the transfer functions that are written with them: each with
  // the value that it has now as the one it starts with, in a variable of its name where
  // that can be the name of one.
  const params = PARAMS.list.map((p) => {
    const args = [
      `min = ${p.min}`,
      `max = ${p.max}`,
      ...(p.log ? ["scale = :log"] : []),
      ...(p.description ? [`description = ${text(p.description)}`] : []),
      // (TeX as it is written: a raw string, where it can be one.)
      ...(p.tex ? [`tex = ${/"|\\$/.test(p.tex) ? text(p.tex) : `raw"${p.tex}"`}`] : []),
      // (Its eye, and whether its line shows now.)
      ...(p.visible ? ["visible = true"] : []),
      ...(paramLineOn(p.name) ? ["show = true"] : []),
    ];
    const named = /^[\p{L}_][\p{L}\p{N}_]*$/u.test(p.name) && !JULIA_WORDS.has(p.name),
      call = `${named ? p.name + " = " : ""}control_plots_param(${text(p.name)}, ${paramNow(p)}`,
      line = `${call}; ${args.join(", ")})`;
    return line.length <= 92 ? line : `${call};\n    ${args.join(",\n    ")})`;
  });
  return (
    [
      "# Layout",
      ...layout,
      "",
      ...(params.length ? ["# Parameters", ...params, ""] : []),
      "# Transfer functions",
      ...lines,
      "",
      "# Plots",
      ...shows,
    ].join("\n") + "\n"
  );
}
// (To the clipboard; the button says for a moment how that went.)
let copied = 0;
async function copyCode() {
  const code = juliaCode(),
    b = $("code"),
    says = b.querySelector("span");
  let ok = true;
  try {
    await navigator.clipboard.writeText(code);
  } catch {
    // (Where the page may not use the clipboard that way: as a selection that is copied.)
    const box = el("textarea");
    box.value = code;
    box.style.position = "fixed";
    box.style.opacity = "0";
    document.body.append(box);
    box.select();
    try {
      ok = document.execCommand("copy");
    } catch {
      ok = false;
    }
    box.remove();
  }
  says.textContent = ok ? "Copied" : "Could Not Copy";
  clearTimeout(copied);
  copied = setTimeout(() => {
    says.textContent = "Code";
  }, 1500);
}

// What Julia wrote, as the page uses it: nothing of it is trusted to be there or to be right.
// ---- Derived transfer functions ----------------------------------------------------------
function derivedSpec(s, label) {
  const text = (v) => (typeof v === "string" ? v : "");
  const closed = s.closed === true;
  return {
    label,
    description: text(s.description).trim(),
    closed,
    expr: closed ? "" : text(s.expr || s.expression),
    direct: closed ? text(s.direct) : "",
    loop: closed ? text(s.loop) : "",
  };
}
// (The derived ones that the file has, by label: the page can say otherwise of each.)
let fileDerived = new Map(),
  fileVars = new Map();
// What was made of the file's entries, and of the derived ones, the last time: read again
// (another derived one, a step back), one that is as it was is the same object, with all
// that was worked out of it (its margins, its sensitivities, its responses through time),
// and nothing of it is worked out again.
const READ = { sent: new WeakMap(), derived: new Map(), none: {} };
// (Something of `o` that is worked out when it is first asked for, and kept.)
function whenAsked(o, key, make) {
  let made = false,
    value;
  Object.defineProperty(o, key, {
    configurable: true,
    enumerable: true,
    get: () => {
      if (!made) {
        made = true;
        value = make();
      }
      return value;
    },
    set: (v) => {
      made = true;
      value = v;
    },
  });
}
// ---- Parameters ---------------------------------------------------------------------------
// The parameters that Julia declared (`params` of the file: `control_plots_param`), each
// with its value as sent, its range and whether its slider is logarithmic. The value that
// one has now is the page's where it has set another (`session.params` by name: { value,
// sent }, only of those that are not as sent, and only while Julia sends the value that it
// was set over), in its range.
// A transfer function that is written with them (`parametric` of its entry: a tree,
// `parametricSystem` of numerics.js) is made of their values, and made again when one of
// those is another, as all that is made of it: the same object with other numbers
// (`renew`), so its lines, its entry in the list and all that is set of it stay as they
// are. `rev` of a transfer function counts on each time.
const PARAMS = {
  list: [],
  by: new Map(),
  // (While a slider is moved: what is there but does not show is not made again until it
  // rests, `idle`; what the tables say waits too, `unsaid`.)
  moving: false,
  idle: null,
  unsaid: new Set(),
  staleSens: new Set(),
  sensSpent: 0,
  settle: new Set(),
  settleNow: false,
  // (Whether the mouse holds a slider of the card, or a line in a plot.)
  held: false,
  frame: 0,
  timer: 0,
  relist: false,
  said: "",
  shown: "",
  rows: new Map(),
};
let REV = 0;
function readParams(doc) {
  const list = [],
    by = new Map();
  for (const p of doc && Array.isArray(doc.params) ? doc.params : []) {
    if (!p || typeof p !== "object" || typeof p.name !== "string" || !p.name.trim()) continue;
    const name = p.name.trim(),
      v = p.value;
    if (by.has(name) || !Number.isFinite(v)) continue;
    let log = p.scale === "log",
      lo = Number.isFinite(p.min) ? p.min : NaN,
      hi = Number.isFinite(p.max) ? p.max : NaN;
    // (A range that is not said, or is none: about the value.)
    if (!(lo < hi)) {
      lo = v > 0 ? v / 10 : v - (Math.abs(v) || 1);
      hi = v > 0 ? v * 10 : v + (Math.abs(v) || 1);
    }
    lo = Math.min(lo, v);
    hi = Math.max(hi, v);
    if (!(lo > 0)) log = false;
    const o = {
      name,
      sent: v,
      min: lo,
      max: hi,
      log,
      description: typeof p.description === "string" ? p.description.trim() : "",
      // (How it is written, in TeX: on its slider and in the tips. Else its name.)
      tex: typeof p.tex === "string" ? p.tex.trim() : "",
      // (Whether it has an eye, to show it as a line in the Bode plots; and whether Julia
      // says that the line shows.)
      visible: p.visible === true || p.show === true,
      show: p.show === true,
    };
    list.push(o);
    by.set(name, o);
  }
  PARAMS.list = list;
  PARAMS.by = by;
}
// The lines of the parameters that Julia says show: once for what it says (after another run
// has started its session), the eye the user's after that. One without an eye has no line.
function paramLinesSaid() {
  const by = PARAMS.by,
    said = PARAMS.list.filter((p) => p.show).map((p) => p.name),
    seen = JSON.stringify(said);
  let lines = prefs.paramLines.filter((n) => !by.has(n) || by.get(n).visible);
  if (session.paramLinesSeen !== seen) {
    session.paramLinesSeen = seen;
    lines = [...new Set([...lines, ...said])];
    saveSession();
  }
  if (lines.length !== prefs.paramLines.length || lines.some((n, i) => n !== prefs.paramLines[i])) {
    prefs.paramLines = lines;
    savePrefs();
  }
}
const paramNow = (p) => {
  const own = session.params[p.name];
  return own && typeof own === "object" && own.sent === p.sent && Number.isFinite(own.value)
    ? clamp(own.value, p.min, p.max)
    : p.sent;
};
// Whether an entry of the file is written with parameters, and can be made of them: { why,
// params, refs }, `why` empty if so; nothing of one that is not written with any. (One that
// is written in a way that this page does not know, or with a parameter that is not
// declared, is as it was sent: its zeros, poles and gain at the values that Julia had.)
const FOLLOWED = new WeakMap();
function followed(s) {
  if (!s.parametric || typeof s.parametric !== "object") return null;
  let f = FOLLOWED.get(s);
  if (f) return f;
  f = { why: "", params: [], refs: [] };
  try {
    compileParametric(s.parametric.tree);
    Object.assign(f, namesIn(s.parametric.tree));
    const lost = f.params.find((name) => !PARAMS.by.has(name));
    if (lost !== undefined) f.why = `The parameter ${lost} is not declared`;
    else if (typeof s.label !== "string" || !s.label.trim()) f.why = "It has no label";
  } catch (e) {
    f.why = String(e.message || e);
  }
  FOLLOWED.set(s, f);
  return f;
}
// What a transfer function has of numbers, and what was worked out of those and kept with
// it: all of it goes when it is made again.
const NUMBERS = [
  "at",
  "own",
  "crit",
  "unbounded",
  "locus",
  "time",
  "rational",
  "reach",
  "sampled",
  "lag",
  "raw",
  "span",
  "loops",
  "responsesBy",
  "responses",
  "delayed",
  "sens",
  "peaks",
  "band",
  "winding",
];
// The transfer function `sys` with the numbers of `fresh` (one just made, of other values of
// the parameters): the same object, so all that is of it stays.
function renew(sys, fresh) {
  const sampled = !!sys.sampled,
    sens = sys.sens;
  for (const key of NUMBERS) delete sys[key];
  delete sys.unfollowed;
  Object.assign(sys, fresh);
  finish(sys);
  // (Its sensitivities, of a loop with a delay, are samples that take tens of milliseconds:
  // while a slider moves, those of the numbers before stay, until it rests, `staleSens`.)
  if (PARAMS.moving && sens && (sys.sampled || (sys.rational && sys.rational.tau))) {
    sys.sens = sens;
    PARAMS.staleSens.add(sys);
  } else PARAMS.staleSens.delete(sys);
  asked(sys);
  sys.rev = ++REV;
  // (Its responses through time are others: those that it has are told so, `curvesOf`.)
  if (sys.curves) sys.curves.old = true;
  // (And what the others have kept of their loops with it as the controller.)
  for (const o of systems) {
    if (o.loops) o.loops.delete(sys);
    if (o.responsesBy) o.responsesBy.delete(sys);
    if (o.delayed) o.delayed.delete(sys);
    if (o.curves && o.curves.K === sys) o.curves.old = true;
  }
  // (What the worker was asked of it is of the numbers before: asked again, `askWorker`.)
  // (A question of it that is on its way stays: what it brings is said until the next.)
  WORKER.asked.delete(sys);
  PARAMS.unsaid.add(sys);
  // (Kept as samples now, or no longer: its entry in the list says so.)
  if (sampled !== !!sys.sampled) PARAMS.relist = true;
}
// What is said of a transfer function in numbers, each worked out when it is first asked
// for, and kept. (Said again of one whose numbers are others: nothing is kept then.)
function asked(sys) {
  // What the table of the margins and the tips say of it is worked out when it is first
  // asked for, not for every transfer function as it is read: that was half of what the
  // page itself took to show them (`whenAsked`).
  whenAsked(sys, "margins", () => margins(sys));
  whenAsked(sys, "bandwidth", () => bandwidthOf(sys));
  // (Or it is told, by the worker that worked it out: `summed`.)
  sys.told = false;
  sys.take = (r) => {
    sys.told = true;
    if (!loop.done) {
      loop.done = true;
      loop.stable = r.stable;
      loop.around = r.around;
      loop.least = r.least;
    }
    sys.margins = r.margins;
    sys.peak = r.peak;
    sys.marginal = r.marginal;
    sys.bandwidth = r.bandwidth;
  };
  // (`closedLoopStable` notes `around` and `least` too.)
  const loop = { done: false };
  const stable = () => {
    if (!loop.done) {
      loop.done = true;
      loop.stable = closedLoopStable(sys);
    }
    return loop.stable;
  };
  Object.defineProperty(sys, "stable", { configurable: true, enumerable: true, get: stable });
  for (const key of ["around", "least"])
    Object.defineProperty(sys, key, {
      configurable: true,
      enumerable: true,
      get: () => (stable(), loop[key]),
      set: (v) => {
        loop[key] = v;
      },
    });
  whenAsked(sys, "peak", () => loopPeaks(sys));
  // (Stable, but only just: a pole of the closed loop with next to no damping, or the
  // curve next to −1. The table says so.)
  whenAsked(
    sys,
    "marginal",
    () =>
      sys.stable === true &&
      ((sys.least && sys.least.damping < 1e-3) || (sys.peak && sys.peak.s.value > 50)),
  );
}
function readSystems(doc) {
  const out = [],
    names = new Set(),
    later = [];
  const list = doc && Array.isArray(doc.systems) ? doc.systems : [];
  let lost = 0;
  list.forEach((s, i) => {
    if (!s || typeof s !== "object") {
      lost++;
      return;
    }
    // (One written with parameters is made after those it names, as the derived ones are.)
    const follows = followed(s);
    if (s.kind === "derived" || s.kind === "var" || (follows && !follows.why)) {
      later.push(s);
      return;
    }
    const had = READ.sent.get(s);
    if (had) {
      names.add(had.label);
      out.push(had);
      return;
    }
    const sys = s.kind === "samples" ? sampledSystem(s) : s.kind === "zpk" ? zpkSystem(s) : null;
    if (!sys) {
      lost++;
      return;
    }
    sys.raw = s;
    add(s, sys, i);
    // (Written with parameters, in a way that this page cannot follow: its tip says so.)
    if (follows) sys.unfollowed = follows.why;
    READ.sent.set(s, sys);
  });
  function add(s, sys, i) {
    let label = typeof s.label === "string" && s.label.trim() ? s.label.trim() : `G${i + 1}`;
    while (names.has(label)) label += "′";
    names.add(label);
    // (Not for the list and the plots, `visible` false: there for the others, as the
    // controller of a loop. It takes none of the page's colours.)
    sys.listed = s.visible !== false;
    const cat = Number.isInteger(s.color) ? s.color - 1 : out.filter((o) => o.listed).length;
    sys.label = label;
    sys.description = typeof s.description === "string" ? s.description : "";
    sys.text = typeof s.text === "string" ? s.text : "";
    sys.tex = typeof s.tex === "string" && s.tex.length <= 20000 ? s.tex : "";
    // (What Julia said of its colour and width, if it did: for the code that says it again.)
    sys.said = {
      color: Number.isInteger(s.color) || (typeof s.color === "string" && s.color) ? s.color : null,
      width: Number.isFinite(s.width) && s.width > 0 ? s.width : null,
    };
    sys.color =
      cssColor(s.color) || cssColor(themeColor(`--cat-${(((cat % CATS) + CATS) % CATS) + 1}`));
    sys.style = Object.hasOwn(DASHES, s.style) ? s.style : "solid";
    sys.width = Number.isFinite(s.width) && s.width > 0 ? clamp(s.width, 0.5, 12) : 2;
    // (Its line as it was sent: the page can give it another, `session.looks`.)
    sys.sent = { color: sys.color, style: sys.style, width: sys.width };
    sys.hidden = s.hidden === true;
    // (In no plot, unless Julia says which: it is carried onto a plot in the page.)
    sys.plots = Array.isArray(s.plots)
      ? PARTS.filter((p) => s.plots.some((name) => PART_OF[name] === p))
      : [];
    // (And the plots that Julia declared, by their names: `prefs.plotted` says which each is.)
    sys.inPlots = Array.isArray(s.in_plots)
      ? s.in_plots.filter((name) => typeof name === "string")
      : [];
    // (And those of its plots that it is hidden in for now, by the names Julia has them by.)
    sys.hiddenIn = Array.isArray(s.hidden_in)
      ? s.hidden_in.filter((name) => typeof name === "string")
      : [];
    finish(sys);
    // (One that is read again as it was has what was worked out of it: `renew` says when
    // its numbers are others.)
    if (!sys.take) asked(sys);
    sys.wantsLocus = s.root_locus === true;
    // (Which responses: the open loop's, or of the closed loop from an input to an output,
    // with another of them as the controller K.)
    const pairs = Array.isArray(s.responses)
      ? RESPONSES.filter((key) => s.responses.includes(key))
      : [];
    sys.wantsWires = {
      k: typeof s.controller === "string" && s.controller ? s.controller : null,
      pairs: pairs.length ? pairs : null,
    };
    // (And in which of the plots over time that Julia named, `response_plots`: by the
    // response, the names of the plots.)
    if (s.response_plots && typeof s.response_plots === "object") {
      const at = {};
      for (const key of pairs) {
        const names = s.response_plots[key];
        const those = Array.isArray(names)
          ? [...new Set(names.map((n) => plotNamed(n, true)).filter(Boolean))]
          : [];
        if (those.length) at[key] = those;
      }
      sys.wantsWires.at = at;
    }
    sys.wantsTime = s.time_response === true || (pairs.length > 0 && s.time_response !== false);
    sys.wantsSens = s.sensitivity === true;
    sys.wantsMargins = s.margins === true;
    out.push(sys);
  }
  // The derived ones, after those they are made of: the file's, then the page's own
  // (`session.derived`, which can also say another thing of one of the file's, or take it
  // away: null). One that cannot be made is in `broken`, with what is wrong with it.
  const specs = new Map(),
    sent = new Map(out.map((o) => [o.label, o]));
  for (const s of later) {
    const label = typeof s.label === "string" ? s.label.trim() : "";
    if (!label || specs.has(label)) continue;
    // (One written with parameters: its tree, the parameters that it names, and the labels
    // of the others that it is made of, `refs`.)
    if (s.kind !== "derived" && s.kind !== "var") {
      const f = followed(s);
      specs.set(label, {
        entry: s,
        spec: {
          label,
          description: typeof s.description === "string" ? s.description.trim() : "",
          parametric: true,
          tree: s.parametric.tree,
          params: f.params,
          refs: f.refs,
        },
      });
      continue;
    }
    // (A variable: one of several of the others, `options`, the one that `choice` says.)
    if (s.kind === "var")
      specs.set(label, {
        entry: s,
        spec: {
          label,
          description: typeof s.description === "string" ? s.description.trim() : "",
          var: true,
          options: (Array.isArray(s.options) ? s.options : []).filter((o) => typeof o === "string"),
          removed: [],
          choice: typeof s.choice === "string" ? s.choice : "",
        },
      });
    else specs.set(label, { entry: s, spec: derivedSpec(s, label) });
  }
  fileDerived = new Map(
    [...specs]
      .filter(([, x]) => !x.spec.var && !x.spec.parametric)
      .map(([label, x]) => [label, x.spec]),
  );
  fileVars = new Map([...specs].filter(([, x]) => x.spec.var).map(([label, x]) => [label, x.spec]));
  for (const [label, d] of Object.entries(session.derived || {})) {
    if (!d || typeof d !== "object") specs.delete(label);
    else
      specs.set(label, {
        entry: (specs.get(label) || {}).entry || READ.none,
        spec: derivedSpec(d, label),
      });
  }
  // The page's variables (`session.vars`): its own, of all the others but those taken out
  // of its list (`removed`); or which one a variable of the file is (null: taken away).
  for (const [label, v] of Object.entries(session.vars || {})) {
    const file = fileVars.get(label);
    if (!v || typeof v !== "object") {
      if (file) specs.delete(label);
      continue;
    }
    const choice = typeof v.choice === "string" ? v.choice : "";
    // (One of the file's can be more than the file says: those carried onto it, `added`.)
    const added = Array.isArray(v.added) ? v.added.filter((o) => typeof o === "string") : [];
    if (file)
      specs.get(label).spec = Object.assign({}, file, {
        choice: choice || file.choice,
        added,
        options: [...new Set([...file.options, ...added])],
      });
    else if (!specs.has(label))
      specs.set(label, {
        entry: READ.none,
        spec: {
          label,
          description: "",
          var: true,
          options: null,
          removed: Array.isArray(v.removed) ? v.removed.filter((o) => typeof o === "string") : [],
          choice,
        },
      });
  }
  const labels = [...new Set([...names, ...specs.keys()])],
    done = new Map(),
    doing = new Set();
  // (Whether `from` is made of `target`, by way of the others too: such a one is not for a
  // variable to be.)
  const madeOf = (d) =>
    d.var
      ? [d.expr || d.choice]
      : d.parametric
        ? d.refs
        : [
            ...namedIn(d.closed ? d.direct : d.expr, labels),
            ...(d.closed ? namedIn(d.loop, labels) : []),
          ];
  const reaches = (from, target, seen = new Set()) => {
    if (from === target) return true;
    const x = specs.get(from);
    if (!x || seen.has(from)) return false;
    seen.add(from);
    return madeOf(x.spec).some((l) => l && reaches(l, target, seen));
  };
  // A variable is the one it is said to be, if that is one it can be; else the first that is.
  const settle = (d) => {
    const all = d.options || labels.filter((l) => l !== d.label && !d.removed.includes(l));
    d.offered = all.filter(
      (l) => l !== d.label && (names.has(l) || specs.has(l)) && !reaches(l, d.label),
    );
    d.closed = false;
    d.direct = "";
    d.loop = "";
    d.expr = d.offered.includes(d.choice) ? d.choice : d.offered[0] || "";
  };
  for (const { spec } of specs.values()) if (spec.var) settle(spec);
  // The values of the parameters now, and one of the later ones made: of the tree, or as
  // `derive` has it; `deps` gets those that it is made of.
  const values = Object.fromEntries(PARAMS.list.map((p) => [p.name, paramNow(p)]));
  const build = (spec, deps) => {
    const from = (l) => {
      const o = get(l);
      deps.set(l, o);
      return o;
    };
    if (spec.parametric) return parametricSystem(spec.tree, values, from);
    if (spec.var && !spec.expr) throw new Error("None of its transfer functions is there");
    return derive(spec, from, labels);
  };
  // (Whether the parameters that one depends on, through the others too, are all as Julia
  // sent them: then one that the page cannot make is as Julia made it, `asSent`.)
  const sentFor = (label, seen = new Set()) => {
    const x = specs.get(label);
    if (!x || seen.has(label)) return true;
    seen.add(label);
    const d = x.spec;
    if (d.parametric && d.params.some((name) => values[name] !== PARAMS.by.get(name).sent))
      return false;
    return madeOf(d).every((l) => !l || sentFor(l, seen));
  };
  // (One written with parameters that the page cannot make at the values that Julia sent:
  // its zeros, poles and gain as sent, and its tip says why it does not follow them. At other
  // values it is one that cannot be made, as a derived one, and so is one made of itself.)
  const asSent = (label, spec, entry, deps) => {
    try {
      return build(spec, deps);
    } catch (e) {
      const why = String(e.message || e),
        sys =
          spec.parametric && sentFor(label) && !madeOf(spec).some((l) => reaches(l, label))
            ? entry.kind === "samples"
              ? sampledSystem(entry)
              : entry.kind === "zpk"
                ? zpkSystem(entry)
                : null
            : null;
      if (!sys) throw e;
      sys.raw = entry;
      sys.unfollowed = why;
      return sys;
    }
  };
  const revsOf = (deps) => new Map([...deps].map(([l, o]) => [l, o.rev || 0]));
  const make = (label) => {
    if (done.has(label)) return done.get(label);
    let made;
    if (names.has(label)) made = { problem: "Another transfer function has this label" };
    else if (doing.has(label)) made = { problem: "It is made of itself" };
    else {
      doing.add(label);
      const { spec, entry } = specs.get(label),
        key = spec.parametric
          ? "parametric"
          : spec.var
            ? JSON.stringify(["var", label, spec.expr])
            : JSON.stringify(spec),
        tree = spec.tree || null,
        at = spec.parametric ? spec.params.map((name) => values[name]).join() : "",
        had = READ.derived.get(label);
      // (As it was, of the same ones: it is that one.)
      if (had && had.key === key && had.tree === tree) {
        const now = spec.parametric
          ? spec.refs
          : [
              ...namedIn(spec.closed ? spec.direct : spec.expr, labels),
              ...(spec.closed ? namedIn(spec.loop, labels) : []),
            ];
        let same = now.every((l) => had.deps.has(l)) && now.length >= new Set(had.deps.keys()).size;
        try {
          for (const [l, o] of had.deps) if (get(l) !== o) same = false;
        } catch (e) {
          same = false;
        }
        if (same) {
          // (With other numbers, if the parameters' values are others, or one of those it is
          // made of has other numbers: the same object, made again. Not while a slider is
          // moved, of one that shows nowhere: that waits until it rests.)
          let fresh = had.at === at;
          for (const [l, o] of had.deps) if ((o.rev || 0) !== had.revs.get(l)) fresh = false;
          if (fresh) made = { sys: had.sys, had };
          else if (PARAMS.moving && PARAMS.idle && PARAMS.idle.has(had.sys)) {
            // (What the tables say of it is of the numbers before: they say that they wait.)
            PARAMS.unsaid.add(had.sys);
            made = { sys: had.sys, had };
          } else
            try {
              renew(had.sys, asSent(label, spec, entry, new Map()));
              had.at = at;
              had.revs = revsOf(had.deps);
              made = { sys: had.sys, had };
            } catch (e) {
              made = { problem: String(e.message || e) };
            }
        }
      }
      if (!made) {
        const deps = new Map();
        try {
          made = { sys: asSent(label, spec, entry, deps) };
          READ.derived.set(label, {
            key,
            deps,
            sys: made.sys,
            cat: -1,
            entry: null,
            tree,
            at,
            revs: revsOf(deps),
          });
        } catch (e) {
          made = { problem: String(e.message || e) };
        }
      }
      doing.delete(label);
    }
    done.set(label, made);
    return made;
  };
  const get = (label) => {
    if (sent.has(label)) return sent.get(label);
    if (!specs.has(label)) throw new Error(`${label} is not there`);
    const made = make(label);
    if (!made.sys) throw new Error(`${label} could not be made`);
    return made.sys;
  };
  out.broken = [];
  for (const [label, { entry, spec }] of specs) {
    const made = make(label);
    if (!made.sys) {
      out.broken.push({ spec, problem: made.problem, listed: entry.visible !== false });
      continue;
    }
    made.sys.derived = spec.var || spec.parametric ? undefined : spec;
    made.sys.variable = spec.var ? spec : undefined;
    made.sys.parametric = spec.parametric ? spec : undefined;
    made.sys.made = spec.parametric ? "" : spec.var ? spec.expr : derivedText(spec);
    // (Which of the page's colours: by its place among those that are listed. Where there
    // are parameters, those that cannot be made now are counted too, so that the colours of
    // those after them stay while a slider takes one away and brings it back.)
    const kept = READ.derived.get(label),
      cat =
        out.filter((o) => o.listed).length +
        (PARAMS.list.length ? out.broken.filter((b) => b.listed).length : 0);
    if (kept && kept.sys === made.sys && kept.cat === cat && kept.entry === entry) {
      names.add(label);
      out.push(made.sys);
      continue;
    }
    // (Not in any plot until it is shown, unless the file says so.)
    // (One written with parameters is said as Julia wrote it: its `tex`.)
    add(
      Object.assign(
        {},
        entry,
        { label, description: spec.description, hidden: entry.hidden === true },
        spec.parametric ? {} : { text: "", tex: "" },
      ),
      made.sys,
      out.length,
    );
    if (kept && kept.sys === made.sys) {
      made.sys.again = kept.cat >= 0;
      kept.cat = cat;
      kept.entry = entry;
    }
  }
  // The parameters that each depends on, `depends`: those that it names, and those of all
  // that it is made of.
  const uses = new Map();
  const usesOf = (sys) => {
    if (uses.has(sys)) return uses.get(sys);
    const set = new Set(sys.parametric ? sys.parametric.params : []);
    uses.set(sys, set);
    const kept = READ.derived.get(sys.label);
    if (kept && kept.sys === sys)
      for (const o of kept.deps.values()) for (const name of usesOf(o)) set.add(name);
    return set;
  };
  // (In the order that they were declared in.)
  const order = new Map(PARAMS.list.map((p, i) => [p.name, i]));
  for (const sys of out) sys.depends = [...usesOf(sys)].sort((a, b) => order.get(a) - order.get(b));
  out.lost = lost;
  return out;
}

let systems = [];
// (In the plots over time, one response of it: the one pointed at there, { sys, key }.)
let litTrace = null;
function lightTrace(to) {
  const same =
    litTrace && to
      ? litTrace.sys === to.sys && litTrace.key === to.key && litTrace.plot === to.plot
      : litTrace === to;
  if (!same) {
    litTrace = to;
    invalidate();
  }
  if (to) light(to.sys, "plot");
  else if (litBy === "plot") light(null);
}
// (How near a curve the mouse is, in pixels, to carry it off.)
const GRAB = 7;
let lit = null; // the transfer function pointed at (in the list, or on a curve): the others are dim
// the one that stands out wherever the mouse is, until it is let go (middle click)
let focused = null;
// (One that is carried from the list over a plot shows in it, as it would if let go there.)
let preview = null; // { sys, plot }
const carriedTo = (sys, plots) => !!preview && preview.sys === sys && plots.includes(preview.plot);
// (One that is only there for the others, `listed` false, shows nowhere.)
const isShown = (sys) =>
  sys.listed && (Object.hasOwn(session.shown, sys.label) ? session.shown[sys.label] : !sys.hidden);
// (In the time responses and in the sensitivity plot: those that Julia said, or that the
// list has switched on; of those that show, as the eye has it for every plot.)
const timeOn = (sys) =>
  Object.hasOwn(session.time, sys.label) ? session.time[sys.label] : sys.wantsTime;
const inTime = (sys) =>
  ((!!preview && preview.sys === sys && !!kindOf(preview.plot)) || (isShown(sys) && timeOn(sys))) &&
  curvesOf(sys).length > 0;
const shownSystems = () => systems.filter(isShown);
// (Whether its margins are said: in the panel's table and in the Bode plot. They are, unless
// Julia or the list's icon says not: one that is no loop gain has none that mean anything.)
const inMargins = (sys) =>
  Object.hasOwn(session.margins, sys.label) ? session.margins[sys.label] : sys.wantsMargins;
// One that shows is in the plots that it was put in, each plot for itself: a Bode plot, a
// sensitivity plot, a Nyquist plot or a Nichols chart, by the plot's name (`session.plots`,
// the names of those it is in). Until the page says otherwise, it is in the first of each
// that Julia said (`plots`: Bode, Nyquist and Nichols, if it said nothing; `sensitivity`);
// another plot of a type has only what is carried onto it. (A root locus is of one, its
// own: `session.loci`; the time responses have `session.wires`.)
const PARTS = ["bode", "nyq", "nic"],
  PART_OF = { bode: "bode", nyquist: "nyq", nichols: "nic" };
// (The plot that Julia names: one that it declared, else the first plot of a tab that has
// that title, as one of a saved layout has. `time`: a plot over time, or one of the others.)
const plotNamed = (name, time) =>
  (time ? prefs.placed[name] : prefs.plotted[name]) ||
  plotsAnywhere().find((q) => !!kindOf(q) === time && baseTitle(q) === name) ||
  null;
// (Looked up once for each state of the options: this is asked with every frame.)
const declaredIn = (sys) => {
  if (sys.inAt !== placing) {
    sys.inAt = placing;
    sys.inNow = (sys.inPlots || []).map((name) => plotNamed(name, false)).filter(Boolean);
  }
  return sys.inNow;
};
const sentParts = (sys) => [
  ...new Set([
    ...sys.plots,
    ...(sys.wantsSens ? ["sens"] : []),
    ...declaredIn(sys).filter((plot) => typeOf(plot) !== "rl"),
  ]),
];
const partsOf = (sys) =>
  Array.isArray(session.plots[sys.label]) ? session.plots[sys.label] : sentParts(sys);
// Hidden for now in one plot, and in no other (`session.hid`, by label: the names of those
// plots; until the page says so, those that Julia said, `hidden_in` of the file). The
// list's eye hides in all of them at once, `session.shown`.
const sentHid = (sys) => {
  if (sys.hidAt !== placing) {
    sys.hidAt = placing;
    sys.hidNow = (sys.hiddenIn || [])
      .flatMap((name) => [PART_OF[name], plotNamed(name, false), plotNamed(name, true)])
      .filter(Boolean);
  }
  return sys.hidNow;
};
const hidIn = (sys) =>
  session.hid && Array.isArray(session.hid[sys.label]) ? session.hid[sys.label] : sentHid(sys);
const hidAt = (sys, plot) => hidIn(sys).includes(plot);
const setHid = (sys, plots) => {
  const those = [...new Set(plots)];
  if (!session.hid) session.hid = {};
  if (those.slice().sort().join() === sentHid(sys).slice().sort().join())
    delete session.hid[sys.label];
  else session.hid[sys.label] = those;
};
// (Every plot that it is in, hidden there or not: by its name, of its time responses, and
// the root locus plots that are of it.)
const everyPlotOf = (sys) => [
  ...new Set([
    ...partsOf(sys),
    ...(timeOn(sys) ? wiresOf(sys).pairs.flatMap((key) => placesOf(wiresOf(sys), key)) : []),
    ...lociOf(sys),
  ]),
];
// (Hidden for now somewhere: in all its plots, or in some of those that it is in.)
const hidSomewhere = (sys) => !isShown(sys) || everyPlotOf(sys).some((plot) => hidAt(sys, plot));
function hideIn(sys, plot) {
  setHid(sys, [...hidIn(sys), plot]);
  changed();
}
// (Shown again in that plot alone: one that the eye hid in all of them stays hidden in
// the others.)
function showIn(sys, plot) {
  if (!isShown(sys)) {
    setHid(sys, [...hidIn(sys), ...everyPlotOf(sys)]);
    flag(session.shown, sys, true, !sys.hidden);
  }
  setHid(
    sys,
    hidIn(sys).filter((q) => q !== plot),
  );
  changed();
}
const inPlot = (sys, plot) =>
  (carriedTo(sys, [plot]) || (isShown(sys) && partsOf(sys).includes(plot) && !hidAt(sys, plot))) &&
  (typeOf(plot) !== "sens" || !!sensOf(sys));
const shownIn = (plot) => systems.filter((sys) => inPlot(sys, plot));
// (The one that is carried over a plot shows there as one held in view does: the plot is
// fitted to it alone, where the option has the axes follow the one held in view.)
const aimed = (plot) => (preview && preview.plot === plot && option("focusY") ? preview.sys : null);
const fittedIn = (plot) =>
  aimed(plot) ? [aimed(plot)].filter((sys) => inPlot(sys, plot)) : shownIn(plot);
// (In the order of the plots' types, then of their numbers: the same list is the same text.)
const plotOrder = (plot) =>
  PLOTS.indexOf(typeOf(plot)) * 100 + (Number(String(plot).split(":")[1]) || 1);
function setPart(sys, plot, on) {
  setParts(sys, on ? [...partsOf(sys), plot] : partsOf(sys).filter((p) => p !== plot));
  if (lit === sys && litBy !== "focus") light(null);
  changed();
}
// (A plot that is gone from every tab, other than the first of its type: nothing is in it
// any more, so that another of its name starts with nothing.)
function vacate(plot) {
  if (kindOf(plot)) return unplace(plot);
  let some = false;
  for (const sys of systems)
    if (partsOf(sys).includes(plot)) {
      setParts(
        sys,
        partsOf(sys).filter((p) => p !== plot),
      );
      some = true;
    }
  if (session.loci && Object.hasOwn(session.loci, plot)) {
    delete session.loci[plot];
    some = true;
  }
  return some;
}

// ---- The time responses ---------------------------------------------------------------
// Of G(s) = gain N(s) / D(s) with a delay: what comes out for an impulse, a unit step or a
// unit ramp going in. G is taken as first and second order parts one after another (a real
// pole each, or a pair of complex ones, with zeros shared out among them), whose states x
// follow x' = A x + B u. With the input u as a state too (constant: the step), and the
// integral q of the output as another, all of it is w' = M w, so that w(t) = exp(M t) w(0):
// the step response is the output for w(0) = u alone, the ramp response is q of that, and
// the impulse response is the output with no input from the states that the impulse leaves.

// ---- What the time responses are of ----------------------------------------------------
// Of a transfer function G, the open loop's (G itself), or the closed loop's, with a
// controller K that is another one of the list, from one of its inputs to one of its
// outputs: the reference Yc, an error W where the control goes into G, and the noise V of
// what is measured; the output Y (as measured), the error E = Yc − Y, and the control input
// U (as it goes into G). Each of those is one over 1 + G K times
//         Yc   W    V
//    Y  [ GK   G    1 ]
//    E  [ 1   −G   −1 ]
//    U  [ K    1   −K ]
const INPUTS = [
  ["yc", "Reference", "Yc"],
  ["w", "Input Disturbance", "W"],
  ["v", "Measurement Noise", "V"],
];
const OUTPUTS = [
  ["y", "Output", "Y"],
  ["e", "Control Error", "E"],
  ["u", "Control Input", "U"],
];
const RESPONSES = ["open", ...OUTPUTS.flatMap(([o]) => INPUTS.map(([i]) => `${i}:${o}`))];
const signal = (id) => [...INPUTS, ...OUTPUTS].find((x) => x[0] === id);
const responseName = (key) =>
  key === "open"
    ? "Open Loop"
    : `${signal(key.split(":")[0])[1]} → ${signal(key.split(":")[1])[1]}`;
// What the list says of one (else Julia): its controller, and which responses.
function wiresOf(sys) {
  const own = session.wires[sys.label],
    wants = sys.wantsWires || { k: null, pairs: null };
  if (own && typeof own === "object" && Array.isArray(own.pairs))
    return {
      k: typeof own.k === "string" ? own.k : null,
      pairs: RESPONSES.filter((key) => own.pairs.includes(key)),
      at: own.at && typeof own.at === "object" ? own.at : {},
    };
  return {
    k: wants.k,
    pairs: wants.pairs || [sys.time || !sys.rational ? "open" : "yc:y"],
    at: wants.at || {},
  };
}
// Which plots over time a response is in (`at` of what wiresOf gives, by its key): the first
// of each kind, until it is put somewhere (carried to another plot, or chosen for one).
const placesOf = (w, key) =>
  Array.isArray(w.at[key]) ? w.at[key].filter((p) => typeof p === "string") : KINDS;
// The responses that show in the plot over time `g`: [{ sys, i: which of the list, c: of
// curvesOf, n: which of its own }]. (One that is carried over it from the list: all of its.)
function tracesIn(g) {
  const out = [];
  systems.forEach((sys, i) => {
    const carried = !!preview && preview.sys === sys && preview.plot === g.name;
    if (!carried && !(isShown(sys) && timeOn(sys) && !hidAt(sys, g.name))) return;
    const w = wiresOf(sys);
    // (`n`: which of its responses in this plot, the first of them in its own dashes.)
    let n = 0;
    for (const c of curvesOf(sys))
      if (carried || placesOf(w, c.key).includes(g.name)) out.push({ sys, i, c, n: n++ });
  });
  return out;
}
// A response put into the plot `to`, out of `from` (or only taken out of `from`): one that
// is in no plot any more is no response of its transfer function's.
function placeTrace(sys, key, from, to) {
  const w = wiresOf(sys),
    at = Object.assign({}, w.at);
  const those = placesOf(w, key).filter((p) => p !== from);
  if (to && !those.includes(to)) those.push(to);
  at[key] = those;
  let pairs = w.pairs;
  if (!those.length) {
    pairs = pairs.filter((k) => k !== key);
    delete at[key];
  }
  session.wires[sys.label] = { k: w.k, pairs, at };
  if (!pairs.length) flag(session.time, sys, false, sys.wantsTime);
  changed();
}
// (A plot that is closed, or made anew: nothing is in it. What was put there, by the page
// or by Julia; a response that is in the first plot of each kind only because nothing says
// where it is stays in those.)
function unplace(plot, quiet) {
  let some = false;
  for (const sys of systems) {
    const w = wiresOf(sys);
    if (!w.pairs.some((key) => Array.isArray(w.at[key]) && w.at[key].includes(plot))) continue;
    const at = {};
    let pairs = w.pairs;
    for (const key of w.pairs) {
      if (!Array.isArray(w.at[key])) continue;
      const those = placesOf(w, key).filter((p) => p !== plot);
      if (those.length) at[key] = those;
      else pairs = pairs.filter((k) => k !== key);
    }
    session.wires[sys.label] = { k: w.k, pairs, at };
    if (!pairs.length) flag(session.time, sys, false, sys.wantsTime);
    some = true;
  }
  if (some && !quiet) changed();
  return some;
}
// ---- The plots over time that Julia names ---------------------------------------------------
// `control_plots_declare_timeseries(["Output Response", "Input Response"])` names plots over time
// (`time_plots` in the file: `name`, and `input`, what goes in), and a response says which
// of them it is in (`response_plots` of its transfer function). Each is a plot over time of
// the page (`prefs.placed`, by the name: never the first of a kind, which is the one that
// the top line's button shows alone), with the name as its title. One that is named for
// the first time is put into the layout, beside what shows; after that the layout is the
// user's (closed, it stays so). What goes in is the user's too, once it is chosen at the
// card's title (`rekind`), until Julia says another.
const freeTime = (kind, taken) => {
  for (let n = 2; n < 100; n++) if (!taken.includes(`${kind}:${n}`)) return `${kind}:${n}`;
  return null;
};
// (The splits that a declared plot is in, `path` of the file: the outer one first, each an
// `id` and a `dir`, "row" for side by side, "col" for one over the other.)
const pathOf = (d) =>
  Array.isArray(d.path)
    ? d.path
        .filter(
          (s) =>
            s &&
            (s.dir === "row" || s.dir === "col") &&
            (typeof s.id === "string" || typeof s.id === "number"),
        )
        .slice(0, 8)
        .map((s) => ({ id: String(s.id), dir: s.dir }))
    : [];
const sumOf = (text) => {
  let h = 5381;
  for (let i = 0; i < text.length; i++) h = ((h * 33) ^ text.charCodeAt(i)) >>> 0;
  return h.toString(36) + text.length.toString(36);
};
function declare(doc) {
  const KIND_OF = { impulse: "imp", imp: "imp", step: "step", ramp: "ramp" },
    list = [];
  for (const d of doc && Array.isArray(doc.time_plots) ? doc.time_plots : []) {
    const name =
      d && typeof d.name === "string"
        ? d.name.replace(/\s+/g, " ").trim().slice(0, TITLE_MOST)
        : "";
    if (name && !list.some((o) => o.name === name))
      list.push({
        name,
        kind: KIND_OF[d.input] || "step",
        said: d.said === true,
        sync: typeof d.sync === "string" ? d.sync : "",
        input: typeof d.show_input === "boolean" ? d.show_input : null,
        duration: d.duration > 0 && Number.isFinite(d.duration) ? d.duration : 0,
        tab: typeof d.tab === "string" ? d.tab.trim() : "",
        order: Number(d.order) || 0,
        path: pathOf(d),
      });
  }
  // The other plots that Julia declares (`plots_declared`: `name`, `type`, `tab`), and its
  // tabs (`tabs`: `name`), in the order of its calls.
  const TYPE_OF = {
      bode: "bode",
      sensitivity: "sens",
      sens: "sens",
      nyquist: "nyq",
      nyq: "nyq",
      nichols: "nic",
      nic: "nic",
      root_locus: "rl",
      rl: "rl",
    },
    others = [],
    tabsSaid = [];
  for (const d of doc && Array.isArray(doc.plots_declared) ? doc.plots_declared : []) {
    const name =
      d && typeof d.name === "string"
        ? d.name.replace(/\s+/g, " ").trim().slice(0, TITLE_MOST)
        : "";
    if (
      name &&
      TYPE_OF[d.type] &&
      !others.some((o) => o.name === name) &&
      !list.some((o) => o.name === name)
    )
      others.push({
        name,
        type: TYPE_OF[d.type],
        tab: typeof d.tab === "string" ? d.tab.trim() : "",
        order: Number(d.order) || 0,
        path: pathOf(d),
      });
  }
  for (const t of doc && Array.isArray(doc.tabs) ? doc.tabs : []) {
    const name =
      t && typeof t.name === "string"
        ? t.name.replace(/\s+/g, " ").trim().slice(0, TAB_NAME_MOST)
        : "";
    if (name && !tabsSaid.includes(name)) tabsSaid.push(name);
  }
  const was = JSON.stringify([
      prefs.placed,
      prefs.declared,
      prefs.plotted,
      prefs.tabsSeen,
      tabsKept(),
    ]),
    placed = {},
    fresh = [];
  // A tab that Julia names for the first time is made, with no plot yet: the first of them
  // in the place of the page's own tab, if that is still as it was at first. After that
  // the tabs are the user's (one that is closed stays closed).
  {
    const tabs = tabsKept();
    for (const name of tabsSaid) {
      if (prefs.tabsSeen.includes(name) || tabs.some((t) => t.name === name)) continue;
      if (
        tabs.length === 1 &&
        /^Layout \d+$/.test(tabs[0].name) &&
        sameShape(tabs[0].split, defaultSplit())
      ) {
        tabs[0].name = name;
        prefs.split = tabs[0].split = emptySplit();
      } else if (tabs.length < TABS_MOST) tabs.push({ name, split: emptySplit() });
    }
    prefs.tabsSeen = tabsSaid;
  }
  // (What the page has put where itself: a plot that has some of that is one in use.)
  const inUse = (plot) =>
    plot === kindOf(plot) ||
    Object.values(session.wires || {}).some(
      (own) =>
        own &&
        own.at &&
        Object.values(own.at).some((those) => Array.isArray(those) && those.includes(plot)),
    );
  for (const d of list) {
    let plot = prefs.placed[d.name];
    if (!kindOf(plot) || plot === kindOf(plot) || Object.values(placed).includes(plot)) plot = null;
    // A plot over time of the layout that has that name as its title is the one: Julia
    // names what is there. (Of several, as when the page made new ones beside those that
    // were there, the one in use; the others, with nothing put in them, go.)
    let adopted = false;
    const titled = plotsAnywhere().filter(
      (q) => kindOf(q) && prefs.titles[q] === d.name && !Object.values(placed).includes(q),
    );
    if (titled.length && !(plot && titled.length === 1 && titled[0] === plot)) {
      const one =
        titled.find((q) => q !== plot && inUse(q)) || (titled.includes(plot) ? plot : titled[0]);
      for (const q of titled) {
        if (q === one || inUse(q) || !plotsOf(prefs.split).includes(q)) continue;
        const rest = without(prefs.split, q);
        if (rest) {
          prefs.split = rest;
          delete prefs.titles[q];
        }
      }
      adopted = one !== plot;
      plot = one;
      // (Not the first of its kind, which is the one that the top line's button shows alone.)
      if (plot === kindOf(plot)) {
        const to = freeTime(kindOf(plot), [
          ...plotsAnywhere(),
          ...Object.values(prefs.placed),
          ...Object.values(placed),
        ]);
        if (to) {
          moveTime(plot, to);
          plot = to;
        }
      }
      prefs.placed = Object.assign({}, prefs.placed, { [d.name]: plot });
      prefs.declared = Object.assign({}, prefs.declared, {
        [d.name]: prefs.declared[d.name] || kindOf(plot),
      });
    }
    const seen = Object.hasOwn(prefs.declared, d.name) && !!plot;
    if (!plot) {
      plot = freeTime(d.kind, [
        ...plotsAnywhere(),
        ...Object.values(prefs.placed),
        ...Object.values(placed),
      ]);
      if (!plot) continue;
      prefs.titles[plot] = d.name;
    }
    placed[d.name] = plot;
    if (!seen) fresh.push(d.name);
    // (Julia says another thing goes in than it did: that one.)
    // (Or the plot that was there is of another, and Julia says which, `said`.)
    else if (kindOf(plot) !== d.kind && (adopted ? d.said : prefs.declared[d.name] !== d.kind)) {
      prefs.placed = Object.assign({}, prefs.placed, placed);
      placed[d.name] = rekind(plot, d.kind, true) || plot;
    }
  }
  // The other plots: each is the plot of the page that it was when it was last named; else
  // one of its type that a tab has with that title; else a new one (the first of its type,
  // if no tab has that), with the name as its title, which goes into its tab.
  const plotted = {},
    made = [];
  for (const d of others) {
    const taken = () => [
      ...plotsAnywhere(),
      ...Object.values(prefs.plotted),
      ...Object.values(plotted),
      ...made,
    ];
    let plot = prefs.plotted[d.name];
    if (typeOf(plot) !== d.type || Object.values(plotted).includes(plot)) plot = null;
    if (!plot)
      plot =
        plotsAnywhere().find(
          (q) =>
            typeOf(q) === d.type &&
            baseTitle(q) === d.name &&
            !Object.values(plotted).includes(q) &&
            !Object.values(prefs.plotted).includes(q),
        ) || null;
    if (!plot) {
      plot = taken().includes(d.type) ? null : d.type;
      for (let n = 2; !plot && n < 100; n++)
        if (!taken().includes(`${d.type}:${n}`)) plot = `${d.type}:${n}`;
      if (!plot) continue;
      if (plot !== d.type) vacate(plot);
      if (d.name === PLOT_NAMES[d.type]) delete prefs.titles[plot];
      else prefs.titles[plot] = d.name;
      made.push(plot);
    }
    plotted[d.name] = plot;
  }
  prefs.plotted = plotted;
  prefs.placed = placed;
  prefs.declared = Object.fromEntries(list.map((d) => [d.name, d.kind]));
  // (Which of them Julia says have their time axes go together, `sync`: for `declareSync`.)
  declare.sync = list.filter((d) => d.sync && placed[d.name]).map((d) => [d.name, d.sync]);
  // (And how long a time each is of, `duration`, in the order of Julia's calls.)
  declare.durations = list
    .filter((d) => d.duration && placed[d.name])
    .sort((x, y) => x.order - y.order)
    .map((d) => [d.name, d.duration]);
  // (And of which it says whether what goes in shows, `show_input`.)
  declare.inputs = list
    .filter((d) => d.input !== null && placed[d.name])
    .map((d) => [d.name, d.input]);
  // New ones: into their tab (the one that shows, without one), in the order of Julia's
  // calls. Into a tab with no plot yet as a grid; else beside what is there, in a column
  // at its right (plots over time into the column of those, if that is what is there).
  const fresh2 = [
    ...fresh.map((name) => ({ plot: placed[name], d: list.find((o) => o.name === name) })),
    ...made.map((plot) => ({ plot, d: others.find((o) => plotted[o.name] === plot) })),
  ]
    .filter((o) => o.plot && o.d && !plotsAnywhere().includes(o.plot))
    .sort((x, y) => x.d.order - y.d.order);
  const column = (plots) =>
    plots.length === 1
      ? { plot: plots[0] }
      : {
          dir: "col",
          sizes: plots.map(() => 1 / plots.length),
          kids: plots.map((plot) => ({ plot })),
        };
  const grid = (plots) => {
    const cols = Math.ceil(Math.sqrt(plots.length)),
      rows = Math.ceil(plots.length / cols),
      columns = [];
    for (let i = 0; i < plots.length; i += rows) columns.push(plots.slice(i, i + rows));
    return columns.length === 1
      ? column(columns[0])
      : { dir: "row", sizes: columns.map(() => 1 / columns.length), kids: columns.map(column) };
  };
  const tabs = tabsKept(),
    into = new Map();
  for (const o of fresh2) {
    const named = o.d.tab ? tabs.findIndex((t) => t.name === o.d.tab) : -1,
      i = named < 0 ? prefs.tab : named;
    if (!into.has(i)) into.set(i, []);
    into.get(i).push(o.plot);
  }
  for (const [i, add] of into) {
    const s = tabs[i].split,
      last = s.dir === "row" && s.kids[s.kids.length - 1];
    const timesOnly = (o) => plotsOf(o).every((q) => kindOf(q));
    let to;
    if (isEmpty(s)) to = grid(add);
    else if (last && timesOnly(last) && add.every((q) => kindOf(q))) {
      const kids = [...(last.dir === "col" ? last.kids : [last]), ...add.map((plot) => ({ plot }))];
      to = Object.assign({}, s, {
        kids: [
          ...s.kids.slice(0, -1),
          { dir: "col", sizes: kids.map(() => 1 / kids.length), kids },
        ],
      });
    } else to = { dir: "row", sizes: [0.58, 0.42], kids: [s, column(add)] };
    tabs[i].split = to;
    if (i === prefs.tab) prefs.split = to;
  }
  // The splits that Julia says (`control_plots_vsplit`, `control_plots_hsplit`): a tab is
  // laid out as they say when they are said for the first time or otherwise than before
  // (`prefs.splitsSeen`), every split with the same room for each of its parts. A plot of
  // the tab that Julia did not declare stays, in a column at the right.
  let split = false;
  {
    const byTab = new Map(),
      seen = {};
    for (const d of [...list, ...others].sort((x, y) => x.order - y.order)) {
      const plot = placed[d.name] || plotted[d.name];
      if (!plot) continue;
      if (!byTab.has(d.tab)) byTab.set(d.tab, []);
      byTab.get(d.tab).push({ plot, d });
    }
    for (const [name, those] of byTab) {
      if (!those.some((o) => o.d.path.length)) continue;
      // (The ids of the splits are others with every run: which they are, in their order.)
      const ids = new Map(),
        nth = (id) => {
          if (!ids.has(id)) ids.set(id, ids.size);
          return ids.get(id);
        };
      const sum = sumOf(
        JSON.stringify(those.map((o) => [o.d.name, o.d.path.map((s) => [nth(s.id), s.dir])])),
      );
      seen[name] = sum;
      if (prefs.splitsSeen[name] === sum) continue;
      const i = name ? tabs.findIndex((t) => t.name === name) : prefs.tab;
      if (i < 0) continue;
      const root = { dir: "col", kids: [] };
      for (const o of those) {
        let node = root;
        for (const step of o.d.path) {
          let kid = node.kids.find((k) => k.id === step.id);
          if (!kid) {
            kid = { id: step.id, dir: step.dir, kids: [] };
            node.kids.push(kid);
          }
          node = kid;
        }
        node.kids.push({ plot: o.plot });
      }
      // (A split in one of the same direction is part of that one: all of them as large.)
      const finish = (node) => {
        const kids = node.kids
          .map((k) => (k.plot ? k : finish(k)))
          .filter(Boolean)
          .flatMap((k) => (k.dir === node.dir ? k.kids : [k]));
        return !kids.length
          ? null
          : kids.length === 1
            ? kids[0]
            : { dir: node.dir, sizes: kids.map(() => 1 / kids.length), kids };
      };
      const tree = finish(root),
        rest = plotsOf(tabs[i].split).filter((q) => !those.some((o) => o.plot === q));
      if (!tree) continue;
      const to = readSplit(
        rest.length ? { dir: "row", sizes: [0.7, 0.3], kids: [tree, column(rest)] } : tree,
      );
      if (!to) continue;
      tabs[i].split = to;
      delete tabs[i].max;
      if (i === prefs.tab) prefs.split = to;
      split = true;
    }
    if (JSON.stringify(seen) !== JSON.stringify(prefs.splitsSeen)) {
      prefs.splitsSeen = seen;
      split = true;
    }
  }
  if (
    JSON.stringify([prefs.placed, prefs.declared, prefs.plotted, prefs.tabsSeen, tabsKept()]) !==
      was ||
    into.size ||
    split
  ) {
    savePrefs();
    if (groups.length) {
      showSplit();
      for (const g of groups) if (g.showTitle) g.showTitle();
    }
  }
}
// The time axes that Julia says go together (`sync` of its plots over time: those with the
// same one): set when Julia says so for the first time or says it otherwise, after which
// it is the page's to change (the settings' "Sync"), until another run.
// How long a time Julia says its plots over time are of (`duration`): set once for what it
// says, after which it is the page's to change (the plot's settings). Those whose time axes
// go together have one: the one that was said last.
function declareSpans() {
  const said = declare.durations || [],
    seen = JSON.stringify(said);
  if (session.spansSeen === seen) return;
  session.spansSeen = seen;
  for (const [name, span] of said) {
    const plot = prefs.placed[name];
    if (plot) spanTo([plot, ...syncedWith(plot)], span);
  }
  if (said.length) saveSession();
}
function declareSync() {
  // (Whether what goes in shows in each, the same way: once for what Julia says.)
  const inputs = declare.inputs || [],
    inputsSeen = JSON.stringify(inputs);
  if (session.inputsSeen !== inputsSeen) {
    session.inputsSeen = inputsSeen;
    let some = false;
    for (const [name, on] of inputs) {
      const plot = prefs.placed[name];
      if (!plot || option("inputs", plot) === on) continue;
      prefs.per[plot] = Object.assign({}, prefs.per[plot], { inputs: on });
      some = true;
    }
    if (some) {
      savePrefs();
      for (const show of optionShown) show();
      for (const g of groups) if (g.time && g.auto && laidOut(g)) g.fit();
    }
  }
  const said = declare.sync || [],
    seen = JSON.stringify(said);
  if (session.syncSeen === seen) return;
  session.syncSeen = seen;
  const sets = new Map();
  for (const [name, group] of said) {
    if (!sets.has(group)) sets.set(group, []);
    sets.get(group).push(prefs.placed[name]);
  }
  const those = [...sets.values()].filter((set) => set.length > 1),
    all = those.flat();
  if (!all.length) return;
  session.synced = (session.synced || [])
    .map((set) => set.filter((q) => !all.includes(q)))
    .filter((set) => set.length > 1)
    .concat(those);
  // (The time of the first of each in all of them.)
  for (const set of those) {
    const g = timeGroupOf(set[0]);
    if (g && laidOut(g)) sameTime(g, g.panes[0]);
  }
}
// Another thing goes into the plot over time `plot`: it is a plot of that kind from now,
// with all that was the one's (its place in the layout, its title and settings, what is in
// it, what its time range goes with). The name of the plot that it is then.
function rekind(plot, kind, quiet) {
  const from = kindOf(plot);
  if (!from || from === kind || !KINDS.includes(kind)) return null;
  const shown = plotsAnywhere(),
    named = Object.values(prefs.placed);
  // (The first of that kind, if it is free and this is the first of its own; else another.)
  const to =
    plot === from && !shown.includes(kind) && !named.includes(kind)
      ? kind
      : freeTime(kind, [...shown, ...named]);
  if (!to) return null;
  moveTime(plot, to);
  if (prefs.kind === from && plot === from) prefs.kind = kind;
  if (!quiet) {
    savePrefs();
    showSplit();
    for (const g of groups) if (g.showTitle) g.showTitle();
    changed();
  }
  return to;
}
// (The plot over time `plot` is the plot `to` from now, with all that was its.)
function moveTime(plot, to) {
  const kind = kindOf(to);
  const swap = (v) => (v === plot ? to : v);
  // (In every tab that has it.)
  for (const o of tabsKept())
    o.split = JSON.parse(JSON.stringify(o.split), (k, v) => (k === "plot" ? swap(v) : v));
  prefs.split = prefs.tabs[prefs.tab].split;
  for (const of of [prefs.titles, prefs.per, session.span])
    if (of && Object.hasOwn(of, plot)) {
      of[to] = of[plot];
      delete of[plot];
    }
  for (const name of Object.keys(prefs.placed)) prefs.placed[name] = swap(prefs.placed[name]);
  session.synced = (session.synced || []).map((set) => set.map(swap));
  // (What is in it: also what is there only as the first of its kind.)
  for (const sys of systems) {
    const w = wiresOf(sys),
      at = Object.assign({}, w.at);
    let some = false;
    for (const key of w.pairs) {
      const those = placesOf(w, key);
      if (
        !those.includes(plot) ||
        (!Array.isArray(w.at[key]) && to === kind && kindOf(plot) === plot)
      )
        continue;
      at[key] = [...new Set(those.map(swap))];
      some = true;
    }
    if (some) session.wires[sys.label] = { k: w.k, pairs: w.pairs, at };
  }
  anotherPlot(to);
}
const controllerOf = (sys, k) =>
  k ? systems.find((o) => o.label === k && o !== sys && o.rational) || null : null;
// The curves of one in the time responses: [{ key, T, name }], made once for each choice.
function curvesOf(sys) {
  const w = wiresOf(sys),
    K = controllerOf(sys, w.k),
    of = `${K ? K.label : ""}|${w.pairs.join()}`;
  const had = sys.curves && sys.curves.of === of && sys.curves.K === K ? sys.curves : null;
  if (had && !had.old) return had.list;
  // (`old`: it or its controller has other numbers, `renew`. While a slider is moved, a
  // closed loop with a delay is followed through time in a worker, `askSim`; without one,
  // not again with every frame, which can take many of them, but as often as `due` says:
  // meanwhile they stay as they were.)
  const R = sys.rational,
    C = K ? K.rational : null,
    slow =
      PARAMS.moving &&
      (SIMS.failed || typeof Worker !== "function") &&
      !!R &&
      (!K || !!C) &&
      R.tau + (C ? C.tau : 0) > 0 &&
      !!had &&
      !due(sys);
  const list = [];
  let waits = false;
  for (const key of w.pairs) {
    if (slow && key !== "open") {
      const was = had && had.list.find((c) => c.key === key);
      if (was) {
        was.stale = true;
        list.push(was);
      }
      waits = true;
      continue;
    }
    const T = responseOf(sys, K, key);
    if (T) list.push({ key, T, name: responseName(key) });
  }
  sys.curves = { of, K, list, old: waits };
  return list;
}
// Whether it can have any.
const hasTime = (sys) => !!sys.time || hasLoop(sys, null);
// ---- A closed loop with a delay --------------------------------------------------------
// Whether G has a closed loop with K whose responses the page can give.
const hasLoop = (sys, K) => !!loopOf(sys, K) || !!delayedLoop(sys, K);

// ---- Whether the closed loop is stable ------------------------------------------------
// ---- The closed loop -------------------------------------------------------------------
// ---- The root locus -------------------------------------------------------------------
// Of L(s) = gain N(s) / D(s): where the poles of the closed loop of a unity negative
// feedback are for each k >= 0, the roots of D(s) + k gain N(s). They are found for one k
// after another, each time from where they were, which is also what makes a branch of them.

// ---- The curves -----------------------------------------------------------------------

// ---- The plots ------------------------------------------------------------------------
// A pane is one BokehJS figure in a .stage, with its two ranges. A group is the panes of one
// plot: the Bode plot has two (gain and phase, over the same frequencies), the others one.

const FONT = getComputedStyle(document.documentElement).fontFamily;
// BokehJS asks the CSS of a plot's every part for a variable of its own (`--bk-text-color`
// and the like) with each thing that it paints: thousands of `getComputedStyle` a frame,
// each a few microseconds, a style worked out again where the page changed since, 3 to 4 ms
// a frame while a slider moved. The page sets none of them, and its theme does not change:
// each is asked once of each part (`CSS_SAID`).
const CSS_SAID = new WeakMap();
try {
  const visual = Bokeh.require("core/visuals/visual");
  for (const kind of [visual.VisualProperties, visual.VisualUniforms]) {
    const proto = kind && kind.prototype;
    if (!proto || !Object.hasOwn(proto, "_get_css_value")) continue;
    const asked = proto._get_css_value;
    proto._get_css_value = function (name) {
      const el = this.obj && this.obj.el;
      if (!el) return asked.call(this, name);
      let said = CSS_SAID.get(el);
      if (!said) CSS_SAID.set(el, (said = new Map()));
      const key = `${this.css_prefix}${name}`;
      if (!said.has(key)) said.set(key, asked.call(this, name));
      return said.get(key);
    };
  }
} catch (e) {
  // (Another BokehJS: as it is.)
}
// BokehJS writes the CSS of each part of a plot (its place and size, in a <style> of its
// own, in a shadow root of its own) again each time it lays the plot out, the same as before
// or not: the style of that part was then worked out again from all its sheets, and the
// first text that a plot paints after it (the font of a canvas needs the style) waited for
// all of them, with every frame while a plot was given another size (a gap dragged): half
// of the frame. A CSS that is as it was is not written again; and a line, whose element
// shows nothing (BokehJS draws it on the plot's canvas), is not placed at all, but left as
// BokehJS has an element that it does not place: `display: none`.
try {
  const sheet = Bokeh.require("core/dom").InlineStyleSheet,
    proto = sheet && sheet.prototype;
  if (proto && Object.hasOwn(proto, "_update")) {
    const write = proto._update;
    proto._update = function (css) {
      if (this.el && this.el.textContent === css) return;
      write.call(this, css);
    };
  }
  // (And the size of a figure's font, which BokehJS reads with getComputedStyle for each
  // axis each time it lays it out: read once, as the theme does not change it.)
  const plot = Bokeh.require("models/plots/plot").PlotView.prototype,
    size = Object.getOwnPropertyDescriptor(plot, "base_font_size"),
    sizes = new WeakMap();
  if (size && size.get)
    Object.defineProperty(plot, "base_font_size", {
      configurable: true,
      // (Not of a figure out of the document, which has no style yet: asked again then.)
      get() {
        if (sizes.has(this)) return sizes.get(this);
        const it = size.get.call(this);
        if (it != null && this.el && this.el.isConnected) sizes.set(this, it);
        return it;
      },
    });
  const glyph = Bokeh.require("models/renderers/glyph_renderer").GlyphRendererView;
  if (glyph && glyph.prototype.update_position)
    glyph.prototype.update_position = function () {
      this.position.replace(":host { display: none; }");
    };
} catch (e) {
  // (Another BokehJS: as it is.)
}
const groups = [];
let drawPending = false;
// Draw again soon: before the browser paints, so a view that changes shows its curves at once.
function invalidate() {
  if (drawPending) return;
  drawPending = true;
  queueMicrotask(() => {
    drawPending = false;
    draw();
  });
}

function makePane(stage, group, o) {
  const B = Bokeh;
  const xr = new B.Range1d(o.logx ? { start: 0.1, end: 10 } : { start: -1, end: 1 });
  const yr = new B.Range1d({ start: -1, end: 1 });
  const fig = atOnce(
    B.Plotting.figure({
      x_range: xr,
      y_range: yr,
      x_axis_type: o.logx ? "log" : "linear",
      sizing_mode: "stretch_both",
      toolbar_location: null,
      tools: "",
      min_border_left: 70,
      min_border_right: 18,
      min_border_top: 8,
      min_border_bottom: o.xlabel ? 44 : 6,
      background_fill_color: themeColor("--page"),
      border_fill_color: themeColor("--surface"),
      outline_line_color: themeColor("--axis"),
      // (BokehJS frames a plot that has the keyboard, with dots: nothing here is done with the
      // keyboard in a plot.)
      stylesheets: [".bk-Canvas { --outline-width: 0px; }"],
      // (Nor does it draw a curve of many points coarser, and grey, while its plot is moved.)
      lod_threshold: null,
    }),
  );
  const axes = fig.below.concat(fig.left).filter((a) => a instanceof B.Axis);
  for (const a of axes) {
    a.axis_line_color = null;
    a.major_tick_line_color = themeColor("--axis");
    a.minor_tick_line_color = themeColor("--axis");
    a.major_tick_in = 0;
    a.minor_tick_in = 0;
    a.major_tick_out = 4;
    a.minor_tick_out = 2;
    a.major_label_text_color = themeColor("--muted");
    a.major_label_text_font = FONT;
    a.major_label_text_font_size = "11px";
    a.axis_label_text_color = themeColor("--text-2");
    a.axis_label_text_font = FONT;
    a.axis_label_text_font_size = "12px";
    a.axis_label_text_font_style = "normal";
    a.axis_label_standoff = 8;
  }
  const xaxis = fig.below.find((a) => a instanceof B.Axis),
    yaxis = fig.left.find((a) => a instanceof B.Axis);
  if (o.xlabel) xaxis.axis_label = o.xlabel;
  else xaxis.visible = false; // (the plot under it has the axis)
  yaxis.axis_label = o.ylabel;
  const grids = fig.center.filter((g) => g instanceof B.Grid);
  for (const g of grids) {
    g.grid_line_color = themeColor("--grid");
    if (o.logx && g.dimension === 0) {
      g.minor_grid_line_color = themeColor("--grid");
      g.minor_grid_line_alpha = 0.45;
    }
  }
  const pan = new B.PanTool(),
    wheel = new B.WheelZoomTool({ zoom_on_axis: true });
  fig.add_tools(pan, wheel);
  fig.toolbar.active_scroll = wheel;
  const over = document.createElementNS(SVG, "svg");
  over.setAttribute("class", "over");
  const pane = {
    stage,
    group,
    fig,
    xr,
    yr,
    over,
    logx: !!o.logx,
    square: !!o.square,
    view: null,
    setting: false,
    lines: [],
    xaxis,
    yaxis,
    xgrid: grids.find((g) => g.dimension === 0),
    ygrid: grids.find((g) => g.dimension === 1),
    ticks: {},
    setTool(tool) {
      fig.toolbar.active_drag = tool === "zoom" ? null : pan;
    },
    // Where the data is drawn, in pixels of the stage. (Not laid out yet, or not shown: no size.)
    frame() {
      const b = !group.el.hidden && this.view && this.view.frame.bbox;
      return b && b.width > 1 && b.height > 1 ? b : null;
    },
    // Set the view from here (not the user's doing: it stays `auto` if it was).
    // The view's y range made what `o.follow` says the curves in view need, if it says so.
    // (From a fit until the user sets the y range: by the wheel over the y axis, or a box.)
    ownY(on) {
      const key = `${group.name}|${group.panes.indexOf(this)}`;
      if (on && !(session.ownY || {})[key]) {
        session.ownY = Object.assign({}, session.ownY, { [key]: true });
        saveSession();
      }
      return !!(session.ownY || {})[key];
    },
    follow() {
      if (!o.follow || !option("autoY", group.name) || this.following || this.ownY()) return;
      let to = o.follow(this);
      if (!to || !(to[0] < to[1])) return;
      // (While a slider moves, the range glides to what a fit has it, with each frame: fast
      // where a curve needs more room, so that it is not cut off, slower where it needs less,
      // so that nothing jumps. It is as a fit has it when it comes there, so the fit when
      // the slider rests leaves it as it is.)
      if (PARAMS.moving || this.gliding) {
        // (One step a frame, however often the plots are drawn in it: `glided`, the time of
        // the frame; and one frame asked for, `GLIDE.frame`.)
        const frame = document.timeline.currentTime;
        if (this.glided === frame) return;
        this.glided = frame;
        const span = yr.end - yr.start,
          close = 2e-3 * span,
          toward = (now, aim, grows) => {
            const next = now + (aim - now) * (grows ? GLIDE.grow : GLIDE.shrink);
            return Math.abs(aim - next) < close ? aim : next;
          };
        const aim = to;
        to = [toward(yr.start, aim[0], aim[0] < yr.start), toward(yr.end, aim[1], aim[1] > yr.end)];
        this.gliding = to[0] !== aim[0] || to[1] !== aim[1];
        if (this.gliding && !GLIDE.frame)
          GLIDE.frame = requestAnimationFrame(() => {
            GLIDE.frame = 0;
            invalidate();
          });
      }
      const tiny = 1e-9 * (yr.end - yr.start);
      if (Math.abs(to[0] - yr.start) <= tiny && Math.abs(to[1] - yr.end) <= tiny) return;
      const was = this.setting;
      this.following = true;
      this.setting = true;
      yr.setv({ start: to[0], end: to[1] });
      this.setting = was;
      this.following = false;
    },
    set(x0, x1, y0, y1) {
      this.setting = true;
      if (x0 !== xr.start || x1 !== xr.end) xr.setv({ start: x0, end: x1 });
      if (y0 !== undefined && (y0 !== yr.start || y1 !== yr.end)) yr.setv({ start: y0, end: y1 });
      this.setting = false;
    },
    // Screen position (in the stage) of a point of the data, and the other way.
    sx(x) {
      const f = this.frame();
      return (
        f.left +
        (this.logx
          ? Math.log(x / xr.start) / Math.log(xr.end / xr.start)
          : (x - xr.start) / (xr.end - xr.start)) *
          f.width
      );
    },
    sy(y) {
      const f = this.frame();
      return f.top + ((yr.end - y) / (yr.end - yr.start)) * f.height;
    },
    dx(px) {
      const f = this.frame(),
        t = (px - f.left) / f.width;
      return this.logx
        ? xr.start * Math.pow(xr.end / xr.start, t)
        : xr.start + t * (xr.end - xr.start);
    },
    dy(py) {
      const f = this.frame();
      return yr.end - ((py - f.top) / f.height) * (yr.end - yr.start);
    },
  };
  pane.setTool(prefs.tool);
  const moved = () => {
    // (What is up and down follows the curves in view, where the plot has that and it is
    // not turned off: at once, so that no frame shows it otherwise.)
    pane.follow();
    // (It is zoomed out only as far as its axes can still be drawn, and their numbers worked
    // with: the same for every transfer function.)
    const limits = typeof o.limits === "function" ? o.limits() : o.limits;
    if (limits && (bounded(xr, limits.x, o.logx) || bounded(yr, limits.y, false))) return;
    if (!pane.setting) {
      group.auto = false;
      if (o.moved) o.moved(pane);
      saveSession();
    }
    invalidate();
  };
  xr.change.connect(moved);
  yr.change.connect(moved);
  // (The time that shows in a plot whose time range goes with others is the same in all of
  // them, whatever moved it.)
  if (group.time) xr.change.connect(() => sameTime(group, pane));
  // (Over the x axis of a plot over time, the wheel makes the time that shows longer or
  // shorter from where it starts: the left edge stays. Before BokehJS has the wheel, which
  // zooms about the mouse.)
  // (The wheel over the y axis sets the y range: it is the user's from then, until a fit.)
  if (o.follow)
    stage.addEventListener(
      "wheel",
      (e) => {
        const fr = pane.frame();
        if (fr && e.deltaY && e.clientX - stage.getBoundingClientRect().left < fr.left)
          pane.ownY(true);
      },
      true,
    );
  if (o.fromLeft)
    stage.addEventListener(
      "wheel",
      (e) => {
        const fr = pane.frame();
        if (!fr || e.ctrlKey || !e.deltaY) return;
        const r = stage.getBoundingClientRect();
        if (e.clientY - r.top <= fr.top + fr.height) return;
        e.preventDefault();
        e.stopPropagation();
        const by = e.deltaMode === 1 ? 40 : e.deltaMode === 2 ? 800 : 1;
        const long = Math.max(
          (xr.end - xr.start) * Math.exp(0.00186 * clamp(e.deltaY * by, -600, 600)),
          1e-12,
        );
        xr.setv({ start: xr.start, end: xr.start + long });
      },
      { capture: true, passive: false },
    );
  // (A response of a plot over time is carried off by its curve: before the view is moved
  // by the press, or a box is drawn.)
  if (group.time)
    stage.addEventListener(
      "pointerdown",
      (e) => {
        if (
          e.button !== 0 ||
          e.ctrlKey ||
          e.metaKey ||
          e.shiftKey ||
          e.altKey ||
          !pane.curves ||
          !pane.frame()
        )
          return;
        const r = stage.getBoundingClientRect(),
          at = timeTraceAt(pane, e.clientX - r.left, e.clientY - r.top, GRAB, litTrace);
        if (!at) return;
        e.preventDefault();
        e.stopImmediatePropagation();
        carryTrace(group, at.sys, at.key, at.curve, e);
      },
      true,
    );
  // The Zoom tool: a box is dragged, and the view becomes what is in it. With Ctrl the box
  // has the plot's shape (so that what was a circle stays one), with Shift it grows about
  // where the drag starts, not from its corner there. (The page's own, before BokehJS has
  // the press: its box does not do the two together.)
  stage.addEventListener(
    "pointerdown",
    (e) => {
      const fr = pane.frame();
      if (prefs.tool !== "zoom" || e.button !== 0 || !fr) return;
      const r = stage.getBoundingClientRect(),
        x0 = e.clientX - r.left,
        y0 = e.clientY - r.top;
      if (x0 < fr.left || x0 > fr.left + fr.width || y0 < fr.top || y0 > fr.top + fr.height) return;
      e.preventDefault();
      e.stopPropagation();
      stage.setPointerCapture(e.pointerId);
      pointer = null;
      pointed();
      const zoom = el("div", "zoombox");
      stage.append(zoom);
      let rect = null;
      const move = (m) => {
        const x = clamp(m.clientX - r.left, fr.left, fr.left + fr.width),
          y = clamp(m.clientY - r.top, fr.top, fr.top + fr.height);
        let w = Math.abs(x - x0),
          h = Math.abs(y - y0);
        if (m.ctrlKey || m.metaKey) {
          if (w * fr.height > h * fr.width) h = (w * fr.height) / fr.width;
          else w = (h * fr.width) / fr.height;
        }
        const right = x >= x0,
          down = y >= y0;
        rect = m.shiftKey
          ? [x0 - w, y0 - h, 2 * w, 2 * h]
          : [right ? x0 : x0 - w, down ? y0 : y0 - h, w, h];
        Object.assign(zoom.style, {
          left: rect[0] + "px",
          top: rect[1] + "px",
          width: rect[2] + "px",
          height: rect[3] + "px",
        });
      };
      const done = (u) => {
        stage.removeEventListener("pointermove", move);
        stage.removeEventListener("pointerup", done);
        stage.removeEventListener("pointercancel", done);
        zoom.remove();
        if (u.type !== "pointerup" || !rect || rect[2] < 4 || rect[3] < 4) return;
        const xa = pane.dx(rect[0]),
          xb = pane.dx(rect[0] + rect[2]),
          ya = pane.dy(rect[1] + rect[3]),
          yb = pane.dy(rect[1]);
        if (o.follow) pane.ownY(true);
        xr.setv({ start: xa, end: xb });
        yr.setv({ start: ya, end: yb });
      };
      stage.addEventListener("pointermove", move);
      stage.addEventListener("pointerup", done);
      stage.addEventListener("pointercancel", done);
    },
    true,
  );
  return pane;
}

// Keep a range within the limits `[lo, hi, most]` (the most it can be across, if less than
// hi - lo): moved back in, or made as small as that about its middle. Of a logarithmic axis,
// in the logarithm. Whether it had to be changed.
function bounded(range, limit, log) {
  if (!limit) return false;
  const f = log ? Math.log : (v) => v,
    g = log ? Math.exp : (v) => v;
  let a = f(range.start),
    b = f(range.end);
  const lo = f(limit[0]),
    hi = f(limit[1]),
    most = Math.min(hi - lo, limit[2] ? (log ? Math.log(limit[2]) : limit[2]) : Infinity);
  if (!(a < b)) return false;
  if (a >= lo && b <= hi && b - a <= most) {
    range.ok = [a, b];
    return false;
  }
  // (Zoomed out beyond the most: about the middle of the view as it was, not of where the
  // mouse has it go, which would move it a little more at each step.)
  if (b - a > most) {
    const m = clamp(
      range.ok ? (range.ok[0] + range.ok[1]) / 2 : (a + b) / 2,
      lo + most / 2,
      hi - most / 2,
    );
    a = m - most / 2;
    b = m + most / 2;
  }
  if (a < lo) {
    b += lo - a;
    a = lo;
  }
  if (b > hi) {
    a -= b - hi;
    b = hi;
  }
  range.ok = [a, b];
  range.setv({ start: g(a), end: g(b) });
  return true;
}
// How far out a plot can be zoomed: [lo, hi, most across] of x and of y.
const LIMITS = {
  // (Frequencies in rad/s or Hz: 40 decades; the gain and phase as far as numbers can say.)
  bode: [
    { x: [1e-20, 1e20], y: [-1e5, 1e5] },
    { x: [1e-20, 1e20], y: [-1e7, 1e7] },
  ],
  plane: { x: [-1e12, 1e12], y: [-1e12, 1e12] },
  // (Of the phase, 40 turns at most: the chart's grid is drawn for each of them. Of the gain,
  // as far as a curve goes: one with a pole at 0 is past ±6000 dB at ω = 1e∓304.)
  nic: { x: [-1e6, 1e6, 360 * 40], y: [-5000, 5000, 1e4] },
  time: { x: [0, 1e12], y: [-1e200, 1e200] },
};

// A line of the page's own in a pane: of a transfer function, or something the plot has.
// ---- Lines handed to BokehJS together ---------------------------------------------------------
// BokehJS lays a plot out again, twice, for every line that it is given: with a hundred
// lines that was most of the time the page took to show (0.8 of 1.7 s). So what is made in
// one go (`together`: all the lines of new transfer functions, what a frame adds) is given
// to each figure at once, when that is done.
const HELD = { depth: 0, waiting: new Map() };
function atOnce(fig) {
  fig.add_renderers = function (...made) {
    if (!HELD.depth) {
      this.renderers = [...this.renderers, ...made];
      return;
    }
    if (!HELD.waiting.has(this)) HELD.waiting.set(this, []);
    HELD.waiting.get(this).push(...made);
  };
  return fig;
}
function together(work) {
  HELD.depth++;
  try {
    return work();
  } finally {
    if (!--HELD.depth) {
      const waiting = [...HELD.waiting];
      HELD.waiting.clear();
      for (const [fig, made] of waiting) fig.renderers = [...fig.renderers, ...made];
    }
  }
}
function addLine(pane, data, props) {
  const source = new Bokeh.ColumnDataSource({ data });
  const line = pane.fig.line(
    { field: "x" },
    { field: "y" },
    { source, line_join: "round", ...props },
  );
  dimmable(line, props.line_alpha);
  return { source, line };
}
// A curve is dim while another one stands out. That is BokehJS's `muted`, with a glyph of
// its own for it: to tell a glyph another alpha has BokehJS go through all its points
// again (some 100 ms for the curves of seven transfer functions), to mute it does not.
const DIM = 0.16;
// (How large the mark of a pole or a zero in the right half plane is, in the sensitivity plot:
// pixels.)
const ROOT_MARK = 11;
function dimmable(renderer, alpha = 1) {
  const dim = renderer.glyph.clone();
  dim.line_alpha = alpha * DIM;
  renderer.muted_glyph = dim;
}
function rule(pane, dimension, location) {
  const span = new Bokeh.Span({
    location,
    dimension,
    line_color: themeColor("--plot-rule"),
    line_width: 1,
    level: "underlay",
  });
  pane.fig.add_layout(span);
  return span;
}

// Ticks of an axis in degrees: at steps that divide a turn, which a decimal axis does not find.
const DEGREE_STEPS = [1, 2, 5, 10, 15, 30, 45, 90, 180, 360];
function degreeTicks(pane, axis, grid, lo, hi, key) {
  let step = 0;
  const span = hi - lo;
  if (span > 8 * 360 || span < 8) {
    // (decimal steps beyond these)
    const p = Math.pow(10, Math.floor(Math.log10(span / 6)));
    step = [1, 2, 5, 10].map((m) => m * p).find((s) => span / s <= 7);
  } else step = DEGREE_STEPS.find((s) => span / s <= 7);
  const first = Math.ceil(lo / step),
    last = Math.floor(hi / step);
  const id = `${step}:${first}:${last}`;
  if (pane.ticks[key] === id || last - first > 50) return;
  pane.ticks[key] = id;
  const ticks = [];
  for (let i = first - 1; i <= last + 1; i++) ticks.push(Number((i * step).toPrecision(12)));
  const ticker = new Bokeh.FixedTicker({ ticks });
  axis.ticker = ticker;
  grid.ticker = ticker;
}

// ---- The Nichols chart's grid -----------------------------------------------------------
// Where a unity feedback loop around the curve has the same closed loop gain (an M contour,
// in dB) or closed loop phase (an N contour, in degrees). It is not made of lines that were
// followed: it is drawn again with every frame, straight from what the closed loop is at
// each place of the view (`paintGrid`, in the plot's own canvas, under the curves), so it
// costs the same at any zoom and never has to catch up with the view.
//
// Which contours show is a matter of levels, each a step of which the next coarser one is a
// multiple (1, 5, 10, 50… dB; 1°, 5°, 10°, 30°, 90°, 180°, 360°): so a contour that shows
// stays when the view is zoomed in, and those of the next finer level come up between them,
// faint at first. At each place the finest level that shows is the one whose parent's lines
// are more than GRID_GAP pixels apart there, and it is as faint as it needs to be for the
// chart to be as dense everywhere, at any zoom (see `ladder`): where the closed loop
// changes fast, about the critical point, the fine contours fade out, they do not end.
const GRID_GAP = 56; // pixels between a contour and the next, where a level is all there
const RAIL_GAP = 4 * GRID_GAP; // and between the contours along which the others are named
const GRID_CELL = 10; // pixels: the grid is worked out at the corners of squares this size
const GRID_PAD = 56; // pixels around the view that it is worked out in too, for the names
const GRID_SHADES = 20; // how many steps of faintness a contour is drawn in
// pixels that the contours go on towards a critical point, where they close in
const GRID_REACH = 140;
const GRID_EXACT = 180; // pixels about a critical point in which a contour is found exactly
const GRID_CLOSE = 64,
  GRID_CLOSER = 4; // and those in which a square is drawn as 4 by 4 smaller ones
const KA = DB / DEG;
const wrapDeg = (d) => d - 360 * Math.round(d / 360);

// The levels of one kind of contour (`phase`: of N, which has a coarsest one, 360°; of M
// there is always a coarser one). `find(q)`, for q in the contour's unit (GRID_GAP pixels'
// worth of it at some place), sets: `sf`, the step of the finest level that shows there;
// `sp`, that of its parent; `r`, how many of the one are a step of the other; and `t`, how
// much of the finest level's own contours shows: none when the parent's are just GRID_GAP
// apart, all once its own are, in between so that the ink on the chart stays the same.
// (The coarsest level of N, of the lines of 0°, has no parent: it fades only where its own
// lines are nearer than `least` pixels, and is all there at twice that.)
function ladder(phase, least) {
  const L = { lo: 1, hi: 0, sf: 1, sp: 1, r: 1, t: 1 };
  const step = (i) =>
    phase && i > 2 ? [30, 90, 180, 360][i - 3] : (i & 1 ? 5 : 1) * Math.pow(10, (i - (i & 1)) / 2);
  L.find = (q) => {
    // (The same level as last time, mostly: one place is next to the last.)
    if (!(q >= L.lo && q < L.hi)) {
      let p;
      if (phase && q >= 10) p = q < 30 ? 3 : q < 90 ? 4 : q < 180 ? 5 : q < 360 ? 6 : 7;
      else {
        p = 2 * Math.floor(Math.log10(q));
        while (step(p) <= q) p++;
        while (step(p - 1) > q) p--;
      }
      if (p === 7) {
        L.sf = 360;
        L.sp = Infinity;
        L.r = Infinity;
        L.lo = 360;
        L.hi = Infinity;
      } else {
        L.sf = step(p - 1);
        L.sp = step(p);
        L.r = Math.round(L.sp / L.sf);
        L.lo = L.sf;
        L.hi = L.sp;
      }
    }
    L.t =
      L.sp === Infinity ? clamp((360 * L.gap) / (q * least) - 1, 0, 1) : (L.sp / q - 1) / (L.r - 1);
  };
  L.gap = GRID_GAP;
  return L;
}
const usable = (q) => q > 1e-250 && q < 1e250;
// All contours run into the critical points, nearer to each other the nearer they are to
// one. So that they do not fade far out from it, a place `r` pixels from one counts as one
// GRID_REACH pixels further out, where they are that much wider apart: by this much.
function towardsCritical(x, y, sx, sy) {
  const r = Math.hypot((x - (-180 + 360 * Math.round((x + 180) / 360))) * sx, y * sy);
  return r / (r + GRID_REACH);
}
// How much of a contour of the value `v` shows where its kind changes by `g` a pixel, with
// `gap` pixels between contours (0 to 1; `shade` makes a faintness of it).
function levelAlpha(L, v, g, gap) {
  const q = gap * g;
  if (!usable(q)) return 0;
  L.find(q);
  const kk = v / L.sf,
    k = Math.round(kk);
  if (Math.abs(kk - k) > 1e-6 * Math.max(1, Math.abs(k))) return 0;
  return L.sp !== Infinity && k % L.r === 0 ? 1 : L.t;
}
// (A level that comes up is not seen until it is some way there: so the eye meets it later
// and then faster than the ink says.)
const shade = (t) => {
  const u = clamp((t - 0.12) / 0.88, 0, 1);
  return u * u * (3 - 2 * u);
};

// The closed loop at a point of the chart (x in degrees, y in dB): its gain in dB and phase
// in degrees (not wrapped), and the sensitivity S = 1/(1 + L), which is how fast the two
// change there: d(ln T)/d(ln L) = S. Into AT. Each is worked out the way that keeps its
// digits: by the critical point from how far it is, at a high gain from 1/L.
const AT = { m: 0, n: 0, sr: 0, si: 0 };
function nicholsAt(x, y) {
  const ph = (x - (-180 + 360 * Math.round((x + 180) / 360))) / DEG,
    c = Math.cos(ph),
    s = Math.sin(ph),
    u = y / DB;
  if (u > 2.75) {
    const ig = Math.exp(-u),
      zr = -ig * c,
      zi = ig * s,
      d = (1 + zr) * (1 + zr) + zi * zi;
    AT.m = -(DB / 2) * Math.log1p(2 * zr + zr * zr + zi * zi);
    AT.n = -Math.atan2(zi, 1 + zr) * DEG;
    AT.sr = (zr * (1 + zr) + zi * zi) / d;
    AT.si = zi / d;
  } else {
    const g = Math.exp(u),
      h = Math.sin(ph / 2),
      a = -(Math.expm1(u) * c - 2 * h * h),
      b = -g * s,
      d = a * a + b * b;
    AT.m = y - (DB / 2) * Math.log(d);
    AT.n = x - Math.atan2(b, a) * DEG;
    AT.sr = a / d;
    AT.si = -b / d;
  }
  return AT;
}
// Where the contours M = a dB and N = b degrees cross: x (in degrees, in some turn), y, and
// S there. Into AT (as x in `n`, y in `m`); whether there is such a place.
function gridCrossing(a, b) {
  const A = a / DB,
    B = b / DEG,
    h = Math.sin(B / 2);
  const sr = -(Math.expm1(A) * Math.cos(B) - 2 * h * h),
    si = -Math.exp(A) * Math.sin(B),
    d = sr * sr + si * si;
  AT.n = b - Math.atan2(si, sr) * DEG;
  AT.m = a - (DB / 2) * Math.log(d);
  AT.sr = sr;
  AT.si = si;
  return d > 0 && Number.isFinite(AT.m);
}
// How fast M (dB) and N (degrees) change for a pixel right and a pixel down, from S (sx, sy:
// pixels for a degree and a dB). Into SLOPE.
const SLOPE = { mx: 0, my: 0, nx: 0, ny: 0, gm: 0, gn: 0 };
function slopes(sr, si, sx, sy) {
  SLOPE.mx = (-si * KA) / sx;
  SLOPE.my = -sr / sy;
  SLOPE.nx = sr / sx;
  SLOPE.ny = -si / (KA * sy);
  SLOPE.gm = Math.hypot(SLOPE.mx, SLOPE.my);
  SLOPE.gn = Math.hypot(SLOPE.nx, SLOPE.ny);
  return SLOPE;
}

// The names of the contours, as the chart has them.
const SUPER = "⁰¹²³⁴⁵⁶⁷⁸⁹";
function gridNumber(v, step) {
  v = Number(v.toFixed(clamp(1 - Math.floor(Math.log10(step)), 0, 15))) || 0;
  const a = Math.abs(v);
  if (a > 0 && a < 1e-4) {
    const e = Math.floor(Math.log10(a) + 1e-9),
      m = Number((a / Math.pow(10, e)).toPrecision(6));
    return `${v < 0 ? "−" : ""}${m === 1 ? "" : m + "×"}10⁻${String(-e).replace(/\d/g, (d) => SUPER[d])}`;
  }
  return String(v).replace("-", "−");
}
const mName = (M, step) => `${M > 0 ? "+" : ""}${gridNumber(M, step)} dB`;
// (A phase from −180° up to, not with, 180°.)
const nPhase = (N) => {
  const v = Number(wrapDeg(N).toPrecision(15)) || 0;
  return v >= 180 ? v - 360 : v;
};
const nName = (N, step) => {
  const v = nPhase(N);
  return `${v > 0 ? "+" : ""}${gridNumber(v, step)}°`;
};

const GRID = {
  m: ladder(false),
  n: ladder(true, 14),
  atM: ladder(false),
  atN: ladder(true, 14),
  bit: [],
  shades: [],
  railM: ladder(false),
  railN: Object.assign(ladder(true, 70), { gap: RAIL_GAP }),
  M: new Float64Array(0),
  N: new Float64Array(0),
  col: new Float64Array(0),
  segs: [0, 1].map(() => Array.from({ length: GRID_SHADES + 1 }, () => [])),
  closeM: new Float64Array((GRID_CLOSER + 1) ** 2),
  closeN: new Float64Array((GRID_CLOSER + 1) ** 2),
  names: [],
  seen: new Set(),
  widths: new Map(),
  hot: null,
};

// The contour nearest a point of the chart, within `reach` pixels, of those that show
// there well enough to be seen: { kind: 0 for one of a gain, 1 of a phase, value, d }, or
// null.
// (`kept`: the one that was pointed at until now, which it stays within `keep` pixels.)
function gridLineAt(x, y, sx, sy, reach, kept, keep) {
  const p = nicholsAt(x, y),
    m = p.m,
    n = p.n,
    sl = slopes(p.sr, p.si, sx, sy),
    near = towardsCritical(x, y, sx, sy);
  if (kept) {
    const d =
      Math.abs(kept.kind ? wrapDeg(n - kept.value) : m - kept.value) / (kept.kind ? sl.gn : sl.gm);
    if (d <= keep) return { ...kept, d };
  }
  let best = null;
  [
    [GRID.m, m, sl.gm],
    [GRID.n, n, sl.gn],
  ].forEach(([L, v, g], kind) => {
    const q = GRID_GAP * g * near;
    if (!usable(q)) return;
    L.find(q);
    // (Of the finest level if it shows by now, else of its parent, whose contours all do.)
    const st = shade(L.t) >= 0.3 ? L.sf : L.sp;
    if (st === Infinity) return;
    const value = Math.round(v / st) * st,
      d = Math.abs(v - value) / g;
    if (d <= reach && (!best || d < best.d))
      best = {
        kind,
        value: kind ? nPhase(value) : Number(value.toPrecision(15)) || 0,
        step: st,
        d,
      };
  });
  return best;
}

// One square of the grid, with the values at its corners (left and right above, left and
// right below): the part of the contour of `v` that is in it, into `out` (x, y of its two
// ends, in pixels). Where it crosses a side is read between the corners, or, with
// `exact(X, Y, ex, ey, da, db)` (how far along the side from X, Y it is), found.
function contourIn(out, v, a00, a10, a01, a11, X, Y, h, exact) {
  const d00 = a00 - v,
    d10 = a10 - v,
    d01 = a01 - v,
    d11 = a11 - v;
  if (exact) {
    if (d00 < 0 !== d10 < 0) out.push(X + h * exact(v, X, Y, h, 0, d00, d10), Y);
    if (d10 < 0 !== d11 < 0) out.push(X + h, Y + h * exact(v, X + h, Y, 0, h, d10, d11));
    if (d01 < 0 !== d11 < 0) out.push(X + h * exact(v, X, Y + h, h, 0, d01, d11), Y + h);
    if (d00 < 0 !== d01 < 0) out.push(X, Y + h * exact(v, X, Y, 0, h, d00, d01));
    return;
  }
  if (d00 < 0 !== d10 < 0) out.push(X + (h * d00) / (d00 - d10), Y);
  if (d10 < 0 !== d11 < 0) out.push(X + h, Y + (h * d10) / (d10 - d11));
  if (d01 < 0 !== d11 < 0) out.push(X + (h * d01) / (d01 - d11), Y + h);
  if (d00 < 0 !== d01 < 0) out.push(X, Y + (h * d00) / (d00 - d01));
}

// Draw the grid for the view as it is: `box` is the plot's frame in the canvas. The closed
// loop's gain and phase are worked out at the corners of squares of GRID_CELL pixels, and
// each square draws the part of every contour that crosses it, as faint as its level is
// there. Then the names: an M contour is named beside every N contour that is a "rail"
// (those of a level whose lines are RAIL_GAP apart), an N contour beside every M rail: so
// the names of a kind stand in a row along a contour of the other, and they move with the
// chart. A name is on its contour, which is not drawn behind it.
// The grid as it was painted, where nothing that it is of is another (the view, the plot's
// size, the contour pointed at): while a slider moves, the curves change with every frame and
// the chart is painted again, its grid as it was. Kept, as a picture of all the canvas, once
// the same grid has been asked for twice in a row (not while the view is panned, then).
function gridKept(ctx, pane, box) {
  const t = ctx.getTransform(),
    canvas = ctx.canvas,
    hot = GRID.hotPane === pane && GRID.hot ? `${GRID.hot.kind}:${GRID.hot.value}` : "";
  const key = [
    pane.xr.start,
    pane.xr.end,
    pane.yr.start,
    pane.yr.end,
    box.left,
    box.top,
    box.width,
    box.height,
    t.a,
    t.d,
    t.e,
    t.f,
    canvas && canvas.width,
    canvas && canvas.height,
    hot,
  ].join("|");
  const kept = pane.gridKept || (pane.gridKept = { key: "", again: false, pic: null });
  const same = kept.key === key && kept.colors === pane.group.colors;
  if (same && kept.pic) {
    ctx.save();
    ctx.setTransform(1, 0, 0, 1, 0, 0);
    ctx.drawImage(kept.pic, 0, 0);
    ctx.restore();
    return;
  }
  kept.key = key;
  kept.colors = pane.group.colors;
  kept.pic = null;
  if (!same || typeof OffscreenCanvas !== "function" || !canvas) {
    paintGrid(ctx, pane, box);
    return;
  }
  const pic = new OffscreenCanvas(canvas.width, canvas.height),
    pc = pic.getContext("2d");
  pc.setTransform(t);
  paintGrid(pc, pane, box);
  kept.pic = pic;
  ctx.save();
  ctx.setTransform(1, 0, 0, 1, 0, 0);
  ctx.drawImage(pic, 0, 0);
  ctx.restore();
}
function paintGrid(ctx, pane, box) {
  const x0 = pane.xr.start,
    y1 = pane.yr.end,
    fx = box.left,
    fy = box.top,
    fw = box.width,
    fh = box.height;
  const sx = fw / (pane.xr.end - x0),
    sy = fh / (y1 - pane.yr.start);
  if (!(sx > 0 && sy > 0 && Number.isFinite(sx + sy))) return;
  const h = GRID_CELL,
    pad = GRID_PAD,
    nx = Math.ceil((fw + 2 * pad) / h),
    ny = Math.ceil((fh + 2 * pad) / h),
    cols = nx + 1;
  if (GRID.M.length < cols * (ny + 1)) {
    GRID.M = new Float64Array(cols * (ny + 1));
    GRID.N = new Float64Array(cols * (ny + 1));
  }
  if (GRID.col.length < 5 * cols) GRID.col = new Float64Array(5 * cols);
  const M = GRID.M,
    N = GRID.N,
    col = GRID.col,
    half = DB / 2;
  // (What depends on the phase alone, once for each column.)
  for (let i = 0; i <= nx; i++) {
    const x = x0 + (i * h - pad) / sx,
      off = x - (-180 + 360 * Math.round((x + 180) / 360)),
      ph = off / DEG,
      hs = Math.sin(ph / 2);
    col[5 * i] = x;
    col[5 * i + 1] = Math.cos(ph);
    col[5 * i + 2] = Math.sin(ph);
    col[5 * i + 3] = -2 * hs * hs;
    // (How far the middle of a square of this column is from the critical point, across.)
    col[5 * i + 4] = off * sx + h / 2;
  }
  for (let j = 0, at = 0; j <= ny; j++) {
    const y = y1 - (j * h - pad) / sy,
      u = y / DB;
    if (u > 2.75) {
      const ig = Math.exp(-u);
      for (let i = 0; i <= nx; i++, at++) {
        const zr = -ig * col[5 * i + 1],
          zi = ig * col[5 * i + 2];
        M[at] = -half * Math.log1p(2 * zr + zr * zr + zi * zi);
        N[at] = -Math.atan2(zi, 1 + zr) * DEG;
      }
    } else {
      const g = Math.exp(u),
        em = Math.expm1(u);
      for (let i = 0; i <= nx; i++, at++) {
        const a = -(em * col[5 * i + 1] + col[5 * i + 3]),
          b = -g * col[5 * i + 2];
        M[at] = y - half * Math.log(a * a + b * b);
        N[at] = col[5 * i] - Math.atan2(b, a) * DEG;
      }
    }
  }
  const segs = GRID.segs,
    names = GRID.names,
    seen = GRID.seen,
    LM_ = GRID.m,
    LN_ = GRID.n,
    RM = GRID.railM,
    RN = GRID.railN;
  for (const kind of segs) for (const s of kind) s.length = 0;
  names.length = 0;
  seen.clear();
  const hot = GRID.hotPane === pane ? GRID.hot : null,
    HOT = GRID_SHADES,
    rails = RAIL_GAP / GRID_GAP;
  const bucket = (t) => Math.min(GRID_SHADES - 1, Math.floor(shade(t) * GRID_SHADES));
  // (With so many turns of the phase in view that one is a few pixels, what has a turn's
  // period goes: the contours of a phase, and those of a gain above where they lie flat.)
  const turns = clamp((360 * sx - 40) / 80, 0, 1);
  // (Where a contour crosses the side of a square near a critical point, found from the
  // closed loop itself, in two steps: read between the corners, it is a pixel off there,
  // and the contour has corners.)
  const exact = (kind) => (v, X, Y, ex, ey, da, db) => {
      let ta = 0,
        tb = 1,
        t = da / (da - db);
      for (let n = 0; n < 2; n++) {
        const p = nicholsAt(x0 + (X + t * ex - fx) / sx, y1 - (Y + t * ey - fy) / sy),
          d = kind ? wrapDeg(p.n - v) : p.m - v;
        if (!Number.isFinite(d)) break;
        if (d < 0 === da < 0) {
          ta = t;
          da = d;
        } else {
          tb = t;
          db = d;
        }
        if (da === db) break;
        t = ta + ((tb - ta) * da) / (da - db);
      }
      return t;
    },
    exactM = exact(0),
    exactN = exact(1);
  // One square (its corner X, Y, its side s, the gain and the phase at its corners): the
  // parts of the contours in it, unless `draw` is not so. Leaves which contours those are
  // (km0 to km1 and kn0 to kn1 times sfm and sfn) and qm, qn, for the names.
  let km0 = 1,
    km1 = 0,
    sfm = 1,
    kn0 = 1,
    kn1 = 0,
    sfn = 1,
    qm = 0,
    qn = 0;
  // How far apart the contours are changes within a square, most of all near a critical
  // point, and the squares move over the chart with the view: were a part of a contour as
  // faint as its square has it, it would be fainter and less so, back and forth, while the
  // view is zoomed. A part is as faint as the closed loop says where the part itself is:
  // the same place of the chart is then only ever fainter, or only ever less so. (Where
  // the parts are is read between the corners first: only one that shows is found exactly.)
  const bit = GRID.bit,
    shades = GRID.shades,
    AM = GRID.atM,
    AN = GRID.atN;
  const each = (kind, v, a00, a10, a01, a11, X, Y, s, flat, fine) => {
    bit.length = 0;
    contourIn(bit, v, a00, a10, a01, a11, X, Y, s, false);
    let any = false;
    for (let i = 0; i + 3 < bit.length; i += 4) {
      const x = x0 + ((bit[i] + bit[i + 2]) / 2 - fx) / sx,
        y = y1 - ((bit[i + 1] + bit[i + 3]) / 2 - fy) / sy;
      const p = nicholsAt(x, y),
        sl = slopes(p.sr, p.si, sx, sy);
      const a = levelAlpha(
        kind ? AN : AM,
        v,
        (kind ? sl.gn : sl.gm) * towardsCritical(x, y, sx, sy),
        GRID_GAP,
      );
      const b = Math.round((a >= 1 ? GRID_SHADES - 1 : bucket(a)) * flat);
      shades[i >> 2] = b;
      if (b > 0) any = true;
    }
    if (!any) return;
    if (fine) {
      const n = bit.length;
      bit.length = 0;
      contourIn(bit, v, a00, a10, a01, a11, X, Y, s, kind ? exactN : exactM);
      if (bit.length !== n) return;
    }
    for (let i = 0; i + 3 < bit.length; i += 4) {
      const b = shades[i >> 2];
      if (b > 0) segs[kind][b].push(bit[i], bit[i + 1], bit[i + 2], bit[i + 3]);
    }
  };
  const square = (X, Y, s, a00, a10, a01, a11, b00, n10, n01, n11, near, fine, flat, draw) => {
    // The contours of a gain.
    let gx = a10 - a00 + a11 - a01,
      gy = a01 - a00 + a11 - a10;
    qm = Math.sqrt(gx * gx + gy * gy) * (GRID_GAP / (2 * s)) * near;
    km0 = 1;
    km1 = 0;
    if (usable(qm)) {
      LM_.find(qm);
      sfm = LM_.sf;
      const rm = LM_.r;
      km0 = Math.ceil(Math.min(a00, a10, a01, a11) / sfm);
      km1 = Math.floor(Math.max(a00, a10, a01, a11) / sfm);
      if (km1 - km0 > 8) km1 = km0 - 1;
      const faint = km1 >= km0 ? bucket(LM_.t) : 0;
      if (draw)
        for (let k = km0; k <= km1; k++) {
          const v = k * sfm;
          // (Away from a critical point, what the square says is near enough to tell one
          // that is all there, and one that does not show, without asking of each part.)
          if (fine || (k % rm !== 0 && faint > 0))
            each(0, v, a00, a10, a01, a11, X, Y, s, flat, fine);
          else if (k % rm === 0) {
            const b = Math.round((GRID_SHADES - 1) * flat);
            if (b > 0) contourIn(segs[0][b], v, a00, a10, a01, a11, X, Y, s, false);
          }
        }
    }
    // Those of a phase, which is on a circle: at the corners as near the first one's as it is.
    let b10 = n10 - b00,
      b01 = n01 - b00,
      b11 = n11 - b00;
    if (b10 > 180 || b10 < -180) b10 = wrapDeg(b10);
    if (b01 > 180 || b01 < -180) b01 = wrapDeg(b01);
    if (b11 > 180 || b11 < -180) b11 = wrapDeg(b11);
    gx = b10 + b11 - b01;
    gy = b01 + b11 - b10;
    qn = Math.sqrt(gx * gx + gy * gy) * (GRID_GAP / (2 * s)) * near;
    b10 += b00;
    b01 += b00;
    b11 += b00;
    kn0 = 1;
    kn1 = 0;
    if (usable(qn)) {
      LN_.find(qn);
      sfn = LN_.sf;
      const rn = LN_.r;
      kn0 = Math.ceil(Math.min(b00, b10, b01, b11) / sfn);
      kn1 = Math.floor(Math.max(b00, b10, b01, b11) / sfn);
      if (kn1 - kn0 > 8) kn1 = kn0 - 1;
      const faint = kn1 >= kn0 ? bucket(LN_.t) : 0;
      if (draw)
        for (let k = kn0; k <= kn1; k++) {
          const v = k * sfn,
            full = LN_.sp !== Infinity && k % rn === 0;
          if (fine || (!full && faint > 0)) each(1, v, b00, b10, b01, b11, X, Y, s, 1, fine);
          else if (full) contourIn(segs[1][GRID_SHADES - 1], v, b00, b10, b01, b11, X, Y, s, false);
        }
    }
    // (The contour that is pointed at, all of it, whatever shows of its level.)
    if (hot && draw) {
      if (hot.kind === 0)
        contourIn(segs[0][HOT], hot.value, a00, a10, a01, a11, X, Y, s, fine && exactM);
      else if (b10 - b00 < 90 && b00 - b10 < 90 && b01 - b00 < 90 && b00 - b01 < 90)
        contourIn(
          segs[1][HOT],
          hot.value + 360 * Math.round((b00 - hot.value) / 360),
          b00,
          b10,
          b01,
          b11,
          X,
          Y,
          s,
          fine && exactN,
        );
    }
  };
  // (Right by a critical point the contours turn within a few pixels: a square there is
  // drawn as GRID_CLOSER by GRID_CLOSER smaller ones.)
  const C = GRID_CLOSER,
    hs = h / C,
    CM = GRID.closeM,
    CN = GRID.closeN;
  const closer = (X, Y, flat) => {
    for (let v = 0, at = 0; v <= C; v++)
      for (let u = 0; u <= C; u++, at++) {
        const p = nicholsAt(x0 + (X + u * hs - fx) / sx, y1 - (Y + v * hs - fy) / sy);
        CM[at] = p.m;
        CN[at] = p.n;
      }
    for (let v = 0; v < C; v++)
      for (let u = 0; u < C; u++) {
        const at = v * (C + 1) + u,
          XX = X + u * hs,
          YY = Y + v * hs;
        square(
          XX,
          YY,
          hs,
          CM[at],
          CM[at + 1],
          CM[at + C + 1],
          CM[at + C + 2],
          CN[at],
          CN[at + 1],
          CN[at + C + 1],
          CN[at + C + 2],
          towardsCritical(x0 + (XX + hs / 2 - fx) / sx, y1 - (YY + hs / 2 - fy) / sy, sx, sy),
          true,
          flat,
          true,
        );
      }
  };
  for (let j = 0; j < ny; j++) {
    const down = -pad + j * h + h / 2 - y1 * sy;
    const Y = fy - pad + j * h,
      flat = turns < 1 ? Math.max(turns, clamp((-6 - (y1 - (Y + h / 2 - fy) / sy)) / 12, 0, 1)) : 1;
    for (let i = 0; i < nx; i++) {
      const at = j * cols + i,
        X = fx - pad + i * h,
        far = Math.sqrt(col[5 * i + 4] * col[5 * i + 4] + down * down),
        close = far < GRID_CLOSE;
      if (close) closer(X, Y, flat);
      square(
        X,
        Y,
        h,
        M[at],
        M[at + 1],
        M[at + cols],
        M[at + cols + 1],
        N[at],
        N[at + 1],
        N[at + cols],
        N[at + cols + 1],
        far / (far + GRID_REACH),
        far < GRID_EXACT,
        flat,
        !close,
      );
      // Where one of each cross in this square: a name's place, if one of the two is a rail.
      if (km1 < km0 || kn1 < kn0) continue;
      RM.find(qm * rails);
      RN.find(qn * rails);
      const everyM = Math.round(RM.sf / sfm),
        everyN = Math.round(RN.sf / sfn);
      for (let k = km0; k <= km1; k++)
        for (let l = kn0; l <= kn1; l++) {
          const railM = k % everyM === 0,
            railN = l % everyN === 0;
          if (!railM && !railN) continue;
          // (Once, though the squares next to this one may have the place too.)
          const key = `${k}|${sfm}|${l}|${sfn}`;
          if (seen.has(key)) continue;
          seen.add(key);
          names.push(k * sfm, nPhase(l * sfn), X + h / 2, railN ? 1 : 0, railM ? 1 : 0);
        }
    }
  }
  ctx.save();
  ctx.beginPath();
  ctx.rect(fx, fy, fw, fh);
  ctx.clip();
  // (Flat ends: round ones show as a dot wherever two parts of a contour meet.)
  ctx.lineWidth = 1;
  ctx.lineCap = "butt";
  ctx.lineJoin = "round";
  ctx.setLineDash([]);
  for (const kind of [0, 1]) {
    if (kind && !turns) continue;
    ctx.strokeStyle = pane.group.colors.line[kind];
    for (let b = 1; b <= HOT; b++) {
      const s = segs[kind][b];
      if (!s.length) continue;
      ctx.globalAlpha =
        (b === HOT
          ? pane.group.colors.hot
          : (pane.group.colors.alpha[kind] * (b + 1)) / GRID_SHADES) * (kind ? turns : 1);
      ctx.lineWidth = b === HOT ? 1.5 : 1;
      ctx.beginPath();
      for (let i = 0; i < s.length; i += 4) {
        ctx.moveTo(s[i], s[i + 1]);
        ctx.lineTo(s[i + 2], s[i + 3]);
      }
      ctx.stroke();
    }
  }
  // The names.
  ctx.font = `10px ${FONT}`;
  ctx.textAlign = "center";
  ctx.textBaseline = "middle";
  const widthOf = (text) => {
    let w = GRID.widths.get(text);
    if (w === undefined) {
      if (GRID.widths.size > 4000) GRID.widths.clear();
      GRID.widths.set(text, (w = ctx.measureText(text).width));
    }
    return w;
  };
  const placed = [];
  const name = (kind, a, b, near) => {
    // (Where the two cross, and how the chart runs there.)
    if (!gridCrossing(a, b)) return;
    // (A name only where its contour would show of itself, not where it runs on towards a
    // critical point: there they are too near each other for names.)
    const sl = slopes(AT.sr, AT.si, sx, sy),
      own = kind ? sl.gn : sl.gm,
      other = kind ? sl.gm : sl.gn;
    const shows = shade(levelAlpha(kind ? LN_ : LM_, kind ? b : a, own, GRID_GAP)),
      step = (kind ? LN_ : LM_).sf,
      rail = levelAlpha(kind ? RM : RN, kind ? a : b, other, RAIL_GAP);
    let alpha = clamp((shows - 0.5) / 0.4, 0, 1) * clamp((rail - 0.45) / 0.35, 0, 1) * turns;
    if (alpha < 0.03) return;
    const text = kind ? nName(b, step) : mName(a, step),
      w = widthOf(text) + 6;
    // (On its contour, to the side where the other kind grows, clear of the rail.)
    const tx = kind ? -sl.ny : -sl.my,
      ty = kind ? sl.nx : sl.mx,
      tl = Math.hypot(tx, ty),
      away = ((Math.abs(tx) * w) / 2 + Math.abs(ty) * 6.5) / tl + 6;
    const along = (kind ? sl.mx : sl.nx) * tx + (kind ? sl.my : sl.ny) * ty,
      by = (away * Math.abs(along)) / tl;
    if (!gridCrossing(kind ? a + by : a, kind ? b : b + by)) return;
    const x = AT.n + 360 * Math.round((x0 + (near - fx) / sx - AT.n) / 360),
      X = fx + (x - x0) * sx,
      Y = fy + (y1 - AT.m) * sy;
    // (Faint by the edge of the view, where it would be cut off.)
    alpha *= clamp((Math.min(X - fx, fx + fw - X, Y - fy, fy + fh - Y) - 12) / 20, 0, 1);
    if (!(alpha >= 0.03)) return;
    // (Not on another name: the first keeps its place.)
    for (let i = 0; i < placed.length; i += 3)
      if (Math.abs(placed[i] - X) < (placed[i + 2] + w) / 2 + 2 && Math.abs(placed[i + 1] - Y) < 14)
        return;
    placed.push(X, Y, w);
    ctx.globalAlpha = Math.min(1, 1.5 * alpha);
    ctx.fillStyle = pane.group.colors.page;
    ctx.fillRect(X - w / 2, Y - 6.5, w, 13);
    ctx.globalAlpha = pane.group.colors.name * alpha;
    ctx.fillStyle = pane.group.colors.line[kind];
    ctx.fillText(text, X, Y + 0.5);
  };
  for (let i = 0; i < names.length; i += 5) {
    if (names[i + 3]) name(0, names[i], names[i + 1], names[i + 2]);
    if (names[i + 4]) name(1, names[i], names[i + 1], names[i + 2]);
  }
  // (BokehJS goes on with the path that is there, for the plot's outline.)
  ctx.beginPath();
  ctx.restore();
}

async function makePlots() {
  Bokeh.set_log_level("warn");
  // (The first of each type: its card is in the page.)
  for (const type of PLOTS) plotGroup(type, $("pane-" + type));
  for (const g of groups) await showPanes(g);
}
// A plot of the page, `name`, in its card `el`: the first of its type, or another one
// ("bode:2"), made as the first is. A Bode plot and a sensitivity plot have two panes (gain
// over phase, with the same frequencies), the others one.
function plotGroup(name, el) {
  const type = typeOf(name),
    stages = [...el.querySelectorAll(".stage")];
  if (KINDS.includes(type)) return timeGroup(name, stages[0]);
  const dim = { line_color: themeColor("--plot-contour"), line_width: 1 };
  const g = { name, type, el, auto: true, panes: [] };
  g.fit = () => FITS[type](g);
  if (type === "bode" || type === "sens") {
    // (The sensitivity plot: the Bode plot of S and of T of each that is in it.)
    const both = (pane) => {
      const other = g.panes[pane === g.panes[0] ? 1 : 0];
      other.set(pane.xr.start, pane.xr.end);
    };
    const follow = followBode;
    g.panes.push(
      makePane(stages[0], g, {
        logx: true,
        ylabel: "Magnitude (dB)",
        moved: both,
        limits: LIMITS.bode[0],
        follow,
      }),
    );
    g.panes.push(
      makePane(stages[1], g, {
        logx: true,
        xlabel: "Frequency",
        ylabel: "Phase (°)",
        moved: both,
        limits: LIMITS.bode[1],
        follow,
      }),
    );
    rule(g.panes[0], "width", 0);
    if (type === "bode") rule(g.panes[1], "width", -180);
  } else if (type === "nyq") {
    // The Nyquist plot: the axes, the unit circle and the point -1.
    const ny = makePane(stages[0], g, {
      square: true,
      xlabel: "Real",
      ylabel: "Imaginary",
      limits: LIMITS.plane,
    });
    g.panes.push(ny);
    rule(ny, "width", 0);
    rule(ny, "height", 0);
    const turn = Array.from({ length: 361 }, (_, i) => i / DEG);
    g.circle = addLine(
      ny,
      { x: turn.map(Math.cos), y: turn.map(Math.sin) },
      { ...dim, line_dash: [4, 4] },
    ).line;
    ny.fig.scatter(
      { value: -1 },
      { value: 0 },
      { marker: "cross", size: 11, line_color: themeColor("--critical-point"), line_width: 2 },
    );
  } else if (type === "nic") {
    // The Nichols chart: its grid, and the points (-180° + a turn, 0 dB).
    g.turns = "";
    const nc = makePane(stages[0], g, {
      xlabel: "Phase (°)",
      ylabel: "Magnitude (dB)",
      limits: LIMITS.nic,
    });
    g.panes.push(nc);
    // (The contours of a gain and those of a phase, grey and faint, so that the curves stand
    // clear of them: how faint one is that is all there, its name, and the one pointed at.)
    g.colors = {
      line: [themeColor("--plot-contour-gain"), themeColor("--plot-contour-phase")],
      alpha: [0.3, 0.3],
      name: 0.75,
      hot: 0.9,
      page: themeColor("--page"),
    };
    // (The margins that a loop should keep, as a box about each of those points: a curve
    // that stays out of it has them.)
    g.needSource = new Bokeh.ColumnDataSource({
      data: { left: [], right: [], bottom: [], top: [] },
    });
    g.need = nc.fig.quad(
      { field: "left" },
      { field: "right" },
      { field: "bottom" },
      { field: "top" },
      {
        source: g.needSource,
        line_color: themeColor("--plot-need"),
        line_width: 1.5,
        fill_color: themeColor("--plot-need"),
        fill_alpha: 0.1,
      },
    );
    g.pointSource = new Bokeh.ColumnDataSource({ data: { x: [], y: [] } });
    nc.fig.scatter(
      { field: "x" },
      { field: "y" },
      {
        source: g.pointSource,
        marker: "cross",
        size: 11,
        line_color: themeColor("--critical-point"),
        line_width: 2,
      },
    );
  } else {
    // The root locus: the axes, of which the imaginary one parts the stable from the unstable.
    const rp = makePane(stages[0], g, {
      square: true,
      xlabel: "Real",
      ylabel: "Imaginary",
      // (Of one with a delay, the view is only as high as its branches, of which there
      // are more the higher it is, are worked out within a frame: `delayReach`.)
      limits: () => {
        const L = g.sys && g.sys.locus;
        if (!L || !L.tau) return LIMITS.plane;
        const most = delayReach(L);
        return { x: [-1e12, 1e12, 4 * most], y: [-1e12, 1e12, most] };
      },
    });
    g.panes.push(rp);
    rule(rp, "width", 0);
    rule(rp, "height", 0);
  }
  groups.push(g);
  return g;
}
const ofType = (type) => groups.filter((g) => g.type === type);
// A plot over time, in `stage`: the first of its kind, or another one (`name` "step:2").
function timeGroup(name, stage) {
  const g = {
    name,
    type: kindOf(name),
    el: stage.closest("section"),
    auto: true,
    panes: [],
    time: kindOf(name),
    fit: () => fitTime(g),
  };
  const pane = makePane(stage, g, {
    xlabel: "Time (s)",
    ylabel: "Amplitude",
    limits: LIMITS.time,
    follow: followTime,
    fromLeft: true,
  });
  g.panes.push(pane);
  rule(pane, "width", 0);
  // (What goes in, faint: the impulse at 0, the step to 1, or the ramp.)
  g.input = addLine(
    pane,
    { x: [], y: [] },
    { line_color: themeColor("--plot-input"), line_width: 1.5, line_dash: [6, 5] },
  );
  g.input.line.visible = false;
  groups.push(g);
  return g;
}
async function showPanes(g) {
  for (const pane of g.panes) {
    pane.view = await Bokeh.Plotting.show(pane.fig, pane.stage);
    // (The Nichols chart's grid is drawn with the plot, by the page: after what is behind
    // the plot, before all that is in it.)
    if (g.type === "nic") {
      const empty = pane.view._paint_empty.bind(pane.view);
      pane.view._paint_empty = (ctx, box) => {
        empty(ctx, box);
        if (option("grid", g.name)) gridKept(ctx, pane, box);
      };
    }
    pane.stage.appendChild(pane.over);
    new ResizeObserver(() => {
      resized(g);
    }).observe(pane.stage);
    listen(pane);
  }
}
// Another plot of a type, which a layout has: made when it is first needed, as the first
// of its type is, after that one on the page. It starts with nothing in it.
// (once the plots that are there from the start have their buttons and settings)
let equipping = false;
function anotherPlot(name) {
  const type = typeOf(name);
  if (!type || name === type || !groups.length || groups.some((g) => g.name === name)) return;
  const first = $("pane-" + type),
    section = first.cloneNode(true);
  section.id = "pane-" + name;
  section.hidden = true;
  section.classList.remove("loading", "taking");
  for (const stage of section.querySelectorAll(".stage")) {
    stage.id = name + stage.id.slice(type.length);
    stage.replaceChildren(...[...stage.children].filter((c) => c.matches(".hint")));
  }
  for (const o of section.querySelectorAll(".of")) o.textContent = "";
  section.querySelector("button.gear")?.setAttribute("aria-pressed", "false");
  first.after(section);
  const g = plotGroup(name, section);
  if (g.time) {
    g.panes[0].lines = [];
    g.panes[0].curves = new Map();
  }
  if (equipping) equip(g);
  // (Its lines, of the transfer functions that there are.)
  showPanes(g).then(() => {
    if (!g.time) makeLines();
    showSplit();
    invalidate();
  });
}
// The lowest name of another plot of a type that no tab has yet.
function freshPlot(type) {
  const there = plotsAnywhere();
  let n = 2;
  while (there.includes(`${type}:${n}`)) n++;
  return `${type}:${n}`;
}

// The lines of the transfer functions, in every plot: made again when Julia sends others.
function makeLines() {
  const made = together(makeLinesNow);
  // (The sensitivity plot's marks of poles and zeros are under its curves: before them
  // among what the figure draws, in whatever order they were made.)
  if (!HELD.depth)
    for (const pane of ofType("sens").flatMap((g) => g.panes)) {
      const marks = new Set(
          (pane.roots || []).flatMap((r) => [r.unstable.line, r.nonminimum.line]),
        ),
        curves = new Set((pane.lines || []).map((l) => l.line));
      if (!marks.size) continue;
      const all = pane.fig.renderers,
        first = all.findIndex((r) => curves.has(r)),
        lastMark = all.reduce((at, r, i) => (marks.has(r) ? i : at), -1);
      if (first < 0 || lastMark < first) continue;
      const rest = all.filter((r) => !marks.has(r)),
        at = rest.findIndex((r) => curves.has(r));
      pane.fig.renderers = [
        ...rest.slice(0, at),
        ...all.filter((r) => marks.has(r)),
        ...rest.slice(at),
      ];
    }
  return made;
}
function makeLinesNow() {
  for (const g of groups)
    for (const pane of g.panes) {
      if (g.type === "rl") continue; // (its lines are of one transfer function: makeLocusLines)
      // (Only what is another is told to BokehJS: the lines of a transfer function that is
      // still there, the same object, stay as they are, and only those of one that is gone
      // are taken away. With a dozen of them, making them all again is seconds.)
      const was = pane.madeOf || [],
        at = new Map(was.map((sys, i) => [sys, i])),
        stays = (i) => systems.includes(was[i]);
      pane.madeOf = systems.slice();
      const old = new Set();
      if (g.time) {
        for (const [key, l] of pane.curves || [])
          if (!systems.includes(l.sys)) {
            old.add(l.line);
            pane.curves.delete(key);
          }
      } else if (g.type === "sens") {
        pane.lines.forEach((l, j) => {
          if (!stays(j >> 1)) old.add(l.line);
        });
        (pane.roots || []).forEach((r, i) => {
          if (!stays(i)) {
            old.add(r.unstable.line);
            old.add(r.nonminimum.line);
          }
        });
      } else {
        pane.lines.forEach((l, i) => {
          if (!stays(i)) {
            old.add(l.line);
            if (l.mirror) old.add(l.mirror.line);
          }
        });
        (pane.marks || []).forEach((m, i) => {
          if (!stays(i)) for (const x of [m.all, m.main, m.caps]) old.add(x.line);
        });
      }
      if (old.size) pane.fig.renderers = pane.fig.renderers.filter((r) => !old.has(r));
      // (A time response's are made when they are first needed: curveLine.)
      if (g.time) {
        pane.lines = [];
        pane.curves = pane.curves || new Map();
        continue;
      }
      if (g.type === "sens") {
        // Of each, two: S solid, T dashed (whatever its own line is like: here that is what
        // tells the two apart, as the plot's title says).
        pane.lines = systems.flatMap((sys) => {
          if (at.has(sys)) return [pane.lines[2 * at.get(sys)], pane.lines[2 * at.get(sys) + 1]];
          const props = { line_color: sys.color, line_width: sys.width };
          return [
            addLine(pane, { x: [], y: [] }, { ...props, line_dash: [] }),
            addLine(pane, { x: [], y: [] }, { ...props, line_dash: DASHES.dash }),
          ];
        });
        // (Where its loop gain has a pole or a zero in the right half plane: a mark on the
        // line of 0 dB, at its frequency, a triangle that points down at it for a pole, a
        // circle for a zero; of the transfer function's colour, with a light rim. In the
        // magnitude's part only, under the curves (see makeLines). It stays that many pixels over
        // the line: told again when the view is another size.)
        pane.roots = systems.map((sys) => {
          if (at.has(sys) && pane.roots && pane.roots[at.get(sys)]) return pane.roots[at.get(sys)];
          const rh = rightHalf(sys),
            of = (list, marker) => {
              const source = new Bokeh.ColumnDataSource({ data: { x: [], y: [] } });
              const line = pane.fig.scatter(
                { field: "x" },
                { field: "y" },
                {
                  source,
                  marker,
                  size: ROOT_MARK,
                  fill_color: sys.color,
                  line_color: themeColor("--text-1"),
                  line_width: 1,
                },
              );
              const dim = line.glyph.clone();
              dim.line_alpha = DIM;
              dim.fill_alpha = DIM;
              line.muted_glyph = dim;
              return { list, source, line, of: "", y: NaN };
            };
          return {
            unstable: of(rh.poles, "inverted_triangle"),
            nonminimum: of(rh.zeros, "circle"),
          };
        });
        continue;
      }
      pane.lines = systems.map((sys) => {
        if (at.has(sys)) return pane.lines[at.get(sys)];
        const props = {
          line_color: sys.color,
          line_width: sys.width,
          line_dash: DASHES[sys.style],
        };
        const l = addLine(pane, { x: [], y: [] }, props);
        // (The Nyquist plot's other half, for negative frequencies: the same line, fainter.)
        if (g.type === "nyq")
          l.mirror = addLine(pane, { x: [], y: [] }, { ...props, line_alpha: 0.45 });
        return l;
      });
      // The Bode plot's margins, of each: where they are measured, from the line they are
      // measured from to the curve, drawn as a measure is on a drawing, not as a curve: all
      // of them thin and in sparse dots, the one that counts (the smallest: the one of the
      // panel's table) dashed, with a short bar across each end.
      if (g.type === "bode") {
        const mark = (props) => {
          const source = new Bokeh.ColumnDataSource({ data: { x: [], y0: [], y1: [] } });
          const line = pane.fig.segment(
            { field: "x" },
            { field: "y0" },
            { field: "x" },
            { field: "y1" },
            { source, ...props },
          );
          dimmable(line, props.line_alpha);
          return { source, line };
        };
        const caps = (props) => {
          const source = new Bokeh.ColumnDataSource({ data: { x: [], y: [] } });
          const line = pane.fig.scatter(
            { field: "x" },
            { field: "y" },
            { source, marker: "dash", size: 11, ...props },
          );
          dimmable(line);
          return { source, line };
        };
        pane.marks = systems.map(
          (sys) =>
            (at.has(sys) && pane.marks && pane.marks[at.get(sys)]) || {
              all: mark({
                line_color: sys.color,
                line_width: 1,
                line_alpha: 0.8,
                line_dash: { value: [1.5, 5] },
                line_cap: "round",
              }),
              main: mark({ line_color: sys.color, line_width: 1.5, line_dash: { value: [5, 3] } }),
              caps: caps({ line_color: sys.color, line_width: 1.5 }),
            },
        );
        g.marked = "";
      }
    }
  makeLocusLines();
}

// The root locus is of one transfer function, the one chosen in the list (or the first that
// has one): a line for each of its branches, each in a colour of its own, from a pole (a
// cross) to a zero (a ring) of that colour. The two branches from a pair of complex poles
// have one colour, the lower one in dots.
// (The one chosen in the list, else the last that Julia said, else the first that has one.)
// (Of the one that the list chose, `session.locus`: "" is none, said there; else of the one
// that Julia asked for; else, only while the root locus shows, of the first that has one,
// so that the plot is not empty. With the plot away and nothing asked, it is of none.)
// (Each root locus plot is of one, its own: the one that was carried onto it,
// `session.loci` by the plot's name, "" for none. The first of them, with nothing said, is
// of the one that Julia asked for, else of the first that shows and has one, so that the
// plot is not empty. One that the eye hides has no root locus either.)
const locusSaid = (plot) => {
  const said = session.loci[plot],
    can = (s) => s.listed && s.locus;
  if (said === "") return null;
  const named = typeof said === "string" ? systems.find((s) => can(s) && s.label === said) : null;
  return (
    named ||
    systems
      .filter((s) => can(s) && ((plot === "rl" && s.wantsLocus) || declaredIn(s).includes(plot)))
      .pop() ||
    null
  );
};
const locusOf = (plot) => {
  if (preview && preview.plot === plot && preview.sys.locus) return preview.sys;
  const sys =
    locusSaid(plot) ||
    (plot === "rl" && session.loci.rl !== ""
      ? systems.find((s) => s.listed && s.locus && isShown(s))
      : null);
  return sys && isShown(sys) && !hidAt(sys, plot) ? sys : null;
};
// (The root locus plots that are of it, shown or not.)
const lociOf = (sys) =>
  [...new Set(["rl", ...Object.keys(session.loci), ...declaredIn(sys)])].filter(
    (plot) => typeOf(plot) === "rl" && locusSaid(plot) === sys,
  );
function makeLocusLines() {
  return together(() => {
    for (const g of ofType("rl")) makeLocusLinesOf(g);
  });
}
// (How the branches of a root locus look: the colour of each, and whether it is in dots.
// `before`: the poles and colours that it had, before a parameter's value was another: a
// pole, or a pair of them, keeps the colour of the nearest one there was, so that the colours
// stay where the poles were found in another order.)
function locusLooks(L, before) {
  const cat = (i) => cssColor(themeColor(`--cat-${(i % CATS) + 1}`));
  // (A branch starts at the pole of its number, if there are as many poles as branches.)
  const colors = new Array(L.n).fill(null),
    dotted = new Array(L.n).fill(false);
  let next = 0;
  for (let i = 0; i < L.n; i++) {
    if (colors[i]) continue;
    colors[i] = cat(next++);
    const p = L.start && L.poles[i];
    if (!p || p[1] === 0) continue;
    let pair = -1,
      best = 1e-6 * L.scale;
    for (let j = i + 1; j < L.n; j++) {
      const d = Math.hypot(L.poles[j][0] - p[0], L.poles[j][1] + p[1]);
      if (!colors[j] && d < best) {
        best = d;
        pair = j;
      }
    }
    if (pair < 0) continue;
    colors[pair] = colors[i];
    dotted[p[1] > 0 ? pair : i] = true;
  }
  if (before && L.start && before.poles.length === L.n) keptColors(colors, L.poles, before, cat);
  return { colors, dotted };
}
// The colours of the poles' branches, each group of one colour (a pole, a pair) the colour of
// the nearest group of the same size that there was, nearest first; those left the colours
// that no other has, in order.
function keptColors(colors, poles, before, cat) {
  const groups = (cols, roots) => {
    const by = new Map();
    cols.forEach((c, i) => by.set(c, [...(by.get(c) || []), i]));
    return [...by.values()].map((ix) => {
      const r = roots[ix.find((i) => roots[i][1] >= 0) ?? ix[0]];
      return { ix, at: [r[0], Math.abs(r[1])] };
    });
  };
  const now = groups(colors, poles),
    was = groups(before.colors, before.poles),
    pairs = [];
  now.forEach((a, i) =>
    was.forEach((b, j) => {
      if (a.ix.length === b.ix.length)
        pairs.push([Math.hypot(a.at[0] - b.at[0], a.at[1] - b.at[1]), i, j]);
    }),
  );
  pairs.sort((a, b) => a[0] - b[0]);
  const given = new Array(now.length).fill(null),
    taken = new Set(),
    used = new Set();
  for (const [, i, j] of pairs) {
    const c = before.colors[was[j].ix[0]];
    if (given[i] !== null || taken.has(j) || used.has(c)) continue;
    given[i] = c;
    taken.add(j);
    used.add(c);
  }
  let k = 0;
  now.forEach((g, i) => {
    if (given[i] === null) {
      while (used.has(cat(k)) && k < 64) k++;
      given[i] = cat(k);
      used.add(given[i]);
    }
    for (const ix of g.ix) colors[ix] = given[i];
  });
}
// A root locus that took long to follow, as one with a breakaway point can (and one of that
// many points takes long to draw as well), is not followed again with every frame while a
// slider is moved, but as often as `due` says: meanwhile it stays as it was. `took`: how long
// the last one did, in ms.
const LOCUS_SLOW = 8;
const locusWaits = (rl) =>
  PARAMS.moving &&
  !!rl.sys &&
  !!rl.sets &&
  rl.took > LOCUS_SLOW &&
  rl.followed !== rl.sys.rev &&
  !due(rl);
// The root locus of one that has other numbers now (a parameter's value is another): its
// lines stay, where it has as many branches as before, each as it was; only where its poles
// and zeros are is told. Else they are made again.
function relocus(rl) {
  const sys = rl.sys,
    L = sys.locus,
    looks = L ? locusLooks(L, rl.had) : null;
  if (
    !L ||
    !rl.poles ||
    JSON.stringify(looks) !== rl.looks ||
    L.poles.length !== rl.poles.data.x.length ||
    L.zeros.length !== rl.zeros.data.x.length
  ) {
    makeLocusLinesOf(rl);
    return;
  }
  rl.rev = sys.rev;
  rl.had = { sys, poles: L.poles, colors: looks.colors };
  const xy = (roots) => ({ x: roots.map((r) => r[0]), y: roots.map((r) => r[1]) });
  rl.poles.data = { ...xy(L.poles), color: rl.poles.data.color };
  rl.zeros.data = { ...xy(L.zeros), color: rl.zeros.data.color };
}
function makeLocusLinesOf(rl) {
  const pane = rl.panes[0],
    sys = locusOf(rl.name);
  const old = new Set((rl.branches || []).map((l) => l.line).concat(rl.marks || []));
  if (old.size) pane.fig.renderers = pane.fig.renderers.filter((r) => !old.has(r));
  // (Its points are to be worked out again: `drawn` is of the lines that were.)
  rl.sys = sys;
  rl.rev = sys ? sys.rev : undefined;
  rl.poles = null;
  rl.branches = [];
  rl.marks = [];
  rl.sets = null;
  rl.drawn = null;
  rl.el.querySelector(".of").textContent = sys ? sys.label : "";
  const hint = rl.el.querySelector(".hint");
  if (hint.hidden !== !!sys) hint.hidden = !!sys;
  if (!sys) return;
  // (Of the same transfer function as before, with other numbers: the colours that it had.)
  const L = sys.locus,
    looks = locusLooks(L, rl.had && rl.had.sys === sys ? rl.had : null),
    { colors, dotted } = looks;
  rl.looks = JSON.stringify(looks);
  rl.had = { sys, poles: L.poles, colors };
  rl.colors = colors;
  rl.branches = colors.map((color, i) =>
    addLine(
      pane,
      { x: [], y: [] },
      { line_color: color, line_width: sys.width, line_dash: dotted[i] ? DASHES.dot : [] },
    ),
  );
  const marks = (roots, color, props) => {
    const source = new Bokeh.ColumnDataSource({
      data: { x: roots.map((r) => r[0]), y: roots.map((r) => r[1]), color },
    });
    rl.marks.push(
      pane.fig.scatter(
        { field: "x" },
        { field: "y" },
        { source, line_color: { field: "color" }, line_width: 2, ...props },
      ),
    );
    return source;
  };
  rl.poles = marks(
    L.poles,
    L.poles.map((_, i) => (L.start ? colors[i] : sys.color)),
    { marker: "x", size: 10 },
  );
  rl.zeros = marks(
    L.zeros,
    L.zeros.map(() => sys.color),
    { marker: "circle", size: 9, fill_color: null },
  );
}
// A transfer function into the time responses, or out of them.
function setMargined(sys, on) {
  if (on === sys.wantsMargins) delete session.margins[sys.label];
  else session.margins[sys.label] = on;
  saveSession();
  showList();
  invalidate();
}
function setTimed(sys, on) {
  flag(session.time, sys, on, sys.wantsTime);
  changed();
}
// A transfer function into the sensitivity plot, or out of it.
function setSensed(sys, on, plot = "sens") {
  setPart(sys, plot, on);
}
// (What the list says, kept only where it is not what Julia said.)
const flag = (map, sys, on, wants) => {
  if (on === wants) delete map[sys.label];
  else map[sys.label] = on;
};
function setParts(sys, parts) {
  const those = [...new Set(parts)].filter(isPlot).sort((a, b) => plotOrder(a) - plotOrder(b));
  if (
    those.join() ===
    sentParts(sys)
      .sort((a, b) => plotOrder(a) - plotOrder(b))
      .join()
  )
    delete session.plots[sys.label];
  else session.plots[sys.label] = those;
}
// (After any of that: the plots that are fitted follow.)
// (In no plot at all: in none by its name, with no time response, and no root locus is of it.)
// (What the list's eye says: shown, and in a plot. One that is in none has nothing to show
// until it is carried onto a plot, whatever the eye was.)
const visible = (sys) => isShown(sys) && !nowhere(sys);
const nowhere = (sys) =>
  !partsOf(sys).length && !(timeOn(sys) && curvesOf(sys).length > 0) && !lociOf(sys).length;
function changed() {
  // (One that is in no plot has its eye closed in the list: see `visible`.)
  if (focused && !isShown(focused)) setFocus(null);
  saveSession();
  showList();
  for (const g of groups) if (g.auto && laidOut(g)) g.fit();
  invalidate();
}
// A transfer function carried from the list onto a plot shows in it. One that was hidden
// shows in that plot alone; the root locus is of it.
// (In that plot only: the other plots, also those of its type, are left as they are.)
function putIn(sys, plot) {
  // (Which of its time responses: the dialog asks.)
  if (kindOf(plot)) {
    wiresDialog(sys, plot);
    return;
  }
  const locus = typeOf(plot) === "rl";
  if (locus && !sys.locus) return;
  // (One that was hidden for now shows again, where it was and here.)
  if (!isShown(sys)) flag(session.shown, sys, true, !sys.hidden);
  if (hidAt(sys, plot))
    setHid(
      sys,
      hidIn(sys).filter((q) => q !== plot),
    );
  if (!locus) setParts(sys, [...partsOf(sys), plot]);
  // (The root locus of that plot is of it, in the place of the one it was of.)
  if (locus) {
    setLocus(sys, plot);
    return;
  }
  changed();
}
// Which time responses of one show: asked in a dialog, as a node editor has it. The inputs
// of its closed loop are on the left, the outputs on the right: a link dragged from one to
// one of the other side (or clicked, one then the other) is that response, and a link
// clicked is taken away. The open loop's is a choice of its own, and so is the controller K.
// `plot`: the time response it was carried onto, if it was (it is then shown, if it was not).
function wiresDialog(sys, plot) {
  if (document.querySelector("dialog[open]")) return;
  // (The open loop's response, or the closed loop's: those linked in the node editor.)
  // (Asked for one plot over time, `plot`, it is of the responses in that plot; else of all.)
  const here = kindOf(plot) ? plot : null,
    all = wiresOf(sys);
  const now = here && !timeOn(sys) ? { k: all.k, pairs: [], at: {} } : all,
    inHere = (key) => !here || placesOf(now, key).includes(here);
  const pairs = new Set(now.pairs.filter((key) => key !== "open" && inHere(key)));
  let k = controllerOf(sys, now.k) ? now.k : null,
    closed = pairs.size > 0 || !sys.time;
  const box = el("dialog", "dialog wires-dialog"),
    form = el("form");
  form.method = "dialog";
  const head = el("h2");
  head.innerHTML = ui.lineIcon(KIND_ICONS[kindOf(plot) || prefs.kind], 18) + "<span></span>";
  head.lastChild.textContent = here
    ? `${titleOf(here)} for ${sys.label}`
    : `Time Responses of ${sys.label}`;
  const say = el("p", "say");
  // Open or closed loop; of the closed loop, the controller.
  const ks = systems.filter((o) => o !== sys && o.rational);
  const kRow = el("div"),
    kName = el("span", "lbl", "Controller K"),
    kPick = el("span");
  const loopRow = el("div"),
    loopSeg = el("span", "seg");
  loopRow.append(el("span", "lbl", "Loop"), loopSeg);
  const loopBtn = (label, on, tip) => {
    const b = el("button", "", label);
    b.type = "button";
    b.dataset.label = label;
    b.dataset.tip = tip;
    b.onclick = () => {
      closed = on;
      draft = null;
      refresh();
    };
    return b;
  };
  const openBtn = loopBtn(
    "Open Loop",
    false,
    `The response of ${sys.label} itself, without feedback`,
  );
  const closedTip = `Responses of a feedback loop around ${sys.label}, from an input to an output`;
  const closedBtn = loopBtn("Closed Loop", true, closedTip);
  loopSeg.append(openBtn, closedBtn);
  kRow.append(kName, kPick);
  const picker = ui.dropdown(kPick, {
    label: "Controller K",
    most: 5,
    face: () => ({
      html: el("span", "", k || "1 (none)").outerHTML,
      tip: `The controller in the loop with ${sys.label}`,
    }),
    items: () => [
      {
        label: "1 (none)",
        selected: !k,
        run: () => {
          k = null;
          refresh();
        },
      },
      ...ks.map((o) => ({
        label: o.label,
        selected: k === o.label,
        run: () => {
          k = o.label;
          refresh();
        },
      })),
    ],
  });
  const pairsBox = el("div", "pairs");
  pairsBox.append(loopRow, kRow);
  // The nodes, and the links between them.
  const graph = el("div", "wires"),
    lines = document.createElementNS(SVG, "svg"),
    ins = el("div", "col in"),
    outs = el("div", "col out");
  lines.setAttribute("class", "links");
  graph.append(lines, ins, outs);
  const node = ([id, name, sym], side) => {
    const b = el("button", "node " + side);
    b.type = "button";
    b.dataset.id = id;
    b.innerHTML = `<span class="sym"></span><span class="name"></span><span class="port"></span>`;
    b.querySelector(".sym").textContent = sym;
    b.querySelector(".name").textContent = name;
    return b;
  };
  for (const x of INPUTS) ins.append(node(x, "in"));
  for (const x of OUTPUTS) outs.append(node(x, "out"));
  const note = el("p", "note problem");
  const buttons = el("div", "buttons"),
    cancel = el("button", "", "Cancel"),
    clear = el("button", "", "Clear"),
    go = el("button", "primary");
  cancel.type = "button";
  clear.type = "button";
  go.type = "submit";
  const goIcon = ui.lineIcon(KIND_ICONS[kindOf(plot) || prefs.kind]);
  go.innerHTML = goIcon + "<span>Show</span>";
  // (With every link taken away, it takes those that show out of the plots: if any do.)
  const had = timeOn(sys) && curvesOf(sys).some((c) => inHere(c.key));
  clear.dataset.tip = "Remove every link";
  buttons.append(clear, cancel, go);
  form.append(head, say, pairsBox, graph, note, buttons);
  box.append(form);
  document.body.append(box);
  // Where a node's port is, in the graph.
  const port = (b) => {
    const g = graph.getBoundingClientRect(),
      r = b.querySelector(".port").getBoundingClientRect();
    return [r.left + r.width / 2 - g.left, r.top + r.height / 2 - g.top];
  };
  const curve = ([x1, y1], [x2, y2]) => {
    const d = Math.max(40, Math.abs(x2 - x1) / 2);
    return `M${x1} ${y1}C${x1 + d} ${y1} ${x2 - d} ${y2} ${x2} ${y2}`;
  };
  const nodeOf = (side, id) => graph.querySelector(`.node.${side}[data-id="${id}"]`);
  let draft = null;
  function refresh() {
    picker && picker.show && picker.show();
    openBtn.setAttribute("aria-pressed", !closed);
    closedBtn.setAttribute("aria-pressed", closed);
    openBtn.disabled = !sys.time;
    closedBtn.disabled = !hasLoop(sys, null);
    // (Why there is no closed loop to choose, where there is none: it says so.)
    const R = sys.rational,
      why = !closedBtn.disabled
        ? ""
        : !R
          ? "it was sent as samples"
          : R.z.length > R.p.length
            ? "it has more zeros than poles"
            : "its closed loop could not be worked out";
    closedBtn.dataset.tip = why ? `Not available for ${sys.label}: ${why}` : closedTip;
    // (Of the open loop, nothing more to choose.)
    kRow.hidden = graph.hidden = clear.hidden = !closed;
    say.textContent = closed
      ? "Drag from an input to an output to plot its response. Click a link to remove it."
      : `The response of ${sys.label} itself, without feedback.${why ? ` The closed loop's responses are not available: ${why}.` : ""}`;
    const none = closed && !pairs.size;
    go.disabled = none && !had;
    if (go.classList.contains("danger") !== (none && had)) {
      go.className = none && had ? "danger" : "primary";
      go.innerHTML =
        none && had
          ? ui.lineIcon(X_ICON) + "<span>Remove All</span>"
          : goIcon + "<span>Show</span>";
    }
    const K = controllerOf(sys, k),
      can = (key) => !!responseOf(sys, K, key);
    lines.textContent = "";
    if (!closed) {
      note.textContent = "";
      return;
    }
    const g = graph.getBoundingClientRect();
    lines.setAttribute("width", g.width);
    lines.setAttribute("height", g.height);
    for (const key of RESPONSES.slice(1)) {
      if (!pairs.has(key)) continue;
      const [i, o] = key.split(":"),
        d = curve(port(nodeOf("in", i)), port(nodeOf("out", o)));
      const seen = document.createElementNS(SVG, "path"),
        hit = document.createElementNS(SVG, "path");
      seen.setAttribute("d", d);
      seen.setAttribute("class", "link" + (can(key) ? "" : " cannot"));
      hit.setAttribute("d", d);
      hit.setAttribute("class", "hit");
      hit.dataset.tip = `${responseName(key)}: click to remove`;
      hit.onpointerenter = () => seen.classList.add("going");
      hit.onpointerleave = () => seen.classList.remove("going");
      hit.onclick = () => {
        pairs.delete(key);
        ui.tip.hide && ui.tip.hide();
        refresh();
      };
      lines.append(seen, hit);
    }
    if (draft) {
      const p = document.createElementNS(SVG, "path");
      const a = port(draft.from),
        b = draft.to ? port(draft.to) : draft.at;
      p.setAttribute("d", draft.from.classList.contains("in") ? curve(a, b) : curve(b, a));
      p.setAttribute("class", "link draft");
      lines.append(p);
    }
    for (const b of graph.querySelectorAll(".node")) {
      const id = b.dataset.id,
        side = b.classList.contains("in") ? "in" : "out";
      b.classList.toggle(
        "linked",
        [...pairs].some((key) => key !== "open" && key.split(":")[side === "in" ? 0 : 1] === id),
      );
      b.classList.toggle("armed", !!draft && draft.from === b);
      b.classList.toggle("target", !!draft && draft.to === b);
      b.dataset.tip =
        side === "in"
          ? `Drag to an output to plot the response to ${b.querySelector(".name").textContent}`
          : `Drag to an input to plot the ${b.querySelector(".name").textContent} it gives`;
    }
    const bad = [...pairs].filter((key) => !can(key));
    note.textContent = bad.length
      ? `${bad.map(responseName).join(", ")}: not a time response that can be worked out${K || sys.rational ? "" : ` (${sys.label} is not rational)`}`
      : "";
  }
  // A link: dragged from a node to one of the other side, or clicked on one then the other.
  const link = (a, b) => {
    const [i, o] = a.classList.contains("in") ? [a, b] : [b, a];
    pairs.add(`${i.dataset.id}:${o.dataset.id}`);
  };
  graph.addEventListener("pointerdown", (e) => {
    const b = e.target.closest(".node");
    if (!b || e.button !== 0) return;
    e.preventDefault();
    if (
      draft &&
      !draft.moved &&
      draft.from !== b &&
      draft.from.classList.contains("in") !== b.classList.contains("in")
    ) {
      link(draft.from, b);
      draft = null;
      refresh();
      return;
    }
    const g = graph.getBoundingClientRect(),
      x0 = e.clientX,
      y0 = e.clientY;
    draft = { from: b, to: null, at: [e.clientX - g.left, e.clientY - g.top], moved: false };
    graph.setPointerCapture(e.pointerId);
    const move = (m) => {
      if (Math.hypot(m.clientX - x0, m.clientY - y0) > 4) draft.moved = true;
      draft.at = [m.clientX - g.left, m.clientY - g.top];
      const under = document.elementFromPoint(m.clientX, m.clientY),
        t = under && under.closest(".node");
      draft.to = t && t.classList.contains("in") !== b.classList.contains("in") ? t : null;
      refresh();
    };
    const up = () => {
      graph.removeEventListener("pointermove", move);
      graph.removeEventListener("pointerup", up);
      if (draft.to) {
        link(draft.from, draft.to);
        draft = null;
      } else if (draft.moved) draft = null; // (let go elsewhere: no link; a click arms it)
      refresh();
    };
    graph.addEventListener("pointermove", move);
    graph.addEventListener("pointerup", up);
    refresh();
  });
  box.addEventListener(
    "keydown",
    (e) => {
      if (e.key === "Escape" && draft) {
        e.preventDefault();
        draft = null;
        refresh();
      }
    },
    true,
  );
  clear.onclick = () => {
    pairs.clear();
    draft = null;
    refresh();
  };
  cancel.onclick = () => box.close("");
  form.onsubmit = (e) => {
    e.preventDefault();
    box.close("ok");
  };
  box.onclose = () => {
    ui.tip.hide && ui.tip.hide();
    box.remove();
    if (box.returnValue !== "ok") return;
    const list = closed ? RESPONSES.filter((key) => pairs.has(key)) : ["open"],
      wants = sys.wantsWires || {};
    // (Where each is: those that stay, where they were; a new one in this plot, or, asked
    // for none, in the first of each kind; one taken out of this plot stays in the others.)
    const at = {},
      keep = new Set(list);
    if (here)
      for (const key of now.pairs) {
        const those = placesOf(now, key).filter((p) => p !== here || keep.has(key));
        if (those.length) {
          keep.add(key);
          at[key] = those;
        }
      }
    for (const key of list) {
      if (!now.pairs.includes(key)) {
        if (here) at[key] = [here];
      } else if (here) at[key] = [...new Set([...placesOf(now, key), here])];
      else if (Array.isArray(now.at[key])) at[key] = now.at[key];
    }
    const every = RESPONSES.filter((key) => keep.has(key));
    if (
      !Object.keys(at).length &&
      (k || null) === (wants.k || null) &&
      every.join() === (wants.pairs || [sys.time || !sys.rational ? "open" : "yc:y"]).join()
    )
      delete session.wires[sys.label];
    else session.wires[sys.label] = { k, pairs: every, at };
    if (plot && !isShown(sys) && list.length) flag(session.shown, sys, true, !sys.hidden);
    flag(session.time, sys, every.length > 0, sys.wantsTime);
    changed();
  };
  box.showModal();
  refresh();
  go.focus();
}

// Another transfer function for the root locus: all of it in view.
function setLocus(sys, plot = "rl") {
  // (Without one: the root locus of that plot is of none.)
  if (sys && !sys.locus) return;
  session.loci[plot] = sys ? sys.label : "";
  const g = groups.find((o) => o.name === plot);
  if (g) g.auto = true;
  makeLocusLines();
  changed();
}

// Fit the view of a plot to its curves again: all of them, as far as they are of interest.
const decade = (v, up) =>
  Math.pow(10, up ? Math.ceil(Math.log10(v) - 1e-9) + 1 : Math.floor(Math.log10(v) + 1e-9) - 1);
function bodeSpan(shown) {
  const f = prefs.hz ? TAU : 1;
  if (!shown.length) return [0.1, 10];
  return [
    decade(Math.min(...shown.map((s) => s.span[0])) / f, false),
    decade(Math.max(...shown.map((s) => s.span[1])) / f, true),
  ];
}
const padded = (lo, hi, least, by = 0.07) => {
  if (!(lo <= hi)) {
    lo = -least / 2;
    hi = least / 2;
  }
  if (hi - lo < least) {
    const m = (lo + hi) / 2;
    lo = m - least / 2;
    hi = m + least / 2;
  }
  const pad = (hi - lo) * by;
  return [lo - pad, hi + pad];
};
// (A delay turns the phase without end: only so many turns of it, from its highest, are fitted.)
const TURNS = 3;
// What of y the curves in a pane's view need (as a fit has it, of what is in view from left
// to right only): of the Bode plot's gain or phase, and of a time response. Nothing, with
// no curve in view.
function followBode(pane) {
  const bode = pane.group,
    phase = pane === bode.panes[1],
    x0 = pane.xr.start,
    x1 = pane.xr.end;
  let lo = Infinity,
    hi = -Infinity;
  // (Of the one held in view only, if it is in this plot and the option says so.)
  const only =
    aimed(bode.name) ||
    (focused && option("focusY") && inPlot(focused, bode.name) ? focused : null);
  // (The sensitivity plot: S and T of each, two lines; its magnitude as its fit has it, down
  // to −80 dB, and −20 to 6 dB in it at least, `fitFrequency`.)
  const sens = bode.type === "sens",
    each = sens ? 2 : 1;
  systems.forEach((sys, i) => {
    if (!inPlot(sys, bode.name) || (only && sys !== only)) return;
    for (let k = 0; k < each; k++) {
      const line = pane.lines[each * i + k];
      if (!line || (sens && !line.line.visible)) continue;
      const { x, y } = line.source.data;
      for (let j = 0; j < x.length; j++) {
        const v = y[j];
        if (x[j] < x0 || x[j] > x1 || !Number.isFinite(v)) continue;
        if (v < lo) lo = v;
        if (v > hi) hi = v;
      }
    }
  });
  if (!(lo <= hi)) return null;
  if (!phase && sens)
    return padded(Math.min(Math.max(lo, -80), -20), Math.max(Math.min(hi, 400), 6), 20);
  if (!phase)
    return padded(Math.max(Math.min(lo, 400), -400), Math.min(Math.max(hi, -400), 400), 20);
  lo = Math.max(lo, hi - TURNS * 360);
  return padded(Math.floor((lo + 1e-6) / 45) * 45, Math.ceil((hi - 1e-6) / 45) * 45, 90);
}
function followTime(pane) {
  const x0 = pane.xr.start,
    x1 = pane.xr.end;
  let lo = Infinity,
    hi = -Infinity,
    some = false;
  if (!pane.curves) return null;
  const lines = [...pane.curves.values()],
    only =
      focused && option("focusY") && lines.some((l) => l.on && l.sys === focused) ? focused : null;
  for (const l of lines) {
    if (!l.on || !l.points || (only && l.sys !== only)) continue;
    const { t, y } = l.points;
    for (let j = 0; j < t.length; j++) {
      const v = y[j];
      if (t[j] < x0 || t[j] > x1 || !Number.isFinite(v)) continue;
      some = true;
      if (v < lo) lo = v;
      if (v > hi) hi = v;
    }
  }
  if (!some) return null;
  // (Of the responses only: what goes in would keep a small one from showing.)
  return padded(lo, hi, 1e-9 + 1e-3 * Math.max(Math.abs(lo), Math.abs(hi), 1e-300), 0.08);
}
const fitBode = (g) => fitFrequency(g, fittedIn(g.name), fittedIn(g.name), 400);
// (Of the sensitivities: the frequencies of their loops; how small S is far down is not of
// interest beyond a point.)
const fitSens = (g) => {
  const loops = fittedIn(g.name);
  fitFrequency(
    g,
    loops,
    loops.flatMap((sys) => [sensOf(sys).s, sensOf(sys).t]),
    80,
  );
};
function fitFrequency(g, loops, curves, deep) {
  const [x0, x1] = bodeSpan(loops),
    f = prefs.hz ? TAU : 1;
  let m0 = Infinity,
    m1 = -Infinity,
    p0 = Infinity,
    p1 = -Infinity;
  for (const sys of curves) {
    const us = grid(x0 * f, x1 * f, 600, sys.crit);
    for (let i = 0; i < us.length; i++) {
      sys.at(Math.exp(us[i]));
      const m = LM * DB,
        p = PH * DEG;
      if (Number.isFinite(m)) {
        m0 = Math.min(m0, Math.max(m, -deep));
        m1 = Math.max(m1, Math.min(m, 400));
      }
      if (Number.isFinite(p)) {
        p0 = Math.min(p0, p);
        p1 = Math.max(p1, p);
      }
    }
  }
  p0 = Math.max(p0, p1 - TURNS * 360);
  if (p0 <= p1) {
    p0 = Math.floor((p0 + 1e-6) / 45) * 45;
    p1 = Math.ceil((p1 - 1e-6) / 45) * 45;
  }
  if (g.type === "sens" && m0 <= m1) {
    m0 = Math.min(m0, -20);
    m1 = Math.max(m1, 6);
  }
  g.panes[0].set(x0, x1, ...padded(m0, m1, 20));
  g.panes[1].set(x0, x1, ...padded(p0, p1, 90));
}
// (The same scale along both axes, for the frame that the plot has now: the smaller of the
// two is made longer about its middle.)
function squared(pane, x0, x1, y0, y1) {
  const fr = pane.frame();
  if (!fr) return [x0, x1, y0, y1];
  const sx = (x1 - x0) / fr.width,
    sy = (y1 - y0) / fr.height;
  if (sx > sy) {
    const m = (y0 + y1) / 2,
      h = (sx * fr.height) / 2;
    return [x0, x1, m - h, m + h];
  }
  const m = (x0 + x1) / 2,
    h = (sy * fr.width) / 2;
  return [m - h, m + h, y0, y1];
}
// The box of a transfer function's Nyquist curve, of 2000 points: kept by the transfer
// function, for its numbers (`rev`), as a plot that is fitted is fitted again with every
// frame while it is given another size (`resized`).
const NYQUIST_BOX = new WeakMap();
function nyquistBox(sys, mirror) {
  const key = `${sys.rev}|${mirror}`,
    kept = NYQUIST_BOX.get(sys);
  if (kept && kept.key === key) return kept.box;
  let x0 = Infinity,
    x1 = -Infinity,
    y0 = Infinity,
    y1 = -Infinity;
  const us = grid(sys.span[0] / 1e3, sys.span[1] * 1e3, 2000, sys.crit),
    most = sys.unbounded ? Math.log(3) : 600;
  for (let i = 0; i < us.length; i++) {
    sys.at(Math.exp(us[i]));
    if (!(LM <= most) || !Number.isFinite(PH)) continue;
    const r = Math.exp(LM),
      x = r * Math.cos(PH),
      y = r * Math.sin(PH);
    x0 = Math.min(x0, x);
    x1 = Math.max(x1, x);
    y0 = Math.min(y0, y, mirror ? -y : y);
    y1 = Math.max(y1, y, mirror ? -y : y);
  }
  const box = [x0, x1, y0, y1];
  NYQUIST_BOX.set(sys, { key, box });
  return box;
}
function fitNyquist(nyq) {
  const mirror = option("mirror", nyq.name);
  // The point -1 and the origin always show. A curve that goes off without end (a pole on
  // the imaginary axis) counts only as far as a few units from the origin.
  let x0 = -1,
    x1 = 0,
    y0 = 0,
    y1 = 0;
  for (const sys of fittedIn(nyq.name)) {
    const [a0, a1, b0, b1] = nyquistBox(sys, mirror);
    x0 = Math.min(x0, a0);
    x1 = Math.max(x1, a1);
    y0 = Math.min(y0, b0);
    y1 = Math.max(y1, b1);
  }
  // (With nothing in it: all of the unit circle, about the origin.)
  if (!fittedIn(nyq.name).length) {
    x0 = -1;
    x1 = 1;
    y0 = -1;
    y1 = 1;
  }
  const pane = nyq.panes[0];
  pane.set(...squared(pane, ...padded(x0, x1, 0.5, 0.1), ...padded(y0, y1, 0.5, 0.1)));
}
// The Nichols chart is fitted about the critical point that the loops pass: the turn of the
// phase about it (−180° of it to each side), and the gain to ±60 dB, as far as the curves
// are there. So a delay, which turns the phase on and on, or a gain that falls without end,
// does not make the part by the critical point small. Which critical point is a loop's:
// the one its phase is nearest to where its gain crosses 0 dB (or, if it never does, where
// its gain is nearest to that).
const NICHOLS_FIT = { turn: 180, gain: 60 };
function fitNichols(nic) {
  let x0 = Infinity,
    x1 = -Infinity,
    y0 = Infinity,
    y1 = -Infinity;
  for (const sys of fittedIn(nic.name)) {
    const us = grid(decade(sys.span[0], false), decade(sys.span[1], true), 1200, sys.crit),
      found = [];
    let turn = NaN,
      off = Infinity,
      least = Infinity,
      px = NaN,
      py = NaN;
    for (let i = 0; i < us.length; i++) {
      sys.at(Math.exp(us[i]));
      const x = PH * DEG,
        y = LM * DB;
      if (!Number.isFinite(y) || !Number.isFinite(x)) continue;
      found.push(x, y);
      // (A crossing of 0 dB between the point before and this one: how far its phase is
      // from a critical point. Without one, the point nearest to 0 dB counts.)
      if (px === px && py < 0 !== y < 0) {
        const xc = px + ((x - px) * py) / (py - y),
          k = Math.round((xc + 180) / 360),
          d = Math.abs(xc + 180 - 360 * k);
        if (d < off) {
          off = d;
          turn = k;
        }
      } else if (off === Infinity && Math.abs(y) < least) {
        least = Math.abs(y);
        turn = Math.round((x + 180) / 360);
      }
      px = x;
      py = y;
    }
    if (turn !== turn) continue;
    const c = -180 + 360 * turn,
      lo = c - NICHOLS_FIT.turn,
      hi = c + NICHOLS_FIT.turn;
    for (let i = 0; i < found.length; i += 2) {
      if (found[i] < lo || found[i] > hi) continue;
      x0 = Math.min(x0, found[i]);
      x1 = Math.max(x1, found[i]);
      y0 = Math.min(y0, Math.max(found[i + 1], -NICHOLS_FIT.gain));
      y1 = Math.max(y1, Math.min(found[i + 1], NICHOLS_FIT.gain));
    }
    // (With the critical point and the margins that a loop should keep about it.)
    x0 = Math.min(x0, c - 1.5 * prefs.need.pm);
    x1 = Math.max(x1, c + 1.5 * prefs.need.pm);
    y0 = Math.min(y0, -1.5 * prefs.need.gm);
    y1 = Math.max(y1, 1.5 * prefs.need.gm);
  }
  if (!(x0 <= x1)) {
    x0 = -270;
    x1 = -90;
    y0 = -40;
    y1 = 40;
  }
  nic.panes[0].set(...padded(x0, x1, 90), ...padded(y0, y1, 20));
}
// A time response: from the start to where the slowest of them has done what it does.
function fitTime(g) {
  const those = tracesIn(g);
  let y0 = 0,
    y1 = 0;
  const curves = those.map((r) => r.c);
  // (How long a time the responses take, `g.found`: worked out when it is first asked for,
  // as its settings say how long a time it is of where they say so. That can be a run
  // through time of tens of milliseconds.)
  const found = () => {
    let most = 0;
    for (const c of curves) most = Math.max(most, horizonOf(c.T, g.time));
    return most > 0 ? most : 10;
  };
  const kept = (v) =>
    Object.defineProperty(g, "found", { value: v, writable: true, configurable: true });
  Object.defineProperty(g, "found", {
    configurable: true,
    get: () => (kept(found()), g.found),
    set: kept,
  });
  const end = session.span[g.name] > 0 ? session.span[g.name] : g.found;
  showSettings(g);
  for (const c of curves) {
    const pts = timePoints(c.T, g.time, 0, end, 500);
    for (const v of pts.y)
      if (Number.isFinite(v)) {
        y0 = Math.min(y0, v);
        y1 = Math.max(y1, v);
      }
  }
  // (With what goes in, if that shows: the step's 1, the ramp as far as the time goes.)
  if (those.length && option("inputs", g.name))
    y1 = Math.max(y1, g.time === "step" ? 1 : g.time === "ramp" ? end : 0);
  g.panes[0].set(
    0,
    end,
    ...padded(y0, y1, 1e-9 + 1e-3 * Math.max(Math.abs(y0), Math.abs(y1), 1e-300), 0.08),
  );
}
// The root locus: the poles and zeros show, and of the branches what is not far beyond them.
function fitLocus(rl) {
  let x0 = 0,
    x1 = 0,
    y0 = 0,
    y1 = 0,
    far = 0,
    any = false;
  const take = (x, y) => {
    x0 = Math.min(x0, x);
    x1 = Math.max(x1, x);
    y0 = Math.min(y0, y);
    y1 = Math.max(y1, y);
  };
  for (const sys of rl.sys ? [rl.sys] : []) {
    const L = sys.locus;
    any = true;
    const reach = 1.6 * L.scale;
    far = Math.max(far, L.scale);
    for (const [x, y] of L.poles.concat(L.zeros)) take(x, y);
    let prev = null,
      was = 0;
    for (let i = 0; i <= 120; i++) {
      const k = L.kmin * Math.pow(L.kmax / L.kmin, i / 120);
      // (With a delay: the branches from the poles, which are those that say where to look.)
      const r = L.tau ? delayRoots(L, k, prev, was) : solveLocus(L, k, prev);
      if (!r) continue;
      prev = r;
      was = k;
      for (let j = 0; j < L.n; j++)
        if (Math.hypot(r.re[j], r.im[j]) <= reach) take(r.re[j], r.im[j]);
    }
  }
  if (!any) {
    x0 = -2;
    x1 = 1;
    y0 = -1.5;
    y1 = 1.5;
    far = 1;
  }
  const pane = rl.panes[0];
  pane.set(...squared(pane, ...padded(x0, x1, far, 0.1), ...padded(y0, y1, far, 0.1)));
}
const FITS = { bode: fitBode, sens: fitSens, nyq: fitNyquist, nic: fitNichols, rl: fitLocus };
const laidOut = (g) => g.panes.every((p) => p.frame());
const fittedY = (g) => {
  if (!session.ownY) return;
  for (const key of Object.keys(session.ownY))
    if (key.startsWith(g.name + "|")) delete session.ownY[key];
};
function fit(g, byUser) {
  if (byUser) {
    g.auto = true;
    fittedY(g);
    saveSession();
  }
  if (laidOut(g)) g.fit();
  invalidate();
}
const fitAll = () => {
  for (const g of groups) fit(g, true);
};

// A plot has another size: one that is fitted is fitted again. (The Nyquist plot and the
// root locus are fitted with one scale along both axes; after that, the view is the user's,
// who can zoom one axis without the other.)
function resized(g) {
  if (!laidOut(g)) return;
  // (Only those two are fitted to their shape: the others have the same view at any size,
  // unless they show something else than when they were fitted last.)
  const of = `${version}|${prefs.hz}|${systems.map((sys) => +isShown(sys) + 2 * inTime(sys) + 4 * (!g.time && inPlot(sys, g.name))).join("")}|${session.span[g.name] || 0}|${
    g.time
      ? tracesIn(g)
          .map((r) => `${r.i}:${r.c.key}`)
          .join()
      : ""
  }`;
  if (g.auto && (g.type === "nyq" || g.type === "rl" || g.fittedOf !== of)) {
    g.fittedOf = of;
    g.fit();
  }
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
      if (size !== g.size) {
        g.size = size;
        resized(g);
      }
    }
  });
}

// The points of a plot's curves are worked out for a view and half of it again on every
// side, so they do for the views near it too: while the plot is panned, zoomed a little or
// given another size, nothing is worked out and nothing handed to BokehJS, which only draws
// again (that is what keeps it smooth: new points for every curve cost more than a frame
// has). They are worked out again once the view has gone too far from the one they are
// for, and, to be exact for the view that is left, when the mouse is let go and it rests.
let version = 0; // of the transfer functions: another one with each that are read
let mouseDown = false,
  resting = 0;
function rest() {
  clearTimeout(resting);
  resting = setTimeout(() => {
    if (mouseDown) return;
    let some = false;
    for (const g of groups)
      if (g.rough) {
        g.drawn = null;
        some = true;
      }
    if (some) invalidate();
  }, 140);
}
window.addEventListener(
  "pointerdown",
  () => {
    mouseDown = true;
  },
  true,
);
for (const type of ["pointerup", "pointercancel", "blur"])
  window.addEventListener(
    type,
    () => {
      mouseDown = false;
      rest();
    },
    true,
  );
// Whether the points that `g` has drawn still do, for what it shows (`content`) and its
// view (`both`: of both axes, not only of x). If not, they are noted as drawn for this one.
function kept(g, content, both) {
  const pane = g.panes[0],
    f = pane.frame(),
    log = pane.logx;
  const x0 = log ? Math.log(pane.xr.start) : pane.xr.start,
    x1 = log ? Math.log(pane.xr.end) : pane.xr.end;
  const now = { content, x0, x1, y0: pane.yr.start, y1: pane.yr.end, w: f.width, h: f.height },
    d = g.drawn;
  const near = (a0, a1, b0, b1, size, sized) => {
    const span = b1 - b0,
      scale = size / (a1 - a0) / (sized / span);
    // (Zoomed in up to four times, while it goes on: exact again when it rests.)
    return scale > 0.5 && scale < 4 && a0 >= b0 - 0.45 * span && a1 <= b1 + 0.45 * span;
  };
  // (While a gap between plots is dragged, they always do: the plots only get another size,
  // and are exact again when it is let go.)
  if (
    d &&
    d.content === content &&
    (held ||
      (near(x0, x1, d.x0, d.x1, now.w, d.w) &&
        (!both || near(now.y0, now.y1, d.y0, d.y1, now.h, d.h))))
  ) {
    g.rough =
      x0 !== d.x0 ||
      x1 !== d.x1 ||
      now.w !== d.w ||
      (both && (now.y0 !== d.y0 || now.y1 !== d.y1 || now.h !== d.h));
    if (g.rough) rest();
    return true;
  }
  g.drawn = now;
  g.rough = false;
  return false;
}

// The values of a curve, of those that are far outside the view (a delay's phase at a
// frequency far up) as far as a canvas can draw: beyond that they are not on the screen.
function near(pane, v) {
  const span = pane.yr.end - pane.yr.start,
    lo = pane.yr.start - 1e4 * span,
    hi = pane.yr.end + 1e4 * span;
  for (let i = 0; i < v.length; i++)
    if (v[i] < lo) v[i] = lo;
    else if (v[i] > hi) v[i] = hi;
  return v;
}

// Whether a curve shows, and how faint: told to BokehJS only when it is another than before
// (told again, it goes through all the curve's points again, the same or not).
function look(l, on, dim) {
  if (l.on !== on) {
    l.on = on;
    l.line.visible = on;
  }
  if (l.dim !== dim) {
    l.dim = dim;
    l.line.muted = dim;
  }
}

// The line of a time response's curve: the `n`th of its transfer function, in its colour,
// the first as its own line is, the others each in another dash.
function curveLine(pane, sys, i, c, n) {
  const id = `${i}|${c.key}`;
  let l = pane.curves.get(id);
  if (!l)
    pane.curves.set(
      id,
      (l = addLine(pane, { x: [], y: [] }, { line_color: sys.color, line_width: sys.width })),
    );
  l.key = c.key;
  const order = [sys.style, ...Object.keys(DASHES).filter((d) => d !== sys.style)],
    dash = order[n % order.length];
  if (l.dash !== dash) {
    l.dash = dash;
    l.line.glyph.line_dash = DASHES[dash];
    l.line.muted_glyph.line_dash = DASHES[dash];
  }
  return l;
}

// Draw the curves for the views as they are now.
// ---- Plots that are on their way ------------------------------------------------------------
// New transfer functions (the page opened, or Julia sent others) take a moment to work out.
// Until a plot has its own, it says so: lit, what is in it blurred, "Loading Data" in its
// middle (`.pane.loading`, with a `.loading-note`). They are said to be loading, the page
// is left a moment to show that, and then they are worked out one with each frame.
const LOADING = { wait: new Set() };
function loadingAll() {
  for (const g of groups) {
    if (!places[g.name]) continue;
    LOADING.wait.add(g);
    if (!g.loadNote) {
      g.loadNote = el("div", "loading-note");
      g.loadNote.innerHTML = '<span><i class="spinner"></i>Loading Data</span>';
      g.el.append(g.loadNote);
    }
    g.el.classList.add("loading");
  }
}
function loaded(g) {
  LOADING.wait.delete(g);
  g.el.classList.remove("loading");
  // (The next one, once this one shows.)
  if (LOADING.wait.size) shownNext().then(invalidate);
}
// (Once the page has shown what it was told: a frame, or a moment in a tab that does not show.)
const shownNext = () =>
  new Promise((done) => {
    let did = false;
    const go = () => {
      if (!did) {
        did = true;
        done();
      }
    };
    requestAnimationFrame(() => setTimeout(go, 0));
    setTimeout(go, 120);
  });
function draw() {
  const out = together(drawNow);
  slowDone();
  return out;
}
function drawNow() {
  // (Plots that wait for what is worked out of new transfer functions, `LOADING`: one of
  // them with each frame, so that each shows as soon as it is there, and the others say
  // that they are on their way.)
  // (A plot that shows again takes the time of those that its time range goes with.)
  for (const g of groups) {
    if (!g.time) continue;
    const out = !laidOut(g),
      came = g.wasOut && !out;
    g.wasOut = out;
    if (!came) continue;
    const peer = syncedWith(g.name)
      .map(timeGroupOf)
      .find((o) => o && !o.wasOut && places[o.name] && laidOut(o));
    if (peer) {
      g.auto = false;
      sameTime(peer, peer.panes[0]);
    }
  }
  // (The root locus is of another now, as when its plot comes into the layout or goes.)
  for (const g of [...ofType("bode"), ...ofType("sens")]) if (laidOut(g)) placeParamLines(g);
  for (const rl of ofType("rl"))
    if (locusOf(rl.name) !== rl.sys) {
      makeLocusLinesOf(rl);
      if (rl.auto && laidOut(rl)) rl.fit();
    } else if (rl.sys && rl.rev !== rl.sys.rev && laidOut(rl) && !locusWaits(rl)) relocus(rl);
  // (Not one that does not show: BokehJS lays a figure out again for its data, shown or not.
  // It is told when it shows.)
  const loading = [...LOADING.wait][0] || null;
  // (And plots over time once a slider rests, `PARAMS.settle`: one with each frame, as a
  // run through time of a loop with a delay can take tens of milliseconds. The others keep
  // their curves until then.)
  let resting = (PARAMS.settleNow && [...PARAMS.settle].find(laidOut)) || null;
  for (const g of PARAMS.settle) if (!laidOut(g)) PARAMS.settle.delete(g);
  // (Its runs through time followed as far as its view first, `WARM` ms with each frame: a
  // worker followed them while the slider moved, and the page's own are where they were.)
  if (resting && !warmed(resting)) {
    resting = null;
    PARAMS.settleNow = false;
    shownNext().then(() => {
      PARAMS.settleNow = true;
      invalidate();
    });
  }
  // (Not fitted again: the time that shows stays, and its y range follows the curves.)
  const ready = (g) =>
    laidOut(g) &&
    (!LOADING.wait.has(g) || g === loading) &&
    (!PARAMS.settle.has(g) || g === resting);
  // (A plot that was not there when a line was given another look: told now.)
  for (const g of groups)
    if (g.relook && ready(g)) {
      for (const sys of g.relook) if (systems.includes(sys)) dress(g, sys, systems.indexOf(sys));
      g.relook = null;
    }
  const f = prefs.hz ? TAU : 1;
  // (Whether it is dim: another one stands out. Of one under the mouse, only with Highlight
  // on, `prefs.highlight`: else the tips are still of it, and nothing dims.)
  const dims = !!lit && (prefs.highlight || (litBy !== "plot" && litBy !== "list"));
  const alpha = (sys) => dims && lit !== sys;
  // (What a plot shows, as text: its points are for that, until it is another.)
  const showsIn = (g) =>
    `${version}|${prefs.hz}|${option("mirror", g.name)}|${systems.map((sys) => `${+inPlot(sys, g.name)}${+inMargins(sys)}`).join("|")}`;
  // (Nothing in it yet: it says so. Or, where what is in it cannot be made at the values
  // that the parameters have now, that: the last one made of each is kept, `READ.derived`.)
  const broken = (systems.broken || [])
    .map((b) => READ.derived.get(b.spec.label))
    .filter((k) => k && k.sys);
  const hinted = (g, some) => {
    const hint = g.el.querySelector(".hint");
    if (!hint) return;
    if (hint.hidden !== some) hint.hidden = some;
    if (some) return;
    if (hint.dataset.empty === undefined) hint.dataset.empty = hint.textContent.trim();
    const text = broken.some((k) => partsOf(k.sys).includes(g.name))
      ? "What is in this plot cannot be made at these values of the parameters."
      : hint.dataset.empty;
    if (hint.textContent !== text) hint.textContent = text;
  };
  for (const bode of ofType("bode")) {
    hinted(
      bode,
      systems.some((sys) => inPlot(sys, bode.name)),
    );
    if (!ready(bode)) continue;
    const [mag, phase] = bode.panes,
      width = mag.frame().width,
      same = kept(bode, showsIn(bode), false);
    systems.forEach((sys, i) => {
      const on = inPlot(sys, bode.name);
      for (const pane of bode.panes) {
        look(pane.lines[i], on, alpha(sys));
      }
      // (Or of one that has other numbers now, `rev`: its curves alone are worked out again.)
      if (!on || (same && mag.lines[i].rev === sys.rev)) return;
      mag.lines[i].rev = sys.rev;
      const pts = bodePoints(sys, mag.xr.start, mag.xr.end, width, f);
      mag.lines[i].source.data = { x: pts.x, y: near(mag, pts.m) };
      phase.lines[i].source.data = { x: pts.x, y: near(phase, pts.p) };
    });
    // (The margins are where they are whatever the view: told again only for other ones.)
    const marked = `${version}|${prefs.hz}|${WORKER.told}|${REV}`,
      again = bode.marked !== marked;
    bode.marked = marked;
    systems.forEach((sys, i) => {
      const on =
        inPlot(sys, bode.name) &&
        option("margins", bode.name) &&
        inMargins(sys) &&
        known(sys) &&
        !!sys.margins;
      [
        [mag, "gm"],
        [phase, "pm"],
      ].forEach(([pane, which]) => {
        const m = pane.marks[i];
        look(m.all, on, alpha(sys));
        look(m.main, on, alpha(sys));
        look(m.caps, on, alpha(sys));
        // (Not of one that the worker has yet to say: that would work it out here.)
        if (!again || !known(sys) || !sys.margins) return;
        const data = (every) => {
          const list = every.filter((c) => c.w > 0 && Number.isFinite(c.w));
          return {
            x: list.map((c) => c.w / f),
            y0: list.map((c) => c.ref),
            y1: list.map((c) => c.at),
          };
        };
        // (The one of the table is not dotted too.)
        const main =
          sys.margins[which] && sys.margins[which].ref !== undefined ? [sys.margins[which]] : [];
        m.all.source.data = data(
          sys.margins.all ? sys.margins.all[which].filter((c) => !main.includes(c)) : [],
        );
        const d = data(main);
        m.main.source.data = d;
        m.caps.source.data = { x: [...d.x, ...d.x], y: [...d.y0, ...d.y1] };
      });
    });
    for (const pane of bode.panes) pane.follow();
    degreeTicks(phase, phase.yaxis, phase.ygrid, phase.yr.start, phase.yr.end, "y");
  }
  for (const sens of ofType("sens")) {
    hinted(
      sens,
      systems.some((sys) => inPlot(sys, sens.name)),
    );
    if (!ready(sens)) continue;
    const [mag, phase] = sens.panes,
      width = mag.frame().width;
    const same = kept(
      sens,
      `${version}|${prefs.hz}|${systems.map((sys) => +inPlot(sys, sens.name)).join("")}`,
      false,
    );
    systems.forEach((sys, i) => {
      const on = inPlot(sys, sens.name);
      // (Those of the numbers before, while a slider moves, are made again as long as that
      // takes no more than `SENS_BUDGET` ms a frame in all: the others wait for the next.)
      // (What one took the last time says whether it fits; one never made is tried once.)
      // (One that takes more than all of it by itself is made as often as `due` says, the
      // first of a frame.)
      if (
        on &&
        PARAMS.staleSens.has(sys) &&
        (PARAMS.sensSpent + (sys.sensTook || 0) <= SENS_BUDGET ||
          (PARAMS.sensSpent === 0 && due(sys)))
      ) {
        const began = performance.now();
        PARAMS.staleSens.delete(sys);
        delete sys.sens;
        sensOf(sys);
        sys.sensTook = performance.now() - began;
        PARAMS.sensSpent += sys.sensTook;
      }
      const pair = on ? sensOf(sys) : null;
      for (const pane of sens.panes)
        for (const k of [0, 1]) look(pane.lines[2 * i + k], !!pair, alpha(sys));
      // (Made again where they are others: kept while a slider moves, `staleSens`.)
      if (!pair || (same && mag.lines[2 * i].pair === pair)) return;
      mag.lines[2 * i].pair = pair;
      [pair.s, pair.t].forEach((x, k) => {
        const pts = bodePoints(x, mag.xr.start, mag.xr.end, width, f);
        mag.lines[2 * i + k].source.data = { x: pts.x, y: near(mag, pts.m) };
        phase.lines[2 * i + k].source.data = { x: pts.x, y: near(phase, pts.p) };
      });
    });
    // (The marks of the loop's poles and zeros in the right half plane, on the line of 0 dB.)
    for (const pane of sens.panes)
      systems.forEach((sys, i) => {
        // (Of one that has other numbers now: its poles and zeros there are others.)
        const roots = pane.roots[i];
        if (roots.rev !== sys.rev) {
          const rh = rightHalf(sys);
          roots.rev = sys.rev;
          Object.assign(roots.unstable, { list: rh.poles, of: "" });
          Object.assign(roots.nonminimum, { list: rh.zeros, of: "" });
        }
        for (const kind of ["unstable", "nonminimum"]) {
          const r = pane.roots[i][kind],
            on =
              pane === mag &&
              inPlot(sys, sens.name) &&
              option(kind, sens.name) &&
              r.list.length > 0;
          look(r, on, alpha(sys));
          const span = pane.yr.end - pane.yr.start,
            tall = Math.abs(pane.sy(pane.yr.start) - pane.sy(pane.yr.end)),
            of = `${f}|${pane.yr.start}|${pane.yr.end}|${tall}`;
          if (!on || r.of === of) continue;
          r.of = of;
          r.y = tall > 0 ? (span * (ROOT_MARK / 2 + 1)) / tall : span * 0.02;
          r.source.data = { x: r.list.map((q) => q.w / f), y: r.list.map(() => r.y) };
        }
      });
    // (Its y range follows the curves, as the Bode plot's does: also when they change.)
    for (const pane of sens.panes) pane.follow();
    degreeTicks(phase, phase.yaxis, phase.ygrid, phase.yr.start, phase.yr.end, "y");
  }
  for (const g of [...ofType("nyq"), ...ofType("nic")]) {
    hinted(
      g,
      systems.some((sys) => inPlot(sys, g.name)),
    );
    if (!ready(g)) continue;
    const pane = g.panes[0],
      same = kept(g, showsIn(g), true),
      nyquist = g.type === "nyq",
      mirror = nyquist && option("mirror", g.name);
    systems.forEach((sys, i) => {
      const on = inPlot(sys, g.name),
        l = pane.lines[i];
      look(l, on, alpha(sys));
      if (l.mirror) look(l.mirror, on && mirror, alpha(sys));
      if (!on) {
        l.points = null;
        return;
      }
      if (same && l.rev === sys.rev) return;
      l.rev = sys.rev;
      const pts = (l.points = curvePoints(sys, nyquist, pane, mirror));
      l.source.data = { x: pts.x, y: pts.y };
      if (l.mirror && mirror) l.mirror.source.data = { x: pts.x, y: pts.y.map((v) => -v) };
    });
    if (nyquist && g.circle.visible !== option("circle", g.name))
      g.circle.visible = option("circle", g.name);
  }
  for (const rl of ofType("rl")) {
    if (!ready(rl)) continue;
    const pane = rl.panes[0];
    const waits = locusWaits(rl);
    for (const l of rl.branches) look(l, true, false);
    if (rl.sys && !waits && !kept(rl, `${version}|${rl.sys.label}|${rl.sys.rev || 0}`, true)) {
      const began = performance.now();
      const L = rl.sys.locus,
        s = (rl.sets = locusPoints(L, pane));
      rl.took = performance.now() - began;
      rl.followed = rl.sys.rev;
      // (With a delay there are more branches than poles: those that the delay adds, of
      // which the view says how many show. Each a line in the transfer function's colour,
      // one of the lower half plane in dots, as the lower of a pair is.)
      for (let j = rl.branches.length; j < s.n; j++) {
        rl.colors[j] = rl.sys.color;
        rl.branches.push(
          addLine(pane, { x: [], y: [] }, { line_color: rl.sys.color, line_width: rl.sys.width }),
        );
      }
      rl.branches.forEach((l, j) => {
        const more = s.strips && j >= L.n && j < s.n,
          dots = more && s.strips[j - L.n] < 0;
        if (more && l.dots !== dots) {
          l.dots = dots;
          l.line.glyph.line_dash = dots ? DASHES.dot : [];
          l.line.muted_glyph.line_dash = dots ? DASHES.dot : [];
        }
        l.source.data = j < s.n ? { x: s.xs[j], y: s.ys[j] } : { x: [], y: [] };
      });
      // (A zero has the colour of the branch that ends nearest to it.)
      const end = (s.count - 1) * s.n,
        taken = new Set(),
        color = L.zeros.map(() => rl.sys.color);
      L.zeros.forEach((z, q) => {
        let best = -1,
          bd = Infinity;
        for (let j = 0; j < s.n && s.count; j++) {
          const d = Math.hypot(s.re[end + j] - z[0], s.im[end + j] - z[1]);
          if (!taken.has(j) && d < bd) {
            bd = d;
            best = j;
          }
        }
        if (best >= 0) {
          taken.add(best);
          color[q] = rl.colors[best];
        }
      });
      if (color.join() !== rl.zeros.data.color.join()) rl.zeros.data = { ...rl.zeros.data, color };
    }
  }
  for (const g of groups) {
    if (!g.time) continue;
    const traces = tracesIn(g);
    const hint = g.el.querySelector(".hint");
    if (hint.hidden !== traces.length > 0) hint.hidden = traces.length > 0;
    if (!ready(g)) continue;
    syncMark(g, g.panes[0]);
    const pane = g.panes[0],
      width = pane.frame().width,
      same = kept(
        g,
        `${version}|${traces.map((r) => `${r.i}:${r.c.key}:${r.sys.curves.of}`).join("|")}`,
        false,
      );
    const used = new Set(),
      held = !!focused && traces.some((r) => r.sys === focused);
    for (const { sys, i, c, n } of traces) {
      const l = curveLine(pane, sys, i, c, n);
      used.add(l);
      l.sys = sys;
      l.curve = c;
      // (Dim while another response stands out: the one pointed at in a plot over time,
      // else those of the transfer function that does.)
      // (In that plot: the other plots over time are left as they are.)
      // (With one held in view, a plot that has none of its responses is left as it is too:
      // there is nothing in it to stand out. And what the mouse does in another plot over
      // time changes nothing here, whether it is near a curve there or not.)
      const here = prefs.highlight && litTrace && litTrace.plot === g.name;
      // (And one that waits to be worked out again, while a slider is moved: `curvesOf`.)
      look(
        l,
        true,
        here
          ? !(litTrace.sys === sys && litTrace.key === c.key)
          : focused
            ? held && sys !== focused
            : litTrace
              ? false
              : alpha(sys),
      );
      // (`ptsT`: what the points that show are of, which a worker may be working out.)
      // (`rough`: they are a worker's, of a run in fewer steps, `SIM_ROUGH`: good while a
      // slider moves, and the page's own, exact, take their place when it rests.)
      if (same && l.points && l.T === c.T && l.ptsT === c.T && (PARAMS.moving || !l.rough))
        continue;
      l.T = c.T;
      // (Two to a pixel, and half a view more at each side, for a pan.)
      const span = pane.xr.end - pane.xr.start,
        t0 = pane.xr.start - span / 2,
        t1 = pane.xr.end + span / 2,
        many = 4 * Math.ceil(width);
      // (A run through time that is not as far yet, while a slider moves: in a worker,
      // `askSim`, and what shows stays until it is back.)
      if (
        PARAMS.moving &&
        c.T.sim &&
        !c.T.sim.reaches(t1 - c.T.tau) &&
        askSim(l, g.time, t0, t1, many)
      )
        continue;
      const pts = (l.points = timePoints(c.T, g.time, t0, t1, many));
      l.ptsT = c.T;
      l.rough = false;
      l.simShown = SIMS.next;
      l.source.data = { x: pts.t, y: pts.y };
    }
    for (const l of pane.curves.values())
      if (!used.has(l)) {
        look(l, false, false);
        l.points = null;
        l.sys = null;
        l.T = null;
      }
    // (A response that the numbers do not reach all of: it shows as far as it is sure, and
    // the plot says so, with why.)
    const whys = [...used]
      .filter((l) => l.points && l.points.why)
      .map((l) => `${l.sys.label}, ${l.curve.name}: ${l.points.why}`);
    saysWhy(g, [...new Set(whys)].join("\n"));
    pane.follow();
    const input = g.input,
      on = option("inputs", g.name) && traces.length > 0;
    if (input.line.visible !== on) input.line.visible = on;
    // (Drawn to beyond the view, each time that has become another.)
    const of = `${pane.xr.end}|${pane.yr.end}`;
    if (on && input.of !== of) {
      input.of = of;
      const far = 3 * pane.xr.end,
        high = 3 * Math.max(pane.yr.end, 1);
      input.source.data =
        g.time === "imp"
          ? { x: [0, 0], y: [0, high] }
          : g.time === "step"
            ? { x: [0, 0, far], y: [0, 1, 1] }
            : { x: [0, far], y: [0, far] };
    }
  }
  for (const nic of ofType("nic")) {
    if (!ready(nic)) continue;
    const pane = nic.panes[0];
    degreeTicks(pane, pane.xaxis, pane.xgrid, pane.xr.start, pane.xr.end, "x");
    // The grid, in the place of the plot's own (see paintGrid).
    const first = Math.floor(pane.xr.start / 360) + 1,
      last = Math.ceil(pane.xr.end / 360);
    const some = option("grid", nic.name),
      need = prefs.need,
      turns = `${first}:${last}:${need.show}:${need.gm}:${need.pm}`;
    if (nic.need.visible !== need.show) nic.need.visible = need.show;
    for (const own of [pane.xgrid, pane.ygrid]) if (own.visible !== !some) own.visible = !some;
    if (nic.gridWas !== some) {
      nic.gridWas = some;
      pane.view.request_paint();
    }
    if (turns !== nic.turns) {
      nic.turns = turns;
      const px = [];
      for (let k = first - 1; k <= last + 1 && last - first < 40; k++) px.push(-180 + 360 * k);
      nic.needSource.data = {
        left: px.map((x) => x - need.pm),
        right: px.map((x) => x + need.pm),
        bottom: px.map(() => -need.gm),
        top: px.map(() => need.gm),
      };
      nic.pointSource.data = { x: px, y: px.map(() => 0) };
    }
  }
  settle();
  const hz = prefs.hz ? "Frequency (Hz)" : "Frequency (rad/s)";
  for (const g of [...ofType("bode"), ...ofType("sens")])
    if (g.panes[1].xaxis.axis_label !== hz) g.panes[1].xaxis.axis_label = hz;
  pointed();
  if (loading) loaded(loading);
  if (resting) {
    PARAMS.settle.delete(resting);
    PARAMS.settleNow = false;
    if (PARAMS.settle.size)
      shownNext().then(() => {
        PARAMS.settleNow = true;
        invalidate();
      });
  }
}

// ---- What is pointed at ---------------------------------------------------------------
// Over the Bode plot: the frequency under the mouse, with every curve's value there. Over the
// other two: the nearest point of a curve, with its frequency. Shown in #tip, by the mouse,
// with marks on the curves (drawn by the page, over the plot).

let pointer = null; // { pane, x, y } in the stage, and clientX, clientY

function listen(pane) {
  const stage = pane.stage;
  stage.addEventListener("pointermove", (e) => {
    const r = stage.getBoundingClientRect();
    pointer = e.buttons
      ? null
      : { pane, x: e.clientX - r.left, y: e.clientY - r.top, cx: e.clientX, cy: e.clientY };
    pointed();
  });
  // (The curve that was pointed at when the button went down: the one that a menu is of.)
  let picked = null,
    trace = null;
  stage.addEventListener("pointerdown", (e) => {
    trace = null;
    picked = litBy === "plot" || litBy === "focus" ? lit : null;
    // (In a time response: the curve nearest the mouse, of the one held in view if one is.)
    if (pane.group.time) {
      const r = stage.getBoundingClientRect();
      trace = timeTraceAt(pane, e.clientX - r.left, e.clientY - r.top);
      picked = (trace && trace.sys) || (focused && inTime(focused) ? focused : null);
    }
    // A middle click holds the curve that stands out in view, or lets the one that is go.
    if (e.button === 1) {
      e.preventDefault();
      setFocus(focused ? null : picked);
      return;
    }
    pointer = null;
    pointed();
  });
  // (Not the browser's scrolling by the middle button.)
  stage.addEventListener("mousedown", (e) => {
    if (e.button === 1) e.preventDefault();
  });
  stage.addEventListener("pointerleave", () => {
    if (pointer && pointer.pane === pane) {
      pointer = null;
      pointed();
    }
  });
  stage.addEventListener("dblclick", () => fit(pane.group, true));
  // (Before BokehJS gets it, which keeps it to itself.)
  stage.addEventListener(
    "contextmenu",
    (e) => {
      e.preventDefault();
      e.stopPropagation();
      const g = pane.group,
        locus = g.type === "rl" ? g.sys : null;
      ui.openMenu(e.clientX, e.clientY, [
        // (First, the curve under the mouse out of this plot, and of no other: a root locus
        // is then of none.)
        ...(!g.time && !locus && picked && inPlot(picked, g.name)
          ? [
              {
                label: `Remove ${picked.label} from This Plot`,
                icon: X_ICON,
                danger: true,
                run: (
                  (sys) => () =>
                    setPart(sys, g.name, false)
                )(picked),
              },
            ]
          : []),
        ...(locus
          ? [
              {
                label: `Remove ${locus.label} from This Plot`,
                icon: X_ICON,
                danger: true,
                run: () => setLocus(null, g.name),
              },
            ]
          : []),
        ...(g.time && trace && trace.key
          ? [
              ((sys, key) => ({
                label: `Remove ${responseName(key)} of ${sys.label}`,
                icon: X_ICON,
                danger: true,
                run: () => placeTrace(sys, key, g.name, null),
              }))(trace.sys, trace.key),
            ]
          : []),
        // (And hidden for now, in this plot alone: its eye is dashed then, and shows it
        // again, as the dashed eye of the plot's card does.)
        ...((locus || picked) && isShown(locus || picked)
          ? [
              ((sys) => ({
                label: `Hide ${sys.label} in This Plot`,
                icon: EYE_SOME_ICON,
                run: () => hideIn(sys, g.name),
              }))(locus || picked),
            ]
          : []),
        ...(focused
          ? [
              {
                label: `Let Go of ${focused.label} (Middle Click)`,
                icon: UNFOCUS_ICON,
                run: () => setFocus(null),
              },
            ]
          : picked
            ? [
                ((sys) => ({
                  label: `Hold ${sys.label} in View (Middle Click)`,
                  icon: FOCUS_ICON,
                  run: () => setFocus(sys),
                }))(picked),
              ]
            : []),
        // (Of a time response: which of them, asked again in its dialog.)
        ...(g.time && picked
          ? [
              {
                label: `Edit Time Responses of ${picked.label}…`,
                icon: KIND_ICONS[g.time],
                run: (
                  (sys) => () =>
                    wiresDialog(sys, g.name)
                )(picked),
              },
            ]
          : []),
        { label: "Fit This Plot", icon: FIT_ICON, run: () => fit(g, true) },
      ]);
    },
    true,
  );
}

// The transfer function whose curve in a time response is nearest (x, y) of its stage, up or
// down at that time, within reach of the mouse.
const timeCurveAt = (pane, x, y) => {
  const at = timeTraceAt(pane, x, y);
  return at && at.sys;
};
// (The same, with which of its responses that curve is: { sys, key }.)
// How far the point x, y of the stage is from a response's curve, in pixels, if it is
// within `reach` of it (else more than that): from the pieces of the curve themselves, to
// either side as far as `reach`. (Not from the curve's slope at the mouse's time: at a crest
// of a response that swings fast, that says the curve is far, with the next swing a pixel away.)
function awayFrom(pane, pts, x, y, reach) {
  const f = pane.frame(),
    t = pts.t,
    n = t.length;
  if (!f || n < 2) return Infinity;
  const x0 = pane.xr.start,
    ax = f.width / (pane.xr.end - x0),
    y1 = pane.yr.end,
    ay = f.height / (y1 - pane.yr.start);
  const t0 = x0 + (x - reach - f.left) / ax,
    t1 = x0 + (x + reach - f.left) / ax;
  let lo = 0,
    hi = n - 1;
  while (hi - lo > 1) {
    const mid = (lo + hi) >> 1;
    if (t[mid] <= t0) lo = mid;
    else hi = mid;
  }
  let best = Infinity,
    px = f.left + (t[lo] - x0) * ax,
    py = f.top + (y1 - pts.y[lo]) * ay;
  for (let j = lo + 1; j < n; j++) {
    const qx = f.left + (t[j] - x0) * ax,
      qy = f.top + (y1 - pts.y[j]) * ay;
    if (Number.isFinite(py) && Number.isFinite(qy)) {
      const dx = qx - px,
        dy = qy - py,
        len = dx * dx + dy * dy;
      const s = len > 0 ? clamp(((x - px) * dx + (y - py) * dy) / len, 0, 1) : 0;
      const d = Math.hypot(px + s * dx - x, py + s * dy - y);
      if (d < best) best = d;
    }
    px = qx;
    py = qy;
    if (t[j] > t1) break;
  }
  return best;
}
function timeTraceAt(pane, x, y, reach = 28, prefer = null) {
  const t = pane.dx(x);
  let best = null;
  for (const l of pane.curves.values()) {
    const pts = l.points;
    if (!pts || !l.sys || !(t >= pts.t[0] && t <= pts.t[pts.t.length - 1])) continue;
    let lo = 0,
      hi = pts.t.length - 1;
    while (hi - lo > 1) {
      const mid = (lo + hi) >> 1;
      if (pts.t[mid] <= t) lo = mid;
      else hi = mid;
    }
    const v =
      pts.y[lo] +
      (pts.y[hi] - pts.y[lo]) *
        (pts.t[hi] > pts.t[lo] ? (t - pts.t[lo]) / (pts.t[hi] - pts.t[lo]) : 0);
    // (How far from the curve, not only up or down.)
    const d = Math.min(Math.abs(pane.sy(v) - y), awayFrom(pane, pts, x, y, reach));
    if (!Number.isFinite(d) || d >= reach) continue;
    // (The one that stands out, if it is within reach: it is the one that is meant.)
    if (prefer && prefer.sys === l.sys && prefer.key === l.key)
      return { d, sys: l.sys, key: l.key, curve: l.curve };
    if (!best || d < best.d) best = { d, sys: l.sys, key: l.key, curve: l.curve };
  }
  return best;
}
// A response is carried from its plot over time to another one, by its curve: it goes out
// of the one and into the other. Over a plot it says what letting go does; Escape puts it
// down where it was.
function carryTrace(g, sys, key, curve, e) {
  const x0 = e.clientX,
    y0 = e.clientY,
    work = $("work"),
    name = `${curve.name} of ${sys.label}`;
  let chip = null,
    drop = null,
    into = null;
  document.body.classList.add("carrying");
  tip.hide();
  pointer = null;
  const end = (to) => {
    window.removeEventListener("pointermove", move);
    window.removeEventListener("pointerup", up);
    window.removeEventListener("pointercancel", cancel);
    window.removeEventListener("keydown", esc, true);
    document.body.classList.remove("carrying");
    if (chip) {
      chip.remove();
      drop.remove();
    }
    if (to) placeTrace(sys, key, g.name, to);
    else pointed();
  };
  const move = (m) => {
    if (!chip) {
      if (Math.hypot(m.clientX - x0, m.clientY - y0) < 6) return;
      chip = el("div", "carried");
      chip.append(ui.keyDot(sys.color), el("span", "", name));
      drop = el("div", "drop into");
      drop.append(el("span", "say"));
      drop.hidden = true;
      document.body.append(chip);
      work.append(drop);
    }
    chip.style.left = m.clientX + 12 + "px";
    chip.style.top = m.clientY + 14 + "px";
    const r = work.getBoundingClientRect(),
      x = m.clientX - r.left,
      y = m.clientY - r.top;
    const hit = Object.entries(places).find(
      ([plot, p]) => plot !== g.name && x >= p.x && x <= p.x + p.w && y >= p.y && y <= p.y + p.h,
    );
    into = null;
    if (hit) {
      const [plot, p] = hit,
        there = placesOf(wiresOf(sys), key).includes(plot),
        can = !!kindOf(plot);
      Object.assign(drop.style, {
        left: p.x + "px",
        top: p.y + "px",
        width: p.w + "px",
        height: p.h + "px",
      });
      drop.classList.toggle("cannot", !can);
      drop.firstChild.textContent = !can
        ? "A time response goes into a plot over time"
        : there
          ? `${name} is here: take it out of the other plot`
          : `Move ${name} here`;
      if (can) into = plot;
    }
    drop.hidden = !hit;
  };
  const up = () => end(into);
  const cancel = () => end(null);
  const esc = (k) => {
    if (k.key === "Escape") {
      k.preventDefault();
      k.stopPropagation();
      end(null);
    }
  };
  window.addEventListener("pointermove", move);
  window.addEventListener("pointerup", up);
  window.addEventListener("pointercancel", cancel);
  window.addEventListener("keydown", esc, true);
}

function clearMarks() {
  for (const g of groups) for (const p of g.panes) p.over.textContent = "";
  tip.unmark();
}
// A dot on a curve, at a point of the data (if that is in the plot's view, and the plot shows).
// With `value`, the plot is not the one pointed at: a small tip by the dot says the value.
function mark(pane, x, y, sys, value, title) {
  const fr = pane.frame(),
    color = sys.color;
  if (!fr) return;
  const px = pane.sx(x),
    py = pane.sy(y);
  if (!(px >= fr.left && px <= fr.left + fr.width && py >= fr.top && py <= fr.top + fr.height))
    return;
  // (Rows: all that the plot's own tip would say of the point, under the name.)
  if (value) {
    const r = pane.stage.getBoundingClientRect(),
      whole = Array.isArray(value);
    tip.mark(
      r.left + px,
      r.top + py,
      whole ? value : [[named(sys), value]],
      whole ? title || named(sys) : null,
    );
  }
  const c = document.createElementNS(SVG, "circle");
  c.setAttribute("cx", px);
  c.setAttribute("cy", py);
  c.setAttribute("r", 4.5);
  c.setAttribute("fill", color);
  pane.over.appendChild(c);
}
// The line of a frequency (as the axis has it) across both parts of the Bode plot, and of the
// sensitivity plot (with Sync on, or the one pointed at).
function frequencyLine(x, from) {
  for (const pane of groups
    .filter((g) => (g.type === "bode" || g.type === "sens") && (g === from || prefs.sync))
    .flatMap((g) => g.panes)) {
    const f = pane.frame();
    if (!f) continue;
    const px = pane.sx(x);
    if (!(px >= f.left && px <= f.left + f.width)) continue;
    const line = document.createElementNS(SVG, "line");
    line.setAttribute("x1", px);
    line.setAttribute("x2", px);
    line.setAttribute("y1", f.top);
    line.setAttribute("y2", f.top + f.height);
    pane.over.appendChild(line);
  }
}
// The dots of `sys` at the frequency w (rad/s) in the plots `where`, with its values there
// by those of the plots that are not `from`, the one pointed at; `sign` -1 for the Nyquist
// plot's other half, the negative frequencies.
function markAt(sys, w, where, from, sign = 1) {
  sys.at(w);
  if (!Number.isFinite(PH)) return;
  const lm = LM,
    ph = PH,
    r = Math.exp(lm),
    re = r * Math.cos(ph),
    im = sign * r * Math.sin(ph);
  // (By each dot of another plot, what that plot's own tip says of the point.)
  const says = (g) => (g === from ? null : pointRows(sys, w, sign, g.type === "nyq")),
    x = w / (prefs.hz ? TAU : 1);
  // (In every plot of those that it is in, each plot for itself.)
  for (const g of where) {
    if (g.time || g.type === "rl" || !inPlot(sys, g.name) || !laidOut(g)) continue;
    if (g.type === "nyq") mark(g.panes[0], re, im, sys, says(g));
    else if (g.type === "nic") mark(g.panes[0], ph * DEG, lm * DB, sys, says(g));
    else if (g.type === "bode") {
      const rows = says(g);
      mark(g.panes[0], x, lm * DB, sys, rows);
      mark(g.panes[1], x, ph * DEG, sys, rows);
    } else {
      // (In a sensitivity plot, a dot on S and on T: by the gain's, what its own tip says.)
      const pair = sensOf(sys);
      if (pair)
        for (const which of ["s", "t"]) {
          pair[which].at(w);
          const m = LM * DB,
            p = PH * DEG;
          mark(
            g.panes[0],
            x,
            m,
            sys,
            from === g ? null : sensRows(sys, which, w),
            sensName(sys, which),
          );
          mark(g.panes[1], x, p, sys);
        }
    }
  }
}
// What the sensitivity plot's tip says of S or T of a loop at a frequency.
function sensRows(sys, which, w) {
  sensOf(sys)[which].at(w);
  return [
    ["Frequency", frequency(w)],
    ["Magnitude", `${num(LM * DB)} dB`],
    ["Phase", `${num(PH * DEG)}°`],
  ];
}
const sensName = (sys, which) => {
  const s = el("span", "tag");
  s.append(
    keyDot(sys.color),
    which === "s" ? `S = 1 / (1 + ${sys.label})` : `T = ${sys.label} / (1 + ${sys.label})`,
  );
  return s;
};
// A pole or zero, as a number.
const root = (r) => (r.im ? `${num(r.re, 3)} ± ${num(r.im, 3)}j` : num(r.re, 3));
// What a tip says of a transfer function at a frequency: in the Nyquist plot also where the
// point is, and how often the curve has gone around −1 by then, and does in all.
function pointRows(sys, w, sign, nyquist) {
  sys.at(w);
  const lm = LM,
    ph = PH,
    r = Math.exp(lm),
    rows = [["Frequency", frequency(w, sign)]];
  if (nyquist)
    rows.push(["Real", num(r * Math.cos(ph))], ["Imaginary", num(sign * r * Math.sin(ph))]);
  rows.push(["Magnitude", `${num(lm * DB)} dB`], ["Phase", `${num(sign * ph * DEG)}°`]);
  if (nyquist) {
    const turns = (n, digits) =>
      n == null || !Number.isFinite(n)
        ? "–"
        : Math.abs(n) < 0.005
          ? "0"
          : `${Math.abs(n).toFixed(digits)} ${n > 0 ? "clockwise" : "counterclockwise"}`;
    // The curve is gone along from the frequency −∞, through 0, to ∞. What is left of it
    // after the point at a frequency w goes around −1 as much as the part before −w did.
    const left = around(sys, w);
    rows.push(
      [
        "Current encirclements of −1",
        turns(
          left == null ? null : sign < 0 ? left : sys.around == null ? null : sys.around - left,
          2,
        ),
      ],
      ["Total encirclements of −1", turns(sys.around, 0)],
    );
  }
  return rows;
}
// How often the Nyquist curve of `sys` goes around −1, clockwise, from the frequency w on
// (to ∞): from the angle of 1 + L along it, which is followed finely enough once, and read
// between after that. null if it does not come to rest.
function around(sys, w) {
  const arg = (u) => {
    sys.at(Math.exp(u));
    const r = Math.exp(LM);
    return Math.atan2(r * Math.sin(PH), 1 + r * Math.cos(PH));
  };
  const wrap = (d) => d - TAU * Math.round(d / TAU);
  let count = 0;
  const along = (ua, a, ub, b, depth) => {
    const d = wrap(b - a);
    if (Math.abs(d) > 0.3 && depth < 40 && count++ < 400000) {
      const um = (ua + ub) / 2,
        m = arg(um);
      return along(ua, a, um, m, depth + 1) + along(um, m, ub, b, depth + 1);
    }
    return d;
  };
  if (sys.winding === undefined) {
    sys.winding = null;
    const us = grid(sys.span[0] * Math.exp(-18), sys.span[1] * Math.exp(12), 3000, sys.crit),
      angles = new Float64Array(us.length),
      sum = new Float64Array(us.length);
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
  let lo = 0,
    hi = W.us.length - 1;
  while (hi - lo > 1) {
    const mid = (lo + hi) >> 1;
    if (W.us[mid] <= u) lo = mid;
    else hi = mid;
  }
  const here = W.sum[lo] + along(W.us[lo], W.angles[lo], u, arg(u), 0);
  // (Counterclockwise is the way that an angle grows.)
  return -(W.sum[W.sum.length - 1] - here) / TAU;
}

// The frequency `w` (rad/s), in the unit that the page shows, with the other one after it.
// (In the unit that the Bode plot's axis has: rad/s, or Hz if the View menu says so.)
const frequency = (w, sign = 1) =>
  prefs.hz ? `${num((sign * w) / TAU)} Hz` : `${num(sign * w)} rad/s`;
const named = (sys) => {
  const s = el("span", "tag");
  s.append(keyDot(sys.color), sys.label);
  return s;
};
// (A curve of a time response: of which transfer function, and which response of it, with
// the controller it is with.)
const curveName = (sys, c) => {
  const s = named(sys),
    K = sys.curves && sys.curves.K;
  s.append(el("span", "what", `${c.name}${K && c.key !== "open" ? ` (K = ${K.label})` : ""}`));
  return s;
};
const nothingPointed = () => {
  tip.hide("plot");
  if (litTrace) {
    litTrace = null;
    invalidate();
  }
  if (litBy === "plot") light(null);
};

// With Tooltips on (`prefs.sync`), what is pointed at in one plot shows in the others too: the
// frequency under the mouse in the Bode plot is a dot on every curve of the other two, and the
// point of a curve there is a dot on that curve in the other plots, on the line of its frequency.
// What the tip is of does not change with every pixel that the mouse moves. The curve that stands
// out keeps doing so while the mouse is within `reach` pixels of it. Another one takes its place
// only when it is clearly nearer (by `stick` pixels, or less than half as far) and has been so for
// `dwell` milliseconds: so the mouse can follow a curve, a little off it, across the others without
// the tip going to each that it crosses, and to have another one it is moved onto that and left
// there for a moment (or away from the first, out of its reach, which is at once). On the Nichols
// chart's grid, a curve is taken up only from `take` pixels (a contour does not take the tip from
// the curve that has it), and a contour that is pointed at stays so within `contour` pixels, unless
// a curve is right there.
const HOLD = { stick: 5, reach: 28, take: 14, contour: 10, dwell: 300, on: 6 };
// Of the nearest curve (`best`) and the one that stands out by now (`mine`), each { d: how
// far in pixels, … }: the one that the tip is of.
let rival = null; // { sys, since, timer }: the one that is clearly nearer, and since when
function steady(best, mine) {
  const wins =
    mine &&
    best &&
    mine.sys !== best.sys &&
    (best.d < mine.d - HOLD.stick || (mine.d > 3 && best.d < 0.4 * mine.d));
  if (!wins || mine.d > HOLD.reach) {
    if (rival) {
      clearTimeout(rival.timer);
      rival = null;
    }
    return wins || !mine ? best : mine.sys === best.sys ? best : mine;
  }
  const now = performance.now();
  if (!rival || rival.sys !== best.sys) {
    if (rival) clearTimeout(rival.timer);
    // (Looked at again when it has been long enough, though the mouse may rest by then.)
    rival = { sys: best.sys, since: now, timer: setTimeout(pointed, HOLD.dwell + 5) };
  }
  if (now - rival.since < HOLD.dwell) return mine;
  rival = null;
  return best;
}
let hotContour = null,
  hotPane = null;
function pointed() {
  hotContour = null;
  pointedAt();
  // (The contour of the Nichols chart's grid that is pointed at, if another than before.)
  const was = GRID.hot,
    now = hotContour;
  if ((was && was.kind) !== (now && now.kind) || (was && was.value) !== (now && now.value)) {
    GRID.hot = now;
    GRID.hotPane = now ? hotPane : null;
    for (const nic of ofType("nic"))
      if (nic.panes[0].view && laidOut(nic)) nic.panes[0].view.request_paint();
  }
}
function pointedAt() {
  clearMarks();
  const at = pointer,
    fr = at && at.pane.frame();
  if (
    !fr ||
    !ui.menusClosed() ||
    at.x < fr.left ||
    at.x > fr.left + fr.width ||
    at.y < fr.top ||
    at.y > fr.top + fr.height
  ) {
    nothingPointed();
    return;
  }
  const shown = shownSystems(),
    others = prefs.sync ? groups : [at.pane.group];
  if (!at.pane.group.time && litTrace) {
    litTrace = null;
    invalidate();
  }
  if (at.pane.group.time) {
    // A time: what each response is then, also in the other time responses that show. The
    // response nearest the mouse stands out, the others dim; near enough, it can be carried
    // to another plot over time.
    const t = at.pane.dx(at.x),
      rows = [];
    let best = null,
      mine = null;
    // (Of this plot only: another plot over time is of other responses, at times of its own.)
    for (const g of [at.pane.group]) {
      const pane = g.panes[0],
        f = pane.frame();
      if (!f) continue;
      if (g === at.pane.group) {
        const line = document.createElementNS(SVG, "line");
        line.setAttribute("x1", at.x);
        line.setAttribute("x2", at.x);
        line.setAttribute("y1", f.top);
        line.setAttribute("y2", f.top + f.height);
        pane.over.appendChild(line);
      }
      for (const l of pane.curves.values()) {
        const pts = l.points,
          sys = l.sys;
        if (!pts || !sys || !inTime(sys) || (focused && sys !== focused)) continue;
        // (Read between the two points of the line around it.)
        let lo = 0,
          hi = pts.t.length - 1;
        if (!(t >= pts.t[lo] && t <= pts.t[hi])) continue;
        while (hi - lo > 1) {
          const mid = (lo + hi) >> 1;
          if (pts.t[mid] <= t) lo = mid;
          else hi = mid;
        }
        const v =
          pts.y[lo] +
          (pts.y[hi] - pts.y[lo]) *
            (pts.t[hi] > pts.t[lo] ? (t - pts.t[lo]) / (pts.t[hi] - pts.t[lo]) : 0);
        if (!Number.isFinite(v)) continue;
        if (g === at.pane.group) {
          const row = [curveName(sys, l.curve), num(v)],
            dot = () => mark(pane, t, v, sys, null);
          // (How far from the curve, not only up or down: a steep one is near where it is.)
          // (But one that the mouse is on, right over or under it at this time, comes before
          // one that only passes close by: a response that swings so fast that it fills the
          // plot is close by everywhere, and would take the tip from any other that is
          // followed across it.)
          const up = Math.abs(pane.sy(v) - at.y),
            by = Math.min(up, awayFrom(pane, pts, at.x, at.y, HOLD.reach));
          const d = up <= HOLD.on ? up : HOLD.on + 2 + by,
            id = `${sys.label}|${l.key}`;
          if (Number.isFinite(d) && (!best || d < best.d))
            best = { d, sys: id, of: sys, key: l.key, row, dot };
          if (Number.isFinite(d) && litTrace && litTrace.sys === sys && litTrace.key === l.key)
            mine = { d, sys: id, of: sys, key: l.key, row, dot };
          continue;
        }
        mark(pane, t, v, sys, num(v));
      }
    }
    best = steady(best, mine);
    // (The tip and the dot are of one response: the one that stands out, else the nearest.)
    if (best) {
      rows.push(best.row);
      best.dot();
    }
    if (best && best.d > HOLD.reach) best = null;
    lightTrace(best ? { sys: best.of, key: best.key, plot: at.pane.group.name } : null);
    if (rows.length) tip.at(at.cx, at.cy, "plot", `${num(t)} s`, rows);
    else tip.hide("plot");
    return;
  }
  if (at.pane.group.type === "bode") {
    const bode = at.pane.group;
    // At the frequency under the mouse, the curve that is nearest to it (up or down, in the
    // part that the mouse is in): it stands out, and the tips are of it alone.
    const x = at.pane.dx(at.x),
      f = prefs.hz ? TAU : 1,
      w = x * f,
      phase = at.pane === bode.panes[1];
    // (Of the one that is held in view, if it is: whatever is near the mouse.)
    const those = focused
      ? shownIn(bode.name).filter((sys) => sys === focused)
      : shownIn(bode.name);
    let best = null,
      mine = null;
    for (const sys of those) {
      sys.at(w);
      const d = Math.abs(at.pane.sy(phase ? PH * DEG : LM * DB) - at.y);
      if (Number.isFinite(d) && (!best || d < best.d)) best = { d, sys };
      if (Number.isFinite(d) && sys === lit && litBy === "plot") mine = { d, sys };
    }
    best = steady(best, mine);
    // Where the margins are measured, near the mouse: the tip is of that one, and says them.
    // (Of the part the mouse is in, a mark that it is on; of the other part, one at that
    // frequency, whichever curve is nearest.)
    const near = [];
    if (option("margins", bode.name))
      for (const sys of those) {
        if (!inMargins(sys) || !known(sys) || !sys.margins || !sys.margins.all) continue;
        for (const which of ["gm", "pm"])
          for (const c of sys.margins.all[which]) {
            if (!(c.w > 0 && Number.isFinite(c.w))) continue;
            const dx = Math.abs(at.pane.sx(c.w / f) - at.x),
              own = (which === "pm") === phase;
            if (dx > 8) continue;
            if (own) {
              const ya = at.pane.sy(c.ref),
                yb = at.pane.sy(c.at);
              if (at.y < Math.min(ya, yb) - 8 || at.y > Math.max(ya, yb) + 8) continue;
            }
            near.push({ sys, which, c, own, dx });
          }
      }
    const on = near.filter((n) => n.own).sort((a, b) => a.dx - b.dx)[0];
    if (on) best = { sys: on.sys };
    if (!best) {
      nothingPointed();
      return;
    }
    frequencyLine(x, bode);
    light(best.sys, "plot");
    const rows = pointRows(best.sys, w, 1, false);
    // (Of the curve the tip is of, every margin measured near this frequency, in either part.)
    {
      const M = best.sys.margins,
        counts = (c) => c === M.gm || c === M.pm || c === M.down || c === M.up;
      for (const n of near
        .filter((n) => n.sys === best.sys)
        .sort((a, b) => (a.which > b.which ? 1 : -1))) {
        rows.push([
          n.which === "gm" ? "Gain margin" : "Phase margin",
          `${num(n.c.value, 3)}${n.which === "gm" ? " dB" : "°"}${counts(n.c) ? " (in the table)" : ""}`,
        ]);
      }
    }
    tip.at(at.cx, at.cy, "plot", named(best.sys), rows);
    markAt(best.sys, w, others, bode);
    return;
  }
  if (at.pane.group.type === "sens") {
    pointedSens(at, others);
    return;
  }
  if (at.pane.group.type === "rl") {
    pointedLocus(at);
    return;
  }
  // The nearest point of a curve, within reach of the mouse.
  const pane = at.pane,
    nyquist = pane.group.type === "nyq",
    mirror = nyquist && option("mirror", pane.group.name);
  let best = null,
    mine = null;
  // (Where a point of the data is on the screen, worked out here once: these plots' axes
  // are plain ones, and there are thousands of points to go through at each move.)
  const box = pane.frame(),
    x0 = pane.xr.start,
    y1 = pane.yr.end;
  const ax = box.width / (pane.xr.end - x0),
    ay = box.height / (y1 - pane.yr.start),
    fx = box.left,
    fy = box.top;
  systems.forEach((sys, i) => {
    const pts =
      inPlot(sys, pane.group.name) && (!focused || sys === focused) && pane.lines[i].points;
    if (!pts) return;
    for (const sign of mirror ? [1, -1] : [1]) {
      let xa = 0,
        ya = 0,
        was = false;
      for (let j = 0; j < pts.u.length; j++) {
        const ok = pts.x[j] === pts.x[j],
          xb = ok ? fx + (pts.x[j] - x0) * ax : 0,
          yb = ok ? fy + (y1 - sign * pts.y[j]) * ay : 0;
        if (ok && was) {
          const dx = xb - xa,
            dy = yb - ya,
            len2 = dx * dx + dy * dy;
          const t = len2 > 1e-12 ? clamp(((at.x - xa) * dx + (at.y - ya) * dy) / len2, 0, 1) : 0;
          const d = Math.hypot(at.x - xa - t * dx, at.y - ya - t * dy);
          if (!best || d < best.d)
            best = { d, sys, sign, u: pts.u[j - 1] + t * (pts.u[j] - pts.u[j - 1]) };
          if (sys === lit && litBy === "plot" && (!mine || d < mine.d))
            mine =
              best.d === d && best.sys === sys
                ? best
                : { d, sys, sign, u: pts.u[j - 1] + t * (pts.u[j] - pts.u[j - 1]) };
        }
        xa = xb;
        ya = yb;
        was = ok;
      }
    }
  });
  // (By a contour of the Nichols chart's grid, away from the curves: which one that is. It
  // stands out while it is pointed at.)
  const grid = !nyquist && option("grid", pane.group.name) && !focused,
    holds = !focused && !!mine && mine.d <= HOLD.reach;
  if (holds) best = steady(best, mine);
  if (grid && !holds) {
    const X = x0 + (at.x - fx) / ax,
      Y = y1 - (at.y - fy) / ay,
      line = (!best || best.d > 8) && gridLineAt(X, Y, ax, ay, 6, GRID.hot, HOLD.contour);
    if (line) {
      nothingPointed();
      hotContour = line;
      hotPane = pane;
      tip.at(
        at.cx,
        at.cy,
        "plot",
        line.kind ? "Constant Phase N-Contour" : "Constant Magnitude M-Contour",
        [
          [
            line.kind ? "Closed-loop phase" : "Closed-loop magnitude",
            line.kind ? nName(line.value, line.step) : mName(line.value, line.step),
          ],
        ],
      );
      return;
    }
  }
  // (Within reach of the mouse; of the one held in view, wherever the mouse is.)
  if (!best || (!focused && best.d > (grid && !holds ? HOLD.take : HOLD.reach))) {
    nothingPointed();
    return;
  }
  const w = Math.exp(best.u),
    sys = best.sys;
  frequencyLine(w / (prefs.hz ? TAU : 1), null);
  sys.at(w);
  const r = Math.exp(LM),
    re = r * Math.cos(PH),
    im = best.sign * r * Math.sin(PH);
  light(sys, "plot");
  tip.at(at.cx, at.cy, "plot", named(sys), pointRows(sys, w, best.sign, nyquist));
  markAt(sys, w, others, pane.group, best.sign);
}

// Over the sensitivity plot: at the frequency under the mouse, the curve of S or T that is
// nearest to it, as over the Bode plot; by a line of a loop's pole or zero in the right half
// plane, also what that is.
function pointedSens(at, others) {
  const sens = at.pane.group,
    x = at.pane.dx(at.x),
    f = prefs.hz ? TAU : 1,
    w = x * f,
    phase = at.pane === sens.panes[1];
  const those = systems.filter((sys) => inPlot(sys, sens.name) && (!focused || sys === focused));
  let best = null,
    mine = null;
  const roots = [];
  for (const sys of those) {
    for (const which of ["s", "t"]) {
      sensOf(sys)[which].at(w);
      const d = Math.abs(at.pane.sy(phase ? PH * DEG : LM * DB) - at.y);
      if (Number.isFinite(d) && (!best || d < best.d)) best = { d, sys, which };
      if (Number.isFinite(d) && sys === lit && litBy === "plot" && (!mine || d < mine.d))
        mine = { d, sys, which };
    }
    for (const kind of ["unstable", "nonminimum"]) {
      const r = at.pane.roots[systems.indexOf(sys)][kind];
      if (r.on)
        for (const q of r.list)
          if (
            Math.abs(at.pane.sx(q.w / f) - at.x) <= ROOT_MARK / 2 + 3 &&
            Math.abs(at.pane.sy(r.y) - at.y) <= ROOT_MARK / 2 + 4
          )
            roots.push({ ...q, kind, sys });
    }
  }
  best = steady(best, mine);
  if (roots.length && !roots.some((r) => best && r.sys === best.sys))
    best = { sys: roots[0].sys, which: "s" };
  if (!best) {
    nothingPointed();
    return;
  }
  frequencyLine(x, sens);
  light(best.sys, "plot");
  const rows = sensRows(best.sys, best.which, w);
  for (const r of roots.filter((r) => r.sys === best.sys)) {
    rows.push([
      r.kind === "unstable" ? "Unstable pole" : "Non-minimum phase zero",
      `${root(r)} (${frequency(r.w)})`,
    ]);
  }
  tip.at(at.cx, at.cy, "plot", sensName(best.sys, best.which), rows);
  markAt(best.sys, w, others, sens);
}

// Over the root locus: the nearest point of a branch, with the gain that puts a pole of the
// closed loop there, and a dot on every branch where its pole is at that gain.
function pointedLocus(at) {
  const pane = at.pane,
    rl = pane.group;
  let best = null;
  for (const sys of rl.sys ? [rl.sys] : []) {
    const s = rl.sets;
    if (!s) continue;
    for (let j = 0; j < s.n; j++) {
      let xa = 0,
        ya = 0;
      for (let q = 0; q < s.count; q++) {
        const xb = pane.sx(s.re[q * s.n + j]),
          yb = pane.sy(s.im[q * s.n + j]);
        if (q && !s.gap[q]) {
          const dx = xb - xa,
            dy = yb - ya,
            len2 = dx * dx + dy * dy;
          const t = len2 > 1e-12 ? clamp(((at.x - xa) * dx + (at.y - ya) * dy) / len2, 0, 1) : 0;
          const d = Math.hypot(at.x - xa - t * dx, at.y - ya - t * dy);
          if (!(best && d >= best.d)) best = { d, sys, s, q, t, j };
        }
        xa = xb;
        ya = yb;
      }
    }
  }
  if (!best || !(best.d <= 28)) {
    nothingPointed();
    return;
  }
  const { sys, s, q, t, j } = best,
    a = (q - 1) * s.n,
    b = q * s.n;
  const k = s.k[q - 1] > 0 ? s.k[q - 1] * Math.pow(s.k[q] / s.k[q - 1], t) : s.k[q] * t;
  let re = 0,
    im = 0;
  for (let i = 0; i < s.n; i++) {
    const x = s.re[a + i] + t * (s.re[b + i] - s.re[a + i]),
      y = s.im[a + i] + t * (s.im[b + i] - s.im[a + i]);
    if (i === j) {
      re = x;
      im = y;
    }
    mark(pane, x, y, { color: rl.colors[i] });
  }
  if (litBy === "plot") light(null);
  const size = Math.hypot(re, im);
  tip.at(at.cx, at.cy, "plot", named({ color: rl.colors[j], label: sys.label }), [
    ["Gain", num(k)],
    ["Pole", `${num(re)} ${im < 0 ? "−" : "+"} ${num(Math.abs(im))}j`],
    ["Damping", size > 0 ? num(-re / size) : "–"],
    ["Frequency", frequency(size)],
  ]);
}

// What a transfer function is, for people: typeset, from the TeX that Julia sent, once
// KaTeX is there (static/vendor/katex-*: it is loaded when the page is up, as nothing needs
// it before); else, or of one without TeX, as Julia prints it, without the lines that say
// what kind of thing it is.
const KATEX = "vendor/katex-0.16.47/";
function loadMath() {
  const css = document.createElement("link");
  css.rel = "stylesheet";
  css.href = KATEX + "katex.min.css";
  const script = document.createElement("script");
  script.src = KATEX + "katex.min.js";
  // (The parameters' names that are written in TeX: typeset now.)
  script.onload = () => showParams();
  document.head.append(css, script);
}
const typesetting = () => typeof katex !== "undefined";
// TeX as HTML, or null where it cannot be typeset (nor before KaTeX is there).
function typeset(tex, display) {
  if (!typesetting()) return null;
  try {
    return katex.renderToString(tex, { displayMode: !!display, throwOnError: true });
  } catch (e) {
    return null;
  }
}
// Text with maths in it, as elements: $…$ within a line, $$…$$ a line of its own (\$ is a
// dollar sign). What cannot be typeset stays as it was written.
function withMath(text) {
  const out = [];
  let plain = "";
  const re = /\\\$|\$\$([^$]+?)\$\$|\$([^$\n]+?)\$/g;
  let at = 0,
    m;
  while ((m = re.exec(text))) {
    plain += text.slice(at, m.index);
    at = re.lastIndex;
    if (m[0] === "\\$") {
      plain += "$";
      continue;
    }
    const html = typeset(m[1] || m[2], !!m[1]);
    if (html === null) {
      plain += m[0];
      continue;
    }
    if (plain) out.push(document.createTextNode(plain));
    plain = "";
    const span = el("span", m[1] ? "tex display" : "tex");
    span.innerHTML = html;
    out.push(span);
  }
  plain += text.slice(at);
  if (plain) out.push(document.createTextNode(plain));
  return out;
}
tip.text = (text) => withMath(text);
// A rational transfer function as its factors, in TeX: the gain, then over each other a
// factor for each zero and each pole, (s + a) for a real one, s for one at 0 and a quadratic
// for a pair of complex ones, those that are alike as one with a power; then its delay.
function factored(sys) {
  const R = sys.rational;
  if (!R) return "";
  const n = (v) => {
    if (v === 0) return "0";
    const a = Math.abs(v),
      [m, e] =
        a >= 1e5 || a < 1e-3
          ? a.toExponential(3).split("e")
          : [String(Number(a.toPrecision(4))), "0"];
    return (v < 0 ? "-" : "") + (e === "0" ? m : `${Number(m)} \\times 10^{${Number(e)}}`);
  };
  const plus = (v) => (v < 0 ? ` - ${n(-v)}` : ` + ${n(v)}`);
  const side = (roots) => {
    const parts = new Map(); // (a factor, and how many of it)
    const add = (key, size) => {
      const p = parts.get(key);
      if (p) p.count++;
      else parts.set(key, { count: 1, size });
    };
    for (const [a, b] of roots) {
      const far = Math.hypot(a, b);
      if (far === 0) add("s", -1);
      else if (Math.abs(b) <= 1e-9 * far) add(`(s${plus(-a)})`, far);
      else if (b > 0)
        add(
          `(s^{2}${Number((2 * a).toPrecision(4)) === 0 ? "" : plus(-2 * a) + "s"}${plus(far * far)})`,
          far,
        );
    }
    return [...parts]
      .sort((p, q) => p[1].size - q[1].size)
      .map(([key, p]) => (p.count > 1 ? `${key}^{${p.count}}` : key))
      .join("");
  };
  const top = side(R.z),
    bottom = side(R.p),
    k = Number(R.k.toPrecision(4));
  // (The delay stands in front: after the gain, before the fraction.)
  const delay = R.tau ? `e^{-${Number(R.tau.toPrecision(4)) === 1 ? "" : n(R.tau)}s}` : "";
  // (A gain of 1 is not written, nor one of −1 but for its sign, where there is something else.)
  const bare = Math.abs(k) === 1 ? (k < 0 ? "-" : "") : n(R.k);
  if (!bottom) return `${top || delay ? bare : n(R.k)}${delay}${top}`;
  if (delay) return `${bare}${delay}\\frac{${top || "1"}}{${bottom}}`;
  return top ? `${bare}\\frac{${top}}{${bottom}}` : `\\frac{${n(R.k)}}{${bottom}}`;
}
function written(sys) {
  // (As its factors, unless the View menu says as Julia wrote it.)
  // (One written with parameters: as Julia wrote it, with their names.)
  const tex = (sys.parametric && sys.tex) || (prefs.factored !== false && factored(sys)) || sys.tex;
  if (tex && typesetting()) {
    // (Typeset once: the same HTML each time the tip shows.)
    if (!sys.typeset || sys.typeset.tex !== tex) sys.typeset = { tex, html: typeset(tex, true) };
    if (sys.typeset.html !== null) {
      const math = el("div", "math wide");
      math.innerHTML = sys.typeset.html;
      return [math];
    }
  }
  const lines = sys.text.split("\n");
  if (/^[\w.]+\{/.test(lines[0])) lines.shift();
  while (lines.length && !lines[0].trim()) lines.shift();
  while (
    lines.length &&
    (!lines[lines.length - 1].trim() ||
      /^(continuous|sample)[- ]time .*model$/i.test(lines[lines.length - 1].trim()))
  )
    lines.pop();
  return lines.length ? [el("pre", "", lines.join("\n"))] : [];
}

// A parameter's name as the page writes it: its TeX typeset, where it has one, else its name.
function paramName(p, tag = "span") {
  const name = el(tag, "", p ? p.name : "");
  const html = p && p.tex ? typeset(p.tex) : null;
  if (html !== null) {
    name.classList.add("tex");
    name.innerHTML = html;
  }
  return name;
}
// (The first line of a tip: the parameters that a transfer function depends on.)
function paramsSaid(names) {
  const d = el("div", "d params", "Parameters: ");
  names.forEach((n, i) => {
    if (i) d.append(", ");
    d.append(paramName(PARAMS.by.get(n) || { name: n }));
  });
  return d;
}
// A description, with its maths typeset.
function described(text, cls = "d", tag = "div") {
  const d = el(tag, cls);
  d.append(...withMath(text));
  return d;
}
// A transfer function of the list has a tip too: its description, and what it is, as Julia
// prints it.
tip.also = "#systems li:not(.none), .derived-dialog .avail tbody tr, .sync-mark";
tip.content = (target) => {
  if (target.classList.contains("sync-mark")) return syncTip(target);
  const sys = target.system;
  if (!sys) return null;
  // (Not its name again: the entry it is beside has that.)
  // (First, the parameters that it depends on: those that it is written with, and those of
  // what it is made of. Or why it does not follow them.)
  const nodes = [
    ...(sys.depends && sys.depends.length ? [paramsSaid(sys.depends)] : []),
    ...(sys.unfollowed
      ? [el("div", "d unfollowed", `Does not follow the parameters: ${sys.unfollowed}`)]
      : []),
    ...(sys.description ? [described(sys.description)] : []),
    ...(sys.made ? [el("div", "d made", `${sys.label} = ${sys.made}`)] : []),
    ...written(sys),
  ];
  // (Under it, what it is in numbers: a table without lines.)
  const f = facts(sys);
  if (f) {
    const table = el("div", "facts");
    for (const [name, value] of [
      ["Zeros", f.zeros],
      ["Poles", f.poles],
      ["Non-minimum phase zeros", f.nonMinimum],
      ["Unstable poles", f.unstable],
      ["Relative degree", f.degree],
      ["System type", f.type],
    ]) {
      table.append(el("span", "", name), el("span", "n", String(value).replace("-", "−")));
    }
    // (Its delay, in a line of its own, as the peaks are.)
    table.append(
      el("span", "", "Delay"),
      el("span", "all", f.delay ? `${num(f.delay, 4)} s` : "None"),
    );
    // (Where its resonant peaks are, in the unit of the Bode plot's axis.)
    // (How many, then where: to three digits each.)
    const at = f.peaks.map((w) => num(prefs.hz ? w / TAU : w, 3)).join(", ");
    table.append(
      el("span", "", "Resonant peaks"),
      el(
        "span",
        "all",
        f.peaks.length ? `${f.peaks.length} @ ${at} ${prefs.hz ? "Hz" : "rad/s"}` : "0",
      ),
    );
    nodes.push(table);
  }
  // (And, once its line in the list was clicked, what that line is like, to set.)
  const edit = editing === sys.label && (editOpening || !$("tip").hidden);
  if (!edit && !editOpening) editing = null;
  if (!edit) return nodes.length ? nodes : null;
  // (A card of its own, under the one that says what the transfer function is.)
  const about = el("div", "part"),
    set = el("div", "part");
  about.append(...nodes);
  set.append(lookEditor(sys, target));
  return nodes.length ? [about, set] : [set];
};

// The line of a transfer function, as the page has set it (else as it was sent):
// `session.looks`, by its label: { color, style, width }, each only if it is set.
let editing = null,
  editOpening = false;
function lookOf(sys) {
  const own = session.looks[sys.label] || {};
  sys.color = cssColor(own.color) || sys.sent.color;
  sys.style = Object.hasOwn(DASHES, own.style) ? own.style : sys.sent.style;
  sys.width =
    Number.isFinite(own.width) && own.width > 0 ? clamp(own.width, 0.5, 12) : sys.sent.width;
}
// The key of an entry of the list: a short line as the curves are.
function keyLine(stroke, sys) {
  stroke.setAttribute("stroke", sys.color);
  stroke.setAttribute("stroke-width", Math.min(sys.width, 4));
  stroke.setAttribute("stroke-dasharray", DASHES[sys.style].map((d) => d * 0.6).join(" "));
}
function setLook(sys, li, what) {
  const own = Object.assign({}, session.looks[sys.label], what);
  for (const key of Object.keys(own))
    if (own[key] === sys.sent[key] || own[key] === null) delete own[key];
  if (Object.keys(own).length) session.looks[sys.label] = own;
  else delete session.looks[sys.label];
  lookOf(sys);
  const entry = li.isConnected ? li : [...$("systems").children].find((o) => o.system === sys);
  if (entry) keyLine(entry.querySelector(".key line"), sys);
  saveSession();
  // (Once a frame, however often a slider says so.)
  relooking.add(sys);
  if (!lookFrame)
    lookFrame = requestAnimationFrame(() => {
      lookFrame = 0;
      const those = [...relooking];
      relooking.clear();
      for (const s of those) relook(s);
    });
}
// Its curves told their new look, as they are: nothing is worked out again, no other
// transfer function's are touched, and a line is told only what is new to it (BokehJS takes
// a millisecond for each thing it is told). A plot that does not show is told when it does.
const relooking = new Set();
let lookFrame = 0;
function relook(sys) {
  const i = systems.indexOf(sys);
  if (i < 0) return;
  const was = sys.worn || sys.sent,
    color = was.color !== sys.color;
  for (const g of groups) {
    if (g.type === "rl") continue;
    if (!laidOut(g)) {
      (g.relook || (g.relook = new Set())).add(sys);
      continue;
    }
    dress(g, sys, i);
  }
  sys.worn = { color: sys.color, style: sys.style, width: sys.width };
  if (ofType("rl").some((g) => g.sys === sys)) makeLocusLines();
  if (color) showMargins();
  invalidate();
}
function dress(g, sys, i) {
  const paint = (l, props) => {
    if (!l) return;
    const of = JSON.stringify(props);
    if (l.worn === of) return;
    const first = l.worn === undefined,
      had = first ? {} : JSON.parse(l.worn),
      to = {};
    for (const [k, v] of Object.entries(props))
      if (first || JSON.stringify(had[k]) !== JSON.stringify(v)) to[k] = v;
    l.worn = of;
    l.line.glyph.setv(to);
    l.line.muted_glyph.setv(to);
  };
  const both = { line_color: sys.color, line_width: sys.width },
    only = { line_color: sys.color };
  for (const pane of g.panes) {
    if (g.time) {
      // (Each of its responses in dashes of its own, after the first: curveLine says which.)
      for (const l of pane.curves.values())
        if (l.sys === sys) {
          paint(l, both);
          if (l.styleOf !== sys.style) {
            l.styleOf = sys.style;
            l.dash = null;
          }
        }
    } else if (g.type === "sens") {
      paint(pane.lines[2 * i], both);
      paint(pane.lines[2 * i + 1], both);
      const r = (pane.roots || [])[i];
      if (r) {
        paint(r.unstable, { fill_color: sys.color });
        paint(r.nonminimum, { fill_color: sys.color });
      }
    } else {
      const l = pane.lines[i],
        all = { ...both, line_dash: DASHES[sys.style] };
      paint(l, all);
      if (l) paint(l.mirror, all);
      const m = (pane.marks || [])[i];
      if (m) for (const part of [m.all, m.main, m.caps]) paint(part, only);
    }
  }
}
const LOOK_NAMES = { solid: "Solid", dash: "Dashed", dot: "Dotted", dashdot: "Dash-dotted" };
function lookEditor(sys, li) {
  const box = el("div", "look"),
    shows = [];
  const show = () => {
    for (const f of shows) f();
  };
  // Its colour: one of the theme's, the one it was sent with, or any other.
  const colors = [
    ...new Set([
      sys.sent.color,
      ...Array.from({ length: CATS }, (_, i) => cssColor(themeColor(`--cat-${i + 1}`))),
    ]),
  ];
  const swatches = el("div", "swatches"),
    other = el("label", "swatch-edit", "Other "),
    pick = el("input");
  swatches.setAttribute("role", "group");
  swatches.setAttribute("aria-label", "Colour");
  for (const c of colors) {
    const b = el("button", "swatch");
    b.type = "button";
    b.style.setProperty("--c", c);
    b.setAttribute("aria-label", c === sys.sent.color ? "The colour it was sent with" : "Colour");
    b.onclick = () => {
      setLook(sys, li, { color: c });
      show();
    };
    shows.push(() => b.setAttribute("aria-pressed", sys.color === c));
    swatches.append(b);
  }
  pick.type = "color";
  pick.setAttribute("aria-label", "Another colour");
  pick.oninput = () => {
    setLook(sys, li, { color: cssColor(pick.value) });
    show();
  };
  shows.push(() => {
    if (document.activeElement !== pick)
      pick.value = /^#[0-9a-f]{6}$/i.test(sys.color) ? sys.color : "#000000";
  });
  other.append(pick);
  swatches.append(other);
  // Its dashes.
  const seg = el("span", "seg");
  seg.setAttribute("role", "group");
  seg.setAttribute("aria-label", "Line style");
  for (const style of Object.keys(DASHES)) {
    const b = el("button");
    b.type = "button";
    b.setAttribute("aria-label", LOOK_NAMES[style]);
    b.innerHTML = `<svg width="30" height="10" viewBox="0 0 30 10" aria-hidden="true"><line x1="1" x2="29" y1="5" y2="5" stroke="currentColor" stroke-width="2" stroke-dasharray="${DASHES[style].map((d) => d * 0.6).join(" ")}"/></svg>`;
    b.onclick = () => {
      setLook(sys, li, { style });
      show();
    };
    shows.push(() => b.setAttribute("aria-pressed", sys.style === style));
    seg.append(b);
  }
  const styles = el("div", "pairs");
  styles.append(el("span", "", "Style"), seg);
  // Its width: a `.field`, as the numbers of the panel are.
  const field = el("div", "field"),
    head = el("div", "field-head"),
    label = el("label", "", "Width"),
    number = el("input"),
    slider = el("input");
  ui.number(number);
  number.min = 0.5;
  number.max = 12;
  number.step = 0.5;
  slider.type = "range";
  slider.min = 0.5;
  slider.max = 8;
  slider.step = 0.25;
  slider.setAttribute("aria-label", "Width");
  const width = (v) => {
    if (Number.isFinite(v) && v > 0) {
      setLook(sys, li, { width: clamp(v, 0.5, 12) });
      show();
    }
  };
  slider.oninput = () => width(Number(slider.value));
  number.onchange = () => width(Number(number.value));
  shows.push(() => {
    if (document.activeElement !== number) number.value = String(sys.width);
    slider.value = String(sys.width);
  });
  head.append(label, number);
  field.append(head, slider);
  // (Back to what was sent.)
  const reset = el("button", "", "As Sent");
  reset.type = "button";
  reset.onclick = () => {
    setLook(sys, li, { color: null, style: null, width: null });
    show();
  };
  shows.push(() => {
    reset.disabled = !session.looks[sys.label];
  });
  const buttons = el("div", "buttons");
  buttons.append(reset);
  box.append(swatches, styles, field, buttons);
  show();
  return box;
}

// ---- The list of the transfer functions -----------------------------------------------

let litBy = null;
// The transfer function that stands out: its curves as they are, the others dim.
// (While one is held in view, `focused`, only that one does, but for one carried from the
// list over a plot, "drag".)
function light(sys, by) {
  if (focused && by !== "focus" && by !== "drag") return;
  if (lit === sys && litBy === (sys ? by : null)) return;
  lit = sys;
  litBy = sys ? by : null;
  const shows = !!sys && (prefs.highlight || (by !== "plot" && by !== "list"));
  for (const li of $("systems").children) li.classList.toggle("hover", shows && li.system === sys);
  invalidate();
}
// Hold one in view (a middle click on its curve): it stands out, and the plots' tips are of
// it, wherever the mouse is, until it is let go (a middle click again). Nothing to let go.
function setFocus(sys) {
  focused = null;
  light(sys || null, "focus");
  focused = sys || null;
  for (const li of $("systems").children)
    li.classList.toggle("focused", !!focused && li.system === focused);
  pointed();
}

function setShown(change) {
  for (const sys of systems) {
    const on = change(sys);
    // (One that is in no plot and is shown again is in the plots it was sent for.)
    // (One that is in no plot is in the plots it was sent for again; with none of those,
    // there is nothing to show of it until it is carried onto a plot.)
    if (on === !sys.hidden) delete session.shown[sys.label];
    else session.shown[sys.label] = on;
    // (Shown so, it shows in every plot it is in. `change.all`: of which that is so, where
    // the others are left as they are; without it, of all.)
    if (on && (!change.all || change.all(sys)) && hidIn(sys).length) setHid(sys, []);
  }
  if (focused && !isShown(focused)) setFocus(null);
  if (lit && !isShown(lit)) light(null);
  showList();
  // (A plot that is fitted follows what shows.)
  for (const g of groups) if (g.auto && laidOut(g)) g.fit();
  saveSession();
  invalidate();
}
// The eye of an entry has three states: open, the transfer function shows in the plots it
// is in; dashed, it is hidden for now, in all of them, and a click shows it there again;
// closed, it is in no plot (until it is carried onto one). A click goes between the first
// two; held for `EYE_HOLD` ms, the eye takes it out of every plot.
const EYE_HOLD = 500;
let eyeHold = 0,
  eyeHeld = false;
const toggle = (sys) => {
  if (nowhere(sys)) return;
  // (Hidden for now anywhere, it shows again in all its plots; else it is hidden in all.)
  const show = hidSomewhere(sys),
    change = (s) => (s === sys ? show : isShown(s));
  change.all = (s) => s === sys;
  setShown(change);
};
function removeEverywhere(sys) {
  setParts(sys, []);
  flag(session.time, sys, false, sys.wantsTime);
  for (const plot of lociOf(sys)) session.loci[plot] = "";
  delete session.shown[sys.label];
  if (session.hid) delete session.hid[sys.label];
  if (focused === sys) setFocus(null);
  if (lit === sys) light(null);
  makeLocusLines();
  changed();
}

// ---- Variable transfer functions -----------------------------------------------------------
// One that is one of several of the others, chosen in the list: `control_plots_var` in
// Julia, or the list's "Add New". What the page says of them is `session.vars` by
// label: of its own, { choice, removed } (it can be any of the others but those taken out
// of its list); of one of the file's, { choice }; null takes one of the file's away. It is
// made as a derived one is, of the one it is (`sys.variable`: `expr` the one it is,
// `offered` those it can be), so what is made of it follows when another is chosen.
function setVar(label, patch) {
  session.vars[label] = Object.assign({}, session.vars[label], patch);
  show(lastDoc);
}
function removeVar(label) {
  if (fileVars.has(label)) session.vars[label] = null;
  else delete session.vars[label];
  show(lastDoc);
}
// (Whether `sys` is made of `target`, by way of the others too.)
function madeOf(sys, target, seen = new Set()) {
  if (sys === target) return true;
  if (!sys || seen.has(sys) || !(sys.derived || sys.variable)) return false;
  seen.add(sys);
  const d = sys.derived,
    all = systems.map((o) => o.label);
  const of = d
    ? [...namedIn(d.closed ? d.direct : d.expr, all), ...(d.closed ? namedIn(d.loop, all) : [])]
    : [sys.variable.expr];
  return of.some((l) =>
    madeOf(
      systems.find((o) => o.label === l),
      target,
      seen,
    ),
  );
}
// A transfer function carried onto a variable's entry is one more that it can be: what
// letting go there does, and does.
function intoVar(sys, target) {
  const v = target.variable,
    a = sys.label,
    b = target.label;
  if (sys === target) return { say: `${b} cannot be itself` };
  if (madeOf(sys, target)) return { say: `${a} is made of ${b}` };
  if (v.offered.includes(a)) return { say: `${b} can be ${a} already` };
  return { can: true, say: `Add ${a} to what ${b} can be` };
}
function addToVar(sys, target) {
  const had = session.vars[target.label] || {};
  if (fileVars.has(target.label))
    setVar(target.label, {
      added: [...new Set([...(Array.isArray(had.added) ? had.added : []), sys.label])],
    });
  else
    setVar(target.label, {
      removed: (Array.isArray(had.removed) ? had.removed : []).filter((l) => l !== sys.label),
    });
}
async function addVar() {
  const taken = (v) =>
    systems.some((o) => o.label === v) || systems.broken.some((b) => b.spec.label === v);
  let n = 1;
  while (taken("V" + n)) n++;
  const label = await ui.ask({
    title: "New Variable Transfer Function",
    icon: VAR_ICON,
    label: "Label",
    value: "V" + n,
    ok: "Add",
    check: (v) =>
      /[+\-*/()−·×]/.test(v)
        ? "A label cannot have +, −, *, / or brackets in it"
        : taken(v)
          ? "Another transfer function has this label"
          : "",
  });
  if (!label) return;
  const first = systems.find((o) => o.listed && !o.variable) || systems[0];
  setVar(label, { choice: first ? first.label : "", removed: [] });
}
// The dropdown of a variable's entry: which of the others it is. Of one that the page made,
// each can be taken out of the list (not the one it is).
const WHEEL_PICK = { sum: 0, at: 0, over: null };
function varPicker(host, sys) {
  const v = sys.variable,
    own = !fileVars.has(sys.label);
  for (const type of ["click", "pointerdown", "mousedown", "contextmenu"])
    host.addEventListener(type, (e) => e.stopPropagation());
  // (The wheel over it chooses the one before or after: a step for each notch, or for as
  // much of a touchpad's as a notch is. While the mouse is on it, the transfer function
  // does not stand out in the plots: what is looked at is how they change with the choice.)
  host.addEventListener(
    "wheel",
    (e) => {
      if (e.ctrlKey || !e.deltaY) return;
      e.preventDefault();
      e.stopPropagation();
      const now = performance.now();
      if (now - WHEEL_PICK.at > 400 || Math.sign(e.deltaY) !== Math.sign(WHEEL_PICK.sum))
        WHEEL_PICK.sum = 0;
      WHEEL_PICK.at = now;
      WHEEL_PICK.sum +=
        e.deltaMode === 1 ? e.deltaY * 40 : e.deltaMode === 2 ? e.deltaY * 800 : e.deltaY;
      if (Math.abs(WHEEL_PICK.sum) < 60) return;
      const by = Math.sign(WHEEL_PICK.sum),
        to = v.offered[v.offered.indexOf(v.expr) + by];
      WHEEL_PICK.sum = 0;
      if (to) {
        WHEEL_PICK.over = sys.label;
        setVar(sys.label, { choice: to });
      }
    },
    { passive: false },
  );
  host.addEventListener("mouseenter", () => {
    WHEEL_PICK.over = sys.label;
    if (litBy === "list") light(null);
  });
  host.addEventListener("mouseleave", () => {
    WHEEL_PICK.over = null;
    if (host.closest("li").matches(":hover") && isShown(sys) && !lit) light(sys, "list");
  });
  ui.dropdown(host, {
    label: `Which transfer function ${sys.label} is`,
    floats: true,
    most: 8,
    face: () => ({
      html: el("span", "", v.expr).outerHTML,
      tip: `${sys.label} is ${v.expr}. Choose another`,
    }),
    items: () =>
      v.offered.map((l) => ({
        label: l,
        selected: l === v.expr,
        run: () => {
          if (l !== v.expr) setVar(sys.label, { choice: l });
        },
        remove:
          l !== v.expr && (own || (v.added || []).includes(l))
            ? {
                tip: `Take ${l} out of this list`,
                run: () =>
                  setVar(
                    sys.label,
                    own
                      ? { removed: [...new Set([...(v.removed || []), l])] }
                      : { added: v.added.filter((o) => o !== l) },
                  ),
              }
            : undefined,
      })),
  });
}
// ---- Derived transfer functions: the page's own ------------------------------------------
// What the page says of the derived ones is `session.derived`, by label (null: one of the
// file's is taken away). Set, they are all made again.
function setDerived(spec, was) {
  if (was && was !== spec.label) {
    dropDerived(was);
    // (What was set of it goes with it to its new name.)
    for (const m of ["shown", "hid", "time", "wires", "span", "plots", "margins", "looks"]) {
      if (session[m] && Object.hasOwn(session[m], was)) {
        session[m][spec.label] = session[m][was];
        delete session[m][was];
      }
    }
  }
  session.derived[spec.label] = {
    description: spec.description,
    closed: spec.closed,
    expr: spec.expr,
    direct: spec.direct,
    loop: spec.loop,
  };
  show(lastDoc);
}
function dropDerived(label) {
  if (fileDerived.has(label)) session.derived[label] = null;
  else delete session.derived[label];
}
function removeDerived(label) {
  dropDerived(label);
  show(lastDoc);
}
// What is wrong with `spec` as a derived transfer function, "" if nothing: `was` is the
// label of the one it is another say of, if it is.
function derivedProblem(spec, was) {
  if (!spec.label) return "";
  if (/[+\-*/()−·×]/.test(spec.label)) return "A label cannot have +, −, *, / or brackets in it";
  if (
    spec.label !== was &&
    (systems.some((o) => o.label === spec.label) ||
      systems.broken.some((b) => b.spec.label === spec.label))
  )
    return "Another transfer function has this label";
  const others = systems.filter((o) => o.label !== was),
    labels = others.map((o) => o.label);
  // (Not of itself, by way of the others either.)
  const uses = (label, seen) => {
    const o = systems.find((x) => x.label === label);
    if (!o || !(o.derived || o.variable) || seen.has(label)) return false;
    seen.add(label);
    const d = o.derived,
      all = systems.map((x) => x.label);
    return (
      d
        ? [...namedIn(d.closed ? d.direct : d.expr, all), ...(d.closed ? namedIn(d.loop, all) : [])]
        : [o.variable.expr]
    ).some((l) => l === was || uses(l, seen));
  };
  const get = (label) => {
    if (was && uses(label, new Set())) throw new Error(`${label} is made of ${was}`);
    return others.find((o) => o.label === label);
  };
  try {
    derive(spec, get, labels);
  } catch (e) {
    return String(e.message || e);
  }
  return "";
}
// The picture of what is asked: what goes in, the box (or the two of a closed loop), what
// comes out. The boxes say what is written for them.
function derivedPicture(spec) {
  const svg = document.createElementNS(SVG, "svg"),
    closed = spec.closed;
  const short = (t, name) => {
    t = String(t).trim();
    return !t ? name : t.length > 22 ? t.slice(0, 21) + "…" : t;
  };
  const W = 420,
    H = closed ? 132 : 64,
    y = 32;
  svg.setAttribute("viewBox", `0 0 ${W} ${H}`);
  svg.setAttribute("width", W);
  svg.setAttribute("height", H);
  const add = (tag, attrs, text) => {
    const n = document.createElementNS(SVG, tag);
    for (const [k, v] of Object.entries(attrs)) n.setAttribute(k, v);
    if (text !== undefined) n.textContent = text;
    svg.append(n);
    return n;
  };
  const arrow = (x, yy, dir) =>
    add("path", {
      class: "head",
      d:
        dir === "r"
          ? `M${x - 7} ${yy - 4}L${x} ${yy}l-7 4z`
          : dir === "l"
            ? `M${x + 7} ${yy - 4}L${x} ${yy}l7 4z`
            : `M${x - 4} ${yy + 7}L${x} ${yy}l4 7z`,
    });
  const box = (x, yy, w, text, empty) => {
    add("rect", { class: "box", x, y: yy - 15, width: w, height: 30, rx: 5 });
    add(
      "text",
      { class: empty ? "says empty" : "says", x: x + w / 2, y: yy + 4, "text-anchor": "middle" },
      text,
    );
  };
  if (!closed) {
    add("path", { d: `M24 ${y}H120M300 ${y}H396` });
    arrow(120, y, "r");
    arrow(396, y, "r");
    box(120, y, 180, short(spec.expr, "Expression"), !String(spec.expr).trim());
    add("text", { x: 24, y: y - 8 }, "input");
    add("text", { x: 396, y: y - 8, "text-anchor": "end" }, "output");
    return svg;
  }
  const yb = 100,
    xs = 78,
    xd = 340;
  add("path", {
    d: `M16 ${y}H${xs - 9}M${xs + 9} ${y}H130M290 ${y}H404M${xd} ${y}V${yb}H290M130 ${yb}H${xs}V${y + 9}`,
  });
  arrow(xs - 9, y, "r");
  arrow(130, y, "r");
  arrow(404, y, "r");
  arrow(290, yb, "l");
  arrow(xs, y + 9, "u");
  add("circle", { cx: xs, cy: y, r: 9 });
  add("circle", { class: "dot", cx: xd, cy: y, r: 3 });
  box(130, y, 160, short(spec.direct, "Direct Path"), !String(spec.direct).trim());
  box(130, yb, 160, short(spec.loop, "Loop Function"), !String(spec.loop).trim());
  add("text", { x: 16, y: y - 8 }, "input");
  add("text", { x: 404, y: y - 8, "text-anchor": "end" }, "output");
  add("text", { x: xs - 20, y: y - 8 }, "+");
  add("text", { x: xs + 8, y: y + 26 }, "−");
  return svg;
}
// The dialog that makes one, or says another thing of one that there is (`was`, its spec):
// its label, a description, and what it is, of an open loop (an expression) or of a closed
// one (the direct path and the loop function). `seed`: a label to start the expression with.
function derivedDialog(was, seed) {
  if (document.querySelector("dialog[open]")) return;
  const spec = was
    ? Object.assign({}, was)
    : { label: "", description: "", closed: false, expr: seed || "", direct: seed || "", loop: "" };
  if (was && was.closed) spec.expr = "";
  else if (was) {
    spec.direct = was.expr;
    spec.loop = "";
  }
  const box = el("dialog", "dialog derived-dialog"),
    form = el("form");
  form.method = "dialog";
  const head = el("h2");
  head.innerHTML = ui.lineIcon(DERIVED_ICON, 18) + "<span></span>";
  head.lastChild.textContent = was
    ? `Derived Transfer Function ${was.label}`
    : "New Derived Transfer Function";
  const field = (name, key, hint) => {
    const label = el("label", "ask"),
      input = el("input");
    input.type = "text";
    input.value = spec[key];
    input.spellcheck = false;
    input.autocomplete = "off";
    if (hint) input.placeholder = hint;
    input.oninput = () => {
      spec[key] = input.value;
      refresh();
    };
    label.append(el("span", "", name), input);
    return label;
  };
  const names = systems.slice(0, 2).map((o) => o.label);
  const label = field("Label", "label", "T"),
    description = field("Description", "description", "What it is (optional)");
  const expr = field(
    "Expression",
    "expr",
    names.length > 1 ? `${names[0]} * ${names[1]}` : "G * K",
  );
  const direct = field(
      "Direct Path",
      "direct",
      names.length > 1 ? `${names[0]} * ${names[1]}` : "G * K",
    ),
    loop = field("Loop Function", "loop", "1");
  const row = el("div"),
    seg = el("span", "seg");
  const way = (name, closed, tip) => {
    const b = el("button", "", name);
    b.type = "button";
    b.dataset.label = name;
    b.dataset.tip = tip;
    b.onclick = () => {
      spec.closed = closed;
      refresh();
    };
    return b;
  };
  const openBtn = way(
      "Open Loop",
      false,
      "An expression of the others' labels, with +, −, * and /",
    ),
    closedBtn = way(
      "Closed Loop",
      true,
      "A loop closed around two such: direct / (1 + direct * loop)",
    );
  seg.append(openBtn, closedBtn);
  row.append(el("span", "lbl", "Loop"), seg);
  const pairs = el("div", "pairs");
  pairs.append(row);
  const picture = el("div", "picture"),
    note = el("p", "note problem");
  const buttons = el("div", "buttons"),
    cancel = el("button", "", "Cancel"),
    go = el("button", "primary"),
    remove = el("button", "danger");
  cancel.type = "button";
  go.type = "submit";
  remove.type = "button";
  go.innerHTML = ui.lineIcon(DERIVED_ICON) + `<span>${was ? "Change" : "Create"}</span>`;
  remove.innerHTML = ui.lineIcon(TRASH_ICON) + "<span>Delete</span>";
  remove.dataset.tip = "Take this derived transfer function away";
  buttons.append(...(was ? [remove] : []), cancel, go);
  // The others, to write it of: label and description, each with the tip that its entry of
  // the list has. A click writes the label where the keyboard is (or was) in an expression.
  const avail = el("div", "avail"),
    table = el("table"),
    body = el("tbody");
  let writing = null;
  for (const f of [expr, direct, loop])
    f.querySelector("input").addEventListener("focus", (e) => {
      writing = e.target;
    });
  for (const sys of systems) {
    if (was && sys.label === was.label) continue;
    const tr = el("tr");
    tr.system = sys;
    tr.append(
      el("td", "name", sys.label),
      described(sys.derived ? sys.description || sys.made : sys.description, "about", "td"),
    );
    tr.onclick = () => {
      const input =
        writing && !writing.closest("[hidden]")
          ? writing
          : (spec.closed ? direct : expr).querySelector("input");
      const a = input.selectionStart ?? input.value.length,
        b = input.selectionEnd ?? a;
      input.setRangeText(sys.label, a, b, "end");
      input.focus();
      input.dispatchEvent(new Event("input"));
    };
    body.append(tr);
  }
  table.append(body);
  avail.append(table);
  const availHead = el("p", "avail-head", "Available transfer functions");
  form.append(
    head,
    label,
    description,
    pairs,
    picture,
    expr,
    direct,
    loop,
    note,
    availHead,
    avail,
    buttons,
  );
  ui.glide(avail);
  box.append(form);
  document.body.append(box);
  const said = () =>
    derivedSpec(
      {
        description: spec.description,
        closed: spec.closed,
        expr: spec.expr,
        direct: spec.direct,
        loop: spec.loop,
      },
      spec.label.trim(),
    );
  function refresh() {
    openBtn.setAttribute("aria-pressed", !spec.closed);
    closedBtn.setAttribute("aria-pressed", spec.closed);
    expr.hidden = spec.closed;
    direct.hidden = loop.hidden = !spec.closed;
    picture.replaceChildren(derivedPicture(spec));
    const s = said(),
      blank = !s.label || (s.closed ? !s.direct.trim() || !s.loop.trim() : !s.expr.trim());
    const problem = blank ? "" : derivedProblem(s, was && was.label);
    note.textContent = problem;
    go.disabled = blank || !!problem;
  }
  cancel.onclick = () => box.close("");
  remove.onclick = () => box.close("remove");
  form.onsubmit = (e) => {
    e.preventDefault();
    refresh();
    if (!go.disabled) box.close("ok");
  };
  box.onclose = () => {
    tip.hide();
    box.remove();
    if (box.returnValue === "ok") setDerived(said(), was && was.label);
    else if (box.returnValue === "remove") removeDerived(was.label);
  };
  box.showModal();
  refresh();
  const first = label.querySelector("input");
  first.focus();
  first.select();
}
function showList() {
  PARAMS.said = brokenSays(systems);
  for (const g of groups) if (g.showHidden) g.showHidden();
  const list = $("systems");
  list.textContent = "";
  const listed = systems.filter((sys) => sys.listed),
    others = systems.filter((sys) => !sys.listed);
  const entry = (sys) => {
    const on = visible(sys),
      li = el("li", on ? "" : "off");
    li.system = sys;
    const key = document.createElementNS(SVG, "svg");
    key.setAttribute("class", "key");
    key.setAttribute("width", 26);
    key.setAttribute("height", 10);
    key.setAttribute("viewBox", "0 0 26 10");
    const stroke = document.createElementNS(SVG, "line");
    stroke.setAttribute("x1", 1);
    stroke.setAttribute("x2", 25);
    stroke.setAttribute("y1", 5);
    stroke.setAttribute("y2", 5);
    keyLine(stroke, sys);
    key.append(stroke);
    // (A click on it: the entry's tip has its colour, dashes and width to set, under the rest.)
    key.addEventListener("click", (e) => {
      e.stopPropagation();
      // (Again: they go.)
      const open = editing === sys.label && !!$("tip").querySelector(".look");
      editing = open ? null : sys.label;
      editOpening = true;
      tip.hide("control");
      tip.show(li);
      editOpening = false;
    });
    const eye = el("button");
    // (Shown or hidden, in every plot that it is in: which plots those are is set by
    // carrying it onto a plot, and by a plot's right-click menu.)
    const none = nowhere(sys);
    eye.type = "button";
    eye.className = "eye";
    // (Dashed too while it is hidden in some of its plots only: `hideIn`.)
    const some = !none && isShown(sys) && hidSomewhere(sys),
      open = on && !some;
    eye.innerHTML = lineIcon(open ? EYE_ICON : none ? EYE_OFF_ICON : EYE_SOME_ICON);
    eye.dataset.tip = open
      ? "Hide in every plot for now. Hold to remove it from every plot"
      : none
        ? "In no plot. Drag it onto a plot"
        : some
          ? `Hidden for now in ${everyPlotOf(sys)
              .filter((plot) => hidAt(sys, plot))
              .map(titleOf)
              .join(", ")}. Click to show it in all its plots again; hold to remove it from them`
          : "Hidden for now. Click to show it in its plots again; hold to remove it from them";
    eye.setAttribute("aria-label", `${open ? "Hide" : "Show"} ${sys.label}`);
    eye.setAttribute("aria-pressed", open);
    // (Held: out of every plot. The click that the hold ends with is not one.)
    eye.onpointerdown = (e) => {
      if (e.button !== 0 || none) return;
      clearTimeout(eyeHold);
      eyeHold = setTimeout(() => {
        eyeHeld = true;
        removeEverywhere(sys);
      }, EYE_HOLD);
    };
    eye.onpointerup = eye.onpointerleave = () => clearTimeout(eyeHold);
    // (Whether its margins are in the panel's table.)
    const margins = el("button", "time"),
      margined = inMargins(sys);
    margins.type = "button";
    margins.innerHTML = lineIcon(MARGINS_ICON);
    margins.setAttribute("aria-label", `Stability margins of ${sys.label}`);
    margins.setAttribute("aria-pressed", margined);
    margins.dataset.tip = margined
      ? "Remove its margins from the table"
      : "Add its margins to the table";
    margins.onclick = (e) => {
      e.stopPropagation();
      setMargined(sys, !margined);
    };
    // (While it is held in view: a pin after its name, which lets it go.)
    const pin = el("button", "icon pin");
    pin.type = "button";
    pin.innerHTML = lineIcon(PIN_ICON, 14);
    pin.dataset.tip = "(Middle Click, Esc) Held in view. Click to let go";
    pin.setAttribute("aria-label", `Let go of ${sys.label}`);
    pin.onclick = (e) => {
      e.stopPropagation();
      setFocus(null);
    };
    // (One that is kept as samples of its response, not as zeros, poles and a gain: said
    // after its name.)
    const sampled = sys.sampled ? el("span", "sampled") : "";
    if (sampled) {
      sampled.innerHTML = lineIcon(SAMPLES_ICON, 14);
      sampled.dataset.tip =
        "Kept as samples of its frequency response, not as zeros and poles: " +
        "read between them. No root locus and no time response";
      sampled.setAttribute("aria-label", "Kept as samples");
    }
    li.append(key, el("span", "name", sys.label), sampled, pin, margins, eye);
    // (A variable: before those, which of the others it is.)
    if (sys.variable) {
      const pick = el("span", "which");
      margins.before(pick);
      varPicker(pick, sys);
    }
    li.classList.toggle("focused", focused === sys);
    li.onclick = () => {
      if (eyeHeld) {
        eyeHeld = false;
        return;
      }
      toggle(sys);
    };
    carrySystem(li, sys);
    li.onmouseenter = () => {
      if (isShown(sys) && WHEEL_PICK.over !== sys.label) light(sys, "list");
    };
    // (A middle click holds it in view, as on its curve.)
    li.onmousedown = (e) => {
      if (e.button === 1) {
        e.preventDefault();
        setFocus(focused === sys ? null : isShown(sys) ? sys : null);
      }
    };
    li.onmouseleave = () => {
      if (litBy === "list") light(null);
    };
    li.oncontextmenu = (e) => {
      e.preventDefault();
      ui.openMenu(e.clientX, e.clientY, [
        ...(nowhere(sys)
          ? []
          : [
              {
                label: hidSomewhere(sys) ? "Show Again" : "Hide for Now",
                icon: hidSomewhere(sys) ? EYE_ICON : EYE_SOME_ICON,
                run: () => toggle(sys),
              },
              {
                label: "Remove from Every Plot",
                icon: X_ICON,
                danger: true,
                run: () => removeEverywhere(sys),
              },
            ]),
        { label: "Show Only This", icon: ONLY_ICON, run: () => setShown((s) => s === sys) },
        { label: "Show All", icon: EYE_ICON, run: () => setShown(() => true) },
        focused === sys
          ? { label: "Let Go (Middle Click)", icon: UNFOCUS_ICON, run: () => setFocus(null) }
          : { label: "Hold in View (Middle Click)", icon: FOCUS_ICON, run: () => setFocus(sys) },
        ...(sys.variable
          ? [
              null,
              {
                label: "Delete Variable",
                icon: TRASH_ICON,
                danger: true,
                run: () => removeVar(sys.label),
              },
            ]
          : []),
        ...(sys.derived
          ? [
              null,
              {
                label: "Edit Derived Transfer Function…",
                icon: EDIT_ICON,
                run: () => derivedDialog(sys.derived),
              },
              {
                label: "Delete",
                icon: TRASH_ICON,
                danger: true,
                run: () => removeDerived(sys.label),
              },
            ]
          : []),
      ]);
    };
    return li;
  };
  // (One that is written with parameters is with the variables; one that is made of others
  // too, with the derived ones.)
  const made = (sys) => !!sys.derived || (!!sys.parametric && sys.parametric.refs.length > 0),
    varies = (sys) => !!sys.variable || (!!sys.parametric && !made(sys));
  const brokenTip = (b) =>
    `Could not be made: ${b.problem}` +
    (b.spec.params.length ? `\nParameters: ${b.spec.params.join(", ")}` : "");
  for (const sys of listed) if (!made(sys) && !varies(sys)) list.append(entry(sys));
  if (!systems.length && !systems.broken.length) list.append(el("li", "none", "None yet."));
  // The derived ones, under a line: where a transfer function is dragged to make one (the
  // `zone`). One that could not be made is there by name, and says why.
  // The variables, under a line: each with which of the others it is, to choose; and a row
  // that adds one.
  if (systems.length || systems.broken.length) {
    // (The line parts them from those above: none without those.)
    if (list.children.length) list.append(el("li", "none rule"));
    list.append(el("li", "none head", "Variable transfer functions"));
    for (const sys of listed) if (varies(sys)) list.append(entry(sys));
    for (const b of systems.broken) {
      if (!b.spec.var && !(b.spec.parametric && !b.spec.refs.length)) continue;
      const li = el("li", "other broken");
      li.append(el("span", "name", b.spec.label));
      // (One written with parameters, which their values do not allow: there again once
      // they do.)
      if (b.spec.parametric) li.dataset.tip = brokenTip(b);
      else {
        li.dataset.tip = `Could not be made: ${b.problem}\nClick to delete it`;
        li.onclick = () => removeVar(b.spec.label);
      }
      list.append(li);
    }
    const add = el("li", "none add");
    add.innerHTML = lineIcon(PLUS_ICON);
    add.append(el("span", "", "Add New"));
    add.dataset.tip = "A transfer function that is one of the others, chosen here";
    add.onclick = addVar;
    list.append(add);
  }
  if (systems.length || systems.broken.length) {
    const zone = (li) => {
      li.classList.add("zone");
      return li;
    };
    const derived = listed.filter(made);
    list.append(el("li", "none rule"), zone(el("li", "none head", "Derived transfer functions")));
    for (const sys of derived) list.append(zone(entry(sys)));
    for (const b of systems.broken) {
      if (b.spec.var || (b.spec.parametric && !b.spec.refs.length)) continue;
      const li = zone(el("li", "other broken"));
      li.append(el("span", "name", b.spec.label));
      if (b.spec.parametric) {
        li.dataset.tip = brokenTip(b);
        list.append(li);
        continue;
      }
      li.dataset.tip = `Could not be made: ${b.problem}\nClick to change it`;
      li.onclick = () => derivedDialog(b.spec);
      li.oncontextmenu = (e) => {
        e.preventDefault();
        ui.openMenu(e.clientX, e.clientY, [
          {
            label: "Edit Derived Transfer Function…",
            icon: EDIT_ICON,
            run: () => derivedDialog(b.spec),
          },
          {
            label: "Delete",
            icon: TRASH_ICON,
            danger: true,
            run: () => removeDerived(b.spec.label),
          },
        ]);
      };
      list.append(li);
    }
    if (
      !derived.length &&
      !systems.broken.some((b) => !b.spec.var && !(b.spec.parametric && !b.spec.refs.length))
    )
      list.append(
        zone(el("li", "none hint", "Drag transfer functions into this area to create new ones")),
      );
  }
  // Those that are only there for the others (`visible = false`): under a line, by name,
  // each with its tip, and nothing to show them or to set their lines with.
  if (others.length) {
    list.append(el("li", "none rule"), el("li", "none head", "Other available transfer functions"));
    for (const sys of others) {
      const li = el("li", "other");
      li.system = sys;
      li.append(el("span", "name", sys.label));
      carrySystem(li, sys);
      list.append(li);
    }
  }
  // (To show: one that is hidden for now, in all its plots or in one of them.)
  $("show-all").disabled =
    !listed.length || listed.every((sys) => isShown(sys) && !hidSomewhere(sys));
  $("hide-all").disabled = !systems.some(isShown);
  showMargins();
  const cards = $("cards");
  cards.classList.toggle("scrolls", cards.scrollHeight > cards.clientHeight);
}

// ---- What the worker works out ----------------------------------------------------------------
// What the tables say of a transfer function (its margins, whether its closed loop is
// stable, the peaks, the bandwidth) is worked out by worker.js, off this thread, as soon as
// the transfer function is read (`askWorker`): until it is back the tables say so, a
// `.pending` row, and the Bode plot has no marks of it (`known`). The page can still work
// one out itself, at once (a tip that needs it; a browser without workers): the same
// numbers, from the same numerics.js.
const WORKER = {
  it: null,
  failed: false,
  told: 0,
  next: 1,
  waiting: new Map(),
  asked: new WeakSet(),
};
// (While a slider is moved, the numbers of one are others with every frame: it is asked
// again as soon as the last answer is back, and what comes back is said at once, `told`,
// though it may be of the numbers a frame or two before. At rest the last answer is of the
// numbers as they are.)
const known = (sys) => {
  if (sys.told) return true;
  if (PARAMS.unsaid.has(sys)) return false;
  for (const o of WORKER.waiting.values()) if (o === sys) return false;
  return true;
};
function askWorker() {
  if (WORKER.failed || typeof Worker !== "function") return;
  if (!WORKER.it) {
    try {
      WORKER.it = new Worker("worker.js");
      WORKER.it.onmessage = (e) => {
        const { id, out } = e.data || {},
          sys = WORKER.waiting.get(id);
        WORKER.waiting.delete(id);
        if (!sys) return;
        if (out) sys.take(out);
        // (Its numbers are others since it was asked: asked again.)
        if (!WORKER.asked.has(sys)) askWorker();
        workerSaid();
      };
      WORKER.it.onerror = (e) => {
        e.preventDefault();
        WORKER.failed = true;
        WORKER.waiting.clear();
        workerSaid();
      };
    } catch (e) {
      WORKER.failed = true;
      return;
    }
  }
  // (While a slider is moved, only of those in the tables: the others when it rests.)
  const tables = PARAMS.moving ? new Set(shownSystems().filter(inMargins)) : null;
  for (const sys of systems) {
    if (WORKER.asked.has(sys) || !sys.raw || !sys.take) continue;
    if (tables && !tables.has(sys)) continue;
    // (One question of each at a time: the next when the answer is back.)
    if ([...WORKER.waiting.values()].includes(sys)) continue;
    // (And while a slider is moved no more often than the tables say it, `WORKER_EVERY`:
    // asked again as soon as each answer is back, the worker was at work all the time.)
    if (tables) {
      const wait = (sys.askedAt || 0) + WORKER_EVERY - performance.now();
      if (wait > 0) {
        if (!WORKER.timer)
          WORKER.timer = setTimeout(() => {
            WORKER.timer = 0;
            askWorker();
          }, wait + 1);
        continue;
      }
      sys.askedAt = performance.now();
    }
    WORKER.asked.add(sys);
    const id = WORKER.next++;
    WORKER.waiting.set(id, sys);
    try {
      WORKER.it.postMessage({ id, raw: sys.raw });
    } catch (e) {
      WORKER.waiting.delete(id);
    }
  }
  // (Those of transfer functions that are gone: nobody waits for them.)
  for (const [id, sys] of WORKER.waiting) if (!systems.includes(sys)) WORKER.waiting.delete(id);
}
// The points of a time response of a closed loop with a delay, while a slider is moved: the
// run through time for the new numbers takes tens of milliseconds, which another thread
// spends (worker.js, one for each of `SIMS.most` runs that are asked of at once). The line
// `l` shows what it showed until the points are back, and then those, though another value
// may have come meanwhile: it is asked again then (`ptsT` is not its `T`). One question of a
// line at a time. Whether it was asked (else the page works it out itself).
const SIMS = {
  them: [],
  failed: false,
  next: 1,
  runs: new WeakMap(),
  runId: 1,
  most: 2,
  frame: 0,
  timer: 0,
};
// (A line is asked of at most every `SIM_EVERY` ms: its worker is not kept at work all the
// time that a slider moves, which is what heats a processor. As often as a screen of 30 Hz
// would show it.)
const SIM_EVERY = 33;
function askSim(l, kind, t0, t1, n) {
  if (SIMS.failed || typeof Worker !== "function") return false;
  if (l.simAsked) return true;
  const wait = (l.simAt || 0) + SIM_EVERY - performance.now();
  if (wait > 0) {
    if (!SIMS.timer)
      SIMS.timer = setTimeout(() => {
        SIMS.timer = 0;
        invalidate();
      }, wait + 1);
    return true;
  }
  l.simAt = performance.now();
  const T = l.T,
    sim = T.sim;
  if (!SIMS.runs.has(sim)) SIMS.runs.set(sim, SIMS.runId++);
  const run = SIMS.runs.get(sim),
    w = run % SIMS.most;
  if (!SIMS.them[w]) {
    try {
      const it = new Worker("worker.js");
      it.onmessage = (e) => {
        const { t, y, why, id, failed } = e.data || {},
          line = it.waiting.get(id);
        it.waiting.delete(id);
        // (One that the worker could not work out: the page does, from then on, else it
        // would be asked again with every frame.)
        if (failed) SIMS.failed = true;
        if (!line) return;
        line.simAsked = null;
        // (Of the transfer function that the line is still of, and newer than what shows.)
        if (t && line.sys === line.simOf.sys && line.ptsT !== line.T && id > (line.simShown || 0)) {
          line.simShown = id;
          line.points = { t, y, why };
          line.ptsT = line.simOf.T;
          line.rough = true;
          line.source.data = { x: t, y };
        }
        // (Drawn with the next frame, once for all that come before it.)
        if (!SIMS.frame)
          SIMS.frame = requestAnimationFrame(() => {
            SIMS.frame = 0;
            invalidate();
          });
      };
      it.onerror = (e) => {
        e.preventDefault();
        SIMS.failed = true;
        for (const line of it.waiting.values()) line.simAsked = null;
        invalidate();
      };
      it.waiting = new Map();
      SIMS.them[w] = it;
    } catch (e) {
      SIMS.failed = true;
      return false;
    }
  }
  const it = SIMS.them[w],
    id = SIMS.next++;
  it.waiting.set(id, l);
  l.simAsked = id;
  l.simOf = { T, sys: l.sys };
  const { made } = sim;
  it.postMessage({ id, sim: run, made, pick: T.pick, tau: T.tau, kind, t0, t1, n });
  return true;
}
// (Something came back: the tables and the marks say it, once for all that come together.)
let workerTold = 0;
let workerShown = 0;
const WORKER_EVERY = 100; // (ms between two of them while a slider is moved)
function workerSaid() {
  cancelAnimationFrame(workerTold);
  workerTold = requestAnimationFrame((now) => {
    if (PARAMS.moving && now - workerShown < WORKER_EVERY) {
      workerSaid();
      return;
    }
    workerShown = now;
    WORKER.told++;
    showMargins();
    invalidate();
  });
}
// (The last row of each in the two tables, shown again while new numbers are on their way.)
const MARGIN_ROWS = new WeakMap(),
  BAND_ROWS = new WeakMap();
// The rows that a table is to have, put into it: where it has as many, of the same cells,
// only what is another in them is changed (as with every answer while a slider is moved:
// a table made again is laid out and painted again, which cost frames).
const rowsFor = () => ({
  rows: [],
  append(...trs) {
    this.rows.push(...trs);
  },
});
function patchRows(body, rows) {
  const now = [...body.rows];
  const alike = (a, b) => a.cells.length === b.cells.length;
  if (now.length !== rows.length || !rows.every((tr, i) => alike(tr, now[i]))) {
    body.replaceChildren(...rows);
    return;
  }
  const copy = (to, from) => {
    for (const { name, value } of from.attributes)
      if (to.getAttribute(name) !== value) to.setAttribute(name, value);
    for (const { name } of [...to.attributes])
      if (!from.hasAttribute(name)) to.removeAttribute(name);
  };
  rows.forEach((tr, i) => {
    const old = now[i];
    if (tr === old) return;
    copy(old, tr);
    for (let j = 0; j < tr.cells.length; j++) {
      const a = old.cells[j],
        b = tr.cells[j];
      copy(a, b);
      if (a.innerHTML !== b.innerHTML) a.innerHTML = b.innerHTML;
    }
  });
}
function showMargins() {
  const into = $("margins").tBodies[0],
    body = rowsFor(),
    shown = shownSystems().filter(inMargins);
  for (const sys of shown) {
    if (!known(sys)) {
      // (On its way from the worker: the row as it was until then, so that nothing moves,
      // else that it is.)
      const was = MARGIN_ROWS.get(sys);
      if (was) {
        body.append(was);
        continue;
      }
      const tr = el("tr", "pending"),
        name = el("td"),
        wait = el("td", "num", "…");
      name.append(el("span", "", sys.label));
      wait.colSpan = 4;
      tr.append(name, wait);
      body.append(tr);
      continue;
    }
    const tr = el("tr"),
      name = el("td"),
      tag = el("span");
    // (Before its name, in its colour, whether the closed loop is stable: a check mark, a
    // cross, a warning sign if it is only just, or a question mark if that is not known.)
    const stable = el("span", "stable");
    stable.style.setProperty("--c", sys.color);
    stable.innerHTML = lineIcon(
      sys.stable === null
        ? UNKNOWN_ICON
        : !sys.stable
          ? ui.CROSS_ICON
          : sys.marginal
            ? MARGINAL_ICON
            : ui.CHECK_ICON,
    );
    stable.classList.add(
      sys.stable === null ? "unknown" : !sys.stable ? "no" : sys.marginal ? "sign" : "yes",
    );
    stable.dataset.tip =
      sys.stable === null
        ? "Unknown (sampled, or a delay with poles on the imaginary axis away from 0)"
        : !sys.stable
          ? "Closed loop unstable"
          : sys.marginal
            ? "Closed loop only just stable: " +
              (sys.least && sys.least.damping < 1e-3
                ? `poles ${num(sys.least.re, 3)} ± ${num(sys.least.im, 3)}j, damping ${num(sys.least.damping, 3)}`
                : `Nyquist curve within ${num(1 / sys.peak.s.value, 3)} of −1`)
            : "Closed loop stable";
    tag.append(stable, sys.label);
    name.append(tag);
    tr.append(name);
    // (Red only where it is what is wrong. A margin below zero is none of that in a loop
    // that is stable all the same: one of a plant that is not stable needs it so, and it
    // is then how far the gain can fall.)
    const where = (m) =>
      m.w === 0
        ? "at zero frequency"
        : m.w === Infinity
          ? "at an endless frequency"
          : "at " + frequency(m.w);
    // The gain margin, each way where there are both: how far the gain can fall, and rise.
    const M = sys.margins,
      both = sys.stable === true && M.down && M.up,
      gains = both ? [M.down, M.up] : M.gm ? [M.gm] : [];
    const gain = el("td", "num");
    gains.forEach((m, k) => {
      if (k) gain.append(el("br"));
      gain.append((both && m.value > 0 ? "+" : "") + num(m.value, 3) + " dB");
    });
    if (!gains.length) gain.textContent = "∞";
    if (M.gm && M.gm.value < 0 && sys.stable !== true) gain.classList.add("bad");
    gain.dataset.tip = !gains.length
      ? "The phase never reaches −180°"
      : gains
          .map(
            (m) =>
              `Phase −180° ${where(m)}${sys.stable === true ? (m.value < 0 ? `: the gain can fall ${num(-m.value, 3)} dB` : `: the gain can rise ${num(m.value, 3)} dB`) : ""}`,
          )
          .join("\n");
    const phase = el("td", "num", M.pm ? num(M.pm.value, 3) + "°" : "∞");
    if (M.pm && M.pm.value < 0 && sys.stable !== true) phase.classList.add("bad");
    phase.dataset.tip = M.pm ? "Gain 0 dB at " + frequency(M.pm.w) : "The gain never crosses 0 dB";
    tr.append(gain, phase);
    // The peaks of S and T: what the loop does at most to a disturbance and to noise.
    for (const [which, name] of [
      ["s", "S = 1 / (1 + L)"],
      ["t", "T = L / (1 + L)"],
    ]) {
      const p = sys.peak && sys.peak[which],
        td = el("td", "num", p ? num(p.value, 3) : "–");
      td.dataset.tip = !p
        ? "Unknown (stability unknown)"
        : !Number.isFinite(p.value)
          ? "Infinite: the closed loop is unstable"
          : `Peak ${num(DB * Math.log(p.value), 3)} dB ${where(p)}` +
            (which === "s" ? `\nNyquist curve within ${num(1 / p.value, 3)} of −1` : "");
      tr.append(td);
    }
    MARGIN_ROWS.set(sys, tr);
    body.append(tr);
  }
  if (!shown.length) {
    const tr = el("tr", "none"),
      td = el("td", "", systems.length ? "Nothing shows." : "None yet.");
    td.colSpan = 5;
    tr.append(td);
    body.append(tr);
  }
  patchRows(into, body.rows);
  showBandwidth(shown);
  // (While a slider is moved nothing is measured here, which would have the browser lay
  // the page out at once: the panel's width is fitted when it rests, `tallest` its cards.)
  if (PARAMS.moving) return;
  for (const card of tallest.cards) card.style.minHeight = "";
  fitSide();
}
// While a slider is moved, the two cards of the tables are as tall as they have been since
// it started, so that what is under them does not move as a loop has one margin more or
// less: told by a ResizeObserver, after the browser has laid the page out itself.
const tallest = { cards: [], seen: null };
function watchTallest() {
  tallest.cards = [$("margins").closest(".card"), $("bandwidth").closest(".card")];
  if (typeof ResizeObserver !== "function") return;
  tallest.seen = new ResizeObserver((entries) => {
    if (!PARAMS.moving) return;
    for (const e of entries) {
      const card = e.target,
        h = e.borderBoxSize && e.borderBoxSize[0] ? e.borderBoxSize[0].blockSize : 0;
      if (h > (parseFloat(card.style.minHeight) || 0)) card.style.minHeight = h + "px";
    }
  });
  for (const card of tallest.cards) if (card) tallest.seen.observe(card);
}
function showBandwidth(shown) {
  const into = $("bandwidth").tBodies[0],
    body = rowsFor();
  const says = {
    wb: (w) =>
      `|S| = −3 dB at ${frequency(w)}: the closed loop follows and rejects well below it\nTime constant about ${num(1 / w, 3)} s`,
    wc: (w) => `|L| = 0 dB at ${frequency(w)}\nTime constant about ${num(1 / w, 3)} s`,
    wbt: (w) => `|T| = −3 dB at ${frequency(w)}`,
  };
  const never = {
    wb: "|S| never rises through −3 dB",
    wc: "|L| never falls through 0 dB",
    wbt: "|T| never falls through −3 dB",
  };
  for (const sys of shown) {
    if (!known(sys)) {
      const was = BAND_ROWS.get(sys);
      if (was) {
        body.append(was);
        continue;
      }
      const tr = el("tr", "pending"),
        name = el("td"),
        wait = el("td", "num", "…");
      name.append(el("span", "", sys.label));
      wait.colSpan = 3;
      tr.append(name, wait);
      body.append(tr);
      continue;
    }
    const tr = el("tr"),
      name = el("td"),
      tag = el("span"),
      B = sys.bandwidth;
    tag.append(keyDot(sys.color), sys.label);
    name.append(tag);
    tr.append(name);
    for (const key of ["wb", "wc", "wbt"]) {
      const w = B[key],
        td = el("td", "num", w ? num(prefs.hz ? w / TAU : w, 3) : "–");
      td.dataset.tip =
        (w ? says[key](w) : never[key]) +
        (sys.stable === false ? "\nThe closed loop is unstable: it says little" : "");
      tr.append(td);
    }
    BAND_ROWS.set(sys, tr);
    body.append(tr);
  }
  if (!shown.length) {
    const tr = el("tr", "none"),
      td = el("td", "", systems.length ? "Nothing shows." : "None yet.");
    td.colSpan = 4;
    tr.append(td);
    body.append(tr);
  }
  patchRows(into, body.rows);
}
// The panel is as wide as the table of the margins needs, to show without scrolling
// sideways, until it is dragged to another width (ui.sideWidth).
let sidePanel = null;
function fitSide() {
  const table = $("margins"),
    box = table.parentElement,
    side = document.querySelector(".side");
  if (!sidePanel || !box.clientWidth) return;
  table.style.width = "max-content";
  const need = table.getBoundingClientRect().width;
  table.style.width = "";
  sidePanel.fit(Math.ceil(need + side.offsetWidth - box.clientWidth));
}

// ---- A parameter as a line in the Bode plots -------------------------------------------------
// A parameter can show as a line across the Bode and sensitivity plots, at its value as a
// frequency (in rad/s, or in Hz as the axis is): its eye in the Parameters card, off at
// first (`prefs.paramLines`). Grey and dashed, under the curves; solid while it, or its row
// in the card, is pointed at (`PARAMS.hotLine`), when the tip says which it is and its
// value. It is dragged along the axis to set the value, within min..max, as its slider
// does. (The line is a BokehJS Span; what is pointed at and dragged is a thin strip of the
// page's over it, `.param-strip`, which has the mouse's shape that says so: BokehJS gives
// its own plot another.)
const paramLineOn = (name) => prefs.paramLines.includes(name);
function setParamLine(name, on) {
  const now = prefs.paramLines.filter((n) => n !== name);
  if (on) now.push(name);
  prefs.paramLines = now;
  savePrefs();
  showParamEyes();
  invalidate();
}
function showParamEyes() {
  if (!PARAMS.rows) return;
  for (const [name, row] of PARAMS.rows) {
    const on = paramLineOn(name);
    if (row.eye.dataset.on === String(on)) continue;
    row.eye.dataset.on = String(on);
    row.eye.innerHTML = lineIcon(on ? EYE_ICON : EYE_OFF_ICON, 14);
    row.eye.setAttribute("aria-pressed", String(on));
    row.eye.dataset.tip = on
      ? "Hide its line in the Bode plots"
      : "Show it as a line in the Bode plots, to drag";
  }
}
// (The line that stands out, and by what: "plot", its strip; "row", its row in the card;
// "drag", while it is dragged, which nothing else takes from it.)
function lightParamLine(name, by) {
  if (PARAMS.hotBy === "drag" && by !== "drag") return;
  if (!name && by !== PARAMS.hotBy && PARAMS.hotBy) return;
  if (PARAMS.hotLine === name) return;
  PARAMS.hotLine = name;
  PARAMS.hotBy = name ? by : null;
  invalidate();
}
const PARAM_DASH = [5, 4];
// (How wide the strip is that the mouse takes the line by: pixels.)
const PARAM_GRAB = 11;
function placeParamLines(g) {
  const on = prefs.paramLines.filter((n) => PARAMS.by && PARAMS.by.has(n)),
    f = prefs.hz ? TAU : 1;
  for (const pane of g.panes) {
    const lines = pane.paramLines || (pane.paramLines = new Map());
    for (const [name, o] of lines)
      if (!on.includes(name)) {
        if (o.span.visible) o.span.visible = false;
        o.strip.hidden = true;
      }
    const fr = pane.frame();
    for (const name of on) {
      let o = lines.get(name);
      if (!o) {
        o = paramLine(g, pane, name);
        lines.set(name, o);
      }
      const p = PARAMS.by.get(name),
        x = paramNow(p) / f,
        hot = PARAMS.hotLine === name;
      if (!o.span.visible) o.span.visible = true;
      if (o.x !== x) o.span.location = o.x = x;
      if (o.hot !== hot) {
        o.hot = hot;
        o.span.line_dash = hot ? [] : PARAM_DASH;
        o.span.line_color = themeColor(hot ? "--text-2" : "--muted");
        o.span.line_alpha = hot ? 1 : 0.7;
      }
      const px = fr ? pane.sx(x) : NaN,
        inside = px >= fr.left - 1 && px <= fr.left + fr.width + 1;
      o.strip.hidden = !inside;
      if (!inside) continue;
      const place = `${px - PARAM_GRAB / 2}|${fr.top}|${fr.height}`;
      if (o.place === place) continue;
      o.place = place;
      o.strip.style.left = px - PARAM_GRAB / 2 + "px";
      o.strip.style.top = fr.top + "px";
      o.strip.style.height = fr.height + "px";
    }
  }
}
// The line of a parameter in a part of a plot, and its strip.
function paramLine(g, pane, name) {
  const span = new Bokeh.Span({
    location: 1,
    dimension: "height",
    line_color: themeColor("--muted"),
    line_alpha: 0.7,
    line_width: 1.5,
    line_dash: PARAM_DASH,
    level: "underlay",
  });
  pane.fig.add_layout(span);
  const strip = el("div", "param-strip");
  strip.style.width = PARAM_GRAB + "px";
  pane.stage.append(strip);
  const said = (e) => {
    const p = PARAMS.by.get(name);
    if (!p) return;
    tip.at(e.clientX, e.clientY, "param", paramName(p), [
      ["Value", num(paramNow(p), 4)],
      ...(p.description ? [["", p.description]] : []),
      ["", "Drag to set it"],
    ]);
    // (A little see-through: the plot under it shows.)
    $("tip").classList.add("through");
  };
  // (What the plot itself says under the mouse is not said over the line.)
  strip.addEventListener("pointerenter", (e) => {
    pointer = null;
    pointed();
    lightParamLine(name, "plot");
    said(e);
  });
  strip.addEventListener("pointermove", (e) => {
    e.stopPropagation();
    if (PARAMS.hotBy !== "drag") said(e);
  });
  strip.addEventListener("pointerleave", () => {
    if (PARAMS.hotBy === "drag") return;
    lightParamLine(null, "plot");
    tip.hide("param");
  });
  strip.addEventListener("pointerdown", (e) => {
    e.stopPropagation();
    if (e.button !== 0) return;
    e.preventDefault();
    strip.setPointerCapture(e.pointerId);
    lightParamLine(name, "drag");
    PARAMS.held = true;
    document.body.classList.add("dragging-param");
    const r = pane.stage.getBoundingClientRect();
    const move = (m) => {
      const p = PARAMS.by.get(name);
      if (!p || !pane.frame()) return;
      const v = pane.dx(m.clientX - r.left) * (prefs.hz ? TAU : 1);
      if (Number.isFinite(v)) setParam(p, Number(v.toPrecision(4)));
      said(m);
    };
    const up = () => {
      strip.removeEventListener("pointermove", move);
      strip.removeEventListener("pointerup", up);
      strip.removeEventListener("pointercancel", up);
      document.body.classList.remove("dragging-param");
      PARAMS.held = false;
      PARAMS.hotBy = "plot";
      lightParamLine(null, "plot");
      tip.hide("param");
      paramsRest();
    };
    strip.addEventListener("pointermove", move);
    strip.addEventListener("pointerup", up);
    strip.addEventListener("pointercancel", up);
  });
  return { span, strip, x: null, hot: null, place: null };
}

// ---- The parameters' card -----------------------------------------------------------------
// A row for each parameter, in the order of the file: its name, an "i" with what it is, a
// number box, and under them its slider (a `.field`, as the numbers of the other cards
// are). The slider goes from the least value to the most in `SLIDER` steps, evenly or, of a
// logarithmic one, by equal factors; a number that is typed is taken into that range too.
// One that is not as Julia sent it has an arrow after its name that puts it back, as a
// double click on its name does, and the arrow after the card's title for all of them.
const BACK_ICON = '<path d="M4.500 4v4.500H9"/><path d="M5 8.500a6 6 0 1 1-.200 4"/>';
const paramAt = (p, v) =>
  SLIDER * (p.log ? Math.log(v / p.min) / Math.log(p.max / p.min) : (v - p.min) / (p.max - p.min));
// (The value at a place of the slider, as a number that reads well: a linear one to a
// whole part of a step, a logarithmic one to four digits; the ends are the range's own.)
function paramOf(p, at) {
  const t = clamp(at / SLIDER, 0, 1);
  if (t === 0) return p.min;
  if (t === 1) return p.max;
  if (p.log)
    return clamp(Number((p.min * Math.pow(p.max / p.min, t)).toPrecision(4)), p.min, p.max);
  const q = Math.pow(10, Math.floor(Math.log10((p.max - p.min) / SLIDER)));
  return clamp(
    Number((Math.round((p.min + (p.max - p.min) * t) / q) * q).toPrecision(12)),
    p.min,
    p.max,
  );
}
function showParams() {
  const box = $("params"),
    // (Made again once KaTeX is there, for the names that are written in TeX.)
    key = JSON.stringify(PARAMS.list) + typesetting();
  $("params-card").hidden = !PARAMS.list.length;
  if (key !== PARAMS.shown) {
    PARAMS.shown = key;
    PARAMS.rows = new Map();
    box.textContent = "";
    PARAMS.list.forEach((p, i) => {
      const field = el("div", "field"),
        head = el("div", "field-head"),
        lbl = el("span", "lbl"),
        label = paramName(p, "label"),
        back = el("button", "icon back"),
        number = el("input"),
        slider = el("input");
      slider.type = "range";
      slider.min = 0;
      slider.max = SLIDER;
      slider.step = 1;
      slider.id = `param-${i}`;
      label.htmlFor = slider.id;
      label.dataset.tip = "Double-click to set it back to the value Julia sent";
      lbl.append(label);
      if (p.description) {
        const info = el("button", "info");
        info.type = "button";
        info.setAttribute("aria-label", "Help");
        info.dataset.tip = p.description;
        lbl.append(info);
      }
      // (Whether it shows as a line in the Bode and sensitivity plots: off at first.)
      const eye = el("button", "icon eye");
      eye.type = "button";
      eye.hidden = !p.visible;
      eye.onclick = () => setParamLine(now().name, !paramLineOn(now().name));
      lbl.append(eye);
      field.onpointerenter = () => lightParamLine(now().name, "row");
      field.onpointerleave = () => lightParamLine(null, "row");
      back.type = "button";
      back.innerHTML = lineIcon(BACK_ICON, 14);
      back.setAttribute("aria-label", `Set ${p.name} back to the value Julia sent`);
      back.dataset.tip = `Back to ${num(p.sent, 6)}, as sent`;
      lbl.append(back);
      ui.number(number);
      number.min = p.min;
      number.max = p.max;
      number.step = "any";
      number.id = `param-${i}-n`;
      number.setAttribute("aria-label", p.name);
      number.dataset.tip =
        `A value from ${num(p.min, 6)} to ${num(p.max, 6)}, ` +
        "or a calculation (3/5, sqrt(2)), then Enter";
      slider.dataset.tip = `${num(p.min, 6)} to ${num(p.max, 6)}${p.log ? ", logarithmic" : ""}`;
      // (`p` is of the list as it was read then: the one of that name now is asked.)
      const now = () => PARAMS.by.get(p.name) || p;
      slider.oninput = () => setParam(now(), paramOf(now(), Number(slider.value)), slider);
      // (Let go: what waited for the slider to rest is worked out now.)
      slider.onpointerdown = () => {
        PARAMS.held = true;
      };
      slider.onpointerup = slider.onpointercancel = () => {
        PARAMS.held = false;
        paramsRest();
      };
      number.onchange = () => {
        setParam(now(), number.value === "" ? NaN : Number(number.value));
        paramsRest();
      };
      const sent = (e) => {
        e.preventDefault();
        setParam(now(), now().sent);
        paramsRest();
      };
      back.onclick = sent;
      label.ondblclick = sent;
      // (The wheel scrolls the panel: it does not change these.)
      for (const input of [slider, number])
        input.addEventListener("wheel", () => input.blur(), { passive: true });
      head.append(lbl, number);
      field.append(head, slider);
      box.append(field);
      PARAMS.rows.set(p.name, { slider, number, back, eye });
      eye.dataset.on = "";
    });
  }
  for (const p of PARAMS.list) showParam(p);
  showParamEyes();
}
// (What a row says: all of it but the slider that the value comes `from`, which has it.)
function showParam(p, from) {
  const row = PARAMS.rows.get(p.name),
    v = paramNow(p);
  if (!row) return;
  if (from !== row.slider) row.slider.value = String(Math.round(paramAt(p, v)));
  row.number.value = String(v);
  row.back.hidden = v === p.sent;
  // (The arrow after the card's title only while one is not as sent.)
  $("params-sent").hidden = PARAMS.list.every((o) => paramNow(o) === o.sent);
}
// Another value for a parameter: the curves follow with the next frame, however many
// values come before it (`reparam`); what takes longer waits until no other has come for a
// moment, or the slider is let go (`paramsRest`). One step of what Ctrl+Z takes back once
// it rests, as any other slider's.
const PARAMS_REST = 200;
// (How long, in all, the sensitivities of loops with a delay may take to be made again in a
// frame while a slider moves.)
const SENS_BUDGET = 8;
// What takes long to work out (a root locus, the run through time of a loop with a delay,
// the sensitivities of one), while a slider moves: made again as often as it can be, but one
// of them in a frame, and the next only `PACE` times as long after that frame as it took, so
// that most frames are left to the rest (`SLOW`, one for all of them: each of its own would
// add up); meanwhile each shows as it was. When the next is due, a frame is asked for.
const PACE = 4;
const SLOW = { until: 0, began: 0, of: null, timer: 0 };
function due(o) {
  if (!PARAMS.moving) return true;
  const now = performance.now();
  // (The one that this frame is for, asked again in it: yes.)
  if (SLOW.began) return SLOW.of === o;
  if (now >= SLOW.until) {
    SLOW.began = now;
    SLOW.of = o;
    return true;
  }
  clearTimeout(SLOW.timer);
  SLOW.timer = setTimeout(invalidate, SLOW.until - now + 1);
  return false;
}
// (At the end of a frame in which one was made: when the next can be.)
function slowDone() {
  if (!SLOW.began) return;
  const now = performance.now();
  SLOW.until = now + PACE * (now - SLOW.began);
  SLOW.began = 0;
  SLOW.of = null;
  clearTimeout(SLOW.timer);
  SLOW.timer = setTimeout(invalidate, SLOW.until - now + 1);
}
// (How much of the way to its fit a y range goes with each frame while a slider moves.)
const GLIDE = { grow: 0.6, shrink: 0.25, frame: 0 };
function setParam(p, v, from) {
  if (!Number.isFinite(v) || clamp(v, p.min, p.max) === paramNow(p)) {
    showParam(p);
    return;
  }
  v = clamp(v, p.min, p.max);
  if (v === p.sent) delete session.params[p.name];
  else session.params[p.name] = { value: v, sent: p.sent };
  showParam(p, from);
  saveSession();
  PARAMS.moving = true;
  if (!PARAMS.frame) PARAMS.frame = requestAnimationFrame(reparam);
  clearTimeout(PARAMS.timer);
  // (While the mouse holds its slider or its line, it rests only when let go: a pause is no
  // rest, and the plots are not fitted again under the mouse.)
  if (!PARAMS.held) PARAMS.timer = setTimeout(paramsRest, PARAMS_REST);
}
// (The transfer functions that do not show now, and that none that shows is made of or has
// as its controller: while a slider is moved, those are not made again with every frame.)
function idleNow() {
  const need = new Set();
  const add = (sys) => {
    if (!sys || need.has(sys)) return;
    need.add(sys);
    const kept = READ.derived.get(sys.label);
    if (kept && kept.sys === sys) for (const o of kept.deps.values()) add(o);
  };
  for (const g of groups) {
    if (!places[g.name] || folded(g.name)) continue;
    if (g.type === "rl") add(g.sys);
    else
      for (const sys of systems) {
        if (g.time ? !(isShown(sys) && timeOn(sys)) : !inPlot(sys, g.name)) continue;
        add(sys);
        if (g.time) add(controllerOf(sys, wiresOf(sys).k));
      }
  }
  return new Set(systems.filter((sys) => !need.has(sys)));
}
// (Those that cannot be made: which, and what the list says of them.)
const brokenNow = (list) => (list.broken || []).map((b) => b.spec.label).join(),
  brokenSays = (list) => (list.broken || []).map((b) => `${b.spec.label}: ${b.problem}`).join();
// The transfer functions with the parameters' values as they are now: those that depend on
// one that is another are made again, the same objects (`readSystems`, `renew`), and `draw`
// works out their curves alone. Nothing of the list or of the lines is made again, unless
// one of them can no longer be made, or can again.
function reparam() {
  cancelAnimationFrame(PARAMS.frame);
  PARAMS.frame = 0;
  if (!lastDoc) return;
  const was = systems,
    broken = brokenNow(was),
    unsaid = PARAMS.unsaid.size;
  PARAMS.idle = PARAMS.moving ? idleNow() : null;
  PARAMS.sensSpent = 0;
  PARAMS.relist = false;
  const next = readSystems(lastDoc);
  const same =
    next.length === was.length &&
    next.every((sys, i) => sys === was[i]) &&
    brokenNow(next) === broken;
  systems = next;
  if (!same) {
    version++;
    if (focused && !systems.includes(focused)) focused = null;
    if (lit && !systems.includes(lit)) {
      lit = focused;
      litBy = focused ? "focus" : null;
    }
    litTrace = null;
    for (const sys of systems) lookOf(sys);
    makeLines();
    for (const sys of systems)
      if (sys.again) {
        sys.again = false;
        relook(sys);
      }
  }
  // (At rest: the tables are asked for, and a plot that is fitted is fitted to what it
  // shows now. Not one whose x axis is a frequency or the time: another value of a
  // parameter never moves that axis, which is the user's, and its y range follows the
  // curves by itself, `follow`. Fit, F, fits both.)
  if (!PARAMS.moving) {
    PARAMS.unsaid.clear();
    for (const sys of PARAMS.staleSens) delete sys.sens;
    PARAMS.staleSens.clear();
    for (const g of groups)
      if (g.time && laidOut(g)) PARAMS.settle.add(g);
      else if (g.auto && laidOut(g) && g.type !== "bode" && g.type !== "sens") g.fit();
    // (The first of them with the frame after this one: this one has the others' fits.)
    PARAMS.settleNow = false;
    if (PARAMS.settle.size)
      shownNext().then(() => {
        PARAMS.settleNow = true;
        invalidate();
      });
    // (The step that Ctrl+Z takes back is of all this, with the views as they come to rest
    // after it: a y range that follows the curves is another once they are exact.)
    noted();
  }
  askWorker();
  // (Why one cannot be made, which is another with every value: said when the slider rests.)
  if (!same || PARAMS.relist || (!PARAMS.moving && brokenSays(systems) !== PARAMS.said)) showList();
  else if (!PARAMS.moving || PARAMS.unsaid.size !== unsaid) showMargins();
  invalidate();
}
// (Whether the runs through time of a plot over time's responses reach as far as its view
// and half of it again, as `draw` asks of them: followed further for `WARM` ms, else not.)
const WARM = 6;
function warmed(g) {
  const pane = g.panes[0],
    t1 = pane.xr.end + (pane.xr.end - pane.xr.start) / 2,
    until = performance.now() + WARM;
  for (const { c } of tracesIn(g)) {
    const sim = c.T && c.T.sim,
      t = t1 - (c.T.tau || 0);
    if (!sim || !(t > 0)) continue;
    for (let k = 1; k <= 16 && !sim.reaches(t); k++) {
      if (performance.now() > until) return false;
      sim.extend((t * k) / 16);
    }
  }
  return true;
}
function paramsRest() {
  clearTimeout(PARAMS.timer);
  if (!PARAMS.moving) return;
  PARAMS.moving = false;
  reparam();
}
// (All of them as Julia sent them.)
function paramsAsSent() {
  if (!Object.keys(session.params).length) return;
  session.params = {};
  for (const p of PARAMS.list) showParam(p);
  saveSession();
  PARAMS.moving = false;
  reparam();
}
// What a plot over time says of a response that could not be worked out all the way.
function saysWhy(g, text) {
  if ((g.why || "") === text) return;
  g.why = text;
  if (!g.whyNote) {
    g.whyNote = el("p", "note why");
    g.el.querySelector(".stage").append(g.whyNote);
  }
  g.whyNote.textContent = text;
  g.whyNote.hidden = !text;
}

// ---- The menus ------------------------------------------------------------------------
// A right-click opens the menu of what can be done with the thing under the mouse; the View
// menu, by the title, has what the plots show.

const ticked = (key, label) => ({
  label,
  checked: option(key),
  run: () => setOption(key, !option(key)),
});
// (One that each plot of some has for itself: ticked while all of them have it, and set for all.)
const tickedIn = (key, label, plots) => ({
  label,
  checked: plots().every((plot) => option(key, plot)),
  run: () => {
    const on = !plots().every((plot) => option(key, plot));
    for (const plot of plots()) setOption(key, on, plot);
  },
});
const plotsOfType = (type) => () => ofType(type).map((g) => g.name);
const timePlots = () => groups.filter((g) => g.time).map((g) => g.name);
// Whether an option is on: one of `prefs`, or "need" (the Nichols chart's box of the margins
// that a loop should keep).
// (Of one plot, `plot`, where that plot has it for itself, `prefs.per`: what is set in one
// plot over time is not set in another.)
const option = (key, plot) =>
  key === "need"
    ? prefs.need.show
    : plot && prefs.per[plot] && typeof prefs.per[plot][key] === "boolean"
      ? prefs.per[plot][key]
      : prefs[key] !== false && !!prefs[key];
// (What shows an option elsewhere than in the menu: told when one is set.)
const optionShown = [];
// (The eyes of the parameters' lines: after a step back too.)
optionShown.push(() => showParamEyes());
const viewItems = () => [
  { label: "Fit to Window (F)", icon: FIT_ICON, run: fitAll },
  null,
  ticked("hz", "Frequency in Hz"),
  ticked("factored", "Transfer Functions as Factors"),
  // (With the y range following the curves: those of the transfer function held in view only.)
  ticked("focusY", "Adjust Y Axis to Focused Plot"),
  null,
  // (The same as in the settings of each plot, which its gear shows.)
  // (Of all the plots of a type: each has them for itself in its card.)
  {
    label: "Bode",
    items: () => [
      tickedIn("margins", "Margins", plotsOfType("bode")),
      tickedIn("autoY", "Y Range Follows Curves", plotsOfType("bode")),
    ],
  },
  {
    label: "Sensitivity",
    items: () => [
      tickedIn("unstable", "Unstable Poles", plotsOfType("sens")),
      tickedIn("nonminimum", "Non-Minimum Phase Zeros", plotsOfType("sens")),
    ],
  },
  {
    label: "Nyquist",
    items: () => [
      tickedIn("mirror", "Negative Frequencies", plotsOfType("nyq")),
      tickedIn("circle", "Unit Circle", plotsOfType("nyq")),
    ],
  },
  {
    label: "Nichols",
    items: () => [tickedIn("grid", "Grid", plotsOfType("nic")), ticked("need", "Required Margins")],
  },
  {
    label: "Time Response",
    items: () => [
      tickedIn("inputs", "Show Input", timePlots),
      tickedIn("autoY", "Y Range Follows Curves", timePlots),
    ],
  },
];
function setOption(key, on, plot) {
  if (key === "hz" && on !== prefs.hz) {
    // (The same frequencies show, under the other unit.)
    const by = on ? 1 / TAU : TAU;
    for (const g of [...ofType("bode"), ...ofType("sens")])
      for (const p of g.panes) p.set(p.xr.start * by, p.xr.end * by);
  }
  if (key === "need") prefs.need.show = on;
  else if (plot) prefs.per[plot] = Object.assign({}, prefs.per[plot], { [key]: on });
  else prefs[key] = on;
  if (key === "inputs") for (const g of groups) if (g.time && g.auto && laidOut(g)) g.fit();
  savePrefs();
  saveSession();
  for (const show of optionShown) show();
  if (key === "hz") showMargins(); // (its tips say frequencies)
  if (key === "mirror") for (const nyq of ofType("nyq")) if (nyq.auto && laidOut(nyq)) nyq.fit();
  for (const nic of ofType("nic")) nic.turns = null;
  ui.press("sync", "sync", String(prefs.sync));
  ui.press("highlight", "highlight", String(prefs.highlight));
  invalidate();
}
// ---- The top line ---------------------------------------------------------------------

// ---- The plots that show --------------------------------------------------------------
// The plots are laid out by the tree `prefs.split`, each where the tree puts it in the work
// area, with the bars between them that are dragged to give one more room than another.

const GAP = 8,
  LEAST = 220,
  TABS_GAP = 8;
let places = {}; // of each plot that shows: its rectangle in the work area
let held = null; // the bar that is being dragged
let parting = 0; // the wait until a bar that is held still comes out of its line
// Whether the gaps of the split `t` each cross one line of gaps: its parts are all split
// the other way, alike. It is then the same picture as that line's split with these gaps in
// each of its parts, which `transpose` makes of it (so that each gap of them is its own).
function crossed(t) {
  const first = t.kids[0];
  return (
    !!first.kids &&
    first.dir !== t.dir &&
    t.kids.every(
      (k) =>
        k.kids &&
        k.dir === first.dir &&
        k.kids.length === first.kids.length &&
        k.sizes.every((v, n) => Math.abs(v - first.sizes[n]) < 0.004),
    )
  );
}
function transpose(t) {
  const first = t.kids[0],
    dir = t.dir,
    sizes = t.sizes;
  const kids = first.kids.map((_, n) => ({
    dir,
    sizes: sizes.slice(),
    kids: t.kids.map((k) => k.kids[n]),
  }));
  t.dir = first.dir;
  t.sizes = first.sizes.slice();
  t.kids = kids;
}
let pressed = null; // the bar that was pressed last, and when
let shownBars = []; // the bars of the gaps, as they were laid out last
const SNAP = 10;
const same = (a, b) => a.t === b.t && a.i === b.i;
// All the parts of the row or column that the split `t` is of get the same room: also
// where the tree has that row or column as splits within splits of the same direction.
function evenOut(t) {
  const parent = (of, n = prefs.split) =>
    !n || !n.kids
      ? null
      : n.kids.includes(of)
        ? n
        : n.kids.map((k) => parent(of, k)).find(Boolean) || null;
  for (let up = parent(t); up && up.dir === t.dir; up = parent(t)) t = up;
  const dir = t.dir,
    strips = (n) => (n.kids && n.dir === dir ? n.kids.reduce((s, k) => s + strips(k), 0) : 1);
  (function share(n) {
    if (!n.kids || n.dir !== dir) return;
    const all = n.sizes.reduce((s, v) => s + v, 0),
      of = n.kids.map(strips),
      sum = of.reduce((s, v) => s + v, 0);
    n.sizes = of.map((v) => (all * v) / sum);
    n.kids.forEach(share);
  })(t);
}
// Of a bar: where it starts and how long it is, and where it is across that.
const along = (b) => (b.row ? [b.y, b.h, b.x] : [b.x, b.w, b.y]);
// Whether two bars go the same way, one starting a gap after the other ends.
function inLine(a, b) {
  if (a.row !== b.row || same(a, b)) return false;
  const [s, l] = along(a),
    [t, m] = along(b);
  return Math.abs(t - (s + l + GAP)) < 1 || Math.abs(s - (t + m + GAP)) < 1;
}
// A card that is folded (`prefs.folded`, by the plot's name) is only its title: `FOLD`
// pixels high. In a column the others have the room that it leaves, in their shares; in a
// row it keeps its width.
const FOLD = 40;
const SIDE_REST = 120; // (ms: see `splitNow`)
const folded = (plot) => !!(prefs.folded && prefs.folded[plot]);
function place(t, x, y, w, h, bars) {
  if (t.plot) {
    places[t.plot] = { x, y, w, h: folded(t.plot) ? Math.min(h, FOLD) : h };
    return;
  }
  const row = t.dir === "row",
    flat = (kid) => !row && !!kid.plot && folded(kid.plot);
  const fixed = t.kids.filter(flat).length,
    open = t.kids.reduce((sum, kid, i) => sum + (flat(kid) ? 0 : t.sizes[i]), 0);
  // (`room`: what a share of 1 is in pixels, also for a gap that is dragged.)
  const room = fixed
    ? Math.max(0, h - GAP * (t.kids.length - 1) - fixed * FOLD) / (open || 1)
    : (row ? w : h) - GAP * (t.kids.length - 1);
  let at = row ? x : y;
  t.kids.forEach((kid, i) => {
    const size = flat(kid) ? FOLD : room * t.sizes[i];
    if (row) place(kid, at, y, size, h, bars);
    else place(kid, x, at, w, size, bars);
    at += size;
    // (No gap to drag beside a folded card: it has no share to give or take.)
    if (i < t.kids.length - 1 && !flat(kid) && !flat(t.kids[i + 1]))
      bars.push({
        t,
        i,
        row,
        room,
        x: row ? at : x,
        y: row ? y : at,
        w: row ? GAP : w,
        h: row ? h : GAP,
      });
    at += GAP;
  });
}
// Fold a plot's card or open it, and have a plot fill the tab or put it back (`max` of the
// tab: the others are as they were behind it).
function setFolded(plot, on) {
  prefs.folded = Object.assign({}, prefs.folded);
  if (on) prefs.folded[plot] = true;
  else delete prefs.folded[plot];
  const tab = tabsKept()[prefs.tab];
  if (on && tab.max === plot) delete tab.max;
  savePrefs();
  showSplit();
  invalidate();
}
function setMaxed(plot, on) {
  const tab = tabsKept()[prefs.tab];
  if (on) {
    tab.max = plot;
    if (folded(plot)) {
      prefs.folded = Object.assign({}, prefs.folded);
      delete prefs.folded[plot];
    }
  } else delete tab.max;
  savePrefs();
  showSplit();
  invalidate();
}
const maxed = () => {
  const tab = tabsKept()[prefs.tab];
  return tab.max && plotsOf(prefs.split).includes(tab.max) ? tab.max : null;
};
function showSplit() {
  const work = $("work"),
    bars = [];
  for (const plot of plotsOf(prefs.split)) anotherPlot(plot);
  places = {};
  // (Under the row of the tabs.)
  showTabs();
  const top = $("tabs") ? $("tabs").offsetHeight + TABS_GAP : 0;
  // (One plot that fills the tab, if one does: the others are behind it, as they were.)
  const full = maxed();
  if (full)
    places[full] = { x: 0, y: top, w: work.clientWidth, h: Math.max(0, work.clientHeight - top) };
  else place(prefs.split, 0, top, work.clientWidth, Math.max(0, work.clientHeight - top), bars);
  for (const g of groups) if (g.showButtons) g.showButtons(full);
  for (const g of groups.length ? groups : PLOTS.map((name) => ({ name, el: $("pane-" + name) }))) {
    const r = places[g.name];
    g.el.hidden = !r;
    if (r)
      Object.assign(g.el.style, {
        left: r.x + "px",
        top: r.y + "px",
        width: r.w + "px",
        height: r.h + "px",
      });
  }
  work.classList.toggle("one", !!prefs.split.plot);
  if ($("no-plots")) {
    $("no-plots").hidden = !isEmpty(prefs.split);
    $("no-plots").style.top = top + "px";
  }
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
    if (old.own && old.matches(".lit, .held, :hover")) lit.push(old);
    old.remove();
  }
  shownBars = bars;
  for (const b of bars) b.line = [b];
  for (const b of bars)
    for (const o of bars) {
      if (b.line === o.line || !inLine(b, o) || Math.abs(along(b)[2] - along(o)[2]) > 0.75)
        continue;
      const line = b.line.concat(o.line);
      for (const m of line) m.line = line;
    }
  // (`own` of the parts are what it is: a bar, or the two bars of a corner. The others are
  // what is in line with them.)
  const add = (cls, own, parts, x, y, w, h) => {
    const mine =
      held && held.own.length === own.length && own.every((p, n) => same(p, held.own[n]));
    const bar = mine ? held : el("div", "bar " + cls);
    if (
      !mine &&
      lit.some(
        (o) =>
          o.className.includes(cls) &&
          o.own.length === own.length &&
          own.every((p, n) => same(p, o.own[n])),
      )
    )
      bar.classList.add("lit");
    Object.assign(bar.style, { left: x + "px", top: y + "px", width: w + "px", height: h + "px" });
    if (mine) return bar;
    bar.own = own;
    const light = (on) => {
      for (const b of parts) if (b.el) b.el.classList.toggle("lit", on);
    };
    bar.onpointerenter = () => {
      if (!held) light(true);
    };
    bar.onpointerleave = () => {
      if (!held) light(false);
    };
    bar.onpointerdown = (e) => {
      if (e.button !== 0) return;
      e.preventDefault();
      let moving = parts,
        alone = false;
      // A double click: the two sides get the same room; with Shift, all the parts of
      // that row or column do. (The bar is made again when it is let go, and can be another
      // one after a press with Shift: so the two clicks are known by where they are.)
      const now = performance.now(),
        twice =
          pressed &&
          now - pressed.time < 400 &&
          Math.hypot(e.clientX - pressed.x, e.clientY - pressed.y) < 6;
      pressed = twice ? null : { time: now, x: e.clientX, y: e.clientY };
      if (twice) {
        if (e.shiftKey) for (const b of own) evenOut(b.t);
        else
          for (const b of moving) {
            const half = (b.t.sizes[b.i] + b.t.sizes[b.i + 1]) / 2;
            b.t.sizes[b.i] = half;
            b.t.sizes[b.i + 1] = half;
          }
        savePrefs();
        showSplit();
        return;
      }
      bar.setPointerCapture(e.pointerId);
      bar.classList.add("held");
      held = bar;
      bar.moving = moving;
      tip.hide();
      let from = moving.map((b) => ({
        at: b.row ? e.clientX : e.clientY,
        a: b.t.sizes[b.i],
        c: b.t.sizes[b.i + 1],
      }));
      // Held for half a second without moving, or with Shift, it comes out of its line: dashed,
      // and dragged alone from then on (which is how two that were drawn into one line are
      // parted again). One bar that crosses a line of gaps comes apart there, into its piece
      // at either side of the line, and the piece under the mouse is the one dragged.
      const part = () => {
        if (held !== bar || alone) return;
        if (moving.length > own.length) moving = bar.moving = own;
        else if (own.length === 1 && crossed(own[0].t)) {
          const t = own[0].t,
            at = own[0].i,
            r = work.getBoundingClientRect(),
            px = e.clientX - r.left,
            py = e.clientY - r.top;
          transpose(t);
          showSplit();
          const piece = shownBars.find(
            (b) =>
              t.kids.includes(b.t) &&
              b.i === at &&
              (b.row
                ? py >= b.y - GAP && py <= b.y + b.h + GAP
                : px >= b.x - GAP && px <= b.x + b.w + GAP),
          );
          if (!piece) return;
          bar.own = [piece];
          moving = bar.moving = [piece];
        } else return;
        alone = true;
        from = moving.map((b) => ({
          at: b.row ? e.clientX : e.clientY,
          a: b.t.sizes[b.i],
          c: b.t.sizes[b.i + 1],
        }));
        bar.classList.add("alone");
        showSplit();
      };
      clearTimeout(parting);
      if (e.shiftKey) part();
      else parting = setTimeout(part, 500);
      bar.onpointermove = (m) => {
        if (!alone && Math.hypot(m.clientX - e.clientX, m.clientY - e.clientY) > 3)
          clearTimeout(parting);
        // How far, across and down: to the line of a bar beside one of these, if that is near.
        const by = [true, false].map((row) => {
          const mine = moving.filter((b) => b.row === row);
          if (!mine.length) return 0;
          let d = (row ? m.clientX : m.clientY) - (row ? e.clientX : e.clientY);
          if (m.shiftKey || alone) return d;
          const at = along(mine[0])[2] + d;
          let best = SNAP;
          for (const o of shownBars) {
            if (o.row !== row || moving.some((b) => same(b, o)) || !mine.some((b) => inLine(b, o)))
              continue;
            const off = along(o)[2] - at;
            if (Math.abs(off) < Math.abs(best)) best = off;
          }
          return Math.abs(best) < SNAP ? d + best : d;
        });
        moving.forEach((b, n) => {
          const { a, c } = from[n],
            least = Math.min(LEAST / b.room, (a + c) / 2);
          const size = clamp(a + by[b.row ? 0 : 1] / b.room, least, a + c - least);
          b.t.sizes[b.i] = size;
          b.t.sizes[b.i + 1] = a + c - size;
        });
        showSplit();
      };
      bar.onpointerup = bar.onpointercancel = () => {
        clearTimeout(parting);
        held = null;
        savePrefs();
        showSplit();
      };
    };
    work.appendChild(bar);
    return bar;
  };
  for (const b of bars) b.el = add(b.row ? "row" : "col", [b], b.line, b.x, b.y, b.w, b.h);
  const near = (a, b) => Math.abs(a - b) < 1,
    corners = [];
  for (const r of bars.filter((b) => b.row))
    for (const c of bars.filter((b) => !b.row)) {
      // (The bar across ends at the upright one, or the upright one at the bar across.)
      const ends = (near(c.x, r.x + GAP) || near(c.x + c.w, r.x)) && c.y > r.y && c.y < r.y + r.h;
      const stands = (near(r.y, c.y + GAP) || near(r.y + r.h, c.y)) && r.x > c.x && r.x < c.x + c.w;
      if ((!ends && !stands) || corners.some((p) => near(p[0], r.x) && near(p[1], c.y))) continue;
      corners.push([r.x, c.y]);
      add("both", [r, c], [...new Set(r.line.concat(c.line))], r.x - 4, c.y - 4, GAP + 8, GAP + 8);
    }
  if (held)
    for (const b of bars)
      b.el.classList.toggle(
        "lit",
        held.moving.some((p) => same(p, b)),
      );
  // Two bars of one line are drawn as one, through the gap that crosses them: each reaches
  // half across it. (Not one that was taken out of its line, nor the one it was beside.)
  const parted = held && held.classList.contains("alone") ? held.own : [];
  for (const b of bars) {
    const [s, l] = along(b),
      free = parted.some((p) => same(p, b));
    let before = false,
      after = false;
    for (const o of b.line) {
      if (o === b || free || parted.some((p) => same(p, o))) continue;
      const [t, m] = along(o);
      if (Math.abs(s - (t + m + GAP)) < 1) before = true;
      if (Math.abs(t - (s + l + GAP)) < 1) after = true;
    }
    b.el.classList.toggle("joins-before", before);
    b.el.classList.toggle("joins-after", after);
  }
  // (Not when another tab shows: which button is lit is of what was last done with a
  // layout, and to show another tab does nothing with one.)
  const tabNow = tabsKept()[prefs.tab],
    shape =
      JSON.stringify(prefs.split, (k, v) => (k === "sizes" ? undefined : v)) +
      "|" +
      layouts.map((l) => l.name).join("|") +
      "|" +
      prefs.custom;
  const told = showSplit.told,
    another =
      !!told && told.tab !== tabNow && tabsKept().length > 1 && told.count === tabsKept().length;
  if (another || !told || told.shape !== shape)
    showSplit.told = { tab: tabNow, shape, count: tabsKept().length };
  if (!another && (!told || told.shape !== shape)) {
    const split = prefs.split;
    // Which button of the top line that is: a plot alone, the plots as at first, or a layout
    // that was saved (the one of the Custom button, if it is that).
    if (kindOf(split.plot) && kindOf(split.plot) !== prefs.kind) {
      prefs.kind = kindOf(split.plot);
      savePrefs();
    }
    if (BODES.includes(typeOf(split.plot)) && typeOf(split.plot) !== prefs.bodeKind) {
      prefs.bodeKind = typeOf(split.plot);
      savePrefs();
    }
    const saved =
      !split.plot &&
      [layouts.find((l) => l.name === prefs.custom)]
        .concat(layouts)
        .find((l) => l && splitsOf(l).some((s) => sameShape(s, split)));
    if (saved && saved.name !== prefs.custom) {
      prefs.custom = saved.name;
      savePrefs();
    }
    const which = split.plot
      ? kindOf(split.plot)
        ? "time"
        : BODES.includes(typeOf(split.plot))
          ? "bode"
          : typeOf(split.plot)
      : sameShape(split, defaultSplit())
        ? "default"
        : saved
          ? "custom"
          : "";
    ui.press("layout", "layout", which);
    $("time-kind").classList.toggle("on", which === "time");
    $("bode-kind").classList.toggle("on", which === "bode");
    $("custom-list").classList.toggle("on", which === "custom");
  }
  for (const g of groups) showSettings(g);
  // (The buttons of the two that have a list of which one they are: its icon before the name.)
  // (Only when it is another: this is done at each step of a gap that is dragged.)
  const iconed = (b, icon, tip) => {
    if (b.dataset.icon !== icon) {
      b.dataset.icon = icon;
      b.innerHTML = lineIcon(icon) + b.dataset.label;
    }
    if (b.dataset.tip !== tip) b.dataset.tip = tip;
  };
  iconed(
    $("layout").querySelector('[data-layout="time"]'),
    KIND_ICONS[prefs.kind],
    `(6) ${PLOT_NAMES[prefs.kind]} only. Drag onto a plot to add it there (another one, if there is one already)`,
  );
  iconed(
    $("layout").querySelector('[data-layout="bode"]'),
    PLOT_ICONS[prefs.bodeKind],
    `(2) ${prefs.bodeKind === "sens" ? "Sensitivity plot" : "Bode plot"} only. Drag onto a plot to add it there (another one, if there is one already)`,
  );
  // (The plots that show now are laid out by the time the browser has drawn them: see resized.)
}
// (A bar that is lit without the mouse on any, after it was made again somewhere else, goes out.)
window.addEventListener("pointermove", (e) => {
  if (held || !e.target.closest || e.target.closest(".bar")) return;
  for (const b of document.querySelectorAll(".bar.lit")) b.classList.remove("lit");
});
// ---- The tabs ---------------------------------------------------------------------------
// The row over the plots: a list of all the tabs (to choose from, or to search), the tabs,
// each with its name and its ×, and a button for another. The name of the one that shows is
// clicked to type another over it. A middle click closes a tab too. Too many for the row,
// they follow the mouse from side to side (`ui.glide`).
function showTabs() {
  const strip = $("tab-strip");
  if (!strip) return;
  const tabs = tabsKept(),
    key = JSON.stringify([tabs.map((o) => o.name), prefs.tab]);
  if (showTabs.key === key || strip.querySelector('[contenteditable="plaintext-only"]')) return;
  showTabs.key = key;
  strip.textContent = "";
  $("tabs").classList.toggle("single", tabs.length < 2);
  tabs.forEach((o, i) => {
    const tab = el("div", "tab"),
      name = el("span", "name", o.name),
      x = el("button", "close");
    const on = i === prefs.tab;
    tab.setAttribute("role", "tab");
    tab.setAttribute("aria-selected", String(on));
    x.type = "button";
    x.innerHTML = lineIcon(X_ICON, 12);
    x.setAttribute("aria-label", `Close the tab ${o.name}`);
    x.dataset.tip = "Close this tab";
    x.onclick = (e) => {
      e.stopPropagation();
      closeTab(i);
    };
    tab.onclick = () => setTab(i);
    if (o === showTabs.moving) tab.classList.add("moving");
    tab.onpointerdown = (e) => {
      if (
        e.button === 0 &&
        !e.target.closest(".close") &&
        name.contentEditable !== "plaintext-only"
      )
        dragTab(e, o);
    };
    tab.onmousedown = (e) => {
      if (e.button === 1) e.preventDefault();
    };
    tab.onauxclick = (e) => {
      if (e.button === 1) {
        e.preventDefault();
        closeTab(i);
      }
    };
    if (!on) tab.dataset.tip = "(Ctrl+←, Ctrl+→) Show this tab";
    else {
      name.spellcheck = false;
      name.setAttribute("role", "textbox");
      name.setAttribute("aria-label", "Name of the tab");
      name.dataset.tip = "Click to give the tab another name";
      const done = (take) => {
        if (name.contentEditable !== "plaintext-only") return;
        name.contentEditable = "false";
        const to = name.textContent.replace(/\s+/g, " ").trim().slice(0, TAB_NAME_MOST);
        if (take && to && to !== o.name) {
          o.name = to;
          savePrefs();
        }
        name.textContent = o.name;
        window.getSelection().removeAllRanges();
        showTabs();
      };
      name.addEventListener("click", () => {
        if (name.contentEditable === "plaintext-only") return;
        tip.hide("control");
        name.contentEditable = "plaintext-only";
        name.focus();
        window.getSelection().selectAllChildren(name);
      });
      name.addEventListener("keydown", (e) => {
        if (name.contentEditable !== "plaintext-only") return;
        e.stopPropagation();
        if (e.key === "Enter") {
          e.preventDefault();
          name.blur();
        } else if (e.key === "Escape") {
          e.preventDefault();
          done(false);
          name.blur();
        }
      });
      name.addEventListener("blur", () => done(true));
    }
    tab.append(name, x);
    strip.append(tab);
  });
  const on = strip.children[prefs.tab];
  if (on) on.scrollIntoView({ block: "nearest", inline: "nearest" });
}
// A tab is dragged to another place among the tabs: it goes there as the mouse passes the
// middle of the one beside it.
function dragTab(e, o) {
  const x0 = e.clientX,
    strip = $("tab-strip");
  let moving = false;
  const move = (m) => {
    if (!moving) {
      if (Math.abs(m.clientX - x0) < 6) return;
      moving = true;
      showTabs.moving = o;
      showTabs.key = null;
      showTabs();
      document.body.classList.add("carrying");
      tip.hide();
    }
    const tabs = tabsKept(),
      at = tabs.indexOf(o);
    let to = at;
    [...strip.children].forEach((c, j) => {
      const r = c.getBoundingClientRect(),
        mid = r.left + r.width / 2;
      if (j > at && m.clientX > mid) to = Math.max(to, j);
      if (j < at && m.clientX < mid) to = Math.min(to, j);
    });
    if (to === at || at < 0) return;
    const shown = tabs[prefs.tab];
    tabs.splice(at, 1);
    tabs.splice(to, 0, o);
    prefs.tab = tabs.indexOf(shown);
    showTabs.key = null;
    showTabs();
  };
  const done = () => {
    window.removeEventListener("pointermove", move);
    window.removeEventListener("pointerup", done);
    window.removeEventListener("pointercancel", done);
    if (!moving) return;
    document.body.classList.remove("carrying");
    showTabs.moving = null;
    showTabs.key = null;
    // (Not a click on the tab: that would show it.)
    const swallow = (c) => {
      c.stopPropagation();
      c.preventDefault();
    };
    window.addEventListener("click", swallow, { capture: true, once: true });
    setTimeout(() => window.removeEventListener("click", swallow, true), 0);
    savePrefs();
    showTabs();
  };
  window.addEventListener("pointermove", move);
  window.addEventListener("pointerup", done);
  window.addEventListener("pointercancel", done);
}
// (While a plot is carried: the tab under the mouse, lit, shows after `TAB_DWELL` ms, for
// the plot to be put down in it.)
const TAB_DWELL = 200;
const tabAt = (x, y) => {
  const i = [...$("tab-strip").children].findIndex((c) => {
    const r = c.getBoundingClientRect();
    return x >= r.left && x <= r.right && y >= r.top && y <= r.bottom;
  });
  return i < 0 ? null : i;
};
const lightTab = (i) =>
  [...$("tab-strip").children].forEach((c, j) => c.classList.toggle("taking", j === i));
function setTab(i) {
  const tabs = tabsKept();
  if (i === prefs.tab || !tabs[i]) return;
  prefs.tab = i;
  prefs.split = tabs[i].split;
  savePrefs();
  showSplit();
  invalidate();
}
// (Another tab: with no plot yet, under the name "Layout N", N counted on.)
function newTab() {
  const tabs = tabsKept();
  if (tabs.length >= TABS_MOST) return;
  // (The number after the highest that a tab has now: one that was closed gives its back.)
  const n =
    Math.max(
      0,
      ...tabs.map((o) => {
        const m = /^Layout (\d+)$/.exec(o.name);
        return m ? Number(m[1]) : 0;
      }),
    ) + 1;
  prefs.tabCount = n;
  tabs.push({ name: `Layout ${n}`, split: emptySplit() });
  setTab(tabs.length - 1);
}
// (The plots that were only in it keep what was in them: a step back has the tab again.)
function closeTab(i) {
  const tabs = tabsKept();
  if (tabs.length < 2 || !tabs[i]) return;
  tabs.splice(i, 1);
  prefs.tab = i < prefs.tab ? prefs.tab - 1 : Math.min(prefs.tab, tabs.length - 1);
  prefs.split = tabs[prefs.tab].split;
  savePrefs();
  showSplit();
  invalidate();
}
// A plot's gear, pointed at, lights the card of its settings in the panel, if that is open;
// a click that opens the card brings it into view, and so does a middle click (which opens
// it, if it is not).
function gearMore(g) {
  const s = g.settings;
  if (!s || s.more || !s.gear || !s.card) return;
  s.more = true;
  const light = () => s.card.classList.toggle("lit", !s.card.hidden && s.gear.matches(":hover"));
  s.gear.addEventListener("pointerenter", light);
  s.gear.addEventListener("pointerleave", () => s.card.classList.remove("lit"));
  // (A click that opens the card brings it into view in the panel, all of it if it fits.)
  s.gear.addEventListener("click", () =>
    setTimeout(() => {
      light();
      if (!s.card.hidden)
        requestAnimationFrame(() =>
          s.card.scrollIntoView({
            block: s.card.offsetHeight > s.card.parentElement.clientHeight ? "start" : "nearest",
            behavior: "smooth",
          }),
        );
    }, 0),
  );
  s.gear.addEventListener("mousedown", (e) => {
    if (e.button === 1) e.preventDefault();
  });
  s.gear.addEventListener("auxclick", (e) => {
    if (e.button !== 1) return;
    e.preventDefault();
    e.stopPropagation();
    if (s.card.hidden) s.gear.click();
    requestAnimationFrame(() => {
      s.card.scrollIntoView({ block: "start", behavior: "smooth" });
      light();
    });
  });
}
function setSplit(split) {
  if (!split) return;
  prefs.split = split;
  savePrefs();
  // (A layout is set: which button is lit is of this one.)
  showSplit.told = null;
  showSplit();
  invalidate();
}
// The plots as they are at first ("default"), or one plot alone.
function setLayout(layout) {
  if (layout === "custom") {
    const saved = layouts.find((l) => l.name === prefs.custom) || layouts[0];
    if (saved) useLayout(saved);
    else saveLayout();
    return;
  }
  setSplit(
    layout === "default"
      ? defaultSplit()
      : { plot: layout === "time" ? prefs.kind : layout === "bode" ? prefs.bodeKind : layout },
  );
}
// The time response that the button of the top line is of: another one takes the place of
// the one that shows, where it shows (alone, if none does).
// (The same of the Bode button: the Bode plot, or the sensitivity plot, `key` "bodeKind".)
function setKind(kind, key = "kind") {
  const was = prefs[key],
    shown = plotsOf(prefs.split);
  prefs[key] = kind;
  savePrefs();
  if (shown.includes(kind)) showSplit();
  else if (shown.includes(was))
    setSplit(
      JSON.parse(JSON.stringify(prefs.split).replace(`"plot":"${was}"`, `"plot":"${kind}"`)),
    );
  else {
    // (One plot of that kind in the place of the plots over time that show: what was put
    // in those goes with them, until a step back.)
    if (key === "kind") {
      let some = false;
      for (const plot of shown)
        if (kindOf(plot) && plot !== kindOf(plot) && !elsewhere(plot))
          some = unplace(plot, true) || some;
      if (some) changed();
    }
    setSplit({ plot: kind });
  }
}

// The layouts that were saved under a name: kept by the server (in the directory that Julia
// writes to), so for good, and for any browser. The Custom button of the top line shows the
// one used last, and its list the others.
let layouts = [];
async function loadLayouts() {
  try {
    const doc = await (await fetch("api/layouts", { cache: "no-store" })).json();
    layouts = (Array.isArray(doc.layouts) ? doc.layouts : [])
      .map((l) =>
        l && typeof l.name === "string" && l.name.trim()
          ? {
              name: l.name.trim(),
              split: readSplit(l.split),
              tabs: readTabs(l.tabs),
              tab: l.tab,
              ...(l.titles && typeof l.titles === "object"
                ? {
                    titles: Object.fromEntries(
                      Object.entries(l.titles)
                        .filter(([plot, title]) => isPlot(plot) && typeof title === "string")
                        .map(([plot, title]) => [plot, title.slice(0, TITLE_MOST)]),
                    ),
                  }
                : {}),
            }
          : null,
      )
      .filter((l) => l && l.split);
  } catch (e) {}
  showSplit();
}
async function storeLayouts() {
  try {
    const res = await fetch("api/layouts", {
      method: "PUT",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ layouts }),
    });
    if (!res.ok) throw new Error(await res.text());
  } catch (e) {
    setStatus("Could not save the layouts.", String(e.message || e));
  }
}
// (One that was saved with its tabs, `tabs`, has several layouts; `split` is then the one
// of the tab that showed, `tab`, which is all that a page of before the tabs knows.)
const splitsOf = (l) => (l.tabs ? l.tabs.map((o) => o.split) : [l.split]);
const copyOf = (v) => JSON.parse(JSON.stringify(v));
// A saved layout of one tab shows in the tab that shows, and the other tabs stay. One with
// tabs takes the place of all the tabs there are: asked first (Alt+Left has them back).
// (Its plots get the titles that it was saved with, where it has them.)
function titlesOf(saved) {
  for (const [plot, title] of Object.entries(saved.titles || {})) {
    if (title && title !== (kindOf(plot) ? "Response" : nameOf(plot))) prefs.titles[plot] = title;
    else delete prefs.titles[plot];
  }
  for (const g of groups) if (g.showTitle) g.showTitle();
}
// The saved layout that Julia asks for (`layout` of the file: `name`, and an `id` that is
// another with each call of `control_plots_layout`): opened once for each `id`, without
// asking, the tabs in the place of those that are open, or one layout in the tab that shows.
function layoutSaid(doc) {
  const said = doc && doc.layout;
  if (
    !said ||
    typeof said.name !== "string" ||
    typeof said.id !== "string" ||
    prefs.layoutSeen === said.id
  )
    return;
  const saved = layouts.find((l) => l.name === said.name);
  if (!saved) return;
  prefs.layoutSeen = said.id;
  prefs.custom = saved.name;
  titlesOf(saved);
  if (saved.tabs) {
    prefs.tabs = copyOf(saved.tabs);
    prefs.tab = clamp(Math.round(saved.tab) || 0, 0, prefs.tabs.length - 1);
    prefs.split = prefs.tabs[prefs.tab].split;
  } else prefs.split = copyOf(saved.split);
  savePrefs();
  showSplit.told = null;
  if (groups.length) showSplit();
}
async function useLayout(saved) {
  if (!saved.tabs) {
    prefs.custom = saved.name;
    titlesOf(saved);
    setSplit(copyOf(saved.split));
    return;
  }
  const n = tabsKept().length;
  const yes = await ui.choose({
    title: "Open Layout",
    icon: TABS_ICON,
    say: `“${saved.name}” has ${saved.tabs.length} tabs. Replace ${n > 1 ? `all ${n} tabs that are open` : "the tab that is open"} with them?`,
    buttons: [
      { label: "Cancel" },
      {
        label: "Replace Tabs",
        value: true,
        cls: "primary",
        icon: TABS_ICON,
        focus: true,
        tip: "Alt+← brings the tabs of now back",
      },
    ],
  });
  if (!yes) return;
  prefs.custom = saved.name;
  titlesOf(saved);
  prefs.tabs = copyOf(saved.tabs);
  prefs.tab = clamp(Math.round(saved.tab) || 0, 0, prefs.tabs.length - 1);
  prefs.split = prefs.tabs[prefs.tab].split;
  prefs.tabCount = Math.max(prefs.tabCount || 0, prefs.tabs.length);
  savePrefs();
  showSplit.told = null;
  showSplit();
  invalidate();
}
async function saveLayout() {
  // (With several tabs: all of them, or one, chosen in the dialog under the name.)
  const tabs = tabsKept(),
    which = { all: true, one: prefs.tab };
  let also = null;
  if (tabs.length > 1) {
    also = el("div", "which-tabs");
    const row = el("div", "pairs"),
      seg = el("span", "seg"),
      list = el("ul", "list");
    seg.setAttribute("role", "group");
    seg.setAttribute("aria-label", "What is saved");
    const show = () => {
      for (const b of seg.children)
        b.setAttribute("aria-pressed", String((b.dataset.all === "true") === which.all));
      list.hidden = which.all;
      [...list.children].forEach((li, i) => li.classList.toggle("picked", i === which.one));
    };
    for (const [all, label, says] of [
      [
        true,
        `All ${tabs.length} Tabs`,
        "Save every tab: opened again, they take the place of all the tabs",
      ],
      [
        false,
        "One Tab",
        "Save the layout of one tab: opened again, it shows in the tab that shows",
      ],
    ]) {
      const b = el("button", "", label);
      b.type = "button";
      b.dataset.all = String(all);
      b.dataset.label = label;
      b.dataset.tip = says;
      b.onclick = () => {
        which.all = all;
        show();
      };
      seg.append(b);
    }
    tabs.forEach((o, i) => {
      const li = el("li", "", o.name);
      li.dataset.tip = "Save the layout of this tab";
      li.onclick = () => {
        which.one = i;
        show();
      };
      list.append(li);
    });
    row.append(el("span", "", "Save"), seg);
    also.append(row, list);
    show();
  }
  const name = await ui.ask({
    title: "Save Layout",
    icon: SAVE_ICON,
    label: "Name of this layout of the plots",
    value: layouts.some((l) => l.name === prefs.custom) ? "" : prefs.custom,
    ok: (v) => (layouts.some((l) => l.name === v) ? "Replace" : "Save"),
    offers: layouts.map((l) => l.name),
    offersTip: "Save over this layout",
    offersTitle: "Existing layouts",
    check: (v) => (v.length > 40 ? "At most 40 characters." : ""),
    also,
  });
  if (!name) return;
  const now = tabsKept();
  const saved =
    which.all && now.length > 1
      ? {
          name,
          split: copyOf(prefs.split),
          tabs: now.map((o) => ({ name: o.name, split: copyOf(o.split) })),
          tab: prefs.tab,
        }
      : {
          name,
          split: copyOf((now[now.length > 1 ? which.one : prefs.tab] || now[prefs.tab]).split),
        };
  // (With the title of each of its plots, `titles`: Julia finds a plot of it by that, and
  // the layout has them where it is opened.)
  saved.titles = Object.fromEntries(
    splitsOf(saved)
      .flatMap(plotsOf)
      .map((plot) => [plot, baseTitle(plot)]),
  );
  const at = layouts.findIndex((l) => l.name === name);
  if (at < 0) layouts.push(saved);
  else layouts[at] = saved;
  prefs.custom = name;
  savePrefs();
  await storeLayouts();
  showSplit();
}
async function deleteLayout(saved) {
  const yes = await ui.choose({
    title: "Delete Layout",
    icon: X_ICON,
    say: `Delete the layout “${saved.name}”? The plots that show stay as they are.`,
    buttons: [{ label: "Cancel" }, { label: "Delete", value: true, cls: "danger", icon: X_ICON }],
  });
  if (!yes) return;
  layouts = layouts.filter((l) => l !== saved);
  await storeLayouts();
  showSplit();
}
const customItems = () => [
  ...layouts.map((l) => ({
    // (One with tabs: the icon of tabs before its name.)
    label: l.name,
    icon: l.tabs ? TABS_ICON : BLANK_ICON,
    tip: l.tabs ? `${l.tabs.length} tabs: ${l.tabs.map((o) => o.name).join(", ")}` : "",
    selected:
      l.name === prefs.custom &&
      splitsOf(l).some((s) => sameShape(s, prefs.split)) &&
      (!l.tabs || l.tabs.length === tabsKept().length),
    run: () => useLayout(l),
    remove: { tip: `Delete the layout “${l.name}”`, run: () => deleteLayout(l) },
  })),
  ...(layouts.length ? [null] : []),
  { label: "Save Layout As…", icon: SAVE_ICON, run: saveLayout },
];

// A plot is carried to where it is to show: by its button of the top line or, one that
// shows, by its title. Over another plot, the half of that plot that it would get shows
// (the one whose edge the mouse is nearest to); let go there, the two share the place.
const PLOT_NAMES = {
  bode: "Bode Plot",
  sens: "Sensitivity",
  nyq: "Nyquist Plot",
  nic: "Nichols Chart",
  rl: "Root Locus",
  imp: "Impulse Response",
  step: "Step Response",
  ramp: "Ramp Response",
};
let kindList = null;

// The settings of a time response: a card of the panel, which the gear by the plot's title
// shows. In it, how long a time the plot is of: as found (see horizonOf), until it is set
// here, with the slider (from a hundredth of that to a hundred times it) or as a number.
const SLIDER = 1000;
// What a plot's card has, once: its title to carry it by, its × and, of a plot over time,
// its settings.
function equip(g) {
  if (g.equipped) return;
  g.equipped = true;
  carry(g.el.querySelector("h2"), g.name);
  // (Another plot of a kind goes with what was put in it.)
  g.el.querySelector("button.hide").onclick = () => {
    const split = without(prefs.split, g.name);
    if (!split) return;
    if (g.time && !elsewhere(g.name)) {
      unplace(g.name);
      if (g.name !== g.time && !Object.values(prefs.placed).includes(g.name)) {
        delete prefs.titles[g.name];
        savePrefs();
      }
    }
    // (Another plot of a type that no tab has any more: nothing is in it after that.)
    else if (!g.time && g.name !== g.type && !elsewhere(g.name)) {
      if (vacate(g.name)) changed();
      delete prefs.titles[g.name];
    }
    setSplit(split);
  };
  // (Folded to its title, and all of the tab: two buttons after the gear, each with the icon
  // of what a click does now.)
  const button = (cls) => {
    let b = g.el.querySelector("button." + cls);
    if (!b) {
      b = el("button", "icon " + cls);
      b.type = "button";
      g.el.querySelector("button.hide").before(b);
    }
    return b;
  };
  const min = button("fold"),
    max = button("max");
  // (Before them all, while some of what is in the plot is hidden for now: a dashed eye,
  // which lists those, to show one again.)
  let hid = g.el.querySelector("button.hid");
  if (!hid) {
    hid = el("button", "icon hid");
    hid.type = "button";
    hid.innerHTML = lineIcon(EYE_SOME_ICON);
    hid.hidden = true;
    g.el.querySelector("h2 > button.icon").before(hid);
  }
  const hiddenIn = () => {
    const hid = (sys) => !isShown(sys) || hidAt(sys, g.name);
    if (g.type === "rl") {
      const sys = locusSaid(g.name);
      return sys && hid(sys) ? [sys] : [];
    }
    if (g.time)
      return systems.filter(
        (sys) =>
          sys.listed &&
          hid(sys) &&
          timeOn(sys) &&
          wiresOf(sys).pairs.some((key) => placesOf(wiresOf(sys), key).includes(g.name)),
      );
    return systems.filter((sys) => sys.listed && hid(sys) && partsOf(sys).includes(g.name));
  };
  g.showHidden = () => {
    const those = hiddenIn(),
      names = those.map((sys) => sys.label).join(", ");
    if (hid.hidden === !those.length && hid.dataset.names === names) return;
    hid.hidden = !those.length;
    hid.dataset.names = names;
    hid.setAttribute("aria-label", `Hidden for now in this plot: ${names}`);
  };
  // (Pointed at, it lists them at once, each to show again in this plot.)
  ui.hoverMenu(hid, () => {
    const those = hiddenIn();
    return [
      ...those.map((sys) => ({
        label: `Show ${sys.label}`,
        icon: EYE_ICON,
        run: () => showIn(sys, g.name),
      })),
      ...(those.length > 1
        ? [
            null,
            {
              label: "Show All",
              icon: EYE_ICON,
              run: () => those.forEach((sys) => showIn(sys, g.name)),
            },
          ]
        : []),
    ];
  });
  g.showHidden();
  min.onclick = () => setFolded(g.name, !folded(g.name));
  max.onclick = () => setMaxed(g.name, maxed() !== g.name);
  g.showButtons = (full) => {
    const flat = folded(g.name) && full !== g.name,
      big = full === g.name,
      state = `${flat}|${big}`;
    if (g.buttonsOf === state) return;
    g.buttonsOf = state;
    g.el.classList.toggle("folded", flat);
    g.el.classList.toggle("maxed", big);
    min.innerHTML = lineIcon(flat ? UNFOLD_ICON : FOLD_ICON);
    min.dataset.tip = flat ? "Open the plot again" : "Fold to the title";
    min.setAttribute("aria-label", min.dataset.tip);
    min.setAttribute("aria-pressed", flat);
    max.innerHTML = lineIcon(big ? UNMAX_ICON : MAX_ICON);
    max.dataset.tip = big ? "Back among the other plots" : "Fill the tab";
    max.setAttribute("aria-label", max.dataset.tip);
    max.setAttribute("aria-pressed", big);
  };
  g.buttonsOf = null;
  g.showButtons(maxed());
  // (This plot alone, in the tab: a button before the ×.)
  let only = g.el.querySelector("button.only");
  if (!only) {
    only = el("button", "icon only");
    only.type = "button";
    only.innerHTML = lineIcon(ONLY_ICON);
    g.el.querySelector("button.hide").before(only);
  }
  only.setAttribute("aria-label", "Show only this plot");
  only.dataset.tip = "Show only this plot";
  only.onclick = () => {
    if (folded(g.name)) {
      prefs.folded = Object.assign({}, prefs.folded);
      delete prefs.folded[g.name];
    }
    setSplit({ plot: g.name });
  };
  if (g.time) timeSettings(g);
  else plotSettings(g);
  gearMore(g);
  titled(g);
}
// A card's title is its plot's name until it is given another: clicked, it is typed over in
// its place (Enter or a click elsewhere takes it, Escape leaves it; nothing: its name again).
// The rest of the card's top line carries the plot.
function titled(g) {
  const h = g.el.querySelector("h2"),
    from = h.querySelector(".lbl") || h;
  // (Or the title of the plot that this one's card was made after.)
  const text =
    from.querySelector(":scope > .title") ||
    [...from.childNodes].find((n) => n.nodeType === 3 && n.textContent.trim());
  if (!text) return;
  const title = el("span", "title", baseTitle(g.name));
  title.spellcheck = false;
  title.setAttribute("role", "textbox");
  title.setAttribute("aria-label", "Title of the plot");
  title.dataset.tip = "Click to give the plot another title";
  text.replaceWith(title);
  // (Of a plot over time: what goes in, after the title, to choose.)
  let goes = null;
  if (g.time) {
    const to = el("span", "to");
    const host = el("span", "kind");
    to.append("to", host);
    for (const type of ["pointerdown", "mousedown", "click", "dblclick"])
      to.addEventListener(type, (e) => e.stopPropagation());
    goes = ui.dropdown(host, {
      label: "What goes in",
      floats: true,
      face: () => ({
        html: lineIcon(INPUT_ICONS[g.time]) + el("span", "", TIME_WORDS[g.time]).outerHTML,
        tip: "What the responses are to. Choose another",
      }),
      items: () =>
        KINDS.map((kind) => ({
          label: KIND_NAMES[kind],
          icon: INPUT_ICONS[kind],
          selected: kind === g.time,
          run: () => {
            if (kind !== g.time) rekind(g.name, kind);
          },
        })),
    });
    h.querySelector(".to")?.remove();
    title.after(to);
  }
  const show = () => {
    title.textContent = baseTitle(g.name);
    if (goes && goes.show) goes.show();
    const card = g.settings && g.settings.card.querySelector("h2");
    if (card && card.firstChild && card.firstChild.nodeType === 3)
      card.firstChild.textContent = titleOf(g.name);
  };
  show();
  g.showTitle = show;
  const done = (take) => {
    if (title.contentEditable !== "plaintext-only") return;
    title.contentEditable = "false";
    if (take) {
      const to = title.textContent.replace(/\s+/g, " ").trim().slice(0, TITLE_MOST);
      if (to && to !== (g.time ? "Response" : nameOf(g.name))) prefs.titles[g.name] = to;
      else delete prefs.titles[g.name];
      savePrefs();
    }
    show();
    window.getSelection().removeAllRanges();
  };
  title.addEventListener("click", () => {
    if (title.contentEditable === "plaintext-only") return;
    tip.hide("control");
    title.contentEditable = "plaintext-only";
    title.focus();
    window.getSelection().selectAllChildren(title);
  });
  title.addEventListener("keydown", (e) => {
    if (title.contentEditable !== "plaintext-only") return;
    e.stopPropagation();
    if (e.key === "Enter") {
      e.preventDefault();
      title.blur();
    } else if (e.key === "Escape") {
      e.preventDefault();
      done(false);
      title.blur();
    }
  });
  title.addEventListener("blur", () => done(true));
}
// ---- Time ranges that go together ---------------------------------------------------------
// Plots over time whose time range is one: `session.synced`, a list of sets of their names.
// Set in one of a set (the slider, the number, Auto), it is set in all of them; a plot that
// joins takes the others to the range it has. (Not the views: each is still panned and
// zoomed by itself.)
const SYNC_ICON =
  '<path d="M8.500 11.500a3.500 3.500 0 0 0 5 0l3-3a3.500 3.500 0 0 0-5-5l-1 1"/><path d="M11.500 8.500a3.500 3.500 0 0 0-5 0l-3 3a3.500 3.500 0 0 0 5 5l1-1"/>';
const BLANK_ICON = '<path d="M10 10h0" stroke="none"/>';
const timeGroupOf = (name) => groups.find((g) => g.time && g.name === name);
// (Those that `name` goes with: the ones that there are, whether they show or not.)
const syncedWith = (name) =>
  ((session.synced || []).find((set) => set.includes(name)) || []).filter(
    (n) => n !== name && timeGroupOf(n),
  );
// The time that shows is one too: whatever moves it in one of them (a pan, the wheel, the
// Zoom tool's box, a fit, a step back) moves it in the others that show, as it happens.
const SAME = { busy: false };
function sameTime(g, pane, from) {
  if (SAME.busy) return;
  const xr = (from || pane).xr;
  if (!(xr.end > xr.start)) return;
  SAME.busy = true;
  try {
    for (const name of syncedWith(g.name)) {
      const other = timeGroupOf(name),
        q = other && places[name] && other.panes[0];
      if (!q || (q.xr.start === xr.start && q.xr.end === xr.end)) continue;
      // (As it was set in the one: by the page, or by the user.)
      const was = q.setting;
      q.setting = was || !!pane.setting;
      try {
        q.xr.setv({ start: xr.start, end: xr.end });
      } finally {
        q.setting = was;
      }
    }
  } finally {
    SAME.busy = false;
  }
}
function spanTo(names, span) {
  for (const name of names) {
    const g = timeGroupOf(name);
    if (!g) continue;
    if (span > 0 && Number.isFinite(span)) session.span[name] = span;
    else delete session.span[name];
    g.auto = true;
    fittedY(g);
    if (laidOut(g)) g.fit();
    else showSettings(g);
  }
}
// `a` and `b` go together from now (`on`), at the range that `a` has; or `b` no longer goes
// with the others. Without `b`: `a` goes with none.
function setSynced(a, b, on) {
  let sets = (session.synced || []).map((set) => set.slice());
  if (on) {
    const g = timeGroupOf(a),
      span = session.span[a] > 0 ? session.span[a] : (g && g.found) || 10;
    const all = [
      ...new Set([a, b, ...sets.filter((set) => set.includes(a) || set.includes(b)).flat()]),
    ];
    sets = sets.filter((set) => !set.includes(a) && !set.includes(b)).concat([all]);
    session.synced = sets;
    spanTo(all, Number(span.toPrecision(6)));
  } else {
    const out = b || a;
    session.synced = sets
      .map((set) => set.filter((n) => n !== out))
      .filter((set) => set.length > 1);
  }
  saveSession();
  for (const g of groups) if (g.time) showSettings(g);
  invalidate();
}
// The mark by a plot's "Time (s)" that says so: pointed at, its tip names the others, each
// to be taken out there.
function syncMark(g, pane) {
  const others = syncedWith(g.name).filter((n) => places[n]),
    f = others.length ? pane.frame() : null;
  let b = g.syncMark;
  if (!f) {
    if (b && !b.hidden) b.hidden = true;
    return;
  }
  if (!b) {
    b = g.syncMark = el("button", "icon sync-mark stays");
    b.type = "button";
    b.innerHTML = lineIcon(SYNC_ICON, 14);
    b.plot = g.name;
    b.setAttribute("aria-label", "Time range synced");
    g.el.querySelector(".stage").append(b);
  }
  const left = Math.round(f.left + f.width / 2 - 46) + "px";
  if (b.hidden) b.hidden = false;
  if (b.style.left !== left) b.style.left = left;
}
function syncTip(mark) {
  const name = mark.plot,
    others = syncedWith(name).filter((n) => places[n]);
  if (!others.length) return null;
  const list = el("ul", "list");
  for (const n of others) {
    const li = el("li");
    li.innerHTML = lineIcon(ui.CHECK_ICON);
    li.append(el("span", "", titleOf(n)));
    li.dataset.tip = "Click to stop syncing with it";
    // (The press takes the keyboard from nothing: the tip would go with it.)
    li.onmousedown = (e) => e.preventDefault();
    li.onclick = (e) => {
      e.stopPropagation();
      setSynced(name, n, false);
      tip.hide("control");
      if (syncedWith(name).some((o) => places[o])) tip.show(mark);
    };
    list.append(li);
  }
  return [el("div", "d", "Time range synced with"), list];
}
function timeSettings(g) {
  {
    const card = el("section", "card settings"),
      field = el("div", "field"),
      head = el("div", "field-head");
    card.id = "settings-" + g.name;
    const label = el("label", "", "Time range (s)"),
      number = el("input"),
      slider = el("input"),
      row = el("div", "buttons"),
      auto = el("button", "", "Auto");
    ui.number(number);
    number.min = 0;
    number.step = "any";
    number.id = `span-${g.name}-n`;
    number.dataset.tip = "Time in seconds";
    slider.type = "range";
    slider.min = 0;
    slider.max = SLIDER;
    slider.step = 1;
    slider.id = `span-${g.name}`;
    label.htmlFor = slider.id;
    auto.type = "button";
    auto.dataset.tip = "Until it settles";
    head.append(label, number);
    row.append(auto);
    field.append(head, slider, row);
    // Whether what goes in shows too.
    const pairs = paired(
      showOrHide(
        "Input",
        "Whether the input shows",
        "Draw the input, dashed",
        "Only the responses",
        "inputs",
        undefined,
        g.name,
      ),
      showOrHide(
        "Y range",
        "Whether the y range follows the curves",
        "Fit the y range to the curves in view, from a fit until the wheel over the y axis sets it",
        "Leave the y range as it is set",
        "autoY",
        ["Auto", "Manual"],
        g.name,
      ),
    );
    card.append(cardTitle(g.name), field, pairs);
    $("cards").append(card);
    // (Of this plot, and of those that its time range goes with.)
    const set = (span) => {
      spanTo([g.name, ...syncedWith(g.name)], span);
      saveSession();
      invalidate();
    };
    // Which other plots over time its time range goes with: those that show, to tick.
    const syncHost = el("span", "sync-range");
    row.append(syncHost);
    const sync = ui.dropdown(syncHost, {
      label: "Sync the time range",
      floats: true,
      face: () => {
        const on = syncedWith(g.name).length > 0;
        syncHost.classList.toggle("on", on);
        return {
          html: lineIcon(SYNC_ICON) + el("span", "", on ? "Synced" : "Sync").outerHTML,
          tip: on
            ? "The time range is the same as in: " + syncedWith(g.name).map(titleOf).join(", ")
            : "Have the same time range as other time responses",
        };
      },
      items: () => {
        const with_ = syncedWith(g.name),
          others = groups.filter((o) => o.time && o !== g && places[o.name]).map((o) => o.name);
        return [
          ...others.map((n) => ({
            label: titleOf(n),
            icon: with_.includes(n) ? ui.CHECK_ICON : BLANK_ICON,
            checked: with_.includes(n),
            stays: true,
            tip: with_.includes(n)
              ? "Stop syncing with it"
              : "Take it to this time range, and keep the two the same",
            run: () => setSynced(g.name, n, !with_.includes(n)),
          })),
          ...(others.length
            ? []
            : [{ label: "No other time response shows", icon: BLANK_ICON, run: () => {} }]),
          // (Always there, the last one: with none ticked it has nothing to do.)
          null,
          {
            label: "Desync",
            icon: X_ICON,
            danger: true,
            tip: with_.length ? "Sync with none of them" : "It is synced with none",
            run: () => {
              if (with_.length) setSynced(g.name, null, false);
            },
          },
        ];
      },
    });
    slider.oninput = () => set(g.found * Math.pow(10, (4 * slider.value) / SLIDER - 2));
    number.onchange = () => set(Number(number.value));
    auto.onclick = () => set(0);
    // (The wheel scrolls the panel: it does not change these.)
    for (const input of [slider, number])
      input.addEventListener("wheel", () => input.blur(), { passive: true });
    const gear = g.el.querySelector("button.gear");
    gear.onclick = () => {
      session.settings = Object.assign({}, session.settings, {
        [g.name]: !(session.settings || {})[g.name],
      });
      saveSession();
      showSettings(g);
    };
    g.settings = { card, slider, number, auto, gear, sync };
    showSettings(g);
  }
}
// The settings of a plot that is not over time: a card of its own, as each plot over time
// has. What it shows or hides is the plot's own (`prefs.per`, `option(key, plot)`); the
// margins that a loop should keep are the same in every Nichols chart.
function plotSettings(g) {
  const gear = g.el.querySelector("button.gear");
  if (!gear || g.settings) return;
  const card = el("section", "card settings"),
    on = (name, what, shows, hides, key, words) =>
      showOrHide(name, what, shows, hides, key, words, g.name);
  card.id = "settings-" + g.name;
  card.append(cardTitle(g.name));
  if (g.type === "bode") {
    // Whether its margins show.
    card.append(
      paired(
        on(
          "Margins",
          "Whether the margins show",
          "Mark where the margins are measured",
          "Only the curves",
          "margins",
        ),
        on(
          "Y range",
          "Whether the y range follows the curves",
          "Fit the y range to the curves in view, from a fit until the wheel over the y axis sets it",
          "Leave the y range as it is set",
          "autoY",
          ["Auto", "Manual"],
        ),
      ),
    );
  } else if (g.type === "sens") {
    // Whether the loop's poles and zeros in the right half plane are marked.
    card.append(
      paired(
        on(
          "Unstable poles",
          "Whether the loop's unstable poles are marked",
          "A triangle on the 0 dB line at each right-half-plane pole of L. The bandwidth should be at least twice its frequency",
          "No marks",
          "unstable",
        ),
        on(
          "Non-minimum phase zeros",
          "Whether the loop's non-minimum phase zeros are marked",
          "A circle on the 0 dB line at each right-half-plane zero of L. The bandwidth should be at most half its frequency",
          "No marks",
          "nonminimum",
        ),
      ),
    );
  } else if (g.type === "nyq") {
    card.append(
      paired(
        on(
          "Negative frequencies",
          "Whether the half of negative frequencies shows",
          "Also draw the negative frequencies, fainter",
          "Positive frequencies only",
          "mirror",
        ),
        on(
          "Unit circle",
          "Whether the unit circle shows",
          "Circle of gain 1",
          "No circle",
          "circle",
        ),
      ),
    );
  } else if (g.type === "nic") {
    // The margins that a loop should keep, and whether their box shows.
    const number = (name, key, step, says) => {
      const field = el("div", "field"),
        head = el("div", "field-head"),
        label = el("label", "", name),
        box = el("input"),
        slider = el("input");
      ui.number(box);
      box.min = 0;
      box.max = NEED[key];
      box.step = "any";
      box.id = `need-${key}-n-${g.name}`;
      box.dataset.tip = says;
      slider.type = "range";
      slider.min = 0;
      slider.max = NEED[key];
      slider.step = step;
      slider.id = `need-${key}-${g.name}`;
      slider.dataset.tip = says;
      label.htmlFor = slider.id;
      const show = () => {
        slider.value = prefs.need[key];
        if (document.activeElement !== box) box.value = String(prefs.need[key]);
      };
      optionShown.push(show);
      const set = (v) => {
        if (!Number.isFinite(v)) {
          show();
          return;
        }
        prefs.need[key] = clamp(Number(v.toPrecision(4)), 0, NEED[key]);
        savePrefs();
        for (const o of optionShown) o();
        invalidate();
      };
      slider.oninput = () => set(Number(slider.value));
      box.onchange = () => {
        set(box.value === "" ? NaN : Number(box.value));
        box.value = String(prefs.need[key]);
      };
      // (The wheel scrolls the panel: it does not change these.)
      for (const input of [slider, box])
        input.addEventListener("wheel", () => input.blur(), { passive: true });
      show();
      head.append(label, box);
      field.append(head, slider);
      return field;
    };
    card.append(
      paired(
        on(
          "Grid",
          "Whether the chart's grid shows",
          "Lines of constant closed-loop gain and phase",
          "Plain grid",
          "grid",
        ),
        showOrHide(
          "Required margins",
          "Whether the box of the required margins shows",
          "Box around (−180°, 0 dB). A curve outside it has these margins. The same in every Nichols chart",
          "No box",
          "need",
        ),
      ),
      number("Gain margin (dB)", "gm", 0.5, "The box's half height"),
      number("Phase margin (°)", "pm", 1, "The box's half width"),
    );
  }
  $("cards").append(card);
  gear.onclick = () => {
    session.settings = Object.assign({}, session.settings, {
      [g.name]: !(session.settings || {})[g.name],
    });
    saveSession();
    showSettings(g);
  };
  g.settings = { card, gear };
  showSettings(g);
}
// A line of a settings card that shows something of the plot or hides it: its name, then a
// `.seg` of the two.
// The title of a plot's settings card, with a × that closes the card (as the plot's gear does).
function cardTitle(name) {
  const h = el("h2", "", titleOf(name)),
    x = el("button", "icon hide");
  x.type = "button";
  x.setAttribute("aria-label", "Close");
  x.dataset.tip = "Close";
  x.innerHTML = lineIcon(ui.CROSS_ICON);
  x.onclick = () => {
    const g = groups.find((o) => o.name === name);
    session.settings = Object.assign({}, session.settings, { [name]: false });
    saveSession();
    showSettings(g);
  };
  h.append(x);
  return h;
}
// (Those of a card are the lines of one `.pairs`: paired.)
const paired = (...lines) => {
  const pairs = el("div", "pairs");
  pairs.append(...lines);
  return pairs;
};
function showOrHide(name, what, shows, hides, key, words = ["Show", "Hide"], plot) {
  const pairs = el("div"),
    seg = el("span", "seg");
  seg.setAttribute("role", "group");
  seg.setAttribute("aria-label", what);
  const press = () => {
    for (const b of seg.children)
      b.setAttribute("aria-pressed", (b.dataset.value === "show") === option(key, plot));
  };
  for (const [value, text, says] of [
    ["show", words[0], shows],
    ["hide", words[1], hides],
  ]) {
    const b = el("button", "", text);
    b.type = "button";
    b.dataset.value = value;
    b.dataset.label = text;
    b.dataset.tip = says;
    b.onclick = () => setOption(key, value === "show", plot);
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
  const open = !!(session.settings || {})[g.name] && !!places[g.name],
    span = session.span[g.name] > 0 ? session.span[g.name] : g.found || 10;
  // (Told only what changed: this is done at each step of a gap that is dragged.)
  if (s.card.hidden !== !open) {
    s.card.hidden = !open;
    scrollsLater();
  }
  if (s.gear.getAttribute("aria-pressed") !== String(open))
    s.gear.setAttribute("aria-pressed", open);
  // (Its numbers are told when it shows: `g.found` is worked out when it is asked for.)
  if (!s.number || !open) return;
  const number = String(Number(span.toPrecision(4))),
    slider = String(
      clamp(Math.round(((Math.log10(span / (g.found || 10)) + 2) / 4) * SLIDER), 0, SLIDER),
    );
  if (document.activeElement !== s.number && s.number.value !== number) s.number.value = number;
  if (s.slider.value !== slider) s.slider.value = slider;
  if (s.auto.disabled !== !(session.span[g.name] > 0))
    s.auto.disabled = !(session.span[g.name] > 0);
  // (Whether its time range goes with others: the button says so.)
  const synced = syncedWith(g.name).join("|");
  if (s.synced !== synced) {
    s.synced = synced;
    s.sync.show();
  }
}
// Whether the panel's cards scroll: looked at once the browser has laid them out (to look at
// once for each card that changed would have it lay out the page each time).
let scrollsPending = false;
function scrollsLater() {
  if (scrollsPending) return;
  scrollsPending = true;
  requestAnimationFrame(() => {
    scrollsPending = false;
    const cards = $("cards");
    cards.classList.toggle("scrolls", cards.scrollHeight > cards.clientHeight);
    fitSide();
  });
}
const KIND_NAMES = { imp: "Impulse", step: "Step", ramp: "Ramp" };
// (`started` is told when it is carried off: a list it was in closes.)
// (`fresh`: of a button for a kind of plot over time, which makes another of that kind where
// the layout has one already.)
function carry(handle, which, started, fresh) {
  handle.addEventListener("pointerdown", (e) => {
    let plot = typeof which === "function" ? which() : which;
    const another = !!fresh && isPlot(plot) && plotsAnywhere().includes(plot);
    if (another) plot = freshPlot(plot);
    if (e.button !== 0 || e.target.closest("button.hide, .info, .title")) return;
    const x0 = e.clientX,
      y0 = e.clientY,
      work = $("work");
    let chip = null,
      drop = null,
      into = null;
    // (Carried by its card onto another tab, it goes out of the tab it was in.)
    const home = handle.closest(".pane") ? tabsKept()[prefs.tab] : null;
    let aim = null,
      aiming = 0;
    const move = (m) => {
      if (!chip) {
        if (Math.hypot(m.clientX - x0, m.clientY - y0) < 6) return;
        chip = el("div", "carried", titleOf(plot));
        drop = el("div", "drop");
        drop.hidden = true;
        document.body.append(chip);
        work.append(drop);
        document.body.classList.add("carrying");
        tip.hide();
        pointer = null;
        pointed();
        if (started) started();
      }
      chip.style.left = m.clientX + 12 + "px";
      chip.style.top = m.clientY + 14 + "px";
      const r = work.getBoundingClientRect(),
        x = m.clientX - r.left,
        y = m.clientY - r.top;
      const over = tabAt(m.clientX, m.clientY);
      if (over !== aim) {
        clearTimeout(aiming);
        lightTab(null);
        aim = over;
        if (aim !== null && aim !== prefs.tab) {
          lightTab(aim);
          aiming = setTimeout(() => {
            setTab(aim);
            aim = null;
          }, TAB_DWELL);
        }
      }
      into = null;
      // (A tab with no plot yet: all of it is the place.)
      const top = $("tabs").offsetHeight + TABS_GAP;
      if (isEmpty(prefs.split) && x >= 0 && x <= r.width && y >= top && y <= r.height) {
        into = { whole: true };
        Object.assign(drop.style, {
          left: "0px",
          top: top + "px",
          width: r.width + "px",
          height: r.height - top + "px",
        });
      }
      for (const [name, p] of Object.entries(places)) {
        if (name === plot || x < p.x || x > p.x + p.w || y < p.y || y > p.y + p.h) continue;
        const dx = (x - p.x) / p.w - 0.5,
          dy = (y - p.y) / p.h - 0.5;
        const side =
          Math.abs(dx) > Math.abs(dy) ? (dx < 0 ? "left" : "right") : dy < 0 ? "top" : "bottom";
        const row = side === "left" || side === "right",
          w = row ? p.w / 2 : p.w,
          h = row ? p.h : p.h / 2;
        into = { name, side };
        Object.assign(drop.style, {
          left: p.x + (side === "right" ? p.w / 2 : 0) + "px",
          top: p.y + (side === "bottom" ? p.h / 2 : 0) + "px",
          width: w + "px",
          height: h + "px",
        });
      }
      drop.hidden = !into;
    };
    const done = (u) => {
      window.removeEventListener("pointermove", move);
      window.removeEventListener("pointerup", done);
      window.removeEventListener("pointercancel", done);
      if (!chip) return;
      chip.remove();
      drop.remove();
      clearTimeout(aiming);
      lightTab(null);
      document.body.classList.remove("carrying");
      // (Not a click of the button: that would show the plot alone.)
      const swallow = (c) => {
        c.stopPropagation();
        c.preventDefault();
      };
      window.addEventListener("click", swallow, { capture: true, once: true });
      setTimeout(() => window.removeEventListener("click", swallow, true), 0);
      if (into && u.type === "pointerup") {
        // (Another one starts with nothing in it.)
        if (another && vacate(plot)) changed();
        const tabs = tabsKept();
        if (home && home !== tabs[prefs.tab] && tabs.includes(home))
          home.split = without(home.split, plot) || emptySplit();
        setSplit(
          into.whole
            ? { plot }
            : beside(without(prefs.split, plot) || { plot: into.name }, into.name, plot, into.side),
        );
      }
    };
    window.addEventListener("pointermove", move);
    window.addEventListener("pointerup", done);
    window.addEventListener("pointercancel", done);
  });
}
// A transfer function is carried from the list onto a plot, to show in it. Over a plot that
// can show it, it shows there at once, as it would when let go, and the others are dim; the
// plot is lit, with what letting go would do. Escape puts it down where it was.
function carrySystem(li, sys) {
  li.addEventListener("pointerdown", (e) => {
    if (e.button !== 0 || e.target.closest("button")) return;
    const x0 = e.clientX,
      y0 = e.clientY,
      work = $("work");
    let chip = null,
      drop = null,
      into = null;
    // (What it does over `plot`: whether it can, whether it is there already, and what it says.)
    const what = (plot) => {
      const name = titleOf(plot),
        label = sys.label;
      // (A root locus is of one: it takes the place of the one that the plot is of.)
      if (typeOf(plot) === "rl") {
        if (!sys.locus)
          return {
            say: `${label} has no root locus${sys.sampled ? ": it is kept as samples" : ""}`,
          };
        const of = locusSaid(plot),
          there = of === sys && isShown(sys);
        return {
          can: true,
          there,
          say: there
            ? `The root locus is of ${label}`
            : of && of !== sys && isShown(of)
              ? `Root locus of ${label}, in the place of ${of.label}`
              : `Root locus of ${label}`,
        };
      }
      if (kindOf(plot))
        return hasTime(sys)
          ? { can: true, there: false, say: `Show ${label} in ${titleOf(plot)}` }
          : { say: `${label} has no time response` };
      const there = isShown(sys) && partsOf(sys).includes(plot);
      if (typeOf(plot) === "sens" && !sensOf(sys)) return { say: `${label} has no sensitivities` };
      return {
        can: true,
        there,
        say: there ? `${label} is in ${name}` : `Show ${label} in ${name}`,
      };
    };
    const showPreview = (next) => {
      const was = preview;
      if ((was && was.plot) === (next && next.plot)) return;
      preview = next;
      // (The root locus is made again, of it, and back.)
      for (const rl of ofType("rl"))
        if ((was && was.plot === rl.name) || (next && next.plot === rl.name)) makeLocusLinesOf(rl);
      // (The plot shows what letting go would give: fitted with it, if it is a plot that is
      // fitted, and as it was again when the mouse leaves it.)
      for (const g of groups)
        if (
          ((was && was.plot === g.name) || (next && next.plot === g.name)) &&
          g.auto &&
          laidOut(g)
        )
          g.fit();
      invalidate();
    };
    const end = (to) => {
      window.removeEventListener("pointermove", move);
      window.removeEventListener("pointerup", up);
      window.removeEventListener("pointercancel", cancel);
      window.removeEventListener("keydown", key, true);
      if (!chip) return;
      chip.remove();
      drop.remove();
      document.body.classList.remove("carrying");
      $("systems").classList.remove("deriving");
      showPreview(null);
      light(focused || null, focused ? "focus" : "drag");
      // (Not a click of the entry: that would hide it.)
      const swallow = (c) => {
        c.stopPropagation();
        c.preventDefault();
      };
      window.addEventListener("click", swallow, { capture: true, once: true });
      setTimeout(() => window.removeEventListener("click", swallow, true), 0);
      for (const o of $("systems").querySelectorAll("li.taking, li.refusing"))
        o.classList.remove("taking", "refusing");
      if (to && to.variable) addToVar(sys, to);
      else if (to === "derive") derivedDialog(null, sys.label);
      else if (to) putIn(sys, to);
    };
    const move = (m) => {
      if (!chip) {
        if (Math.hypot(m.clientX - x0, m.clientY - y0) < 6) return;
        chip = el("div", "carried");
        chip.append(named(sys), el("span", "say"));
        drop = el("div", "drop into");
        drop.append(el("span", "say"));
        drop.hidden = true;
        document.body.append(chip);
        work.append(drop);
        document.body.classList.add("carrying");
        tip.hide();
        pointer = null;
        pointed();
      }
      chip.style.left = m.clientX + 12 + "px";
      chip.style.top = m.clientY + 14 + "px";
      const r = work.getBoundingClientRect(),
        x = m.clientX - r.left,
        y = m.clientY - r.top;
      // (Over the list's derived ones: let go there, it is one to make another of.)
      const zone = [...$("systems").querySelectorAll(".zone")].map((o) =>
        o.getBoundingClientRect(),
      );
      const deriving =
        zone.length > 0 &&
        m.clientX >= zone[0].left &&
        m.clientX <= zone[0].right &&
        m.clientY >= zone[0].top &&
        m.clientY <= zone[zone.length - 1].bottom;
      // (Over a variable's entry: let go there, it is one more that the variable can be.)
      const over = [...$("systems").querySelectorAll("li")].find((o) => {
        if (!o.system || !o.system.variable) return false;
        const b = o.getBoundingClientRect();
        return (
          m.clientX >= b.left && m.clientX <= b.right && m.clientY >= b.top && m.clientY <= b.bottom
        );
      });
      const takes = over && intoVar(sys, over.system);
      for (const o of $("systems").querySelectorAll("li.taking, li.refusing"))
        if (o !== over) o.classList.remove("taking", "refusing");
      if (over) {
        over.classList.toggle("taking", !!takes.can);
        over.classList.toggle("refusing", !takes.can);
      }
      chip.lastChild.textContent = takes ? takes.say : "";
      chip.classList.toggle("cannot", !!takes && !takes.can);
      $("systems").classList.toggle("deriving", deriving);
      // (One that is only there for the others goes nowhere else.)
      const hit =
        !deriving &&
        !over &&
        sys.listed &&
        Object.entries(places).find(
          ([, p]) => x >= p.x && x <= p.x + p.w && y >= p.y && y <= p.y + p.h,
        );
      into = takes ? (takes.can ? over.system : null) : deriving ? "derive" : null;
      if (hit) {
        const [plot, p] = hit,
          does = what(plot);
        Object.assign(drop.style, {
          left: p.x + "px",
          top: p.y + "px",
          width: p.w + "px",
          height: p.h + "px",
        });
        drop.classList.toggle("cannot", !does.can);
        drop.firstChild.textContent = does.say;
        if (does.can) into = plot;
        showPreview(does.can && !does.there ? { sys, plot } : null);
        light(does.can ? sys : focused || null, does.can ? "drag" : "focus");
      } else {
        showPreview(null);
        light(focused || null, focused ? "focus" : "drag");
      }
      drop.hidden = !hit;
    };
    const up = () => end(into);
    const cancel = () => end(null);
    const key = (k) => {
      if (k.key === "Escape" && chip) {
        k.preventDefault();
        k.stopPropagation();
        end(null);
      }
    };
    window.addEventListener("pointermove", move);
    window.addEventListener("pointerup", up);
    window.addEventListener("pointercancel", cancel);
    window.addEventListener("keydown", key, true);
  });
}
// ---- Undo and redo --------------------------------------------------------------------
// All that the page has set is one state: the options (`prefs`: the layout, the titles, what
// the plots' settings say), what is set of each transfer function (`session`: where it
// shows, its responses, its line), and the view of each plot that is not as it was fitted.
// Whenever that has come to rest after a change (`noted`, by all that saves either), it is
// kept, if it is another than the last: Ctrl+Z goes back through those, Ctrl+Y or
// Ctrl+Shift+Z forward again. A drag, or a slider that is moved, is one step. What Julia
// sends is no part of it: another run starts it over.
const HISTORY = { list: [], at: -1, timer: 0, restoring: false, most: 300, rest: 350 };
function noted() {
  clearTimeout(HISTORY.timer);
  HISTORY.timer = setTimeout(keep, HISTORY.rest);
}
function stateNow() {
  tabsKept();
  const options = Object.assign({}, prefs),
    rest = Object.assign({}, session),
    views = {};
  // (Not the width of the panel, nor what is of this tab only.)
  delete options.side;
  delete rest.views;
  delete rest.hz;
  delete rest.run;
  const round = (v) => Number(v.toPrecision(12));
  for (const g of groups)
    if (!g.auto)
      views[g.name] = g.panes.map((p) => [p.xr.start, p.xr.end, p.yr.start, p.yr.end].map(round));
  return JSON.stringify({ prefs: options, session: rest, views });
}
function keep() {
  clearTimeout(HISTORY.timer);
  if (!groups.length) return;
  const now = stateNow(),
    H = HISTORY;
  keepLayout();
  // (What a step back or forward comes to rest as is that step, not a new one: all that
  // the page does by itself after it, as plots are laid out again, until the user does
  // something.)
  if (H.restoring && H.at >= 0) {
    H.list[H.at] = now;
    return;
  }
  if (H.at >= 0 && H.list[H.at] === now) return;
  H.list.length = H.at + 1;
  H.list.push(now);
  if (H.list.length > H.most) H.list.shift();
  H.at = H.list.length - 1;
}
// ---- The layouts that there were ------------------------------------------------------------
// Back and forward among the layouts, as among the pages of a browser (the buttons before
// Fit; Alt+Left, Alt+Right): which plots show, where and how large, their titles and
// kinds, and which transfer functions are in each, shown or hidden for now (`layoutNow`),
// not how each is panned and zoomed. With each goes how long a time its plots over time
// were of and which of those went together when it was left (`inLayout`: `session.span`,
// `synced`), which comes back with it. Going there is a step of what Ctrl+Z takes back,
// as any other change.
const LAYOUTS = { list: [], at: -1, most: 100 };
// (Of all the tabs, and not which of them shows: to show another tab is no step of this.)
// (And which transfer functions are in which plots, shown or hidden for now there, `has`:
// to carry one onto a plot, take it out or hide it is a step of this too.)
const layoutNow = () =>
  JSON.stringify({
    titles: prefs.titles,
    placed: prefs.placed || {},
    tabs: tabsKept(),
    has: {
      plots: session.plots,
      hid: session.hid || {},
      shown: session.shown,
      loci: session.loci,
      wires: session.wires,
      time: session.time,
    },
  });
const inLayout = () =>
  JSON.stringify({
    synced: session.synced || [],
    span: session.span || {},
  });
function keepLayout() {
  const L = LAYOUTS,
    key = layoutNow(),
    had = L.list[L.at];
  if (had && had.key === key) {
    had.rest = inLayout();
    had.kinds = [prefs.kind, prefs.bodeKind];
  } else {
    L.list.length = L.at + 1;
    L.list.push({ key, rest: inLayout(), kinds: [prefs.kind, prefs.bodeKind] });
    if (L.list.length > L.most) L.list.shift();
    L.at = L.list.length - 1;
  }
  showLayoutSteps();
}
function showLayoutSteps() {
  const back = $("layout-back"),
    on = $("layout-on");
  if (!back || !on) return;
  back.disabled = LAYOUTS.at <= 0;
  on.disabled = LAYOUTS.at >= LAYOUTS.list.length - 1;
}
function layoutTravel(by) {
  keep();
  const L = LAYOUTS,
    to = L.at + by;
  if (to < 0 || to >= L.list.length) return;
  let key, rest, s;
  try {
    key = JSON.parse(L.list[to].key);
    rest = JSON.parse(L.list[to].rest);
    s = JSON.parse(stateNow());
  } catch (e) {
    return;
  }
  if (!Array.isArray(key.tabs) || !key.tabs.length) return;
  // (The tab that shows then: the first whose layout is another than now, else the one that shows.)
  const now = tabsKept(),
    other = key.tabs.findIndex(
      (o, i) => !now[i] || JSON.stringify(now[i].split) !== JSON.stringify(o.split),
    );
  const tab = clamp(other >= 0 ? other : prefs.tab, 0, key.tabs.length - 1),
    [kind, bodeKind] = L.list[to].kinds || [prefs.kind, prefs.bodeKind];
  Object.assign(s.prefs, {
    tabs: key.tabs,
    tab,
    split: key.tabs[tab].split,
    titles: key.titles,
    placed: key.placed,
    kind,
    bodeKind,
  });
  L.at = to;
  Object.assign(s.session, rest, key.has || {});
  HISTORY.restoring = false;
  restore(s);
  showLayoutSteps();
}
// (The user does something: from here on, a change is theirs.)
for (const type of ["pointerdown", "wheel", "keydown"]) {
  window.addEventListener(
    type,
    (e) => {
      if (
        !HISTORY.restoring ||
        (type === "keydown" &&
          (e.ctrlKey || e.metaKey || ["Control", "Shift", "Meta", "Alt"].includes(e.key)))
      )
        return;
      keep();
      HISTORY.restoring = false;
    },
    true,
  );
}
function travel(by) {
  const H = HISTORY;
  // (A change that has not come to rest yet is a step too.)
  if (!H.restoring) keep();
  else clearTimeout(H.timer);
  const to = H.at + by;
  if (to < 0 || to >= H.list.length) return;
  H.at = to;
  H.restoring = true;
  let s;
  try {
    s = JSON.parse(H.list[to]);
  } catch (e) {
    return;
  }
  restore(s);
}
// The page as a state of `stateNow` has it.
function restore(s) {
  // (Not what Julia's saved layout was last opened for: that is not taken back.)
  const layoutSeen = prefs.layoutSeen,
    splitsSeen = prefs.splitsSeen;
  Object.assign(prefs, s.prefs, { layoutSeen, splitsSeen });
  placing++;
  const derivedWas = JSON.stringify([session.derived || {}, session.vars || {}]),
    paramsWas = JSON.stringify(session.params || {});
  session = Object.assign(s.session, { run: session.run, views: {} });
  if (!session.params || typeof session.params !== "object") session.params = {};
  if (!session.looks || typeof session.looks !== "object") session.looks = {};
  if (!session.derived || typeof session.derived !== "object") session.derived = {};
  if (!session.vars || typeof session.vars !== "object") session.vars = {};
  // (Other derived transfer functions, or variables: those are made again.)
  if (JSON.stringify([session.derived, session.vars]) !== derivedWas) {
    systems = readSystems(lastDoc);
    askWorker();
    version++;
    focused = (focused && systems.find((o) => o.label === focused.label)) || null;
    for (const sys of systems) lookOf(sys);
    makeLines();
  } else if (JSON.stringify(session.params) !== paramsWas) {
    // (Other values of the parameters: those that depend on them have other numbers.)
    clearTimeout(PARAMS.timer);
    PARAMS.moving = false;
    reparam();
  }
  showParams();
  tip.hide();
  ui.closeMenu();
  // (Only what is another is told: no curve is made or worked out again that is as it
  // was, nor a response that was followed through time.)
  for (const sys of systems) {
    const was = `${sys.color}|${sys.style}|${sys.width}`;
    lookOf(sys);
    if (was !== `${sys.color}|${sys.style}|${sys.width}`) {
      const entry = [...$("systems").children].find((o) => o.system === sys);
      if (entry && entry.querySelector(".key line")) keyLine(entry.querySelector(".key line"), sys);
      relook(sys);
    }
  }
  lit = null;
  litBy = null;
  litTrace = null;
  if (focused && !isShown(focused)) focused = null;
  if (focused) {
    lit = focused;
    litBy = "focus";
  }
  if (!session.loci || typeof session.loci !== "object") session.loci = {};
  showSplit();
  for (const g of groups) if (g.showTitle) g.showTitle();
  ui.press("tool", "tool", prefs.tool);
  for (const g of groups) for (const p of g.panes) p.setTool(prefs.tool);
  ui.press("sync", "sync", String(prefs.sync));
  ui.press("highlight", "highlight", String(prefs.highlight));
  for (const show of optionShown) show();
  showList();
  for (const nic of ofType("nic")) nic.turns = null;
  for (const g of groups) {
    const v = s.views[g.name];
    if (Array.isArray(v) && v.length === g.panes.length) {
      g.panes.forEach((p, i) => p.set(v[i][0], v[i][1], v[i][2], v[i][3]));
      g.auto = false;
    } else {
      if (!g.auto) g.fittedOf = null;
      g.auto = true;
      if (laidOut(g)) g.fit();
    }
  }
  for (const g of groups) showSettings(g);
  savePrefs();
  saveSession();
  invalidate();
}

function setTool(tool) {
  prefs.tool = tool;
  ui.press("tool", "tool", tool);
  for (const g of groups) for (const p of g.panes) p.setTool(tool);
  savePrefs();
}

function setStatus(text, more = "") {
  $("status").textContent = text;
  $("status").dataset.tip = more;
}

// ---- What Julia sent ------------------------------------------------------------------

let tag = null; // of what the server sent last (its ETag)
let asking = false;

// Ask the server for what Julia wrote, and show it if it is not what shows already.
async function poll() {
  if (asking) return;
  asking = true;
  try {
    const res = await fetch("api/plots", {
      cache: "no-store",
      headers: tag ? { "If-None-Match": tag } : {},
    });
    if (res.status === 304) return;
    if (!res.ok) throw new Error(res.statusText);
    const next = res.headers.get("ETag");
    let doc = null;
    try {
      doc = await res.json();
    } catch (e) {} // (half a file: never, see write_state in Julia)
    tag = next;
    // (With transfer functions to work out: the plots say so first.)
    // (A saved layout that Julia asks for: the layouts as they are saved now.)
    if (
      doc &&
      doc.layout &&
      typeof doc.layout.id === "string" &&
      doc.layout.id !== prefs.layoutSeen
    )
      await loadLayouts();
    if (doc && Array.isArray(doc.systems) && doc.systems.length) {
      loadingAll();
      await shownNext();
    }
    show(doc);
  } catch (e) {
    setStatus("Could not ask for the transfer functions.", String(e.message || e));
  } finally {
    asking = false;
  }
}

let lastDoc = null;
function show(doc) {
  lastDoc = doc;
  // (Another run of Julia has none of the page's derived ones.)
  // (Nor the values that the page gave its parameters: it starts from what Julia sent.)
  if ((doc && typeof doc.run === "string" ? doc.run : "") !== session.run) {
    session.derived = {};
    session.vars = {};
    session.params = {};
  }
  layoutSaid(doc);
  declare(doc);
  readParams(doc);
  // (A value that was set over another than Julia sends now is no longer set.)
  for (const [name, own] of Object.entries(session.params)) {
    const p = PARAMS.by.get(name);
    if (!p || !own || own.sent !== p.sent || paramNow(p) === p.sent) delete session.params[name];
  }
  clearTimeout(PARAMS.timer);
  PARAMS.moving = false;
  PARAMS.unsaid.clear();
  systems = readSystems(doc);
  askWorker();
  version++;
  lit = null;
  litBy = null;
  litTrace = null;
  // (The one held in view, if it is still there.)
  focused = (focused && systems.find((s) => s.label === focused.label)) || null;
  if (focused) {
    lit = focused;
    litBy = "focus";
  }
  const run = doc && typeof doc.run === "string" ? doc.run : "";
  if (run !== session.run) {
    // Another run of Julia: its own transfer functions, all of them in view.
    // (How long a time each plot over time is of, and which go together, stay: those are
    // of the plots, which are the page's, unless Julia says them, `declareSpans`.)
    // (A time that the view was taken to, by the wheel or the Zoom tool, is kept as the
    // time that is set.)
    for (const g of groups)
      if (
        g.time &&
        !g.auto &&
        laidOut(g) &&
        g.panes[0].xr.end > 0 &&
        Math.abs(g.panes[0].xr.start) < 1e-6 * g.panes[0].xr.end
      )
        session.span[g.name] = +g.panes[0].xr.end.toPrecision(6);
    session = {
      run,
      shown: {},
      views: {},
      time: {},
      wires: {},
      span: session.span || {},
      synced: session.synced || [],
      plots: {},
      loci: {},
      margins: {},
      looks: {},
      derived: {},
      vars: {},
      params: {},
      settings: session.settings,
    };
    for (const g of groups) g.auto = true;
    // (And nothing to go back to.)
    HISTORY.list.length = 0;
    HISTORY.at = -1;
    HISTORY.restoring = false;
  }
  declareSync();
  declareSpans();
  paramLinesSaid();
  for (const sys of systems) lookOf(sys);
  const sent = doc && Array.isArray(doc.systems) ? doc.systems.length : 0;
  const source = doc && typeof doc.source === "string" ? doc.source : "";
  // (What they are from: the list says how many. Only those that could not be read are counted.)
  const lost = systems.lost;
  setStatus(
    [
      source ? source.split("/").pop() : "",
      lost > 0
        ? `${lost} ${lost === 1 ? "transfer function" : "transfer functions"} could not be read`
        : "",
    ]
      .filter(Boolean)
      .join(" · "),
    source,
  );
  showEmpty(systems.length === 0);
  makeLines();
  // (One that stayed, in another of the page's colours: its lines are told.)
  for (const sys of systems)
    if (sys.again) {
      sys.again = false;
      relook(sys);
    }
  showList();
  showParams();
  for (const g of groups) if (g.auto && laidOut(g)) g.fit();
  saveSession();
  invalidate();
}

// Nothing was sent yet: a modal dialog says what to do, the page behind it blurred and not in
// use (nothing to click or drag, and its keys wait for ui.asking()) until Julia sends something.
// Esc does not close it, and if the browser closes it anyway, it opens again.
function showEmpty(on) {
  const box = $("empty");
  if (!box.dataset.ready) {
    box.dataset.ready = "1";
    box.addEventListener("cancel", (e) => e.preventDefault());
    box.addEventListener("close", () => {
      if (systems.length === 0) showEmpty(true);
    });
  }
  if (on && !box.open) box.showModal();
  else if (!on && box.open) box.close();
}

(async function start() {
  ui.tabIcon();
  // (The panel is as wide as it was made, remembered with the options.)
  sidePanel = ui.sideWidth(prefs.side, (w) => {
    prefs.side = w;
    savePrefs();
  });
  ui.wheelAcross($("margins").parentElement);
  ui.wheelAcross($("bandwidth").parentElement);
  fitSide();
  showSplit();
  ui.press("sync", "sync", String(prefs.sync));
  ui.press("highlight", "highlight", String(prefs.highlight));
  ui.press("tool", "tool", prefs.tool);
  try {
    await makePlots();
  } catch (e) {
    setStatus("Error: the plots could not be made.", String((e && e.stack) || e));
    return;
  }
  for (const plot of plotsOf(prefs.split)) anotherPlot(plot);
  // The views that a reload left (for the frequencies' unit of then).
  for (const g of groups) {
    const v = session.views[g.name];
    if (
      !Array.isArray(v) ||
      v.length !== g.panes.length ||
      !v.every(
        (r) =>
          Array.isArray(r) &&
          r.length === 4 &&
          r.every(Number.isFinite) &&
          r[0] < r[1] &&
          r[2] < r[3],
      )
    )
      continue;
    const freq = g.type === "bode" || g.type === "sens";
    const by =
      freq && typeof session.hz === "boolean" && session.hz !== prefs.hz
        ? prefs.hz
          ? 1 / TAU
          : TAU
        : 1;
    if (freq && !(v[0][0] > 0)) continue;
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
  $("highlight").onclick = () => setOption("highlight", !prefs.highlight);
  // (Each button with the icon of what it shows, before its name.)
  const LAYOUT_ICONS = {
    default: PLOTS_ICON,
    custom: CUSTOM_ICON,
    nyq: PLOT_ICONS.nyq,
    nic: PLOT_ICONS.nic,
    rl: PLOT_ICONS.rl,
  };
  // (And before the name of the box that goes back and forward among the layouts.)
  {
    const name = document.querySelector(".steps .name");
    if (name && !name.querySelector("svg"))
      name.insertAdjacentHTML("afterbegin", lineIcon(CUSTOM_ICON));
  }
  for (const b of $("layout").querySelectorAll("button")) {
    const name = b.dataset.layout;
    if (LAYOUT_ICONS[name]) b.innerHTML = lineIcon(LAYOUT_ICONS[name]) + b.dataset.label;
    b.onclick = () => setLayout(name);
    if (name === "bode") carry(b, () => prefs.bodeKind, null, true);
    else if (name === "time") carry(b, () => prefs.kind, null, true);
    else if (PLOTS.includes(name)) carry(b, name, null, true);
  }
  for (const g of groups) equip(g);
  equipping = true;
  // (While the panel's bar is dragged, the plots keep their size, which BokehJS would lay
  // out and paint again with every frame, each figure: they are laid out again when the bar
  // rests, `SIDE_REST` ms without another width, and when it is let go.)
  let splitLater = 0;
  const splitNow = () => {
    clearTimeout(splitLater);
    splitLater = 0;
    showSplit();
  };
  new ResizeObserver(() => {
    if (!document.body.classList.contains("side-held")) return splitNow();
    clearTimeout(splitLater);
    splitLater = setTimeout(splitNow, SIDE_REST);
  }).observe($("work"));
  window.addEventListener("pointerup", () => splitLater && splitNow());
  // (The two lists: only their arrows, after the button, which has the icon of the one chosen.)
  const bodeList = ui.dropdown($("bode-kind"), {
    label: "Which Bode plot",
    tip: "Bode plot or sensitivity",
    face: () => ({ html: "" }),
    items: () =>
      [
        ["bode", "Bode Plot"],
        ["sens", "Sensitivity"],
      ].map(([kind, label]) => ({
        label,
        icon: PLOT_ICONS[kind],
        selected: kind === prefs.bodeKind,
        run: () => setKind(kind, "bodeKind"),
        tip: "Click to choose. Drag onto a plot to add it there",
        made: (li) => carry(li, kind, () => bodeList.open(false), true),
      })),
  });
  kindList = ui.dropdown($("time-kind"), {
    label: "Which time response",
    tip: "Impulse, step or ramp",
    face: () => ({ html: "" }),
    items: () =>
      [
        ["imp", "Impulse"],
        ["step", "Unit Step"],
        ["ramp", "Unit Ramp"],
      ].map(([kind, label]) => ({
        label,
        icon: INPUT_ICONS[kind],
        selected: kind === prefs.kind,
        run: () => setKind(kind),
        // (Each of them can be dragged onto a plot from here, to show beside that one.)
        tip: "Click to choose. Drag onto a plot to add it there",
        made: (li) => carry(li, kind, () => kindList.open(false), true),
      })),
  });
  for (const g of groups) gearMore(g);
  ui.arrows($("cards"));
  $("tab-new").innerHTML = lineIcon(PLUS_ICON, 14);
  $("tab-new").onclick = newTab;
  ui.glide($("tab-strip"), true);
  ui.dropdown($("tab-list"), {
    label: "All the tabs",
    tip: "All the tabs: choose one, or type to find it",
    bare: true,
    floats: true,
    most: 12,
    search: "Find a tab",
    face: () => ({ html: lineIcon(MENU_ICON) }),
    items: () =>
      tabsKept().map((o, i) => ({
        label: o.name,
        selected: i === prefs.tab,
        run: () => setTab(i),
      })),
  });
  showSplit();
  ui.dropdown($("custom-list"), {
    label: "Saved layouts",
    tip: "Saved layouts",
    items: customItems,
  });
  loadLayouts();
  for (const b of $("tool").querySelectorAll("button")) b.onclick = () => setTool(b.dataset.tool);
  $("fit").onclick = fitAll;
  $("layout-back").onclick = () => layoutTravel(-1);
  $("layout-on").onclick = () => layoutTravel(1);
  showLayoutSteps();
  $("code").onclick = copyCode;
  $("show-all").onclick = () => setShown(() => true);
  $("hide-all").onclick = () => setShown(() => false);
  $("params-sent").onclick = paramsAsSent;
  $("params-sent").innerHTML = lineIcon(BACK_ICON, 14);
  document.addEventListener("keydown", (e) => {
    // (Back and forward through what was set: not in a text that is typed, which has its own.)
    if (
      (e.ctrlKey || e.metaKey) &&
      !e.altKey &&
      !ui.asking() &&
      !e.target.matches('input:not([type="range"]), textarea') &&
      !e.target.isContentEditable
    ) {
      const k = e.key.toLowerCase(),
        by = k === "z" ? (e.shiftKey ? 1 : -1) : k === "y" ? 1 : 0;
      if (by) {
        e.preventDefault();
        travel(by);
        return;
      }
    }
    // (The tab to the left or to the right of the one that shows: not past the first or the last.)
    // (Ctrl+T: another tab. A browser gives that key to a page only in a window of its own,
    // an app window or the whole screen: in a tab of the browser it opens one of those.)
    if (
      (e.ctrlKey || e.metaKey) &&
      !e.altKey &&
      !e.shiftKey &&
      (e.key === "t" || e.key === "T") &&
      !ui.asking()
    ) {
      e.preventDefault();
      newTab();
      return;
    }
    if (
      (e.ctrlKey || e.metaKey) &&
      !e.altKey &&
      !e.shiftKey &&
      (e.key === "ArrowLeft" || e.key === "ArrowRight") &&
      !ui.asking() &&
      !e.target.matches("input, textarea, select") &&
      !e.target.isContentEditable
    ) {
      e.preventDefault();
      setTab(prefs.tab + (e.key === "ArrowLeft" ? -1 : 1));
      return;
    }
    // (Back and forward among the layouts.)
    if (
      e.altKey &&
      !e.ctrlKey &&
      !e.metaKey &&
      !e.shiftKey &&
      (e.key === "ArrowLeft" || e.key === "ArrowRight") &&
      !ui.asking() &&
      !e.target.matches('input:not([type="range"]), textarea') &&
      !e.target.isContentEditable
    ) {
      e.preventDefault();
      layoutTravel(e.key === "ArrowLeft" ? -1 : 1);
      return;
    }
    if (
      e.ctrlKey ||
      e.metaKey ||
      e.altKey ||
      ui.asking() ||
      e.target.matches("input, textarea, select") ||
      e.target.isContentEditable
    )
      return;
    const key = e.key.length === 1 ? e.key.toLowerCase() : e.key;
    if (key === "Escape") {
      setTool("pan");
      if (focused) setFocus(null);
    } else if (key === "f") fitAll();
    else if (key === "p") setTool("pan");
    else if (key === "z") setTool("zoom");
    else if (key === "s") copyCode();
    else if (key === "a") setShown(() => true);
    else if (key === "h") setShown(() => false);
    else if (key === "y") setOption("sync", !prefs.sync);
    else if (key === "l") setOption("highlight", !prefs.highlight);
    else if ("123456".includes(key))
      setLayout(["default", "bode", "nyq", "nic", "rl", "time"][Number(key) - 1]);
    else return;
    e.preventDefault();
  });

  // The page asks for what Julia sent about once a second, while its tab shows, with or
  // without the keyboard: Julia is run from another window, with this page beside it.
  ui.whileInUse(poll, 1000, { unfocused: true });
  setTimeout(loadMath, 300);
  watchTallest();
})();
