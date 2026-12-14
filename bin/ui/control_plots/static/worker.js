// The Web Worker of gui control_plots: works out what the page's tables say of a transfer
// function (its margins, whether its closed loop is stable, the peaks of S and T, its
// bandwidth: `summaryOf` of numerics.js), off the thread that the page and the mouse are on.
// The page sends { id, raw } (what the transfer function was made of) and gets
// { id, out } back, or { id, failed } with why.
"use strict";
importScripts("numerics.js");
self.onmessage = (e) => {
  const { id, raw } = e.data || {};
  try {
    const sys = systemOf(raw);
    if (!sys) throw new Error("not a transfer function");
    self.postMessage({ id, out: summaryOf(sys) });
  } catch (err) {
    self.postMessage({ id, failed: String((err && err.message) || err) });
  }
};
