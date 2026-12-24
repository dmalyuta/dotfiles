// The Web Worker of gui control_plots: works out what the page's tables say of a transfer
// function (its margins, whether its closed loop is stable, the peaks of S and T, its
// bandwidth: `summaryOf` of numerics.js), off the thread that the page and the mouse are on.
// The page sends { id, raw } (what the transfer function was made of) and gets
// { id, out } back, or { id, failed } with why.
// And, while a slider is moved, the points of a time response of a closed loop with a delay
// (`askSim` of app.js): { id, sim, made, pick, tau, kind, t0, t1, n } (`made` what makeSim
// was given, `sim` a number for that run, which is kept for the next question of it), and
// { id, t, y, why } back, as timePoints gives them.
"use strict";
importScripts("numerics.js");
const SIMS = new Map();
self.onmessage = (e) => {
  const { id, raw, sim } = e.data || {};
  try {
    if (sim) {
      const { made, pick, tau, kind, t0, t1, n } = e.data;
      if (!SIMS.has(sim)) {
        // (In fewer steps than the page's own, which is exact: this one shows only while a
        // slider moves, a third of the work for a third of a pixel.)
        SIMS.set(sim, makeSim(made.G, made.K, made.tau, made.input, SIM_ROUGH));
        // (The runs of the numbers before: not asked of again.)
        for (const old of SIMS.keys()) if (SIMS.size > 8) SIMS.delete(old);
      }
      const pts = timePoints({ sim: SIMS.get(sim), pick, tau }, kind, t0, t1, n);
      self.postMessage({ id, t: pts.t, y: pts.y, why: pts.why }, [pts.t.buffer, pts.y.buffer]);
      return;
    }
    const sys = systemOf(raw);
    if (!sys) throw new Error("not a transfer function");
    self.postMessage({ id, out: summaryOf(sys) });
  } catch (err) {
    self.postMessage({ id, failed: String((err && err.message) || err) });
  }
};
