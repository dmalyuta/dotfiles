// The numbers of gui control_plots: what a transfer function is at a frequency, the points of
// its curves for a view, its margins, its closed loop and whether that is stable, its time
// responses, its root locus, and the transfer functions that are made of others.
//
// Nothing here knows of the page: no document, no options, no list of what shows. So the
// same file is loaded twice: by the page before app.js (which asks it for what a frame
// needs, as the points of a curve for the view that shows), and by worker.js, a Web Worker
// that works out what takes long and is not needed for a frame (margins, stability, peaks,
// bandwidth), off the thread that the mouse is on.
"use strict";
const TAU = 2 * Math.PI,
  DB = 20 / Math.LN10,
  DEG = 180 / Math.PI;
const clamp = (v, lo, hi) => Math.min(Math.max(v, lo), hi);
// A system answers `at(w)`: the natural logarithm of its gain and its phase in rad at the
// frequency w (rad/s), in LM and PH. The phase is not wrapped: it is a continuous function
// of w.
let LM = 0,
  PH = 0;

// The angle of a factor (jw - r), with dx = -Re r and dy = w - Im r, continuous in w: from
// -90° to 90° for a root in the left half plane, from 270° down to 90° for one in the right.
const angle = (dx, dy) => (dx >= 0 ? Math.atan2(dy, dx) : Math.PI - Math.atan2(dy, -dx));

// (`bare`: only what its curves need, as for the sensitivities: no root locus nor time response.)
function zpkSystem(s, bare) {
  const roots = (v) =>
    Array.isArray(v)
      ? v.filter((r) => Array.isArray(r) && Number.isFinite(r[0]) && Number.isFinite(r[1]))
      : [];
  const z = roots(s.zeros),
    p = roots(s.poles),
    k = Number(s.gain);
  const tau = Number.isFinite(s.delay) && s.delay > 0 ? s.delay : 0;
  if (!Number.isFinite(k)) return null;
  const n = z.length + p.length,
    re = new Float64Array(n),
    im = new Float64Array(n),
    sg = new Float64Array(n);
  z.concat(p).forEach((r, i) => {
    re[i] = r[0];
    im[i] = r[1];
    sg[i] = i < z.length ? 1 : -1;
  });
  // Where the phase starts: each root at the origin turns it by 90°, and what the rest
  // comes to at w = 0 is taken into -180° to 180° (a negative gain is 180°, a pole in the
  // right half plane -180°).
  let rest = k < 0 ? Math.PI : 0;
  const own = [],
    crit = [];
  let unbounded = z.length > p.length;
  for (let i = 0; i < n; i++) {
    const size = Math.hypot(re[i], im[i]);
    if (size > 0) {
      rest += sg[i] * angle(-re[i], -im[i]);
      own.push(size);
    }
    // a pole on the imaginary axis
    if (sg[i] < 0 && Math.abs(re[i]) <= 1e-9 * size) unbounded = true;
    // (Where this root's peak or notch is, and the frequencies around it that show its width.)
    if (im[i] > 0)
      for (const d of [0, 1, -1, 3, -3, 10, -10]) {
        const w = im[i] + d * Math.abs(re[i]);
        if (w > 0) crit.push(w);
      }
  }
  const f = rest / TAU;
  const turns = Math.abs(Math.abs(f - Math.trunc(f)) - 0.5) < 1e-9 ? Math.trunc(f) : Math.round(f);
  const base = (k < 0 ? Math.PI : 0) - TAU * turns,
    lk = Math.log(Math.abs(k));
  if (tau) own.push(1 / tau);
  // A pair of roots a ± jb as one: its two factors are (dx² + (b − w)(b + w)) + j 2 dx w
  // together, dx = −a, of which one logarithm and one angle say what two of each do (for
  // w > 0 that angle is the sum of the two, each continuous in w: 0° to 180° of a pair in
  // the left half plane, 360° down to 180° of one in the right). Half the work of `at`,
  // which every curve is made with. The roots that are no such pair, exactly: `one`.
  const one = [],
    pdx = [],
    pb = [],
    psg = [],
    used = new Uint8Array(n);
  for (let i = 0; i < n; i++) {
    if (used[i] || !(im[i] > 0)) continue;
    for (let j = 0; j < n; j++)
      if (!used[j] && j !== i && sg[j] === sg[i] && re[j] === re[i] && im[j] === -im[i]) {
        used[i] = used[j] = 1;
        pdx.push(-re[i]);
        pb.push(im[i]);
        psg.push(sg[i]);
        break;
      }
  }
  for (let i = 0; i < n; i++) if (!used[i]) one.push(i);
  const ones = one.length,
    pairs = pdx.length;
  return {
    at(w) {
      let lm = lk,
        ph = base - w * tau;
      for (let o = 0; o < ones; o++) {
        const i = one[o],
          dx = -re[i],
          dy = w - im[i],
          q = dx * dx + dy * dy;
        // (Of a frequency so far out that its square is not a number: by hypot, slower.)
        lm += sg[i] * (q > 1e-290 && q < 1e290 ? 0.5 * Math.log(q) : Math.log(Math.hypot(dx, dy)));
        ph += sg[i] * angle(dx, dy);
      }
      for (let o = 0; o < pairs; o++) {
        const dx = pdx[o],
          b = pb[o],
          x = dx * dx + (b - w) * (b + w),
          y = 2 * dx * w,
          q = x * x + y * y;
        if (w > 0 && q > 1e-290 && q < 1e290) {
          lm += psg[o] * 0.5 * Math.log(q);
          // (`y + 0`: of a pair on the axis whose real part is −0, not the angle −180°.)
          ph += psg[o] * (dx >= 0 ? Math.atan2(y + 0, x) : TAU - Math.atan2(-y, x));
          continue;
        }
        // (Else each of the two by itself, as the others.)
        for (const s of [1, -1]) {
          const dy = w - s * b,
            r = dx * dx + dy * dy;
          lm +=
            psg[o] * (r > 1e-290 && r < 1e290 ? 0.5 * Math.log(r) : Math.log(Math.hypot(dx, dy)));
          ph += psg[o] * angle(dx, dy);
        }
      }
      LM = lm;
      PH = ph;
    },
    own,
    crit,
    unbounded,
    // (With a delay: the branches from the poles, and of the endless ones that the delay
    // adds, those by the view: `makeDelayLocus`.)
    locus: bare ? null : tau ? makeDelayLocus(z, p, k, tau) : makeLocus(z, p, k),
    time: bare ? null : makeTime(z, p, k, tau),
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
  if (
    !ok(s.w) ||
    !ok(s.mag) ||
    !ok(s.phase) ||
    s.w.length !== s.mag.length ||
    s.w.length !== s.phase.length
  )
    return null;
  const n = s.w.length,
    lw = new Float64Array(n),
    lm = new Float64Array(n),
    ph = Float64Array.from(s.phase);
  for (let i = 0; i < n; i++) {
    if (!(s.w[i] > 0) || (i && s.w[i] <= s.w[i - 1]) || !(s.mag[i] >= 0)) return null;
    lw[i] = Math.log(s.w[i]);
    lm[i] = Math.log(s.mag[i]);
  }
  const crit = [];
  for (let i = 1; i < n - 1 && crit.length < 400; i++)
    if ((lm[i] - lm[i - 1]) * (lm[i + 1] - lm[i]) < 0) crit.push(s.w[i]);
  const k = Math.min(10, n - 1);
  const slope = (a, b) => (lm[b] - lm[a]) / (lw[b] - lw[a]);
  // (A jump: two samples next to nothing apart with the phase a radian and more apart, as
  // `settled` leaves them where the gain goes through 0 and the phase turns by π at once.
  // The curve on either side of it is not bent towards the other side.)
  const jump = (a) =>
    lw[a + 1] - lw[a] <= 1.5 * SAMPLES_GAP && Math.abs(ph[a + 1] - ph[a]) > 1 && n > 2;
  const slopes = (y) => {
    const d = new Float64Array(n);
    for (let i = 0; i < n; i++) {
      let a = Math.max(i - 1, 0),
        b = Math.min(i + 1, n - 1);
      if (a < i && b > i) {
        if (jump(a) && !jump(i)) a = i;
        else if (jump(i) && !jump(a)) b = i;
      }
      if (a === i || b === i) {
        d[i] = (y[b] - y[a]) / (lw[b] - lw[a]);
        continue;
      }
      const h0 = lw[i] - lw[a],
        h1 = lw[b] - lw[i];
      d[i] = (((y[i] - y[a]) / h0) * h1 + ((y[b] - y[i]) / h1) * h0) / (h0 + h1);
    }
    return d;
  };
  const dlm = slopes(lm),
    dph = slopes(ph);
  const between = (y, d, a, b, t, h) => {
    const t2 = t * t,
      t3 = t2 * t;
    return (
      (2 * t3 - 3 * t2 + 1) * y[a] +
      (t3 - 2 * t2 + t) * h * d[a] +
      (-2 * t3 + 3 * t2) * y[b] +
      (t3 - t2) * h * d[b]
    );
  };
  // (The system's own frequencies, which Julia says: the samples go well beyond them.)
  const own =
    Array.isArray(s.span) &&
    s.span.length === 2 &&
    s.span.every((w) => Number.isFinite(w) && w >= s.w[0] && w <= s.w[n - 1]) &&
    s.span[0] <= s.span[1]
      ? s.span
      : [s.w[0], s.w[n - 1]];
  return {
    // (Beyond the samples there is nothing to say: the curve ends.)
    at(w) {
      const u = Math.log(w);
      if (!(u >= lw[0] && u <= lw[n - 1])) {
        LM = NaN;
        PH = NaN;
        return;
      }
      let a = 0,
        b = n - 1;
      while (b - a > 1) {
        const m = (a + b) >> 1;
        if (lw[m] <= u) a = m;
        else b = m;
      }
      const h = lw[b] - lw[a],
        t = (u - lw[a]) / h;
      LM = between(lm, dlm, a, b, t, h);
      PH = between(ph, dph, a, b, t, h);
    },
    own: own.slice(),
    crit,
    unbounded: slope(0, k) < -0.5 || slope(n - 1 - k, n - 1) > 0.5,
    reach: [own[0] / s.w[0], s.w[n - 1] / own[1]],
    sampled: true,
    // (The frequencies that the samples are of; and whether they end before they should,
    // because there would have been too many of them: `settled`.)
    range: [s.w[0], s.w[n - 1]],
    cut: !!s.cut,
  };
}

// The frequencies of a system that are of interest (`span`), and those where a curve of it
// has a peak or a notch (`crit`), as the curves use them.
function finish(sys) {
  const own = sys.own.filter((w) => Number.isFinite(w) && w > 0);
  sys.span = own.length ? [Math.min(...own), Math.max(...own)] : [1, 1];
  sys.crit = Float64Array.from(sys.crit.filter((w) => Number.isFinite(w) && w > 0)).sort();
  return sys;
}

// One that the page makes of the others (`control_plots_derived` in Julia, or the list's
// "Derived transfer functions"): an expression of their labels with +, −, * and / (numbers
// and brackets too), or a loop closed around two such, direct / (1 + direct * loop). What
// says so is its `derived`: { label, description, closed, expr, direct, loop }.
// A value on the way is { R, f, span, crit, lag }: `f(w)` what it is at a frequency, [re,
// im], and `R` it as zeros, poles, gain and delay where it is a rational function with a
// delay (the sum of two with different delays is not, nor a closed loop with a delay: those
// are samples in the end, as S and T are). `lag` is the longest delay in it, which says how
// fast it can turn with the frequency: how fine its samples have to be.
function parseDerived(text, labels) {
  const src = String(text),
    toks = [],
    names = [...labels].sort((a, b) => b.length - a.length);
  for (let i = 0; i < src.length;) {
    const c = src[i];
    if (/\s/.test(c)) {
      i++;
      continue;
    }
    const name = names.find((l) => src.startsWith(l, i));
    if (name) {
      toks.push({ t: "name", v: name });
      i += name.length;
      continue;
    }
    if ("+-*/()−·×".includes(c)) {
      toks.push({ t: c === "−" ? "-" : c === "·" || c === "×" ? "*" : c });
      i++;
      continue;
    }
    const m = /^(\d+\.?\d*|\.\d+)(e[+-]?\d+)?/i.exec(src.slice(i));
    if (m) {
      toks.push({ t: "num", v: Number(m[0]) });
      i += m[0].length;
      continue;
    }
    throw new Error(`“${/^[^\s+\-*/()−·×]+/.exec(src.slice(i))[0]}” is not a transfer function`);
  }
  if (!toks.length) throw new Error("Nothing is written");
  let at = 0;
  const peek = () => (at < toks.length ? toks[at].t : "");
  const atom = () => {
    const k = toks[at++];
    if (!k) throw new Error("It ends where a transfer function should be");
    if (k.t === "name" || k.t === "num") return k;
    if (k.t === "-") return { t: "neg", a: atom() };
    if (k.t === "(") {
      const v = sum();
      if (peek() !== ")") throw new Error("A bracket is not closed");
      at++;
      return v;
    }
    throw new Error(`“${k.t}” is where a transfer function should be`);
  };
  const term = () => {
    let v = atom();
    while (peek() === "*" || peek() === "/") {
      const t = toks[at++].t;
      v = { t, a: v, b: atom() };
    }
    return v;
  };
  const sum = () => {
    let v = term();
    while (peek() === "+" || peek() === "-") {
      const t = toks[at++].t;
      v = { t, a: v, b: term() };
    }
    return v;
  };
  const tree = sum();
  if (at < toks.length)
    throw new Error(
      peek() === ")"
        ? "A bracket is closed that was not opened"
        : "Two transfer functions need +, −, * or / between them",
    );
  return tree;
}
// The labels that an expression names.
function namedIn(text, labels) {
  const out = new Set(),
    walk = (n) => {
      if (n.t === "name") out.add(n.v);
      else {
        if (n.a) walk(n.a);
        if (n.b) walk(n.b);
      }
    };
  try {
    walk(parseDerived(text, labels));
  } catch (e) {}
  return out;
}
// Zeros and poles that are the same taken out of both. (First those that are the same, then
// those that are nearly: so a zero that is nearly a pole is not taken for one that is that
// pole, which would leave the two that are the same in the place of it.
// The same: to 1e−11 of how far they are from 0, which is as well as roots are known that
// were worked out from coefficients (a controller made in Julia to cancel a pole of the
// plant has its zero there to that), and far less than anything is set to by hand. In
// either half plane: a pole in the right one that a zero cancels so is not there.
// Nearly the same: as near as 1e−7 of how far they are from the imaginary axis, since that
// far from each other they change the response at a frequency beside them by 1e−7 of it. By
// 1e−7 of how far they are from 0, a zero taken out with a pole of next to no damping
// changed the response by a thousand times that, and a closed loop of order 20 written as
// L / (1 + L) was right to five digits only. And only in the left half plane: a pole in the
// right one that a zero all but cancels is still there, and what comes of it grows.
// Nothing here is a number of its own, in 1/s: the unit of time changes none of it.)
function cancelRoots(z, p) {
  z = z.slice();
  p = p.slice();
  for (const nearly of [false, true])
    for (let i = z.length - 1; i >= 0; i--) {
      const [a, b] = z[i];
      if (nearly && a > 0) continue;
      const tol = nearly ? 1e-7 * Math.abs(a) : 1e-11 * Math.hypot(a, b);
      const j = p.findIndex(
        (r) => Math.hypot(r[0] - a, r[1] - b) <= tol && (r[1] === 0) === (b === 0),
      );
      if (j >= 0) {
        z.splice(i, 1);
        p.splice(j, 1);
      }
    }
  return [z, p];
}
// A + s B (s = 1 or −1) of two rational ones with the same delay, as A (1 + s B / A): the
// zeros of 1 + L are the poles of the loop closed around L, found as those are. Where the
// highest coefficients of the two take each other away (1/(s + 1) − 1/(s + 2), or 1 − T),
// or those poles are not to be had, from the polynomial itself (`sumRoots`). null where
// that is not to be had either.
function sumRational(A, B, s) {
  if (Math.abs(A.tau - B.tau) > 1e-12 * Math.max(Math.abs(A.tau), Math.abs(B.tau))) return null;
  if (A.k === 0) return { z: B.z, p: B.p, k: s * B.k, tau: B.tau };
  if (B.k === 0) return A;
  let lead = 1,
    [z, p] = cancelRoots(B.z.concat(A.p), B.p.concat(A.z));
  // (L must be proper: of the two, the other way round is.)
  if (z.length > p.length) {
    [A, B] = [B, A];
    [z, p] = [p, z];
    lead = s;
  }
  const k = (s * B.k) / A.k,
    cl = closedLoop(z, p, k) || sumRoots(z, p, k);
  if (!cl) return null;
  if (cl.lead === 0) return { z: [], p: [], k: 0, tau: 0 };
  const [zeros, poles] = cancelRoots(A.z.concat(cl.poles), A.p.concat(p));
  return { z: zeros, p: poles, k: lead * A.k * cl.lead, tau: A.tau };
}
// The roots of D + k N (D and N the polynomials with the roots p and z, no more of z than of
// p) from its coefficients, for a sum whose highest coefficients take each other away: the
// polynomial is then of a lower order than D, which the closed loop's state equations cannot
// say. { poles, lead } as closedLoop gives them: `lead` its highest coefficient that is
// left, 0 if nothing is (the sum is zero). In s over the size of the roots, so that the
// coefficients are of like sizes; one that is nothing but rounding beside what it is the
// rest of is 0 (the highest ones more readily, 1e−12 of it: a coefficient there that should
// not be is a zero far out, where nothing is, and makes the others worse). What comes of
// this is checked like every sum, against the two themselves (`settled`).
function sumRoots(z, p, k) {
  if (z.length > p.length || !Number.isFinite(k)) return null;
  let logs = 0,
    count = 0;
  for (const [a, b] of z.concat(p)) {
    const far = Math.hypot(a, b);
    if (far > 0) {
      logs += Math.log(far);
      count++;
    }
  }
  const unit = count ? Math.exp(logs / count) : 1,
    over = (roots) => roots.map(([a, b]) => [a / unit, b / unit]),
    sizes = (roots) => polynomial(roots.map(([a, b]) => [-Math.hypot(a, b), 0])),
    n = p.length,
    m = z.length,
    d = polynomial(over(p)),
    dn = polynomial(over(z)),
    ds = sizes(over(p)),
    ns = sizes(over(z)),
    kk = k * Math.pow(unit, m - n),
    c = new Array(n + 1);
  for (let j = 0; j <= n; j++) {
    const of = ds[j] + (j <= m ? Math.abs(kk) * ns[j] : 0);
    c[j] = d[j] + (j <= m ? kk * dn[j] : 0);
    if (!Number.isFinite(c[j])) return null;
    if (Math.abs(c[j]) <= 8 * (n + 1) * Number.EPSILON * of) c[j] = 0;
    c[j] = [c[j], of];
  }
  let top = n;
  while (top >= 0 && Math.abs(c[top][0]) <= 1e-12 * c[top][1]) top--;
  if (top < 0) return { poles: [], lead: 0 };
  const roots = top ? polyRoots(c.slice(0, top + 1).map((x) => x[0])) : [];
  if (!roots) return null;
  return {
    poles: roots.map(([a, b]) => [a * unit, b * unit]),
    lead: c[top][0] * Math.pow(unit, n - top),
  };
}
const DERIVE = {
  leaf(sys) {
    // (One that was made on the way to another has no `span` yet: from its own frequencies.)
    let span = sys.span;
    if (!span) {
      const own = sys.own.filter((w) => Number.isFinite(w) && w > 0);
      span = own.length ? [Math.min(...own), Math.max(...own)] : null;
    }
    // (The delay of one that is samples from elsewhere: how fast its phase turns over the
    // highest half of its frequencies.)
    let lag = sys.rational ? sys.rational.tau : sys.lag;
    if (lag === undefined && sys.range) {
      const top = sys.range[1];
      sys.at(top);
      const end = PH;
      sys.at(top / 2);
      lag = Math.max(0, (PH - end) / (top / 2)) || 0;
    }
    return {
      R: sys.rational || null,
      f: (w) => {
        sys.at(w);
        const g = Math.exp(LM);
        return [g * Math.cos(PH), g * Math.sin(PH)];
      },
      span,
      crit: Array.from(sys.crit),
      lag: lag || 0,
      // (Of samples, the delays that they were made of are not known apart: from none.)
      lags: sys.rational ? [lag, lag] : [(lag || 0) - (sys.spread ?? (lag || 0)), lag || 0],
      dom: sys.range || null,
      // (Samples as they are, to be taken as they are where nothing but a gain or a delay is
      // made of them: `scaledSamples`.)
      src: !sys.rational && sys.sampled && sys.raw ? sys : null,
    };
  },
  num(c) {
    return {
      R: { z: [], p: [], k: c, tau: 0 },
      f: () => [c, 0],
      span: null,
      crit: [],
      lag: 0,
      lags: [0, 0],
      dom: null,
    };
  },
  // (A delay that is the rest of others which take each other away, 0.1 + 0.2 − 0.3, is 0.)
  delay(tau, a, b) {
    return Math.abs(tau) <= 1e-12 * (Math.abs(a) + Math.abs(b)) ? 0 : tau;
  },
  both(a, b, R, f, sum) {
    const span = !a.span
      ? b.span
      : !b.span
        ? a.span
        : [Math.min(a.span[0], b.span[0]), Math.max(a.span[1], b.span[1])];
    // (`sum`: 1 of a sum, −1 of a quotient, 2 of a loop closed around b, else a product.)
    const [a0, a1] = a.lags,
      [b0, b1] = b.lags,
      lags =
        sum === 1
          ? [Math.min(a0, b0), Math.max(a1, b1)]
          : sum === -1
            ? [a0 - b1, a1 - b0]
            : sum === 2
              ? [a0, a1 + Math.max(0, a1 + b1)]
              : [a0 + b0, a1 + b1],
      lag = Math.max(Math.abs(lags[0]), Math.abs(lags[1]));
    // (Where both are known: one that is samples is known only where it has them.)
    const dom = !a.dom
      ? b.dom
      : !b.dom
        ? a.dom
        : [Math.max(a.dom[0], b.dom[0]), Math.min(a.dom[1], b.dom[1])];
    return { R, f, span, crit: a.crit.concat(b.crit), lag, lags, dom };
  },
  mul(a, b) {
    let R = null;
    if (a.R && b.R) {
      const [z, p] = cancelRoots(a.R.z.concat(b.R.z), a.R.p.concat(b.R.p));
      R = {
        z,
        p,
        k: a.R.k * b.R.k,
        tau: DERIVE.delay(a.R.tau + b.R.tau, a.R.tau, b.R.tau),
      };
    }
    const out = DERIVE.both(a, b, R, (w) => {
      const [x, y] = a.f(w),
        [u, v] = b.f(w);
      return [x * u - y * v, x * v + y * u];
    });
    // (Samples times a gain or a delay: the same samples, not made again.)
    const plain = (x) =>
      x.R && !x.R.z.length && !x.R.p.length && x.R.k !== 0 && Number.isFinite(x.R.k);
    if (a.src && plain(b)) out.src = scaledSamples(a.src, b.R.k, b.R.tau);
    else if (b.src && plain(a)) out.src = scaledSamples(b.src, a.R.k, a.R.tau);
    return out;
  },
  div(a, b) {
    if (b.R && b.R.k === 0) throw new Error("It divides by zero");
    let R = null;
    if (a.R && b.R) {
      const [z, p] = cancelRoots(a.R.z.concat(b.R.p), a.R.p.concat(b.R.z));
      R = {
        z,
        p,
        k: a.R.k / b.R.k,
        tau: DERIVE.delay(a.R.tau - b.R.tau, a.R.tau, b.R.tau),
      };
    }
    return DERIVE.both(
      a,
      b,
      R,
      (w) => {
        const [x, y] = a.f(w),
          [u, v] = b.f(w),
          d = u * u + v * v;
        return [(x * u + y * v) / d, (y * u - x * v) / d];
      },
      -1,
    );
  },
  add(a, b, s) {
    return DERIVE.both(
      a,
      b,
      a.R && b.R ? sumRational(a.R, b.R, s) : null,
      (w) => {
        const [x, y] = a.f(w),
          [u, v] = b.f(w);
        return [x + s * u, y + s * v];
      },
      1,
    );
  },
  // direct / (1 + direct * loop).
  close(d, r) {
    const L = DERIVE.mul(d, r);
    let R = null;
    if (d.R && L.R && !d.R.tau && !L.R.tau) {
      const cl = closedLoop(L.R.z, L.R.p, L.R.k);
      if (cl) {
        const [z, p] = cancelRoots(d.R.z.concat(L.R.p), d.R.p.concat(cl.poles));
        R = { z, p, k: d.R.k / cl.lead, tau: 0 };
      }
    }
    return DERIVE.both(
      d,
      r,
      R,
      (w) => {
        const [x, y] = d.f(w),
          [u, v] = L.f(w),
          e = 1 + u,
          q = e * e + v * v;
        return [(x * e + y * v) / q, (y * e - x * v) / q];
      },
      2,
    );
  },
  value(n, get) {
    if (n.t === "name") return DERIVE.leaf(get(n.v));
    if (n.t === "num") return DERIVE.num(n.v);
    if (n.t === "neg") return DERIVE.mul(DERIVE.num(-1), DERIVE.value(n.a, get));
    const a = DERIVE.value(n.a, get),
      b = DERIVE.value(n.b, get);
    return n.t === "*"
      ? DERIVE.mul(a, b)
      : n.t === "/"
        ? DERIVE.div(a, b)
        : DERIVE.add(a, b, n.t === "+" ? 1 : -1);
  },
};
// The transfer function that `spec` says, of the others: `get(label)` gives one of those (or
// throws), `labels` are all their names. Throws an Error that says what is wrong with it.
function derive(spec, get, labels) {
  const of = (text, what) => {
    try {
      return DERIVE.value(parseDerived(text, labels), get);
    } catch (e) {
      throw new Error(what ? `${what}: ${e.message}` : e.message);
    }
  };
  const v = spec.closed
    ? DERIVE.close(of(spec.direct, "Direct path"), of(spec.loop, "Loop function"))
    : of(spec.expr, "");
  return settled(v);
}
// The system that a value on the way comes to: as zeros, poles and gain where it is a
// rational function with a delay, else as samples. Throws if it is nothing.
function settled(v) {
  if (v.R && v.R.k === 0) throw new Error("It is zero");
  if (!v.R && v.src) return scaledSamples(v.src, 1, 0);
  const span = v.span || [1, 1];
  let sys = null;
  if (v.R && Number.isFinite(v.R.k) && v.R.tau >= 0 && v.R.z.length <= 60 && v.R.p.length <= 60) {
    const raw = { kind: "zpk", zeros: v.R.z, poles: v.R.p, gain: v.R.k, delay: v.R.tau };
    const x = zpkSystem(raw);
    if (x) x.raw = raw;
    // (Checked against what it is, from the others themselves: else, as samples. Across
    // the frequencies of what it is made of and its own: a sum can have a zero far from
    // all of those, and one that is not where it should be shows only there.)
    let ok = !!x,
      lo = span[0],
      hi = span[1];
    if (x)
      for (const w of x.own)
        if (Number.isFinite(w) && w > 0) {
          lo = Math.min(lo, w);
          hi = Math.max(hi, w);
        }
    for (let i = 0; ok && i < 24; i++) {
      const w = (lo / 10) * Math.pow((100 * hi) / lo, i / 23) * 1.0372,
        [re, im] = v.f(w),
        size = Math.hypot(re, im);
      if (!Number.isFinite(size)) continue;
      x.at(w);
      const g = Math.exp(LM);
      ok = Math.hypot(g * Math.cos(PH) - re, g * Math.sin(PH) - im) <= 1e-5 * Math.max(size, 1e-12);
    }
    if (ok) sys = x;
  }
  if (!sys) sys = sampledOf(v, span);
  return sys;
}
// A system that is samples, times a gain `k` and a delay `tau`: the same samples, the gain
// and the phase moved (a new object, with its own `raw`).
function scaledSamples(sys, k, tau) {
  const g = Math.log(Math.abs(k)),
    turn = k < 0 ? Math.PI : 0,
    r = sys.raw,
    at = sys.at;
  return {
    ...sys,
    at(w) {
      at(w);
      LM += g;
      PH += turn - tau * w;
    },
    own: sys.own.slice(),
    crit: Array.from(sys.crit),
    raw: {
      ...r,
      mag: r.mag.map((m) => m * Math.abs(k)),
      phase: r.phase.map((ph, i) => ph + turn - tau * r.w[i]),
    },
    lag: (sys.lag || 0) + tau,
  };
}
// What is not a rational function with a delay, as samples of what it is (`v`, a value on
// the way; `span` its own frequencies).
// From 1e−4 of its own frequencies to 1e4 times them, but only where all that it is made of
// is known (`v.dom`: one that is samples itself ends with them, and so does this).
// The phase is followed from one frequency to the next, so that it does not jump: it is the
// one, of those a whole turn apart, nearest to where it would be had it gone on as between
// the two samples before (a delay turns it evenly with the frequency, by many turns between
// two samples high up, and that is no reason for more of them). How fast it is taken to go
// on is never more than the delays in it can turn it (`v.lag`), whatever it did over the
// last step. A sample is no further from the one before than the phase is a quarter radian
// from there, or the gain changes by a third of its logarithm: else the step is halved until
// it is small enough, and twice as long again after each.
// Where the gain goes through 0 the phase turns by π at once, and no step is small enough:
// one of `SAMPLES_GAP` (of the logarithm of the frequency) is taken as it is, a jump, which
// says nothing of how fast the phase turns (`sampledSystem` knows a jump by that gap).
// A sum of two with different delays has a ripple, however small one of them is beside the
// other, with a period of 2π over how far apart the delays are (`v.lags`): where that is
// more than 1e−3 of it (`loud`: from three values a quarter of that period apart, looked at
// every few steps), no step is longer than a third of a radian of it, until that would be
// more than `DECADE_MOST` samples for each tenfold of the frequency. From there on (high up,
// where the ripple is too fine for samples) a sample is taken every 1/`DECADE_COARSE` of a
// decade, and what it keeps is not the value at that frequency but the mean over one period
// of the ripple about it, its phase followed through that period from one end to the other
// (`ripple`; turned back by the shortest delay first, so that it turns by little), which is
// a line that turns only as fast as the delay of the part that is the largest of the sum:
// how fast it turns over the period says that. Where that changes between two samples, the
// frequency where it does is found by halving, and the line goes on from there as fast as it
// does after it (`coarse`). The samples are only a guide: what it is at a frequency is
// worked out of it again (`v.f`) and its phase is the one, of those a whole turn apart,
// nearest to what the samples say (so a curve is right between samples too, on both sides
// of a null, and
// follows the ripple). With `SAMPLES_MOST` of them (or four times as many values worked
// out), they end, and the curve does too; what is given says so (`cut`).
const SAMPLES_MOST = 40000,
  SAMPLES_GAP = 1e-5,
  DECADE_MOST = 1500,
  DECADE_COARSE = 100;
function sampledOf(v, span) {
  let from = span[0] / 1e4,
    to = span[1] * 1e4;
  if (v.dom) {
    from = Math.max(from, v.dom[0]);
    to = Math.min(to, v.dom[1]);
  }
  if (!(from < to)) throw new Error("What it is made of is not known at the same frequencies");
  const us = grid(from, to, 3000, v.crit);
  // (To the last digit the ends are within what is known.)
  us[0] = Math.log(from);
  us[us.length - 1] = Math.log(to);
  if (Math.exp(us[0]) < from) us[0] = Math.log(from * (1 + 4 * Number.EPSILON));
  if (Math.exp(us[us.length - 1]) > to) us[us.length - 1] = Math.log(to * (1 - 4 * Number.EPSILON));
  // (`lag`: the longest delay in it, which says how fast its phase can turn. `spread`: how
  // far apart the delays of what is added up in it are, which says how fine its ripple is.)
  const lag = v.lag > 0 && Number.isFinite(v.lag) ? v.lag : 0,
    wide = v.lags ? v.lags[1] - v.lags[0] : lag,
    spread = wide > 0 && Number.isFinite(wide) ? wide : 0,
    most = 1.25 * lag,
    w = [],
    mag = [],
    phase = [];
  // (The sample before: its frequency, its phase as followed, the logarithm of its gain;
  // and how fast the phase turned up to it, in rad for each rad/s.)
  let last = null,
    rate = 0,
    at = us[0],
    pace = Infinity,
    probeIn = 0,
    noisy = false,
    evals = 0,
    zeros = 0,
    others = 0;
  const take = (u) => {
    const f = Math.exp(u),
      [re, im] = v.f(f),
      size = Math.hypot(re, im);
    evals++;
    if (!(size > 0) || !Number.isFinite(size)) {
      if (size === 0) zeros++;
      else others++;
      return null;
    }
    let a = Math.atan2(im, re),
      off = 0;
    if (last) {
      const there = last[1] + rate * (f - last[0]);
      a += TAU * Math.round((there - a) / TAU);
      off = Math.abs(a - there);
    }
    return [f, a, Math.log(size), off];
  };
  const far = (got) => !!last && !!got && (got[3] > 0.25 || Math.abs(got[2] - last[2]) > 0.35);
  const keep = (u, got, jump) => {
    at = u;
    if (!got || (last && got[0] <= last[0])) return;
    // (Through a null the phase turns by π: up, as through a zero on the axis, always; and
    // down through a pole on it, where the gain rose to the jump.)
    if (last && jump) {
      const pole = mag.length > 1 && last[2] > Math.log(mag[mag.length - 2]);
      if (!pole && got[1] - last[1] < -2) got[1] += TAU;
      if (pole && got[1] - last[1] > 2) got[1] -= TAU;
    }
    if (last && !jump) rate = clamp((got[1] - last[1]) / (got[0] - last[0]), -most, most);
    last = got;
    w.push(got[0]);
    mag.push(Math.exp(got[2]));
    phase.push(got[1]);
  };
  const loud = () => {
    if (!last) return false;
    const by = Math.PI / 2 / spread;
    if (last[0] + 2 * by > to) return false;
    const a = take(Math.log(last[0] + by)),
      b = take(Math.log(last[0] + 2 * by));
    return (
      !!a &&
      !!b &&
      (Math.abs(last[1] - 2 * a[1] + b[1]) > 2e-3 || Math.abs(last[2] - 2 * a[2] + b[2]) > 2e-3)
    );
  };
  const more = () => w.length < SAMPLES_MOST && evals < 4 * SAMPLES_MOST;
  // (`coarse`: where the line is at a frequency and how fast it turns there, all with the
  // phase as turned back by the shortest delay, `low`.)
  const least = Math.LN10 / DECADE_MOST,
    low = v.lags && Number.isFinite(v.lags[0]) ? v.lags[0] : 0;
  let coarse = null;
  // (The mean over a period about f, from `ref`, where the line would be at its start.)
  const ripple = (f, ref) => {
    const P = TAU / spread,
      n = 8;
    let first = null,
      prev = null,
      sum = 0,
      mags = 0,
      count = 0;
    for (let k = 0; k <= n; k++) {
      const x = f + P * (k / n - 0.5),
        [re, im] = v.f(x),
        size = Math.hypot(re, im);
      evals++;
      if (!(size > 0) || !Number.isFinite(size)) continue;
      const to = prev === null ? ref : prev[1];
      let g = Math.atan2(im, re) + low * x;
      g += TAU * Math.round((to - g) / TAU);
      const weight = k === 0 || k === n ? 0.5 : 1;
      sum += weight * g;
      mags += weight * size;
      count += weight;
      if (first === null) first = [x, g];
      prev = [x, g];
    }
    if (!count || !(prev[0] - first[0] > P / 2)) return null;
    return { m: sum / count, mag: mags / count, rate: (prev[1] - first[1]) / (prev[0] - first[0]) };
  };
  const coarseFrom = () => {
    const n = w.length,
      f = w[n - 1],
      x = f - Math.PI / spread;
    let j = n - 1;
    while (j > 0 && w[j] > x) j--;
    const t = j < n - 1 && w[j] <= x ? (x - w[j]) / (w[j + 1] - w[j]) : 0,
      ph = j < n - 1 ? phase[j] + t * (phase[j + 1] - phase[j]) : phase[j],
      got = ripple(f, ph + low * x);
    return got && { f, m: got.m, rate: got.rate };
  };
  const coarseStep = (u) => {
    const c = coarse,
      f = Math.exp(u),
      P = TAU / spread,
      line = (x) => c.m + c.rate * (x - c.f),
      got = ripple(f, line(f - P / 2));
    at = u;
    if (!got || !(f > c.f)) return;
    // (Another part the largest since the sample before: where.)
    if (Math.abs(got.rate - c.rate) * P > Math.PI) {
      let lo = c.f,
        hi = f;
      while (hi - lo > P && more()) {
        const mid = (lo + hi) / 2,
          there = ripple(mid, line(mid - P / 2));
        if (there && Math.abs(there.rate - c.rate) * P > Math.PI) hi = mid;
        else lo = mid;
      }
      const s = (lo + hi) / 2,
        guess = line(s) + got.rate * (f - s);
      got.m += TAU * Math.round((guess - got.m) / TAU);
    } else got.m += TAU * Math.round((line(f) - got.m) / TAU);
    c.f = f;
    c.m = got.m;
    c.rate = got.rate;
    last = [f, got.m - low * f, Math.log(got.mag), 0];
    w.push(f);
    mag.push(got.mag);
    phase.push(last[1]);
  };
  keep(us[0], take(us[0]), true);
  let i = 1;
  for (; i < us.length && more(); i++) {
    while (at < us[i] && more()) {
      if (coarse) {
        coarseStep(Math.min(us[us.length - 1], at + Math.LN10 / DECADE_COARSE));
        continue;
      }
      const free = at + 2 * pace;
      let want = Math.min(us[i], free),
        cut = want < free,
        halved = false;
      if (spread) {
        const fine = 0.35 / (spread * Math.exp(at));
        if (want - at > fine) {
          if (probeIn-- <= 0) {
            noisy = loud();
            probeIn = 8;
          }
          if (noisy && fine < least && w.length > 2 && (coarse = coarseFrom())) continue;
          if (noisy) {
            want = at + fine;
            cut = true;
          }
        }
      }
      let u = want,
        got = take(u);
      while (far(got) && u - at > SAMPLES_GAP) {
        u = Math.max((at + u) / 2, at + 0.75 * SAMPLES_GAP);
        got = take(u);
        halved = true;
      }
      // (The step that was small enough; one that was cut short says nothing of that.)
      if (halved || !cut) pace = Math.max(u - at, SAMPLES_GAP / 2);
      keep(u, got, far(got));
    }
  }
  if (w.length < 2) {
    if (zeros && !others) throw new Error("It is zero");
    throw new Error("It could not be worked out");
  }
  const raw = { kind: "samples", w, mag, phase, span };
  // (Ended before the last frequency: said, and what it is of ends where its samples do.)
  if (at < us[us.length - 1]) raw.cut = true;
  if (raw.cut || v.dom)
    raw.span = [clamp(span[0], w[0], w[w.length - 1]), clamp(span[1], w[0], w[w.length - 1])];
  const sys = sampledSystem(raw);
  if (!sys) throw new Error("It could not be worked out");
  // (What it is between the samples, of what it is made of: the samples say which turn.)
  const near = sys.at;
  sys.at = (f) => {
    near(f);
    // (Kept: what it is made of says its own in LM and PH.)
    const lm = LM,
      ph = PH;
    if (!Number.isFinite(ph)) return;
    const [re, im] = v.f(f),
      size = Math.hypot(re, im),
      a = Math.atan2(im, re);
    LM = lm;
    PH = ph;
    if (!Number.isFinite(size)) return;
    LM = Math.log(size);
    if (size > 0) PH = a + TAU * Math.round((ph - a) / TAU);
  };
  sys.raw = raw;
  sys.lag = lag;
  sys.spread = spread;
  return sys;
}
// How one reads: what it is made of, for its tip.
function derivedText(spec) {
  const inner = (t) =>
    /[+\-−/]/.test(String(t).trim().replace(/^[-−]/, ""))
      ? `(${String(t).trim()})`
      : String(t).trim();
  return spec.closed
    ? `${inner(spec.direct)} / (1 + ${inner(spec.direct)} · ${inner(spec.loop)})`
    : String(spec.expr).trim();
}
// ---- Transfer functions with parameters ------------------------------------------------
// One that Julia wrote with parameters (`control_plots_param`) is sent as what it is made
// of, a tree (`parametric.tree` of its entry in the file), and the page makes it of the
// parameters' values, again with every move of a slider. A number that depends on them:
//   3.5 | { p: "ζ" } | { op, args }   op: add, sub, mul, div, pow; neg, sqrt, exp, log, sin,
//                                     cos, tan, abs
// and a transfer function:
//   { t: "poly", num, den }           coefficients (each such a number), from the constant up
//   { t: "delay", tau }               e^(−s tau)
//   { t: "ref", label }               another transfer function, by its label
//   { t: "zpk", zeros, poles, gain, delay }
//   { t: "mul" | "div" | "add" | "sub", args: [a, b] }, { t: "neg", arg }, { t: "pow", arg, n }
const PARAM_OPS = {
  add: (a, b) => a + b,
  sub: (a, b) => a - b,
  mul: (a, b) => a * b,
  div: (a, b) => a / b,
  pow: Math.pow,
  neg: (a) => -a,
  sqrt: Math.sqrt,
  exp: Math.exp,
  log: Math.log,
  sin: Math.sin,
  cos: Math.cos,
  tan: Math.tan,
  abs: Math.abs,
};
// Such a number as a function of the values ({ name: number }): made once, so that a slider
// that is dragged does not read the tree again with every frame. Throws for what it does
// not know; a parameter without a value throws when it is asked for.
function compileParam(expr) {
  if (typeof expr === "number") return () => expr;
  if (expr && typeof expr.p === "string") {
    const name = expr.p;
    return (values) => {
      const v = values[name];
      if (typeof v !== "number") throw new Error(`The parameter ${name} has no value`);
      return v;
    };
  }
  const f = expr && typeof expr.op === "string" && Object.hasOwn(PARAM_OPS, expr.op),
    args = f && Array.isArray(expr.args) ? expr.args : [];
  if (!f || args.length !== PARAM_OPS[expr.op].length)
    throw new Error("A number of it is written in a way that this page does not know");
  const op = PARAM_OPS[expr.op],
    a = compileParam(args[0]);
  if (args.length === 1) return (values) => op(a(values));
  const b = compileParam(args[1]);
  return (values) => op(a(values), b(values));
}
// What such a number is, of the values. (Not a number, or without end, where the values
// make it so: the square root of a negative one, a division by 0.)
function evalParam(expr, values) {
  return compileParam(expr)(values || {});
}
// The roots of a polynomial with real coefficients (from the constant up, the highest not
// 0), as [re, im]: real ones, and pairs of which one is the other mirrored, exactly.
function polyRoots(c) {
  let n = c.length - 1,
    from = 0;
  const out = [];
  // (Roots at 0: exactly there.)
  while (from < n && c[from] === 0) {
    out.push([0, 0]);
    from++;
  }
  n -= from;
  if (n === 1) out.push([-c[from] / c[from + 1], 0]);
  else if (n === 2) {
    // As large as the largest is 1, so that no square is too large; and the root that is a
    // sum of two of a sign first, the other from the product of both: none is the small
    // rest of two large numbers.
    const m = Math.max(Math.abs(c[from]), Math.abs(c[from + 1]), Math.abs(c[from + 2])),
      a = c[from + 2] / m,
      b = c[from + 1] / m,
      k = c[from] / m,
      disc = b * b - 4 * a * k;
    if (disc >= 0) {
      const q = -(b + (b < 0 ? -1 : 1) * Math.sqrt(disc)) / 2;
      out.push([q / a, 0], [k / q, 0]);
    } else {
      const re = -b / (2 * a),
        im = Math.sqrt(-disc) / (2 * Math.abs(a));
      out.push([re, im], [re, -im]);
    }
  } else if (n > 2) {
    // The eigenvalues of its companion matrix (which `eigenvalues` balances). One that
    // stands apart from the others is then made exact on the polynomial itself, by Newton's
    // steps as long as they make it smaller. Not one of several that are nearly the same:
    // together those are right (their sum and their products are, to the last digit), and
    // each moved by itself to where the polynomial is least would no longer be.
    const lead = c[from + n],
      A = Array.from({ length: n }, () => new Float64Array(n));
    for (let i = 0; i < n; i++) {
      A[0][i] = -c[from + n - 1 - i] / lead;
      if (i) A[i][i - 1] = 1;
    }
    const roots = eigenvalues(A);
    if (!roots) return null;
    let pr = 0,
      pi = 0,
      dr = 0,
      di = 0;
    // (The polynomial and its slope at x + jy, by Horner's rule: its size.)
    const at = (x, y) => {
      pr = lead;
      pi = dr = di = 0;
      for (let i = n - 1; i >= 0; i--) {
        const tr = dr * x - di * y + pr,
          ti = dr * y + di * x + pi;
        dr = tr;
        di = ti;
        const ur = pr * x - pi * y + c[from + i];
        pi = pr * y + pi * x;
        pr = ur;
      }
      return Math.hypot(pr, pi);
    };
    for (const [x0, y0] of roots) {
      if (y0 < 0) continue; // (the mirrored one of a pair: after the other)
      let apart = Infinity;
      for (const [a, b] of roots)
        if (a !== x0 || (b !== y0 && b !== -y0))
          apart = Math.min(apart, Math.hypot(a - x0, b - y0));
      let x = x0,
        y = y0,
        size = at(x, y);
      for (let i = 0; i < 12 && size > 0; i++) {
        const d = dr * dr + di * di;
        if (!(d > 0)) break;
        const sx = (pr * dr + pi * di) / d,
          sy = y0 === 0 ? 0 : (pi * dr - pr * di) / d,
          next = at(x - sx, y - sy);
        if (!(next < size)) break;
        x -= sx;
        y -= sy;
        size = next;
      }
      if (!(Math.hypot(x - x0, y - y0) <= 1e-3 * apart) || (y0 > 0 && !(y > 0))) {
        x = x0;
        y = y0;
      }
      if (y > 0) out.push([x, y], [x, -y]);
      else out.push([x, 0]);
    }
    if (out.length !== c.length - 1) return null;
  }
  return out.every((r) => Number.isFinite(r[0]) && Number.isFinite(r[1])) ? out : null;
}
// The coefficients that count, of those worked out (from the constant up): without the
// highest ones that are 0. And without one so small that its root is 2^52 times further
// out than every other root can be (by Fujiwara's bound, from the coefficients): as a
// number it is only as large as the last digit of what it was worked out from, a rounding
// error as likely as not (ω1² − ω2² of two that are meant to be the same), and its root
// would be a pole or a zero where no number says anything of the others. This does not
// change with the unit of time, as "small beside the other coefficients" would: the
// coefficients of 1e−16 s² + 1.4e−8 s + 1, a pair at 1e8 rad/s, are all kept. A coefficient
// alone above the constant is kept whatever it is, if it is not 0: τ s + 1 has its pole
// at −1/τ however small τ is.
const POLY_FAR = Math.pow(2, 52);
function trimmed(c) {
  let n = c.length - 1;
  while (n >= 0 && c[n] === 0) n--;
  while (n >= 2 && c[n - 1] !== 0) {
    let most = 0;
    for (let k = 1; k <= n - 1; k++)
      most = Math.max(most, Math.pow(Math.abs(c[n - 1 - k] / c[n - 1]), 1 / k));
    if (!(Math.abs(c[n - 1] / c[n]) > POLY_FAR * 2 * most) || most === 0) break;
    n--;
    while (n >= 0 && c[n] === 0) n--;
  }
  return n === c.length - 1 ? c : c.slice(0, n + 1);
}
// `minreal` of Julia: a value on the way with the zeros and poles that are nearly the same
// taken out, as ControlSystems' `minreal` does: two that are less than `MINREAL` of the
// larger of them apart (0 and 0 too), in either half plane, as asked; a real one with one of
// a complex pair too, as two that are equal come out of the roots of a polynomial. Its gain
// and delay stay. What is samples stays as it is: nothing is cancelled in it.
// (Each zero with the nearest pole that is near enough, the nearest of all first, so that a
// pair of roots does not take the wrong ones of a cluster. One of a complex pair goes only
// with the other: what is left of it is pairs as before.)
const MINREAL = Math.sqrt(Number.EPSILON);
function minimal(v) {
  if (!v.R || !(v.R.k !== 0) || !Number.isFinite(v.R.k)) return v;
  const z = v.R.z,
    p = v.R.p,
    near = [];
  for (let i = 0; i < z.length; i++)
    for (let j = 0; j < p.length; j++) {
      const [a, b] = z[i],
        [c, d] = p[j],
        gap = Math.hypot(a - c, b - d);
      if (gap === 0 || gap < MINREAL * Math.max(Math.hypot(a, b), Math.hypot(c, d)))
        near.push([gap, i, j]);
    }
  if (!near.length) return v;
  near.sort((x, y) => x[0] - y[0]);
  const zOut = new Map(),
    pOut = new Map();
  for (const [, i, j] of near)
    if (!zOut.has(i) && !pOut.has(j)) {
      zOut.set(i, j);
      pOut.set(j, i);
    }
  // (The other of a complex pair: the nearest to its mirror image.)
  const mate = (roots, i) => {
    const [a, b] = roots[i];
    let best = -1,
      gap = Infinity;
    roots.forEach(([c, d], k) => {
      const g = Math.hypot(c - a, d + b);
      if (k !== i && g < gap) [best, gap] = [k, g];
    });
    return gap <= 1e-9 * Math.hypot(a, b) ? best : -1;
  };
  for (let changed = true; changed;) {
    changed = false;
    for (const [i, j] of [...zOut]) {
      const lone = (roots, k, out) => roots[k][1] !== 0 && !out.has(mate(roots, k));
      if (lone(z, i, zOut) || lone(p, j, pOut)) {
        zOut.delete(i);
        pOut.delete(j);
        changed = true;
      }
    }
  }
  if (!zOut.size) return v;
  const raw = {
    zeros: z.filter((_, i) => !zOut.has(i)),
    poles: p.filter((_, j) => !pOut.has(j)),
    gain: v.R.k,
    delay: v.R.tau,
  };
  const sys = zpkSystem(raw, true);
  if (!sys) return v;
  return DERIVE.leaf(finish(sys));
}
// Roots of a polynomial that are one root several times, as one: a root that is k times
// a root comes out of the coefficients as k roots about it, apart by what rounding does to
// the coefficients to the 1/k (a double one at −a as −a ± 1e−8 a j), which is then the one
// root again (`minreal` cancels it, a time response is not of two poles nearly the same).
// Those within 1e−4 of their size of one: their mean, where (how far they are from it over
// its size) to the k is no more than rounding (`CLUSTER`), so the polynomial changes by no
// more than that.
const CLUSTER = 1e3 * Number.EPSILON;
function sameRoots(roots) {
  const out = roots.map((r) => r.slice()),
    used = new Array(out.length).fill(false);
  for (let i = 0; i < out.length; i++) {
    if (used[i]) continue;
    const size = Math.hypot(out[i][0], out[i][1]);
    if (!(size > 0)) continue;
    const near = [];
    for (let j = i; j < out.length; j++)
      if (!used[j] && Math.hypot(out[j][0] - out[i][0], out[j][1] - out[i][1]) <= 1e-4 * size)
        near.push(j);
    if (near.length < 2) continue;
    let x = 0,
      y = 0,
      far = 0;
    for (const j of near) {
      x += out[j][0] / near.length;
      y += out[j][1] / near.length;
    }
    // (About the real axis: a pair and what is real about it, its mean real.)
    const pairs = near.some((j) => out[j][1] > 0) && near.some((j) => out[j][1] < 0);
    if (pairs) y = 0;
    for (const j of near) far = Math.max(far, Math.hypot(out[j][0] - x, out[j][1] - y));
    if (Math.pow(far / Math.hypot(x, y), near.length) > CLUSTER) continue;
    for (const j of near) {
      out[j] = [x, y];
      used[j] = true;
    }
  }
  return out;
}
// A tree as a function of (values, get) that gives its value on the way, as DERIVE has
// them ({ R, f, span, crit }): the parts that do not change made once.
function compileTree(node) {
  const t = node && node.t;
  if (t === "poly") {
    const exprs = (list) => {
      if (!Array.isArray(list) || !list.length || list.length > 61)
        throw new Error("A polynomial of it is not written as this page knows it");
      return list.map(compileParam);
    };
    const num = exprs(node.num),
      den = exprs(node.den);
    const coefficients = (fs, values) => {
      const c = new Array(fs.length);
      for (let i = 0; i < fs.length; i++)
        if (!Number.isFinite((c[i] = fs[i](values))))
          throw new Error("With these values of the parameters, a coefficient is not a number");
      return trimmed(c);
    };
    // (A polynomial at s = jw, by Horner's rule.)
    const at = (c, w) => {
      let re = 0,
        im = 0;
      for (let i = c.length - 1; i >= 0; i--) {
        const x = -im * w + c[i];
        im = re * w;
        re = x;
      }
      return [re, im];
    };
    return (values) => {
      const a = coefficients(num, values),
        b = coefficients(den, values);
      if (!b.length) throw new Error("With these values of the parameters, it divides by zero");
      if (!a.length) return DERIVE.num(0);
      const ra = polyRoots(a),
        rb = polyRoots(b),
        z = ra && sameRoots(ra),
        p = rb && sameRoots(rb);
      if (!z || !p) throw new Error("The roots of a polynomial of it could not be found");
      let lo = Infinity,
        hi = 0;
      const crit = [];
      for (const [x, y] of z.concat(p)) {
        const far = Math.hypot(x, y);
        if (far > 0) {
          lo = Math.min(lo, far);
          hi = Math.max(hi, far);
        }
        if (y > 0) crit.push(y);
      }
      return {
        R: { z, p, k: a[a.length - 1] / b[b.length - 1], tau: 0 },
        f: (w) => {
          const [x, y] = at(a, w),
            [u, v] = at(b, w),
            d = u * u + v * v;
          return [(x * u + y * v) / d, (y * u - x * v) / d];
        },
        span: hi > 0 ? [lo, hi] : null,
        crit,
        lag: 0,
        lags: [0, 0],
        dom: null,
      };
    };
  }
  if (t === "delay") {
    const tau = compileParam(node.tau);
    return (values) => {
      const d = tau(values);
      if (!Number.isFinite(d))
        throw new Error("With these values of the parameters, a delay is not a number");
      if (d < 0)
        throw new Error(
          `With these values of the parameters, a delay is negative (${+d.toPrecision(4)} s)`,
        );
      return {
        R: { z: [], p: [], k: 1, tau: d },
        f: (w) => [Math.cos(w * d), -Math.sin(w * d)],
        span: d > 0 ? [1 / d, 1 / d] : null,
        crit: [],
        lag: d,
        lags: [d, d],
        dom: null,
      };
    };
  }
  if (t === "ref") {
    const label = String(node.label);
    return (values, get) => DERIVE.leaf(get(label));
  }
  if (t === "zpk") {
    const sys = zpkSystem(
      { zeros: node.zeros, poles: node.poles, gain: node.gain, delay: node.delay },
      true,
    );
    if (!sys) throw new Error("A part of it is not a transfer function");
    const fixed = sys.rational.k === 0 ? DERIVE.num(0) : DERIVE.leaf(finish(sys));
    return () => fixed;
  }
  if (t === "neg") {
    const a = compileTree(node.arg),
      minus = DERIVE.num(-1);
    return (values, get) => DERIVE.mul(minus, a(values, get));
  }
  if (t === "pow") {
    const a = compileTree(node.arg),
      n = node.n;
    if (!Number.isInteger(n) || Math.abs(n) > 60)
      throw new Error("A power of it is not a whole number that this page can take");
    const one = DERIVE.num(1);
    return (values, get) => {
      const v = a(values, get);
      let out = one;
      for (let i = 0; i < Math.abs(n); i++) out = DERIVE.mul(out, v);
      return n < 0 ? DERIVE.div(one, out) : out;
    };
  }
  if (t === "minreal") {
    const a = compileTree(node.arg);
    return (values, get) => minimal(a(values, get));
  }
  if (t === "mul" || t === "div" || t === "add" || t === "sub") {
    if (!Array.isArray(node.args) || node.args.length !== 2)
      throw new Error("A part of it is not written as this page knows it");
    const a = compileTree(node.args[0]),
      b = compileTree(node.args[1]);
    if (t === "mul") return (values, get) => DERIVE.mul(a(values, get), b(values, get));
    if (t === "div") return (values, get) => DERIVE.div(a(values, get), b(values, get));
    const sign = t === "add" ? 1 : -1;
    return (values, get) => DERIVE.add(a(values, get), b(values, get), sign);
  }
  throw new Error("A part of it is written in a way that this page does not know");
}
// A tree as a function of (values, get) that gives the transfer function, as
// `parametricSystem` does: for one that is made over and over.
function compileParametric(tree) {
  const value = compileTree(tree);
  return (values, get) => settled(value(values || {}, get));
}
// The transfer function that a tree is with these values of the parameters ({ name:
// number }); `get(label)` gives another transfer function that it refers to (or throws), as
// for `derive`. It gives what `derive` gives: a system as zpkSystem makes it where it is a
// rational function with a delay (products and quotients put zeros and poles together,
// sums are made as a closed loop's poles are, and all of it is checked against what the
// tree is at 24 frequencies), else as samples; with its `raw`, and not yet `finish`ed. And
// it fails as `derive` does: it throws an Error that says why, for people (a parameter
// without a value, a coefficient or a delay that is not a number, a negative delay, a
// division by zero, a transfer function that is zero or that is not there).
// (The tree is read once, and kept by the object that it is: `compileParametric`.)
const COMPILED = new WeakMap();
function parametricSystem(tree, values, get) {
  let make = tree && typeof tree === "object" ? COMPILED.get(tree) : null;
  if (!make) {
    make = compileParametric(tree);
    if (tree && typeof tree === "object") COMPILED.set(tree, make);
  }
  return make(values, get);
}
// The names that a tree has in it: `params` its parameters, `refs` the labels of the other
// transfer functions it refers to; each once, in the order they come.
function namesIn(tree) {
  const params = new Set(),
    refs = new Set();
  const number = (e) => {
    if (!e || typeof e !== "object") return;
    if (typeof e.p === "string") params.add(e.p);
    if (Array.isArray(e.args)) e.args.forEach(number);
  };
  const walk = (n) => {
    if (!n || typeof n !== "object") return;
    if (n.t === "poly") {
      if (Array.isArray(n.num)) n.num.forEach(number);
      if (Array.isArray(n.den)) n.den.forEach(number);
    } else if (n.t === "delay") number(n.tau);
    else if (n.t === "ref") refs.add(String(n.label));
    if (n.arg) walk(n.arg);
    if (Array.isArray(n.args) && n.t !== "poly") n.args.forEach(walk);
  };
  walk(tree);
  return { params: [...params], refs: [...refs] };
}
const paramsOf = (tree) => namesIn(tree).params,
  refsOf = (tree) => namesIn(tree).refs;
// Frequencies in `n` equal steps of the logarithm from a to b, with those of `crit` between.
function grid(a, b, n, crit) {
  const la = Math.log(a),
    lb = Math.log(b),
    out = [];
  for (let i = 0; i <= n; i++) out.push(la + ((lb - la) * i) / n);
  for (const w of crit) {
    const u = Math.log(w);
    if (u > la && u < lb) out.push(u);
  }
  return Float64Array.from(out).sort();
}

// The root of f between a and b, where it changes sign.
function bisect(f, a, b) {
  let fa = f(a);
  for (let i = 0; i < 70; i++) {
    const m = (a + b) / 2,
      fm = f(m);
    if (fm > 0 === fa > 0) {
      a = m;
      fa = fm;
    } else b = m;
  }
  return (a + b) / 2;
}

// The gain margin (dB) and the phase margin (°) of a system as a loop gain, each with its
// frequency: the smallest of them, where there are several crossings. null without one.
// `all` has every crossing, for the Bode plot: with what the curve is at there (`at`, in dB
// or °) and the line it is measured from (`ref`: 0 dB, or −180° and a number of turns).
function margins(sys) {
  const us = grid(
    sys.span[0] / Math.min(sys.reach[0], 1e4),
    sys.span[1] * Math.min(sys.reach[1], 1e4),
    4000,
    sys.crit,
  );
  let gm = null,
    pm = null,
    lm0 = 0,
    ph0 = 0;
  const all = { gm: [], pm: [] };
  const gain = (u) => {
    sys.at(Math.exp(u));
    return LM;
  };
  for (let i = 0; i < us.length; i++) {
    sys.at(Math.exp(us[i]));
    const lm = LM,
      ph = PH;
    if (i && Number.isFinite(lm) && Number.isFinite(lm0)) {
      if (lm > 0 !== lm0 > 0) {
        const u = bisect(gain, us[i - 1], us[i]);
        sys.at(Math.exp(u));
        let m = (PH * DEG + 180) % 360;
        if (m > 180) m -= 360;
        else if (m <= -180) m += 360;
        const one = { value: m, w: Math.exp(u), at: PH * DEG, ref: PH * DEG - m };
        all.pm.push(one);
        if (!pm || Math.abs(m) < Math.abs(pm.value)) pm = one;
      }
      const k = Math.floor((ph + Math.PI) / TAU),
        k0 = Math.floor((ph0 + Math.PI) / TAU);
      if (k !== k0 && Math.abs(k - k0) === 1) {
        const at = Math.max(k, k0) * TAU - Math.PI;
        const u = bisect(
          (v) => {
            sys.at(Math.exp(v));
            return PH - at;
          },
          us[i - 1],
          us[i],
        );
        sys.at(Math.exp(u));
        if (Number.isFinite(LM)) {
          const one = { value: -LM * DB, w: Math.exp(u), at: LM * DB, ref: 0 };
          all.gm.push(one);
          if (!gm || Math.abs(LM) < Math.abs(gm.value / DB)) gm = one;
        }
      }
    }
    lm0 = lm;
    ph0 = ph;
  }
  // The phase can be −180° at the ends too, without crossing it: at no frequency at all, if
  // the gain there is a number below 0 (no pole or zero at 0), and at an endless one, if as
  // many zeros as poles leave a gain below 0. The gain margin is measured there as well.
  const R = sys.rational;
  if (R) {
    const ends = [];
    if (!R.z.some(([a, b]) => a === 0 && b === 0) && !R.p.some(([a, b]) => a === 0 && b === 0)) {
      // (k times the product of −z over that of −p, which is real: its size and its sign.)
      let size = Math.log(Math.abs(R.k)),
        turn = R.k < 0 ? Math.PI : 0;
      for (const [a, b] of R.z) {
        size += Math.log(Math.hypot(a, b));
        turn += Math.atan2(-b, -a);
      }
      for (const [a, b] of R.p) {
        size -= Math.log(Math.hypot(a, b));
        turn -= Math.atan2(-b, -a);
      }
      if (Math.cos(turn) < 0) ends.push({ lm: size, w: 0 });
    }
    if (!R.tau && R.z.length === R.p.length && R.k < 0)
      ends.push({ lm: Math.log(Math.abs(R.k)), w: Infinity });
    for (const end of ends) {
      if (!Number.isFinite(end.lm)) continue;
      const one = { value: -end.lm * DB, w: end.w, at: end.lm * DB, ref: 0 };
      all.gm.push(one);
      if (!gm || Math.abs(one.value) < Math.abs(gm.value)) gm = one;
    }
  }
  // (Each way: how far the gain can fall, where it is above 0 dB at −180°, and how far it
  // can rise, where it is below: the smallest of each.)
  let down = null,
    up = null;
  for (const one of all.gm) {
    if (one.value < 0) {
      if (!down || one.value > down.value) down = one;
    } else if (!up || one.value < up.value) up = one;
  }
  // (A delay turns the phase through −180° again and again, without end, each time at a
  // lower gain: of all those crossings, only the ones that say something are kept, to be
  // marked in the Bode plot and said in its tip: those of the table, and the others within
  // MARGINS_WORTH dB of 0 dB, the nearest MARGINS_MOST of them.)
  const main = [gm, down, up].filter(Boolean);
  all.gm = all.gm
    .filter((c) => main.includes(c) || Math.abs(c.value) <= MARGINS_WORTH)
    .sort((a, b) => Math.abs(a.value) - Math.abs(b.value))
    .filter((c, i) => main.includes(c) || i < MARGINS_MOST)
    .sort((a, b) => a.w - b.w);
  all.pm = all.pm
    .slice()
    .sort((a, b) => Math.abs(a.value) - Math.abs(b.value))
    .filter((c, i) => c === pm || i < MARGINS_MOST)
    .sort((a, b) => a.w - b.w);
  return { gm, pm, all, down, up };
}
const MARGINS_WORTH = 60,
  MARGINS_MOST = 12;

// A transfer function as state equations, for its time responses and its closed loop: its
// first and second order parts one after another, each with the zeros that are nearest to
// its poles, so that a zero which all but cancels a pole does so within its part (as the
// sections of a digital filter are paired). Each part is balanced: a pair of complex poles
// σ ± jω as [σ g; −ω²/g σ] with g = |σ + jω| (for ω → 0 two equal poles one after the other),
// a real pole a as a/(s − a) in size, so every state is about as large as what goes in, and
// the gain is left for the output. In the companion form of each part and with the zeros
// handed out as they come, a system of order 20 had states so unlike in size that exp(M t)
// was lost in rounding (a response wrong by many orders of magnitude).
// { M, out, size }: M is the matrix of [u, x, ∫y]' (u the input, held; x the states), `out`
// the row that gives y of [u, x].
function makeTime(zeros, poles, gain, tau) {
  // (more zeros: no response that is a function)
  if (zeros.length > poles.length || poles.length > 40) return null;
  const part = (roots) => {
    const real = [],
      pairs = [];
    for (const [a, b] of roots) {
      if (Math.abs(b) <= 1e-9 * Math.hypot(a, b)) real.push(a);
      else if (b > 0) pairs.push([a, b]);
    }
    return { real, pairs };
  };
  const P = part(poles),
    Z = part(zeros);
  if (
    2 * P.pairs.length + P.real.length !== poles.length ||
    2 * Z.pairs.length + Z.real.length !== zeros.length
  )
    return null;
  // (The size that a root at 0 is taken to have, for the scaling: that of the others.)
  let logs = 0,
    count = 0;
  for (const [a, b] of poles.concat(zeros)) {
    const far = Math.hypot(a, b);
    if (far > 0) {
      logs += Math.log(far);
      count++;
    }
  }
  const unit = count ? Math.exp(logs / count) : 1,
    sized = (v) => Math.abs(v) || unit;
  // The parts: { two: a pair [σ, ω] } or { a } (a real pole), each with the zeros it takes:
  // `zs` real ones, or `zc` a pair [x, y]; and { a, b, zc }, two real poles with a pair.
  const parts = P.pairs.map(([re, im]) => ({ two: true, re, im, zs: [], zc: null }));
  for (const a of P.real) parts.push({ two: false, a, zs: [], zc: null });
  let lk = Math.log(Math.abs(gain)); // (the logarithm of the gain that is left over)
  // Which zeros go with which poles: those of like sizes, so that no part has a gain far
  // from 1 that the next has to take back (a pair of zeros at 0.1 rad/s with poles at 2, the
  // next pair at 2 with poles at 4, the last at 4 with poles at 1000: what came out was a
  // difference of numbers 1e8 times itself), and of those the nearest. The cost of a zero
  // with a part is how far apart their sizes are, as a logarithm, and then how far apart
  // they are; the two with the least cost first, then the next of what is left. A pair of
  // zeros goes with a pair of poles or with two real poles (as one part, `double`).
  const cost = (zx, zy, px, py) => {
    const zs = sized(Math.hypot(zx, zy)),
      ps = sized(Math.hypot(px, py));
    return (
      Math.abs(Math.log(zs / ps)) + Math.min(1, Math.hypot(zx - px, zy - py) / Math.max(zs, ps))
    );
  };
  const waiting = Z.pairs.slice();
  while (waiting.length) {
    let least = Infinity,
      which = -1,
      host = null,
      mate = null;
    const lone = parts.filter((s) => !s.two && !s.double && !s.zc && !s.zs.length);
    lone.sort((s, t) => Math.abs(s.a) - Math.abs(t.a));
    waiting.forEach(([x, y], i) => {
      for (const s of parts) {
        if (!s.two || s.zc || s.zs.length) continue;
        const c = cost(x, y, s.re, s.im);
        if (c < least) [least, which, host, mate] = [c, i, s, null];
      }
      // (Two real poles next to each other in size, as one of the size between them.)
      for (let j = 0; j + 1 < lone.length; j++) {
        const size = Math.sqrt(sized(lone[j].a) * sized(lone[j + 1].a)),
          c = Math.abs(Math.log(sized(Math.hypot(x, y)) / size)) + 1;
        if (c < least) [least, which, host, mate] = [c, i, lone[j], lone[j + 1]];
      }
    });
    if (!host) return null;
    host.zc = waiting[which];
    waiting.splice(which, 1);
    if (mate) {
      parts.splice(parts.indexOf(mate), 1);
      host.double = true;
      host.b = mate.a;
    }
  }
  const single = Z.real.slice();
  while (single.length) {
    let least = Infinity,
      which = -1,
      host = null;
    single.forEach((x, i) => {
      for (const s of parts) {
        if (s.zc || s.zs.length >= (s.two ? 2 : 1)) continue;
        const c = s.two ? cost(x, 0, s.re, s.im) : cost(x, 0, s.a, 0);
        if (c < least) [least, which, host] = [c, i, s];
      }
    });
    if (!host) return null;
    host.zs.push(single[which]);
    single.splice(which, 1);
  }
  // (The slow parts first: what the fast ones do is then small beside what goes into them.)
  const far = (s) => (s.two ? Math.hypot(s.re, s.im) : Math.abs(s.a));
  parts.sort((s, t) => far(s) - far(t));
  const size = 2 + poles.length,
    M = Array.from({ length: size }, () => new Float64Array(size));
  let out = new Float64Array(size),
    at = 1;
  out[0] = 1; // (what goes into the next part: at first the input)
  for (const s of parts) {
    const next = new Float64Array(size);
    // (What comes out: d times what goes in, and c1, c2 times the part's states.)
    let d = 0,
      c1 = 0,
      c2 = 0;
    if (s.two) {
      const g = Math.hypot(s.re, s.im),
        w2 = s.im * s.im;
      lk -= 2 * Math.log(g);
      M[at][at] = s.re;
      M[at][at + 1] = g;
      for (let i = 0; i < size; i++) M[at + 1][i] = g * out[i];
      M[at + 1][at] -= w2 / g;
      M[at + 1][at + 1] += s.re;
      // The numerator n0 + n1 s + n2 s², less n2 times the denominator: r0 + r1 s.
      let n2 = 0,
        r0,
        r1;
      if (s.zc) {
        const [x, y] = s.zc,
          q = x * x + y * y;
        lk += Math.log(q);
        n2 = 1 / q;
        // (As differences: exact where the zeros are the poles, or all but.)
        r1 = 2 * (s.re - x) * n2;
        r0 = ((x - s.re) * (x + s.re) + (y - s.im) * (y + s.im)) * n2;
      } else {
        let n0 = 1,
          n1 = 0;
        for (const x of s.zs) {
          const z0 = sized(x);
          lk += Math.log(z0);
          // (times (s − x) / z0)
          n2 = n1 / z0;
          n1 = (n0 - x * n1) / z0;
          n0 = (-x * n0) / z0;
        }
        r1 = n1 + 2 * s.re * n2;
        r0 = n0 - n2 * g * g;
      }
      d = g * g * n2;
      c1 = r0 + s.re * r1;
      c2 = g * r1;
    } else if (s.double) {
      const pa = sized(s.a),
        pb = sized(s.b),
        [x, y] = s.zc,
        q = x * x + y * y,
        n2 = 1 / q,
        r1 = (s.a + s.b - 2 * x) * n2,
        r0 = 1 - s.a * s.b * n2;
      lk += Math.log(q) - Math.log(pa) - Math.log(pb);
      for (let i = 0; i < size; i++) M[at][i] = pa * out[i];
      M[at][at] += s.a;
      M[at + 1][at] = pb;
      M[at + 1][at + 1] = s.b;
      d = pa * pb * n2;
      c1 = pb * r1;
      c2 = r0 + s.b * r1;
    } else {
      const pa = sized(s.a);
      lk -= Math.log(pa);
      for (let i = 0; i < size; i++) M[at][i] = pa * out[i];
      M[at][at] += s.a;
      if (s.zs.length) {
        const x = s.zs[0],
          z0 = sized(x);
        lk += Math.log(z0);
        d = pa / z0;
        c1 = (s.a - x) / z0;
      } else c1 = 1;
    }
    for (let i = 0; i < size; i++) next[i] = d * out[i];
    next[at] += c1;
    if (s.two || s.double) next[at + 1] += c2;
    at += s.two || s.double ? 2 : 1;
    out = next;
  }
  const k = (gain < 0 ? -1 : 1) * Math.exp(lk);
  for (let i = 0; i < size; i++) out[i] *= k;
  M[size - 1].set(out);
  return Object.assign({ M, out, size, tau, horizons: {}, peaks: {} }, paceOf(poles));
}
// How long a response with these poles takes to show what it does: some time constants of
// its slowest part, or of its fastest growth if it is not stable (`least`); how fast its
// fastest part is (`fast`); and how fast it grows (`grows`, 0 if it does not).
function paceOf(poles) {
  let slow = 0,
    grows = 0,
    fast = Infinity;
  for (const [a, b] of poles) {
    const far = Math.hypot(a, b);
    if (far > 0) fast = Math.min(fast, 1 / far);
    if (a > 1e-9 * far) grows = Math.max(grows, a);
    else if (-a > 1e-9 * far) slow = Math.max(slow, 1 / -a);
    else if (far > 0) slow = Math.max(slow, (2 * TAU) / far);
  }
  const least = grows ? 6 / grows : slow ? 7 * slow : 10;
  return { grows, least, fast: Number.isFinite(fast) ? fast : least / 100 };
}
// How long a response of `kind` is of interest: until it has settled, into a line (a level,
// or the slope of a ramp), or, if it grows without end, until it is clearly on its way.
// Found from the response itself, over twice the time again and again: its last third is
// a line, to a hundredth of how far it ever is from that line.
function horizonOf(T, kind) {
  if (T.horizons[kind]) return T.horizons[kind];
  const now = Object.assign({}, T, { tau: 0 });
  let found = T.least,
    before = 0,
    once = false,
    span = Math.min(2 * T.fast, T.least);
  // (A loop with a delay does nothing at first: not looked at for less than a few delays.)
  if (T.sim) span = Math.max(span, 4 * T.wait);
  for (let turn = 0; turn < 60 && span <= 40 * T.least; turn++, span *= 2) {
    const { t, y } = timePoints(now, kind, 0, span, 400),
      n = y.length,
      from = Math.floor(0.7 * n);
    let st = 0,
      sy = 0,
      stt = 0,
      sty = 0,
      peak = 0,
      ok = true;
    for (let i = 0; i < n; i++) {
      peak = Math.max(peak, Math.abs(y[i]));
      if (!Number.isFinite(y[i])) ok = false;
    }
    if (!ok) break;
    for (let i = from; i < n; i++) {
      st += t[i];
      sy += y[i];
      stt += t[i] * t[i];
      sty += t[i] * y[i];
    }
    const m = n - from,
      slope = (m * sty - st * sy) / (m * stt - st * st),
      level = (sy - slope * st) / m;
    let scale = 0,
      rest = 0,
      settled = 0;
    for (let i = 0; i < n; i++) {
      const off = Math.abs(y[i] - level - slope * t[i]);
      scale = Math.max(scale, off);
      if (i >= from) rest = Math.max(rest, off);
    }
    // (Twice in a row: a stretch of it can look like a line before it has settled.)
    const line = rest <= 0.01 * scale + 1e-9 * peak;
    if (line && !once) {
      once = true;
      before = peak;
      continue;
    }
    once = line;
    if (line) {
      for (let i = 0; i < n; i++)
        if (Math.abs(y[i] - level - slope * t[i]) > 0.02 * scale) settled = t[i];
      found = Math.max(1.6 * settled, span / 12);
      break;
    }
    // (Not stable, and several times what it was in the first half: far enough.)
    // (Of a loop that is followed through time, how fast it grows is not known: once it
    // has been followed for a while.)
    if (
      T.grows &&
      (T.sim ? span >= T.least : span * T.grows >= 2) &&
      before > 0 &&
      peak > 6 * before
    ) {
      found = span;
      for (let i = 0; i < n; i++)
        if (Math.abs(y[i]) > 3 * before) {
          found = t[i];
          break;
        }
      break;
    }
    before = peak;
  }
  return (T.horizons[kind] = found + T.tau);
}
// exp(A t), of a small matrix (rows of Float64Array): its series, of A t halved until it is
// small, and the result squared as often. What is squared is exp − 1 (X → 2 X + X²), so
// that a slow part beside a fast one keeps its digits: squared as it is, e^(−1e−9) is 1
// less a rounding error that doubles each time (a response over 7000 s of poles from 1e−3
// to 1e6 rad/s was wrong in the seventh digit). The diagonal is kept both ways, as exp − 1
// and as exp, each squared by itself and the one that is small taken for the other: so a
// part that has died away keeps its digits too (as exp − 1 alone, e^(−30) is −1 and a
// rounding error, and the tail of 1/(s + 1) was a few percent off there, 100 % at 45 s).
// `other`: with another halving, so that the rounding is another one, for the check of
// timePoints.
function expm(A, t, other) {
  const n = A.length,
    nn = n * n;
  let norm = 0;
  for (const row of A) {
    let sum = 0;
    for (let j = 0; j < n; j++) sum += Math.abs(row[j]);
    norm = Math.max(norm, sum);
  }
  const halvings =
      Math.max(0, Math.ceil(Math.log2((norm * Math.abs(t)) / 0.5 || 1))) + (other ? 1 : 0),
    scale = t / Math.pow(2, halvings);
  // (Z = X Y, of matrices as one row of numbers each.)
  const mul = (X, Y, Z) => {
    Z.fill(0);
    for (let i = 0; i < n; i++)
      for (let k = 0; k < n; k++) {
        const x = X[i * n + k];
        if (x === 0) continue;
        const y = k * n,
          z = i * n;
        for (let j = 0; j < n; j++) Z[z + j] += x * Y[y + j];
      }
  };
  const B = new Float64Array(nn);
  for (let i = 0; i < n; i++) for (let j = 0; j < n; j++) B[i * n + j] = A[i][j] * scale;
  let X = Float64Array.from(B),
    term = Float64Array.from(B),
    next = new Float64Array(nn);
  // (As many terms as change anything: of parts one after another, what the last has of
  // the first is in the term of as high a power as there are parts between, and is small,
  // but all that the response is at first.)
  for (let k = 2; k <= n + 20; k++) {
    mul(term, B, next);
    let any = false;
    for (let i = 0; i < nn; i++) {
      const v = (next[i] /= k),
        sum = X[i] + v;
      if (sum !== X[i]) {
        any = true;
        X[i] = sum;
      }
    }
    [term, next] = [next, term];
    if (!any) break;
  }
  // (The diagonal: `less` of exp − 1, `whole` of exp. X has 0 there while it is squared.)
  const less = new Float64Array(n),
    whole = new Float64Array(n);
  for (let i = 0; i < n; i++) {
    less[i] = X[i * n + i];
    whole[i] = 1 + less[i];
  }
  for (let h = 0; h < halvings; h++) {
    for (let i = 0; i < n; i++) X[i * n + i] = 0;
    mul(X, X, next);
    for (let i = 0; i < n; i++) {
      const row = i * n;
      for (let j = 0; j < n; j++) if (j !== i) next[row + j] += (whole[i] + whole[j]) * X[row + j];
    }
    for (let i = 0; i < n; i++) {
      const own = next[i * n + i],
        l = own + less[i] * (2 + less[i]);
      if (Math.abs(l) < 0.5) {
        less[i] = l;
        whole[i] = 1 + l;
      } else {
        whole[i] = own + whole[i] * whole[i];
        less[i] = whole[i] - 1;
      }
    }
    [X, next] = [next, X];
  }
  const E = [];
  for (let i = 0; i < n; i++) {
    const row = X.slice(i * n, i * n + n);
    row[i] = whole[i];
    E.push(row);
  }
  return E;
}
// How far two ways of working a response out may be apart, of the most that the response is
// in the view, before it is not given (or `TIME_FLOOR` of the most that it was ever seen to
// be: a tail that has died away to the last digits of that is as good as it gets, and is
// given); and at how many times of a view the second way is looked at.
const TIME_TRUST = 1e-6,
  TIME_FLOOR = 1e-10,
  TIME_MARKS = 4;
const TIME_WHY = "Its time response cannot be worked out to enough digits",
  TIME_FAR = "Its time response grows beyond what numbers can say";
// What a response starts from, as [u, x, ∫y]: an impulse sets the states, a step is held.
function timeStart(T, kind) {
  const w0 = new Float64Array(T.size);
  if (kind === "imp") for (let i = 1; i < T.size - 1; i++) w0[i] = T.M[i][0];
  else w0[0] = 1;
  return w0;
}
function timeValue(T, kind, v) {
  if (kind === "ramp") return v[T.size - 1];
  let s = 0;
  for (let j = 0; j < T.size - 1; j++) s += T.out[j] * v[j];
  return s;
}
function timesInto(X, v, to) {
  const size = v.length;
  for (let i = 0; i < size; i++) {
    let sum = 0;
    const row = X[i];
    for (let j = 0; j < size; j++) sum += row[j] * v[j];
    to[i] = sum;
  }
  return to;
}
// The response from `from` (a time after its delay) at n + 1 times `step` apart, the states
// taken from each to the next with exp(M step).
function timeRun(T, kind, from, step, n) {
  const size = T.size,
    E = expm(T.M, step),
    y = new Float64Array(n + 1),
    w0 = timeStart(T, kind);
  let w = from > 0 ? timesInto(expm(T.M, from), w0, new Float64Array(size)) : w0,
    spare = new Float64Array(size);
  for (let q = 0; q <= n; q++) {
    y[q] = timeValue(T, kind, w);
    timesInto(E, w, spare);
    [w, spare] = [spare, w];
  }
  return y;
}
// The same response at a few of those times only (`TIME_MARKS` of them, the last one among
// them, and the first if it is not time 0), each [which, value]: straight to the first of
// them and in long steps from there, so with nothing of what timeRun worked out. `other`:
// with expm's other rounding (of the same response as timeRun's).
function timeMarks(T, kind, from, step, n, other) {
  const size = T.size,
    every = Math.max(1, Math.ceil(n / TIME_MARKS)),
    first = n % every,
    w0 = timeStart(T, kind),
    at = from + first * step,
    out = [];
  let v = at > 0 ? timesInto(expm(T.M, at, other), w0, new Float64Array(size)) : w0,
    spare = new Float64Array(size);
  if (at > 0) out.push([first, timeValue(T, kind, v)]);
  if (first + every <= n) {
    const E = expm(T.M, every * step, other);
    for (let q = first + every; q <= n; q += every) {
      timesInto(E, v, spare);
      [v, spare] = [spare, v];
      out.push([q, timeValue(T, kind, v)]);
    }
  }
  return out;
}
// Up to which of its points a response is what the marks say (−1: not even the first; n:
// all of it, `all`), and the most that it is. `tight`: all of it, and to `TIME_TRUST` of
// what it is in the view, with nothing let through as a tail that has died away.
function timeSure(y, marks, floor) {
  // (Where it is no number any more, it has grown beyond them: it ends there, `far`.)
  let n = y.length - 1,
    far = false;
  for (let q = 0; q <= n; q++)
    if (!(y[q] - y[q] === 0)) {
      n = q - 1;
      far = true;
      break;
    }
  let most = 0,
    sure = marks.length && marks[0][0] === 0 ? -1 : 0,
    tight = true,
    q = 0;
  for (const [at, there] of marks) {
    if (at > n) break;
    for (; q <= at; q++) {
      const size = y[q] < 0 ? -y[q] : y[q];
      if (size > most) most = size;
    }
    const off = y[at] < there ? there - y[at] : y[at] - there;
    if (!(off <= TIME_TRUST * most)) {
      tight = false;
      if (!(off <= floor)) return { sure, most, all: false, tight, far: false };
    }
    sure = at;
  }
  for (; q <= n; q++) {
    const size = y[q] < 0 ? -y[q] : y[q];
    if (size > most) most = size;
  }
  return { sure: n, most, all: true, tight, far };
}
// The response of `kind` ("imp", "step" or "ramp") from t0 to t1 at n times, evenly: { t, y,
// why }.
// (Nothing comes out before time 0, nor before the delay is over.)
// A wrong curve is not given. The states are taken from one time to the next with
// exp(M h); what that gives is held against the response worked out another way at a few
// times of the view (`timeMarks`). A closed loop has two sets of state equations that have
// nothing in common, one from its own poles and zeros and one of G and K with the loop
// closed around them (`T.alt`): where the two agree, to `TIME_TRUST` of what the response
// is in the view, that is it. Where they do not, or there is only one, each is held against
// itself with another rounding, and the first that stands is given (the first that does so
// to `TIME_TRUST`, before one that does only as a tail that has died away). Where none does, the
// numbers have run out: from the last time that agreed there are no points (NaN), and what
// is given says so, `why` (the response too, `T.why`, until it is asked for again and all
// is well).
function timePoints(T, kind, t0, t1, n) {
  const t = [],
    y = [],
    start = Math.max(t0, T.tau);
  T.why = "";
  if (t0 < T.tau) {
    t.push(t0, Math.min(t1, T.tau));
    y.push(0, 0);
  }
  if (t1 <= start) return { t: Float64Array.from(t), y: Float64Array.from(y), why: T.why };
  if (T.sim) {
    // (A loop with a delay: read from where it has been followed to.)
    T.sim.extend(t1 - T.tau);
    for (let q = 0; q <= n; q++) {
      const at = start + (q * (t1 - start)) / n;
      t.push(at);
      y.push(T.sim.at(T.pick, kind, at - T.tau));
    }
    return { t: Float64Array.from(t), y: Float64Array.from(y), why: T.why };
  }
  const step = (t1 - start) / n,
    from = start - T.tau,
    // (The most that this response was ever seen to be, by its kind: kept with it.)
    peaks = (T.peaks = T.peaks || {}),
    floor = TIME_FLOOR * (peaks[kind] || 0);
  let got = timeRun(T, kind, from, step, n),
    seen = T.alt ? timeSure(got, timeMarks(T.alt, kind, from, step, n, false), floor) : null;
  if (!seen || !seen.tight) {
    const self = timeSure(got, timeMarks(T, kind, from, step, n, true), floor);
    seen = self;
    if (T.alt && !self.tight) {
      // (The other one, where that is sure of itself; else whichever is so further.)
      const other = timeRun(T.alt, kind, from, step, n),
        its = timeSure(other, timeMarks(T.alt, kind, from, step, n, true), floor);
      if (its.tight || (!self.all && (its.all || its.sure > self.sure))) {
        got = other;
        seen = its;
      }
    }
  }
  for (let q = 0; q <= n; q++) t.push(start + q * step);
  for (let q = seen.sure + 1; q <= n; q++) got[q] = NaN;
  if (!seen.all) T.why = TIME_WHY;
  else {
    if (seen.far) T.why = TIME_FAR;
    if (seen.most > (peaks[kind] || 0)) peaks[kind] = seen.most;
  }
  const all = new Float64Array(y.length + n + 1);
  all.set(y);
  all.set(got, y.length);
  return { t: Float64Array.from(t), y: all, why: T.why };
}

// The loop of G and K (each { z, p, k }) closed, as state equations of both: e = yc − y,
// u = w + K e, y = v + G u, from the input `i` ("yc", "w" or "v") to the output `o` ("y", "e"
// or "u"). As makeTime gives it; `poles` (the closed loop's, as well as they are known) only
// say how long a response takes. null where G or K has no state equations.
function loopSpace(G, K, i, o, poles) {
  const g = stateSpace(G),
    k = stateSpace(K),
    loop = g && k ? 1 + g.D * k.D : 0;
  if (!(Math.abs(loop) > 1e-12 * (1 + Math.abs(g ? g.D * k.D : 0)))) return null;
  const ng = g.n,
    nk = k.n,
    size = 2 + ng + nk,
    row = () => new Float64Array(size),
    ryc = i === "yc" ? 1 : 0,
    rw = i === "w" ? 1 : 0,
    rv = i === "v" ? 1 : 0;
  // Each signal as a row of [what comes in, G's states, K's states].
  const e = row(),
    u = row(),
    y = row();
  e[0] = (ryc - rv - g.D * rw) / loop;
  for (let j = 0; j < ng; j++) e[1 + j] = -g.C[j] / loop;
  for (let j = 0; j < nk; j++) e[1 + ng + j] = (-g.D * k.C[j]) / loop;
  for (let j = 0; j < size; j++) u[j] = k.D * e[j];
  u[0] += rw;
  for (let j = 0; j < nk; j++) u[1 + ng + j] += k.C[j];
  for (let j = 0; j < size; j++) y[j] = g.D * u[j];
  y[0] += rv;
  for (let j = 0; j < ng; j++) y[1 + j] += g.C[j];
  const M = Array.from({ length: size }, row);
  for (let a = 0; a < ng; a++) {
    for (let j = 0; j < size; j++) M[1 + a][j] = g.B[a] * u[j];
    for (let j = 0; j < ng; j++) M[1 + a][1 + j] += g.A[a][j];
  }
  for (let a = 0; a < nk; a++) {
    for (let j = 0; j < size; j++) M[1 + ng + a][j] = k.B[a] * e[j];
    for (let j = 0; j < nk; j++) M[1 + ng + a][1 + ng + j] += k.A[a][j];
  }
  const out = (o === "y" ? y : o === "e" ? e : u).slice();
  evenOutRows(M, out);
  M[size - 1].set(out);
  return Object.assign({ M, out, size, tau: 0, horizons: {}, peaks: {} }, paceOf(poles));
}
// The states of state equations (M of [u, x, ∫y], `out` the row of y) each in a unit of its
// own, a power of 2 (so nothing is rounded), such that the rows and the columns of the
// states' part of M are of like sizes, as `eigenvalues` has it; and then all of them in one
// more, such that what goes into them and what comes out of them are of like sizes too. The
// states of G and K are of what each does by itself: with a loop gain of 1e7 closed around
// them, M had a few entries of 1e5 beside closed loop poles of no more than 5e3, and exp(M t)
// lost its digits over as many doublings as that takes.
function evenOutRows(M, out) {
  const n = M.length - 2;
  const scale = (i, f) => {
    for (let j = 0; j <= n; j++) M[i][j] /= f;
    for (let j = 1; j <= n; j++) M[j][i] *= f;
    out[i] *= f;
  };
  for (let done = false, turns = 0; !done && turns < 100; turns++) {
    done = true;
    for (let i = 1; i <= n; i++) {
      let r = 0,
        c = 0;
      for (let j = 1; j <= n; j++)
        if (j !== i) {
          c += Math.abs(M[j][i]);
          r += Math.abs(M[i][j]);
        }
      if (!c || !r) continue;
      let g = r / 2,
        f = 1;
      const s = c + r;
      while (c < g) {
        f *= 2;
        c *= 4;
      }
      g = r * 2;
      while (c > g) {
        f /= 2;
        c /= 4;
      }
      if ((c + r) / f < 0.95 * s) {
        done = false;
        scale(i, f);
      }
    }
  }
  let into = 0,
    from = 0;
  for (let i = 1; i <= n; i++) {
    into = Math.max(into, Math.abs(M[i][0]));
    from = Math.max(from, Math.abs(out[i]));
  }
  if (into > 0 && from > 0) {
    const f = Math.pow(2, Math.round(Math.log2(into / from) / 2));
    if (Number.isFinite(f) && f > 0) for (let i = 1; i <= n; i++) scale(i, f);
  }
}
const ONE = { z: [], p: [], k: 1, tau: 0 };
// The loop of G with the controller K (1 if none): its parts, and its closed loop's poles.
// Only of rational ones without a delay (else the closed loop is not rational: delayedLoop).
function loopOf(sys, K) {
  sys.loops = sys.loops || new Map();
  if (sys.loops.has(K)) return sys.loops.get(K);
  const G = sys.rational,
    C = K ? K.rational : ONE;
  let loop = null;
  if (G && C && !G.tau && !C.tau && G.z.length <= G.p.length && C.z.length <= C.p.length) {
    const z = G.z.concat(C.z),
      p = G.p.concat(C.p),
      k = G.k * C.k,
      cl = closedLoop(z, p, k);
    if (cl) loop = { G, C, z, p, k, cl };
  }
  sys.loops.set(K, loop);
  return loop;
}
// What the closed loop is from each input to each output: which of G K, G, K and 1 over
// 1 + G K, and its sign.
const ENTRY = {
  y: { yc: ["GK", 1], w: ["G", 1], v: ["1", 1] },
  e: { yc: ["1", 1], w: ["G", -1], v: ["1", -1] },
  u: { yc: ["K", 1], w: ["1", 1], v: ["K", -1] },
};
// The closed loop's response from its own poles (`loop.cl`), as makeTime gives it: of what
// ENTRY says, `what` and `sign`. Its states are of the closed loop's own time scales,
// however large the gain. Where what it is has a part that goes straight through (1 over
// 1 + L, and K or G over it where K or G has as many zeros as poles), it is not made of its
// zeros and poles as they are: next to the poles of L that the loop does not reach, the
// closed loop's poles are those to the last digit, so 1/(1 + L) − 1 was a difference of
// numbers that are the same, and the response to an impulse, which at first is all that
// difference, was wrong there by a thousandth of itself. It is made as 1 − L/(1 + L)
// instead, and K or G after that, as they are in the loop.
function loopTime(loop, what, sign) {
  const { G, C, cl } = loop,
    whole = (zeros, gain) => makeTime(zeros, cl.poles, (sign * gain) / cl.lead, 0);
  if (what === "GK") return whole(loop.z, loop.k);
  const F = what === "G" ? G : what === "K" ? C : ONE,
    past = what === "G" ? C.p : what === "K" ? G.p : loop.p,
    // (Not where L itself goes straight through with a gain that is not small: then
    // 1/(1 + L) is nowhere 1. Nor after a part that is not stable: nothing holds it.)
    through =
      F.z.length === F.p.length &&
      (loop.z.length < loop.p.length || Math.abs(loop.k) < 0.5) &&
      F.p.every((r) => r[0] <= 0);
  if (!through) return whole(F.z.concat(past), F.k);
  // L/(1 + L) with the gain that makes it what it is at frequency 0, from L itself (1 for a
  // loop with an integrator), not the one that the highest coefficients give: the two are
  // the same but for how well the closed loop's poles are known, and 1 less it is at
  // frequency 0 all that is left (the error to a ramp, over a long time).
  let gain = loop.k / cl.lead;
  const none = (roots) => roots.filter((r) => r[0] === 0 && r[1] === 0).length,
    still = (roots) => {
      let ln = 0,
        sign = 1;
      for (const [a, b] of roots) {
        if (a === 0 && b === 0) continue;
        ln += Math.log(Math.hypot(a, b));
        if (b === 0 && a > 0) sign = -sign;
      }
      return [ln, sign];
    };
  if (!none(loop.z) && !none(cl.poles)) {
    const [lz, sz] = still(loop.z),
      [lp, sp] = still(loop.p),
      [lc, sc] = still(cl.poles),
      l0 = none(loop.p) ? Infinity : loop.k * sz * sp * Math.exp(lz - lp),
      t0 = l0 === Infinity ? 1 : l0 / (1 + l0),
      at0 = t0 * sc * sz * Math.exp(lc - lz);
    if (Math.abs(at0 - gain) <= 1e-4 * Math.abs(gain)) gain = at0;
  }
  const T = makeTime(loop.z, cl.poles, gain, 0),
    f = F.p.length ? stateSpace(F) : { n: 0, A: [], B: [], C: [], D: F.k };
  if (!T || !f) return null;
  const n = T.size - 2,
    size = T.size + f.n,
    M = Array.from({ length: size }, () => new Float64Array(size)),
    e = new Float64Array(size),
    out = new Float64Array(size);
  // (e = u − what comes back, as a row of [u, the loop's states, F's states].)
  e[0] = 1 - T.out[0];
  for (let j = 1; j <= n; j++) e[j] = -T.out[j];
  for (let i = 1; i <= n; i++) M[i].set(T.M[i].subarray(0, n + 1));
  for (let a = 0; a < f.n; a++) {
    const row = M[1 + n + a];
    for (let j = 0; j <= n; j++) row[j] = f.B[a] * e[j];
    for (let j = 0; j < f.n; j++) row[1 + n + j] = f.A[a][j];
  }
  for (let j = 0; j <= n; j++) out[j] = sign * f.D * e[j];
  for (let j = 0; j < f.n; j++) out[1 + n + j] = sign * f.C[j];
  M[size - 1].set(out);
  return Object.assign({ M, out, size, tau: 0, horizons: {}, peaks: {} }, paceOf(cl.poles));
}
// What state equations (as makeTime gives them) are at the frequency w: out (jw − A)⁻¹ B
// and what goes straight through, as [re, im]. By elimination, with the largest of a column
// taken for each step.
function spaceAt(T, w) {
  const n = T.size - 2,
    re = [],
    im = [];
  for (let i = 0; i < n; i++) {
    const r = new Float64Array(n + 1),
      m = new Float64Array(n + 1);
    for (let j = 0; j < n; j++) r[j] = -T.M[i + 1][j + 1];
    m[i] = w;
    r[n] = T.M[i + 1][0];
    re.push(r);
    im.push(m);
  }
  for (let c = 0; c < n; c++) {
    let best = c,
      most = -1;
    for (let i = c; i < n; i++) {
      const size = Math.abs(re[i][c]) + Math.abs(im[i][c]);
      if (size > most) {
        most = size;
        best = i;
      }
    }
    if (!(most > 0)) return [NaN, NaN];
    [re[c], re[best]] = [re[best], re[c]];
    [im[c], im[best]] = [im[best], im[c]];
    const pr = re[c],
      pi = im[c],
      d = pr[c] * pr[c] + pi[c] * pi[c];
    for (let i = c + 1; i < n; i++) {
      const xr = re[i],
        xi = im[i];
      if (xr[c] === 0 && xi[c] === 0) continue;
      const fr = (xr[c] * pr[c] + xi[c] * pi[c]) / d,
        fi = (xi[c] * pr[c] - xr[c] * pi[c]) / d;
      for (let j = c + 1; j <= n; j++) {
        xr[j] -= fr * pr[j] - fi * pi[j];
        xi[j] -= fr * pi[j] + fi * pr[j];
      }
    }
  }
  let sr = T.out[0],
    si = 0;
  const xr = new Float64Array(n),
    xi = new Float64Array(n);
  for (let i = n - 1; i >= 0; i--) {
    let ar = re[i][n],
      ai = im[i][n];
    for (let j = i + 1; j < n; j++) {
      ar -= re[i][j] * xr[j] - im[i][j] * xi[j];
      ai -= re[i][j] * xi[j] + im[i][j] * xr[j];
    }
    const pr = re[i][i],
      pi = im[i][i],
      d = pr * pr + pi * pi;
    xr[i] = (ar * pr + ai * pi) / d;
    xi[i] = (ai * pr - ar * pi) / d;
    sr += T.out[i + 1] * xr[i];
    si += T.out[i + 1] * xi[i];
  }
  return [sr, si];
}
// Whether state equations are what they should be: at `FAITH_AT` frequencies from lo to
// hi, what they are (`spaceAt`) is what `want(w)` gives, [re, im], to a millionth of it (of
// one that is next to nothing beside the others, to as much as of one that is 1e−3 of the
// largest).
const FAITH_AT = 8;
function faithful(T, want, lo, hi) {
  const got = [];
  let most = 0;
  for (let i = 0; i < FAITH_AT; i++) {
    const w = lo * Math.pow(hi / lo, i / (FAITH_AT - 1)) * 1.0372,
      [re, im] = want(w),
      [xr, xi] = spaceAt(T, w),
      size = Math.hypot(re, im);
    if (!Number.isFinite(size)) continue;
    most = Math.max(most, size);
    got.push([size, Math.hypot(xr - re, xi - im)]);
  }
  return got.every(([size, off]) => off <= 1e-6 * Math.max(size, 1e-3 * most));
}
// The time response of one of those: as made for makeTime, or null. The open loop's is of
// its own zeros and poles. A closed loop's is made two ways that have nothing in common:
// from the closed loop's own poles (`loopTime`), and, `alt` of that, of G and K as their
// state equations with the loop closed around them (`loopSpace`), which timePoints holds
// the first against. Each has what it is not good at. The poles of a closed loop of an
// order of 20 and more, or with poles that are the same, are not known to many digits. The
// states of G and K can be anything beside what the closed loop does (a gain of 1e7 with a
// pole at 5000 rad/s: exp(M t) of them loses its digits over a long time), and with a large
// gain straight through both, the loop closed around them is a difference of large numbers.
// So each is held against what the loop is at a few frequencies, from G and K themselves
// (`faithful`), and only one that stands is used: the first before the second.
function responseOf(sys, K, key) {
  // (Kept by the controller itself, not by its label: a variable is another transfer
  // function under the same label when another is chosen for it.)
  sys.responsesBy = sys.responsesBy || new Map();
  if (!sys.responsesBy.has(K || null)) sys.responsesBy.set(K || null, new Map());
  sys.responses = sys.responsesBy.get(K || null);
  const id = key;
  if (sys.responses.has(id)) return sys.responses.get(id);
  let T = null;
  // (The open loop's is of it alone: a controller is of the closed loop.)
  if (key === "open") T = sys.time;
  else {
    const loop = loopOf(sys, K),
      [i, o] = key.split(":");
    if (loop) {
      const [what, sign] = ENTRY[o][i];
      const want = (w) => {
        sys.at(w);
        let g = Math.exp(LM),
          gr = g * Math.cos(PH),
          gi = g * Math.sin(PH),
          kr = 1,
          ki = 0;
        if (K) {
          K.at(w);
          g = Math.exp(LM);
          kr = g * Math.cos(PH);
          ki = g * Math.sin(PH);
        }
        const lr = gr * kr - gi * ki,
          li = gr * ki + gi * kr,
          dr = 1 + lr,
          di = li,
          d = dr * dr + di * di;
        const [nr, ni] =
          what === "GK" ? [lr, li] : what === "G" ? [gr, gi] : what === "K" ? [kr, ki] : [1, 0];
        return [(sign * (nr * dr + ni * di)) / d, (sign * (ni * dr - nr * di)) / d];
      };
      // (Across the frequencies of G, of K and of the closed loop.)
      let lo = Infinity,
        hi = 0;
      for (const r of loop.z.concat(loop.p, loop.cl.poles)) {
        const far = Math.hypot(r[0], r[1]);
        if (far > 0) {
          lo = Math.min(lo, far);
          hi = Math.max(hi, far);
        }
      }
      if (!(hi > 0)) lo = hi = 1;
      const stands = (X) => (X && faithful(X, want, lo / 10, hi * 10) ? X : null),
        alt = stands(loopSpace(loop.G, loop.C, i, o, loop.cl.poles));
      T = stands(loopTime(loop, what, sign));
      if (T) T.alt = alt;
      else T = alt;
    } else {
      // (With a delay: followed through time, one run for all that an input gives.)
      const d = delayedLoop(sys, K);
      if (d) {
        const sim = (d.sims[i] = d.sims[i] || makeSim(d.g, d.k, d.tau, i));
        // (The delay that the run has left out: K's before U, G's after what comes in at W.)
        const tau = i === "w" ? (o === "u" ? 0 : d.taus.g) : o === "u" ? d.taus.k : 0;
        T = {
          sim,
          pick: o,
          tau,
          wait: d.tau,
          fast: d.fast,
          least: d.least,
          get grows() {
            return d.grows;
          },
          horizons: {},
        };
      }
    }
  }
  sys.responses.set(id, T);
  return T;
}

// Its responses are no sums of exponentials: the loop is followed through time, G and K
// each as its state equations, and what comes out of one going into the other a delay
// later. One delay, of both together, at G's output, or (for what comes in at W) at K's:
// what is left of each response's own delay is a shift of it (`tau` of what responseOf
// gives). The time step is a whole part of the delay, so what is looked up is at a step;
// across a step what goes into G and into K is a line, for which the states are exact
// (`stepper`), however stiff. A signal can jump at a step (at 0, and a delay later, and
// so on): each has the value before and after it there. Of a unit step coming in; the
// impulse's response is the slope of that (without the impulses in it, as elsewhere), and
// the ramp's the area under it. Between two steps a response is read as the curve through
// its values and slopes at both (so the slope's slope is followed too): it is smooth
// however far the view is zoomed in.
const SIM_MOST = 800000; // steps: as far as a response is followed
// G (as { z, p, k }) as state equations: x' = A x + B u, y = C x + D u.
function stateSpace(R) {
  const T = makeTime(R.z, R.p, R.k, 0);
  if (!T) return null;
  const n = T.size - 2,
    A = [],
    B = new Float64Array(n),
    C = new Float64Array(n);
  for (let i = 0; i < n; i++) {
    A.push(T.M[i + 1].slice(1, n + 1));
    B[i] = T.M[i + 1][0];
    C[i] = T.out[i + 1];
  }
  return { n, A, B, C, D: T.out[0], least: T.least, fast: T.fast, poles: R.p.length };
}
// Over a step h, with an input that goes from u0 to u1 as a line: x → E x + F u0 + H (u1 − u0).
function stepper(S, h) {
  const n = S.n,
    M = Array.from({ length: n + 2 }, () => new Float64Array(n + 2));
  for (let i = 0; i < n; i++) {
    M[i].set(S.A[i]);
    M[i][n] = S.B[i];
  }
  M[n][n + 1] = 1;
  const X = expm(M, h),
    F = new Float64Array(n),
    H = new Float64Array(n);
  for (let i = 0; i < n; i++) {
    F[i] = X[i][n];
    H[i] = X[i][n + 1] / h;
  }
  return { E: X.slice(0, n).map((row) => row.slice(0, n)), F, H };
}
// (`fine`: how many steps to the fastest time constant, `SIM_FINE` unless said: fewer for a
// run that is only shown while a slider moves, `SIM_ROUGH`, which the exact one follows.)
const SIM_FINE = 24,
  SIM_ROUGH = 8;
function makeSim(G, K, tau, input, fine = SIM_FINE) {
  const atK = input === "w",
    ryc = input === "yc" ? 1 : 0,
    rw = input === "w" ? 1 : 0,
    rv = input === "v" ? 1 : 0;
  // (The step: fine enough for the fastest of G and K, a whole part of the delay.)
  const fast = Math.min(G.poles ? G.fast : Infinity, K.poles ? K.fast : Infinity);
  const m = clamp(Math.ceil((fine * tau) / fast) || 16, 1, 2000),
    h = tau / m;
  const sg = stepper(G, h),
    sk = stepper(K, h);
  let xg = new Float64Array(G.n),
    xk = new Float64Array(K.n),
    bg = new Float64Array(G.n),
    bk = new Float64Array(K.n);
  // (What is delayed, G's output or K's, with its slope and its bend: before and after each
  // of the last steps.)
  const ring = m + 1,
    hist = () => [0, 1, 2].map(() => new Float64Array(ring)),
    sL = hist(),
    sR = hist();
  let size = 1024,
    n = 0,
    alive = true;
  // What comes out, Y and U, at each step: [after it: the value, its slope, its bend; the
  // area up to it]. And before each step that a signal can jump at (every delay), in
  // `left`: [the value, its slope, its bend].
  const out = {
    y: [0, 1, 2, 3].map(() => new Float64Array(size)),
    u: [0, 1, 2, 3].map(() => new Float64Array(size)),
  };
  const left = {
    y: [0, 1, 2].map(() => new Float64Array(64)),
    u: [0, 1, 2].map(() => new Float64Array(64)),
  };
  const dot = (c, x) => {
    let s = 0;
    for (let i = 0; i < x.length; i++) s += c[i] * x[i];
    return s;
  };
  // (A part's output with its slope and its bend, into `to`: C x + D u, C (A x + B u) + D u',
  // C (A (A x + B u) + B u') + D u''.)
  const scratch = new Float64Array(Math.max(G.n, K.n));
  const output = (S, x, u, du, ddu, to) => {
    let s0 = S.D * u,
      s1 = S.D * du,
      s2 = S.D * ddu;
    for (let i = 0; i < S.n; i++) scratch[i] = dot(S.A[i], x) + S.B[i] * u;
    for (let i = 0; i < S.n; i++) {
      let av = S.B[i] * du;
      const row = S.A[i];
      for (let j = 0; j < S.n; j++) av += row[j] * scratch[j];
      s0 += S.C[i] * x[i];
      s1 += S.C[i] * scratch[i];
      s2 += S.C[i] * av;
    }
    to[0] = s0;
    to[1] = s1;
    to[2] = s2;
  };
  const move = (st, x, to, u0, u1) => {
    for (let i = 0; i < x.length; i++) to[i] = dot(st.E[i], x) + st.F[i] * u0 + st.H[i] * (u1 - u0);
  };
  // The signals at a time, each [value, slope, bend], from the states there, what the delay
  // gives (d) and what comes in (r: 0 before time 0, then 1).
  const y = new Float64Array(3),
    e = new Float64Array(3),
    u = new Float64Array(3),
    s = new Float64Array(3);
  const signals = (xG, xK, d, r) => {
    if (atK) {
      u[0] = d[0] + rw * r;
      u[1] = d[1];
      u[2] = d[2];
      output(G, xG, u[0], u[1], u[2], y);
      y[0] += rv * r;
      e[0] = ryc * r - y[0];
      e[1] = -y[1];
      e[2] = -y[2];
      output(K, xK, e[0], e[1], e[2], s);
    } else {
      y[0] = d[0] + rv * r;
      y[1] = d[1];
      y[2] = d[2];
      e[0] = ryc * r - y[0];
      e[1] = -y[1];
      e[2] = -y[2];
      output(K, xK, e[0], e[1], e[2], u);
      u[0] += rw * r;
      output(G, xG, u[0], u[1], u[2], s);
    }
  };
  const none = new Float64Array(3),
    d = new Float64Array(3);
  // (At time 0: nothing before it; after it, what the step gives at once.)
  signals(xg, xk, none, 1);
  for (let k = 0; k < 3; k++) {
    sR[k][0] = s[k];
    out.y[k][0] = y[k];
    out.u[k][0] = u[k];
  }
  let e0 = e[0],
    u0 = u[0],
    y0 = y[0],
    dy0 = y[1],
    du0 = u[1];
  const step = () => {
    const at = n + 1,
      back = at - m,
      slot = ((back % ring) + ring) % ring,
      mine = at % ring;
    for (let k = 0; k < 3; k++) d[k] = back >= 0 ? sL[k][slot] : 0;
    // (Before the step's end: what goes in there is known from the delay, for the one of
    // G and K that the delay goes into; then the other.)
    if (atK) {
      move(sg, xg, bg, u0, d[0] + rw);
      move(sk, xk, bk, e0, ryc - (dot(G.C, bg) + G.D * (d[0] + rw) + rv));
    } else {
      const err = ryc - (d[0] + rv);
      move(sk, xk, bk, e0, err);
      move(sg, xg, bg, u0, dot(K.C, bk) + K.D * err + rw);
    }
    [xg, bg] = [bg, xg];
    [xk, bk] = [bk, xk];
    signals(xg, xk, d, 1);
    const yL = y[0],
      uL = u[0],
      dyL = y[1],
      duL = u[1];
    // (A signal can jump only a delay after another did: at every m-th step. There, what
    // it is before the step is kept too.)
    if (at % m === 0) {
      const q = at / m;
      if (q >= left.y[0].length)
        for (const list of [left.y, left.u])
          for (let k = 0; k < 3; k++) {
            const more = new Float64Array(2 * q);
            more.set(list[k]);
            list[k] = more;
          }
      for (let k = 0; k < 3; k++) {
        left.y[k][q] = y[k];
        left.u[k][q] = u[k];
      }
    }
    for (let k = 0; k < 3; k++) sL[k][mine] = s[k];
    for (let k = 0; k < 3; k++) d[k] = back >= 0 ? sR[k][slot] : 0;
    signals(xg, xk, d, 1);
    for (let k = 0; k < 3; k++) sR[k][mine] = s[k];
    if (at >= size) {
      size *= 2;
      for (const list of [out.y, out.u])
        for (let k = 0; k < 4; k++) {
          const more = new Float64Array(size);
          more.set(list[k]);
          list[k] = more;
        }
    }
    for (let k = 0; k < 3; k++) {
      out.y[k][at] = y[k];
      out.u[k][at] = u[k];
    }
    // (The area: of the curve through the values and slopes at the step's two ends.)
    out.y[3][at] = out.y[3][n] + (h / 2) * (y0 + yL) + ((h * h) / 12) * (dy0 - dyL);
    out.u[3][at] = out.u[3][n] + (h / 2) * (u0 + uL) + ((h * h) / 12) * (du0 - duL);
    e0 = e[0];
    u0 = u[0];
    y0 = y[0];
    dy0 = y[1];
    du0 = u[1];
    n = at;
    if (!Number.isFinite(y[0]) || !Number.isFinite(u[0])) alive = false;
  };
  // Past where it was followed to (`SIM_MOST` steps): a response that has come to rest by
  // then stays where it is, so it is said as far as the view goes (the step's response at
  // its last value, the impulse's at 0, the ramp's on along its last slope). One that has
  // not come to rest ends there.
  const rested = {};
  const rest = (name) => {
    if (name in rested) return rested[name];
    if (!alive || n < SIM_MOST) return null;
    const v = out[name][0],
      c = v[n],
      from = Math.floor(n * 0.9),
      by = Math.max(1, Math.floor(n / 20000));
    let scale = Math.abs(c),
      off = 0;
    for (let i = 0; i <= n; i += by) scale = Math.max(scale, Math.abs(v[i]));
    for (let i = from; i <= n; i += Math.max(1, Math.floor(by / 10)))
      off = Math.max(off, Math.abs(v[i] - c));
    return (rested[name] =
      off <= 1e-6 * scale + 1e-300 ? { value: c, area: out[name][3][n], at: n * h } : false);
  };
  return {
    h,
    // (What it was made of: so that another thread can make it too, `askSim` of app.js.)
    made: { G, K, tau, input },
    // (Followed as far as the time t, if it can be.)
    extend(t) {
      const to = Math.min(SIM_MOST, Math.ceil(t / h) + 1);
      while (alive && n < to) step();
    },
    // (Whether it has been followed as far as the time t already, or as far as it goes.)
    reaches(t) {
      return !alive || n >= Math.min(SIM_MOST, Math.ceil(t / h) + 1);
    },
    // The response of `kind` at the output `pick` ("y", "e" or "u") at the time t. Between
    // two steps it is the curve through the values and the slopes at both: smooth at any
    // zoom, and with the jumps and the corners that it has (at a step) where they are.
    // (The error is what is left of the reference.)
    at(pick, kind, t) {
      const x = t / h,
        i = Math.min(Math.floor(x), n - 1),
        f = x - i;
      const name = pick === "u" ? "u" : "y";
      if (t >= 0 && x > n) {
        const r = rest(name);
        if (!r) return NaN;
        const v = kind === "step" ? r.value : kind === "imp" ? 0 : r.area + r.value * (t - r.at);
        return pick === "e" ? (kind === "step" ? ryc : kind === "ramp" ? ryc * t : 0) - v : v;
      }
      if (!(t >= 0) || x > n || i < 0) return NaN;
      const list = out[name],
        j = i + 1,
        jump = j % m === 0,
        q = j / m;
      // (The value and the slope of what is asked for, after step i and before step j.)
      const [value, rate] = kind === "step" ? [0, 1] : kind === "imp" ? [1, 2] : [3, 0];
      const v0 = list[value][i],
        d0 = list[rate][i];
      const v1 = jump && value < 3 ? left[name][value][q] : list[value][j],
        d1 = jump ? left[name][rate][q] : list[rate][j];
      const f2 = f * f,
        f3 = f2 * f;
      const v =
        (2 * f3 - 3 * f2 + 1) * v0 +
        (f3 - 2 * f2 + f) * h * d0 +
        (3 * f2 - 2 * f3) * v1 +
        (f3 - f2) * h * d1;
      return pick === "e" ? (kind === "step" ? ryc : kind === "ramp" ? ryc * t : 0) - v : v;
    },
  };
}
// The loop of G with the controller K, of which one has a delay: what makeSim needs.
function delayedLoop(sys, K) {
  sys.delayed = sys.delayed || new Map();
  if (sys.delayed.has(K)) return sys.delayed.get(K);
  const G = sys.rational,
    C = K ? K.rational : ONE;
  let loop = null;
  if (G && C && G.tau + C.tau > 0) {
    const g = stateSpace(G),
      k = stateSpace(C);
    if (g && k) {
      const tau = G.tau + C.tau;
      loop = {
        g,
        k,
        tau,
        taus: { g: G.tau, k: C.tau },
        sims: {},
        fast: Math.min(tau, g.poles ? g.fast : Infinity, k.poles ? k.fast : Infinity),
        least: Math.max(20 * tau, g.poles ? g.least : 0, k.poles ? k.least : 0),
        // (Whether it is stable says how far a response is followed to find how long it
        // takes: worked out when that is asked, a millisecond, not with every value of a
        // slider that is moved.)
        get grows() {
          const L = zpkSystem(
            {
              zeros: G.z.concat(C.z),
              poles: G.p.concat(C.p),
              gain: G.k * C.k,
              delay: G.tau + C.tau,
            },
            true,
          );
          const grows = (L ? closedLoopStable(finish(L)) : null) === true ? 0 : 1;
          Object.defineProperty(this, "grows", { value: grows });
          return grows;
        },
      };
    }
  }
  sys.delayed.set(K, loop);
  return loop;
}
// Of a unity negative feedback loop with the transfer function as its loop gain. For a
// rational one: whether all roots of D(s) + gain N(s) are in the left half plane. For one
// with a delay: by Nyquist's criterion, from how often 1 + L(jw) goes around the origin
// (not worked out with a pole on the imaginary axis). Nothing, if it is not known.
// (It also notes how often the Nyquist curve goes around −1 clockwise, `sys.around`: as many
// times as the closed loop has more poles in the right half plane than the open one. null
// where that is not known, or the curve goes through −1.)
function closedLoopStable(sys) {
  const R = sys.rational;
  sys.around = null;
  sys.least = null;
  if (!R) return null;
  if (!R.tau) {
    if (!R.p.length && !R.z.length) {
      if (R.k !== -1) sys.around = 0;
      return R.k !== -1;
    }
    const L = sys.locus,
      r = L && solveLocus(L, 1, null);
    if (!r) return null;
    let worst = -Infinity,
      right = 0,
      on = false;
    for (let i = 0; i < L.n; i++) {
      const c = r.re[i] / (Math.hypot(r.re[i], r.im[i]) || 1);
      // (The pole of the closed loop that is damped the least: how near the loop is to not
      // being stable.)
      if (c > worst) sys.least = { re: r.re[i], im: Math.abs(r.im[i]), damping: -c };
      worst = Math.max(worst, c);
      if (Math.abs(c) <= 1e-9) on = true;
      else if (c > 0) right++;
    }
    if (!on) sys.around = right - facts(sys).unstable;
    return worst < -1e-9;
  }
  // With a delay: by Nyquist's criterion, from how often 1 + L goes around 0 as the
  // frequency goes from none to endless. A pole at 0 (an integrator) is gone around on its
  // right, as the criterion has it: a quarter turn of L for each, at an endless gain, from
  // where L is real. (Other poles on the imaginary axis: not known.)
  let unstable = 0,
    origin = 0,
    turn = R.k < 0 ? Math.PI : 0;
  for (const [a, b] of R.p) {
    const far = Math.hypot(a, b);
    if (far === 0) {
      origin++;
      continue;
    }
    if (Math.abs(a) <= 1e-9 * far) return null;
    if (a > 0) unstable++;
    turn -= Math.atan2(-b, -a);
  }
  for (const [a, b] of R.z) {
    if (a === 0 && b === 0) origin--;
    else turn += Math.atan2(-b, -a);
  }
  const arg = (u) => {
    sys.at(Math.exp(u));
    const r = Math.exp(LM);
    return Math.atan2(r * Math.sin(PH), 1 + r * Math.cos(PH));
  };
  const wrap = (d) => d - TAU * Math.round(d / TAU);
  let total = 0,
    count = 0;
  const add = (ua, a, ub, b, depth) => {
    const d = wrap(b - a);
    if (Math.abs(d) > 0.3 && depth < 40 && count++ < 400000) {
      const um = (ua + ub) / 2,
        m = arg(um);
      add(ua, a, um, m, depth + 1);
      add(um, m, ub, b, depth + 1);
    } else total += d;
  };
  const u0 = Math.log(sys.span[0]) - 18,
    u1 = Math.log(sys.span[1]) + 12,
    n = 3000;
  let prev = arg(u0);
  // (From no frequency at all, where L is real, to the lowest one here: about the poles at
  // 0, if it has more of those than zeros there, from the sign that L has without them.)
  if (origin > 0) {
    const from = Math.cos(turn) < 0 ? Math.PI : 0,
      to = from - (origin * Math.PI) / 2;
    total += to - from + wrap(prev - to);
  } else total += wrap(prev - (Math.cos(prev) < 0 ? Math.PI : 0));
  for (let i = 1; i <= n; i++) {
    const u = u0 + ((u1 - u0) * i) / n,
      a = arg(u);
    add(u - (u1 - u0) / n, prev, u, a, 0);
    prev = a;
  }
  sys.at(Math.exp(u1));
  if (!(LM < -0.05)) return null; // (not small at the top: it goes around without end)
  const turns = total / Math.PI;
  if (!Number.isFinite(turns) || Math.abs(turns - Math.round(turns)) > 0.1) return null;
  sys.around = -Math.round(turns);
  return unstable - Math.round(turns) === 0;
}
// The most that the sensitivity S = 1 / (1 + L) and the complementary one T = L / (1 + L) of
// the closed loop are over all frequencies, each with its frequency: their H∞ norms, if the
// closed loop is stable (and without end if it is not). 1 over that of S is how near the
// Nyquist curve comes to −1. null where the closed loop is not known.
// (How many steps a top is first looked at with, and how near the highest, in nepers, one
// then is to be looked at all the way.)
const PEAK_FIRST = 14,
  PEAK_NEAR = 0.3;
function loopPeaks(sys) {
  if (sys.stable === null) return null;
  if (sys.stable === false)
    return { s: { value: Infinity, w: NaN }, t: { value: Infinity, w: NaN } };
  // (A peak is by a pole of the closed loop: those frequencies are among the ones looked at.)
  const near = [...sys.crit];
  const L = sys.locus && !sys.locus.tau ? sys.locus : null,
    r = L && solveLocus(L, 1, null);
  if (r)
    for (let i = 0; i < L.n; i++) {
      const w = Math.hypot(r.re[i], r.im[i]);
      if (w > 0 && Number.isFinite(w)) near.push(w, Math.abs(r.im[i]) || w);
    }
  const us = grid(
      sys.span[0] * 1e-6,
      sys.span[1] * 1e6,
      6000,
      near.filter((w) => w > 0),
    ),
    n = us.length;
  // (In dB, so that a sharp peak is one to look for as well as a wide one. Both of what L is
  // at a frequency: [of S, of T].)
  const both = [0, 0];
  const sizes = (u) => {
    sys.at(Math.exp(u));
    if (!Number.isFinite(LM)) {
      both[0] = LM > 0 ? -Infinity : 0;
      both[1] = LM > 0 ? 0 : -Infinity;
      return both;
    }
    const g = Math.exp(LM),
      re = 1 + g * Math.cos(PH),
      im = g * Math.sin(PH),
      d = 0.5 * Math.log(re * re + im * im);
    both[0] = -d;
    both[1] = LM - d;
    return both;
  };
  // (L at each frequency once, for the two.)
  const vs = new Float64Array(n),
    vt = new Float64Array(n);
  for (let i = 0; i < n; i++) {
    sizes(us[i]);
    vs[i] = both[0];
    vt[i] = both[1];
  }
  const out = {};
  for (const which of ["s", "t"]) {
    const k = which === "s" ? 0 : 1,
      v = k ? vt : vs,
      size = (u) => sizes(u)[k];
    let best = 0;
    for (let i = 1; i < n; i++) if (v[i] > v[best]) best = i;
    let top = v[best],
      at = us[best];
    // (Every top is looked at more closely: the highest may be a narrow one. First roughly,
    // `PEAK_FIRST` steps, which says what it is but for one far narrower than the grid; then
    // all the way, those that may be the highest: one with a delay has no end of tops that
    // are not, where its gain is small.)
    const tops = [];
    for (let i = 1; i < n - 1; i++) {
      if (!(v[i] >= v[i - 1] && v[i] >= v[i + 1]) || v[i] < top - 3) continue;
      let lo = us[i - 1],
        hi = us[i + 1];
      for (let j = 0; j < PEAK_FIRST; j++) {
        const p = lo + (hi - lo) / 3,
          q = hi - (hi - lo) / 3;
        if (size(p) < size(q)) lo = p;
        else hi = q;
      }
      tops.push({ lo, hi, here: size((lo + hi) / 2) });
    }
    const most = tops.reduce((m, o) => Math.max(m, o.here), top);
    for (const o of tops) {
      if (o.here < most - PEAK_NEAR) continue;
      let { lo, hi } = o;
      for (let j = PEAK_FIRST; j < 80; j++) {
        const p = lo + (hi - lo) / 3,
          q = hi - (hi - lo) / 3;
        if (size(p) < size(q)) lo = p;
        else hi = q;
      }
      const u = (lo + hi) / 2,
        here = size(u);
      if (here > top) {
        top = here;
        at = u;
      }
    }
    out[which] = {
      value: Math.exp(top),
      w:
        best === 0 && at === us[0]
          ? 0
          : best === n - 1 && at === us[n - 1]
            ? Infinity
            : Math.exp(at),
    };
  }
  return out;
}
// The sensitivity S = 1 / (1 + L) and the complementary sensitivity T = L / (1 + L) of a
// unity negative feedback loop with the transfer function as its loop gain L: { s, t }, each
// a system as the transfer functions are. Of a rational L = k N / D, they are rational too,
// S = D / (D + k N) and T = k N / (D + k N), whose poles are those of the closed loop (as the
// root locus finds them, at the gain 1): their curves are then as exact as L's. Of one with
// a delay, or sent as samples, they are samples of what they are, read between.
function sensOf(sys) {
  if (sys.sens !== undefined) return sys.sens;
  const R = sys.rational;
  let pair = null;
  const cl = R && !R.tau && closedLoop(R.z, R.p, R.k);
  if (cl) {
    const make = (zeros, gain) => {
      const x = zpkSystem({ zeros, poles: cl.poles, gain }, true);
      return x && finish(x);
    };
    const S = make(R.p, 1 / cl.lead),
      T = make(R.z, R.k / cl.lead);
    // (Checked against what they are, from L itself: else, as samples.)
    const ok =
      S &&
      T &&
      agrees(sys, (w) => {
        sys.at(w);
        const g = Math.exp(LM),
          re = 1 + g * Math.cos(PH),
          im = g * Math.sin(PH),
          d = re * re + im * im;
        const gr = g * Math.cos(PH),
          gi = g * Math.sin(PH);
        return [
          [re / d, -im / d, S],
          [(gr * re + gi * im) / d, (gi * re - gr * im) / d, T],
        ];
      });
    if (ok) pair = { s: S, t: T };
  }
  if (!pair) {
    // (The phase of 1 + L followed from one frequency to the next, so that it does not jump.)
    const us = grid(
      sys.span[0] / Math.min(sys.reach[0], 1e4),
      sys.span[1] * Math.min(sys.reach[1], 1e4),
      8000,
      sys.crit,
    );
    const w = [],
      ms = [],
      ps = [],
      mt = [],
      pt = [],
      turned = [];
    let turn = 0,
      last = null;
    for (const u of us) {
      sys.at(Math.exp(u));
      if (!Number.isFinite(LM) || !Number.isFinite(PH)) continue;
      const g = Math.exp(LM),
        re = 1 + g * Math.cos(PH),
        im = g * Math.sin(PH),
        size = Math.hypot(re, im);
      if (!(size > 0)) continue;
      let a = Math.atan2(im, re);
      if (last !== null) turn += TAU * Math.round((last - a) / TAU);
      last = a;
      a += turn;
      w.push(Math.exp(u));
      ms.push(1 / size);
      ps.push(-a);
      mt.push(g / size);
      pt.push(PH - a);
      turned.push(a);
    }
    const S = sampledSystem({ w, mag: ms, phase: ps, span: sys.span }),
      T = sampledSystem({ w, mag: mt, phase: pt, span: sys.span });
    if (S && T) {
      pair = { s: finish(S), t: finish(T) };
      // Beyond the samples the two are said from L itself, so their curves have no end: the
      // phase of 1 + L there is the one nearest to what it was at the last sample (L goes
      // to nothing or grows without end out there, and 1 + L turns no further).
      const lo = w[0],
        hi = w[w.length - 1],
        aLo = turned[0],
        aHi = turned[turned.length - 1];
      const beyond = (X, isT) => {
        const within = X.at;
        X.at = (v) => {
          if (v >= lo && v <= hi) {
            within(v);
            return;
          }
          sys.at(v);
          const lm = LM,
            ph = PH;
          if (!(v > 0) || !Number.isFinite(ph) || Number.isNaN(lm)) {
            LM = NaN;
            PH = NaN;
            return;
          }
          // (ln |1 + L| and its angle: also where |L| is too large or too small to add to 1.)
          let size, a;
          if (lm > 30) {
            size = lm;
            a = ph;
          } else if (lm < -30) {
            const g = Math.exp(lm);
            size = g * Math.cos(ph);
            a = g * Math.sin(ph);
          } else {
            const g = Math.exp(lm),
              re = 1 + g * Math.cos(ph),
              im = g * Math.sin(ph);
            size = Math.log(Math.hypot(re, im));
            a = Math.atan2(im, re);
          }
          const ref = v < lo ? aLo : aHi;
          a += TAU * Math.round((ref - a) / TAU);
          if (isT) {
            LM = lm - size;
            PH = ph - a;
          } else {
            LM = -size;
            PH = -a;
          }
        };
      };
      beyond(pair.s, false);
      beyond(pair.t, true);
    }
  }
  return (sys.sens = pair);
}
// The poles of a unity negative feedback loop with the loop gain L = k N(s) / D(s) (zeros z,
// poles p), the roots of D + k N, are not found from the coefficients of that polynomial:
// of a loop of a high order, those say too little about its roots. They are the eigenvalues
// of the closed loop's state matrix instead, of L as first and second order parts one after
// another (as its time response has it), each then made exact on 1 + L(s) = 0 itself (by
// Newton's method, with L as its factors). { poles, lead }: `lead` is the highest coefficient
// of D + k N (D's is 1). null of one that is not proper, or that is nothing but -1.
function closedLoop(z, p, k) {
  if (z.length > p.length || !Number.isFinite(k)) return null;
  // (Only as many zeros as poles change the highest coefficient, and can take it away. With
  // fewer it is 1 whatever the gain, which as the gain of the factors is easily 1e12.)
  const lead = 1 + (z.length === p.length ? k : 0);
  if (z.length === p.length && !(Math.abs(lead) > 1e-12 * (1 + Math.abs(k)))) return null;
  let roots = null;
  const T = makeTime(z, p, k, 0);
  if (T) {
    const n = T.size - 2,
      D = T.out[0],
      A = [];
    for (let i = 1; i <= n; i++)
      A.push(
        Float64Array.from(
          { length: n },
          (_, j) => T.M[i][j + 1] - (T.M[i][0] * T.out[j + 1]) / (1 + D),
        ),
      );
    roots = n ? eigenvalues(A) : [];
  }
  if (!roots) {
    const L = makeLocus(z, p, k),
      r = L && solveLocus(L, 1, null);
    if (r) roots = Array.from(r.re, (re, i) => [re, r.im[i]]);
  }
  if (!roots || roots.length !== p.length) return null;
  // Roots at 0. Where the lowest coefficients of D and of k N take each other away (as in
  // G − H of two that are the same at low frequencies, or 1 − T of a loop with an
  // integrator), D + k N has roots at 0 that as numbers come out as small ones about it,
  // a pair of ±1e−8 for two: wrong where the frequency is lower than that, and taken for
  // frequencies of the system. As many of its smallest roots are 0 as it has lowest
  // coefficients that are nothing but rounding (a few times 2e−16 for each root, of what
  // they are the rest of: 1e−13 of it is a root, as of (1 + 1e−13)/(s − 1) closed).
  const low = (roots) => {
    const c = [1, 0, 0, 0],
      ci = [0, 0, 0, 0],
      size = [1, 0, 0, 0];
    for (const [a, b] of roots) {
      const far = Math.hypot(a, b);
      for (let j = 3; j >= 0; j--) {
        const below = j ? c[j - 1] : 0,
          belowI = j ? ci[j - 1] : 0,
          re = below - (c[j] * a - ci[j] * b);
        ci[j] = belowI - (c[j] * b + ci[j] * a);
        c[j] = re;
        size[j] = (j ? size[j - 1] : 0) + size[j] * far;
      }
    }
    return { c, size };
  };
  const dl = low(p),
    nl = low(z);
  let none = 0;
  const rest = (j) => dl.size[j] + Math.abs(k) * nl.size[j];
  while (
    none < Math.min(4, p.length) &&
    Number.isFinite(rest(none)) &&
    Math.abs(dl.c[none] + k * nl.c[none]) <= 8 * (p.length + 1) * Number.EPSILON * rest(none)
  )
    none++;
  if (none) {
    roots = roots.slice().sort((a, b) => Math.hypot(a[0], a[1]) - Math.hypot(b[0], b[1]));
    for (let i = 0; i < none; i++) roots[i] = [0, 0];
  }
  // Each made exact (`polish`). One that stands apart from the others and moves little is
  // taken as it comes. One that moves far is taken too, if it has come to rest on a root
  // (`sure`) that no other has come to: of a loop of a high order with a very large gain the
  // eigenvalues are off by a tenth of themselves, and where they move to is right. Not
  // taken, each left as it was: those of several that end in one place. They were nearly
  // the same (a closed loop with three poles in one place: together those are right, their
  // sum and their products, and each moved by itself to where 1 + L is least would not be),
  // or two went to the same root and another root would be without one.
  // A pair stays a pair: the one below is the one above, mirrored; a real one stays real.
  const tops = [],
    step = rootStep(z, p, k);
  for (const r of roots) {
    if (r[1] < 0) continue;
    if (Math.abs(r[1]) <= 1e-10 * Math.hypot(r[0], r[1])) r[1] = 0;
    const top = { r, q: r, near: true, sure: false };
    tops.push(top);
    if (r[0] === 0 && r[1] === 0) continue;
    let apart = Infinity;
    for (const o of roots)
      if (o !== r && (o[0] !== r[0] || o[1] !== -r[1]))
        apart = Math.min(apart, Math.hypot(o[0] - r[0], o[1] - r[1]));
    const got = polished(r, z, p, k, step);
    if (r[1] === 0) got.root[1] = 0;
    // (One of a pair that ends on the real axis is not where a root is.)
    if (r[1] > 0 && !(got.root[1] > 0)) {
      top.near = false;
      continue;
    }
    top.q = got.root;
    top.sure = got.sure;
    top.near = Math.hypot(top.q[0] - r[0], top.q[1] - r[1]) <= 1e-3 * apart;
  }
  for (const a of tops) {
    if (a.near) continue;
    let alone = a.sure;
    for (const b of tops)
      if (b !== a && Math.hypot(a.q[0] - b.q[0], a.q[1] - b.q[1]) <= 1e-6 * Math.hypot(...a.q))
        alone = false;
    a.keep = !alone;
  }
  // (Those left as they were, far from where they would move to, are no roots: found
  // together, each kept off the others.)
  if (tops.some((a) => a.keep)) {
    const found = rootsTogether(tops, z, p, k);
    if (found) return found.length === p.length ? { poles: found, lead } : null;
  }
  const poles = [];
  for (const { r, q, keep } of tops) {
    const [x, y] = keep ? r : q;
    if (y > 0) poles.push([x, y], [x, -y]);
    else poles.push([x, 0]);
  }
  if (poles.length !== p.length) return null;
  return { poles, lead };
}
// A root of D + k N (D and N the polynomials of the poles and of the zeros of L: the roots
// of 1 + L) made exact, from where it is nearly: Newton's steps on that polynomial, as its
// factors, as long as they make it smaller. Not on 1 + L itself: where the loop gain is next
// to nothing (far above its bandwidth), a pole of the closed loop is a pole of L to the last
// digit, 1 + L is 1 or without end all around it, and a step of Newton's on that leads far
// away (the closed loop of a system of order 30 had poles of 4e6 so). The polynomial has no
// poles: there the step is onto the pole of L, which is the root.
// (With F = D (1 + L): F / F' = (1 + L) / (Σ 1/(s − p) + L Σ 1/(s − z)); and the logarithm of
// |F|, as no product of thirty factors is to be relied on.)
function polish(r, z, p, k) {
  return polished(r, z, p, k).root;
}
// Newton's step on D + k N at a point: `at(re, im)` works out F / F' there (`sr`, `si`) and
// ln |F| (`size`); false where there is none.
function rootStep(z, p, k) {
  const lk = Math.log(Math.abs(k)),
    turn = k < 0 ? Math.PI : 0;
  const S = {
    size: 0,
    sr: 0,
    si: 0,
    at(re, im) {
      let lr = lk,
        li = turn,
        ld = 0,
        pr = 0,
        pi = 0,
        zr = 0,
        zi = 0;
      for (const [a, b] of p) {
        const x = re - a,
          y = im - b,
          m = x * x + y * y;
        if (m === 0) return false;
        const l = 0.5 * Math.log(m);
        ld += l;
        lr -= l;
        li -= Math.atan2(y, x);
        pr += x / m;
        pi -= y / m;
      }
      for (const [a, b] of z) {
        const x = re - a,
          y = im - b,
          m = x * x + y * y;
        if (m === 0) return false;
        lr += 0.5 * Math.log(m);
        li += Math.atan2(y, x);
        zr += x / m;
        zi -= y / m;
      }
      // (1 + L) / (P + L Z), or with a large L (1 / L + 1) / (P / L + Z).
      const large = lr > 0,
        g = Math.exp(large ? -lr : lr),
        cr = g * Math.cos(li),
        ci = g * Math.sin(large ? -li : li),
        nr = 1 + cr,
        ni = ci;
      const [ar, ai, br, bi] = large ? [zr, zi, pr, pi] : [pr, pi, zr, zi],
        dr = ar + cr * br - ci * bi,
        di = ai + cr * bi + ci * br,
        d = dr * dr + di * di;
      S.size = ld + (large ? lr : 0) + Math.log(Math.hypot(nr, ni));
      if (!(d > 0) || !Number.isFinite(d)) return false;
      S.sr = (nr * dr + ni * di) / d;
      S.si = (ni * dr - nr * di) / d;
      return Number.isFinite(S.sr) && Number.isFinite(S.si);
    },
  };
  return S;
}
// { root, sure }: `sure` where it has come to rest, the step that would be next no more than
// rounding (at a root that is one of several in one place it never is).
function polished(r, z, p, k, S) {
  S = S || rootStep(z, p, k);
  let [re, im] = r,
    left = Infinity;
  if (!S.at(re, im)) return { root: [re, im], sure: false };
  for (let i = 0; i < 40; i++) {
    const was = S.size,
      br = S.sr,
      bi = S.si;
    left = Math.hypot(br, bi);
    if (!S.at(re - br, im - bi) || !(S.size < was)) break;
    re -= br;
    im -= bi;
    if (left <= 1e-15 * Math.hypot(re, im)) break;
  }
  return { root: [re, im], sure: left <= 1e-11 * Math.hypot(re, im) };
}
// The roots of D + k N that the eigenvalues did not lead to (`keep` of `tops`, as closedLoop
// has them: each the one of a pair above the real axis, or a real one), found together: each
// takes Newton's step as if the others, where they are now, were roots already and taken
// out of the polynomial (Aberth's way), so no two come to the same root; the ones that are
// known stay. Each by itself, pairs too, and a little off the real axis at first: two real
// roots can be where the eigenvalues said a pair. All the roots, as closedLoop gives them,
// if each of those then rests on a root of its own; null if not.
function rootsTogether(tops, z, p, k) {
  const S = rootStep(z, p, k),
    known = [],
    free = [];
  let scale = 0;
  for (const { r, q, keep } of tops) {
    const [x, y] = keep ? r : q;
    scale = Math.max(scale, Math.hypot(x, y));
    for (const at of y > 0
      ? [
          [x, y],
          [x, -y],
        ]
      : [[x, 0]])
      if (keep) free.push([at[0], at[1] + 1e-3 * (free.length + 1) * (Math.hypot(x, y) || 1)]);
      else known.push(at);
  }
  if (free.length > 12) return null;
  for (let turn = 0; turn < 200; turn++) {
    let most = 0;
    for (const x of free) {
      if (!S.at(x[0], x[1])) {
        x[0] += 1e-6 * scale;
        most = 1;
        continue;
      }
      // (Newton's step N, then N / (1 − N Σ 1/(x − other)).)
      let ar = 0,
        ai = 0;
      for (const o of known.concat(free)) {
        if (o === x) continue;
        const dx = x[0] - o[0],
          dy = x[1] - o[1],
          m = dx * dx + dy * dy;
        if (m === 0) continue;
        ar += dx / m;
        ai -= dy / m;
      }
      const nr = S.sr,
        ni = S.si,
        dr = 1 - (nr * ar - ni * ai),
        di = -(nr * ai + ni * ar),
        d = dr * dr + di * di;
      if (!(d > 0)) continue;
      const wr = (nr * dr + ni * di) / d,
        wi = (ni * dr - nr * di) / d;
      x[0] -= wr;
      x[1] -= wi;
      most = Math.max(most, Math.hypot(wr, wi) / (Math.hypot(x[0], x[1]) || scale));
    }
    if (!(most > 1e-13)) break;
    if (!Number.isFinite(most)) return null;
  }
  // (Real ones, and one of each pair: each made exact by itself, and on a root of its own.)
  const got = [];
  for (const x of free) {
    const real = Math.abs(x[1]) <= 1e-7 * Math.hypot(x[0], x[1]);
    if (!real && x[1] < 0) continue;
    const { root, sure } = polished([x[0], real ? 0 : x[1]], z, p, k, S);
    if (!sure || (!real && !(root[1] > 0))) return null;
    got.push(root);
  }
  const all = known.filter((x) => x[1] >= 0).concat(got),
    poles = [];
  for (const a of got)
    for (const b of all)
      if (b !== a && Math.hypot(a[0] - b[0], a[1] - b[1]) <= 1e-6 * Math.hypot(a[0], a[1]))
        return null;
  for (const [x, y] of all) {
    if (y > 0) poles.push([x, y], [x, -y]);
    else poles.push([x, 0]);
  }
  return poles;
}
// The eigenvalues of a real square matrix (rows of Float64Array): balanced, brought to upper
// Hessenberg form, then the shifted QR algorithm (as in Numerical Recipes: balanc, elmhes,
// hqr). As [re, im]; null if it does not come to an end.
function eigenvalues(A) {
  const n = A.length,
    a = [null];
  for (let i = 0; i < n; i++) {
    const row = new Float64Array(n + 1);
    row.set(A[i], 1);
    a.push(row);
  }
  // Balanced: rows and columns of like sizes, by powers of 2.
  for (let done = false, turns = 0; !done && turns < 100; turns++) {
    done = true;
    for (let i = 1; i <= n; i++) {
      let r = 0,
        c = 0;
      for (let j = 1; j <= n; j++)
        if (j !== i) {
          c += Math.abs(a[j][i]);
          r += Math.abs(a[i][j]);
        }
      if (!c || !r) continue;
      let g = r / 2,
        f = 1;
      const s = c + r;
      while (c < g) {
        f *= 2;
        c *= 4;
      }
      g = r * 2;
      while (c > g) {
        f /= 2;
        c /= 4;
      }
      if ((c + r) / f < 0.95 * s) {
        done = false;
        for (let j = 1; j <= n; j++) a[i][j] /= f;
        for (let j = 1; j <= n; j++) a[j][i] *= f;
      }
    }
  }
  // Upper Hessenberg, by eliminations with pivoting.
  for (let m = 2; m < n; m++) {
    let x = 0,
      i = m;
    for (let j = m; j <= n; j++)
      if (Math.abs(a[j][m - 1]) > Math.abs(x)) {
        x = a[j][m - 1];
        i = j;
      }
    if (i !== m) {
      for (let j = m - 1; j <= n; j++) {
        const t = a[i][j];
        a[i][j] = a[m][j];
        a[m][j] = t;
      }
      for (let j = 1; j <= n; j++) {
        const t = a[j][i];
        a[j][i] = a[j][m];
        a[j][m] = t;
      }
    }
    if (x)
      for (i = m + 1; i <= n; i++) {
        let y = a[i][m - 1];
        if (!y) continue;
        y /= x;
        a[i][m - 1] = y;
        for (let j = m; j <= n; j++) a[i][j] -= y * a[m][j];
        for (let j = 1; j <= n; j++) a[j][m] += y * a[j][i];
      }
  }
  for (let i = 3; i <= n; i++) for (let j = 1; j < i - 1; j++) a[i][j] = 0;
  // The QR algorithm, with double shifts.
  const wr = new Float64Array(n + 1),
    wi = new Float64Array(n + 1),
    sign = (u, v) => (v >= 0 ? Math.abs(u) : -Math.abs(u));
  let anorm = 0;
  for (let i = 1; i <= n; i++)
    for (let j = Math.max(i - 1, 1); j <= n; j++) anorm += Math.abs(a[i][j]);
  let nn = n,
    t = 0;
  while (nn >= 1) {
    let its = 0,
      l;
    do {
      for (l = nn; l >= 2; l--) {
        let s = Math.abs(a[l - 1][l - 1]) + Math.abs(a[l][l]);
        if (s === 0) s = anorm;
        if (Math.abs(a[l][l - 1]) + s === s) {
          a[l][l - 1] = 0;
          break;
        }
      }
      let x = a[nn][nn];
      if (l === nn) {
        wr[nn] = x + t;
        wi[nn--] = 0;
      } else {
        let y = a[nn - 1][nn - 1],
          w = a[nn][nn - 1] * a[nn - 1][nn];
        if (l === nn - 1) {
          const p = 0.5 * (y - x),
            q = p * p + w;
          let z = Math.sqrt(Math.abs(q));
          x += t;
          if (q >= 0) {
            z = p + sign(z, p);
            wr[nn - 1] = wr[nn] = x + z;
            if (z) wr[nn] = x - w / z;
            wi[nn - 1] = wi[nn] = 0;
          } else {
            wr[nn - 1] = wr[nn] = x + p;
            wi[nn - 1] = -(wi[nn] = z);
          }
          nn -= 2;
        } else {
          if (its === 60) return null;
          if (its === 10 || its === 20) {
            t += x;
            for (let i = 1; i <= nn; i++) a[i][i] -= x;
            const s = Math.abs(a[nn][nn - 1]) + Math.abs(a[nn - 1][nn - 2]);
            y = x = 0.75 * s;
            w = -0.4375 * s * s;
          }
          ++its;
          let m,
            p = 0,
            q = 0,
            r = 0,
            z = 0;
          for (m = nn - 2; m >= l; m--) {
            z = a[m][m];
            r = x - z;
            let s = y - z;
            p = (r * s - w) / a[m + 1][m] + a[m][m + 1];
            q = a[m + 1][m + 1] - z - r - s;
            r = a[m + 2][m + 1];
            s = Math.abs(p) + Math.abs(q) + Math.abs(r);
            p /= s;
            q /= s;
            r /= s;
            if (m === l) break;
            const u = Math.abs(a[m][m - 1]) * (Math.abs(q) + Math.abs(r));
            const v =
              Math.abs(p) * (Math.abs(a[m - 1][m - 1]) + Math.abs(z) + Math.abs(a[m + 1][m + 1]));
            if (u + v === v) break;
          }
          for (let i = m + 2; i <= nn; i++) {
            a[i][i - 2] = 0;
            if (i !== m + 2) a[i][i - 3] = 0;
          }
          for (let k = m; k <= nn - 1; k++) {
            if (k !== m) {
              p = a[k][k - 1];
              q = a[k + 1][k - 1];
              r = 0;
              if (k !== nn - 1) r = a[k + 2][k - 1];
              if ((x = Math.abs(p) + Math.abs(q) + Math.abs(r)) !== 0) {
                p /= x;
                q /= x;
                r /= x;
              }
            }
            const s = sign(Math.sqrt(p * p + q * q + r * r), p);
            if (s !== 0) {
              if (k === m) {
                if (l !== m) a[k][k - 1] = -a[k][k - 1];
              } else a[k][k - 1] = -s * x;
              p += s;
              x = p / s;
              y = q / s;
              z = r / s;
              q /= p;
              r /= p;
              for (let j = k; j <= nn; j++) {
                p = a[k][j] + q * a[k + 1][j];
                if (k !== nn - 1) {
                  p += r * a[k + 2][j];
                  a[k + 2][j] -= p * z;
                }
                a[k + 1][j] -= p * y;
                a[k][j] -= p * x;
              }
              const mmin = nn < k + 3 ? nn : k + 3;
              for (let i = l; i <= mmin; i++) {
                p = x * a[i][k] + y * a[i][k + 1];
                if (k !== nn - 1) {
                  p += z * a[i][k + 2];
                  a[i][k + 2] -= p * r;
                }
                a[i][k + 1] -= p * q;
                a[i][k] -= p;
              }
            }
          }
        }
      }
    } while (l < nn - 1);
  }
  const out = [];
  for (let i = 1; i <= n; i++) {
    if (!Number.isFinite(wr[i]) || !Number.isFinite(wi[i])) return null;
    out.push([wr[i], wi[i]]);
  }
  return out;
}
// Whether systems made of a loop's closed loop are what they should be: `want(w)` gives, at
// the frequency w, [re, im, system] of each, what it is and the system that should be it.
// At frequencies across the loop's own, each to a hundred-thousandth of its size.
function agrees(sys, want) {
  const lo = sys.span[0] / 10,
    hi = sys.span[1] * 10;
  for (let i = 0; i < 24; i++) {
    const w = lo * Math.pow(hi / lo, i / 23) * 1.0372;
    for (const [re, im, x] of want(w)) {
      x.at(w);
      const size = Math.hypot(re, im);
      if (!Number.isFinite(size)) continue;
      const g = Math.exp(LM),
        dr = g * Math.cos(PH) - re,
        di = g * Math.sin(PH) - im;
      if (!(Math.hypot(dr, di) <= 1e-5 * Math.max(size, 1e-12))) return false;
    }
  }
  return true;
}

// The poles and zeros of a loop gain in the right half plane, by their frequencies (|p| in
// rad/s; one of each pair of complex ones): what limits what its feedback can do, which the
// sensitivity plot can mark.
function rightHalf(sys) {
  const R = sys.rational,
    out = { poles: [], zeros: [] };
  if (!R) return out;
  for (const [which, roots] of [
    ["poles", R.p],
    ["zeros", R.z],
  ]) {
    for (const [a, b] of roots) {
      const far = Math.hypot(a, b);
      if (far > 0 && a > 1e-9 * far && b >= 0) out[which].push({ w: far, re: a, im: b });
    }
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
    let right = 0,
      origin = 0;
    for (const [a, b] of roots) {
      const far = Math.hypot(a, b);
      if (far === 0) origin++;
      else if (a > 1e-9 * far) right++;
    }
    return { right, origin };
  };
  const z = count(R.z),
    p = count(R.p);
  return {
    delay: R.tau || 0,
    zeros: R.z.length,
    poles: R.p.length,
    degree: R.p.length - R.z.length,
    type: Math.max(p.origin - z.origin, 0),
    nonMinimum: z.right,
    unstable: p.right,
    peaks: peaksOf(sys),
  };
}
// The frequencies (rad/s) of the resonant peaks of a transfer function: where its gain is
// the most of all the frequencies about it, by a tenth of a dB at least (a pole on the
// imaginary axis, where it is without end, is one too).
function peaksOf(sys) {
  if (sys.peaks) return sys.peaks;
  const us = grid(sys.span[0] / 1e3, sys.span[1] * 1e3, 6000, sys.crit),
    n = us.length,
    lm = new Float64Array(n);
  const gain = (u) => {
    sys.at(Math.exp(u));
    return LM === LM ? LM * DB : -Infinity;
  };
  for (let i = 0; i < n; i++) lm[i] = gain(us[i]);
  const peaks = [];
  for (let i = 1; i < n - 1; i++) {
    if (!(lm[i] > lm[i - 1] && lm[i] >= lm[i + 1])) continue;
    // (How far it stands out: down to the lowest point before a higher one, on either side.)
    let left = lm[i],
      right = lm[i],
      a = i,
      b = i;
    while (a > 0 && lm[a - 1] <= lm[i]) {
      a--;
      left = Math.min(left, lm[a]);
    }
    while (b < n - 1 && lm[b + 1] <= lm[i]) {
      b++;
      right = Math.min(right, lm[b]);
    }
    if (lm[i] - Math.max(left, right) < 0.1) continue;
    // (Its top, between the points at either side of it.)
    let lo = us[i - 1],
      hi = us[i + 1];
    for (let k = 0; k < 60 && lm[i] !== Infinity; k++) {
      const p = lo + (hi - lo) / 3,
        q = hi - (hi - lo) / 3;
      if (gain(p) < gain(q)) lo = p;
      else hi = q;
    }
    peaks.push(lm[i] === Infinity ? Math.exp(us[i]) : Math.exp((lo + hi) / 2));
  }
  return (sys.peaks = peaks);
}

// (The coefficients of the polynomial with these roots, from the constant up. The roots
// are real or in conjugate pairs, so they are real.)
function polynomial(roots) {
  let re = [1],
    im = [0];
  for (const [a, b] of roots) {
    const nr = new Array(re.length + 1).fill(0),
      ni = nr.slice();
    for (let i = 0; i < re.length; i++) {
      nr[i + 1] += re[i];
      ni[i + 1] += im[i];
      nr[i] -= re[i] * a - im[i] * b;
      ni[i] -= re[i] * b + im[i] * a;
    }
    re = nr;
    im = ni;
  }
  return re;
}
function makeLocus(zeros, poles, gain) {
  const n = Math.max(zeros.length, poles.length);
  if (!n || gain === 0 || n > 60) return null;
  const pad = (c) => Float64Array.from({ length: n + 1 }, (_, i) => c[i] || 0);
  const d = pad(polynomial(poles)),
    nn = pad(polynomial(zeros).map((c) => c * gain));
  const scale = Math.max(...poles.concat(zeros).map((r) => Math.hypot(r[0], r[1]))) || 1;
  // The gain at which the two parts are as large as each other, at a point as far out as the
  // poles and zeros are: around it, the branches are on their way.
  const size = (c) => {
    let re = 0,
      im = 0;
    const x = 0.55 * scale,
      y = 1.4 * scale;
    for (let i = n; i >= 0; i--) {
      const t = re * x - im * y + c[i];
      im = re * y + im * x;
      re = t;
    }
    return Math.hypot(re, im);
  };
  const k0 = size(d) / size(nn),
    more = Math.abs(poles.length - zeros.length);
  if (!(k0 > 0) || !Number.isFinite(k0)) return null;
  return {
    n,
    d,
    nn,
    scale,
    poles,
    zeros,
    start: poles.length === n,
    kmin: k0 * 1e-6,
    kmax: k0 * Math.pow(10, Math.max(6, 4 * more)),
  };
}
// The roots for the gain k: { re, im }, each next to where it was in `prev` (the roots of a
// gain near it), if that is given. Nothing, if the polynomial loses its degree there.
function solveLocus(L, k, prev) {
  const n = L.n,
    c = new Float64Array(n + 1);
  let most = 0;
  for (let i = 0; i <= n; i++) {
    c[i] = L.d[i] + k * L.nn[i];
    most = Math.max(most, Math.abs(c[i]));
  }
  if (!(Math.abs(c[n]) > 1e-12 * most)) return null;
  for (let i = 0; i < n; i++) c[i] /= c[n];
  const re = new Float64Array(n),
    im = new Float64Array(n),
    s = L.scale;
  for (let i = 0; i < n; i++) {
    if (prev) {
      re[i] = prev.re[i];
      im[i] = prev.im[i];
    } else {
      const a = 0.7 + 2.4 * i;
      re[i] = 1.3 * s * Math.cos(a);
      im[i] = 1.3 * s * Math.sin(a);
    }
  }
  // (Two that start at one place, as the poles of a double integrator, could not part.)
  for (let i = 1; i < n; i++)
    for (let j = 0; j < i; j++) {
      if (Math.abs(re[i] - re[j]) + Math.abs(im[i] - im[j]) < 1e-7 * s) {
        re[i] += 1e-5 * s * Math.cos(1 + 2.4 * i);
        im[i] += 1e-5 * s * Math.sin(1 + 2.4 * i);
      }
    }
  for (let turn = 0; turn < 400; turn++) {
    let moved = 0;
    for (let i = 0; i < n; i++) {
      let pr = 1,
        pi = 0;
      for (let q = n - 1; q >= 0; q--) {
        const t = pr * re[i] - pi * im[i] + c[q];
        pi = pr * im[i] + pi * re[i];
        pr = t;
      }
      let qr = 1,
        qi = 0;
      for (let j = 0; j < n; j++) {
        if (j === i) continue;
        const dr = re[i] - re[j],
          di = im[i] - im[j],
          t = qr * dr - qi * di;
        qi = qr * di + qi * dr;
        qr = t;
      }
      const den = qr * qr + qi * qi;
      if (!(den > 0)) continue;
      const er = (pr * qr + pi * qi) / den,
        ei = (pi * qr - pr * qi) / den;
      re[i] -= er;
      im[i] -= ei;
      moved = Math.max(
        moved,
        (Math.abs(er) + Math.abs(ei)) / (Math.abs(re[i]) + Math.abs(im[i]) + 1e-3 * s),
      );
    }
    if (!(moved > 1e-13)) break;
  }
  for (let i = 0; i < n; i++) if (!Number.isFinite(re[i]) || !Number.isFinite(im[i])) return null;
  if (prev) {
    // Each where the nearest one of before was (they are found in that order as a rule).
    const to = new Int32Array(n).fill(-1),
      used = new Uint8Array(n);
    let same = true;
    for (let i = 0; i < n; i++) {
      let best = -1,
        bd = Infinity;
      for (let j = 0; j < n; j++) {
        if (used[j]) continue;
        const dist = Math.hypot(re[j] - prev.re[i], im[j] - prev.im[i]);
        if (dist < bd) {
          bd = dist;
          best = j;
        }
      }
      to[i] = best;
      used[best] = 1;
      if (best !== i) same = false;
    }
    if (!same)
      return { re: Float64Array.from(to, (j) => re[j]), im: Float64Array.from(to, (j) => im[j]) };
  }
  return { re, im };
}
// The branches for the view of `pane`: the roots at gains so near each other that no root
// moves more than a few pixels between two of them where it shows.
const STEP = 4,
  SETS = 40000;
// Which branch is which where two meet on the real axis: there they are the same root, and
// which of them goes on up and which down (or left and right) is as the rounding has it, so
// that their colours would change places with another value of a parameter. Where two leave
// the axis as a pair, the one that came from the right goes up; where a pair comes onto the
// axis, the upper one goes right: past such a point the two are swapped, if they are not so.
// (`re`, `im`: the sets of roots, one for each gain, of `n` branches, of which the first
// `poles` are swapped so; `scale`, of the roots, says what is on the axis.)
function steadyPairs(re, im, n, poles, scale) {
  const tol = 1e-6 * (scale || 1),
    on = (q, i) => Math.abs(im[q][i]) <= tol;
  const swap = (from, i, j) => {
    for (let q = from; q < re.length; q++) {
      let a = re[q][i];
      re[q][i] = re[q][j];
      re[q][j] = a;
      a = im[q][i];
      im[q][i] = im[q][j];
      im[q][j] = a;
    }
  };
  for (let q = 1; q < re.length; q++)
    for (let i = 0; i < poles; i++) {
      // (Two that left the axis together, as a pair.)
      if (on(q - 1, i) && !on(q, i))
        for (let j = i + 1; j < poles; j++) {
          if (!on(q - 1, j) || on(q, j)) continue;
          if (Math.abs(im[q][i] + im[q][j]) > 1e-3 * Math.abs(im[q][i]) + tol) continue;
          if (Math.abs(re[q][i] - re[q][j]) > 1e-3 * Math.abs(im[q][i]) + tol) continue;
          const right = re[q - 1][i] >= re[q - 1][j] ? i : j,
            other = right === i ? j : i;
          if (im[q][right] < 0) swap(q, right, other);
          break;
        }
      // (A pair that came onto the axis.)
      else if (!on(q - 1, i) && on(q, i) && im[q - 1][i] > 0)
        for (let j = 0; j < poles; j++) {
          if (j === i || !on(q, j) || on(q - 1, j)) continue;
          if (Math.abs(im[q - 1][i] + im[q - 1][j]) > 1e-3 * im[q - 1][i] + tol) continue;
          if (re[q][i] < re[q][j]) swap(q, i, j);
          break;
        }
    }
}
function locusPoints(L, pane) {
  if (L.tau) return delayLocusPoints(L, pane);
  const n = L.n,
    fr = pane.frame(),
    kx = fr.width / (pane.xr.end - pane.xr.start),
    ky = fr.height / (pane.yr.end - pane.yr.start);
  const mx = (pane.xr.start + pane.xr.end) / 2,
    my = (pane.yr.start + pane.yr.end) / 2;
  const hx = pane.xr.end - pane.xr.start,
    hy = pane.yr.end - pane.yr.start; // (the view and half of it again around it)
  const ks = [],
    res = [],
    ims = [],
    gaps = [];
  const push = (k, r, gap) => {
    ks.push(k);
    res.push(r.re);
    ims.push(r.im);
    gaps.push(gap);
  };
  // How far a root goes between two sets, in pixels, of those that are in or near the view.
  const step = (a, b) => {
    let far = 0;
    for (let i = 0; i < n; i++) {
      const lox = Math.min(a.re[i], b.re[i]),
        hix = Math.max(a.re[i], b.re[i]),
        loy = Math.min(a.im[i], b.im[i]),
        hiy = Math.max(a.im[i], b.im[i]);
      if (hix < mx - hx || lox > mx + hx || hiy < my - hy || loy > my + hy) continue;
      far = Math.max(far, Math.hypot((b.re[i] - a.re[i]) * kx, (b.im[i] - a.im[i]) * ky));
    }
    return far;
  };
  let prev = null,
    gap = false;
  if (L.start) {
    prev = {
      re: Float64Array.from(L.poles, (r) => r[0]),
      im: Float64Array.from(L.poles, (r) => r[1]),
    };
    push(0, prev, false);
  }
  const last = Math.log(L.kmax),
    at = solveLocus(L, L.kmin, prev);
  if (at) {
    push(L.kmin, at, !prev);
    prev = at;
  } else gap = true;
  let u = Math.log(L.kmin),
    h = 0.1;
  while (u < last && ks.length < SETS) {
    const next = Math.min(u + h, last),
      r = solveLocus(L, Math.exp(next), prev);
    if (!r) {
      u = next;
      gap = true;
      continue;
    }
    const far = prev ? step(prev, r) : 0;
    if (far > STEP && h > 1e-9) {
      h /= 2;
      continue;
    }
    push(Math.exp(next), r, gap || !prev);
    gap = false;
    prev = r;
    u = next;
    if (far < STEP / 2.5) h = Math.min(h * 1.6, 0.35);
  }
  steadyPairs(res, ims, n, n, L.scale);
  // The lines, one of each branch. (A point far outside is drawn where the canvas still
  // can, in its direction.)
  const count = ks.length,
    re = new Float64Array(count * n),
    im = new Float64Array(count * n);
  const farx = FAR / kx,
    fary = FAR / ky,
    xs = [],
    ys = [];
  for (let j = 0; j < n; j++) {
    const x = new Float64Array(2 * count),
      y = new Float64Array(2 * count);
    let o = 0;
    for (let q = 0; q < count; q++) {
      if (j === 0)
        for (let i = 0; i < n; i++) {
          re[q * n + i] = res[q][i];
          im[q * n + i] = ims[q][i];
        }
      if (gaps[q] && q) {
        x[o] = NaN;
        y[o] = NaN;
        o++;
      }
      x[o] = clamp(res[q][j], mx - farx, mx + farx);
      y[o] = clamp(ims[q][j], my - fary, my + fary);
      o++;
    }
    xs.push(x.subarray(0, o));
    ys.push(y.subarray(0, o));
  }
  return { n, count, k: Float64Array.from(ks), gap: gaps, re, im, xs, ys };
}

// ---- The root locus of one with a delay ------------------------------------------------------
// 1 + k G(s) = 0 with G(s) = gain Π(s − z) / Π(s − p) e^(−s tau) is no polynomial: it has a
// root for each pole, which starts there at k = 0, and one more in every strip of 2π / tau
// along the imaginary axis, which comes in from the far left (where e^(−s tau) is as large as
// k is small). All of them are followed from one gain to the next by Newton's method on
// log(−k G(s)) = 0, whose slope is G'(s) / G(s) = Σ 1/(s − z) − Σ 1/(s − p) − tau: exact, at
// any zoom. Of the delay's own branches, those that can come by the view are followed.
const DELAY_MOST = 64,
  DELAY_STEP = 60, // pixels that a root moves from one gain to the next, at most
  DELAY_BEND = 1.2; // and that it is from where the slope at the gain before said
function makeDelayLocus(zeros, poles, gain, tau) {
  if (gain === 0 || !Number.isFinite(gain) || poles.length + zeros.length > 60) return null;
  const base = makeLocus(zeros, poles, gain),
    k0 = base ? base.kmin * 1e6 : 1 / Math.abs(gain);
  if (!(k0 > 0) || !Number.isFinite(k0)) return null;
  // (A pole with a zero at its very place is no pole of G: its branch stays where it is,
  // `fixed`, and neither of the two is in what is solved, `lp` and `lz`.)
  const scale = base ? base.scale : 1 / tau,
    fixed = new Uint8Array(poles.length),
    lz = zeros.slice();
  poles.forEach((p, i) => {
    const at = lz.findIndex((z) => Math.hypot(z[0] - p[0], z[1] - p[1]) < 1e-9 * scale);
    if (at < 0) return;
    fixed[i] = 1;
    lz.splice(at, 1);
  });
  const L = {
    n: poles.length,
    tau,
    gain,
    poles,
    zeros,
    fixed,
    lz,
    lp: poles.filter((_, i) => !fixed[i]),
    // (For `delayAt`: those as numbers in a row, the logarithm of the gain's size, and the
    // half turn that −k G has of a gain over 0.)
    zf: Float64Array.from(lz.flat()),
    pf: Float64Array.from(poles.filter((_, i) => !fixed[i]).flat()),
    lg: Math.log(Math.abs(gain)),
    turn: gain > 0 ? Math.PI : 0,
    scale,
    start: true,
    kmin: k0 * 1e-6,
    kmax: k0 * 1e8,
  };
  // (The least gain is one at which every root is still next to its pole: within a
  // thousandth of the room that the pole has.)
  poles.forEach((_, i) => {
    if (fixed[i]) return;
    const { group, lc, room } = delayBy(L, i),
      k = Math.exp(group.length * Math.log(1e-3 * room) - lc);
    if (k > 0 && k < L.kmin) L.kmin = k;
  });
  return L;
}
// How high a view of it can be and still be worked out within a frame: the time that
// takes goes with how many branches there are (those of the poles, two for each strip of
// the view's height, and those next to it that the poles and zeros can bend into it) and
// with how many poles and zeros each is worked out from. DELAY_COST: what one branch
// takes, in milliseconds, and what each pole or zero adds to that; DELAY_FRAME: what all
// may take (measured with loops of 4 to 22 poles and zeros: with more, a pan has frames
// that are too long, as much for the lines that are drawn as for working them out).
// Never less than shows all the poles and zeros with room around them.
const DELAY_COST = [0.08, 0.008],
  DELAY_FRAME = 4,
  DELAY_HIGH = 8; // strips at most: the wider the view, the more gains too
function delayReach(L) {
  const order = L.lp.length + L.lz.length,
    most = DELAY_FRAME / (DELAY_COST[0] + DELAY_COST[1] * order),
    strips = clamp(Math.floor((most - L.n - order / 2 - 1) / 2), 1, DELAY_HIGH);
  return Math.max((strips * 2 * Math.PI) / L.tau, 6 * L.scale);
}
// log(−k G(s)) at s = x + jy, as DLM + j DPH (the angle between −π and π), and G'/G there,
// DQR + j DQI. `lnk`: the logarithm of the gain.
let DLM = 0,
  DPH = 0,
  DQR = 0,
  DQI = 0;
function delayAt(L, lnk, x, y) {
  // (The factors as one number, wr + j wi, a zero's and a pole's by turns so that it stays
  // one that can be said: one logarithm and one angle for all of them. This is worked out
  // for every root at every gain.)
  const zf = L.zf,
    pf = L.pf,
    nz = zf.length,
    np = pf.length;
  let wr = 1,
    wi = 0,
    qr = -L.tau,
    qi = 0;
  for (let i = 0; i < nz || i < np; i += 2) {
    if (i < nz) {
      const dx = x - zf[i],
        dy = y - zf[i + 1],
        d2 = dx * dx + dy * dy,
        t = wr * dx - wi * dy;
      wi = wr * dy + wi * dx;
      wr = t;
      qr += dx / d2;
      qi -= dy / d2;
    }
    if (i < np) {
      const dx = x - pf[i],
        dy = y - pf[i + 1],
        d2 = dx * dx + dy * dy,
        t = (wr * dx + wi * dy) / d2;
      wi = (wi * dx - wr * dy) / d2;
      wr = t;
      qr -= dx / d2;
      qi += dy / d2;
    }
  }
  const ph = L.turn - y * L.tau + Math.atan2(wi, wr);
  DLM = lnk + L.lg - x * L.tau + 0.5 * Math.log(wr * wr + wi * wi);
  DPH = ph - 2 * Math.PI * Math.round(ph / (2 * Math.PI));
  DQR = qr;
  DQI = qi;
}
// The root next to x + jy, for the gain e^lnk: NX + j NY, and whether one was found (NOK).
// (No step is longer than `cap`: far from a root the slope says little.)
let NX = 0,
  NY = 0,
  NOK = false;
function delayRoot(L, lnk, x, y, cap) {
  NOK = false;
  let fine = false;
  for (let turn = 0; turn < 60; turn++) {
    delayAt(L, lnk, x, y);
    const err = Math.hypot(DLM, DPH),
      q2 = DQR * DQR + DQI * DQI;
    if (!Number.isFinite(err) || !(q2 > 0)) return;
    if (err < 1e-11) break;
    let dx = -(DLM * DQR + DPH * DQI) / q2,
      dy = -(DPH * DQR - DLM * DQI) / q2;
    const len = Math.hypot(dx, dy);
    if (len > cap) {
      dx *= cap / len;
      dy *= cap / len;
    }
    x += dx;
    y += dy;
    // (As near as the numbers go: next to a zero, at a large gain, that is not as near as
    // elsewhere, the root being a hair from the zero.)
    if (len < 4e-16 * (1 + Math.hypot(x, y))) {
      fine = true;
      break;
    }
  }
  delayAt(L, lnk, x, y);
  NX = x;
  NY = y;
  const err = Math.hypot(DLM, DPH);
  NOK = err < 1e-8 || (fine && err < 1e-3);
}
// What G is next to its pole i: c / (s − p)^μ, with c of the size e^lc at the angle ac, and
// which poles are at that place (`group`, μ of them). `room`: how far the next pole or zero
// that is elsewhere is.
function delayBy(L, i) {
  const p = L.poles[i],
    same = (a, b) => Math.hypot(a[0] - b[0], a[1] - b[1]) < 1e-9 * L.scale,
    group = L.poles.map((q, j) => (!L.fixed[j] && same(p, q) ? j : -1)).filter((j) => j >= 0);
  let lc = Math.log(Math.abs(L.gain)) - p[0] * L.tau,
    ac = (L.gain > 0 ? 0 : Math.PI) - p[1] * L.tau,
    room = Infinity;
  for (const z of L.lz) {
    const d = Math.hypot(p[0] - z[0], p[1] - z[1]);
    room = Math.min(room, d);
    lc += Math.log(d);
    ac += Math.atan2(p[1] - z[1], p[0] - z[0]);
  }
  L.poles.forEach((q, j) => {
    if (group.includes(j) || L.fixed[j]) return;
    const d = Math.hypot(p[0] - q[0], p[1] - q[1]);
    room = Math.min(room, d);
    lc -= Math.log(d);
    ac -= Math.atan2(p[1] - q[1], p[0] - q[0]);
  });
  return { group, lc, ac, room: Math.min(room, L.scale, 1 / L.tau) };
}
// Where the branches are at a gain so small that each is next to where it starts: those of
// the poles (of several at one place, around it, as many ways as there are), then those of
// the delay whose strips are at the heights `ws`.
function delayStart(L, lnk, ws) {
  const np = L.poles.length,
    N = np + ws.length,
    re = new Float64Array(N),
    im = new Float64Array(N);
  for (let i = 0; i < np; i++) {
    const p = L.poles[i];
    if (L.fixed[i]) {
      re[i] = p[0];
      im[i] = p[1];
      continue;
    }
    const { group, lc, ac } = delayBy(L, i),
      mu = group.length,
      r = Math.exp((lnk + lc) / mu),
      a = (ac + Math.PI + 2 * Math.PI * group.indexOf(i)) / mu;
    const rad = Number.isFinite(r) && r > 0 ? Math.min(r, 0.1 * L.scale) : 1e-9 * L.scale;
    delayRoot(L, lnk, p[0] + rad * Math.cos(a), p[1] + rad * Math.sin(a), 2 * rad);
    re[i] = NOK ? NX : p[0] + rad * Math.cos(a);
    im[i] = NOK ? NY : p[1] + rad * Math.sin(a);
    if (Math.abs(im[i]) < 1e-12 * L.scale) im[i] = 0;
  }
  const more = L.lz.length - L.lp.length,
    lg = lnk + Math.log(Math.abs(L.gain));
  ws.forEach((signed, q) => {
    // (As large as 1 where |s|^more e^(−x tau) is 1 / (k |gain|), and at the height that the
    // angle of s, not yet π, leaves it at: found by saying both over. In the upper half
    // plane; one below is the mirror image of that.)
    const w = Math.abs(signed);
    let x = lg / L.tau,
      y = w;
    for (let turn = 0; turn < 80; turn++) {
      const nx = (lg + more * Math.log(Math.hypot(x, y) || 1)) / L.tau,
        ny = Math.max(0, w - (more * (Math.PI - Math.atan2(y, x))) / L.tau);
      if (Math.abs(nx - x) + Math.abs(ny - y) < 1e-12 * (1 + Math.abs(nx) + ny)) break;
      x = nx;
      y = ny;
    }
    delayRoot(L, lnk, x, y, 0.5 * (Math.PI / L.tau));
    re[np + q] = NOK ? NX : x;
    im[np + q] = (signed < 0 ? -1 : 1) * (NOK ? NY : y);
  });
  return { re, im };
}
// The roots for the gain e^ub, each from where it was for e^ua (`prev`): first where the
// slope says it has gone, then from where it was, then from a little off the real axis (two
// that have met on it leave it, one up and one down). Two that come to one root are told
// apart: the other is its mirror image, or, on the real axis, as far the other way from
// where they met. `failed`: the roots that were not found, or are still one with another
// (`bad`: there are some); `lost`: those that were given up before, which stay where they
// were.
function delayAdvance(L, ua, ub, prev) {
  const N = prev.re.length,
    re = new Float64Array(N),
    im = new Float64Array(N),
    ok = new Uint8Array(N),
    // (Where the slope said each would be: how far it is from that says how much its
    // branch bends.)
    px = new Float64Array(N),
    py = new Float64Array(N),
    tiny = 1e-10 * L.scale,
    lost = prev.lost ? Uint8Array.from(prev.lost) : new Uint8Array(N),
    failed = [];
  const solve = (i, x, y, cap) => {
    delayRoot(L, ub, x, y, cap);
    if (!NOK) return false;
    re[i] = NX;
    im[i] = Math.abs(NY) < tiny ? 0 : NY;
    ok[i] = 1;
    return true;
  };
  // (`hold` of where they were: the gain is so small yet that those of the poles are at
  // the poles.)
  const hold = prev.hold === true,
    still = (i) => (i < L.n && (hold || L.fixed[i] === 1)) || lost[i] > 0;
  for (let i = 0; i < N; i++) {
    const x = prev.re[i],
      y = prev.im[i],
      size = Math.max(L.scale, Math.hypot(x, y)),
      cap = 0.25 * size;
    px[i] = x;
    py[i] = y;
    // (One that has come to a zero, as near as the numbers say, is there for good.)
    if (ub > ua && !still(i)) {
      const zf = L.zf;
      for (let z = 0; z < zf.length; z += 2)
        if (Math.hypot(x - zf[z], y - zf[z + 1]) < 1e-7 * Math.max(L.scale, Math.hypot(x, y))) {
          lost[i] = 2;
          break;
        }
    }
    if (still(i)) {
      re[i] = x;
      im[i] = y;
      continue;
    }
    delayAt(L, ua, x, y);
    const q2 = DQR * DQR + DQI * DQI;
    let dx = q2 > 0 ? (-(ub - ua) * DQR) / q2 : 0,
      dy = q2 > 0 ? ((ub - ua) * DQI) / q2 : 0;
    const len = Math.hypot(dx, dy);
    if (!Number.isFinite(len)) dx = dy = 0;
    else if (len > cap) {
      dx *= cap / len;
      dy *= cap / len;
    }
    px[i] = x + dx;
    py[i] = y + dy;
    const near = () => Math.hypot(NX - x, NY - y) <= Math.max(4 * len, 1e-3 * size);
    if (solve(i, x + dx, y + dy, cap) && near()) continue;
    if (solve(i, x, y, cap) && near()) continue;
    const up = i % 2 ? -1 : 1;
    let best = null;
    for (const off of [1e-7, 1e-5, 1e-3, 1e-2]) {
      for (const side of [up, -up]) {
        delayRoot(L, ub, x + dx, y + side * off * size, cap);
        if (!NOK) continue;
        const d = Math.hypot(NX - x, NY - y);
        if (d <= 0.05 * size && (!best || d < best[2] * 0.999)) best = [NX, NY, d];
      }
    }
    if (best) {
      re[i] = best[0];
      im[i] = Math.abs(best[1]) < tiny ? 0 : best[1];
      ok[i] = 1;
    } else {
      re[i] = x;
      im[i] = y;
      failed.push(i);
    }
  }
  const one = (i, j) =>
    Math.hypot(re[i] - re[j], im[i] - im[j]) < 1e-8 * Math.max(L.scale, Math.hypot(re[i], im[i]));
  for (let i = 0; i < N; i++)
    for (let j = i + 1; j < N; j++) {
      if (!ok[i] || !ok[j] || !one(i, j)) continue;
      if (im[i] !== 0) im[j] = -im[i];
      else {
        const mid = (prev.re[i] + prev.re[j]) / 2,
          cap = 0.25 * Math.max(L.scale, Math.abs(mid));
        if (!solve(j, 2 * mid - re[i], 0, cap)) {
          ok[j] = 0;
          re[j] = prev.re[j];
          im[j] = prev.im[j];
          failed.push(j);
        }
      }
    }
  for (let i = 0; i < N; i++)
    for (let j = i + 1; j < N; j++)
      if (ok[i] && ok[j] && one(i, j) && !failed.includes(j)) {
        re[j] = prev.re[j];
        im[j] = prev.im[j];
        failed.push(j);
      }
  // (Nor does one come to the zero that another is at already.)
  const taken = (i, j) =>
    lost[i] === 2 &&
    ok[j] === 1 &&
    Math.hypot(re[i] - re[j], im[i] - im[j]) < 1e-6 * Math.max(L.scale, Math.hypot(re[i], im[i]));
  for (let i = 0; i < N; i++)
    for (let j = 0; j < N; j++)
      if (i !== j && taken(i, j) && !failed.includes(j)) {
        re[j] = prev.re[j];
        im[j] = prev.im[j];
        failed.push(j);
      }
  return { re, im, px, py, bad: failed.length > 0, failed, lost, hold };
}
// The roots of the branches from the poles alone, for the gain k: next to `prev` (those of
// a gain near it), or, without that, as for a gain that is small. (For a fit of the view.)
function delayRoots(L, k, prev, kprev) {
  if (!prev) return delayStart(L, Math.log(k), []);
  return delayAdvance(L, Math.log(kprev), Math.log(k), prev);
}
// The branches for the view of `pane`, as locusPoints has them: `n` of them (those of the
// poles first, then the delay's that are by the view, `strips` their heights at the far
// left), at gains so near each other that no root moves more than a few pixels where it
// shows.
function delayLocusPoints(L, pane) {
  const fr = pane.frame(),
    kx = fr.width / (pane.xr.end - pane.xr.start),
    ky = fr.height / (pane.yr.end - pane.yr.start);
  const mx = (pane.xr.start + pane.xr.end) / 2,
    my = (pane.yr.start + pane.yr.end) / 2;
  const hx = pane.xr.end - pane.xr.start,
    hy = pane.yr.end - pane.yr.start;
  const np = L.poles.length,
    unit = Math.PI / L.tau;
  // (A strip's branch is at (c0 − 2m) π / tau at the far left, and no further from that
  // than the poles and zeros can turn the phase: in the upper half plane, the poles by
  // half a turn each upwards at most, the zeros downwards.)
  const c0 = (L.gain > 0 ? 1 : 0) + L.lz.length - L.lp.length,
    up = (L.lp.length + 1) * unit,
    down = (L.lz.length + 1) * unit;
  // (Those of the upper half plane, and the mirror image of each below: the ones by the
  // view, and of too many the nearest to its middle.)
  const lo = my - hy,
    hi = my + hy,
    top = Math.max(Math.abs(lo), Math.abs(hi)) + up + down;
  let strips = [];
  for (let w = (((c0 % 2) + 2) % 2) * unit, i = 0; w <= top && i < 4000; w += 2 * unit, i++) {
    if (w >= lo - up && w <= hi + down) strips.push(w);
    if (w > 0 && -w >= lo - down && -w <= hi + up) strips.push(-w);
  }
  if (strips.length > DELAY_MOST)
    strips = strips.sort((a, b) => Math.abs(a - my) - Math.abs(b - my)).slice(0, DELAY_MOST);
  const n = np + strips.length,
    ks = [],
    sets = [],
    gaps = [];
  // How far a step is, as a part of the most it may be: in pixels that a root moves
  // (DELAY_STEP), and in how far it is from where the slope said (DELAY_BEND: a quarter of
  // that is how far the line between the two is from the branch). So a branch that runs
  // straight, as the delay's do away from the poles, is of few points.
  const step = (a, b) => {
    let far = 0;
    for (let i = 0; i < n; i++) {
      const lox = Math.min(a.re[i], b.re[i]),
        hix = Math.max(a.re[i], b.re[i]),
        loy = Math.min(a.im[i], b.im[i]),
        hiy = Math.max(a.im[i], b.im[i]);
      if (hix < mx - hx || lox > mx + hx || hiy < my - hy || loy > my + hy) continue;
      far = Math.max(
        far,
        Math.hypot((b.re[i] - a.re[i]) * kx, (b.im[i] - a.im[i]) * ky) / DELAY_STEP,
        Math.hypot((b.re[i] - b.px[i]) * kx, (b.im[i] - b.py[i]) * ky) / DELAY_BEND,
      );
    }
    return far;
  };
  // The gains: those that the branches from the poles are followed for, and on both sides
  // of them as far as takes the delay's branches across the view, which they have no end
  // in: one is at x where k |gain| |s|^more is e^(x tau). Below the least gain of the
  // poles' branches, those are at the poles (`hold`).
  const more = L.lz.length - L.lp.length,
    lg = Math.log(Math.abs(L.gain)),
    high = Math.max(Math.abs(my - hy), Math.abs(my + hy));
  const gainAt = (x, low) => {
    const a = Math.log(Math.max(Math.abs(x), 1e-3 * L.scale)),
      b = Math.log(Math.hypot(x, high) || 1),
      size = low ? (more < 0 ? a : b) : more < 0 ? b : a;
    return x * L.tau - lg - more * size;
  };
  const lmin = Math.log(L.kmin),
    first0 = strips.length ? Math.min(lmin, gainAt(mx - hx, true) - 1) : lmin,
    last = strips.length
      ? Math.max(Math.log(L.kmax), gainAt(mx + hx, false) + 1)
      : Math.log(L.kmax);
  let u = first0,
    prev = delayStart(L, u, strips),
    h = 0.1;
  // (At no gain at all: the poles themselves, and the delay's as far out as they start.)
  const first = { re: Float64Array.from(prev.re), im: Float64Array.from(prev.im) };
  L.poles.forEach((p, i) => {
    first.re[i] = p[0];
    first.im[i] = p[1];
  });
  ks.push(0);
  sets.push(first);
  gaps.push(false);
  if (u < lmin)
    prev = { re: Float64Array.from(first.re), im: Float64Array.from(first.im), hold: true };
  ks.push(Math.exp(u));
  sets.push(prev);
  gaps.push(false);
  while (u < last && ks.length < SETS) {
    const next = Math.min(u + h, prev.hold ? lmin : last),
      r = delayAdvance(L, u, next, prev),
      far = step(prev, r);
    if ((far > 1 || r.bad) && h > 1e-9) {
      h /= 2;
      continue;
    }
    if (r.hold && next >= lmin) {
      // (From here on the poles' branches leave the poles.)
      const from = delayStart(L, lmin, []);
      for (let i = 0; i < np; i++) {
        r.re[i] = from.re[i];
        r.im[i] = from.im[i];
      }
      r.hold = false;
    }
    // (One that is not found with a step as short as that is given up: it stays where it
    // was, and the others go on.)
    if (r.bad) {
      r.lost = Uint8Array.from(r.lost);
      for (const i of r.failed) r.lost[i] = 1;
      h = 1e-3;
    }
    ks.push(Math.exp(next));
    sets.push(r);
    gaps.push(false);
    prev = r;
    u = next;
    if (far < 1 / 3 && !r.bad) h = Math.min(h * 1.6, 1.5);
  }
  steadyPairs(
    sets.map((r) => r.re),
    sets.map((r) => r.im),
    n,
    Math.min(L.n, n),
    L.scale,
  );
  const count = ks.length,
    re = new Float64Array(count * n),
    im = new Float64Array(count * n);
  const farx = FAR / kx,
    fary = FAR / ky,
    xs = [],
    ys = [];
  for (let j = 0; j < n; j++) {
    const x = new Float64Array(count),
      y = new Float64Array(count);
    for (let q = 0; q < count; q++) {
      re[q * n + j] = sets[q].re[j];
      im[q * n + j] = sets[q].im[j];
      x[q] = clamp(sets[q].re[j], mx - farx, mx + farx);
      y[q] = clamp(sets[q].im[j], my - fary, my + fary);
    }
    xs.push(x);
    ys.push(y);
  }
  // (`lost`: how many were given up on the way.)
  const lost = prev.lost ? prev.lost.reduce((a, b) => a + (b === 1 ? 1 : 0), 0) : 0;
  return { n, count, k: Float64Array.from(ks), gap: gaps, re, im, xs, ys, strips, lost };
}

// The Bode plot's points of a system, for frequencies x0 to x1 as the axis has them (rad/s
// times `f`) on `width` pixels: two to a pixel, and those where a peak or a notch is, also
// half a view beyond either edge (so that a pan shows a curve there at once).
function bodePoints(sys, x0, x1, width, f) {
  const d = Math.log(x1 / x0);
  const us = grid(
    x0 * f * Math.exp(-d / 2),
    x1 * f * Math.exp(d / 2),
    Math.ceil(clamp(width, 50, 6000)) * 3,
    sys.crit,
  );
  const n = us.length,
    x = new Float64Array(n),
    m = new Float64Array(n),
    p = new Float64Array(n);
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
const FLAT = 0.2,
  PIECE = 14,
  MOST = 60000,
  FAR = 1e5;
function curvePoints(sys, nyquist, pane, mirror) {
  const fr = pane.frame(),
    xs = pane.xr.start,
    ys = pane.yr.start,
    ye = pane.yr.end;
  const ax = fr.width / (pane.xr.end - xs),
    ay = fr.height / (ye - ys);
  const L = -fr.width / 2,
    R = fr.width * 1.5,
    T = -fr.height / 2,
    B = fr.height * 1.5;
  const flip = 2 * ye * ay; // (the mirror image's y on the screen is this less the curve's)
  const cx = fr.width / 2,
    cy = fr.height / 2;
  let X = 0,
    Y = 0,
    PX = 0,
    PY = 0;
  const point = (u) => {
    sys.at(Math.exp(u));
    if (nyquist) {
      const r = Math.exp(Math.min(LM, 600));
      X = r * Math.cos(PH);
      Y = r * Math.sin(PH);
    } else {
      X = PH * DEG;
      Y = LM * DB;
    }
    PX = (X - xs) * ax;
    PY = (ye - Y) * ay;
    if (!Number.isFinite(PX) || !Number.isFinite(PY)) return false;
    // (A point far outside the view is drawn nearer, in the same direction: a canvas does
    // not draw lines to where the numbers get too large.)
    const far = Math.max(Math.abs(PX - cx), Math.abs(PY - cy));
    if (far > FAR) {
      PX = cx + ((PX - cx) * FAR) / far;
      PY = cy + ((PY - cy) * FAR) / far;
      X = xs + PX / ax;
      Y = ye - PY / ay;
    }
    return true;
  };
  const U = [],
    XS = [],
    YS = [];
  const inView = (x0, y0, x1, y1) => !(x1 < L || x0 > R || y1 < T || y0 > B);
  const refine = (ua, xa, ya, ub, xb, yb, depth) => {
    if (depth > 44 || U.length > MOST) return;
    const um = (ua + ub) / 2;
    if (!point(um)) return;
    const xm = PX,
      ym = PY,
      dataX = X,
      dataY = Y;
    const x0 = Math.min(xa, xb, xm),
      x1 = Math.max(xa, xb, xm),
      y0 = Math.min(ya, yb, ym),
      y1 = Math.max(ya, yb, ym);
    if (!inView(x0, y0, x1, y1) && !(mirror && inView(x0, flip - y1, x1, flip - y0))) return;
    const dx = xb - xa,
      dy = yb - ya,
      len2 = dx * dx + dy * dy;
    const t = len2 > 1e-12 ? clamp(((xm - xa) * dx + (ym - ya) * dy) / len2, 0, 1) : 0;
    const ex = xm - xa - t * dx,
      ey = ym - ya - t * dy;
    if (depth >= 2 && ex * ex + ey * ey < FLAT * FLAT && len2 < PIECE * PIECE) return;
    refine(ua, xa, ya, um, xm, ym, depth + 1);
    U.push(um);
    XS.push(dataX);
    YS.push(dataY);
    refine(um, xm, ym, ub, xb, yb, depth + 1);
  };
  // A curve has no end: it goes on as far as the frequency does, to 0 and to no end. It is
  // followed beyond the frequencies of interest (`reach`) for as long as an end of it is in
  // the view, or near it, and still on its way somewhere (a decade at a time: so far out, a
  // curve of a rational function is straight). (Not beyond what the numbers can say.)
  let u0 = Math.log(sys.span[0] / sys.reach[0]),
    u1 = Math.log(sys.span[1] * sys.reach[1]);
  // (The Nichols chart's gain grows only as the logarithm of the frequency: there, as far as
  // the numbers can go, ω from 1e−304 to 1e304.)
  const reachU = nyquist ? 300 : 700;
  const outward = (u, step) => {
    for (let k = 0; k < 320 && Math.abs(u + step) < reachU; k++) {
      if (!point(u)) return u;
      const x = PX,
        y = PY;
      if (
        !inView(x, y, x, y) &&
        Math.max(Math.abs(x - cx), Math.abs(y - cy)) > 2 * Math.max(fr.width, fr.height)
      )
        return u;
      if (!point(u + step)) return u;
      if (Math.hypot(PX - x, PY - y) < 0.05) return u; // (come to rest)
      u += step;
    }
    return u;
  };
  const base = grid(Math.exp(u0), Math.exp(u1), 800, sys.crit),
    more = [];
  if (!sys.sampled) {
    // (A point a decade apart out there: what is between them is followed as finely as in the
    // view.)
    const lo = outward(u0, -Math.LN10),
      hi = outward(u1, Math.LN10);
    for (let u = u0 - Math.LN10; u >= lo - 1e-9; u -= Math.LN10) more.push(u);
    for (let u = u1 + Math.LN10; u <= hi + 1e-9; u += Math.LN10) more.push(u);
  }
  const us = more.length ? Float64Array.from([...more, ...base]).sort() : base;
  let was = false,
    xa = 0,
    ya = 0;
  for (let i = 0; i < us.length; i++) {
    const ok = point(us[i]),
      x = PX,
      y = PY,
      dataX = X,
      dataY = Y;
    if (ok && was) {
      // (One of the first points that is where the one before it is, to a third of a pixel,
      // is left out: where a curve comes to rest there are hundreds of them in one place,
      // which the browser would draw each time anything of the plot changes.)
      if (i < us.length - 1 && Math.abs(x - xa) < 0.33 && Math.abs(y - ya) < 0.33) continue;
      refine(us[i - 1], xa, ya, us[i], x, y, 0);
    }
    U.push(us[i]);
    XS.push(ok ? dataX : NaN);
    YS.push(ok ? dataY : NaN);
    was = ok;
    xa = x;
    ya = y;
  }
  return { u: Float64Array.from(U), x: Float64Array.from(XS), y: Float64Array.from(YS) };
}

// How fast the closed loop is, of each loop gain that the margins are said of: three
// frequencies, in the unit of the Bode plot's axis.
//   ω_B:  where |S| first rises through −3 dB (the closed loop's bandwidth);
//   ω_c:  where |L| first falls through 0 dB (crossover);
//   ω_BT: where |T| last falls through −3 dB: the highest frequency at which it does (as
//         Skogestad and Postlethwaite have it), so a mode that lifts |T| over −3 dB again,
//         past the first time it falls through, counts.
// { wb, wc, wbt }, each a frequency in rad/s or null (it never does).
function bandwidthOf(sys) {
  if (sys.band !== undefined) return sys.band;
  const us = grid(sys.span[0] * 1e-6, sys.span[1] * 1e6, 6000, sys.crit),
    n = us.length,
    HALF = -0.5 * Math.log(2);
  // (The logarithms of |L|, |S| and |T| at the frequency e^u.)
  const sizes = (u) => {
    sys.at(Math.exp(u));
    if (!Number.isFinite(LM)) return LM > 0 ? [Infinity, -Infinity, 0] : [-Infinity, 0, -Infinity];
    const g = Math.exp(LM),
      re = 1 + g * Math.cos(PH),
      im = g * Math.sin(PH),
      d = 0.5 * Math.log(re * re + im * im);
    return [LM, -d, LM - d];
  };
  // The first frequency at which the size `k` goes through `level`, rising or falling (or
  // the last one, `last`: looked for from the highest frequency down).
  const first = (k, level, rising, last) => {
    if (last) {
      let above = sizes(us[n - 1])[k] - level;
      for (let i = n - 2; i >= 0; i--) {
        const now = sizes(us[i])[k] - level;
        if (
          Number.isFinite(above) &&
          Number.isFinite(now) &&
          (rising ? now < 0 && above >= 0 : now > 0 && above <= 0)
        ) {
          let lo = us[i],
            hi = us[i + 1];
          for (let j = 0; j < 60; j++) {
            const mid = (lo + hi) / 2;
            if (sizes(mid)[k] - level < 0 === rising) lo = mid;
            else hi = mid;
          }
          return Math.exp((lo + hi) / 2);
        }
        above = now;
      }
      return null;
    }
    let was = sizes(us[0])[k] - level;
    for (let i = 1; i < n; i++) {
      const now = sizes(us[i])[k] - level;
      if (
        Number.isFinite(was) &&
        Number.isFinite(now) &&
        (rising ? was < 0 && now >= 0 : was > 0 && now <= 0)
      ) {
        let lo = us[i - 1],
          hi = us[i];
        for (let j = 0; j < 60; j++) {
          const mid = (lo + hi) / 2;
          if (sizes(mid)[k] - level < 0 === rising) lo = mid;
          else hi = mid;
        }
        return Math.exp((lo + hi) / 2);
      }
      was = now;
    }
    return null;
  };
  return (sys.band = {
    wb: first(1, HALF, true),
    wc: first(0, 0, false),
    wbt: first(2, HALF, false, true),
  });
}

// ---- What is said of one in numbers ---------------------------------------------------------
// A transfer function from what it was made of (`raw`: an entry of the file, or what a
// derived one came to), and all that the tables of the page say of it: what worker.js works
// out, and gives back as plain numbers.
const systemOf = (raw) => {
  const sys =
    raw && raw.kind === "samples"
      ? sampledSystem(raw)
      : raw && raw.kind === "zpk"
        ? zpkSystem(raw)
        : null;
  return sys && finish(sys);
};
function summaryOf(sys) {
  const out = {};
  out.margins = sys.margins = margins(sys);
  out.stable = sys.stable = closedLoopStable(sys);
  out.around = sys.around;
  out.least = sys.least;
  out.peak = sys.peak = loopPeaks(sys);
  out.marginal =
    out.stable === true &&
    ((!!out.least && out.least.damping < 1e-3) || (!!out.peak && out.peak.s.value > 50));
  out.bandwidth = bandwidthOf(sys);
  return out;
}
