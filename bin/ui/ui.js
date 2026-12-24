// What the pages of the gui tools share besides the theme (theme.css): the tip, the menus,
// the options that the browser remembers, the tab's icon, and a few small things. A page
// loads this before its own app.js (its server serves it at /ui.js, as it does /theme.css),
// and takes what it needs from `ui`:
//
//   const { $, clamp, el, themeColor, lineIcon } = ui;
//
// The tip (#tip) and the right-click menu (#menu) are elements of the page; a page without
// one does not get that part. See "Web pages" in the repo's CLAUDE.md for how they look and
// what they are for.
"use strict";

const ui = (() => {
  const $ = (id) => document.getElementById(id);
  const clamp = (v, lo, hi) => Math.min(Math.max(v, lo), hi);
  const SVG = "http://www.w3.org/2000/svg";

  // An element, with its class and its text.
  const el = (tag, cls, text) => {
    const e = document.createElement(tag);
    if (cls) e.className = cls;
    if (text !== undefined) e.textContent = text;
    return e;
  };

  // A colour of the theme (see theme.css and the page's style.css), for what a page draws
  // itself. (Each is read once: the theme does not change while the page is open.)
  const themeColors = new Map();
  function themeColor(name) {
    let c = themeColors.get(name);
    if (c === undefined)
      themeColors.set(
        name,
        (c = getComputedStyle(document.documentElement).getPropertyValue(name).trim()),
      );
    return c;
  }

  // An icon, from the paths of its lines (drawn in a square of 20).
  const lineIcon = (paths, size = 16) =>
    `<svg viewBox="0 0 20 20" width="${size}" height="${size}" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">${paths}</svg>`;
  const CHECK_ICON = '<path d="M4.500 10.500l3.500 3.500 7.500-8"/>';

  // A dot of a colour, before the name of what has that colour (.key-dot of the theme).
  const keyDot = (color) => {
    const k = el("span", "key-dot");
    k.style.setProperty("--c", color);
    return k;
  };

  // What is typed into a number box, worked out as a calculator would: numbers (1e3 too),
  // + - * / and ^ (or **), brackets, sqrt and the other functions of `CALC`, pi and e, and a
  // product without its sign (2pi, 3(4 + 1), 2 sqrt(2)). Angles are in radians; log is to
  // the base 10, ln to e. NaN for what is not that, or has no finite value.
  const CALC = {
    sqrt: Math.sqrt,
    cbrt: Math.cbrt,
    abs: Math.abs,
    exp: Math.exp,
    ln: Math.log,
    log: (x, base) => (base === undefined ? Math.log10(x) : Math.log(x) / Math.log(base)),
    log10: Math.log10,
    log2: Math.log2,
    sin: Math.sin,
    cos: Math.cos,
    tan: Math.tan,
    asin: Math.asin,
    acos: Math.acos,
    atan: (y, x) => (x === undefined ? Math.atan(y) : Math.atan2(y, x)),
    sinh: Math.sinh,
    cosh: Math.cosh,
    tanh: Math.tanh,
    min: Math.min,
    max: Math.max,
    round: Math.round,
    floor: Math.floor,
    ceil: Math.ceil,
  };
  const CALC_NAMED = { pi: Math.PI, π: Math.PI, tau: 2 * Math.PI, e: Math.E };
  function calc(text) {
    const said = String(text)
      .toLowerCase()
      .replace(/[×·]/g, "*")
      .replace(/÷/g, "/")
      .replace(/[−–]/g, "-")
      .replace(/\*\*/g, "^")
      .replace(/√/g, "sqrt ");
    const tokens = said.match(/\d+\.?\d*(?:e[+-]?\d+)?|\.\d+(?:e[+-]?\d+)?|[a-zπ_]\w*|\S/g);
    if (!tokens) return NaN;
    let at = 0;
    const next = () => tokens[at],
      wrong = () => {
        throw new Error("not a calculation");
      },
      take = (t) => (tokens[at] === t ? (at++, true) : false),
      starts = (t) => t !== undefined && /^[\d.a-zπ_(]/.test(t);
    const sum = () => {
      let v = product();
      for (;;)
        if (take("+")) v += product();
        else if (take("-")) v -= product();
        else return v;
    };
    const product = () => {
      let v = signed();
      for (;;)
        if (take("*")) v *= signed();
        else if (take("/")) v /= signed();
        // (A product without its sign: not of two numbers, as in "1 2".)
        else if (starts(next()) && !(/^[\d.]/.test(next()) && /^[\d.]/.test(tokens[at - 1])))
          v *= power();
        else return v;
    };
    const signed = () => (take("-") ? -signed() : take("+") ? signed() : power());
    // (−2^2 is −4, and 2^3^2 is 2^9.)
    const power = () => {
      const v = part();
      return take("^") ? v ** signed() : v;
    };
    const part = () => {
      const t = tokens[at++];
      if (t === undefined) wrong();
      if (t === "(") {
        const v = sum();
        take(")") || wrong();
        return v;
      }
      if (/^[\d.]/.test(t)) return /\d/.test(t) ? Number(t) : wrong();
      if (Object.hasOwn(CALC, t)) {
        // (Of what is in its brackets, or, without them, of what follows: sqrt 2.)
        if (!take("(")) return CALC[t](part());
        const args = [sum()];
        while (take(",")) args.push(sum());
        take(")") || wrong();
        return CALC[t](...args);
      }
      return Object.hasOwn(CALC_NAMED, t) ? CALC_NAMED[t] : wrong();
    };
    try {
      const v = sum();
      return at === tokens.length && Number.isFinite(v) ? v : NaN;
    } catch {
      return NaN;
    }
  }
  // A number box, `input`, that takes a calculation (`calc`): a text box, which has what was
  // typed worked out before the page hears of the change, so the page reads a number from it
  // as from any number box. What cannot be worked out stays as typed, marked (`.problem`,
  // and its tip says so), and the page does not hear of it.
  function number(input) {
    input.type = "text";
    input.classList.add("number");
    input.inputMode = "decimal";
    input.autocomplete = "off";
    input.spellcheck = false;
    const fine = () => {
      if (!input.classList.contains("problem")) return;
      input.classList.remove("problem");
      input.dataset.tip = input.dataset.tipFine;
      delete input.dataset.tipFine;
    };
    input.addEventListener("input", fine);
    input.addEventListener(
      "change",
      (e) => {
        const typed = input.value.trim();
        if (typed === "") return;
        const v = calc(typed);
        if (Number.isFinite(v)) {
          fine();
          // (As short as says it: 3 / 5 is 0.6, not 0.6000000000000001.)
          input.value = String(Number(v.toPrecision(15)));
          return;
        }
        e.stopImmediatePropagation();
        if (input.classList.contains("problem")) return;
        input.classList.add("problem");
        input.dataset.tipFine = input.dataset.tip || "";
        input.dataset.tip = "Not a number or a calculation, as 3/5, 2*pi or 1/sqrt(2)";
      },
      true,
    );
    return input;
  }

  // The button of a .seg (or of any group `group`, an id) whose data-`attr` is `value` is the
  // one pressed.
  function press(group, attr, value) {
    for (const b of $(group).querySelectorAll("button"))
      b.setAttribute("aria-pressed", b.dataset[attr] === value);
  }

  // ---- What is too long for its box ---------------------------------------------------
  // It has no scrollbar: it follows the mouse, catching up smoothly. `follower(box, "scrollTop"
  // or "scrollLeft")` gives the function that says where it is to be scrolled to.
  function follower(box, side) {
    let want = null,
      frame = 0;
    const step = () => {
      frame = 0;
      if (want === null) return;
      const left = want - box[side];
      if (Math.abs(left) < 1) {
        box[side] = want;
        return;
      }
      box[side] += Math.sign(left) * Math.max(1, Math.abs(left) * 0.2);
      frame = requestAnimationFrame(step);
    };
    return (to) => {
      want = to;
      if (to !== null && !frame) frame = requestAnimationFrame(step);
    };
  }
  // A list longer than its box: from its first entry with the mouse at the top of the box
  // to its last at the bottom. (The wheel and the arrow keys still move it.)
  // (`across`: a row longer than its box, from its first entry with the mouse at the left
  // to its last at the right; the wheel does nothing to that one.)
  function glide(list, across) {
    if (across) {
      const to = follower(list, "scrollLeft");
      list.addEventListener("pointermove", (e) => {
        const more = list.scrollWidth - list.clientWidth;
        if (more <= 0) return;
        const box = list.getBoundingClientRect(),
          edge = Math.min(40, box.width / 4);
        to(Math.round(more * clamp((e.clientX - box.left - edge) / (box.width - 2 * edge), 0, 1)));
      });
      list.addEventListener("keydown", () => to(null));
      return;
    }
    const to = follower(list, "scrollTop");
    list.addEventListener("pointermove", (e) => {
      const more = list.scrollHeight - list.clientHeight;
      if (more <= 0) return;
      // (Half a row from either end is the end: the first and last entries are reached
      // before the mouse leaves the box.)
      const box = list.getBoundingClientRect(),
        edge = Math.min(20, box.height / 4);
      to(Math.round(more * clamp((e.clientY - box.top - edge) / (box.height - 2 * edge), 0, 1)));
    });
    list.addEventListener(
      "wheel",
      (e) => {
        to(null);
        list.scrollTop += e.deltaY;
        e.preventDefault();
      },
      { passive: false },
    );
    list.addEventListener("keydown", () => to(null));
  }

  // ---- The tip ------------------------------------------------------------------------
  // What a control does shows in #tip when it is pointed at (its data-tip: nothing has a
  // `title`, whose tooltip is the browser's own and looks otherwise), after the mouse has
  // been on it for a moment; the help of an .info at once, also when it has the keyboard. A
  // tip starts with the control's shortcut, if it has one, in parentheses.
  //
  // A page can have more to show: `tip.also` is a selector of elements without a data-tip
  // that have a tip too, and `tip.content(target)` gives what the tip of an element holds, if
  // not the text of its data-tip (elements to put into it; nothing: the text). A tip by the
  // mouse, of what is pointed at in a drawing, is `tip.at`: it has an `owner` (a name of the
  // page's), which a control's tip does not take the place of, and which the page hides
  // itself (`tip.hide(owner)`). More tips, by points that go with it, are `tip.mark`.
  const tip = {
    owner: null, // "control" while the tip is of a control; else the page's name for it
    also: "",
    content: null,
    text: null, // what a page makes of the text of a data-tip: elements (else the text as it is)
    now: false, // a page's tips show at once, and for what has the keyboard too
    where: null, // a page's own place for the tip of a control: where(target, box) puts it
    hide(owner) {
      const box = $("tip");
      if (!box || (owner && tip.owner !== owner)) return;
      lower(box);
      box.hidden = true;
      tip.owner = null;
      shown = null;
      box.style.minWidth = "";
      widest = 0;
      markWidest.length = 0;
    },
    // Put the tip's corner at x, y, inside the window.
    // (On whole pixels of the screen: by the mouse it would be at fractions of them, where
    // each row of text is drawn on the pixel nearest to it, one up and the next down, and
    // the rows would jitter against each other as the mouse moves.)
    place(x, y) {
      const box = $("tip"),
        w = box.offsetWidth,
        h = box.offsetHeight;
      const dpr = window.devicePixelRatio || 1,
        snap = (v) => Math.round(v * dpr) / dpr;
      box.style.left = snap(clamp(x, 8, Math.max(8, window.innerWidth - w - 8))) + "px";
      box.style.top = snap(clamp(y, 8, Math.max(8, window.innerHeight - h - 8))) + "px";
    },
    // The tip of the control `target`: under it (over it without room there), or beside it
    // if it is an entry of a list.
    // (`hint`: what a control inside the target says of itself, a line under the target's own.)
    show(target, hint) {
      const box = $("tip");
      if (!box) return;
      if (!target || !target.isConnected) {
        tip.hide("control");
        return;
      }
      // (The one that shows already, of the same thing with the same to say, is left as it
      // is: made again, it would flicker, and what follows the mouse in it would start over.)
      const says = target.dataset.tip || "";
      if (
        shown &&
        tip.owner === "control" &&
        !box.hidden &&
        shown.target === target &&
        shown.hint === hint &&
        shown.says === says &&
        (!tip.content || shown.rich)
      )
        return;
      const nodes = tip.content && tip.content(target);
      if (!nodes && !says) {
        tip.hide("control");
        return;
      }
      lower(box);
      box.textContent = "";
      box.style.minWidth = "";
      widest = 0;
      // (Its classes are set at once, all of them: one taken away for a moment would show.)
      // (`.stays`: a thing that is not an entry, whose tip is to be reached with the mouse too:
      // beside the thing itself.)
      const card = target.matches(".stays") ? null : target.closest(".card, dialog");
      const beside =
        !tip.where &&
        target.matches("li, tr, .stays") &&
        nodes &&
        window.innerWidth - (card || target).getBoundingClientRect().right - 16 >= 240;
      box.className = (nodes ? "rich" : "") + (beside ? " beside" : "");
      shown = { target, hint, says, rich: !!nodes };
      if (nodes) box.append(...nodes);
      // (`tip.text`: what a page makes of the text of a tip, as maths typeset in it.)
      else if (tip.text) box.append(...tip.text(target.dataset.tip));
      else box.textContent = target.dataset.tip;
      if (nodes && hint) box.append(el("div", "w", hint));
      box.hidden = false;
      tip.owner = "control";
      raise(box);
      if (tip.where) {
        tip.where(target, box);
        return;
      }
      const r = target.getBoundingClientRect();
      // (Of an entry of a list, or a row of a table, that the page gives a content of its own
      // (in a card or in a dialog), it is beside the
      // entry: a little off the edge of the card the list is in, and no wider than the room from
      // there. It lets through a little of what is under it, until the mouse is over it,
      // and stays while that is. A part of it that is too wide, a .wide, shows as much as
      // fits and follows the mouse.)
      const edge = (card ? card.getBoundingClientRect().right : r.right) + 8;
      box.style.maxWidth = beside ? window.innerWidth - edge - 8 + "px" : "";
      wide = beside
        ? {
            target,
            parts: [...box.querySelectorAll(".wide")].map((part) => ({
              part,
              to: follower(part, "scrollLeft"),
            })),
          }
        : null;
      if (wide)
        for (const { part } of wide.parts) {
          // (A few pixels more is no more: typeset maths sticks out a little at its ends.)
          part.classList.toggle("more", part.scrollWidth > part.clientWidth + 4);
          // (It fades out only on a side where there is more of it: `.left`, `.right`.)
          const ends = () => {
            const more = part.classList.contains("more");
            part.classList.toggle("left", more && part.scrollLeft > 0.5);
            part.classList.toggle(
              "right",
              more && part.scrollLeft + part.clientWidth < part.scrollWidth - 0.5,
            );
          };
          ends();
          part.onscroll = ends;
        }
      const w = box.offsetWidth,
        h = box.offsetHeight;
      if (beside) tip.place(edge, r.top);
      else if (target.matches("li, tr") && r.right + 8 + w <= window.innerWidth - 8)
        tip.place(r.right + 8, r.top);
      else
        tip.place(
          r.left + r.width / 2 - w / 2,
          r.bottom + 8 + h > window.innerHeight - 8 ? r.top - h - 8 : r.bottom + 8,
        );
    },
    // A tip by the mouse (at the window's x, y, on the side of it that has the room): a
    // title (a text, or elements) and a row for each of `rows`, [name, value], where a name
    // is a text or elements too.
    at(x, y, owner, title, rows) {
      const box = $("tip");
      if (!box) return;
      box.className = "rich";
      fillTip(box, title, rows);
      steady(box, owner);
      box.hidden = false;
      tip.owner = owner;
      shown = null;
      if (!box.matches(":popover-open")) raise(box);
      const w = (widest = box.offsetWidth),
        h = box.offsetHeight;
      tip.place(
        x + 16 + w > window.innerWidth - 8 ? x - 16 - w : x + 16,
        y + 16 + h > window.innerHeight - 8 ? y - 16 - h : y + 16,
      );
    },
    // The same, with what it says given as HTML (a page that writes its rows itself).
    html(x, y, owner, html) {
      const box = $("tip");
      if (!box) return;
      box.className = "";
      box.innerHTML = html;
      steady(box, owner);
      box.hidden = false;
      tip.owner = owner;
      shown = null;
      if (!box.matches(":popover-open")) raise(box);
      const w = (widest = box.offsetWidth),
        h = box.offsetHeight;
      tip.place(
        x + 16 + w > window.innerWidth - 8 ? x - 16 - w : x + 16,
        y + 16 + h > window.innerHeight - 8 ? y - 16 - h : y + 16,
      );
    },
    // One more tip (a .tip, of rows as for `at`), by the point x, y of the window: of
    // something that goes with what is pointed at, elsewhere on the page. It keeps clear of
    // the tip and of those before it; `unmark` takes them all away.
    mark(x, y, rows, title) {
      const box = el("div", "tip rich");
      fillTip(box, title, rows);
      const nth = marks.length;
      box.style.minWidth = (markWidest[nth] || 0) + "px";
      document.body.append(box);
      const w = (markWidest[nth] = box.offsetWidth),
        h = box.offsetHeight,
        main = $("tip");
      const left = clamp(
        x + 10 + w > window.innerWidth - 8 ? x - 10 - w : x + 10,
        8,
        window.innerWidth - w - 8,
      );
      let top = y + 10 + h > window.innerHeight - 8 ? y - 10 - h : y + 10;
      const taken = marks.map((m) => m.getBoundingClientRect());
      if (main && !main.hidden) taken.push(main.getBoundingClientRect());
      for (let again = true, n = 0; again && n < 20; n++) {
        again = false;
        for (const r of taken) {
          if (
            left < r.right + 2 &&
            left + w > r.left - 2 &&
            top < r.bottom + 2 &&
            top + h > r.top - 2
          ) {
            top = r.bottom + 3;
            again = true;
          }
        }
      }
      box.style.left = left + "px";
      box.style.top = clamp(top, 8, window.innerHeight - h - 8) + "px";
      marks.push(box);
    },
    unmark() {
      for (const m of marks.splice(0)) m.remove();
    },
  };
  const marks = [];
  // A tip by the mouse is as wide as the widest it has been since it came up (and so is each
  // of those that go with it): its numbers get longer and shorter as the mouse moves, and a
  // tip that did so with them would be hard to read.
  let widest = 0;
  const markWidest = [];
  const steady = (box, owner) => {
    if (tip.owner !== owner || box.hidden) {
      widest = 0;
      markWidest.length = 0;
    }
    box.style.minWidth = widest + "px";
  };
  // (A #tip that the page makes a popover, `popover="manual"`, is in the top layer, where an
  // open dialog is: shown again each time, so over the dialog too.)
  const lower = (box) => {
    if (box.hasAttribute("popover") && box.matches(":popover-open")) box.hidePopover();
  };
  const raise = (box) => {
    if (box.hasAttribute("popover")) box.showPopover();
  };
  // A tip's content: a title (a text, or elements; or none) and a row for each of `rows`.
  function fillTip(box, title, rows) {
    box.textContent = "";
    if (title != null) {
      const head = el("div", "t");
      head.append(...[].concat(title));
      box.append(head);
    }
    for (const [name, value] of rows) {
      const row = el("div", "r"),
        label = el("span");
      label.append(...[].concat(name));
      row.append(label, el("span", "", value));
      box.append(row);
    }
  }
  let shown = null; // what the tip of a control that shows is of: { target, hint, says, rich }
  let wide = null; // of the tip that shows: its parts that are too wide, and what it is of
  document.addEventListener("pointermove", (e) => {
    if (!wide || tip.owner !== "control" || !wide.target.isConnected) return;
    // (From its start with the mouse at the left of the entry to its end at the right; or,
    // with the mouse in the tip, the same over the part itself.)
    const inTip = $("tip").contains(e.target);
    if (!inTip && !wide.target.contains(e.target)) return;
    for (const { part, to } of wide.parts) {
      const r = (inTip ? part : wide.target).getBoundingClientRect(),
        edge = Math.min(inTip ? 60 : 20, r.width / 4);
      to(
        Math.round(
          (part.scrollWidth - part.clientWidth) *
            clamp((e.clientX - r.left - edge) / (r.width - 2 * edge), 0, 1),
        ),
      );
    }
  });
  let tipTimer = 0;
  document.addEventListener("mouseover", (e) => {
    if (!$("tip")) return;
    const sel = '[data-tip]:not([data-tip=""])' + (tip.also ? ", " + tip.also : "");
    const target = e.target.closest ? e.target.closest(sel) : null;
    clearTimeout(tipTimer);
    const box = $("tip"),
      stays = tip.owner === "control" && box.classList.contains("beside");
    // (One beside its entry stays while the mouse is in it, and for a moment on the way to
    // it or to the next entry, so it does not go and come back.)
    if (stays && box.contains(e.target)) return;
    if (!target) {
      if (stays) tipTimer = setTimeout(() => tip.hide("control"), 250);
      else tip.hide("control");
      return;
    }
    // (A control in something that has a tip with a content of its own, an entry of a list:
    // the entry's tip stays, with what the control says as its last line.)
    const host =
      tip.also && tip.content && !target.matches(tip.also) ? target.closest(tip.also) : null;
    if (host && tip.content(host)) tip.show(host, target.dataset.tip);
    else if (
      tip.now ||
      target.matches(".info") ||
      tip.owner === "control" ||
      (tip.also && target.matches(tip.also))
    )
      tip.show(target);
    else tipTimer = setTimeout(() => tip.show(target), 500);
  });
  // (A press takes the tip away, but not the one beside an entry when the press is on that
  // entry or in the tip: it stays through the click, also when the click makes the list
  // again, for the entry that is under the mouse then.)
  const besideOf = (e) => {
    const box = $("tip");
    return (
      shown &&
      tip.owner === "control" &&
      box.classList.contains("beside") &&
      e.target.closest &&
      (box.contains(e.target) || shown.target.contains(e.target))
    );
  };
  document.addEventListener(
    "pointerdown",
    (e) => {
      clearTimeout(tipTimer);
      if (!besideOf(e)) tip.hide("control");
    },
    true,
  );
  document.addEventListener("click", (e) => {
    if (
      !shown ||
      tip.owner !== "control" ||
      !tip.also ||
      !$("tip").classList.contains("beside") ||
      shown.target.isConnected
    )
      return;
    const under = document.elementFromPoint(e.clientX, e.clientY),
      entry = under && under.closest(tip.also);
    if (!entry) {
      tip.hide("control");
      return;
    }
    const control = under.closest('[data-tip]:not([data-tip=""])');
    tip.show(
      entry,
      control && control !== entry && entry.contains(control) ? control.dataset.tip : undefined,
    );
  });
  document.addEventListener("focusin", (e) => {
    const target =
      e.target.closest && e.target.closest(tip.now ? '[data-tip]:not([data-tip=""])' : ".info");
    if (target) tip.show(target);
  });
  // (Not what is in the tip itself, of a page that has controls there.)
  document.addEventListener("focusout", (e) => {
    if (!$("tip") || !$("tip").contains(e.target)) tip.hide("control");
  });

  // ---- The menus ----------------------------------------------------------------------
  // An item of a .menu: { label, icon (the paths of a lineIcon), run }, with `danger` if it
  // takes the thing away, and with `checked` (true or false) if it is one to tick, which has
  // the check mark (while it is ticked) before its icon, if it has one.
  function menuItem(item) {
    const b = el("button");
    b.type = "button";
    const tick = item.checked !== undefined;
    b.setAttribute("role", tick ? "menuitemcheckbox" : "menuitem");
    if (tick) b.setAttribute("aria-checked", item.checked);
    if (item.danger) b.className = "danger";
    b.innerHTML =
      (tick ? lineIcon(CHECK_ICON).replace("<svg", '<svg class="check"') : "") +
      (tick && !item.icon ? "" : lineIcon(item.icon || "")) +
      "<span></span>";
    b.lastChild.textContent = item.label;
    return b;
  }

  // The menu of a right-click (#menu), at the mouse: what can be done with the thing there
  // (nothing in the list is a line that parts two groups). A right-click by itself changes nothing.
  // (`lit` shows the thing the menu is of, on the page, and gives what undoes that, for when
  // the menu closes.)
  let menuLit = null;
  function openMenu(x, y, items, lit) {
    const menu = $("menu");
    closeMenu();
    menu.textContent = "";
    tip.hide();
    for (const item of items) {
      if (!item) {
        menu.appendChild(document.createElement("hr"));
        continue;
      }
      const b = menuItem(item);
      b.onclick = () => {
        closeMenu();
        item.run();
      };
      menu.appendChild(b);
    }
    menu.hidden = false;
    menu.style.left = clamp(x, 4, window.innerWidth - menu.offsetWidth - 4) + "px";
    menu.style.top = clamp(y, 4, window.innerHeight - menu.offsetHeight - 4) + "px";
    if (lit) menuLit = lit();
  }
  function closeMenu() {
    if (!$("menu") || $("menu").hidden) return;
    $("menu").hidden = true;
    if (menuLit) {
      const undo = menuLit;
      menuLit = null;
      undo();
    }
  }
  document.addEventListener(
    "pointerdown",
    (e) => {
      if ($("menu") && !$("menu").contains(e.target)) closeMenu();
    },
    true,
  );
  // (An Escape that closes a menu does only that: the page does not get it. Any other key
  // that is not for the menu closes it too, and is the page's.)
  document.addEventListener(
    "keydown",
    (e) => {
      if (!$("menu") || $("menu").hidden) return;
      if (e.key === "Escape") {
        closeMenu();
        e.stopPropagation();
        e.preventDefault();
      } else if (!$("menu").contains(e.target)) closeMenu();
    },
    true,
  );
  window.addEventListener("blur", closeMenu);
  window.addEventListener("resize", closeMenu);
  document.addEventListener("wheel", closeMenu, { capture: true, passive: true });
  document.addEventListener("contextmenu", (e) => {
    if ($("menu") && $("menu").contains(e.target)) e.preventDefault();
  });

  // A menu that shows as soon as its button `btn` is pointed at, under it, with what
  // `items()` gives then (as for openMenu), in the place of a tip; a click opens it too.
  // It is put away once the mouse has been off both for a moment (the gap between them is
  // crossed in less). The button is lit, `aria-pressed`, while it is open. An item that is
  // clicked does not put it away, the mouse being on it still: it then lists what
  // `items()` gives after that, until that is nothing.
  function hoverMenu(btn, items) {
    let away = 0;
    const fill = (list) => {
      const menu = $("menu");
      menu.textContent = "";
      for (const item of list) {
        if (!item) {
          menu.appendChild(document.createElement("hr"));
          continue;
        }
        const b = menuItem(item);
        b.onclick = () => {
          item.run();
          const next = items();
          if (next.length) fill(next);
          else closeMenu();
        };
        menu.appendChild(b);
      }
    };
    const open = (e) => {
      const list = items(),
        menu = $("menu");
      if (!list.length || (e && e.buttons)) return;
      if (!menu.hidden && btn.getAttribute("aria-pressed") === "true") return;
      const r = btn.getBoundingClientRect();
      openMenu(r.left, r.bottom + 4, list, () => {
        const move = (e) => {
          clearTimeout(away);
          if (!btn.contains(e.target) && !menu.contains(e.target))
            away = setTimeout(closeMenu, 250);
        };
        fill(list);
        btn.setAttribute("aria-pressed", "true");
        document.addEventListener("pointermove", move, true);
        return () => {
          clearTimeout(away);
          document.removeEventListener("pointermove", move, true);
          btn.removeAttribute("aria-pressed");
        };
      });
    };
    btn.addEventListener("pointerenter", open);
    btn.addEventListener("click", () => open());
  }

  // A menu of the .menubar: its button `btn` opens `menu` (a .menu) under it, filled with
  // what `items()` gives each time (as for openMenu; nothing in the list is a line that
  // parts two groups). An item to tick leaves the menu open, ticked the other way, and so
  // does one that `stays` (it changes what is ticked); any other one closes it, then runs. With one
  // menu open, pointing at another's button opens that one instead. Returns the function that opens
  // or closes it.
  const bars = [];
  function barMenu(btn, menu, items) {
    const fill = () => {
      menu.textContent = "";
      for (const item of items()) {
        if (!item) {
          menu.appendChild(document.createElement("hr"));
          continue;
        }
        const b = menuItem(item);
        if (item.items) {
          // (One that folds out: its own items show beside it, when it is pointed at.)
          b.classList.add("sub");
          b.setAttribute("aria-haspopup", "menu");
          b.insertAdjacentHTML(
            "beforeend",
            lineIcon('<path d="M8 5.500l4.500 4.500L8 14.500"/>', 14).replace(
              "<svg",
              '<svg class="more"',
            ),
          );
          const unfold = () => {
            sub.textContent = "";
            for (const inner of item.items()) {
              if (!inner) {
                sub.appendChild(document.createElement("hr"));
                continue;
              }
              const c = menuItem(inner);
              c.onclick = () => {
                inner.run();
                if (inner.checked === undefined) open(false);
                else unfold();
              };
              sub.appendChild(c);
            }
            sub.hidden = false;
            const r = b.getBoundingClientRect();
            // (Beside the menu, with the gap that a menu has under its button.)
            sub.style.left =
              clamp(
                menu.getBoundingClientRect().right + 4,
                4,
                window.innerWidth - sub.offsetWidth - 4,
              ) + "px";
            sub.style.top = clamp(r.top - 5, 4, window.innerHeight - sub.offsetHeight - 4) + "px";
            for (const o of menu.querySelectorAll(".sub")) o.classList.toggle("open", o === b);
          };
          b.onclick = unfold;
          b.addEventListener("mouseenter", unfold);
        } else {
          b.onclick = () => {
            if (item.checked === undefined && !item.stays) {
              open(false);
              item.run();
            } else {
              item.run();
              fill();
            }
          };
          b.addEventListener("mouseenter", () => {
            sub.hidden = true;
            for (const o of menu.querySelectorAll(".sub")) o.classList.remove("open");
          });
        }
        menu.appendChild(b);
      }
    };
    const sub = el("div", "menu");
    sub.hidden = true;
    sub.setAttribute("role", "menu");
    document.body.append(sub);
    const open = (on) => {
      menu.hidden = !on;
      sub.hidden = true;
      btn.setAttribute("aria-expanded", on);
      if (!on) return;
      for (const o of bars) if (o.open !== open) o.open(false);
      tip.hide();
      closeMenu();
      fill();
      const r = btn.getBoundingClientRect();
      menu.style.left = r.left + "px";
      menu.style.top = r.bottom + 4 + "px";
    };
    btn.onclick = () => open(menu.hidden);
    btn.addEventListener("mouseenter", () => {
      if (menu.hidden && bars.some((o) => !o.menu.hidden)) open(true);
    });
    document.addEventListener(
      "pointerdown",
      (e) => {
        if (!menu.contains(e.target) && !btn.contains(e.target) && !sub.contains(e.target))
          open(false);
      },
      true,
    );
    document.addEventListener(
      "keydown",
      (e) => {
        if (e.key === "Escape" && !menu.hidden) {
          open(false);
          btn.focus();
          e.stopPropagation();
          e.preventDefault();
        }
      },
      true,
    );
    window.addEventListener("blur", () => open(false));
    window.addEventListener("resize", () => open(false));
    bars.push({ open, menu });
    return open;
  }
  // Whether no menu is open (a page shows nothing of what is pointed at while one is).
  const menusClosed = () =>
    (!$("menu") || $("menu").hidden) &&
    bars.every((o) => o.menu.hidden) &&
    drops.every((o) => o.hidden);

  // A .dropdown, `host`: its button opens the list of what `items()` gives then: { label,
  // icon (the paths of a lineIcon), run }, with `selected` (true or false) if it is one of
  // the things to choose among, `checked` if it is one to tick, `tip`, and `remove`
  // ({ tip, run }) if the thing can be taken away, by a cross at its right, and `made(li)`
  // for what else the page does with its entry (one that can be dragged); nothing is a
  // line that parts two groups. `label` names the list for a screen reader, `tip` is the
  // button's. What the button shows before its arrow is what `face()` gives: { html, label
  // (what it says to a screen reader), tip }; or only an icon, `icon()`, the paths of the
  // one chosen; or nothing. The arrow keys go through the list, Enter and Space choose,
  // Escape closes it. Returns { open, show }: `show()` shows the button again, when what it
  // is of has changed.
  const drops = [];
  const CARET_ICON = '<path d="M5.5 8l4.5 4.5 4.5-4.5"/>',
    CROSS_ICON = '<path d="M5.500 5.500l9 9M14.500 5.500l-9 9"/>';
  // (`most`: how many entries show at once, of a list that can be long: the rest follows the
  // mouse up and down, as any list too long for its box, with no scrollbar.)
  // (`bare`: the button has no arrow, only its face, as a menu's three lines. `search`: the
  // list starts with a text box, the words in it faint until something is typed: only the
  // entries that have its letters in that order show, and Enter takes the first.)
  const fuzzy = (typed, text) => {
    const s = text.toLowerCase();
    let at = 0;
    for (const c of typed.toLowerCase().replace(/\s+/g, "")) {
      at = s.indexOf(c, at) + 1;
      if (!at) return false;
    }
    return true;
  };
  function dropdown(host, { label, tip: text, items, icon, face, most, floats, bare, search }) {
    host.classList.add("dropdown");
    host.textContent = "";
    const btn = el("button"),
      list = el("ul");
    btn.type = "button";
    const show = () => {
      const f = face ? face() : { html: icon && icon() ? lineIcon(icon()) : "" };
      btn.innerHTML = f.html + (bare ? "" : lineIcon(CARET_ICON, 12));
      btn.setAttribute("aria-label", f.label || label);
      if (f.tip || text) btn.dataset.tip = f.tip || text;
    };
    btn.setAttribute("aria-haspopup", "listbox");
    btn.setAttribute("aria-expanded", false);
    list.hidden = true;
    list.setAttribute("role", "listbox");
    list.setAttribute("aria-label", label);
    const open = (on) => {
      list.hidden = !on;
      btn.setAttribute("aria-expanded", on);
      if (!on) return;
      for (const o of bars) o.open(false);
      tip.hide();
      closeMenu();
      list.textContent = "";
      for (const item of items()) {
        const li = el("li");
        if (!item) {
          li.setAttribute("role", "separator");
          list.append(li);
          continue;
        }
        li.setAttribute("role", "option");
        li.tabIndex = -1;
        if (item.selected !== undefined) li.setAttribute("aria-selected", item.selected);
        if (item.checked !== undefined) li.setAttribute("aria-checked", item.checked);
        if (item.tip) li.dataset.tip = item.tip;
        if (item.icon) li.innerHTML = lineIcon(item.icon);
        li.append(el("span", "", item.label));
        // (preventDefault: inside a <label>, the click would press its first button too.)
        // (`danger`: one that takes something away. `stays`: the list stays open, and is
        // written again: one of several to tick.)
        if (item.danger) li.classList.add("danger");
        li.onclick = (e) => {
          e.preventDefault();
          open(false);
          btn.focus();
          item.run();
          show();
          if (item.stays) open(true);
        };
        if (item.remove) {
          const x = el("button", "remove");
          x.type = "button";
          x.tabIndex = -1;
          x.innerHTML = lineIcon(CROSS_ICON, 14);
          x.setAttribute("aria-label", item.remove.tip);
          x.dataset.tip = item.remove.tip;
          x.onclick = (e) => {
            e.stopPropagation();
            open(false);
            item.remove.run();
          };
          li.append(x);
        }
        if (item.made) item.made(li);
        list.append(li);
      }
      if (search) {
        const li = el("li", "search"),
          input = el("input");
        input.type = "text";
        input.autocomplete = "off";
        input.spellcheck = false;
        input.placeholder = typeof search === "string" ? search : "Search";
        input.setAttribute("aria-label", input.placeholder);
        li.append(input);
        list.prepend(li);
        li.onclick = (e) => e.stopPropagation();
        input.oninput = () => {
          for (const o of list.querySelectorAll('li[role="option"]'))
            o.hidden = !fuzzy(input.value, o.textContent);
        };
        input.onkeydown = (e) => {
          if (e.key !== "Enter") return;
          e.preventDefault();
          e.stopPropagation();
          const first = list.querySelector('li[role="option"]:not([hidden])');
          if (first) first.click();
        };
      }
      // (`floats`: in a box that scrolls, which would cut the list off, it is over the page
      // instead, from the button's left edge; it goes when something under it scrolls.)
      if (floats) {
        const r = btn.getBoundingClientRect();
        Object.assign(list.style, {
          position: "fixed",
          left: r.left + "px",
          right: "auto",
          top: r.bottom + 4 + "px",
          minWidth: r.width + "px",
          maxWidth: window.innerWidth - r.left - 8 + "px",
        });
        // (Over the button, without the room under it.)
        if (
          r.bottom + 4 + list.offsetHeight > window.innerHeight - 8 &&
          r.top - 4 - list.offsetHeight >= 8
        )
          list.style.top = r.top - 4 - list.offsetHeight + "px";
      }
      if (most) {
        const rows = [...list.children].filter((li) => li.tabIndex === -1),
          last = rows[most - 1];
        list.classList.toggle("long", rows.length > most);
        list.style.maxHeight =
          rows.length > most ? last.offsetTop + last.offsetHeight + 4 + "px" : "";
        // (From the one chosen, if that is further down.)
        const chosen = list.querySelector('[aria-selected="true"]');
        list.scrollTop = chosen
          ? Math.max(0, chosen.offsetTop - (list.clientHeight - chosen.offsetHeight) / 2)
          : 0;
      }
    };
    if (most) glide(list);
    const options = () =>
      [...list.children].filter(
        (li) => li.tabIndex === -1 && !li.hidden && !li.classList.contains("search"),
      );
    btn.onclick = () => {
      open(list.hidden);
      if (!list.hidden)
        (
          (search && list.querySelector(".search input")) ||
          list.querySelector('[aria-selected="true"]') ||
          btn
        ).focus();
    };
    host.addEventListener("keydown", (e) => {
      if (e.key === "Escape" && !list.hidden) {
        open(false);
        btn.focus();
      } else if (e.key === "ArrowDown" || e.key === "ArrowUp") {
        if (list.hidden) open(true);
        const all = options(),
          at = all.indexOf(document.activeElement);
        if (!all.length) return;
        const from =
          at < 0
            ? Math.max(
                0,
                all.findIndex((li) => li.getAttribute("aria-selected") === "true"),
              )
            : at + (e.key === "ArrowDown" ? 1 : -1);
        all[clamp(from, 0, all.length - 1)].focus();
      } else if ((e.key === "Enter" || e.key === " ") && options().includes(document.activeElement))
        document.activeElement.click();
      else return;
      e.preventDefault();
      e.stopPropagation();
    });
    document.addEventListener(
      "pointerdown",
      (e) => {
        if (!host.contains(e.target)) open(false);
      },
      true,
    );
    window.addEventListener("blur", () => open(false));
    if (floats)
      window.addEventListener(
        "scroll",
        (e) => {
          if (!list.hidden && !list.contains(e.target)) open(false);
        },
        true,
      );
    host.append(btn, list);
    drops.push(list);
    show();
    return { open, show };
  }
  // A dropdown of a few things with an icon each, of which it shows the one chosen:
  // `options` (value -> [label, icon paths]), `value` the one it starts with; `pick` gets
  // the value chosen. `what` names the choice. A `compact` one shows only the icon, with the
  // label in its tip. Returns the function that sets the value it shows.
  function choice(host, options, value, what, pick, compact) {
    const d = dropdown(host, {
      label: what,
      face: () => ({
        html: lineIcon(options[value][1]) + (compact ? "" : `<span>${options[value][0]}</span>`),
        label: `${what}: ${options[value][0]}`,
        tip: compact ? `${what}: ${options[value][0]}` : "",
      }),
      items: () =>
        Object.entries(options).map(([key, [name, paths]]) => ({
          label: name,
          icon: paths,
          selected: key === value,
          run: () => {
            value = key;
            d.show();
            pick(key);
          },
        })),
    });
    return (v) => {
      value = v;
      d.show();
    };
  }

  // ---- What the page asks -------------------------------------------------------------
  // In a dialog of the theme (a dialog.dialog, made here when it is first needed), opened as
  // a modal one: in the middle of the window, over the page blurred.
  function dialogBox() {
    let box = $("ui-dialog");
    if (!box) {
      box = el("dialog", "dialog");
      box.id = "ui-dialog";
      box.setAttribute("aria-labelledby", "ui-dialog-title");
      box.innerHTML =
        '<form method="dialog"><h2 id="ui-dialog-title"></h2><label class="ask"><span></span><input type="text" autocomplete="off" spellcheck="false"></label>' +
        '<p class="say"></p><p class="note problem" role="alert"></p><div class="buttons"></div></form>';
      document.body.append(box);
    }
    return box;
  }
  function openDialog(box, { title, icon }, asks) {
    const head = box.querySelector("h2");
    head.innerHTML = (icon ? lineIcon(icon, 18) : "") + "<span></span>";
    head.lastChild.textContent = title;
    box.querySelector(".ask").style.display = asks ? "" : "none";
    box.querySelector(".problem").style.display = asks ? "" : "none";
    box.querySelector(".say").style.display = asks ? "none" : "";
    box.returnValue = "";
    tip.hide();
    closeMenu();
    for (const o of bars) o.open(false);
    box.showModal();
  }
  // (Any of the page's dialogs: this one, or one a page makes of its own.)
  const asking = () => !!document.querySelector("dialog.dialog[open]");
  // Ask for a text (a name to save under): gives it, or nothing if the answer is not to.
  // `check(text)` says what is wrong with one, if something is; `ok` is what the button that
  // goes on says, or a function of the text that gives it.
  // (`offers`: names that there are already, as a layout's to save over. Those that what is
  // typed is part of are listed under the text box, a `.list.offers`: a click on one, or the
  // arrow keys, puts it into the box; the one that is there exactly is marked.)
  function ask({
    title,
    icon,
    label,
    value = "",
    ok = "OK",
    check = () => "",
    offers = null,
    offersTip = "",
    offersTitle = "",
    also = null,
  }) {
    const box = dialogBox();
    if (box.open) return Promise.resolve(null);
    const input = box.querySelector("input"),
      buttons = box.querySelector(".buttons");
    const cancel = el("button", "", "Cancel"),
      go = el("button", "primary");
    cancel.type = "button";
    go.type = "submit";
    buttons.textContent = "";
    buttons.append(cancel, go);
    box.querySelector(".ask span").textContent = label;
    input.value = value;
    box.querySelector(".offers")?.remove();
    // (`also`: what else the page asks with the name, made by it, under the text box.)
    box.querySelector(".also")?.remove();
    if (also) {
      const more = el("div", "also");
      more.append(also);
      box.querySelector(".ask").after(more);
    }
    // (What they are, `offersTitle`, is said over them: "Existing layouts".)
    const list = offers && offers.length ? el("ul", "list") : null,
      offered = list ? el("div", "offers") : null;
    let typed = value;
    if (list) {
      if (offersTitle) offered.append(el("span", "head", offersTitle));
      offered.append(list);
      (box.querySelector(".also") || box.querySelector(".ask")).after(offered);
    }
    const offer = () => {
      if (!list) return;
      const v = input.value.trim(),
        part = typed.trim().toLowerCase();
      const those = offers.filter((name) => name.toLowerCase().includes(part));
      list.textContent = "";
      offered.hidden = !those.length;
      for (const name of those) {
        const li = el("li", "", name);
        li.setAttribute("aria-selected", String(name === v));
        if (offersTip) li.dataset.tip = offersTip;
        li.onmousedown = (e) => e.preventDefault();
        li.onclick = () => {
          input.value = name;
          look();
          input.focus();
        };
        list.append(li);
      }
    };
    const look = () => {
      offer();
      const v = input.value.trim(),
        problem = v ? check(v) : "";
      box.querySelector(".problem").textContent = problem;
      go.textContent = typeof ok === "function" ? ok(v) : ok;
      go.disabled = !v || !!problem;
    };
    return new Promise((resolve) => {
      input.oninput = () => {
        typed = input.value;
        look();
      };
      cancel.onclick = () => box.close("");
      box.onkeydown = !list
        ? null
        : (e) => {
            if (e.key !== "ArrowDown" && e.key !== "ArrowUp") return;
            const those = [...list.children].map((li) => li.textContent);
            if (!those.length) return;
            e.preventDefault();
            const at = those.indexOf(input.value.trim()),
              to =
                e.key === "ArrowDown" ? (at + 1) % those.length : (at <= 0 ? those.length : at) - 1;
            input.value = those[to];
            look();
            list.children[to].scrollIntoView({ block: "nearest" });
          };
      box.onclose = () => {
        tip.hide();
        resolve(box.returnValue === "ok" ? input.value.trim() : null);
      };
      box.querySelector("form").onsubmit = (e) => {
        e.preventDefault();
        look();
        if (!go.disabled) box.close("ok");
      };
      openDialog(box, { title, icon }, true);
      look();
      input.focus();
      input.select();
    });
  }
  // Ask which way to go on: `say` is what it is about, `buttons` the ways, each { label,
  // value, cls ("primary", "danger"), icon, tip }, with `key` if a key does the same ("s",
  // or "shift+s") and `focus` for the one that has the keyboard at first (else the first).
  // Gives the value of the one pressed, or nothing (Esc, or a button without a value, as
  // Cancel).
  function choose({ title, icon, say, buttons }) {
    const box = dialogBox();
    if (box.open) return Promise.resolve(null);
    const row = box.querySelector(".buttons");
    row.textContent = "";
    box.querySelector(".say").textContent = say;
    box.querySelector(".offers")?.remove();
    box.querySelector(".also")?.remove();
    return new Promise((resolve) => {
      let answer = null,
        first = null;
      for (const b of buttons) {
        const btn = el("button", b.cls || "");
        btn.type = "button";
        btn.innerHTML = (b.icon ? lineIcon(b.icon) : "") + "<span></span>";
        btn.lastChild.textContent = b.label;
        if (b.tip) btn.dataset.tip = b.tip;
        btn.onclick = () => {
          answer = b.value === undefined ? null : b.value;
          box.close("ok");
        };
        row.append(btn);
        if (b.focus) first = btn;
      }
      box.onkeydown = (e) => {
        if (e.ctrlKey || e.metaKey || e.altKey) return;
        const k = (e.shiftKey ? "shift+" : "") + (e.key || "").toLowerCase(),
          at = buttons.findIndex((b) => b.key === k);
        if (at < 0) return;
        // (Not also the page's key, once the dialog is closed.)
        e.preventDefault();
        e.stopPropagation();
        row.children[at].click();
      };
      box.querySelector("form").onsubmit = (e) => e.preventDefault();
      box.onclose = () => {
        tip.hide();
        resolve(answer);
      };
      openDialog(box, { title, icon }, false);
      (first || row.firstChild).focus();
    });
  }

  // ---- What the browser remembers -----------------------------------------------------
  // A tool's options that are not about one thing it works on are the same for all of them,
  // and remembered in a cookie (not in localStorage, which is kept per port: a page is on
  // another port when its usual one is taken). `cookie(name)` reads and writes them, as one
  // object: read() gives {} if there is nothing, or nothing that can be read.
  // (One cookie holds about 4000 characters: longer, it is written as several, `name`,
  // `name_p1`…, which are read as one.)
  function cookie(name) {
    const PART = 3600,
      MOST = 12;
    const got = (n) => {
      const m = document.cookie.match(
        new RegExp("(?:^|; )" + name + (n ? "_p" + n : "") + "=([^;]*)"),
      );
      return m ? m[1] : null;
    };
    const put = (n, v, age) => {
      document.cookie = `${name}${n ? "_p" + n : ""}=${v}; max-age=${age}; path=/; SameSite=Lax`;
    };
    return {
      read() {
        try {
          let all = got(0);
          if (all === null) return {};
          for (let n = 1, more; n < MOST && (more = got(n)) !== null; n++) all += more;
          const saved = JSON.parse(decodeURIComponent(all));
          return saved && typeof saved === "object" ? saved : {};
        } catch (e) {
          return {};
        }
      },
      // (Browsers keep a cookie for about a year at most; each change renews it.)
      write(value) {
        try {
          const all = encodeURIComponent(JSON.stringify(value)),
            parts = [];
          // (Not cut inside a %XX.)
          for (let at = 0; at < all.length;) {
            let to = Math.min(all.length, at + PART);
            while (to < all.length && (all[to - 1] === "%" || all[to - 2] === "%")) to--;
            parts.push(all.slice(at, to));
            at = to;
          }
          if (parts.length > MOST) return;
          parts.forEach((v, n) => put(n, v, 400 * 86400));
          for (let n = Math.max(1, parts.length); n < MOST && got(n) !== null; n++) put(n, "", 0);
        } catch (e) {}
      },
    };
  }

  // ---- The tab's icon -----------------------------------------------------------------
  // The page's logo (an svg.logo), with the colours that the theme gives its parts written
  // into it: an icon is a file of its own, which does not see the page's CSS.
  function tabIcon() {
    const logo = document.querySelector(".logo"),
      icon = document.querySelector('link[rel="icon"]');
    if (!logo || !icon) return;
    const copy = logo.cloneNode(true),
      parts = logo.querySelectorAll("[class]");
    copy.setAttribute("xmlns", SVG);
    copy.querySelectorAll("[class]").forEach((part, i) => {
      const css = getComputedStyle(parts[i]);
      for (const name of ["fill", "stroke", "opacity"]) part.setAttribute(name, css[name]);
      part.removeAttribute("class");
    });
    icon.type = "image/svg+xml";
    icon.href =
      "data:image/svg+xml," + encodeURIComponent(new XMLSerializer().serializeToString(copy));
  }

  // ---- Asking the server over and over ------------------------------------------------
  // Call `ask` every `ms` milliseconds, but only while the page is in use: its tab shows,
  // in the window that has the keyboard. Nothing is asked otherwise (and the server stops,
  // see serve.py); back in use, it is asked at once. With `unfocused`, the keyboard is not
  // needed: for a page that shows what is sent from another window, beside it.
  const inUse = () => !document.hidden && document.hasFocus();
  function whileInUse(ask, ms, { unfocused = false } = {}) {
    let timer = 0;
    const watch = () => {
      clearInterval(timer);
      timer = 0;
      if (document.hidden || (!unfocused && !document.hasFocus())) return;
      ask();
      timer = setInterval(ask, ms);
    };
    watch();
    document.addEventListener("visibilitychange", watch);
    if (!unfocused) {
      window.addEventListener("focus", watch);
      window.addEventListener("blur", watch);
    }
  }

  // ---- The width of a tool's panel ----------------------------------------------------
  // The gap after a tool's .side is a bar that is dragged to give the panel another width
  // (as the gaps between a work area's parts are, in the pages that have those), from
  // `least` up to `most` (and half the window); a double click gives it the theme's width
  // again. `width` is the one it starts with (0: the theme's); `keep(width)` is told each
  // one it is given when it is let go (0 for the theme's), to remember it. What it gives
  // back has `fit(width)`: the page's own width for the panel in the place of the theme's
  // (what its content needs), which it has until it is dragged to another.
  function sideWidth(width, keep, { least = 280, most = 720 } = {}) {
    const main = document.querySelector("body.tool main"),
      side = main && main.querySelector(".side");
    if (!side) return { fit() {} };
    const within = (w) =>
      Math.round(clamp(w, least, Math.max(least, Math.min(most, window.innerWidth / 2)))) + "px";
    const bar = el("div", "side-bar");
    main.append(bar);
    const place = () => {
      // (In the gap: the panel's right edge, as high as the panel.)
      Object.assign(bar.style, {
        left: side.offsetLeft + side.offsetWidth + "px",
        top: side.offsetTop + "px",
        height: side.offsetHeight + "px",
      });
    };
    const set = (w) => {
      if (w > 0) main.style.setProperty("--side-width", within(w));
      else main.style.removeProperty("--side-width");
      place();
    };
    set(width);
    new ResizeObserver(place).observe(main);
    bar.addEventListener("pointerdown", (e) => {
      if (e.button !== 0) return;
      e.preventDefault();
      bar.setPointerCapture(e.pointerId);
      bar.classList.add("held");
      document.body.classList.add("side-held");
      tip.hide();
      const x0 = e.clientX,
        w0 = side.offsetWidth;
      bar.onpointermove = (m) => set(w0 + m.clientX - x0);
      const done = () => {
        bar.onpointermove = bar.onpointerup = bar.onpointercancel = null;
        bar.onlostpointercapture = null;
        bar.classList.remove("held");
        document.body.classList.remove("side-held");
        keep(main.style.getPropertyValue("--side-width") ? side.offsetWidth : 0);
      };
      // (Also when the pointer is lost otherwise: the window left in the drag.)
      bar.onpointerup = bar.onpointercancel = bar.onlostpointercapture = done;
    });
    bar.addEventListener("dblclick", () => {
      set(0);
      keep(0);
    });
    return {
      fit(w) {
        const now = w > 0 ? within(w) : "";
        if (main.style.getPropertyValue("--side-default") === now) return;
        if (now) main.style.setProperty("--side-default", now);
        else main.style.removeProperty("--side-default");
        place();
      },
    };
  }

  // A panel's cards that are more than there is room for have no scrollbar (`.cards.arrows`):
  // a faint arrow at the top or the bottom says that there is more that way (a `.more` of
  // the panel, over the cards' edge). `arrows(cards)` sets that up, and gives the function
  // that looks again (it does so itself when the box scrolls or anything in it gets another
  // size).
  function arrows(cards) {
    const side = cards.parentElement,
      up = el("div", "more up"),
      down = el("div", "more down");
    up.innerHTML = lineIcon('<path d="M5.5 12l4.500-4.500 4.500 4.500"/>', 14);
    down.innerHTML = lineIcon('<path d="M5.5 8l4.500 4.500 4.500-4.500"/>', 14);
    cards.classList.add("arrows");
    side.append(up, down);
    let frame = 0;
    const look = () => {
      frame = 0;
      up.style.top = cards.offsetTop + "px";
      down.style.top = cards.offsetTop + cards.offsetHeight - down.offsetHeight + "px";
      up.classList.toggle("on", cards.scrollTop > 1);
      down.classList.toggle("on", cards.scrollTop < cards.scrollHeight - cards.clientHeight - 1);
    };
    const later = () => {
      if (!frame) frame = requestAnimationFrame(look);
    };
    const sizes = new ResizeObserver(later);
    const watch = () => {
      sizes.disconnect();
      sizes.observe(cards);
      for (const c of cards.children) sizes.observe(c);
      later();
    };
    new MutationObserver(watch).observe(cards, {
      childList: true,
      attributes: true,
      attributeFilter: ["hidden"],
      subtree: true,
    });
    cards.addEventListener("scroll", later, { passive: true });
    watch();
    return later;
  }
  // A box that scrolls sideways (a table wider than its card, in a `.scroll`) does so by the
  // mouse wheel too, while there is more of it to a side; else the wheel is the page's.
  function wheelAcross(box) {
    box.addEventListener(
      "wheel",
      (e) => {
        if (e.ctrlKey || box.scrollWidth <= box.clientWidth + 1) return;
        const by =
          (Math.abs(e.deltaX) > Math.abs(e.deltaY) ? e.deltaX : e.deltaY) *
          (e.deltaMode === 1 ? 16 : 1);
        e.preventDefault();
        box.scrollLeft += by;
      },
      { passive: false },
    );
  }

  return {
    $,
    clamp,
    SVG,
    el,
    themeColor,
    lineIcon,
    CHECK_ICON,
    CROSS_ICON,
    keyDot,
    press,
    calc,
    number,
    tip,
    openMenu,
    closeMenu,
    hoverMenu,
    barMenu,
    menusClosed,
    dropdown,
    choice,
    glide,
    ask,
    choose,
    asking,
    cookie,
    tabIcon,
    inUse,
    whileInUse,
    sideWidth,
    wheelAcross,
    arrows,
  };
})();
