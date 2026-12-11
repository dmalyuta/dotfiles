// The list of the tools: the glow of its buttons, and the tooltip of the theme's pages, which says what the button
// pointed at (or reached with Tab) leads to. It is the button's data-tip, shown in #tip: here
// as plain text to the right of the button (under it in a window too narrow for that).
const tip = document.getElementById('tip');

function show(el) {
  if (!el) { tip.hidden = true; return; }
  tip.textContent = el.dataset.tip;
  tip.hidden = false;
  const r = el.getBoundingClientRect(), gap = 24;
  tip.style.maxWidth = '';
  if (r.right + gap + 160 <= innerWidth - 16) {
    tip.style.maxWidth = Math.min(300, innerWidth - 16 - r.right - gap) + 'px';
    tip.style.left = r.right + gap + 'px';
    tip.style.top = r.top + r.height / 2 - tip.offsetHeight / 2 + 'px';
  } else {
    tip.style.left = Math.max(16, r.left + r.width / 2 - tip.offsetWidth / 2) + 'px';
    tip.style.top = r.bottom + 14 + 'px';
  }
}

// The glow of a button is where the mouse is on it: --x and --y of the button, see style.css.
// A button is much wider than tall, and the glow is wider than the button is tall: so that it
// follows the mouse up and down as plainly as sideways, it goes UP times as far from the
// button's middle line as the mouse is (at the top edge, only the top glows).
const UP = 4, FAR = 50;
document.addEventListener('pointermove', ev => {
  const el = ev.target.closest?.('.go');
  if (!el) return;
  const r = el.getBoundingClientRect();
  el.style.setProperty('--x', ev.clientX - r.left + 'px');
  // (No further than FAR beyond the edge, where that edge still glows in full.)
  const y = r.height / 2 + (ev.clientY - r.top - r.height / 2) * UP;
  el.style.setProperty('--y', Math.max(-FAR, Math.min(r.height + FAR, y)) + 'px');
});

const tipped = ev => ev.target.closest?.('[data-tip]:not([data-tip=""])') || null;
document.addEventListener('mouseover', ev => show(tipped(ev)));
document.addEventListener('focusin', ev => show(tipped(ev)));
document.addEventListener('focusout', () => show(null));
// (Back on this page from the one that was opened: nothing is pointed at yet.)
addEventListener('pageshow', () => show(null));
