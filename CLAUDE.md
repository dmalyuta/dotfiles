# Notes for Claude

## Web pages: one theme

A script that shows a web page (`bin/sleep_stats`, `bin/refresh_stats`, `bin/edit_image`) uses the
default theme, `bin/ui/theme.css`: dark, cards on a near-black page, the same type sizes, buttons,
form controls, tiles, tables, legends and tooltip everywhere.

- The page links `theme.css` first (its server serves `bin/ui/theme.css` at `/theme.css`), then
  its own `style.css` with only what that page needs.
- Use the theme's variables for every colour: text, surfaces, grid, the categorical colours
  (`--cat-1` to `--cat-6`) and the status colours (`--good`, `--warn`, `--critical`). A page gives
  them names of its own in its `style.css` (as `--ev-sleep: var(--cat-1)`), and never writes a
  colour value outside `theme.css`.
- Something that several pages could use (a new component, another colour) goes into
  `theme.css`, and is checked on every page that links it.
- A page is one of two kinds. A report (the stats pages) scrolls as a whole: a `.top` line with
  the title, a `.meta` line and `.controls`, then `main` with `.card`s. A tool (`edit_image`)
  fills the window, `<body class="tool">`: the same `.top` line, then `main` with a `.side` panel
  next to a `.work` area that the page lays out. The panel's cards are in `.cards`, which
  scrolls (settings as `.field`s, `.list`s, `.buttons`, colours to pick as `.swatches`); the one
  main action, a `button.primary`, is in the panel's `.foot` below them, always in view. Modes
  and other either-or choices are a `.seg` of buttons. The mouse wheel only scrolls and zooms:
  it does not change sliders or number boxes.
- A canvas takes its colours from the same variables (read with `getComputedStyle`), also what it
  draws over an image (`--paper`, `--shade`, `--handle`, and the pens to draw on it with,
  `--pen-1` to `--pen-8`).
- No libraries and nothing from the network: the pages work offline. Charts are drawn by the
  page's own `app.js` (SVG for a few marks, canvas for many).
- The layout follows the existing pages: `bin/NAME` starts `bin/ui/NAME/server.py`, which serves
  `bin/ui/NAME/static/` (`index.html`, `style.css`, `app.js`) on 127.0.0.1 and opens the browser.
  `bin/edit_image` is the exception: it is one Python script, which also works without the page
  (`--batch`), and serves `bin/ui/edit_image/static/` itself.

## bin/edit_image: saved settings must stay compatible

Each commit of an image (GUI or `--batch`) saves the settings, erase boxes and
crop box it was made with in `.edit_image_originals/<name>.json`, next to the
image. The GUI starts from that file when the image is opened again. These
files are kept long term, so any change to the script must keep them working
in both directions:

- **Backward compatible:** a newer script must load every file an older one
  wrote, using defaults for anything missing.
- **Forward compatible:** an older script must load a file a newer one wrote,
  ignoring what it does not know, and must not drop those unknown fields when
  it commits again.

Concretely, when changing the script:

- Never rename a setting or saved field, or change what its value means. Add
  a new name instead.
- A new setting that changes the output needs a `saved_default` in `SETTINGS`:
  the value that reproduces the old output, used for files written before the
  setting existed. Its normal `default` can differ.
- A new field that supersedes an old one (like `crop_quad` over `crop`) is
  written together with the old field's best approximation, and records that
  approximation, so a later change by an older version (which only updates
  the old field) can be detected and the stale new field ignored.
- Reading a saved file must never fail: ignore unknown or invalid entries and
  clamp out-of-range values.
- Writing keeps unknown fields and settings of the existing file.
- GUI-only state (for example the min-area histogram window) goes under `gui`.
- Bump `SAVED_FORMAT` only if no compatible change is possible. Older versions
  then refuse to commit over such files.
- Keep the "Saved settings" comment block in the script in sync with these
  rules, and test a round trip against an old file (e.g. one without the new
  field) after any change.
