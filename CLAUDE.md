# Notes for Claude

## Web pages: one theme

A script that shows a web page (`gui sleep_stats`, `gui refresh_stats`, `gui scan_image`, and the
list of them at http://gui.localhost) uses the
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
  the title, a `.meta` line and `.controls`, then `main` with `.card`s. A tool (`gui scan_image`)
  fills the window, `<body class="tool">`: the same `.top` line, then `main` with a `.side` panel
  next to a `.work` area that the page lays out. What the tool works on is chosen at the
  panel's top, in a `.picker` (a button as wide as the panel, which names it, with a `.state` circle before
  the name: filled while it is as it was last saved, a ring, `.changed`, once it is changed): its list, a
  `.browse`, takes the place of the cards and of the main action while it is open, with a row
  of its own actions above it (a `.foot` too, with a `button.primary.other`, in `--accent-2`). The panel's cards are in `.cards`, which
  scrolls (settings as `.field`s, `.list`s, `.buttons`, colours to pick as `.swatches`); the one
  main action, a `button.primary`, is in the panel's `.foot` below them, always in view; what
  else is done with the whole thing stands beside it there, each with an icon (save it as
  another; delete it, a `button.danger`, which asks to be pressed again, `.armed`, before it
  does). What the page has to ask (a name to save under) it asks in a `dialog.dialog`, opened
  as a modal one, not with the browser's `prompt`: in the middle of the window, over the page
  blurred as behind glass, with its title, an `.ask` (a label over a text box, a
  `.note.problem` under it) and its `.buttons`, the one that goes on a `button.primary`. A dialog
  that only asks which way to go on (leaving an image with changes that are not saved) has
  what it says, a `.say`, for the `.ask`, and a button for each way, those that
  save something filled, with an icon (`.primary`, `.primary.other`), one that loses
  something a `button.danger`; the keys of those ways work in it
  too, and several things it is about are a `.list` in it. A page cannot ask in a dialog of its own when its tab is closed: with
  something not saved it has the browser ask whether to leave (`beforeunload`), and asks in
  its dialog if the answer is to stay. Modes
  and other either-or choices are a `.seg` of buttons, each with its label again in `data-label`
  (which keeps the group's width the same whichever is pressed), and an icon before the label if
  it is a tool; a choice among things with an
  icon each (the shape to draw) is a `.dropdown`, which can also follow a button of a `.seg`. One can stand
  beside a `.foot`'s action (how the list is sorted). The mouse wheel only scrolls and zooms: it does not
  change sliders or number boxes (over the work area, with Ctrl held, it steps the size of the brush in use, with Shift too its
  feather). A right-click never changes anything (a drag with the right button sizes the brush in use): it opens a `.menu` of
  what can be done with the thing under the mouse, each item with an icon (`.danger` if it takes
  the thing away). A button that is only an icon is a `button.icon`, with a title. What only the
  tool in use needs (its sizes, colours, what it has selected, its "Clear all") is not in the
  panel but in the `.options` of the top line, before the tools: a group for each tool, of
  which the page shows the one in use, with a size or other number as an `.opt` (its name, a
  short slider and a number box); in a window too narrow for one line they are a line of their
  own. What a control does shows when it is pointed at, in the page's own tooltip, the same for
  all: it is the control's `data-tip`, which the page shows in `#tip` (never a `title`: the
  browser's own tooltip looks different). A tip is short, and starts with the control's
  shortcut, if it has one, in parentheses, wherever on the page it is ("(Shift+O) Open the
  newest image"); several shortcuts are all there, with commas between ("(P, Esc) Drag to
  move the view"). Help is not written out: it is the `data-tip` of an `.info` (a small "i") after the
  title or name it is about (kept with it by a `.lbl`), which the page shows in `#tip` when it
  is pointed at. An either-or choice of the panel is one line of `.pairs`: its name, then its
  `.seg`. After the title, a `.menubar` has the tool's menus, as a program's menu bar does:
  each a button that opens a `.menu` under it, whose items to tick (`aria-checked`) have a
  check mark for their icon, and whose groups an `hr` parts.
- A tool's options that are not about one image (sizes, shapes, a palette) are the same for
  every image and remembered in a cookie, not in localStorage: that is kept per port, and a
  page is on another port when its usual one is taken.
- The view of what a tool works on (how far it is zoomed, and where it is panned to) is the
  user's: only they change it. The page sets it once, when the thing is opened for the first
  time in a session (to all of it); after that undo and redo, a change to it, going to another
  one and back, and a reload of the page all leave the view as it was (kept in sessionStorage).
  To see all of it again is a command of the user's (`gui scan_image`: Fit to Window, F).
- A canvas takes its colours from the same variables (read with `getComputedStyle`), also what it
  draws over an image (`--paper`, `--shade`, `--handle`, and the pens to draw on it with,
  `--pen-1` to `--pen-8`).
- No libraries and nothing from the network: the pages work offline. Charts are drawn by the
  page's own `app.js` (SVG for a few marks, canvas for many).
- One command, `bin/gui`, starts them all: `gui NAME` runs the tool in `bin/ui/NAME/` with the
  arguments after it, `gui list` lists the tools and `gui help` says so. A new tool needs no
  change to `bin/gui`, only its directory, and no command of its own in `bin/`.
- A tool's page is at `http://NAME.localhost` at any time, with no command left running, and
  the list of the pages at `http://gui.localhost` (`bin/ui/home/static/`: only the title and, in the
  middle of the window, a button for each, an `a.go`, what it is in its `data-tip`, which
  shows beside it as plain text; another program's page is listed in `PAGES` of
  `bin/ui/router.py`, and the order is its `ORDER`). `bin/ui/router.py` passes a request on by its name, and starts the
  tool for it (the user units `gui-router.socket` and `gui@NAME.socket` in
  `config/systemd-user`, behind `scripts/systemd/gui-proxy.socket` on port 80; provision's
  `set_up_gui_pages`). A new tool needs none of this changed, only its directory. `gui NAME`
  from a shell opens that page; with `--local` (or where this is not set up) it serves the
  page itself on a port of 127.0.0.1 until Ctrl+C, as the tests do.
- Nothing runs or asks for anything while no page is looked at. A tool's server gets its
  socket and its main loop from `bin/ui/serve.py` (`serve.start(NAME, Handler).run(TITLE)`),
  which stops it after 10 minutes without a request (the next one starts it again), and
  refuses requests that are not its own page's. So a server keeps nothing in memory that it
  can't read again when it starts (`gui scan_image` notes the directories it shows in
  `~/.local/state/scan_image/shown.json`), and a page asks its server for something over and
  over only while it is in use: its tab shows, in the window that has the keyboard (not
  `document.hidden`, and `document.hasFocus()`). Back in use, it catches up at once, to what
  it would show had it been in use all along, in the view it was left with.
- The layout follows the existing pages: `gui NAME` runs `bin/ui/NAME/server.py`, which serves
  `bin/ui/NAME/static/` (`index.html`, `style.css`, `app.js`).
  It has a line `# gui: ...` near its top that says in a few words what it shows (`gui list`
  prints these, and the list at `http://gui.localhost` shows them as the tips, under the
  page's `<title>`), and names itself `gui NAME` in its help and messages. A tool that has
  nothing to show on some machines has a line `# gui-if: PATTERN` after it: where no
  file matches the pattern (`gui sleep_stats`, without a battery), the tool is in neither
  list, `gui NAME` does not start it and its page is refused.
  `gui scan_image` is the exception: it is `bin/ui/scan_image/scan_image.py` (a `NAME.py` goes
  before `server.py`), one Python script, which also works without the page (`--batch`), and
  serves `bin/ui/scan_image/static/` itself.

## gui scan_image (bin/ui/scan_image/scan_image.py): saved settings must stay compatible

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
