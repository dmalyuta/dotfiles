# Notes for Claude

## Web pages: one theme

A script that shows a web page (`gui sleep_stats`, `gui refresh_stats`, `gui scan_image`,
`gui control_plots`, and the list of them at http://gui.localhost) uses the
default theme, `bin/ui/theme.css`: dark, cards on a near-black page, the same type sizes, buttons,
form controls, tiles, tables, legends and tooltip everywhere.

- The page links `theme.css` first (its server serves `bin/ui/theme.css` at `/theme.css`), then
  its own `style.css` with only what that page needs.
- What the pages do alike is shared too, not copied: `bin/ui/ui.js` (served at `/ui.js`, loaded
  before the page's `app.js`), which every page uses. It has the tip (`ui.tip`: of a
  control's `data-tip`; of what the page says has one, `tip.also` and `tip.content`, which
  for an entry of a list shows beside it, a little see-through until the mouse is in it, and
  stays over the entry's own buttons; by the mouse, `tip.at` or, with rows that the page
  writes, `tip.html`; more by a point, `tip.mark`; at once and in a place of the page's
  own, `tip.now` and `tip.where`), the right-click menu and the menu bar's menus
  (`ui.openMenu`, which can light the thing it is of; `ui.barMenu`, whose items can fold out,
  `items`, or stay open, `stays`), a `.dropdown` (`ui.dropdown`: what its button shows is its
  `face`; `ui.choice` for one of a few things with an icon each), what the page asks in a
  `dialog.dialog` (`ui.ask` for a name, `ui.choose` for which way to go on, with a key for
  each way), a list or a tip too long for its box, which follows the mouse (`ui.glide`, a
  tip's `.wide`), the options that a cookie remembers (`ui.cookie`), the tab's icon made
  from the page's `svg.logo` (`ui.tabIcon`), whether the page is in use and asking the
  server only while it is (`ui.inUse`, `ui.whileInUse`), and small things (`ui.themeColor`,
  `ui.lineIcon`, `ui.press`). A page's `app.js` has only what that page does (as the dialog
  of `gui scan_image` that asks before the page is closed, which saves and says how that
  went); what a second page would need as well is moved into `ui.js` (and its looks into
  `theme.css`: the top line's `.brand`, a work area's `.pane` with its `.stage`), and every
  page that uses it is checked: its looks against a screenshot of before, and what it does.
- Sharing comes first: before a page gets a control, a look or a behaviour, look for it in
  `theme.css`, `ui.js` and the other pages, and use that one (a number to set is a `.field`
  with its slider and number box, as in `gui scan_image`'s panel; a choice with icons a
  `.dropdown`, whose button shows the icon of the one chosen). What is not there yet and
  another page could use is written into the shared files, not into the page.
- The entries of a `.list` have no gap between them: the mouse is always on one of them.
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
  page's own `app.js` (SVG for a few marks, canvas for many). The one exception is
  `gui control_plots`, whose plots are BokehJS figures: BokehJS is in the tool's
  `static/vendor/` (its version in the files' names, so the browser keeps them), not fetched,
  and takes its colours and font from the theme's variables. Its own toolbar, legend and
  hover are not used: the tools are a `.seg` of the top line, the legend the panel's `.list`,
  and what is pointed at shows in `#tip`.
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
  (`gui control_plots` asks while its tab shows, with or without the keyboard: what it shows
  is sent from another window, the one Julia is run in, with the page beside it.)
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

## gui control_plots (bin/ui/control_plots): what Julia sends

`control_plots(G; ...)` of the Julia package `config/julia/ControlPlots` (in Julia's default
environment by provision's `install_julia`; the method for ControlSystems.jl's systems is its
extension in `ext/`) is the only way in. It writes the transfer functions of its Julia
process to `~/.local/state/control_plots/plots.json`, in the place of the file before: no
server runs for it, the page reads the file when it is looked at. The first call of a process
starts a new `run`, which drops what was shown and has the page fit its views again.

- Julia and VS Code use an installed copy of the package, not `config/julia/ControlPlots`
  itself: after a change to it, run `config/julia/install` (which says why: the Julia
  language server does not know a `Pkg.develop`ed package outside its workspace).
- With Sync on (a button of the top line), what is pointed at in one plot shows in the others
  at the same frequency, each dot with a tip of its own that says what that plot's tip would (`ui.tip.mark`, `pointRows`).
  It never moves a view: a point outside another plot's view has no dot there. (The root
  locus is not of a frequency, and has no part in it.)
- Which plots show is a tree of splits (`prefs.split` in `app.js`, in the cookie): "Default"
  is the Bode plot beside the Nyquist plot over the Nichols chart, a plot's button shows it
  alone, and a button (or a plot, by its title) dragged onto a plot shows it in the half of
  that plot nearest the mouse. The gaps between plots are dragged to size them (two in one line together; one alone
  with Shift, or once it was held still for half a second, when it is dashed; one that crosses
  a line of gaps comes apart there the same way, `transpose`). A tip by the mouse keeps the
  widest width it has had, so its numbers stand still, and a plot's
  × hides it. The root locus is of one transfer function, the one chosen in the list (an
  icon before its eye), each branch in a colour of its own (the two from a pair of complex
  poles in one, the lower in dots). The page works it out from the zeros, poles and gain,
  for the view that shows, as the curves are (`locusPoints`).
- A transfer function is sent as what it is (`kind` "zpk": zeros, poles, gain, delay), not
  as points of its curves. The page works the curves out for the view that shows, each time
  it changes (`bodePoints`, `curvePoints` in `app.js`), so a curve is as fine as the screen at
  any zoom. Only what is not a rational function with a delay is sent as samples (`kind`
  "samples"), which the page reads between.
- The time responses (of an impulse, a unit step and a unit ramp, a plot each; the button
  of the top line is of the one that its `.dropdown` chooses) are worked out by the page
  too, for the view that shows (`makeTime`, `timePoints`), of the transfer functions that
  `control_plots(G; time_response = true)` or the list's first icon puts in them;
  `root_locus = true` says which one the root locus is of.
- A page is smooth, at the screen's rate, in all that is done with the mouse. In
  `gui control_plots`: while a view is panned, zoomed a little or given another size,
  nothing is worked out again and nothing is handed to BokehJS (`kept` in `draw`: the
  points are for the view and half of it again on every side; new ones when the view has
  gone too far, and exact ones once the mouse is let go); a curve's look is told to BokehJS
  only when it changes (`look`: told again, BokehJS goes through all its points), and a
  curve is dimmed as BokehJS's `muted`, not by another alpha (which has it go through the
  points too: 100 ms a frame with seven transfer functions); a formula is typeset once; and
  BokehJS does not draw a curve coarser while its plot is moved (`lod_threshold`). A change
  to the page is measured (frame times of a scripted pan and of a drag of a gap).
- The Bode plot marks where the margins are measured (every crossing dotted, the one of the
  panel's table solid; `margins` gives them all), unless its settings hide them
  (`prefs.margins`). A plot's settings are a card of the panel that its gear shows. What a card
  shows or hides is in the View menu too, under the plot's name, and the two are one
  (`option`, `setOption`); numbers to set are only in the card. The Nichols chart's grid is
  in the place of the plot's own: its lines of a gain and of a phase each in a colour, and
  each name in its line. The Nichols
  chart's are the margins that a loop should keep (`prefs.need`: 8 dB and 45° at first), a
  box about each critical point that shows unless it is hidden.
- A time response shows what goes in too, faint (`g.input`), unless the plot's settings
  hide it (`prefs.input`, in the cookie).
- A time response starts at 0 at the plot's left edge, whatever is done to its view. Each
  of the three is dragged onto a plot from the list of the top line's dropdown too.
- How long a time a time response is of is found from the response (`horizonOf`: until it
  has settled, or, not stable, until it is on its way), or set in the plot's settings: a
  card of the panel, under the margins, that the gear by the plot's title shows.
- A layout of the plots is saved under a name with the Custom button's list, in
  `~/.local/state/control_plots/layouts.json` (the server's `/api/layouts`: the page sends
  all of them when one is saved or deleted), so it is there for good and in any browser.
- A transfer function that shows need not show in every plot: which of the Bode plot, the
  Nyquist plot and the Nichols chart it is in is what `control_plots(G; plots = [:bode])`
  said (`plots` in the file: all three without it), until the list's eye, held, opens a
  menu to tick them in (`inPlot`, `session.plots`); the eye is dashed then. A plot's right-click menu hides the curve under the mouse in that plot:
  the same setting (the eye's menu shows it there again).
- The tip of an entry of the list has, under what the transfer function is, what it is in
  numbers (`facts`: zeros, poles, those in the right half plane, relative degree, type, and
  where its resonant peaks are). A frequency is said in one unit, the one of the Bode
  plot's axis (rad/s, or Hz with the View menu's "Frequency in Hz"), and
  the Nyquist plot's tip how often the curve goes around −1 clockwise, in all (`sys.around`)
  and by the point that is pointed at (`around`).
- Whether a transfer function's stability margins are said (in the panel's table and in the
  Bode plot) is its `margins` in the file (`control_plots(G; margins = false)`: not), until
  the icon of its entry in the list says otherwise (`inMargins`, `session.margins`).
- The stability margins say whether the closed loop is stable too: from its poles, or with
  a delay by Nyquist's criterion (`closedLoopStable`). Stable but only just (a pole of the
  closed loop with next to no damping, or the curve next to −1) is said as that, a wave
  (`sys.marginal`). The table has the H∞ norms of S and T too (`loopPeaks`; 1 over that of S
  is how near the Nyquist curve comes to −1), the gain margin of a stable loop each way, and
  counts a phase of −180° at zero or endless frequency as a crossing.
- The Zoom tool's box is the page's own (`.zoombox`): with Ctrl it has the plot's shape,
  with Shift it grows about where the drag starts.
- What a transfer function is, for the tip of its entry in the list, is sent as TeX (`tex`,
  with coefficients rounded to four digits), which the page typesets with the MathJax that
  comes with BokehJS (`static/vendor/bokeh-mathjax-*.min.js`, loaded once the page is up);
  one that is sent as samples has only Julia's printout (`text`). A rational one shows as its
  factors, which the page writes from the zeros and poles (`factored`), unless the View menu
  says as Julia wrote it.
- The file and the page change together but must not need to: the page ignores what it does
  not know and uses defaults for what is missing; a new field gets a new name.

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
