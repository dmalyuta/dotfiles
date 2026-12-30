# Notes for Claude

## Lines: 100 characters

Lines are at most 100 characters wide, in code and in comments. Write new code that way, and
when a line you touch is longer, break it. A longer line stays only where it has to: text that
cannot be broken without changing what it is (the path data of an icon, a `data:` URL, the text
of a `data-tip` or another attribute in HTML, a string or template of markup in JavaScript), and
a line that a program reads as one (the `# gui: ...` line of a tool).

The files of `bin/ui` are formatted by programs, with that width: JavaScript, CSS and HTML by
Prettier (`bin/ui/.prettierrc.json`; `npx prettier --write` on the files changed, not on
`static/vendor/`), Python by `ruff format` (`bin/ui/ruff.toml`). After a change to one of them,
format it again, so that it stays as the formatter has it; a comment that is too long is wrapped
by hand, as neither of them does that.

## Web pages: one theme

A script that shows a web page (`gui sleep_stats`, `gui refresh_stats`, `gui scan_image`,
`gui control_plots`, and the list of them at http://gui.localhost) uses the
default theme, `bin/ui/theme.css`: dark, cards on a near-black page, the same type sizes, buttons,
form controls, tiles, tables, legends and tooltip everywhere.

- The page links `theme.css` first (its server serves `bin/ui/theme.css` at `/theme.css`), then
  its own `style.css` with only what that page needs.
- What the pages do alike is shared too, not copied: `bin/ui/ui.js` (served at `/ui.js`, loaded
  before the page's `app.js`), which every page uses. It has the tip (`ui.tip`: of a
  control's `data-tip`, which the page can make elements of, `tip.text` (as maths typeset);
  of what the page says has one, `tip.also` and `tip.content`, which
  for an entry of a list shows beside it, a little see-through until the mouse is in it, and
  stays over the entry's own buttons; by the mouse, `tip.at` or, with rows that the page
  writes, `tip.html`; more by a point, `tip.mark`; at once and in a place of the page's
  own, `tip.now` and `tip.where`), the right-click menu and the menu bar's menus
  (`ui.hoverMenu`: one that shows as soon as its button is pointed at, in the place of a
  tip, and goes when the mouse is off both, as the dashed eye of a plot's card in
  `gui control_plots`; `ui.openMenu`, which can light the thing it is of, its items to tick with a check mark
  before their icon, and `null` for an `hr`; `ui.barMenu`, whose items can fold out,
  `items`, or stay open, `stays`), the width of a tool's panel, dragged at the gap after it
  and given back by a double click (`ui.sideWidth`, `--side-width`; until it is dragged, the
  width the page says its content needs, the `fit` of what that gives back, `--side-default`:
  in `gui control_plots` what the table of the margins needs to show without scrolling
  sideways), a box that scrolls sideways doing so by the mouse wheel (`ui.wheelAcross`), a `.dropdown` (`ui.dropdown`: what its button shows is its
  `face`; `ui.choice` for one of a few things with an icon each; an item that takes something away is a `danger` one, one of several to tick `stays`; `floats`: its list over the page, in a box that scrolls; `bare`: no arrow, as a menu's three lines; `search`: a text box first in its list, which shows only the entries that have its letters in that order; `most`: how many entries of a long list show at once, the rest following the mouse as `ui.glide` has it, with no scrollbar; in a dialog its list is not cut off by the dialog), what the page asks in a
  `dialog.dialog` (`ui.ask` for a name, with what else the page asks under the text box, its `also`, and the names that there are already and that what is typed is part of listed there, its `offers` (a plain list as wide as the box, under what they are, `offersTitle`), to take one and save over it; `ui.choose` for which way to go on, with a key for
  each way; `ui.asking` while any `dialog.dialog` is open, also one of the page's own), a list or a tip too long for its box, which follows the mouse (`ui.glide`; a row, as of tabs, from side to side, `across`; a
  tip's `.wide`), the options that a cookie remembers (`ui.cookie`, as several cookies where they are too long for one), the tab's icon made
  from the page's `svg.logo` (`ui.tabIcon`), whether the page is in use and asking the
  server only while it is (`ui.inUse`, `ui.whileInUse`), and small things (`ui.themeColor`,
  `ui.lineIcon`, `ui.press`), and a number box that takes a calculation (`ui.number` of the
  box, `ui.calc`: 3/5, 2*pi, 1/sqrt(2), 2^10, as a calculator has them; worked out before
  the page hears of the change, and what is none is marked `.problem` with a tip: the number
  boxes of `gui control_plots`). A page's `app.js` has only what that page does (as the dialog
  of `gui scan_image` that asks before the page is closed, which saves and says how that
  went); what a second page would need as well is moved into `ui.js` (and its looks into
  `theme.css`: the top line's `.brand`, a work area's `.pane` with its `.stage`), and every
  page that uses it is checked: its looks against a screenshot of before, and what it does.
- An icon that a page's HTML has is a file of `bin/ui/icons` (`NAME.svg`: a drawing on a 20 by
  20 grid, in a `<g id="i">`, which shows by itself too, in black), not path data in the HTML.
  The page draws it with `<svg viewBox="0 0 20 20" width="16" height="16" fill="none"
  stroke="currentColor" …><use href="icons/NAME.svg#i" /></svg>`: the size and the line's
  width are the page's, and the colour is that of the text around it, which an `<img>` would
  not have. The tool's server serves the directory at `/icons/` (`ICON` in
  `control_plots/server.py`; `gui control_plots` is the first page that has its icons so). Not
  so: the page's `svg.logo`, which `ui.tabIcon` makes the tab's icon from, and the icons that
  a page's script draws (`ui.lineIcon` of path data in `app.js`).
- Sharing comes first: before a page gets a control, a look or a behaviour, look for it in
  `theme.css`, `ui.js` and the other pages, and use that one (a number to set is a `.field`
  with its slider and number box, as in `gui scan_image`'s panel; a choice with icons a
  `.dropdown`, whose button shows the icon of the one chosen). What is not there yet and
  another page could use is written into the shared files, not into the page.
- Whatever a page asks or says over itself is a `dialog.dialog` of the theme, the same on
  every page and for every question: in the middle of the window, over the page blurred,
  its title with an icon, what it asks, its `.buttons` (`ui.ask`, `ui.choose`, or a dialog
  of the page's own with that class). No other overlay, and none with a look of its own.
- A tool's panel has no scrollbar where the page says so (`ui.arrows` of its `.cards`): a
  faint arrow at the top or the bottom while there is more that way (`gui control_plots`).
- Tabs over a work area are a `.tabs` of `theme.css`: a `.dropdown` that lists them all (to
  search), the `.strip` of `.tab`s (a `.name`, a `.close`), a button for another; a thin
  line under the row, the tab that shows with a line of `--accent`.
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
  icon each (the shape to draw) is a `.dropdown`, which can also follow a button of a `.seg`,
  or be one of its buttons itself (`.cell`: an icon, what it is of, `.lead`, and the one chosen, as in the bar at
  the top of `gui refresh_stats`). One can stand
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
  and what is pointed at shows in `#tip`. With it, KaTeX, which typesets its TeX
  (`static/vendor/katex-VERSION/`: the script, its CSS and its fonts, served by `KATEX_FILE`
  of its `server.py`, MIT licence beside them), in place of the 1.8 MB MathJax of BokehJS:
  four times as quick, a sixth of the size.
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
  `bin/ui/NAME/static/` (`index.html`, `style.css`, `app.js`). (`gui control_plots` has its numbers in a file of their own beside those, `numerics.js`, and a `worker.js`.)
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
starts a new `run`, which drops what was shown and has the page fit its views again. A script
run again in the same session, as a whole, starts over: what it no longer sends goes away
once every top-level statement of the file that calls the package has been evaluated in
this run (each entry's `script`, `script_of`; `statements`, `note_call`, `RUNS`, `sweep`).
Lines of it evaluated by themselves in an editor leave the rest as it is (a label sent
again does not tell the two apart: G went with the K lines evaluated again), and an entry
sent again keeps its place, or is after the one that the run sent before it.
`control_plots_clear()` takes everything off.

- Julia and VS Code use an installed copy of the package, not `config/julia/ControlPlots`
  itself: after a change to it, run `config/julia/install` (which says why: the Julia
  language server does not know a `Pkg.develop`ed package outside its workspace).
- With Tooltips on (a button of the top line, `prefs.sync`), what is pointed at in one plot shows in the others
  at the same frequency, each dot with a tip of its own that says what that plot's tip would (`ui.tip.mark`, `pointRows`).
  It never moves a view: a point outside another plot's view has no dot there. (The root
  locus is not of a frequency, and has no part in it.)
- Which plots show is a tree of splits (`prefs.split` in `app.js`, in the cookie): "Default"
  is the Bode plot beside the Nyquist plot over the Nichols chart, a plot's button shows it
  alone, and a button (or a plot, by its title) dragged onto a plot shows it in the half of
  that plot nearest the mouse. The gaps between plots are dragged to size them (a double click gives the two sides of one the same room, with Shift all the parts of that row or column, `evenOut`, also where the tree has it as splits within splits; two in one line together; one alone
  with Shift, or once it was held still for half a second, when it is dashed; one that crosses
  a line of gaps comes apart there the same way, `transpose`). A tip by the mouse keeps the
  widest width it has had, so its numbers stand still, and a plot's
  × hides it. The root locus is of one transfer function, the one carried onto its plot from
  the list, each branch in a colour of its own (the two from a pair of complex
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
  `control_plots(G; time_response = true)` or a carry onto the plot puts in
  them; `root_locus = true` says which one the root locus is of. Of each, the open loop's
  response, or the closed loop's from an input to an output (Yc, W, V to Y, E, U, as one over
  1 + G K times [GK G 1; 1 −G −1; K 1 −K]), with another of the list as the controller K
  (`curvesOf`, `responseOf`; `responses` and `controller` in the file and of
  `control_plots`): chosen in a dialog that is a node editor, the inputs on the left and the
  outputs on the right, a link dragged between them for each (`wiresDialog`,
  `session.wires`), which a transfer function carried onto a time response opens too, and a time response's
  right-click menu on a curve ("Edit Time Responses of G…"). It is the open loop's response
  or the closed loop's ones, a choice at its top; only the closed loop has a controller. Each
  is a line of its colour, the others of one in other dashes, and the tip names it
  ("Reference → Error").
- A closed loop with a delay (in G, in K or in both) has its time responses too: not sums
  of exponentials, so the loop is followed through time (`delayedLoop`, `makeSim`: G and K
  as state equations, exact across a step for what goes in as a line, the step a whole part
  of the delay; one run for all that an input gives, further as the view needs it, to
  `SIM_MOST` steps; past those, one that has come to rest by then is said on as it rests,
  `rest` in `makeSim`, and one that has not ends there). The impulse's response is the slope of the step's, the ramp's its
  area; between two steps a response is the curve through its values and slopes at both,
  smooth at any zoom, with a jump only where it has one (a step that is a whole delay). Checked against ControlSystems.jl's `step` of the same loops.
- The closed loop's poles (for S and T, how long a response takes, and the first way of
  the two that a response is made, see `loopSpace` below) are the eigenvalues of its state
  matrix, of the loop as first and second order parts, each then made exact on 1 + L = 0
  (`closedLoop`, `eigenvalues`, `polish`), not the roots of a polynomial, which a loop of a
  high order has too few digits for; and what is made of them is checked against L itself
  (`agrees`), else it is not used (S and T are then samples, and beyond the samples said
  from L itself, `beyond` in `sensOf`, so their curves have no end either).
- The Bode button's `.dropdown` chooses the sensitivity plot in its place: the Bode plot of
  S = 1/(1 + L), solid, and T = L/(1 + L), dashed, of those that a carry onto it
  or `control_plots(G; sensitivity = true)` puts in it (`sensOf`, `session.sens`), with a
  mark on the magnitude's 0 dB line at each pole (a triangle that points down at it) and
  zero (a circle) of L in the right half plane, of its colour with a light rim, drawn under
  the curves (before them in the figure's renderers, `makeLines`), and a tip, unless
  its settings hide them. Its right-click menu takes the curve under the mouse out of it.
- An entry of the list carried onto a plot shows in it (`carrySystem`, `putIn`): while it is
  over one, the plot is lit as a drop, says what letting go does ("Show G in Nyquist Plot"),
  and shows it, the others dim (`preview`). A middle click on an entry, or on a curve that
  stands out, holds it in view (`focused`, a faint pin after its name in the list, which lets it go): it stands out and the tips are of it wherever
  the mouse is, until a middle click (or Esc, or the right-click menu) lets it go. What the
  eye hides is hidden in every plot, the time responses too. Which curve stands out under
  the mouse does not change with every pixel (`HOLD`, `steady`): the one that does keeps
  doing so within reach until another has been clearly nearer for a moment (`HOLD.dwell`: the
  mouse follows a curve across the others), and on the Nichols chart a contour
  of the grid does not take the tip from a curve that has it, nor a curve from a contour
  unless the mouse is on it.
- The view of a plot can be zoomed out only so far (`LIMITS`, `bounded`: about the view as
  it was), and a curve has no end in it: it is followed out to where it comes to rest or
  leaves the view, as far as the numbers go (ω from 1e−304, `outward`), and its tip reads as
  anywhere else.
- A page is smooth, at the screen's rate, in all that is done with the mouse. In
  `gui control_plots`: while a view is panned, zoomed a little or given another size,
  nothing is worked out again and nothing is handed to BokehJS (`kept` in `draw`: the
  points are for the view and half of it again on every side; new ones when the view has
  gone too far, and exact ones once the mouse is let go); a curve's look is told to BokehJS
  only when it changes (`look`: told again, BokehJS goes through all its points), and a
  curve is dimmed as BokehJS's `muted`, not by another alpha (which has it go through the
  points too: 100 ms a frame with seven transfer functions); a formula is typeset once; and
  BokehJS does not draw a curve coarser while its plot is moved (`lod_threshold`). While a
  plot is given another size (a gap or the panel's bar dragged), BokehJS writes the CSS of
  a part only when it is another, places no line's element (each line has one, in a shadow
  root of its own, that shows nothing: `display: none`), and reads the figure's font size
  once (the patches after `CSS_SAID`: each had all the parts' style worked out again, half
  of a frame); a Nyquist plot is fitted from a box kept by each transfer function and its
  `rev` (`nyquistBox`). The style of the whole page is worked out again only when it must:
  no `:has()` whose subject is every element under it (`body:has(.x) *`, `#tip:has(> .part)
  > *`: any element put in or taken out, as a tip's rows with each move of the mouse, had
  all of the page's style worked out again: 80 frames of 214 late as the mouse went over
  the Bode plot, 2 after), a class on the body in its place (`side-held`), and a variable set with
  every frame (`--side-width`) is not inherited (`@property`). While the panel's bar is
  dragged the plots keep their size, cut off at the work area's edge, and are laid out
  again when it rests (`SIDE_REST` ms) or is let go (`splitNow`): BokehJS lays out and
  paints every figure with each width (a median of 22 ms a frame, now 16.7). A change to
  the page is measured (frame times of a scripted pan, of hovering a plot and of a drag of
  a gap).
- The Bode plot marks where the margins are measured, as a measure on a drawing is (every
  crossing that says something in sparse dots: with a delay there is no end of them, and
  `margins` keeps those within `MARGINS_WORTH` dB of 0 dB, `MARGINS_MOST` at most; the one of the panel's table dashed with a bar across each end;
  `margins` gives them all), unless its settings hide them (`prefs.margins`); near the
  frequency of one, in either part, the tip says that margin too. A plot's settings are a card of the panel that its gear shows. What a card
  shows or hides is in the View menu too, under the plot's name, and the two are one
  (`option`, `setOption`); numbers to set are only in the card. The Nichols chart's grid is
  in the place of the plot's own: its contours of a gain (M) and of a phase (N), grey and
  faint so that the curves stand clear of them, and each name on its contour. It is not made of lines that are followed: the page
  draws it with every frame, in the plot's own canvas under the curves (`paintGrid`, from
  BokehJS's `_paint_empty`), from what the closed loop is at the corners of squares of
  `GRID_CELL` pixels, so it costs the same (one to four milliseconds) at any zoom; painted
  again with the view, the size and the contour pointed at as they were (the curves
  changed, as a slider moves), it is a picture of the one before (`gridKept`). Which contours
  show is a matter of levels, each a multiple of the next finer (1, 5, 10 dB…; 1°, 5°, 10°,
  30°, 90°, 180°, 360°: `ladder`): one that shows stays when the view is zoomed in, and the
  next finer level comes up between, as faint as keeps the chart as dense everywhere
  (`GRID_GAP` pixels between contours). All of them run into a critical point, as on a
  chart on paper: they fade only close to it (`GRID_REACH`, `towardsCritical`), and are
  found exactly there, in smaller squares, so they are round (`GRID_EXACT`, `GRID_CLOSE`). A contour's name stands beside the contours of the other kind that are "rails"
  (a level `RAIL_GAP` apart), so the names of a kind are in a row along a contour of the
  other, and move with the chart. A contour pointed at, away from the curves (which come
  first), stands out and says in the tip which it is (`gridLineAt`, `GRID.hot`). The Nichols
  chart's are the margins that a loop should keep (`prefs.need`: 8 dB and 45° at first), a
  box about each critical point that shows unless it is hidden.
- The Nichols chart is fitted about the critical point that the loops pass (`fitNichols`:
  the turn of the phase about it, the gain to ±60 dB), not to all of a curve: a delay
  turns the phase on and on.
- A time response shows what goes in too, faint (`g.input`), unless the plot's settings
  hide it ("Show Input"). That, and whether the y range follows the curves, is each
  plot's own (`prefs.per` by the plot's name, in the cookie, over `prefs.inputs` and
  `prefs.autoY`; `option(key, plot)`): two step responses are set apart. The View menu's
  item is ticked while all plots over time have it, and sets it for all (`tickedIn`).
- A time response's view does not go before time 0 (`LIMITS.time`), and can be anywhere
  after it. The wheel over its x axis makes the time that shows longer or shorter from
  the view's left edge, which stays (`fromLeft`). In the Bode plot and the time responses, the y range is not the user's unless
  they say so (`prefs.autoY`, "Y range" Auto or Manual in the plot's settings): it follows
  the curves that are in view from left to right, as a fit would have it (`follow` of a
  pane, `followBode`, `followTime`), with every move of the view and every change of what
  shows, from a fit until the user sets the y range (the wheel over the y axis, or the
  Zoom tool's box: `ownY`, `session.ownY`), and again from the next fit. While a transfer
  function is held in view, it is its curves alone that the y range follows, unless the
  View menu says otherwise ("Adjust Y Axis to Focused Plot", `prefs.focusY`).
- A time response's right-click menu takes the curve under the mouse out of it
  (`placeTrace`), and its dialog, with every link taken away, does so for all that show
  ("Remove All", a `button.danger`). Each
  of the three is dragged onto a plot from the list of the top line's dropdown too.
- A layout can have several plots over time of a kind (`step`, `step:2`…: `kindOf`,
  `anotherTime`, made as the first is when a layout needs it): the top line's button or
  an entry of its list, dragged onto a plot while that kind shows already, adds another
  one, empty. Which plots a response is in is its `at` in `session.wires` (`placesOf`:
  the first of each kind until it is put somewhere; `tracesIn` a plot). The response
  nearest the mouse stands out, and the tip and the dot are of it alone (one that the mouse is on, within `HOLD.on` pixels over or
  under it, before one that only passes close by: a response that swings so fast that it
  fills the plot is close by everywhere; how far a curve is, is measured to its pieces,
  `awayFrom`, not from its slope at the mouse's time, which at a crest says it is far), the others of that plot dim (`litTrace`, `lightTrace`:
  another plot over time is left as it is, and has no dot or tip of the time pointed at,
  Tooltips on or not; with a transfer function held in view, a plot over time that has none of
  its responses is left as it is too; a transfer function's responses in a plot are told apart by their dashes,
  the first of them in that plot in its own), and pressed within
  `GRAB` pixels of it and dragged (the mouse a closed hand from the press, `carryTrace`) onto another plot over time, of any kind, it goes out of the one and into
  the other (`placeTrace`). A dialog opened from a plot is of the responses in that plot;
  a plot's × takes another one of a kind away with what is only in it (`unplace`). Where
  a response is among the plots is the page's alone, as the layout is (not in "Code").
- The line of an entry of the list (its key, under a pencil: `--cursor-pencil`) is
  clicked to set the transfer function's colour, dashes and width, and again to put that
  away: in a card of its own under the entry's tip (the tip in parts, each a `.part`, of
  `theme.css`; `lookEditor`, `setLook`; `session.looks`, over what was sent, `sys.sent`;
  "As Sent" takes it back). "Code" says them (`color`, `linestyle`, `linewidth`). A line
  is told only what is new to it, once a frame, and nothing is worked out again (`relook`,
  `dress`: BokehJS takes a millisecond for each thing it is told); a plot that does not
  show is told when it does.
- Over a plot the mouse's shape is BokehJS's, in a shadow tree: it is the plot's own until
  a curve is pressed, and while a thing is carried the closed hand is of something over
  all the window (`body.carrying::after`).
- A plot's card is given another title by a click on its title, typed over in its place
  (`titled`; Enter or a click elsewhere takes it, Escape leaves it, nothing is its name
  again; `prefs.titles`, by the plot's name, in the cookie): the mouse is a text cursor
  over the title, and the hand that carries the plot over the rest of the card's top line.
- The eye of an entry of the list has three states: open, the transfer function shows in
  the plots it is in; dashed, it is hidden for now in all of them (`session.shown` false,
  what it is in kept) and a click shows it there again; closed, it is in no plot
  (`nowhere`, `visible`: no flag is set for that, and its tip says to drag it onto a
  plot). A click goes between the first two (`toggle`); the eye held for `EYE_HOLD` ms
  takes it out of every plot (`removeEverywhere`). Carried onto a plot, one that is hidden
  for now shows again, where it was and there. "Code" says `show` and `plots` only of
  one that is in a plot.
- How long a time a time response is of is found from the response (`horizonOf`: until it
  has settled, or, not stable, until it is on its way), or set in the plot's settings: a
  card of the panel, under the margins, that the gear by the plot's title shows.
- A layout of the plots is saved under a name with the Custom button's list, in
  `~/.local/state/control_plots/layouts.json` (the server's `/api/layouts`: the page sends
  all of them when one is saved or deleted), so it is there for good and in any browser.
- Every plot is one of a type (`typeOf`: "bode", "sens", "nyq", "nic", "rl", and the
  kinds over time) or another of that type ("bode:2": `plotGroup` makes any of them,
  `anotherPlot` one that a layout needs, in a card made after the first's, `freshPlot`
  the lowest name that no tab has; `ofType`), as many as the tabs have, in one tab or
  several. Nothing in the code is of "the" Bode plot: what is done for a type is done for
  each plot of it (`draw`, the fits in `FITS`, `markAt`, `frequencyLine`). A button of the
  top line (or an entry of its list) dragged onto a plot adds another one of its type
  where a tab has one already, empty; a card carried by its title is that plot, moved.
- A transfer function is in the plots that it was put in, each plot for itself
  (`session.plots`, by label: the names of the Bode, sensitivity, Nyquist and Nichols
  plots it is in; `partsOf`, `inPlot`, `setPart`). Carried onto a plot it is in that one
  only (`putIn`), and no other plot changes. Until the page says otherwise it is in what
  Julia said (`sentParts`: `plots` of the file for the first Bode, Nyquist and Nichols
  plots, `sensitivity`, and `in_plots`, the names of declared plots): in none without
  that, so the default view is the plots, empty, each with a hint to drag one there. Hidden by the list's eye, it shows in none of its plots, and
  shown again in all it was in. A plot's right-click menu has, first, "Remove L from This
  Plot", which takes the curve under the mouse out of that plot alone, then "Hide L in This
  Plot", which hides it for now in that plot alone (its eye dashed). A plot of a type
  other than its first that no tab has any more has nothing in it (`vacate`), so another
  of its name starts empty.
- A root locus plot is of one transfer function, its own (`session.loci` by the plot's
  name, "" for none; `locusSaid`, `locusOf`, `lociOf`, `setLocus`): the one carried onto
  it, in the place of the one before (the drop says so); its right-click menu takes it
  out; one that the eye hides has no root locus. The list has no icon for it.
- What a plot shows or hides is the plot's own (`prefs.per`, `PER_PLOT`; a settings card
  for each plot, `plotSettings`), and the View menu's item is of all plots of that type
  (`tickedIn`, `plotsOfType`). Only the margins that a loop should keep (`prefs.need`) are
  the same in every Nichols chart.
- A plot's card has, at the right of its title: settings (the gear), fold, fill the tab,
  this plot alone, close. Folded (`button.fold`, `prefs.folded` by the plot's name,
  `setFolded`, `.pane.folded`), the card is only its title, `FOLD` pixels high, fainter and
  with a dashed border, and the others of its column have the room it leaves (`place`); the
  button then has the icon of opening it. Filling the tab (`button.max`, `max` of the tab,
  `setMaxed`, `maxed`) lays that plot alone over all of the tab, the others as they were
  behind it, and the button puts it back. Alone (`button.only`, `setSplit({ plot })`) is of
  that very plot, not of the first of its type.
- An empty Nyquist plot is fitted to all of the unit circle, about the origin.
- Julia declares a layout: `control_plots_tab("Loop")` starts a tab, and the plots declared
  after it are in it (`control_plots_declare_bode`, `_sensitivity`, `_nyquist`,
  `_nichols`, `_root_locus`, `control_plots_declare_timeseries`), each giving back what
  stands for the plot, which `control_plots(G; plots = [plot_bode])` and `responses =
  [plot_output => (:reference => :output)]` take; `control_plots_timeseries_sync(a, b)`
  has time axes go together. In the file: `tabs` (`name`), `plots_declared` (`name`,
  `type`, `tab`, `order`), `time_plots` with `tab` and `order`, and `in_plots` of a
  transfer function. The page (`declare`) makes a tab that is named for the first time
  (`prefs.tabsSeen`; the first in the place of its own tab, if that is as at first), and
  takes a declared plot to be the one it was (`prefs.plotted`, by name), else one of its
  type with that title, else a new one in its tab (a grid in an empty tab, else a column
  at the right); after that the layout is the user's.
- Julia says where the plots of a tab are, in splits: `control_plots_vsplit()` (the plots
  declared after it side by side, `|`), `control_plots_hsplit()` (one over the other,
  `----`), one in another, each closed by `control_plots_endsplit()` (and all by
  `control_plots_tab`). In the file each declared plot has its `path` (the splits it is
  in, the outer first: `id`, and `dir` "row" or "col"). The page (`declare`, `pathOf`)
  lays a tab out as they say, every part of a split as large as the others, when they are
  said for the first time or otherwise than before (`prefs.splitsSeen`, by the tab's name,
  a sum of what was said, which a step back leaves); between that the layout is the
  user's. A split is said as a block too, `@control_plots_vsplit begin … end` and
  `@control_plots_hsplit begin … end` (the two calls around the block; a `begin` block is
  no scope, so a plot declared in it is a variable of the script, which a `do` block's
  would not be), and "Code" says the splits of each tab that way, a plot of one further
  in (not the sizes).
- A plot's card has, before its gear, a dashed eye while some of what is in the plot is
  hidden for now (`button.hid`, `showHidden` from `showList`): pointed at, it lists them
  at once (`ui.hoverMenu`, no tip), to show one again or all.
- Ctrl+T is another tab (a browser gives that key to a page only in a window of its own,
  as an app window, not in one of its tabs).
- `control_plots_layout("My Layout")` loads a layout that was saved in the page: Julia
  reads the page's `layouts.json` and fails if none has that name; the file says `layout`
  (`name`, and an `id` that is another with each call), which the page opens once for each
  `id`, without asking (`layoutSaid`, `prefs.layoutSeen`, which a step back leaves). A saved
  layout keeps the title of each of its plots (`titles`, by the plot's name, set where it
  is opened: `titlesOf`), so Julia can say a plot by its title, in `plots` and `responses`,
  as well as by what a declare gave back: it fails for a title that the layout does not
  have or has several times (one saved before it had `titles` is not checked). The page
  finds a named plot as the one declared, else the first of a tab with that title
  (`plotNamed`; `declaredIn` looks once for each state of the options, `placing`).
- While a transfer function is carried over a plot, it shows there as one held in view
  does: the others dim, and the plot, if it is one that is fitted, fitted to it alone
  (`aimed`, `fittedIn`, `followBode`: where "Adjust Y Axis to Focused Plot" is on; else to
  all that would be in it), and as before when the mouse leaves it (`showPreview`).
- Julia says a transfer function and where it shows apart: `control_plots_add(G; color,
  …)` (and `control_plots_derive("L", "C * G")`, or `("L", C * G)` for one that Julia
  works out; `control_plots_var`) puts it into the list, in no plot, and
  `control_plots_show(G, plot; io, controller, show)` into a plot, a call for each: `G`
  the object that was added (`ADDED`) or its label, `plot` what a declare gave back, a
  title, or a list; `io` and `controller` for a plot over time. They write the same file
  as `control_plots` and `control_plots_derived`, which stay and say both in one call.
  `show` is true unless said, also of a derived one: `false`, of `control_plots_show`,
  hidden for now in that plot alone; of `control_plots`, in all its plots. (`hidden =
  true`, as it was said before, is still taken as `show = false`: the file's field is
  `hidden` as before.)
- "Code" has three parts, an empty line between (four where there are parameters:
  `# Parameters` second, a `control_plots_param` for each with the value it has now):
  `# Layout` (the tabs, where there are
  several or one has a name of its own; the splits; every plot of every tab declared with
  its title, in a variable `plot_…`; the synced sets), `# Transfer functions` (a
  `control_plots_add`, `control_plots_derive` or `control_plots_var` for each, with what
  the list has set of it) and `# Plots` (a `control_plots_show` for each plot that each
  is in, and for each response in a plot over time).
- The tip of an entry of the list has, under what the transfer function is, what it is in
  numbers (`facts`: zeros, poles, those in the right half plane, relative degree, type, its delay, and
  where its resonant peaks are). A frequency is said in one unit, the one of the Bode
  plot's axis (rad/s, or Hz with the View menu's "Frequency in Hz"), and
  the Nyquist plot's tip how often the curve goes around −1 clockwise, in all (`sys.around`)
  and by the point that is pointed at (`around`).
- A transfer function that is only there for the others, as the controller of a loop
  (`control_plots(G; visible = false)`, `visible` in the file, `sys.listed`), shows in no
  plot and takes none of the page's colours: the list has those under a line and "Other
  available transfer functions:", by name, each with its tip, and with nothing to show
  them or to set their lines with. The dialog of the time responses offers them as K.
- Whether a transfer function's stability margins are said (in the panel's table and in the
  Bode plot) is its `margins` in the file (`control_plots(G; margins = true)`: without it, not), until
  the icon of its entry in the list says otherwise (`inMargins`, `session.margins`).
- The stability margins say whether the closed loop is stable too: from its poles, or with
  a delay by Nyquist's criterion (`closedLoopStable`). Stable but only just (a pole of the
  closed loop with next to no damping, or the curve next to −1) is said as that, a warning
  sign (`sys.marginal`; a question mark where it is not known: with a delay it is known also
  with poles at 0, which Nyquist's contour goes around): the icon before its name in the table, in its colour. The table has the H∞ norms of S and T too (`loopPeaks`; 1 over that of S
  is how near the Nyquist curve comes to −1), the gain margin of a stable loop each way, and
  counts a phase of −180° at zero or endless frequency as a crossing.
- The Zoom tool's box is the page's own (`.zoombox`): with Ctrl it has the plot's shape,
  with Shift it grows about where the drag starts.
- What a transfer function is, for the tip of its entry in the list, is sent as TeX (`tex`,
  with coefficients rounded to four digits), which the page typesets with KaTeX (`typeset`,
  loaded once the page is up, `loadMath`); one that is sent as samples has only Julia's
  printout (`text`). A rational one shows as its factors, which the page writes from the
  zeros and poles (`factored`), unless the View menu says as Julia wrote it. A description
  (of a transfer function or a parameter) can have maths in it, `$…$` in its line and
  `$$…$$` on one of its own (`\$` a dollar sign: in Julia, a `raw"…"` string or `L"…"` of
  LaTeXStrings), typeset wherever it shows (`withMath`, `described`, `tip.text`); what
  cannot be typeset stays as written.
- "Code" (S), the panel's main action, puts on the clipboard the Julia code that plots what
  the page shows (`juliaCode`): a `control_plots` call for each transfer function, taken to
  be in a variable of its label's name, with what the list has set of it, where that is not
  what `control_plots` does untold. So whatever the list can set of a transfer function, an
  argument of `control_plots` can say (a new one gets both); the layout, views and settings
  of the plots are the page's alone. "Fit" (F) is in the top line, then "Highlight" (L,
  `prefs.highlight`: whether the transfer function under the mouse, on a curve or in the
  list, stands out and the others dim; off, the tips are still of it), then Tooltips (Y);
  Show All is A, Hide All H.
- All that the page has set can be taken back and done again (Ctrl+Z; Ctrl+Y or
  Ctrl+Shift+Z): the options (`prefs`: the layout, titles, settings), what is set of each
  transfer function (`session`) and the views that are not as fitted are one state
  (`stateNow`), kept each time it has come to rest after a change (`noted`, from
  `savePrefs` and `saveSession`; `keep`), so a drag or a slider moved is one step
  (`HISTORY`, `travel`). What the page does by itself after a step back (plots laid out
  again) is part of that step, until the user does something. Not in it: the panel's width,
  the saved layouts, what is held in view, and what Julia sends (another run starts it
  over). So whatever is set goes through one of the two and is saved by it; what shows a
  setting is told again by `travel`, which tells only what is another: no curve is made
  again, and no response worked out again, that is as it was (a step is as quick as the
  change it takes back).
- Under the stability margins, a card "Bandwidth" has, of the same transfer functions (each
  as a loop gain L), the frequency where |S| first rises through −3 dB (ω_B), where |L|
  first falls through 0 dB (ω_c) and where |T| last falls through −3 dB (ω_BT: the highest frequency at which it does,
  so a mode that lifts |T| over −3 dB again counts):
  `bandwidthOf`, `showBandwidth`, in the unit of the Bode plot's axis, said once after the
  card's title.
- A derived transfer function is one that the page makes of the others, by their labels
  (`derive`, `DERIVE`, `parseDerived`): of an open loop, an expression with +, −, * and /
  (numbers and brackets too); of a closed loop, direct / (1 + direct * loop) of two such.
  As zeros, poles and gain where it is a rational function (a sum as A (1 + B / A), whose
  zeros are found as a closed loop's poles are, `sumRational`; checked against what the
  others are at 24 frequencies), else as samples (different delays in a sum, a delay in a
  closed loop: no time response, no root locus). `control_plots_derived(label, expr)` or
  `(label; direct, loop)` sends one (`kind` "derived" in the file: `closed`, `expr`,
  `direct`, `loop`), and the list has them under a line and "Derived transfer functions":
  a transfer function carried there (the `.zone`, lit while it is over it) opens the dialog
  that makes one (`derivedDialog`: label, description, Open Loop or Closed Loop, a picture
  of what is asked whose boxes say what is written, and what is wrong with it under the
  fields); the right-click menu of one changes or deletes it. What the page says of them
  is `session.derived` by label (null: one of the file's taken away), so it is undone and
  done again with the rest, and all are made again when it changes (`setDerived`,
  `show(lastDoc)`). One that cannot be made (`systems.broken`) is listed by name, in red,
  with why. The dialog has the others in a table under its fields (label and description,
  a few rows at a time, following the mouse; a row's tip is the one of its entry of the
  list, beside the dialog; a click writes the label into the expression). A derived one is in no plot until it is put in one, and
  "Code" says each as a `control_plots_derive` call.
- Read again (another derived one, a step back), a transfer function that is as it was is
  the same object (`READ` in `readSystems`: the file's by their entries, the derived ones by
  what they say and what they are made of), so nothing that was worked out of it is worked
  out again.
- The Nichols grid's contours are as faint as the closed loop says where each part of one
  is (`each` in `paintGrid`), not as the square it is in has it: the squares move over the
  chart with the view, and a contour would be fainter and less so, back and forth, while it
  is zoomed. (Measured: the shade of a place through a zoom, and the frame times of a pan.)
- The time range of a plot over time can go with that of others (`session.synced`, sets of
  their names; `syncedWith`, `setSynced`, `spanTo`): the settings card has a "Sync"
  dropdown after Auto (a `.dropdown` that `floats`, so the panel does not cut its list off;
  the other plots over time that show, to tick, several, the list staying open, `stays`;
  last "Desync", a `danger` one), which says "Synced" then. A plot that joins takes the
  others to its range; set in one (slider, number, Auto), it is set in all. The time that shows is one too (`sameTime`, from each plot's x range as it changes): a pan, the wheel, the Zoom tool's box, a fit or a step back in one moves the others that show, and one that shows again takes theirs.
  A synced plot has a mark before its "Time (s)" (`syncMark`, a `.stays`: its tip is beside
  it and can be reached), whose tip lists the others, each taken out by a click.
- With nothing sent yet, what to do is said in a modal `dialog.dialog` (`#empty`, `showEmpty`):
  the page behind it blurred and not in use, Esc does not close it, until Julia sends something.
- Making the list of transfer functions again (`makeLines`) leaves the lines of those that
  are still there, the same objects, as they are (`pane.madeOf`): BokehJS is told only of
  the new one's and of those that are gone.
- While new transfer functions are worked out (the page opened, or Julia sent others), each
  plot that shows says so (`loadingAll`, `LOADING`, `.pane.loading`: lit in `--accent`, what
  is in it blurred, "Loading Data" with a `.spinner` of `theme.css` in its middle). The
  page is left a frame to show that before the work starts (`shownNext`, in `poll`), and
  then `draw` does one waiting plot with each frame (`ready`, `loaded`), so each shows as
  soon as it is there.
- A variable transfer function is one of several of the others, chosen in the list:
  `control_plots_var(label, options; choice)` (`kind` "var" in the file: `options`,
  `choice`), or the list's "Add New" row, under a line and "Variable transfer
  functions", above the derived ones. Its entry is as any other's, with a `.dropdown`
  (`varPicker`, a `.which`) before its icons that chooses which it is; one that the page
  made can be any of the others, each taken out of its list by the × of its entry there.
  What the page says is `session.vars` by label ({ choice, removed }; null: one of the
  file's taken away), undone with the rest. It is made as a derived one is, of the one it
  is (`sys.variable`: `expr`, `offered`; `settle` in `readSystems`), so what is made of it
  follows another choice; one that is made of it is not offered (`reaches`). The wheel
  over its dropdown chooses the one before or after (the one place where the wheel sets
  something: asked for), and while the mouse is on the dropdown the transfer function
  does not stand out in the plots (`WHEEL_PICK`). "Code" says
  each as a `control_plots_var` call.
- A transfer function carried onto a variable's entry is one more that it can be
  (`intoVar`, `addToVar`: the entry lit, `.taking`, and the chip says what letting go
  does; of one of the file's, `added` in `session.vars`, each with its × in the list).
- Lines are handed to BokehJS together (`together`, `atOnce`: a figure's `add_renderers`
  waits while `makeLines`, `makeLocusLines` or `draw` runs, and each figure gets all of
  them at once): BokehJS lays a plot out again twice for every line it is given, which
  with a hundred lines was most of the time the page took to show (374 layouts, now 32).
  And what only the table of the margins and the tips say of a transfer function
  (`margins`, `stable`, `around`, `least`, `peak`, `marginal`) is worked out when it is
  first asked for (`whenAsked`), not as it is read. (Measured with the profiler: a reload
  with six plots and 110 lines, 1.7 s busy before, 0.4 s after, of which BokehJS 0.25 s.)
- The numbers are apart from the page: `static/numerics.js` (what a transfer function is at
  a frequency, the points of its curves, margins, closed loop, time responses, root locus,
  derived ones) knows nothing of the document, the options or what shows, and is loaded
  twice: by the page before `app.js`, for what a frame needs at once (the points of a curve
  for the view), and by `static/worker.js`, a Web Worker that works out what the tables say
  of each transfer function (`summaryOf`: margins, stability, peaks, bandwidth) off the
  page's thread (`askWorker`, `sys.raw`, `sys.take`; until it is back the tables have a
  `.pending` row and the Bode plot no marks, `known`; without a worker the page works it
  out itself, `whenAsked`), and, while a slider moves, the runs through time of loops
  with a delay (`askSim`). BokehJS reads its parts' CSS variables (`--bk-…`, which the page
  does not set) with everything that it paints: read once of each part (`CSS_SAID`). A new
  number goes into `numerics.js`, not `app.js`;
  the two are classic scripts in the page's one global scope, so no top-level name is in
  both; a file that the page loads is in `FILES` of `server.py`, and a server that runs is
  started again to know it (`systemctl --user restart gui@control_plots.service`).
- Back and forward among the layouts (`LAYOUTS`, `keepLayout`, `layoutTravel`: the box
  "Layout" of the top line with its two arrows, Alt+Left and Alt+Right) is of which plots
  show, where and how large, their titles and kinds, and which transfer functions are
  in each, shown or hidden for now there (`has` of `layoutNow`: to carry one onto a
  plot, take it out or hide it is a step of this, as it is one of Ctrl+Z), not of how
  each is panned and zoomed; with a layout comes back how long a time its plots over
  time were of and which went together when it was left (`inLayout`). Going there is a
  step of Ctrl+Z as any other change (`restore`).
- Plots over time can be named in Julia: `control_plots_declare_timeseries(["Output
  Response", "Mode Responses" => :impulse])` (`time_plots` in the file: `name`, `input`),
  and a response says which it is in (`responses = ["Output Response" => (:reference =>
  :output)]`: `response_plots` of the entry, by the response). Each is a plot of the page
  that is never the first of its kind (`declare`, `prefs.placed` by the name, the name as
  its title), put into the layout when it is first named; after that the layout is the
  user's. A plot of the layout that has the name as its title already is that plot
  (`titled` in `declare`; of several the one in use, the others go; made a plot of what
  Julia says goes in only if Julia says it, `said`). The function can be called several
  times, each call naming more; with `sync = true` the time axes of one call's plots go
  together (`sync` of each in the file, a name for the set; `declareSync`, once for what
  Julia says, `session.syncSeen`, then the page's to change); `duration` says how long a time a plot is of (`duration` of each in the file;
  `declareSpans`, once for what Julia says, `session.spansSeen`, in the order of the
  calls, so plots whose time axes go together have the one said last;
  `control_plots_timeseries_sync(a, b; duration = 20)` says it of all of a set; "Code"
  says it of every plot over time, as the end of the time that shows now (`lasts`), and of
  a set once, in its sync call). A time that the view was taken to (the wheel, the Zoom
  tool) is kept as the time that is set when another run starts. How long a
  time each plot is of, and which go together (`session.span`, `session.synced`), stay
  over another run of Julia that does not say them: they are of the plots; `show_input` (true, false, or
  by name) says whether a plot shows what goes in (`show_input` of each in the file; set
  as the plot's own "Input" option the same way, `session.inputsSeen`). A plot over time's title is followed by "to" and a `.dropdown` of what goes in
  (Impulse, Step, Ramp: `rekind`, which makes it a plot of that kind with all that was
  its); its default title is "Response" (`baseTitle`; `titleOf` says "Response to Step").
  Its × takes what was put in it out of the time responses (`unplace`: not what is only
  in the first of each kind because nothing says where it is), and a kind chosen at the
  top line's Time Response shows one plot of it in the place of the others, whose
  responses go with them until a step back. "Code" says the plots over time that show
  (not one alone that is the first of its kind and has no title of its own), and each
  response's.
- What is kept of a loop (its closed loop, its responses, a run through time) is kept by
  the controller itself, the object, never by its label (`loopOf`, `delayedLoop`,
  `responseOf`'s `responsesBy`): a variable is another transfer function under the same
  label when another is chosen for it.
- The first root locus plot, with nothing carried onto it, is of the one that Julia asked
  for (`root_locus = true`), else of the first that shows and has one; another root locus
  plot is empty until something is carried onto it.
- The work area has tabs (`prefs.tabs`, each a name and a layout, `prefs.tab` the one that
  shows; `tabsKept`, `showTabs`, `setTab`, `newTab`, `closeTab`): the row over the plots,
  `#tabs`, which `showSplit` lays the plots out under. The layout that shows is still
  `prefs.split`: everything that sets it sets the tab that shows. A plot is the same plot in
  every tab that has it (its title, view and what is in it), so a name for another plot
  over time is one that no tab has (`plotsAnywhere`), and a card's × takes the responses
  out only of a plot that no other tab has (`elsewhere`). A new tab is "Layout N", N one more
  than the highest that a tab has now (one that was closed gives its number back), with no plot yet (`emptySplit`, `isEmpty`: it says so, `#no-plots`,
  and all of it is the place for a plot that is carried there); only the first tab has the
  plots as at first. The name of the tab that shows is clicked to type another; × or a
  middle click closes one (not the last); Ctrl+Left and Ctrl+Right show the one beside it,
  without going around; a tab is dragged to another place among them (`dragTab`). A plot
  carried over a tab lights it (`.taking`) and after `TAB_DWELL` ms that tab shows, to put
  the plot down in it; carried by its card, it goes out of the tab it came from. The tabs
  are part of what Ctrl+Z takes back and of the layouts that Alt+Left goes back through
  (`layoutNow`: all the tabs, not which of them shows, so to show another tab is no step
  of that; going back shows the first tab whose layout is another). Which button of the top
  line is lit (Default, Custom, a plot alone) is of the layout that was last set, and
  stays as it is when another tab shows (`showSplit.told`).
- A saved layout is of one tab (`split`) or of all the tabs (`tabs`, `tab`, with `split`
  the one that showed, for a page of before): the dialog that saves asks which, with the
  tabs to choose one from, where there are several. One of one tab opens in the tab that
  shows; one with tabs takes the place of all the tabs, asked first (`useLayout`), and has
  the icon of tabs before its name in the Custom list.
- A plot's card has little around it (`.work .pane` in the page's `style.css`, `GAP` between
  cards): the room is the plots'. Its gear, pointed at, lights the card of its settings in
  the panel if that is open (`.card.settings.lit`); a click that opens that card brings
  it into view in the panel, as a middle click does, which opens it too (`gearMore`).
- The colours of a root locus's branches stay with another value of a parameter: a pole
  (or a pair) keeps the colour of the nearest one of before (`keptColors`, `rl.had`), and
  where two branches meet on the real axis, which goes on which way is fixed, not as the
  rounding has it (`steadyPairs` in `numerics.js`: of two that leave as a pair, the one
  from the right goes up; of a pair that comes onto the axis, the upper goes right).
- A transfer function with a delay has a root locus too, exact (`makeDelayLocus`,
  `delayLocusPoints` in `numerics.js`; `sys.locus.tau`): 1 + k G(s) = 0 is no polynomial
  then, and has a root for each pole and one more in every strip of 2π / tau along the
  imaginary axis, which comes in from the far left. Each is followed from one gain to the
  next by Newton's method on log(−k G(s)) = 0 (`delayAdvance`), so no root moves more than
  `DELAY_STEP` pixels, nor further than `DELAY_BEND` from where the slope said, so a
  branch that runs straight is of few points; of the delay's own branches those by the
  view are followed (`strips`, `DELAY_MOST` at most), across all of the view (the gains
  go as far each way as that takes; below the least gain of the poles' branches those
  are held at the poles, `hold`), each a line in the transfer function's colour, one of
  the lower half plane in dots (made in `draw`, as many as the view has). Its view is
  zoomed out only as far as a pan stays smooth (`delayReach`, the pane's `limits` a
  function: a height in strips, fewer the more poles and zeros there are, `DELAY_COST`,
  `DELAY_FRAME`, `DELAY_HIGH`; never less than shows all poles and zeros). A root that
  has come to a zero stays there. A pole with a zero at its
  place stays there (`fixed`), and a branch that cannot be found stays where it was
  (`lost`). What needs a polynomial's roots (`solveLocus`) asks whether `locus.tau` is
  there. Checked: every point against the equation, and how many roots a view has against
  how often 1 + k G goes around 0 along its edge.
- A transfer function that is kept as samples (`sys.sampled`: one that Julia sent so, or a
  derived one that is no rational function with a delay) has an icon after its name in the
  list, values on stems (`SAMPLES_ICON`, a `.sampled`), whose tip says so and what it has
  not: no root locus and no time response.
- Hidden for now is also of one plot alone (`session.hid`, by label: the names of the
  plots; `hidAt`, `hideIn`, `showIn`, `everyPlotOf`): a plot's right-click menu ("Hide L in
  This Plot") hides the curve there and in no other plot, the time responses and the root
  locus too, and the dashed eye of that plot's card shows it again there (of one that the
  list's eye hid in all, in that plot alone: it stays hidden in the others). The list's
  eye is dashed while a transfer function is hidden anywhere (`hidSomewhere`; its tip
  names the plots), and a click then shows it in all its plots; open, a click hides it in
  all (`session.shown`). Show All shows all in all. Julia says it with
  `control_plots_show(G, plot; show = false)` (`hidden_in` of the entry, the plots by the
  names they are said by; `sentHid`), and "Code" says `show = false` in the call of each
  plot that it is hidden in. The `show` of `control_plots` is of all its plots.
- Parameters: `control_plots_param(name, value; min, max, scale, description, tex)`
  declares one (`params` of the file, in that order: `name`, `value`, `min`, `max`, `scale`
  "linear" or "log", `description`, `tex` where it is said), and a transfer function
  written with them and `control_plots_s()`
  is sent as what it is at those values (`kind` "zpk", or "samples") and, beside that, as
  what it is made of: `parametric` (`tree`, `params` that it names, `refs`, the labels of
  others in it), `tex` with the parameters' names. The page (`readParams`, `PARAMS`,
  `followed`) makes it of the values now with `parametricSystem(tree, values, get)` of
  `numerics.js` (with it: `compileParametric`, which reads a tree once, kept by the tree's
  object, so the file's trees stay the same objects; `evalParam`; `paramsOf`, `refsOf`,
  `namesIn`; `polyRoots` and `trimmed` for each `poly`, which is of a low order because
  Julia keeps what was written as factors; a node `{ "t": "minreal", "arg": … }`, Julia's
  `minreal`, cancels the zeros and poles of its argument that are nearly the same at each
  value, `minimal`), in `readSystems` among the derived ones and the variables, each after
  those that it names. One without `refs` is listed under "Variable transfer functions"
  (no dropdown), one with them under "Derived transfer functions"; one that the values do
  not allow (a negative delay) is listed as the broken derived ones are, with why, and is
  there again when they do. The parameters of another script than the one that called last
  are not in the file once that script, which sent some, has none in the list (its G gone
  for the next script's G), unless a transfer function still names them (`params_said`, `CALLER`).
  A tree that the page does not know, or a parameter that is not
  declared, leaves the entry as it was sent, and so does one that cannot be made at the
  values that Julia sent (`asSent`, `sentFor`: not one made of itself); its tip says why
  (`sys.unfollowed`). The first line of a tip names the parameters that the transfer
  function depends on, through the others too, in the order declared (`sys.depends`), and
  its formula is the `tex` as sent.
- A formula names the others that are in the list where it was written with them: also a
  polynomial times or over a factor without s (`K = g * K_lead * K_lag`), which Julia keeps
  as one polynomial with the factor in its coefficients (so each is of a low order) and
  beside it as what it was written as (`from` of a `Poly`, `written` in `symbolic.jl`): the
  tree and the `tex` say g times K_lead where K_lead is in the list, else the polynomial.
- The card "Parameters" (`showParams`, between the list and the margins; hidden without
  any) has a `.field` for each: name, `.info` with its description, number box, slider
  (`SLIDER` steps, by equal factors where `scale` is "log": `paramOf`, `paramAt`). A value
  that is typed is taken into min..max, as in `gui scan_image`. One that is not as sent
  has an arrow after its name that puts it back (so does a double click on the name), and
  the same arrow after the card's title all of them (`params-sent`, while one is not as
  sent). A parameter's name is its `tex` typeset, where it has one (`paramName`: on its
  slider and in the first line of a tip, `paramsSaid`; in the formulas, Julia writes it):
  `control_plots_param("w_slosh", 7; tex = raw"\omega_{\text{slosh}}")` prints as w_slosh in
  Julia and shows as ω with "slosh" under it in the page. The values that are not as
  sent are `session.params` by name
  ({ value, sent }: no longer set once Julia sends another value, or another run starts),
  so they are undone with the rest (a drag is one step), kept over a reload, and "Code"
  says the values that show.
- A parameter can show as a line across the Bode and sensitivity plots, at its value as a
  frequency (rad/s, or Hz as the axis is): the eye after its `.info` in the card, off at
  first (`prefs.paramLines`, so undone with the rest; `setParamLine`, `showParamEyes`). The
  eye is there only for one that `control_plots_param(…; visible = true)` declares
  (`visible` in the file), and `show = true` (`show`, which has `visible` too) opens it,
  once for what Julia says (`paramLinesSaid`, `session.paramLinesSeen`); "Code" says both. It
  is grey and dashed under the curves (a BokehJS Span, `placeParamLines` with each frame),
  solid while it or its row in the card is pointed at (`PARAMS.hotLine`,
  `lightParamLine`), when the tip names it, and it is dragged along the axis to set the
  value within min..max (`paramLine`: a thin `.param-strip` of the page's over it takes
  the mouse, with a mouse's shape of its own, before BokehJS's pan). Its tip lets the plot
  show through (`.through` of `theme.css`). While the mouse holds a slider or a line
  (`PARAMS.held`), a pause is no rest: the plots are fitted again only when it is let go,
  and meanwhile a y range that follows the curves glides to what a fit has it with each
  frame (`GLIDE`: fast where a curve needs more room, slower where less), so it neither
  cuts a curve off nor jumps, and letting go leaves it as it is. The sensitivity plot's
  follows its curves too (`followBode`, as `fitFrequency` has it).
- Another value makes the transfer functions that depend on the parameter again as the same objects
  with other numbers (`renew` in `readSystems`' `make`: what it is made of and their `rev` say
  whether; `NUMBERS` is all that goes, and `asked` what is worked out anew), so lines, entries of
  the list and all that is set stay, and nothing else is made again. `sys.rev` counts on: `draw`
  works out the curves of those lines alone whose `rev` is another (each line's `rev`, a response's
  `T`; `relocus` moves a root locus's marks). Once a frame, however many values came (`setParam`,
  `reparam`). While a slider moves (`PARAMS.moving`) what takes long waits until it rests
  (`paramsRest`: 200 ms without another value, or the slider let go): one that shows nowhere is not
  made again (`idleNow`), the worker is asked of those in the tables only, one question of each at a
  time, again as soon as the answer is back (which the tables say at once, `told`, at most every
  `WORKER_EVERY` ms, each row changed in place, `patchRows`: a table made again cost frames; a row
  waiting for its first answer is the one it had, `MARGIN_ROWS`, and the two cards do not get
  smaller until it rests, `tallest`), and what takes long is made again as often as it can be, not
  left until it rests. The run through time of a closed loop with a delay (tens of ms) is made in a
  worker (`askSim`, `SIMS`: two of worker.js, each keeping the runs it was asked of, `made` and
  `reaches` of `makeSim`), one question of a line at a time, each line showing what it had until the
  points are back (`ptsT`, the `T` that they are of; drawn once a frame, `SIMS.frame`; a worker that
  fails has the page make them from then on); at rest the page makes them itself, the same numbers,
  its own runs followed first as far as the view, `WARM` ms a frame (`warmed`). A root locus that
  took more than `LOCUS_SLOW` ms (`locusWaits`; one that does not show waits until it does: BokehJS
  lays a figure out for its data, shown or not) and the sensitivities of one with a delay (samples;
  those that fit in `SENS_BUDGET` ms a frame in all, by what each took the last time, `staleSens`,
  `sensTook`, with each frame; a line of the sensitivity plot is made again when its pair is
  another) are made one of them in a frame and the next `PACE` times as long after that frame as it
  took (`due`, `slowDone`, `SLOW`: one clock for all, as each of its own added up to frames of 115
  ms; the responses too, without a worker), showing as it was meanwhile. Whether the delayed loop is
  stable is worked out only when how long a response takes is asked (`grows` of `delayedLoop`). At
  rest (`paramsRest`) a Nyquist plot, a Nichols chart or a root locus that is fitted is fitted
  again. Not a plot over a frequency or the time (Bode, sensitivity, the time responses): another
  value of a parameter never moves its x axis, which is the user's until they fit (F), and its y
  range follows the curves by itself (`follow`). The plots over time get their exact curves one
  with each frame after that one (`PARAMS.settle`, `settleNow` in `drawNow`: a release had a
  frame of 32 ms, now none over 20), and how long a time a plot over time's responses take
  (`g.found`, a run through
  time) is worked out only when it is asked for: not where its settings say how long, until their
  card shows. Only when one can no longer be made, or can again, are the list and the lines made
  again; a plot whose transfer functions cannot be made at these values says so in its hint. "As
  Sent" shows only while a value is not as sent. (Measured, headless, 300 frames of a drag: the
  user's `w_slosh`, six plots with four delayed loops' responses, a p90 of 37 ms and 58 of 229
  frames over 20 ms before the worker, the grid kept and BokehJS's CSS read once; after, 2 to 6 of
  300 and a p90 of 17.5 ms; its sensitivity and root locus tabs and the drag of its line 0 or 1.)
- What a slider costs while it moves is kept down too (measured: the processor time of each
  of the browser's threads through a drag, four cores before, 2.4 after, the frames as
  they were): a worker is not asked again as soon as its answer is back, but a line of a
  plot over time at most every `SIM_EVERY` ms and the tables' numbers every
  `WORKER_EVERY`; a worker's run through time is in fewer steps (`SIM_ROUGH` of `makeSim`
  for `SIM_FINE`: a third of the work, within a third of a pixel), which the page's own,
  exact, takes the place of when the slider rests (`rough` of a line); `loopPeaks` asks
  what L is once for S and T, and looks all the way only at the tops that may be the
  highest (`PEAK_FIRST`, `PEAK_NEAR`: the same numbers, a third of the time); and `at`
  of a rational one takes a pair of roots a ± jb as one factor (one logarithm and one
  angle for two: the same to 1e−13, 40% less time).
- A closed loop's time response is made two ways that have nothing in common: of the
  closed loop's poles (`loopTime`), and of G and K as state equations with the loop closed
  around them (`loopSpace`, its `alt`). Each is held against what the loop is at a few
  frequencies, from G and K themselves (`faithful` in `responseOf`), and the first that
  stands is used: poles of a loop of a high order, or poles alike, are not known to many
  digits, and the states of G and K can lose theirs over a long time. `polish` makes a root exact on
  D + k N as its factors, not on 1 + L. `timePoints` checks itself (each fourth step
  against one made with another rounding) and gives `{ t, y, why }`: where the two come
  apart there are no points from there on, and `why` says so, which the plot shows over
  its curves (`saysWhy`, a `.why` note). What is not a rational function with one delay
  is sampled by `settled` as finely as its phase and gain turn (a quarter radian a step, a
  ripple of two delays followed, `SAMPLES_MOST` at most).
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
