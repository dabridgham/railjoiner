# Railjoiner

A CAD program for designing model railroad modules and planning show layouts
from them. It targets the Free-moN modular standard first; other standards may
follow. It exchanges files with XTrackCAD, so people using that can take part.

Pre-alpha: the core model, native format, XTrackCAD import and a module editor
that can design from a blank sheet exist. New modules are expected to start here;
`.xti` import is meant as a transition, with export as the lasting link.

## Build and test

    make test      # unit tests
    make corpus    # imports and re-exports the real files in ../free-mon, ../Misfits
                   # and XTrackCAD's own examples, six at once
    make tools     # then: build/rj-import IN.xtc [OUT]
    make app       # then: ./railjoiner [FILE]
    make selftest  # the window's self-tests, on a virtual display

This needs only `chicken-bin` and `libchicken-dev`. Use no eggs in the core unless
there is a strong reason. Every program is one file: the modules are
compiled as static units and linked, with Chicken's runtime, into each
(`csc -static`), so `build/railjoiner` and the others run with no Chicken
installed and no repository path. `make libs` builds the same modules as
shared libraries in `build/libs`, only for trying things in `csi`.

On Windows the same targets run in MSYS2's UCRT64 shell (make, gcc, unzip,
curl), with Chicken 5.4.0 built there with `-Wno-incompatible-pointer-types`;
the Makefile includes `windows.mk` there. `railjoiner.cmd` runs the window,
and `make utf8check` checks paths that are not ASCII. After cloning, set
`git config core.autocrlf false` in the repository: Git for Windows sets it
true for the whole system, which changes the fixtures' line endings.
MSYS2 has no git of its own: `pacman -S git`, or Git for Windows on the
PATH, lets the build name its commit (without, `--version` gives none). The tests in `tests/run.scm` must pass before committing.

| Path | Role |
|---|---|
| `src/sexp.scm` | Strict file reader and writer; `rj-error` |
| `src/node.scm` | Document trees and schema checking |
| `src/model.scm` | Modules, shows, validation, load and save |
| `src/geometry.scm` | Plane geometry; flattens items to polylines |
| `src/cornu.scm` | Easement solver |
| `src/xtc.scm` | XTrackCAD import |
| `src/xtc-out.scm` | XTrackCAD export of a module or layout |
| `src/dxf.scm` | A module's sections as DXF, a file each |
| `src/settings.scm` | The settings folder and settings file |
| `src/part.scm` | A part drawn in the editor: its ends, routes and object, and parts files written |
| `src/library.scm` | Static objects from parts files and XTrackCAD's parameter files |
| `src/standards.scm` | Free-moN checks, from the standard dated 20230206 |
| `src/sketch.scm` | Constraint solver and analysis |
| `src/elevation.scm` | Heights of track, solved from the heights and grades set |
| `src/edit.scm` | Operations on a module |
| `src/layout.scm` | Modules placed in a layout: joins found, moving and snapping |
| `src/venue.scm` | Venues: rooms, obstructions and labels |
| `src/pdf.scm` | A small vector PDF writer, Helvetica text |
| `src/print.scm` | A layout on one sheet, with its data block |
| `src/checks.scm` | A layout's checks, totals and inventory |
| `src/session.scm` | Open document, undo, and every UI command, as JSON |
| `src/version.scm`, `VERSION` | The version, the commit built and the licences built in, read when compiled |
| `src/json.scm` | JSON for the session and UI link |
| `src/markdown.scm` | The Markdown the manual is written in, as HTML |
| `src/help.scm`, `docs/manual/` | The manual, built into the program, and its pages and pictures |
| `tools/rj-manual.scm` | The manual as web pages (`make manual`, into `build/manual`), for the web server with the downloads |
| `docs/web/index.html` | The front page of railjoiner.org, put there by hand with `app/icon/railjoiner.svg`; its pictures are the manual's |
| `tools/make-shots`, `docs/manual/shots/` | The manual's pictures, taken by driving the window on a virtual display |
| `app/` | The webview shell, the system file dialog, close button and what follows a crash of the page (`dialogs.c`, Windows `dialogs_win.cc`), and `ui.html` |
| `app/icon/`, `app/railjoiner.ico` | The icon: the SVG master and each size, made by `tools/make-icons` and committed |
| `packaging/linux/`, `tools/make-deb` | The `.deb`: desktop entry, file types, and the script that builds it (`make deb`) |
| `third_party/mingw-w64/` | Licences of MinGW-w64's runtime and winpthreads, linked into the Windows programs |
| `packaging/windows/railjoiner.iss` | The Windows installer, for Inno Setup (`make installer`) |
| `windows.mk`, `app/railjoiner.manifest` | The Windows build; the manifest makes the C runtime take UTF-8 paths |
| `docs/file-format.md` | The native format |
| `docs/xtrkcad-format.md` | XTrackCAD's format, as learned from its files |
| `tests/data/` | Fixtures that pin the on-disk format |
| `third_party/chicken/LICENSE` | Chicken 5.4.0's licence, from its source, shown in About as it is linked into every program |

Documents are immutable S-expression trees: edits return a new tree. That keeps
unknown entries automatically and gives undo for free, so do not convert them to
records.

## Decisions

- **License:** MIT. Do not copy or closely translate XTrackCAD code, including
  `app/cornu/` (Spiro, GPL). Reading it to learn the file format is fine.
- **Do not bundle XTrackCAD `.xtp` parameter files** until their license is
  checked. Load them from the user's install or a separate download.
- **Language:** Chicken Scheme 5.3 on Debian. Stay within what 5.3 and 5.4 share,
  because Homebrew ships 5.4.
- **Platforms:** Linux and Windows 11; macOS later, not yet tried. Each
  needs its own `rj_file_dialog`, `rj_catch_close`, `rj_farewell`, `rj_open_address`, `rj_name_program` and `rj_crash_page`: `app/dialogs.c` is
  GTK, `app/dialogs_win.cc` Windows. On Windows the webview is WebView2,
  part of Windows 11; webview's own loader is used, so there is no
  WebView2Loader.dll. Its header comes from Microsoft's WebView2 SDK
  1.0.1150.38 (the version webview 0.12.0 pins), fetched from nuget.org
  into `build/webview2` against a pinned SHA-256 and never committed: it
  is under Microsoft's licence. Every Windows program is linked with
  `app/railjoiner.manifest`, for UTF-8 paths (the Makefile's `RES`, empty
  on Linux), and the window with a 32 MiB stack (Windows gives 1 MiB,
  Linux 8). The window is linked as a windowed program
  (`-mwindows`), so no console opens beside it; `--version` borrows the
  console it was started from, through `rj_attach_console`. WebView2
  keeps its profile in `%APPDATA%\<the program's file name>`, which
  packaging will need to know.
- **Version:** `VERSION` holds it (0.1.0 to start, for the first package),
  raised by hand. `build/commit`, from `git describe`, is rewritten only
  when it changes, so a new commit relinks the programs and recompiles
  nothing else. About (in the top bar) shows the version and commit, the
  copyright, and the licences of what is linked in (Railjoiner, Chicken,
  webview, and on Windows MinGW-w64's runtime and winpthreads), each opened in full, as Chicken's and webview's licences ask of
  a program carrying them; `--version` prints the same line.
- **Windows installer:** Inno Setup 6.3 or later, `make installer`
  in MSYS2 giving `build/railjoiner-VERSION-setup.exe`. For all users
  by default (Program Files, asking for an administrator), or the
  person alone by choice; unsigned, so SmartScreen warns on first run
  (the user's choice). It installs `railjoiner.exe` and the licences
  only: a Start menu entry, a desktop one if asked, `.rjm`, `.rjl`,
  `.rjv` and `.rjp` opening in Railjoiner, and an uninstaller that
  leaves each person's settings. It warns before installing where
  WebView2 is missing. Its AppId never changes.
- **Linux package:** a `.deb` (`make deb`, needing dpkg-dev), built
  from the working build with no debhelper: the window stripped into
  `/usr/bin`, a desktop entry, the icon in the hicolor theme, and
  `.rjm`, `.rjl`, `.rjv` and `.rjp` as file types opening in it. Its
  dependencies come from `dpkg-shlibdeps`, so it is built on the oldest
  system to be supported; WebKitGTK 6.0 means Debian 13 or Ubuntu 24.04
  and later. Suggests `xtrkcad`, whose parameter files are read where
  Debian puts them.
- **The window opens at 1280 by 800** unless the window manager has been told
  otherwise (the user's choice: Fluxbox remembers a place and size). It knows
  the program as `railjoiner`, set by `rj_name_program` before the window is
  made, as the desktop entry's `StartupWMClass` is.
- **Bug reports** go to the repository's issues on GitHub.
- **Icon:** a short piece of track on the diagonal, six ties in rainbow
  colours, steel rails and yellow rail joiners (the user's choice). At 16
  and 24 pixels it is drawn pixel by pixel, level, four ties at 16;
  larger sizes are rendered from the SVG. `tools/make-icons` (Python,
  Pillow and Inkscape, a one-off) writes them all,
  committed so that building needs none of it. On Windows it is the
  resource every program carries, under IDI_APPLICATION's ID so webview
  takes it for the window, beside a VERSIONINFO made from `VERSION`. On
  Linux it is to be installed in the icon theme with the `.deb`.
- **The manual** is Markdown in `docs/manual/`, built into the program
  (`src/help.scm`, as the licences are) and read in the window's Help
  panel (F1), page by page, following links between pages; nothing is
  installed beside it (the user's choice). `index.md` is the contents,
  its links setting the pages' order. Tutorials come first, then
  reference by area. `src/markdown.scm` converts only what the manual
  uses, and shows HTML as text. Its pictures are taken by
  `tools/make-shots` (Linux, xvfb and ImageMagick), which runs the
  window with `--shots`, a script setting each scene as a person would,
  and are committed, as the icons are, so building needs none of it. No
  picture may show the person's own paths or files. The tests check
  every link and picture resolves. `make manual` writes the same pages as HTML,
  with their pictures as files, for the web server, where the packages
  sit beside them: Getting started is the downloads page. Its links are to
  `railjoiner-setup.exe` and `railjoiner_amd64.deb`, always the newest
  version (the user's choice): symbolic links on the server to the files
  that name their version, moved at each release once both are up.
  `@VERSION@` in a page is the version. In the window such a link opens in
  the person's browser, at `manual-site` (`src/help.scm`:
  railjoiner.org/manual/, the packages at the top of the site), with a button
  beside it to copy its address where it is not within a sentence; only http and https are ever opened.
- **Started from its own folder** (the Start menu on Windows), the window
  moves to the person's Documents folder, or home, so the picker does not
  start among the program's files (the user's choice).
- **Files are picked** by typing a path with completion, or through the system
  dialog (Browse…). Both open and Save As work either way.
- **The page can crash without losing work.** Its process is its own, and what
  is open is held by the session, so `rj_page_ended` loads the page again and
  it asks for the view: the document, its undo and what is unsaved are as they
  were. Three times in a minute, or on Windows when WebView2's browser process
  has gone, it gives up (the user's choice): what is unsaved goes to a file of
  its own in the settings folder's `recovered`, first in Recent, never over the
  person's, and the window says so and closes. Such a file keeps the module's id
  and opens as not yet saved, Save offering the place it came from
  (`recovered-from`). `--selftest --crash` ends the page's process three times.
- **Files are written by `write-text-file` alone** (`src/sexp.scm`): beside
  the target, its size checked, as Chicken's ports do not report a full
  disk, then renamed into place. The names used beside it are ones not in
  use, as `Yard.rjm.old` may be a person's own copy, and a file marked
  read-only is refused, not replaced. A command that fails, its view included,
  puts the session back as it was (`session-dispatch`), so the window and
  the session never hold different documents.
- **Save As makes a new module** (or venue), with its own id from revision 1
  (the user's choice), unless its own file has gone, when it has only moved.
  Undo then goes back within the copy. A save's revision always passes the
  last one saved, undo or not. A layout given two modules sharing an id and
  revision that differ gives the later one an id of its own, and says so.
- **One document is open at a time.** Opening another, New, closing the
  window and Ctrl-Q all ask first about unsaved changes, in one bar: save
  (where the file has a place), let them go, or keep working. Tabs, or
  another window, may come later (the user's choice); a second window
  would need settings re-read before each write.
- **Settings** live in the person's settings folder (`~/.config/railjoiner` on
  Linux): the recent-files list, and `settings`, an S-expression set from
  Settings in the top bar (or by hand): the person's name, new layouts'
  aisle width and paper, the gap below which there is no way through,
  whether track is coloured by grade, and folders of parts files and of XTrackCAD's parameter files. Each change is
  written at once. The window writes the file whole, keeping entries it
  does not know but not comments; a comment at its top says so (the user's
  choice), and how to write a Windows path there. A file it cannot read is
  left alone, nothing saved, until mended, and Settings says why. The default scale and standard are to join it once there is a
  second of either. Environment variables are not used for settings. `RAILJOINER_CONFIG` names
  another folder; the tests and `--selftest` set it so as to leave the real
  one alone.
- **UI:** HTML and canvas in a system webview, through a thin binding to
  webview 0.12.0. Do not use the `webview` egg, which uses Internet Explorer's
  engine on Windows. If the webview fails on another OS, the fallback is a Qt 6
  shell embedding the same core, not a local web server.
- **Editor logic belongs in `src/session.scm`,** so it can be tested without a
  window. `app/main.scm` only passes JSON through.
- **Export** is one dialog for every format: Export… in the top bar opens the
  path bar with a format menu beside it, the extension following the format.
  A module goes to XTrackCAD as .xtc or .xti, or to DXF, a layout as .xtc.
  Every document (module, layout, venue, part) also goes to a PNG picture,
  for sharing: the whole of it fitted to a width in pixels typed beside the
  format, drawn plainly in the light colours with nothing selected, without
  constraints, checks' marks or, for a layout, the data block (the user's
  choice). The window draws it on a canvas and the session writes the bytes,
  so it matches the screen rather than being tested in Scheme.
  Full-size PDF drawings on several sheets (on hold) would join them for modules
  only: a layout is never wanted at full size. Print (a layout on one sheet,
  Ctrl-P) stays separate.
- **Never run a GUI program on the person's display** to check something:
  XTrackCAD is installed, and its exports are looked at under `xvfb-run`
  with `HOME` pointed at a scratch folder. Railjoiner's own self-tests run
  the same way (`make selftest`), since a window popping up takes the
  keyboard from whatever the person is typing in. `--selftest --window` is
  the one for what is typed, picked or dragged when something else happens.
  They must not depend on
  the window's size: it differs there. On Windows `make selftest` runs
  each on a desktop of its own (`tools/selftest-win`), under a copy of the
  program whose WebView2 profile is removed afterwards, with Chromium told
  not to slow a window that is never seen.
- **Printing:** never print through the webview. WebKit's print scale was wrong
  in testing. Scheme writes 1:1 PDFs directly in physical units.

- **Standards checks inform and never block.** The user is deliberately a little
  loose about the standard, so checks point things out in plain, unalarming words.
  Each says where it is: pointed at in the Checks list it is marked in the
  drawing, and clicked it stays marked and is brought into view.

- **Geometry stays in floats, not integers.** Rotations rule out exact grids.
  Exactness comes from dimensions and constraints, not from coordinates.
- **Snap to drawn geometry, not a grid.** Grid snapping is out for now; it may be
  reconsidered for laying track, once that work shows whether it is wanted.

- **Snaps create constraints.** Dropping on a midpoint adds a midpoint constraint,
  so the relationship holds when the design changes. Shift suppresses snapping.
  The reach is in pixels but capped in real inches (`snapMost`, `layoutMost`):
  2 in, a foot in a venue and for modules in a layout, as zoomed out a few
  pixels are feet. The figures are guesses, the user's to change. Both corners
  clicked for a rectangle snap, and filling a gap shares the edges round it.
  But ends of track, edges or drawings tied together (a drop on a point, or
  Shift-C) become one point, the coincident going: turnouts, sections and
  fills are found from shared points, and Oakfield's turnouts showed as
  0.1 degree crossings while their points were only held together. Files
  holding such ends are mended on opening. Construction keeps its points apart.
- **Driven dimensions only measure,** shown in parentheses. A dimension the
  sketch already sets comes in driven rather than being refused, and any
  dimension can be switched between driving and driven.
- **Deleting a line takes its constraints,** as OnShape does, including those
  on a side that was split, once no line runs between its points.
- **The sketch's free count shows what is free:** pointed at, it rings the
  points that can still move; clicked, they stay marked and are brought into
  view, as a check's marks are.
- **The side panel is made afresh at each change,** so `render` puts the
  keyboard back in the box it was in, with what was typed. Ctrl-S takes what
  is typed in a box first, and Ctrl-Z there is the box's until nothing typed
  is left to undo.
- **Another document starts afresh:** in Select, nothing picked, marked or
  half drawn. Save As keeps the view and the selection.
- **Constraints from the keyboard,** as MITCAD does it: Shift and a letter adds
  one to what is selected. C coincident (and point on line or arc), P
  parallel, E equal, R perpendicular, D the dimension that fits (length,
  distance, radius or angle: a selection is never offered two), H, V and T
  for horizontal, vertical and tangent, and L a height at a point of track
  or a grade on a piece of it. One that does not apply says so. The
  buttons name their keys. X makes lines and arcs construction (MITCAD's key),
  T track, B edges (benchwork) and W drawings: what is selected, or with
  nothing selected, what is drawn next. Label is N, Circle C, Rectangle G
  and Fill I.
- **Dimensions are edited in place:** double-click one in the drawing, and a
  new dimension opens there for its value. The constraint list is rarely
  wanted, so it starts closed and scrolls within the side panel when open.
- **Select is the resting tool.** Esc returns to it from any tool, and in Select
  clears the selection. A click toggles an item in or out of the selection, so
  picking several needs no modifier; a click on empty space clears it. A click
  on several things lying together, such as two stacked tracks, asks which with a
  small menu, as KiCad does, once the button comes up; one already selected is
  taken without asking, and a drag from there moves the points or draws a box.
  Tracks, lines or arcs on top of each other are also noted. A drag from
  something not selected moves it and leaves it unselected, the selection
  as it was before; from something selected, it stays selected (the user's
  choice), in the module editor and in a layout alike. M acts just as a
  drag does, wherever it is used (the user's choice), carrying what is
  selected, or with nothing selected what is under the pointer, until a
  click drops it; Esc puts it back. In the module, venue and part editors
  objects alone move as bodies, snapping and turning with R; one point
  moves as a dragged point does, snapping and tied where it lands; lines,
  arcs, circles, easements and several points move together by the
  pointer's travel, the sketch solved round them, and R turns them as they
  go about where they were taken, labels with them. Constraints are never
  changed to let something turn (the user's choice): held from turning, by
  a horizontal, vertical or fixed constraint or a tie to what is not moving,
  it moves unturned, keeping its shape, and the status line says what holds
  it. Labels alone move and turn with R as they go. Each M is one undo step. A drag
  on a line moves it the same way, both ends together, with the rest of the
  selection when it was selected (a drag on an arc still reshapes it). A point selected
  alone lists what uses it, so a point that seems to do nothing says why. A box dragged left to right
  takes what is wholly inside, right to left anything it touches; Shift adds
  and Ctrl removes. Middle or right drag pans. Delete removes
  everything selected as one undo step. Drags show everything that moves,
  including easements and endplates, as they go.
- **Interaction models:** OnShape and FreeCAD for sketching, KiCad for moving
  objects around. The UI matters a great deal here, and what the
  user wants is still being worked out, so expect it to change.

## Track

The user's design is in `msgs/thoughts-on-track.md` (git-ignored). In short:

- **Dynamic objects** (straights, arcs, Cornu curves) are sized on the fly.
- **Static objects** come from a database at fixed size and are only placed and
  rotated: track pieces, turnouts, crossings, slips, bridges, turntables, and even
  trackless items such as buildings. Users can make and share their own, which
  means another file format. They hold graphics as well as track.
  - **A placed object is a rigid body in the sketch:** its ends are sketch
    points that keep their shape, so track drawn from it is held tangent,
    dimensions can place it, and it moves as a whole when the design changes.
    The module keeps its own copy of each object, so it stays complete when
    shared, and the object is mirrored as an ordinary `turnout` item, so
    drawing, checks and export need know little of it.
  - **First source:** the XTrackCAD parameter files in the person's own install
    (`/usr/share/xtrkcad/params` on Debian, `Program Files\XTrackCAD\share\xtrkcad\params`
    on Windows), read where they lie and never
    bundled: they are GPL. Railjoiner's own parts files (`.rjp`) sit beside
    them in the Library panel, made in the part editor (below).
  - **The part editor is the module editor** with what a part lacks taken
    away, as a venue's is: a part has no edges (the user's point: modules
    need them, parts do not), sections, endplates or standard. One part is
    open at a time, as a document `(part ...)`; Save puts it into a parts
    file, beside the parts already there, keeping its sketch so it can be
    changed again. Its ends and routes are found from its track, never
    drawn: an end is where nothing runs on, a route goes straight on where
    track meets. A parts file of several parts asks which to open. Parts
    without a sketch open as sketch track.
- **Hand-laid turnouts are not objects.** A curve touching a line or another curve
  tangentially is a turnout, and two tracks crossing are a crossing. The user
  controls radii; the editor shows the frog number or crossing angle as a driven
  value. Track started or ended partway along a straight or arc splits it
  there to make the points, whichever way it was drawn. A straight starting or
  ending on a straight at an angle is refused, as it cannot make a turnout. Not partway along a Cornu curve: turnouts are built from straights
  and arcs, as hand-laid ones are, and the prototype avoids turnouts in easements.
  The user chose this to keep things simple; a Cornu curve can still be the
  diverging route.
  Turnouts are found from the track each time (`track-junctions`), never stored.
- **Frogs may be straight or curved.** The user will build both. Fast Tracks'
  templates curve, then run straight through the frog; others keep a constant curve. Frog number is the cotangent of the angle
  (#6 is 9.46 degrees). Take the angle where the two centerlines are one gauge
  apart, which handles both kinds with no special case. Radius alone does not set
  it (a Fast Tracks N #6 is 23 in; a pure arc to the frog needs 26). The displayed
  number only needs to be approximate.
- Scale track, with rails, points and frogs, shows when zoomed in (gauge 8 px or
  more), so that clearances in places such as yard ladders can be seen. Each
  route keeps its own two rails, which meet at the points and cross at the frog;
  ties where routes overlap merge into long turnout ties. Frogs get wing rails
  and guard rails, at model (about NMRA) flangeways, sized after NMRA
  RP-13.5 to 13.8: a guard rail mostly ahead of the frog point, longer from
  #8, wing rails past the point by frog number, the N figures taken in
  scale inches for every scale until others have their own. They are found
  from the drawn rails, so imported turnouts get them too. A diamond crossing is
  drawn after Fast Tracks' templates: its
  acute frogs, at its ends, as a turnout's; at its obtuse frogs, at its
  sides, the outer rails meet in a knuckle, each inner rail ends in a
  point, and inside two check rails meet in a bend, the four bends making
  a smaller diamond in the middle. A point's other half and the guard rail
  opposite an acute frog are one rail, running out to end level with the
  wing rail across the track. From 70 degrees (a guess, the user's to
  change) all four corners are alike, as in a photo of a model square
  crossing: a knuckle outside and two short guard rails meeting inside.
  No rail may lie in either track's flangeways (a self-test checks).
- **New track lives in the sketch** (`docs/file-format.md`, "Track in the sketch"):
  lines and arcs marked `track`, plus `cornu` entries. `sync-track` mirrors each
  piece as an ordinary section item, so checks, drawing and export need not know
  where track came from. Imported track stays as items, exported unchanged,
  until the user brings it into the sketch ("Make the track editable" in the
  module panel): then straights become lines, curves arcs, Bezier and Cornu
  curves Cornu easements keeping their ends' heading and curvature, and an
  imported turnout the pieces of its shape, found as a hand-laid one. The
  user's choice, after an Altoona module's endplate could not be moved.
  A tangent or parallel that would move track more than 0.05 in from where
  it was imported is left out (`adopt-moves`): a module is as it is.
  Until then, Flex touching an imported track end still makes an item.
  Once brought in, a turnout's diverging arc draws the radius note as any
  arc does; the user keeps it so.
- Track is cut at section joints, in the items only: the sketch keeps each piece
  whole, so the cut follows the joint.

## Portability rules

- The core (model, file formats, solver, PDF) is pure Scheme with no UI or OS calls.
- The solver takes its rows in an order that keeps the matrix mostly zeros
  (`elimination-order`), and a new constraint is solved with only what it is
  tied to (`sketch-group`): Oakfield's drags and another large module
  were too slow without. Try changes to it on such modules, dragging every point, old against new.
- Join lists with `mapcat` or `concat` from `src/node.scm`, never `(apply append ...)`:
  `apply` on a list of some 34,000 collects garbage for ever in Chicken 5.3, which froze
  modules of 262 pieces of track. Nor compile with `-O3` or `-specialize`: they take
  `(make-vector n #f)` as always holding `#f`, and break the section finder.
- Only the webview binding touches C.
- The UI uses standard canvas and HTML only; Windows runs Chromium, not WebKit.
- Build paths with Chicken's pathname procedures.
- Open PDF output in binary mode. Accept LF and CRLF when reading, and preserve
  a file's line endings when writing it back.

## Drawings

Buildings, platforms, roads and other pictures, on parts (structures) and on
modules alike, chosen by the user over separate shape tools:

- **A fourth kind of sketch line,** `drawing`, beside construction, track
  and edge, so dimensions and constraints hold drawings as they do anything
  else. Each line, arc and circle carries its colour and its width in
  inches, drawn to scale, both picked beside the kinds; picked with drawing
  lines selected, they change those. The boxes show what is selected, and
  go back to what was chosen for drawing next when it is let go. The Rectangle tool draws four lines
  held square, free to turn, of any kind but track. Circles (C) are
  construction or drawing, sized by a radius.
- **Any area closed off by drawing lines, arcs and circles can be filled** by clicking inside it
  with the Fill tool. The fill keeps its corner points, so reshaping the
  lines reshapes it; clicking again in the same colour takes it off. A fill
  whose lines no longer close an area is noted, not lost.
- **Labels,** as a venue's, in modules and parts too, an inch high to start.
  They can be turned (R, Shift-R, Alt by 1 degree) and coloured.
- **Fills and labels join the selection** as lines do: a click inside a fill
  takes it (a drag there still draws a box), a click on a label takes it,
  and a drag on a selected label moves every label selected. Delete,
  colour and box selection treat them as anything else.
- Drawings show in layouts and on the printed sheet as placed structures
  do, go to DXF on their own layer and to XTrackCAD as a DRAW. Placed
  structures, from a library or imported, go to DXF's drawing layer too;
  other imported drawings stay out, as some trace an imported module's
  benchwork, and so do the drawings of parts placed with track, a bridge's
  girders say: DXF drives the CNC (the user's choice). A venue has
  no drawing kind.
- In a layout a separable module's labels go with the piece whose section
  holds them (one outside every section, with the first).
- DXF leaves widths out: CNC cuts along the line, and an R2000 lineweight
  has not been tried in MITCAD.
- A layout's XTrackCAD export turns each module's labels with it, upside
  down past 90 degrees, as XTrackCAD itself would; only Railjoiner's own
  layout view and printed sheet keep them readable. The user's choice.
- Line and arc ends snap onto circles, held there as on an arc, and
  Shift-C puts a selected point on a selected circle. Points on a circle
  divide it for fills, so a chord's two sides, or an area running round
  the outside of a circle, fill as any other.
- Shift-T holds a circle tangent to a line anywhere along it, or to
  another circle, touching outside or within as they lie when it is
  added. An arc counts as a circle here, so arcs can be held tangent
  to lines and arcs they do not meet end to end; where they do, the
  tangent at the shared point is used as before.

## Elevations

Heights and grades of track, in the module and part editors. Layouts need
none: Free-moN endplates meet at one height. Under way: the core, checks
and XTrackCAD's heights are done, and Shift-L sets a height or grade in the
window, shown and edited as a dimension is. A point or piece selected
shows its heights and grade, a placed part its ends' heights and its
steepest route, and track is coloured by grade.

- **Heights are railhead heights above the standard's 50 in,** so flat
  track is 0 everywhere and carries no `elevation` at all.
- **Set as dimensions are:** a `height` at a point of track or a `grade`
  on a piece, driving or driven, by Shift-L. A height shows as `el 1.5 in`
  beside its point; a grade as its percent beside the piece, unsigned, with
  an arrow pointing uphill, and typing a minus turns it round; one the others already settle comes in
  driven. A piece split by track leaving it partway along gives a grade
  set on it to both halves, the same value on each (the user's choice). They are constraints in the sketch, solved apart from the plan
  (`docs/file-format.md`, "Heights").
- **Track is coloured by its grade** once anything is set: level as
  usual, a climb green through amber at the standard's 2%, red past it,
  whichever way it runs. A placed part's track is coloured too, each
  piece of it by the heights at its ends, weighed from the part's ends.
  Settings can turn it off; a picture for sharing leaves it out.
- **Endplates stand at 0** unless given a height; the standard allows a
  graded module's ends to differ by multiples of 3/4 in, but no module
  the user has seen does, and it would be awkward at a show. An endplate's
  short lead is held level unless set otherwise.
- **Between what is set, grades run evenly.** At points every route carries
  on the grade leading in until a height or grade further on says
  otherwise (the user's choice: it has to default to something). A dead end
  carries on as it came. A height set (an endplate's too) is a firm
  boundary: the grade is not carried through it, so a climb beyond it
  never pulls the track behind it up or down (a turnout on a.rjm dipped
  below 0 before). Nor does a grade on a diverging route bend the track
  through the points: the route whose curve carries on nearest the track
  leading in holds its grade, and the others take it only weakly, so a
  spur's climb starts at the points and the main between two endplates
  at 0 stays level (it humped before).
- **Checks,** as notes and issues like the rest, never blocks: a grade over
  2% (the standard's main line limit; a note, as main line is not yet
  known), track at an endplate not level for 4 in, an endplate's tracks at
  different heights, endplates not a multiple of 3/4 in apart in height,
  railhead over 62 in from the floor, heights set that cannot all hold, and
  too little room where track passes over track.
- **Track over track:** where two tracks cross more than 0.05 in apart in
  height there is no diamond: the crossing shows how far the upper railhead
  is above the lower, and the clearance under the bridge, that less the
  module's bridge depth (railhead to the bridge's underside, 0.25 in unless
  set in the module panel), is checked against NMRA RP-7.1's H for N scale,
  Modern era, 1.73 in. Free-moN sets no figure. One depth per module (the
  user's choice): few modules have more than one bridge, and those are
  worked out by hand. A part can carry its own depth (Bridge depth in the
  part editor), used in place of the module's wherever that part carries
  the upper track: a bridge drawn as a part knows how deep it is (the
  user's choice). The upper track is drawn on top, on a deck, the lower
  running beneath; a placed part's own drawings, its girders say, lie over
  the lower track too. Placed parts' track crosses sketch track and other
  parts' as sketch track does, its height along it weighed from its ends.
- **Not now:** vertical easements, profiles, and anything in the DXF, such
  as risers (wanted some day).
- **XTrackCAD** keeps a height only where one was set, and works the rest
  out on loading; import does the same, keeping which were set, and those
  become heights when the track is brought into the sketch. Export writes
  every end of track with heights as set. Before this, import read the
  track's own elevation, the last field of an end line, as each end's.

## Data model

- **Section:** one physical piece of a module's benchwork: any area closed off
  by edge lines. Lines and arcs are construction, track, edge or drawing, drawn alike and
  changed freely. An edge drawn across a section splits it; deleting it, or
  making it another kind, merges. There is no split or merge tool. Names follow
  the most shared edges. A name is changed in the side panel and shown in the
  drawing: inside its section where there is room, else just outside it, never
  over a label or drawn line, and left out until zoomed in where there is no
  such room. Broken loops, open edges and crossings are noted while
  the sections are still being drawn, never blocked. A loop module's middle,
  closed off on every side by the sections round it and with no track in it,
  is a hole, not a section, as on import; in a venue it is an obstruction. A
  loop of edges inside one section is a hole in it, cut out in DXF and kept
  out of the section wherever it is asked about; one holding track is a
  piece set into the hole, joined to the section all round (the user's
  choice).
- **Module:** one or more sections. It is the unit of show planning and
  arrives whole, except at joints marked **separable** in the module editor. In
  a layout such a module arrives joined but can be pulled apart there, used
  without some pieces, or have a piece turned end for end (Oakfield's middle
  sections are optional and reversible; a loop whose every section is a module
  in its own right is planned). A separable joint joins other modules as a
  pair of endplates would, but the standards checks leave it alone: such
  joints are knowingly loose about the standard. **Separable:** in a layout,
  such a module is placed as pieces, one place each, sharing a group; each
  piece is given to the rest of the code as a module of its own sections
  (`piece-module`), so checks, drawing and printing need not know of pieces.
- **Endplate:** a module's connection to other modules. Ordinary joints between
  sections are internal to the module. Tracks need not cross an endplate's
  centre (the standard dropped that, and the checks say nothing of it), so
  modules meet track to track, never centreline to centreline.
- **Layout:** placed modules,
  their connections, a venue and notes. Layout files embed a copy of each module,
  recording its ID and revision, and of the venue, so they stay complete when
  shared and can offer updates.
- **Venue:** the space a layout goes in: walls, doors, obstructions such as
  pillars, and text labels for orientation (main entrance, thermostat). Its own
  file, `.rjv`. Drawn with the module editor's sketch tools: edges are walls,
  and each area they close off is stored as a `section`. An area inside another
  is an obstruction, and is hatched. An edge can be marked not a wall, only the
  boundary of the space allotted (Springfield, in part of a larger hall): it is
  dashed, aisles are not measured to it, and crossing it is only a note. Doors
  are construction lines for now. A
  new venue is a rectangular room held square, its sizes driven: usually only a
  few sizes are known, so it starts free drawn and any can be made driving.
  Sizes show in feet and inches or metres and are typed either way (30' 6",
  9.3 m); a bare number is in the venue's unit. The Label tool places text, sized
  in inches so it scales with the drawing. Power outlets may be marked later.
  Most venues' outlets are not known ahead of time; at the Amherst show they
  are at the pillars.
  A new module, unlike a venue, starts as a blank sheet (the user's choice):
  no size is asked, its one section waits for the first loop of edges,
  which takes its name, and the Line tool is ready to draw edges. No real
  venue drawings exist yet; made-up ones are
  in `altoona/venues/`. Venues are not imported from XTrackCAD: so few will
  come that way that they are drawn by hand.

## Layouts

The user's notes are in `msgs/thoughts-on-assembly.md` (git-ignored). Free-moN
builds no loops of modules, only point to point with junctions, so placing is
moving rigid pieces: nothing is solved to close a loop. A loop that ever fails
to close is a note in the checks. Loop modules exist but are built to fit.

- **Modules come from** `.rjm` or `.xtc` files, or a folder of them. A future
  website, As-Built Modules (asbuilt.railjoiner.org), will hold measured modules and supply `.rjm`
  files; keep module ID and revision meaningful for it.
- **Shown simply:** outline, track as single lines, the tracks at each endplate
  made obvious, owner and module name, and MSS status, since signal modules are
  grouped together and spaced out within the group. Structures placed from a
  library (buildings and the like) show too, in their colours, under the
  track, in the window and on the printed sheet, and so do a module's own
  drawings and labels, and the drawings of parts placed with track, a
  bridge's girders say (the user's choice); labels turn with the module, never upside down, and
  are left out where too small to read, on the printed sheet too: the user
  would rather not clutter it. Other drawings stay out.
- **Connections are found, not drawn:** endplates meeting face to face, track
  to track, within a tolerance, are connected. Pulling a module away
  disconnects it.
- **Moving, as KiCad and XTrackCAD do it:** a click selects a module; clicking
  more adds them; a drag moves everything selected, or from a module not
  selected, that module alone, let go when dropped. A double-click selects all
  modules connected to it. A module placed as pieces (see "Separable") is
  taken whole by a click; a second click on it narrows to the piece under the
  pointer, a third lets that go. R and Shift-R rotate 15 degrees,
  anticlockwise and clockwise, as KiCad's do (the user's choice), wherever
  R turns anything: modules, parts, what M carries and labels. The
  layout's Turn box takes positive as anticlockwise, to match. M moves
  what is selected with the pointer, as a drag does, until a click drops it;
  Esc leaves it where it was, unturned too: R on the way, in M or a drag, is
  part of the one step. With nothing selected, M takes the module
  under the pointer, and leaves it unselected when dropped (the user's
  choice); the module editor's M does the same with an object. Dropped with an
  endplate's tracks near another's, what is moved turns and slides to line the
  tracks up, as XTrackCAD does. Of the endplates in reach it takes the one
  needing the least turn (the user's choice), turns within 15 degrees of
  the least counting alike and going by nearness, so modules can be brought together roughly
  misaligned. Where track counts differ, one track meets the nearer of two and
  the other is a stub; a wrong guess is fixed by moving it. Turning a large
  group, even the whole layout, needs fine control, about 1 degree, which may
  take a little more effort to reach.
- **Aisles matter:** a way to measure the space between things, and better,
  pinch points found and shown automatically. Narrow passages are sometimes
  accepted, but always known. Each aisle narrower than the layout's aisle
  width (3 ft unless set) is a check and is measured on the plan at its
  narrowest: where the floor narrows and widens again, so the inside of a
  corner is not one, and an even aisle is one however long. Walls that close
  no area off, partitions say, count as walls. Gaps under 1 ft are no way through and not aisles.
  Only aisles beside a module count: one between two parts of the venue,
  such as bleachers and a wall, is left alone (the user's choice).
- **The layout's checks** work as the module editor's: endplates open or
  nearly meeting, tracks out of line or left as stubs at a joint, modules over
  each other (one in another's hole too: the user's choice, as none is
  wanted there), an obstruction or a wall, narrow aisles, MSS modules in more than
  one run and signal modules side by side. More than five of a kind are told
  as one. The panel lists the totals and who brings what. The MSS rules are
  weak preferences, often overridden by stronger concerns, so they stay
  notes and suggestions, never issues.
- **Mainline length** is painted along each module's track: from one track of
  each endplate in turn, by the shortest way, to another endplate or to track
  already painted. An endplate whose track is painted adds nothing, so double
  track counts once; a loop counts its way in and once round; a dead end runs
  to its farthest end. This is the user's working rule, still being asked
  about among the group, so it may change.
- **Settings:** your name is the owner of new modules and who drew new
  layouts; new layouts take the aisle width and paper from the settings,
  and can still set their own. The gap below which there is no way through
  (1 ft unless set) is one setting for every layout.
- **Printed for setup:** a PDF of the whole layout on one sheet, letter by
  default (legal, tabloid, A4 and A3 too), turned landscape when that fits
  better, as large as the sheet allows: 1 in = 8.7 ft, to a tenth of a
  foot, or 1:71 for a venue in metres. Measured with the scale bar, not a
  scale rule: the user chose readability over standard scales, which left
  up to a third of the sheet empty. It shows the whole room, or by a
  checkbox beside the paper just the modules and an aisle's width round
  them, larger still. Open track ends are ringed, and aisles narrower than
  asked for are measured, as in the window. The data block is kept to
  two lines, so the drawing gets the sheet (a boxed block took too much): a
  header with the layout's name and venue, and a footer with a scale bar, who
  drew it, the date, the scale and module and owner counts. The window shows
  the same on one line in its lower right corner. The date is the file's, or
  today's while there are unsaved changes. Ctrl-P prints.
- **Also wanted:** totals (modules, mainline length, owners), the module list
  as an inventory of who is bringing what, modules that need their own power,
  and later power districts and venue outlets. Alternative arrangements are
  separate files unless a good single-file scheme turns up. Export to
  XTrackCAD if it is not too hard.

Show planning never looks inside a module, but design output does: PDF build
drawings and DXF for CNC treat each section separately, because each is built
separately. The user designs each piece in 3D in MITCAD (or FreeCAD) from the
DXF, then cuts it on a ShopBot with VCarve.

- **DXF:** a file for each section (`name-section.dxf`; a module of one
  section takes the name given), each in the module's coordinates so pieces
  line up when assembled, in inches. Layers: OUTLINE (true lines and arcs),
  TRACK (centerlines), ENDPLATES (a ring where each track crosses, and the
  name), JOINTS (with the other section's name), CONSTRUCTION, LABELS. The
  default writes easements as cubic splines, in R2000 without handles: MITCAD
  takes them, and the user prefers them. The other choice is R12, easements
  as polylines, kept as others use other CAD programs. Checked in FreeCAD's importer and LibreCAD.

A module may need power of its own at a show, an outlet near it (Omaha Yard
does). It is a whole-module flag, set in the module editor; in a layout such
modules are labelled, noted in the checks and counted, so they can be placed
near outlets. Power districts may come later.

MSS (Modular Signalling System) support is a whole-module property: crossover
(detection) or cascade (signal), never different at each end. A junction might
support it on the through tracks but not the spur, so leave room for that.

Adapter modules between standards exist, so a module's standard may eventually
need to be per endplate. Handle that when a second standard arrives.

## File formats

- The native format is S-expressions; see `docs/file-format.md`. `.rjm` is a module,
  `.rjl` a layout and `.rjv` a venue.
- Preserve entries the program does not recognize on load and save.
- XTrackCAD `.xtc` and `.xti` are import and export only.
  - Details are in `docs/xtrkcad-format.md`.
  - Each imported item keeps its exact lines in `xtc-source`, so unedited items
    export unchanged. Any edit must remove that entry.
  - Keep stored geometry for anything not edited; recompute only edited curves.
- `.xti` has no endplates or module details. Import guesses sections, joints and
  endplates from the drawn outline and marks endplates `(proposed #t)`; the user
  confirms them.
- Never use `string->number` for decimals in file data: it misreads about 2% of
  17-digit values. Use `decimal->number`.

## Roadmap

1. Core model and native format, with save and load tests. (Done)
2. Complete `.xtc` and `.xti` import. (Done, back to XTrackCAD 2.x files,
   `VERSION 7`. All 46 of XTrackCAD's examples import and go back byte for
   byte. `make corpus` also writes each afresh, as the other kind of file
   and turned in a layout, and reads it back.)
3. Module editor. Done so far: new modules, the outline sketcher, construction
   lines, arcs, snapping, endplates, flex track, sections found from edge loops,
   and track as sketch geometry (straights, arcs and Cornu curves, joined by
   tangent constraints, with endplates standing on sketch points), and hand-laid
   turnouts and crossings found from the track, with frog numbers and crossing
   angles shown as driven values, and scale track when zoomed in. Still to do:
   - Static objects. Done so far: Railjoiner's own parts files (`.rjp`, one
     collection each), read from the settings folder's `library` folder and
     those the settings name, listed before XTrackCAD's; XTrackCAD's installed parameter files read
     as a library in the module's scale (the settings file names others);
     the Library tool (O) searches it and places a piece, turned with R,
     its ends snapping to track ends; a placed object is a rigid body in the
     sketch, joined to track as a straight's end is, mirrored as a turnout
     item, exported as a `TURNOUT`. Structures (buildings and other
     drawings without track) are placed the same way, mirrored as drawings,
     exported as XTrackCAD `STRUCTURE` records; placed `STRUCTURE` records
     import as drawings naming their part, shown in layouts as these are.
     The Library panel is a tree, library, collection, group and piece,
     folded until opened or searched, and can show track or structures
     alone; more libraries, the user's own designs among them, are to join
     XTrackCAD's there. An object is dragged by its body, with any
     other objects selected, and track joined to it follows; M moves them
     with the pointer until a click, Esc putting them back, as in a layout,
     and R turns them meanwhile about the pointer (Shift the other way, Alt
     by 1 degree), in a drag too.
     Either way a free end brought near a track end snaps there, the
     objects turning as one about it, and is joined on the drop, as when
     placing; other ends then meeting track in line join too. The part
     editor makes parts from track drawn as a module's is (see "The part
     editor is the module editor"). Structures are drawn there, and on
     modules alike (see "Drawings"). A part without a sketch opens
     with its track as sketch track, editable; any other shapes such a part
     brings are kept as they are. Library and imported shapes keep their colours, drawn a little see-through so
     track under a roof still shows.
4. Layout assembly (see "Layouts"), in this order:
   1. The layout file and a module library: load files or a folder; show,
      select, move and rotate modules; endplate snapping and group moves.
      (Done.)
   2. Venue drawing: free drawn, in feet and inches or metres, obstructions as
      loops within a loop, text; a layout keeps a copy of its venue and draws
      it under the modules. (Done.)
   3. The data block, and printing to PDF on one sheet. (Done.)
   4. Checks and figures: open endplates, track-count mismatches, overlaps,
      aisle widths and pinch points, MSS spacing, totals, inventory,
      mainline length and modules needing their own power. Narrow aisles
      are measured on the printed sheet. (Done.)
   5. Separable joints, marked in the module editor. (Done: marked, kept
      through edits and drawn double; the standards checks leave them alone,
      by the user's choice, as such joints are knowingly loose. In a layout a
      separable module is placed as pieces that arrive joined, can be pulled
      apart, turned or left out, and count as one module. A piece left out
      is listed under Modules with Bring back, which places it again joined
      to a piece of its module it meets, as it arrived, and selects it.
      A layout made before a module's joints were marked keeps it whole;
      the user expects few such layouts and none new, so it is left so.)
   6. Layout export to XTrackCAD. (Done: each module on a module layer,
      track linked across joints, outlines, names and the venue. Read back,
      every joint returns, its endplates guessed afresh; a separable
      module's pieces come back as one module, its joints no longer
      separable. XTrackCAD's format has no such joints, and carrying
      them through in a note is more work than the round trip is worth:
      left so by the user's choice.)
5. XTrackCAD export, verified by opening the results in XTrackCAD. (Done:
   a module exports as .xtc or .xti, an unedited import byte for byte; checked
   in XTrackCAD 5.3 on a virtual display, and judged finished by the user. An imported item whose only change
   is a link keeps its lines, so deleting a turnout's neighbour changes one
   line of the turnout. Any other edit rewrites an item from the model.)
6. Per-section build output: DXF for CNC. (Done; MITCAD reads both kinds,
   so splines are the default and R12 the other choice.) Full-size PDF
   drawings are on hold, in the list below.

Later, not yet ordered:

- Module standards other than Free-moN (see the note on adapter modules
  and per-endplate standards).
- Scales other than N.
- Elevations: track height and grades (under way, see "Elevations").
- Full-size PDF build drawings of each section, on several sheets to join
  (on hold by the user's choice; modules only).

Someday, but probably never (the user's choice: not needed often enough):

- Parts placed within parts, in the part editor.

## Test data

- `../free-mon/`: the user's 57 module and layout files.
- `../Misfits/2026 Altoona Module template.xtc`: a friend's show plan, written on
  Windows, with modules separated only by drawn lines and labels. Treat it as
  read-only. It is too large for per-file PDF export.
- `altoona/` (git-ignored): the 91 modules taken from that file once, the seed
  of the user's module library, with `altoona.rjl` placing them all, the
  scripts that took them in `extraction/`, and made-up venues in `venues/`.

## Prototype

`prototypes/webview-spike/` is a proof of concept, not the start of the product.
See its README for build steps; rebuilding needs `libwebkitgtk-6.0-dev`.

    prototypes/webview-spike/spike --check ../free-mon

`prototypes/*.py` are one-off probes. `third_party/webview` is the vendored MIT
library, pinned at 0.12.0.

`upstream/` is a local, git-ignored copy of the XTrackCAD 5.3.1GA source, for
reference only. Never commit it, and do not build it without asking.
