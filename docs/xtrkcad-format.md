# XTrackCAD file format notes

Learned from XTrackCAD 5.3.1 files and from reading how it writes them. This covers
VERSION 12 files, which is all the test files use. XTrackCAD is GPL; these notes
describe a file format and contain none of its code.

## File kinds

| Extension | What it is |
|---|---|
| `.xtc` | Whole design: header, layers, every object |
| `.xti` | Export of selected objects: no title, scale or layers. Moved so the selection's lower-left corner is at 0,0, renumbered from 1, and links to unselected objects become open ends |
| `.xtce` | Zip archive, used for embedded images. Not supported |

**Import Module** copies an `.xti` into a new layer and sets that layer's module
flag. The file name survives only in the layer's name, as `Module - name.xti`.

## General

Lines are `\n` or `\r\n`, depending on the platform that wrote the file. Decimals
are written `%0.6f`. Strings are double-quoted with quotes doubled (`""`). Text in
`Z` records also escapes `\n`, `\t` and `\\`. Turnout titles are
`manufacturer<tab>description<tab>part number`.

Angles are compass degrees: 0 is +y, 90 is +x, clockwise. Angles stored at track
ends point out of the track. Layer index, scale and bit flags appear in each object.

Files from before XTrackCAD 5 (`VERSION 10 3.0.0` and the like) differ a
little: records close with an indented `END` rather than `END$SEGS`, the file
with a bare `END` rather than `END$TRACKS`, and ends are `T id x y angle` and
`E x y angle`. An end with a height or station set has more after its angle: an
option word (its low 3 bits 1 for a height, 5 for a station), its label's two
offsets, then the height; before version 7 the height comes before the offsets.
A `VERSION` of 12 or more refuses a bare `END` closing a record, so what is
written from an old file under a new header closes with `END$SEGS`. Many are Latin-1 (a `°` in a title).
Import reads all of these; a Latin-1 file is recoded and marked
`(xtc-encoding latin-1)`, and goes back to XTrackCAD in Latin-1. An imported
file with no benchwork drawn is exported back without an outline added.

Other differences in old files:

- **Before version 9** (`VERSION 7`, XTrackCAD 2.x), headers lack fields
  later ones have. Counting the tag as field 0: `TURNOUT`, `STRUCTURE`,
  `CURVE` and `TURNTABLE` have no elevation at 10; `DRAW` no line type at 3
  nor elevation at 8; `TABLEEDGE` no elevations at 8 and 11; `TEXT` no angle
  at 8; `JOINT` no elevation at 17. Import puts them in before reading, and
  export takes them out of what it writes into such a file.
- Segments without a digit (`L`, `A`, `Q`, `B`, `M`, `G`, `Y`, `F`) are older
  forms with no elevations. A width with no decimal point is in dots, 96 to
  the inch.
- **Before version 12**, a `NOTE` (`NOTE MAIN` among them) has its text on
  unindented lines of its own up to a line that is only `END`, and so does a
  `CAR` whose options (the field after its title) have bit 8 set; the car's
  end lines and closing `\tEND` follow. Version 12 puts the text on the
  header line instead.
- `TABLEEDGE idx layer 0 0 0 x0 y0 x1 y1` is a table edge as a record of one
  line (from version 9 each corner is `x y elev`), and `TEXT idx layer colour 0 0 x y [angle] "text" size` a label (the
  angle from version 9). Both import as drawings.
- `JOINT idx layer options 0 0 scale vis l0 l1 R L flip negate Scurve x y elev
  angle` is a spiral easement, still written by XTrackCAD 5 when its easements
  are set to spirals. It stores only these parameters and its two end lines,
  no shape. Import makes it a `cornu` item, shaped as the Cornu curve between
  its ends with the curvature of a curve joined at either; the record goes
  back unchanged.

Records import does not understand are kept whole, each marked `other` in
`xtc-order` where it stood, so an unedited file goes back in its order.

## Header lines

`VERSION`, `TITLE1`, `TITLE2`, `MAPSCALE`, `ROOMSIZE w x h`, `SCALE`, and `LAYERS`:

    LAYERS index visible frozen onMap rgb module useColor colorFlags buttonOff "name" ...

The file ends with `END$TRACKS`.

## Objects

Most objects are a header line, then indented lines, closed by `END$SEGS`.
`SIGNAL` closes with `END$SIGNAL` instead.

| Record | Header fields after index, layer, options, 0, 0, scale, bits |
|---|---|
| `STRAIGHT` | description offset x y (absent in older saves) |
| `CURVE` | cx cy 0 radius helixTurns descX descY |
| `CORNU` | x y angle radius cx cy for each end |
| `TURNOUT` | x y 0 angle "title"; fields 3 to 5 are options, path, line type |
| `STRUCTURE` | as `TURNOUT`: a placed building or other drawing from the library, with `D` and shapes but no ends or paths |
| `TURNTABLE` | cx cy 0 radius currentEnd |
| `BEZIER`, `BZRLIN` | fields 4 and 5 are colour and width; then 4 x y pairs, line type, descX descY |

`DRAW index layer lineType 0 0 x y 0 angle` and
`SIGNAL index layer scale visible x y angle heads "name"` differ.

Turnout and `DRAW` geometry is in local coordinates: rotate clockwise by the
angle, then add the origin. `CURVE` stores no sweep: it runs clockwise from the
first end to the second, so their order matters. Swapped, XTrackCAD draws the
rest of the circle.

## Indented lines

| Tag | Meaning |
|---|---|
| `T4 id x y angle ...` | End connected to track `id` |
| `E4 x y angle ...` | Open end |
| `D x y` | Description offset |
| `P "name" n ...` | Path: segment numbers, negative when reversed, 0 between legs |
| `S color width x0 y0 x1 y1` | Straight track segment |
| `C color width r cx cy a0 sweep` | Curved track segment; radius may be negative |
| `W3 color width` + 8 numbers | Bezier track segment, with cached arcs in `SUBSEGS` ... `SUBSEND` |
| `Q3`, `L3`, `B3`, `M3` | Table edge, line, benchwork, dimension: `color width x0 y0 0 x1 y1 0 ...` |
| `A3 color width r cx cy 0 a0 sweep` | Arc line |
| `H3` | Bezier line, same layout as `W3` |
| `G3 color width r cx cy 0` | Filled circle |
| `Y4`, `F4 color width count type` | Polygon and filled polygon, with `count` lines of `x y pointType`; type 2 is an open polyline |
| `Z color x y angle boxed size "text"` | Text, from the start of its baseline, turned clockwise by angle |
| `ASPECT "name" "script"` | Signal aspect |

After `angle`, a `T4` or `E4` end holds, in order: an option word (the low
byte the elevation's kind and a visible bit, 8; above it the gap type), two
offsets for where its label is drawn, the height or a quoted station name,
the height again when set, then visibility, the kind and the gap type on
their own, and last an elevation of the whole track, not of the end, which
XTrackCAD does not read back. The kinds are 0 none, 1 set, 2 computed, 3 by
grade, 4 ignored and 5 a station. Only an end of kind 1 has a height in the
file: XTrackCAD works out the rest when it loads, along the track between
heights set. Import does the same, and export writes every end of a track
with heights as a height set, so XTrackCAD keeps them as they are.

## In practice

- Outlines are usually `Q3` table edges, often not quite closed: gaps of 0.1 to 0.3 in
  are common, and many are left open at the module ends where the track crosses.
- Benchwork is also drawn with `L3` plain lines, `A3` arcs and `Y4` rectangles,
  often mixed within one module and in different colours. Lines and polygons are
  just as often buildings, signal boxes, roads and scenery, which cut real
  benchwork into pieces. The importer tries each reading (with or without lines,
  with or without polygons) and keeps the one with the most track over
  benchwork, the simpler one unless another covers clearly more. Faces inside a
  larger face are taken as buildings, and faces under 24 sq in as slivers: the
  tick marks Kato sectional track draws across its ends make them.
- Lines drawn across benchwork to divide it may stop short of the far edge or
  run past it by more than those gaps: one module's misses its arcs by
  0.36 in. After loose ends are paired across openings, an end still loose is
  carried along its own line, up to 0.5 in, to where it crosses another line
  at 30 degrees or more.
- A loop module's middle is often closed off by the drawing but is no
  benchwork. A face with no track on it, every side of which another face
  shares, is taken as such a hole.
- Small drawings sit on the benchwork lines too: Mt Utley, in a show plan,
  has a bridge drawn across the joint over its loop, a thin box with a zigzag
  inside, crossing the joint line without meeting it. Lines joined end to end,
  under a foot across in all, that cross another line are such a drawing and
  not benchwork. Left in, the crossing lines made face tracing loop forever.
- A whole module may be saved as one `TURNOUT`, its title naming the builder
  and module ("A. Builder", "Mill Creek"), with the outline as drawn
  segments and its endplates as the turnout's ends. Taken alone, such an item
  imports as the module.
- `ludlow.xtc` has a `Y4` whose four corners are one point, and no outline.
- Hand-drawn track often stops an inch or so short of the edge, or runs a little
  past it. Track crossing an edge at a shallow angle, or along it, is a spur or
  scenery, not a connection; real endplate tracks cross near square.
- Some loops are drawn as overlapping sections; an end near another section's
  edge is inside the module.
- With no outline at all, the open ends that reach furthest in the direction
  they point are the connections; spurs and yard tracks stop short.
- Modules in shared show plans may be separated only by drawn lines and text, on a
  single layer. In `2026 Altoona Module template.xtc` pieces that touch are one
  module; owners are labelled in large text inside a drawn box around their
  modules, or as "Name (ST)" near the module; "MSS X" and "MSS S" mark
  crossover and cascade modules. Splitting such a file into modules is done by
  a one-off script (`altoona/extraction/`), not yet by the importer.

## Parameter files

XTrackCAD's parameter files (`.xtp`) hold its library of track pieces and
structures, as records like those of an `.xtc` with no place: `TURNOUT scale
"title"`, then `P` paths, `E x y angle` ends in the piece's own coordinates,
and the usual segments, closed by `END$SEGS`. `CONTENTS` names the file's
contents and `SUBCONTENTS` groups what follows. `src/library.scm` reads the
`TURNOUT` records of the module's scale, sectional straights and curves being
turnouts there too, and the `STRUCTURE` records: buildings and other drawings,
with no ends, and the same header. Many still draw with older tags, without
the z fields: `L color width x0 y0 x1 y1`, `A color width r cx cy a0 sweep`,
`G color width r cx cy` and polygons `F`, `F3` and `Y3 color width count`,
`F`'s points without a type. A few have typos, such as `0..000000`; such a line
is passed over and the rest of the structure kept. The first field of each
shape, its colour, is an RGB number (14737632 is #e0e0e0), and is kept with
the shapes, imported or from the library. Debian lists the files under XTrackCAD's GPL-2+, so they
are read from the person's install (`/usr/share/xtrkcad/params`, or the folders
the settings file names: see docs/file-format.md, "Settings") and never bundled.

## Export

A module is exported as an `.xtc`, or as an `.xti` for XTrackCAD's Import
Module (`src/xtc-out.scm`):

- An unedited imported module is written back as the file it came from, byte
  for byte: its header, each item's own lines under its own index in the
  file's order (kept on import as `xtc-order`), unrecognized records and line
  endings. `make corpus` checks this for every module file in `../free-mon`.
- Items that were edited or made in Railjoiner are written from the model, as
  for a layout (below). An imported item whose only change is a link, as when
  a neighbour is deleted or flex track joins it, keeps its lines (the editor
  keeps `xtc-source` for that), and only the end line whose link changed is
  rewritten. A renamed module gets the new name as `TITLE1`.
- A module drawn in Railjoiner, which has a sketch, gets its sections'
  outlines as `Q3` table edges, and any imported `Q3` and `B3` lines are left
  out. A module without one keeps the outline its drawings make.
- An `.xti` has no title, scale or layers, and is moved so that its lower-left
  corner is at 0,0, unless it is within an inch of it already: XTrackCAD's own
  leave room for line widths. An `.xtc` imported as one stays where it was,
  since XTrackCAD keeps things outside its room; any other is moved clear of
  negative coordinates and given a fresh header.

A layout is exported as an `.xtc`, as XTrackCAD 5.2 writes VERSION 12:

- Each module, or each module placed in pieces, gets a layer of its own with
  the module flag set, as Import Module makes them, named for its instance. A
  venue gets layer 0, `Venue - name`, without the flag.
- Everything is moved so that the layout's lower-left corner is at 0,0
  (12 in clear of it without a venue), and `ROOMSIZE` is set to fit.
- Straights, curves, Cornu and Bezier curves are written from the model:
  XTrackCAD rebuilds their segments from the header and ends when it reads
  them (Cornu from each end's position, angle, radius and centre), and so does
  import where a file has none. An imported
  item keeps its options and visibility fields, and its ends their elevation
  fields; an end made afresh on track with heights has its height set.
- Turnouts, drawings and signals hold their shapes in their own coordinates,
  so an imported one is written from its source lines with only its index,
  layer, origin and angle changed, and its ends written afresh.
- A piece placed from the library is written from the model in its own
  scale: track as a `TURNOUT`, a structure as a `STRUCTURE`, with its title,
  so that XTrackCAD knows the part. A placed `STRUCTURE` is imported as a
  `drawing` item with its `title`, `scale`, `origin` and `angle`, and written
  back from its own lines as other imported items are.
- Ends are linked within a module by `to`, and across modules where two open
  ends meet within 0.02 in, facing each other within 1 degree.
- Each section's outline is drawn as `Q3` table edges, so an imported
  module's own `Q3` and `B3` lines are left out. The module's name, and its
  owner beneath, are a `Z` text along its largest section.
- Venue walls are `L3` lines, a boundary dashed (line type 1); its labels are
  text. `Z` sizes are in points, 72 to the inch at full size.
- Each `DRAW` holds one shape, as XTrackCAD's own do. It reads one holding
  several, but when the origin is 0,0 it moves and turns only the first,
  leaving the rest where they were.

XTrackCAD 5.3 opens the result with no complaint. To look at an export without
a window on the screen, run it under `xvfb-run` with `HOME` set to a scratch
folder, so that its settings are left alone.
