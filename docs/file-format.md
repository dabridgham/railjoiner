# Railjoiner file format

Railjoiner files are S-expressions: readable, easy to compare in version control,
and safe to edit by hand. There are three kinds of document:

| Extension | Top level | Holds |
|---|---|---|
| `.rjm` | `(module ...)` | One module |
| `.rjl` | `(layout ...)` | A layout, with a copy of each module it uses and of its venue |
| `.rjv` | `(venue ...)` | The space a layout goes in |

Besides these, a parts file (`.rjp`, `(parts ...)`) holds objects for the
library, and the person's `settings` file says where to find them; both are
described at the end.

`tests/data/sample.rjm`, `sample.rjl` and `sample.rjv` are complete examples,
and the tests require them to load and save byte for byte.

## Syntax

Only plain data is allowed: lists, double-quoted strings, symbols, integers,
decimals and `#t`/`#f`. Files are UTF-8. Strings support the escapes `\\`, `\"`,
`\n`, `\t` and `\r`, and other control characters, as an imported file may
hold, are written as R7RS does, `\x8;` for a backspace. Anything else,
including ratios, vectors and Scheme reader
syntax, is an error reported with its line number.

`;` starts a comment. Comments are accepted but are **not preserved on saving**.
To keep a remark, use an entry such as `(note "...")`, as any unknown entry is
preserved. Saved files use LF line endings; CRLF is accepted on reading.

## Units and angles

Distances are inches, stated by `(units inch)`. Angles are compass degrees: 0 is
+y, 90 is +x, and they increase clockwise. The angle at the end of a track or at
an endplate points outward. These match XTrackCAD to keep import simple.

## Compatibility rules

- `format-version` is required at the top of every document, and on each module
  embedded in a layout.
- **Unknown entries are preserved** wherever they appear, in position, through
  load and save. Known entries may also carry extra values, which are kept and
  not checked. New optional features therefore need no version change.
- `format-version` goes up only for changes older programs could not read
  correctly. A program refuses a file newer than it understands, rather than
  risk misreading it. Older versions will be migrated on loading.
- A document that fails validation is not loaded, and is never saved.

A document written when the window crashed for good, into the settings
folder's `recovered`, has one entry more, `(recovered-from "path")`: the file
it was open as. Opened from that folder it is not yet saved, Save offers that
path, and the entry goes.

## Module

```scheme
(module
  (format-version 1)
  (id "4f1c0e5a9b7d4c3e8a6f2d1b0c9e7a55")   ; never changes for this module
  (name "Sample junction")
  (owner "Example Owner")                   ; optional
  (revision 3)                              ; rises when the module changes
  (units inch)
  (standard free-mon)
  (mss crossover)                           ; optional: crossover or cascade
  (needs-power #t)                          ; optional: needs an outlet of its own
  (bridge-depth 0.375)                      ; optional: railhead to underside of a bridge, inches; 0.25 if absent
  (section ...)                             ; one or more
  (joint ...)                               ; between sections
  (endplate ...))
```

- `sketch`: the benchwork shape, as points and constraints (see below).
- `section`: one physical piece of benchwork. It has a `name`, an optional
  `corners` list of sketch point ids, an optional `outline` of `(x y)` points, and
  track items. `outline` holds the solved coordinates of `corners`, so that a file
  can be read without running the solver. Coordinates are those of the
  module as a whole, so sections do not need their own placement. `(open #t)`
  marks a section whose edges no longer close a loop (see below). Each
  `(hole (corners ...) (outline ...))` is a hole in it, given as its outline
  is (see "Sections from edges"). `(sides (line 3) (arc 1) ...)` says which
  line or arc runs from each corner to the next, in order; it is written, for
  a section or a hole, only where two join the same corners, as when a curved
  bay is added to a straight side, so that the corners alone could mean either.
- `joint`: `(sections "main" "east")`, plus an optional `line` where they meet,
  following any arc,
  and `corners` naming the sketch points along it, end to end. `(separable #t)`
  marks a joint where, in a layout, the module may be pulled apart. It stays
  with the joint while it joins the same two sections, as joints are found
  again from the edges.
- `endplate`: where the module connects to others. It has a `name`, the `section`
  it is on, `pos` and `angle`.

Track ids are unique across the whole module. Track items are `straight`,
`curve`, `cornu` and `turnout`, with these required entries:

| Item | Entries |
|---|---|
| `straight` | `id`, 2 `end` |
| `curve` | `id`, `center`, `radius`, 2 `end` |
| `cornu` | `id`, 2 `end` |
| `turnout` | `id`, `title`, `origin`, `angle`, 1 or more `end` |
| `bezier` | `id`, `control` (4 points), 2 `end` |
| `turntable` | `id`, `center`, `radius`, any number of `end` |

An `end` has `pos` and `angle`, plus optional `to` (the id of the connected
track), `elevation`, `radius` and `center`. `elevation` is the railhead's
height there in inches above the standard's (Free-moN's 50 in), so it is
absent on flat track; `(elevation 1.5 set)` marks a height set in XTrackCAD,
as against one worked out from those. Sections can also hold `drawing` and
`signal` items; a `drawing` with a `title` (and `scale`) is a structure placed
from a library, such as a building. Items may have a `geometry` list of the shapes they draw, in the
item's own coordinates where it has an `origin` and `angle`:

| Shape | Values |
|---|---|
| `track-line`, `line`, `table-edge`, `benchwork`, `dimension` | x0 y0 x1 y1 |
| `track-arc`, `arc` | radius, cx cy, start angle, sweep |
| `track-bezier`, `bezier` | 4 x y pairs |
| `track-polyline` | list of `(x y)` points; written when a Cornu curve is edited |
| `disc` | radius, cx cy |
| `polygon`, `filled-polygon` | list of `(x y)` points |
| `text` | x y, angle, size, string |

A shape may end with `(colour "#rrggbb")`. Shapes imported from XTrackCAD or
read from its library keep their colours this way: fills always, so that black is known to be black, other
drawing only when not black, and track never. A fill with no colour is drawn
and exported light grey.

Imported items carry `xtc-source` with their original lines, and imported
documents carry `xtc-header`, `xtc-line-ending`, `xtc-encoding` (`utf-8` or
`latin-1`), `xtc-order` (the indexes of
the records in file order, with `other` where a record not understood stood) and any unrecognized `xtc-other` records. Anything that edits an item must remove its `xtc-source`. See
`docs/xtrkcad-format.md`.

An endplate may list the `track` ids passing through it. `(proposed #t)` marks one
guessed during import and not yet confirmed by a person. `(point 9)` stands the
endplate on sketch point 9: its `pos`, `angle` and `track` are then rewritten from
the sketch, with the angle taken from the track ending there. A new endplate's
point is held on its edge by `on-line`, at an `offset` of zero from the edge's
middle, and its 4 in lead is track held square to the edge; all are plain
constraints, so deleting them frees it. An endplate with several tracks stands on
a point for each, as `(point 9 14)`; its `pos` is midway between them and its
`angle` comes from the first. Each added track's point is held on the edge, a
`spacing` of 1.125 in from its neighbour, with its own square 4 in lead, and the one `offset` spans
the outermost two, so the group keeps its place as tracks are added. A point
whose track is gone leaves the endplate, and the sketch too unless something
else stands on it; the `offset` moves to the outermost tracks left, keeping its
value, and a spacing that ran through it is joined up. Endplates
made earlier are held by `midpoint` instead; adding a track turns that into
`on-line` and an `offset` of zero.

## Sketch

```scheme
(sketch
  (point 1 0.0 0.0)
  (point 2 48.0 0.0)
  (line 1 1 2)
  (arc 1 5 3 4)
  (constraint 1 fixed 1 0.0 0.0)
  (constraint 2 horizontal 1 2)
  (constraint 6 length 1 2 48.0))
```

A `point` is `id x y`. A `constraint` is `id kind`, then point ids, then any value.
A dimension marked `driven` after its value only measures, as
`(constraint 9 length 4 7 47.562 driven)`: it holds nothing, and its value is
the size the sketch had when written, for readers that do not solve.
An edge is named by its two point ids, and shared corners are one point.
Ends of track, edges or drawings that meet share a point: a `coincident`
constraint between two such ends is read as meeting, and the editor makes
them one point when it opens the file.

A `line` is `id a b`: a construction line between two points. Constraints and
snapping use it like an edge, but it is never benchwork, so it plays no part in
sections or build output. A line or arc marked `edge` after its points is
benchwork instead, as `(line 4 7 8 edge)`; one marked `track` is track (below).

### Drawings

A line or arc marked `drawing` is a picture rather than anything built or run
on: a building's walls, a platform, a road. It may carry its colour, as
`(line 9 12 13 drawing (colour "#804020"))`; without one it is `#404040`;
and its width in inches, as `(width 0.0625)`; without one it is the finest
line. Widths are drawn to scale, and other kinds are always drawn fine.

A `circle` is `id centre point`, then marks as a line's: a circle about the
centre through the point, as `(circle 2 20 21 drawing (colour "#336699"))`.
It is construction or drawing, never track or an edge.
Dimensions and constraints hold drawing lines as they do any others. A venue
has none.

An area closed off by drawing lines and arcs can be filled:

```scheme
(fill 1 (corners 12 13 14 15) (colour "#a0a0a0"))
```

`corners` are the points round its edge, in order, so the fill follows them as
the sketch changes. A circle's fill names the circle instead, as
`(fill 2 (circle 2) (colour "#99bbdd"))`, and goes with it.

Where the corners alone could mean two areas, the fill also lists its
`sides`, each from its corner to the next: `(line id)`, `(arc id)`, or
`(circle id)` anticlockwise round a circle, `(circle id cw)` the other way.
A chord across a circle closes off two areas with the same two corners:

```scheme
(fill 1 (corners 8 7) (sides (circle 1) (line 5)) (colour "#cc3333"))
(fill 2 (corners 7 8) (sides (circle 1) (line 5)) (colour "#99bbdd"))
```

Sides are written when a side runs along a circle, or two lines or arcs
join the same corners; otherwise only the corners are. Drawing lines can be added inside it freely; a fill whose
corners no longer close off an area by drawing lines stays, unshown, and is
noted in the checks until the area is closed again.

A module or part may hold `label` entries as a venue does (see "Venue"), text
in inches placed in the drawing: `(label (text "Freight house") (pos 13.0
6.0) (size 1.0))`. In any of them a label may also carry `(angle a)`, turned
anticlockwise by a degrees about `pos`, and `(colour "#rrggbb")`.

The drawings, fills and labels of each section are mirrored, for readers that
do not read the sketch, as one `drawing` item marked `(sketch drawing)`, in the
module's coordinates: fills as `filled-polygon` with their colour first, then
`line` and `arc` shapes in their colours and widths, circles as arcs of 360
degrees, then labels as `text`, which, as XTrackCAD's, starts at the
beginning of its baseline, is sized in points and is turned clockwise. A
circle's fill is a `disc`. Shapes may end with `(colour c)` and `(width w)`
in either order. Each goes in
the section its place lies in (a line's middle, an arc's starting end, a
fill's first corner, a label's `pos`), or the first section when outside
them all. The item is
rewritten after each edit; do not edit it. Layouts and printing show it as they
show structures placed from a library, and DXF puts drawing lines and arcs on
their own layer, `DRAWING`, and labels on `LABELS`.

### Sections from edges

A sketch holding `(edges-make-sections #t)` takes its sections from its edges:
every area that `edge` lines and arcs close off is a section. A section's
`corners`, `outline` and the module's joints are then a record of what was found,
rewritten after each edit, so a reader need not find the areas itself. Edges meet
only at shared points: an edge ending partway along another splits that one
there. A joint runs along all the edges two sections share.

Areas keep the names of the sections they share the most edges with, so a section
keeps its name, track and endplates as it is reshaped. Drawing an edge across a
section splits it, the new area taking a new name and whatever lies in it; taking
that edge away merges them under the first one's name. A section whose loop is
broken stays, with `(open #t)`, until it closes again. Edges that close nothing
off, and edges crossing with no point where they meet, are noted in the checks.

A loop of edges inside a module's section, touching none of its edges, is a
hole in it: the section holds a `hole` entry with the loop's corners and
outline, and anything asking where the section is (which section a piece of
track or a label lies in, its DXF outline) leaves the hole out. An area in
the hole holding track is a section of its own, set into the hole, joined to
the section round it all the way round (a joint whose `corners` end where
they start); an area in it holding no track is the hole itself and no
section. In a venue such an area stays an area, an obstruction.

A module without the entry, as older files and imports are, keeps the sections it
lists. Its outlines become `edge` lines, and the entry is added, on its first
edit.

An `arc` is `id center a b`, running anticlockwise around the center from a to b.
Its ends stay equally far from the center without any constraint saying so. An
arc marked `edge` between two neighbouring corners of a section is that
section's edge; `outline` still lists corners only, so a reader needing the true
shape must also read the arcs. In a sketch without `edges-make-sections`, any arc
between neighbouring corners is the edge, whatever its mark.

### Track in the sketch

A line or arc with the symbol `track` after its points is track rather than
construction: `(line 4 7 8 track)`, `(arc 2 9 7 10 track)`. A `cornu` is
`id a b`, an easement between two points; it is always track, and takes its
heading and curvature at each end from the one straight or curved track ending
at the same point. Where it meets only another `cornu` with a lower `id`, it
carries on from that one's end, heading and curvature; the older one is shaped
first and treats that end as free. A free end takes the mirror of the other
end's heading about the chord, as flex track does, unless the entry gives it
one: `(cornu 3 12 13 (free-a 80.0 28.0) (free-b 270.0 0.0))`, a compass
heading into the curve and a radius there, positive curving left and 0
straight. Imported Bezier and Cornu curves brought into the sketch keep their
ends' shape this way.

Imported track is brought into the sketch only on the user's command. Its
straights become track lines, curves arcs, Bezier and Cornu curves `cornu`
entries, and a turnout the lines, arcs and easements of its shape, sharing
points so that it is found as a hand-laid turnout. Ends within 0.002 in are
one point, pieces meeting there in line are held so, and an endplate stands
on the points its tracks ended at. The items go, `xtc-source` with them.

Pieces that share a point are joined there. Joins are held by ordinary
constraints (`parallel` between straights, `tangent` and `tangent-arcs` with
arcs), which the editor adds when track is drawn on from a track end.

Each piece is mirrored by a track item in the section its middle lies in:
`straight` for a line, `curve` for an arc and `cornu` for a Cornu curve, with
`(sketch line 4)`, `(sketch arc 2)` or `(sketch cornu 1)` naming its source. The
editor rewrites these items whenever the sketch changes, as it does `outline`:
end positions, angles and `to` links, a curve's `center` and `radius`, a Cornu
curve's end radii and `geometry`, which section holds the item, and its ends'
`elevation` (below). Other entries on the item or its ends are kept. A reader that does not
solve sketches can read track from the items alone.

A piece that crosses a joint between sections is cut there, since each section
is built separately: it becomes one item per section, joined by `to` at the
joint. The first part keeps `(sketch line 4)`; the rest add a part number,
`(sketch line 4 1)` and so on. The sketch keeps the piece whole, so the cut
follows the joint when either moves, and merging the sections rejoins it. At a
cut in a Cornu curve, the end radius is estimated from the curve's shape.

`to` is written only where exactly two pieces meet. Three or more ends meeting
tangentially at one point are a hand-laid turnout, with its points there; its
ends carry no `to`. Track started or ended partway along a track straight or
curve splits it at that point (the two halves held in line by `parallel`, or sharing the
centre for a curve) so that this is how a turnout is drawn. A `cornu` is never
split this way: turnouts are built from straights and curves. Turnouts and
crossings are not stored: the editor finds them from the track each time, with
the frog where two routes' centerlines are one gauge apart. Export will need to
do the same.

| Kind | Points | Value |
|---|---|---|
| `fixed` | p | x y |
| `coincident` | p q | |
| `on-line` | p, line a b | |
| `midpoint` | p, line a b | |
| `horizontal`, `vertical` | a b | |
| `parallel`, `perpendicular`, `equal` | a b, c d | |
| `length` | a b | inches |
| `distance` | p, line a b | inches, positive to the left of a to b |
| `angle` | a b, c d | degrees, clockwise from the first edge to the second |
| `radius` | center, a | inches |
| `on-arc` | p, center, a | |
| `tangent` | center, shared point, line a b | |
| `perpendicular-arc` | center, shared point, line a b | |
| `tangent-arcs` | center, shared point, other center | |
| `tangent-line` | center, a, line a b | |
| `tangent-circles` | center, a, other center, b | |
| `tangent-inside` | center, a, other center, b | |
| `offset` | p q, line a b | inches from the middle of a b to the middle of p q, along a to b |
| `spacing` | p q, line a b | inches from p to q, along a to b; signed, so the two keep their order |

`tangent`, `perpendicular-arc` and `tangent-arcs` join a line or arc at a
point they share. A circle has no ends, so `tangent-line` holds a circle or
arc, given by its center and a point on it, against a line anywhere along
it: the center's distance from the line is the radius. `tangent-circles`
holds two circles or arcs touching outside each other, the distance between
centers the sum of the radii; `tangent-inside`, one within the other, the
difference.

A `length` between two points both held `on-line` to the same line is read as
a `spacing` along it, with the sign of where they stand, and a Distance picked
between two such points is made one. A plain length is met as well with the
points either way round, so a drag could fold one track over its neighbour.

Unknown kinds and entries are preserved and ignored by the solver.

### Heights

Two more kinds hold heights rather than the plan, and the plan's solver
passes them by:

| Kind | Points | Value |
|---|---|---|
| `height` | p, a point of track | inches above the standard railhead height |
| `grade` | a b, the ends of one piece of track | percent, rising from a to b |

Either may be `driven`. Heights are solved over the track: the points pieces
meet at, with a placed object's ends meeting at its middle. An endplate's
points stand at 0 unless given a height, and a piece of 4.5 in or less
leading from one is held level unless it or its ends are given otherwise,
for the standard's 4 in of level track. Between what is set, track runs at
an even grade: the grade is kept as nearly the same as it can be where track
runs on through a point, so at points each route carries on the grade leading
in, and a dead end carries on as it came. Not through a point whose height is
set, an endplate's included: there the grade may change, so what lies beyond
never pulls the track behind it. A piece split in two, as when a turnout
leaves it partway along, gives a `grade` on it to both halves: two grades of
the same value, rising the same way. Track joined to no height at all
is flat. Heights set that cannot all hold are noted, not forced. The heights
found go into the items' ends as `elevation`, and driven heights and grades
take their values.

Imported track brought into the sketch keeps the heights XTrackCAD had set,
as `height` constraints at those points; the rest are worked out again.

### Objects

A static object placed from a library, such as a turnout or a piece of
sectional track, is an `object` in the sketch:

```scheme
(object 1 (points 5 6 7 8 9 10 11 12)
  (title "Peco-55" "Medium Right" "SL-E395F") (scale "N") (kind track)
  (library "XTrackCAD") (collection "Peco N Scale Code 55 Finescale Track")
  (group "Peco Code 55 - Turnouts") (from "N-PecoCode55Finescale.xtp")
  (end (pos 0.0 0.0) (angle 270.0)) (end (pos 5.393701 0.0) (angle 90.0)) ...
  (path "Normal" 1 2) (path "Reverse" 1 3)
  (geometry ...))
```

Everything after `points` is the object's own copy of what the library holds,
in its own coordinates, so a module stays complete when shared: where it
came from (a library holds collections, each of groups; `from` is the file),
whether it is `track` or a `structure`, such as a building, ends as
compass headings out of the object, paths as in XTrackCAD (`P` lines), and
shapes as for items. `points` names sketch points: the origin, a point 1 in
north of it in the object's coordinates, then for each end the end itself and
a handle 1 in back inside the object along its heading. The solver holds them
in that shape, by a `rigid` constraint it makes from the object itself and
which is never stored, so the object only moves and turns. Only the ends are
shown or picked; the origin and handles are hidden.

Each end and its handle are a short straight to the rest of the sketch, so
track drawn from an end is held to it as to a straight's end (`parallel`, or
`tangent` with an arc), and shares its point. An end dropped on a track end
takes that point. The object is mirrored by a `turnout` item holding
`(sketch object 1)`, with its `origin`, `angle`, ends and `to` links, paths and
geometry, which XTrackCAD export writes as a `TURNOUT`. A structure has no
ends, so its points are only the origin and the point north of it, and it is
mirrored by a `drawing` item instead, written as a `STRUCTURE`.

## Layout

```scheme
(layout
  (format-version 1)
  (name "Sample layout")
  (drawn-by "Pat Example")                                   ; optional
  (paper tabloid)                                            ; optional; letter if absent
  (print-crop #t)                                            ; optional; the whole room if absent
  (aisle 42.0)                                               ; optional; 36 if absent
  (venue ...)                                                ; optional, a copy
  (module ...)                                               ; embedded copies
  (place (instance "first") (module "a1") (revision 2) (pos 0.0 0.0) (angle 0.0))
  (connect (from "first" "B") (to "second" "A")))
```

Saving a module or venue to another file, its own still there, makes a new one,
with an `id` of its own, from revision 1. Where files share an `id` and
`revision` all the same but differ, as copies made outside Railjoiner may,
a layout gives the one added later a new `id` in its embedded copy.

A layout embeds one copy of each module revision it uses, and of its venue, so a
layout file is complete on its own when shared. The venue's coordinates are the
layout's. Several placements can use the same copy. `place` names
the module by `id` and `revision`, and stands it at `pos`, turned clockwise by
`angle` degrees: a point p of the module is at `pos` plus p turned by `angle`.
`instance` names the placement, by default the module's name, with a number
added for a second copy.

A module with separable joints is placed as its pieces, the sections held
together by joints that are not separable, one `place` each. Each such place
adds `(group "Oakfield Yard")`, the instance name of the module as a whole, and
`(sections "sweep-1")`, the sections it holds. All start at the module's own
`pos` and `angle`, so they arrive joined, and each can then be moved, turned
or removed alone. Placed, a piece has the module's endplates on its sections,
and one at each separable joint where it was cut, named for its own section
and the other, as `"sweep-1/west"`, a second joint between the same two being
`"sweep-1/west (2)"`; these connect as any endplate does. The
first piece's instance is the group's name, the rest add their sections'
names. Totals and the inventory count a group as one module.

`connect` joins endplates of two instances, with each endplate connected at most
once. The editor finds connections rather than storing what someone drew: two
endplates facing each other, with a track of each at the same spot, are
connected, and the `connect` entries are rewritten after every change as a
record of that. An endplate listing no track meets one facing it at the same
position.

`drawn-by`, `paper` and `print-crop` are for printing: the name in the data
block, the sheet the layout is printed on, one of `letter`, `legal`,
`tabloid`, `a4` and `a3`, and whether it shows just the modules, with an
aisle's width round them, rather than the whole room. The data block's date is not stored: it is the file's own date, or the
day of printing when there are changes not yet saved.

`aisle` is the narrowest aisle wanted, in inches: narrower ones are pointed out
in the checks and measured on the plan. Without it, 36 in (3 ft).

`hall`, a list of points, is an older way to give a layout a room. It is
accepted and kept, but nothing draws it; `venue` replaces it.

## Venue

```scheme
(venue
  (format-version 1)
  (id "b7fe73a35c8d6c301407aebf0681e039")
  (name "Sample hall")
  (revision 1)
  (units inch)
  (display-units metres)                 ; or feet; how sizes are shown
  (sketch ...)
  (section (name "Room") (corners 1 2 3 4) (outline ...))
  (section (name "Pillar") (corners 8 5 6 7) (outline ...))
  (label (text "Main entrance") (pos 180.0 12.0) (size 12.0)))
```

A venue is drawn as a module's outline is, with a sketch whose `edge` lines and
arcs are walls (see "Sections from edges"). Each area they close off is a
`section`: an area inside a larger one is an obstruction, such as a pillar or a
stage, and the rest are rooms. Construction lines mark anything else, such as
doors.

An edge marked `boundary` after `edge`, as `(line 4 7 8 edge boundary)`, is
the edge of the space allotted rather than a wall, as when a show is given
part of a larger hall. It still closes off a room, but people can walk past
it: aisles are not measured to it, and a module running past it is only
noted. Making the line another kind drops the mark. As with a module, `id` and `revision` say which venue a layout's copy
came from, and saving a change raises the revision.

Distances are inches, as everywhere; `display-units` only says whether sizes
are shown in feet and inches or in metres. A `label` is text placed for
orientation, centred on `pos`, with `size` the height of its letters in inches,
so that it scales with the drawing.

## Parts files

A parts file, `.rjp`, is one collection of objects for the library: track
pieces, turnouts, buildings. It holds the same `object` a module keeps once
one is placed (see "Objects"), less where it came from, which the file gives:

```scheme
(parts
  (format-version 1)
  (library "My own")                   ; optional; Railjoiner if absent
  (collection "Hand-laid turnouts, N") ; optional; the file's name if absent
  (scale "N")                          ; optional; for objects that give none
  (group (name "Turnouts")
    (object (title "My own" "#6 Right" "T-6R") (kind track)
      (end (pos 0.0 0.0) (angle 270.0)) ...
      (path "Normal" 1) (path "Reverse" 2 3)
      (geometry (track-line 0.0 0.0 6.0 0.0) ...)))
  (object ...))                        ; objects in no group
```

An object's `title` is its maker, name and part number, as many as it has.
`kind` is `track` or `structure`, by default `track` where it has ends. Track
needs at least one `end`; a structure needs `geometry`. Shapes are as for
items, in the object's own coordinates, and a `path` names the shapes it runs
along, counting from 1. Objects keep any other entries, and so do placed
copies. The library reads every `.rjp` file in the folders the settings give;
one that cannot be read is passed over and named in the Library panel.

### Parts drawn in the editor

A part is drawn with the module editor's sketch tools, one at a time, and
saved into a parts file, replacing the part it was opened as, or added beside
the others there. It keeps the sketch it was drawn from, so that it can be
opened and changed again:

```scheme
(object (title "Me" "#5 Right" "") (scale "N") (kind track)
  (end (pos 0.0 0.0) (angle 270.0)) ...
  (path "Normal" 1 2) (path "Reverse" 1 3)
  (geometry ...)
  (sketch (point 1 10.0 6.0) ... (line 1 1 2 track) ...)
  (sketch-origin 10.0 6.0 0.0)
  (sketch-shapes 7))
```

A part that is a bridge may say how deep it is, from its railhead to its
underside, in inches, as `(bridge-depth 0.6)`. Where a copy placed in a module
carries track over other track, the clearance under it is checked with this
in place of the module's `bridge-depth`. A part without it is no bridge, and
the module's figure is used. It goes with the part into the copies placed.

A part has no edges, sections or endplates: its sketch holds track,
construction and drawings (see "Drawings"), and it may hold labels. Its ends, routes and shapes are found from that track when
it is saved. An end is a place where every piece of track leaves the same way,
so nothing runs on from it; a route runs from one end to another, going
straight on wherever track meets. The straightest is `Normal`, and with two,
the other `Reverse`; with more, `Route 2` and on. The end most routes use, or
the leftmost of those, is put at the origin facing 270, as XTrackCAD's
turnouts are, and is the first `end`. A part without track ends is a
`structure`, its origin in the middle of what it holds. `sketch-origin` is
where the origin lies in the sketch, and the angle the sketch was turned by to
put it there: a point's place in the object is its place in the sketch, less
the origin, turned clockwise by that angle. `sketch-shapes` counts the shapes,
from the first, that the sketch makes: its track, then its drawings and labels.
Any after them came with the part from elsewhere and are kept as they are, so
opening the part does not bring its drawings back twice. Copies placed in
modules leave `sketch`, `sketch-origin`, `sketch-shapes` and the labels behind.

An object saved without a sketch, as those read from drawings are, opens with
its `track-line` and `track-arc` shapes made sketch track: ends within 0.01 in
share a point, a piece is split where another starts partway along it, and
pieces meeting in line are held so. Its other shapes are kept as they are.
Its routes are named afresh when it is saved.

## Settings

The person's settings folder (`~/.config/railjoiner` on Linux,
`RAILJOINER_CONFIG` if set) holds `recent`, the files opened last, and
`settings`, set from Settings in the window or by hand:

```scheme
(settings
  (name "Pat Smith")                        ; owner of new modules, drawer of new layouts
  (aisle 42.0)                              ; new layouts' aisle width, inches
  (paper tabloid)                           ; new layouts' paper
  (narrowest-gap 18.0)                      ; narrower is no way through, inches
  (grade-colours #f)                        ; track not coloured by grade
  (library "~/railroad/parts")              ; more folders of .rjp files
  (xtrackcad "/usr/share/xtrkcad/params"))  ; where XTrackCAD's .xtp files are
```

Without an entry the default holds: no name, aisles of 36 in, letter paper,
a 12 in gap and track coloured by grade; the window takes an entry away when set to its default.
The window writes the file whole, with a comment at its top saying that
comments are lost when it is written again; entries it does not know are
kept.

Parts files are read from the folder `library` in the settings folder, then
from each folder `library` names. XTrackCAD's parameter files are read from
the folders `xtrackcad` names, or where XTrackCAD is usually installed if it
names none. Either entry may list several folders, or be given more than once;
`~/` starts the person's home. A settings file that cannot be read counts as
none. More settings are to come: the default scale and standard.
