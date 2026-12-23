# Drawing and constraints

Modules, parts and venues are all drawn the same way: as a sketch of lines,
arcs and circles, held in shape by constraints and dimensions. Draw
roughly, then say what matters, and the sketch moves to fit. This works as
OnShape and FreeCAD sketch.

## What lines are

Every line and arc is one of four kinds, chosen beside the tools. With
nothing selected the key or button chooses what is drawn next. With lines
selected it changes them.

| Kind | Key | What it is |
|---|---|---|
| Construction | X | Helps place other things, and is never built: centrelines, guides |
| Track | T | Track, see [Track](track.md) |
| Edge | B | The benchwork's outline; in a venue, a wall |
| Drawing | W | Buildings, roads and other pictures, see [Drawings](drawings.md) |

A part has no edges, and a venue has no track or drawings.

## The tools

| Tool | Key | Use |
|---|---|---|
| Select | S | Pick things, drag them, and add constraints to them |
| Line | L | Click where it starts, then where it ends; the tool stays ready for the next |
| Arc | A | Click both ends, then a point on it. From a track end, just click where it ends: it leaves the track tangent |
| Flex | F | An easement between two points or track ends, see [Track](track.md) |
| Endplate | E | See [Modules](modules.md) |
| Library | O | Place a part, see [Library and parts](parts.md) |
| Circle | C | Click its centre, then a point on it |
| Rectangle | G | Click one corner, then the other: four lines held square, free to turn |
| Fill | I | Click inside an area closed off by drawing lines |
| Label | N | Click where the text goes, type it, and press Enter |

**Esc** leaves any tool for Select. The status line says what a tool
wants next.

### Snapping

While you draw, the pointer snaps to what is already drawn: ends, points,
midpoints, centres, and points on lines, arcs and circles. A snap is kept
as a constraint, so the relationship holds when the design changes. A line
ending on another line's midpoint stays at its middle.

Ends dropped on a point become that point. Hold **Shift** to stop
snapping. There is no grid: snapping is to drawn geometry only. The two
corners you click for a rectangle snap as a line's ends do.

The pointer snaps to what is near it on the screen, but never from more
than 2 inches away in the drawing (a foot in a venue), so zoomed out you
may have to come closer to what you want.

## Selecting

In Select, a click adds a thing to the selection, and a second click takes
it out again, so picking several needs no key held. A click on empty
space, or Esc, clears the selection.

Where several things lie together under the pointer, such as two tracks
on top of each other, a small menu asks which you meant. One already
selected is taken without asking.

Drag a box to select several at once:

- **Left to right** takes what is wholly inside the box.
- **Right to left** takes anything the box touches.
- **Shift** adds to the selection; **Ctrl** takes away from it.

A point selected on its own lists what uses it, so a point that seems to
do nothing says why.

## Moving

- **Drag a point** to move it. The sketch moves round it to keep its
  constraints.
- **Drag a line** to move it whole, both ends together. With the line
  selected, the rest of the selection comes too.
- **Drag an arc** to reshape it.
- **M** moves what is selected with the pointer, or with nothing selected
  what is under the pointer, until a click drops it. **Esc** puts it back.
  While moving, **R** turns it 15 degrees anticlockwise and **Shift-R**
  clockwise, **Alt** by 1 degree.

Something held from turning, by a horizontal, vertical or fixed constraint
or a tie to what is not moving, moves without turning. The status line
says what holds it. Each move is one step to undo. **Esc** during a drag
puts everything back too.

Middle or right drag pans the view, and the mouse wheel zooms.

## Deleting

**Delete** removes everything selected, in one step to undo. Deleting a
line takes its constraints with it.

## Constraints

With things selected, **Shift** and a letter adds a constraint to them.
If it does not apply to what is selected, the status line says so. The
buttons in the panel's **Sketch** part offer the same, naming their keys.

| Key | Constraint | Selected |
|---|---|---|
| Shift-C | Coincident | Two points; or a point and a line, arc or circle, to put it on it |
| Shift-P | Parallel | Two lines |
| Shift-E | Equal | Two lines, or two arcs |
| Shift-R | Perpendicular | Two lines, or a line and an arc |
| Shift-H | Horizontal | A line, or two points |
| Shift-V | Vertical | A line, or two points |
| Shift-T | Tangent | A line and an arc or circle, or two of them |
| Shift-D | A dimension | See below |
| Shift-L | A height or grade | See [Heights and grades](elevations.md) |

The panel offers a few more as buttons: **Fix** holds points where they
are, **Midpoint** puts a point at the middle of a line, and **Centred**
puts two points evenly either side of a line's middle.

Constraints are drawn as small marks beside what they hold: ⊥ for
perpendicular, ∥ for parallel, H and V, T for tangent. Click a mark to
select the constraint, and Delete removes it.

The panel's constraint list starts closed; **Show** opens it.

## Dimensions

**Shift-D** adds the one dimension that fits what is selected:

- a line: its length;
- two points, or a point and a line: the distance between them;
- an arc or circle: its radius;
- two lines: the angle between them.

A box opens on the drawing with the present value. Type the value wanted
and press **Enter**, or **Esc** to keep it as it is.

A dimension you set is *driving*: it sets the sketch. Double-click it to
change it. A dimension in parentheses is *driven*: it only measures. A
dimension the sketch already settles comes in driven, rather than being
refused. **Make driving** and **Make driven**, beside a selected
dimension, switch it.

Lengths are in inches. In a venue they show in feet and inches or metres,
and either can be typed: `30' 6"`, `9.3 m`. A bare number is in the
venue's unit.

## What is still free

The **Sketch** heading counts how much of the sketch could still move:
**4 free**, or **fully set**. Point at the count to ring the points that
can still move. Click it, and they stay marked and are brought into view.

A sketch need not be fully set. A module's place on the sheet, for
instance, does no harm left free.
