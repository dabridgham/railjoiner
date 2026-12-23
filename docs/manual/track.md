# Track

Track is drawn in the sketch, as lines and arcs of the **Track** kind,
and as easements. Turnouts and crossings are not pieces taken from a list:
they come from how the track is drawn, as hand-laid ones are built. Parts
from a library can be placed too; see [Library and parts](parts.md).

## Drawing track

Press **T** for track, then:

- **Line** (L) for a straight.
- **Arc** (A) for a curve. From a track end, click just where it ends: it
  leaves the track tangent.
- **Flex** (F) for an easement. Click where it starts, a track end or any
  point, then where it ends. The status line gives its length and its
  tightest radius as you move. An easement is a Cornu curve, its curvature
  changing evenly along it, so it eases from straight into a curve, or
  joins two tracks keeping each one's heading and curvature.

Track drawn from a track end carries on from it: a straight from a curve's
end is held tangent, so the two join smoothly. Track ending on another
track end joins it.

Set a radius or length as any other dimension: select the arc or straight
and press **Shift-D**.

## Turnouts

Start or end track partway along a straight or an arc, and the track there
is split to make the points of a turnout. It works whichever way the new
track was drawn. The new track has to leave at a tangent, as an arc does:
a straight that starts or ends partway along a straight, at an angle,
cannot make a turnout, and is refused.

The drawing shows each turnout's frog number, in parentheses as it only
measures: **(#6.4)**. A tighter curve makes a sharper turnout with a
smaller number. The number is taken where the two centrelines are a gauge
apart, so it works for curved frogs and straight ones alike. It is
approximate, as a hand-laid turnout's is.

Turnouts are not made partway along an easement. A turnout's diverging
track can be an easement, though.

## Crossings

Two tracks crossing make a crossing, and the drawing shows its angle.
Where one track passes over another at a different height, there is no
crossing: see [Heights and grades](elevations.md).

## Track to scale

Zoom in far enough and track is drawn to scale: ties, both rails, the
points, and at each frog its wing rails and guard rails. Each route keeps
its own rails, and ties merge into long turnout ties where routes overlap.
Flangeways follow NMRA RP-13.5 to 13.8.

![A turnout, drawn to scale](images/first-turnout.png)

This is for seeing clearances, in a yard ladder say, before building it.
Diamond crossings are drawn after Fast Tracks' templates, with their
knuckles and check rails.

## Imported track

Track brought in from XTrackCAD stays as XTrackCAD drew it, and goes back
unchanged when exported. To change it, click **Make the track editable**
in the panel. Straights become lines, curves become arcs, and XTrackCAD's
Bezier and Cornu curves become easements, keeping their ends' headings
and curvature. Each imported turnout becomes the pieces of its shape,
found as a hand-laid one is.

Until then, flex track drawn from an imported track's end still joins it.

## Track at sections

Where track crosses from one section to another, it is cut at the joint
for building, in DXF and the like. In the drawing it stays whole, so the
cut follows the joint when the design changes.
