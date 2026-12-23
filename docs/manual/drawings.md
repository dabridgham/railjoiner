# Drawings

Buildings, platforms, roads, water and other pictures are drawn on
modules and parts with the same tools as everything else. Dimensions and
constraints hold them as they hold track and edges.

## Drawing lines

**Drawing** (W) is the fourth kind of line, beside construction, track and
edge. Each drawing line, arc and circle has:

- a **colour**, from the colour box beside the kinds;
- a **width**, from the menu beside it: **Fine**, or 1/64 to 1/8 of an
  inch, drawn to scale.

Choose them before drawing, or select drawing lines and choose them to
change those. While something with a colour is selected the boxes show its
colour and width; with nothing selected they show what you chose for
drawing next.

Useful tools for drawings:

- **Rectangle** (G): four lines held square, free to turn. It draws in
  any kind but track, so it serves for a building's walls or a board.
- **Circle** (C): click its centre, then a point on it. Circles are
  construction or drawing, sized by a radius (Shift-D). Line and arc ends
  snap onto circles and are held there, and **Shift-C** puts a selected
  point on a selected circle. **Shift-T** holds a circle tangent to a
  line, or to another circle, inside or out.

## Fills

With the **Fill** tool (I), click inside any area closed off by drawing
lines, arcs and circles, and it is filled with the chosen colour. Points
on a circle divide it, so the two sides of a chord, or the area round the
outside of a circle, fill like any other area.

A fill keeps to its corners, so reshaping the lines reshapes it. Click
again inside it in the same colour to take it off. A fill whose lines no
longer close an area is noted in the checks, not lost.

## Labels

The **Label** tool (N) places text: click where it goes, type, and press
**Enter**. Labels start an inch high, sized in inches so they scale with
the drawing, and take the chosen colour. Double-click a label to change
its text.

**R** turns the labels selected 15 degrees anticlockwise, **Shift-R** clockwise,
and **Alt** by 1 degree.

## Selecting and changing them

Fills and labels join the selection as lines do. A click inside a fill
takes it, and a drag there still draws a selection box. A click on a label
takes it, and a drag on a selected label moves every label selected.
Delete, colour and box selection treat them as anything else.

## Where drawings go

- **Layouts and the printed sheet** show a module's drawings and labels,
  and structures placed from a library. Labels turn with the module and
  are never upside down. They are left out where they would be too small
  to read.
- **DXF** puts drawings on a layer of their own, without widths, since a
  CNC machine cuts along the line.
- **XTrackCAD** gets them as drawn lines.
