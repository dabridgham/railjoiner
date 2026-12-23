# Tutorial: your first module

This tutorial draws a small Free-moN module from a blank sheet: a board
4 feet long and 2 feet wide, a main track from end to end, and a spur
leaving it at a hand-laid turnout. It takes about fifteen minutes, and
shows the way everything else in the module editor works.

Railjoiner draws the way OnShape and FreeCAD sketch: you draw roughly,
then say what matters, a length, a radius, a line held level, and the
drawing moves to fit. Nothing needs to be drawn accurately the first time.

## 1. A new module

Click **New**. Choose **Module**, type its name, **Mill Creek**, and click
**Create**.

![New, with the module's name typed](images/first-new.png)

The sheet is blank. The **Line** tool is ready, and **Edge** is chosen
beside the tools: edges are the benchwork's outline. Type your name in
**Owner** in the panel on the right, or set it once in **Settings** for
every new module.

## 2. The outline

Press **G** for the **Rectangle** tool. Click one corner of the board, then
the opposite corner. Any size will do for now.

![A rectangle of edges, drawn roughly](images/first-rectangle.png)

The rectangle is four edge lines, held square by the perpendicular marks
(⊥) at the corners. The area they close off is a section, named **main**:
one piece of benchwork.

Now give it its size. Press **Esc** to return to **Select**, click the
bottom edge, and press **Shift-D**. A box opens on the drawing with the
edge's length. Type **48** and press **Enter**.

![A dimension, being typed](images/first-dimension.png)

Click the left edge, press **Shift-D**, type **24**, and press **Enter**.
Then click the bottom edge again and press **Shift-H**, to hold it
horizontal; otherwise later changes could turn the whole board a little.
Press **Home** to fit the drawing to the window.

![The outline, 48 by 24 inches](images/first-sized.png)

Every number you type this way is a *driving* dimension: it sets the
drawing. Double-click one to change it. A dimension in parentheses is
*driven*: it only measures.

## 3. Endplates

Endplates are where the module meets its neighbours at a show. Press **E**
for the **Endplate** tool and click the left edge, then the right edge.

![An endplate at each end, with its short lead of track](images/first-endplates.png)

Each endplate is centred on its edge, and starts a short lead of track,
4 inches long, straight and square to the endplate as the standard asks. The panel
lists them, named **A** and **B**. Rename them there, or move a track off
centre with **Offset**. Click an endplate's edge a second time to add a
second track through it.

## 4. The main track

Press **T** to draw track, and **L** for the **Line** tool. Click the open
end of endplate A's lead (the small ring), then the open end of B's.

![The main track, from end to end](images/first-main.png)

The new track joins both leads, held straight on with them. Press **Esc**
twice to finish. **Checks**, at the bottom of the panel, points out
anything the standard would question. Here it finds nothing.

## 5. A spur, and its turnout

Turnouts in Railjoiner are not pieces you pick from a list. Track that
leaves other track partway along makes a turnout there, as a hand-laid one
is built.

Press **A** for the **Arc** tool. Click on the main track about a foot
from endplate A. Move the pointer along and a little away from the main,
and the curve follows, leaving the main as a turnout.

![The spur's curve, following the pointer](images/first-arc.png)

Click where the curve ends. Then press **L**, click the curve's free end,
and click again further along for a straight to carry the spur on. Press
**Esc** twice.

![The spur, with the turnout's frog number and radius](images/first-spur.png)

The main track has been split where the curve leaves it, and the drawing
shows two driven values: the frog number, about **#7**, and the curve's
radius. Both come from how you drew it.

To set the radius, click the curve and press **Shift-D**. Type **30** and
press **Enter**.

![The radius, being set](images/first-radius.png)

The frog number follows: a tighter curve makes a sharper turnout, now
about a **#6.5**. Click the spur's straight, press **Shift-D**, and type
**10** to make it 10 inches long.

![The spur, sized](images/first-spur-sized.png)

The **free** count in the panel's **Sketch** heading says how much could
still move. Two of those are the module's place on the sheet, which does
no harm. Point at the count to ring the points that can still move, and
dimension any you want held.

## 6. A closer look

Zoom in on the turnout with the mouse wheel. Once the track is large
enough, it is drawn to scale: ties, rails, the points, and the frog with
its wing rails and guard rails.

![The turnout, zoomed in, drawn to scale](images/first-turnout.png)

This is where clearances can be judged, in a yard ladder say. Press
**Home** to see the whole module again.

## 7. Saving

Press **Ctrl-Shift-S**, or click **Save as**. Type where the file goes,
ending in `.rjm`, and press **Enter**. **Tab** completes folder names as
you type; **Browse…** opens the system's file dialog instead.

![Save as, with the path typed](images/first-save.png)

After this, **Ctrl-S** saves it again in the same place.

## Where next

- [Keys](keys.md) lists every key in one place.
