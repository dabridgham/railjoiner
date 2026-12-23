# Layouts

A layout is a show plan: modules placed together, joined at their
endplates, in a venue. It is kept in a `.rjl` file, which holds a copy of
each module and of the venue, so it is complete on its own.
[The second tutorial](tutorial-layout.md) makes one from start to finish.

## Adding modules

**Add modules…** takes a module's file, `.rjm` or XTrackCAD `.xtc`, or a
folder, adding every module in it. New modules arrive in a row, selected,
ready to drag into place. A module can be added more than once.

Each module is shown simply: its outline, its track as single lines, its
name and owner, and whether it supports MSS. Its drawings and labels show
too, as do structures placed on it. A dot marks the track at each
endplate: red where it joins nothing, green where it is joined.

## Moving and turning

These work as in KiCad and XTrackCAD:

- **Click** a module to select it; click more to add them; click again to
  take one out.
- **Drag** to move what is selected. A drag from a module not selected
  moves that module alone, and leaves the selection as it was.
- **Double-click** selects every module joined to the one clicked.
- **R** turns what is selected 15 degrees anticlockwise, **Shift-R**
  clockwise, **Alt** by 1 degree. The **Turn** box in the panel takes any
  angle, positive anticlockwise.
- **M** moves what is selected with the pointer until a click drops it;
  **Esc** leaves it where it was. With nothing selected, M takes the
  module under the pointer. **R** turns it on the way, by M or a drag, in
  the same step to undo.
- **Delete** takes the selected modules out of the layout.

## Joining

Modules are joined where their endplates meet face to face, track to
track. Joins are found, never drawn: drop a module with an endplate's
track within a foot of another's, and it turns and slides to line the
tracks up, so modules can be brought together roughly. Zoomed in, bring
them closer: it is what looks near on the screen that joins. Where several endplates are near,
it joins the one it has to turn least for. Pull a module away and it comes
apart.

Where the two endplates have different numbers of tracks, one track meets
the nearer of the two and the other is left as a stub. If that is the
wrong one, move the module to choose the other.

### Modules in pieces

A module whose sections are joined by [separable joints](modules.md#joints)
arrives joined, but in pieces. A click takes the whole module; a second
click takes just the piece under the pointer, and a third lets it go. A
piece can then be pulled away, turned end for end, or deleted to leave it
out. A piece left out is listed under **Modules** with **Bring back**,
which puts it back, joined as it arrived.

## The venue

**Choose venue…** takes a venue's file, `.rjv`. The room is drawn under
the modules, and the layout keeps a copy of it. **None** takes it out.
See [Venues](venues.md).

## Checks

**Checks** in the panel lists, as notes and never as refusals:

- endplates open, or nearly meeting;
- tracks out of line at a join, or left as stubs;
- modules over each other, over an obstruction or through a wall, or one
  in another's hole;
- **aisles** narrower than **Aisles at least** (3 feet unless set): each
  is measured on the plan at its narrowest. Narrow passages are sometimes
  accepted, but always known. An even aisle is told once, however long.
  Gaps under a foot are no way through and are not counted as aisles. Only aisles beside a module count;
- MSS modules in more than one run, and signal modules side by side: these
  are suggestions, since stronger concerns often win;
- modules that need their own power, so they can be placed near outlets.

More than five of one kind are told as one. Point at a check to see it
marked on the plan; click it to bring it into view.

## Totals and inventory

The top of the panel counts the modules, owners and joins, and gives the
length of mainline and of all track. **Owners** lists who brings which
modules, and **Modules** lists every module.

Mainline is counted along each module's track, from one track of each
endplate in turn, by the shortest way, to another endplate or to track
already counted. Double track counts once, a loop counts its way in and
once round, and a dead end runs to its farthest end.

## Printing

The layout prints on one sheet, as a PDF, for the people setting up:

1. Type your name in **Drawn by**, and choose the **Paper**: letter,
   legal, tabloid, A4 or A3.
2. Tick **Just the modules, not the whole room** to print only the
   modules and an aisle's width round them, larger.
3. Click **Print to PDF…**, or press **Ctrl-P**, and give the file.

The sheet is turned landscape when that fits better, and drawn as large as
the paper allows. Its scale is printed, to a tenth of a foot, with a
scale bar for measuring. Open track ends are ringed, and narrow aisles
measured, as in the window. A header gives the layout's name and venue; a
footer who drew it, the date, the scale, and the module and owner counts.
The window shows the same on one line in its lower right corner.

![A printed layout](images/show-sheet.png)

## Exporting

**Export…** writes the layout for XTrackCAD, each module on a layer of
its own, or as a picture. See [Files](files.md).
