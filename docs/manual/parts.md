# Library and parts

Parts are pieces drawn once and placed many times: turnouts and track
pieces, and structures such as buildings, which have no track. Each has
a fixed shape. It is only placed and turned, never stretched.

## Where parts come from

The **Library** lists two kinds of source:

- **Railjoiner's own parts files** (`.rjp`), each a collection: yours,
  made in the part editor below, or shared by others. They are read from
  the `library` folder in your settings folder, and from any folders
  named in [Settings](settings.md) under **Parts files**.
- **XTrackCAD's parameter files**, read where XTrackCAD is installed:
  `/usr/share/xtrkcad/params` on Linux, and on Windows
  `Program Files\XTrackCAD\share\xtrkcad\params`. Other folders can be
  named in Settings. Railjoiner does not carry these files itself; they
  are XTrackCAD's. Only parts in the module's scale are listed.

## Placing a part

Press **O** for the **Library** tool. The Library panel opens:

- Type in the search box to find parts by maker, name or part number.
- **All**, **Track** and **Structures** show those alone.
- The list is a tree: library, collection, group, part. It is folded
  until opened or searched.

![The Library, searched](images/ref-library.png)

Pick a part, then click in the drawing to place it. Before clicking, **R**
turns it 15 degrees anticlockwise, **Shift-R** clockwise, **Alt** by 1 degree. Its
ends snap to track ends as it comes near them, and join them where it is
dropped.

## A placed part

A placed part is a rigid body in the sketch. Its ends are points that
keep their shape, so:

- track drawn from its ends is held tangent to them, as a straight's
  end would be;
- dimensions can place it, from an edge or another part;
- it moves as a whole when the design changes.

Drag a part by its body to move it, with any other parts selected, and
track joined to it follows. **M** moves it with the pointer until a click,
**Esc** putting it back, and **R** turns it meanwhile. A free end brought
near a track end snaps there, the part turning about it, and is joined on
the drop. Other ends then meeting track in line join too.

The module keeps its own copy of each part placed, so the file is
complete when shared. Structures show in layouts and on the printed sheet,
in their colours.

## The part editor

**New**, then **Part**, to make a part of your own. The part editor is
the module editor with what a part lacks taken away: it has no edges,
sections or endplates. Draw its track as a module's, and drawings for
a structure (see [Drawings](drawings.md)).

A part's ends and routes are found from its track, never drawn. An end
is where track stops with nothing beyond it; a route goes straight on
where tracks meet. The panel lists them under **Routes**.

The panel also holds:

- **Name**, **Maker** and **Part number**, which the Library searches;
- **Group**, under which it is listed in its parts file;
- **Scale**;
- **Bridge depth**, for a bridge: from its railhead to its underside.
  Wherever this part carries track over other track, the clearance under
  it is checked with this depth. See [Heights and grades](elevations.md).

**Save** puts the part into a parts file (the first time, it asks which),
beside the parts already there, keeping its sketch so it can be changed
later. Opening a parts file that
holds several parts asks which to open. A part with no sketch opens with
its track as sketch track, ready to change.
