# Tutorial: planning a show

This tutorial plans a small show: four modules from four members, joined
end to end in a hall with a pillar, checked, and printed for the people
setting up. It uses Mill Creek from [the first tutorial](tutorial-module.md),
and three more modules from other members: a long straight, a corner and a
bridge. With your own modules, the steps are the same.

A layout never changes the modules in it. It keeps a copy of each, as it
was when added, so the layout file is complete on its own and can be
passed round.

## 1. A new layout

Click **New**, choose **Layout**, name it **Spring show**, and click
**Create**. The panel on the right now holds the layout's details: its
venue, printing, what is selected, its checks, and who is bringing what.

## 2. Adding the modules

Click **Add modules…**. Type the path of a module, or of a folder to add
every module in it. Here they are all in `~/Modules/`.

![Add modules, with a folder typed](images/show-add.png)

Press **Enter**. The modules arrive in a row, a foot apart, all selected.
XTrackCAD `.xtc` files can be added the same way.

![The four modules, added](images/show-added.png)

Each module shows its outline, its track as a single line, its name and
its owner. A dot marks the track at each endplate: red where it joins
nothing, green where it meets the next module.

The checks already have something to say. Modules a foot apart leave
aisles too narrow to walk down, and every endplate is open. Checks never
stop you doing anything; they point things out.

## 3. Joining them

Drag Mill Creek by its middle, and bring its left endplate near the right
end of the long straight. It need not be exact: let go when the tracks
are close, and Mill Creek turns and slides to line its track up with the
other's. The status line says **Joined**, and the dot between them turns
green.

![Mill Creek joined to the long straight](images/show-join.png)

Bring the corner's left endplate to Mill Creek's right end the same way.

The bridge has to run down from the corner's lower endplate, so it must be
turned first. Click it to select it, then press **R** six times: each
press turns it 15 degrees anticlockwise, a quarter turn in all. **Shift-R**
turns clockwise, and **Alt-R** by a single degree. The **Turn** box in the
panel takes any angle, positive anticlockwise.

![The bridge, turned a quarter](images/show-turned.png)

Now drag it to the corner's lower endplate, and it joins.

![All four modules joined](images/show-joined.png)

To pull a module away again, drag it off; it comes apart. Undo puts back
any move.

## 4. The hall

A venue is the room the layout goes in: walls, pillars and other
obstructions, and labels such as the main entrance. Venues are drawn much
as modules are; this one is a room 24 by 16 feet with a pillar near one
wall.

Click **Choose venue…** and give its file, `~/Venues/Grange hall.rjv`.
The room is drawn under the modules, the pillar hatched. The layout keeps
a copy of the venue, as it does of the modules.

![The layout, with its hall](images/show-venue.png)

The modules came in where they were, not where they belong. Double-click
any module to select every module joined to it, and drag them all into the
room. Here they go near the pillar.

![The layout in place, with the aisle by the pillar measured](images/show-placed.png)

## 5. The checks

**Checks** now lists three things:

- **Aisle: 1' 6" wide, under the 3' asked for.** The gap between the
  corner and the pillar is narrower than the layout's aisle width. It is
  measured on the plan, at its narrowest. Change **Aisles at least** to
  ask for another width. Gaps under a foot are not aisles at all, and are
  left alone.
- **Endplate B joins nothing**, and **Endplate A joins nothing**: the two
  ends of the line, open as they would be at a show without loops.

Point at a check to see where it is marked on the plan, and click it to
bring that part into view.

The top of the panel gives the totals: modules, owners, joins, and the
length of mainline. **Owners** lists who is bringing which module, and
**Modules** lists every module in the layout.

## 6. Printing for setup

Type your name in **Drawn by**, and choose the paper. Then click **Print
to PDF…**, or press **Ctrl-P**, and give the file's name.

![Print to, with the file typed](images/show-print.png)

The whole layout goes on one sheet, as large as the paper allows, turned
landscape when that fits better. Its scale bar measures it. Open track
ends are ringed, and narrow aisles measured, as in the window. **Just the
modules, not the whole room** prints only the modules and an aisle's width
round them, larger.

![The printed sheet](images/show-sheet.png)

Save the layout with **Ctrl-Shift-S**, as `~/Spring show.rjl`.

## Where next

- [Keys](keys.md) lists every key in one place.
