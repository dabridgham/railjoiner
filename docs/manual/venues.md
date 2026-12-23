# Venues

A venue is the space a layout goes in: its walls, the pillars and other
obstructions in it, its doors, and labels such as the main entrance or the
thermostat. It is kept in a `.rjv` file, and a layout keeps a copy of the
venue it uses.

## A new venue

**New**, then **Venue**, a name, and its length and width, such as `60'`
and `40'`. A new venue is a rectangular room held square. Its sizes are
driven, only measuring, since usually only a few of a hall's sizes are
known. Make any of them driving to set it, and reshape the room as the
hall is, with the [drawing tools](sketching.md).

**Shown in**, in the panel, chooses feet and inches or metres. Either can
be typed anywhere: `30' 6"`, `9.3 m`. A bare number is in the venue's unit.

## Walls and obstructions

In a venue, edges are walls. Each area they close off is part of the
floor, and an area inside another is an **obstruction**, hatched: a
pillar, a stage, bleachers. Draw a pillar with the **Rectangle** tool (G),
or a round one with lines and arcs. A wall that closes nothing off, such as
a partition, counts as a wall all the same.

Where a layout has only part of a larger hall, draw the edge of its space
and, with those edges selected, click **Not walls**. They are dashed;
aisles are not measured to them, and a module crossing one is only a
note. **Make walls** turns them back.

![A room with a pillar, its sizes driven](images/ref-venue.png)

Doors are drawn as construction lines for now.

## Labels

The **Label** tool (N) places text for finding your way about: the main
entrance, the loading door, the thermostat. Labels are sized in inches so
they keep their place at any zoom. The panel's **Labels** list changes
each one's text and size, or deletes it. A double-click on a label in the
drawing edits it.

## In a layout

In a layout, the venue is drawn under the modules. Checks note modules
through a wall or over an obstruction, and measure the aisles between
modules and walls. An aisle between two parts of the venue, such as
bleachers and a wall, is left alone. See [Layouts](layouts.md).
