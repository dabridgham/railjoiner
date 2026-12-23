# Modules

A module is one or more pieces of benchwork that come to a show together.
Each piece is a section. Where it meets other modules are its endplates.
A module is kept in a `.rjm` file.

## A new module

**New**, then **Module**, a name, and **Create**. A new module is a blank
sheet. The Line tool is ready to draw edges, and the first loop of edges
you close becomes the first section. [The first tutorial](tutorial-module.md)
draws one from start to finish.

## The panel

- **Name** and **Owner**. The owner of a new module is your name from
  [Settings](settings.md).
- **MSS**: whether the module supports the Modular Signalling System, as a
  crossover (detection) or a cascade (signal) module. It is one choice
  for the whole module.
- **Needs its own power**: the module needs an outlet of its own at a
  show. Layouts point these out, so they can be placed near outlets.
- **Bridge depth**: from a bridge's railhead to its underside, used where
  track passes over track. See [Heights and grades](elevations.md).
- Below these: the revision, the standard, and how many sections there
  are.

## Sections

A section is any area closed off by edges: one piece of benchwork, built
on its own. There is no tool for splitting or joining them:

- An edge drawn across a section splits it in two.
- Deleting that edge, or making it another kind, joins them again.

Each section has a name, shown in the drawing and changed in the panel's
**Sections** list. When sections are split or joined, each name stays with
the section sharing most edges with the one it named.

Sections are noted, never refused, while they are being drawn: a loop not
yet closed, an open edge, or edges crossing.

A loop of edges inside a section is a hole in it, cut out of the DXF. A
hole with track in it is a piece set into the hole instead, joined to the
section all round. In a loop module, the middle that the sections enclose
is a hole too, not a section.

### Joints

Where two sections meet is a joint. Joints are listed under **Sections**.
A joint marked **separable** can be pulled apart in a layout, so the
module can be set up without some pieces, or with a piece turned end for
end. A separable joint is drawn double. The standard's checks leave such
joints alone: they are knowingly loose about it.

## Endplates

An endplate is where the module meets the next module at a show.

With the **Endplate** tool (E), click an outline edge. The endplate is
centred on it, with a short lead of track, 4 inches long, straight and
square to the endplate. Click the same edge again to add a second track
through it, and the pair stays centred.

The panel's **Endplates** list shows each endplate:

- its name, **A**, **B** and so on, which you can change;
- how many tracks cross it;
- **Delete**;
- **Centre** puts its track or tracks back in the middle. **First on
  centre** puts the first of two tracks in the middle.
- **Offset** moves the track off centre by the distance typed.

Tracks need not cross an endplate's middle: modules meet track to track.

An imported module's endplates are guessed from its outline, and marked as
proposed until you confirm them. **Confirm all** confirms every one.

## Checks

**Checks**, at the bottom of the panel, lists what the Free-moN standard
would question. Among them:

- an endplate no track crosses;
- track at an endplate that is not straight, level and square to it for
  4 inches;
- double track not 1.125 inches apart at an endplate;
- track nearer than 4 inches to the fascia;
- a module narrower than 12 inches;
- a radius under 22 inches, or a grade over 2%, if that is main line;
- railhead more than 62 inches from the floor.

Checks are notes, never refusals: the standard is a guide.

Point at a check to see where it is marked in the drawing. Click it, and it
stays marked and is brought into view.

## Labels

The **Label** tool (N) places text, an inch high to start. See
[Drawings](drawings.md).
