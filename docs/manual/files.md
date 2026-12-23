# Files, import and export

## Railjoiner's own files

| File | Holds |
|---|---|
| `.rjm` | a module |
| `.rjl` | a layout, with a copy of each module and of its venue |
| `.rjv` | a venue |
| `.rjp` | a parts file: a collection of parts |

They are plain text, and keep anything they hold that this version of
Railjoiner does not know, so a file written by a later version loses
nothing passing through an earlier one. Line endings are kept as the file
had them, so files move freely between Windows and Linux.

**Open** (Ctrl-O), **Save** (Ctrl-S) and **Save as** (Ctrl-Shift-S) are
described in [Getting started](getting-started.md#opening-and-saving-files).
Saving a module or venue under another name makes a new one: a layout treats
the copy as a module of its own, not as a newer version of the first.
Railjoiner asks before replacing a file, and before closing, opening
another file or starting a new one with changes not saved.

### If the window crashes

What you have open is held apart from the window that draws it. Should the
window crash, it starts again by itself with your work as it was, unsaved
changes and Undo included, and the status line says so. Only the view, what
was selected and anything half drawn are lost.

If it keeps crashing, Railjoiner writes unsaved work to a new file, tells
you where, and closes. Your own file is never touched. Start Railjoiner
again and open the new file, the first under Recent, then save it: Save
offers the place the work came from, and asks before replacing anything.
These files are kept in the `recovered` folder beside the
[settings](settings.md), and can be deleted once you have saved the work.

## XTrackCAD files

Railjoiner reads XTrackCAD's `.xtc` and `.xti` files, back to XTrackCAD
2, and opens each as a module.

- An `.xtc` brings its track, turnouts, outline and drawings. Each item
  keeps XTrackCAD's own lines, so what you do not change goes back to
  XTrackCAD exactly as it came.
- An `.xti`, from XTrackCAD's module import and export, has no endplates
  or sections. Railjoiner guesses the sections and endplates from the
  drawn outline, and marks the endplates as proposed. Check each one and
  confirm it, or **Confirm all**.

Imported track stays as XTrackCAD drew it until you click **Make the
track editable**; see [Track](track.md#imported-track).

Modules can also be added to a layout straight from `.xtc` files.

## Export

**Export…** in the top bar opens the path bar with a menu of formats. The
file's extension follows the format chosen.

| Format | For | What |
|---|---|---|
| XTrackCAD (`.xtc`) | a module or a layout | A layout puts each module on a layer of its own, with its track linked across the joins |
| XTrackCAD module (`.xti`) | a module | For XTrackCAD's Import Module |
| DXF (`.dxf`) | a module | A file for each section, for CNC; easements as splines |
| DXF R12 (`.dxf`) | a module | The same, with easements as short straight pieces, for programs that do not take splines |
| Picture (`.png`) | anything | The whole drawing, for sharing |

### DXF

The DXF is for cutting each section's benchwork. Each section goes to a
file of its own, named after the module and the section; a module of one
section takes the name given. Every file is in the module's own
coordinates, in inches, so the pieces line up when assembled. If the
edges round a section do not close, the message after exporting names it:
mend its outline before cutting.

Its layers are:

- **OUTLINE**: the section's edges, true lines and arcs;
- **TRACK**: track centrelines;
- **ENDPLATES**: a ring where each track crosses an endplate, and its name;
- **JOINTS**: joints, named with the section on the other side;
- **CONSTRUCTION**, and **LABELS**;
- the module's drawings, and structures placed on it, on a layer of
  their own.

Holes in a section are cut out. Line widths are left out: a CNC machine
cuts along the line.

### Pictures

A picture is the whole module, layout, venue or part, fitted to the width
in pixels typed beside the format. It is drawn plainly in light colours,
with nothing selected, and without constraints, checks' marks, grade
colours or a layout's data block.

### Round trips

A module exported to XTrackCAD and read back keeps its track and outline,
and one imported and not changed goes back byte for byte. A hole in the
benchwork comes back filled in. A layout leaves out notes and other
records of a module that only XTrackCAD knows, and says how many. A layout
exported and read back keeps every join, its endplates guessed afresh,
but a separable module's pieces come back as one module: XTrackCAD has
no separable joints.
