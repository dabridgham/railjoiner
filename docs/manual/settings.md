# Settings

**Settings**, in the top bar, holds what you would otherwise set again
and again. Each change is kept at once; there is nothing to save.

## What is there

- **Your name**: the owner of new modules, and who drew new layouts.
- **New layouts**: the **aisle width** they ask for (3 feet unless set),
  and the **paper** they print on. Each layout can still set its own.
- **Every layout**: **No way through below**, the gap under which there is
  no aisle at all, such as between modules set back to back (1 foot
  unless set).
- **Module and part editors**: whether track is coloured by its grade.
  See [Heights and grades](elevations.md).
- **Parts files**: folders of Railjoiner's own parts files (`.rjp`) for
  the Library, beside the `library` folder in the settings folder.
- **XTrackCAD's parameter files**: folders to read them from, beside
  XTrackCAD's own install. See [Library and parts](parts.md).

**Add a folder…** under each list adds one, typed or picked from the
system's dialog. A folder that is not there is refused.

## Where they are kept

The last line of Settings says where. On Linux it is
`~/.config/railjoiner`, and on Windows `%APPDATA%\Railjoiner`. The
folder holds:

- `settings`, the settings themselves;
- the list of files used last;
- `library`, a folder for parts files, read without being named.

`settings` is plain text and can be changed by hand, but the window writes
it whole: it keeps entries it does not know, but not comments. A comment
at its top says how to write a Windows path there. If the file cannot be
read, Railjoiner leaves it alone, saving nothing to it until it is
mended, and Settings says why.

Uninstalling Railjoiner leaves the settings folder, so installing again
finds everything as it was.
