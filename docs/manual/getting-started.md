# Getting started

## Downloading

These are always the newest version, which was @VERSION@ when this page was
written:

- Windows 11: [railjoiner-setup.exe](/railjoiner-setup.exe)
- Linux, Debian 13 and later: [railjoiner_amd64.deb](/railjoiner_amd64.deb)

**About**, in Railjoiner's top bar, says which version you have.

## Installing

### Windows

Run `railjoiner-setup.exe`. Railjoiner is not signed, so Windows
may warn that it does not know the program: click **More info**, then
**Run anyway**. The installer asks whether to install for everyone on the
computer (it then asks for an administrator) or just for you.

It adds Railjoiner to the Start menu, and a desktop icon if you ask. It
makes `.rjm`, `.rjl`, `.rjv` and `.rjp` files open in Railjoiner when
double-clicked. The window uses Microsoft Edge WebView2, part of Windows
11. On a computer without it, the installer warns you before it starts.

To remove Railjoiner, use **Installed apps** in Windows' Settings. Your
own settings stay behind, in case you install it again.

### Linux

On Debian 13 and later, install the package:

```
sudo apt install ./railjoiner_amd64.deb
```

Railjoiner then appears among your programs, and its files open in it
from the file manager. `sudo apt remove railjoiner` takes it away again.

The same package should work on Ubuntu 24.04 and later, but nobody has
tried it there yet. If you do, please
[say how it went](https://github.com/dabridgham/railjoiner/issues).

### macOS

Not yet. It is planned, and will move up the list as soon as someone
[asks for it](https://github.com/dabridgham/railjoiner/issues).

## If something goes wrong

Please [report it on GitHub](https://github.com/dabridgham/railjoiner/issues),
where ideas are welcome too. It takes a free GitHub account. Say which
version you have (**About** shows it), whether you are on Windows or Linux,
and what you were doing. A file that shows the problem helps a great deal,
but anything attached there is public.

## The window

Across the top are the buttons for the file you have open:

- **New** makes a module, layout, venue or part. Choose which, give it a
  name and click **Create**.
- **Open** and **Save as** ask for a file (see below). **Save**
  (Ctrl-S) writes the file back.
- **Export…** writes the file for another program, or as a picture.
- **Undo** (Ctrl-Z) and **Redo** (Ctrl-Y) step back and forward through
  every change since the file was opened.
- **Fit** (Home) brings the whole drawing into view.
- Then come the tools for drawing. They change with what is open.
- On the right are **Settings**, **Help** and **About**. About says which
  version you have.

![The window, with a module open](images/window-module.png)

The middle of the window is the drawing. Beside it is a panel with the
open file's details, its checks and lists.

The line next to the tools is the status line. It says what just
happened, and what a tool wants next. Hold the pointer over any button
for a note on what it does.

### Moving around the drawing

- The mouse wheel zooms in and out about the pointer.
- Drag with the middle or right button to pan.
- **Home**, or the **Fit** button, shows the whole drawing.

## Opening and saving files

Railjoiner opens:

| File | What it is |
|---|---|
| `.rjm` | a module |
| `.rjl` | a layout |
| `.rjv` | a venue |
| `.rjp` | a parts file |
| `.xtc`, `.xti` | an XTrackCAD file, brought in as a module |

When Railjoiner starts with nothing open, it lists the files you used last.
Click one to open it again.

**Open** (Ctrl-O) and **Save as** (Ctrl-Shift-S) show a bar for the file's
path, starting in the open file's folder. Type the path there:

- **Tab** completes a name. Tab again lists everything that fits, and the
  arrow keys pick from the list.
- **Enter** opens a folder, or the file.
- `~` is your home folder.

Or click **Browse…** for the system's own file dialog.

Railjoiner asks before replacing a file that is already there. One file
is open at a time, so opening another, starting a new one, closing the
window or Ctrl-Q asks first about changes you have not saved: save them,
let them go, or keep working.

## Your settings

**Settings** holds your name, which goes on new modules and layouts, and a
few defaults for new layouts. It also lists the folders the Library reads
parts from. Each change is kept at once.

See [Settings](settings.md) for each of them. They are kept in a folder
of your own. On Linux that is
`~/.config/railjoiner`, and on Windows `%APPDATA%\Railjoiner`. Settings
shows where.
