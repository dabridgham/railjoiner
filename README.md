# Railjoiner

Railjoiner designs model railroad modules, and joins them into layouts for
shows. It runs on Windows and Linux. macOS is coming soon: as soon as someone
wants it, so [say so](https://github.com/dabridgham/railjoiner/issues) if you do.

**[railjoiner.org](https://railjoiner.org/)** has the downloads and
[the manual](https://railjoiner.org/manual/).

![Four modules joined in a hall, with a narrow aisle measured](docs/manual/images/show-placed.png)

- **Design a module:** draw the benchwork and track, then set the sizes that
  matter. Turnouts are drawn as they are laid by hand, one track run off
  another, and the module is checked against the standard as you go.
- **Plan a show:** drag everyone's modules together in a drawing of the room.
  Railjoiner lines up their tracks, measures narrow aisles, lists who is
  bringing what, and prints the plan on one sheet.
- **Share the work:** it reads and writes XTrackCAD files, and exports module
  outlines as DXF for cutting on a CNC router.

It's starting out primarily for Free-moN, since that's what I use, and N scale,
but it should be expandable to other module standards if there's interest. It is
new and still changing, so keep copies of the files you care about.

## Problems and ideas

Please [open an issue](https://github.com/dabridgham/railjoiner/issues). Say
which version you have (**About**, in the top bar, shows it) and whether you are
on Windows or Linux. A file that shows the problem helps a great deal, but
anything attached to an issue is public.

## Building it

Railjoiner is written in [Chicken Scheme](https://www.call-cc.org/), with a
window drawn in HTML by the system's own web view. On Debian 13:

```
sudo apt install build-essential pkg-config chicken-bin libchicken-dev libgtk-4-dev libwebkitgtk-6.0-dev
make app
./railjoiner
```

`make test` runs the tests. [CLAUDE.md](CLAUDE.md) covers building on Windows,
how the code is laid out and why things are as they are. The file formats are in
[docs/file-format.md](docs/file-format.md) and
[docs/xtrkcad-format.md](docs/xtrkcad-format.md).

Much of the code is written with Claude, Anthropic's AI model.

## License

MIT: see [LICENSE](LICENSE). What is built in from others keeps its own license,
all shown in **About** and kept in `third_party/`.
