# Webview spike

Chicken 5.3 program that draws an `.xtc`/`.xti` file in a native webview window,
drags Cornu ends with live re-solving, and exports a 1:1 tiled PDF. Read-only:
it never writes track files. Written to test the architecture, not as a start
on the product.

## Build and run (Debian)

    sudo apt install libwebkitgtk-6.0-dev
    make
    ./spike ../../../free-mon/junction-30.xtc

Other modes:

    ./spike --check DIR           # solver against xtrkcad's stored curves
    ./spike --pdf OUT.pdf FILE    # template PDF, no window
    ./spike --selftest FILE       # scripted drag; prints REPORT, then quits

Print the PDF at 100% or "actual size", then check the 1 in square and 6 in bar
with a ruler. Export writes `NAME-template.pdf` in the current directory.

## Layout

| File | Role |
|---|---|
| `cornu.scm` | Solver, pure Scheme |
| `xtc.scm` | File reader, flattens everything to polylines |
| `pdf.scm` | Template PDF writer |
| `app.scm` | webview C binding, JSON bridge, command-line modes |
| `ui.html` | Canvas UI, pan, zoom and drag only |
| `webview_impl.cc` | Compiles the header-only webview 0.12.0 library |

No eggs are used. webview 0.12.0 (MIT) is in `../../third_party/webview`.

## Findings

- The `webview` egg is unusable: Internet Explorer's engine on Windows, and it
  requires `webkit2gtk-4.0` on Linux. The binding here is about 30 lines.
- Do not print through the webview. WebKit gave 67% for an oversized page and
  107% for one that fit, while reporting exactly 96 px per inch on screen.

## Known limits

Letter portrait only. Empty tiles are skipped but pages are not minimised. A
dragged end keeps its angle and radius, and adjoining track does not follow.
`Makefile` has a Debian amd64 library path. Text in the file is drawn on screen
but left out of the PDF.
