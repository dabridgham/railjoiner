// The manual's pictures, taken by tools/make-shots: each scene is set up in
// the window as a person would leave it, by the same clicks and keys the
// manual describes, then saved by rjShot. Run in the page, after the rest
// of its script is loaded. No picture may show the person's own paths or
// files: the status line is cleared where it would name a folder.
window.rjShots = async () => {
  const sleep = ms => new Promise(r => setTimeout(r, ms));
  const here = (await window.rjCall("start-folder")).folder;
  const shot = async (name, ...box) => {
    await sleep(600);
    if (!await window.rjShot(name, ...box)) throw new Error("no picture " + name);
  };
  const fire = (t, x, y, more) => canvas.dispatchEvent(new PointerEvent(t,
    {clientX: x + cr().left, clientY: y + cr().top, pointerId: 1, bubbles: true, isPrimary: true, button: 0, ...more}));
  const move = async (x, y) => { fire("pointermove", x, y); await sleep(200); };
  const clickS = async (x, y) => {
    fire("pointermove", x, y); await sleep(80);
    fire("pointerdown", x, y); fire("pointerup", x, y);
    dispatchEvent(new PointerEvent("pointerup", {bubbles: true})); await sleep(300);
  };
  const clickW = (x, y) => clickS(sx(x), sy(y));
  const key = (k, more) => dispatchEvent(new KeyboardEvent("keydown", {key: k, bubbles: true, ...more}));
  const typeIn = async v => {
    const i = $("inplace"); i.value = v;
    i.dispatchEvent(new KeyboardEvent("keydown", {key: "Enter", bubbles: true})); await sleep(400);
  };
  // The pointer taken off to a corner, so no guide follows it into a picture.
  const away = async () => { fire("pointermove", cr().width - 5, cr().height - 5); await sleep(150); };
  const P = id => view.sketch.byId.get(id);
  const mid = (a, b) => [(sx(P(a).x) + sx(P(b).x)) / 2, (sy(P(a).y) + sy(P(b).y)) / 2];
  const notes = [];
  try {
    // --- Getting started -------------------------------------------------
    // The window with a module open.
    await open(here + "tests/data/sample.rjm"); fit(); setStatus("");
    await shot("window-module");
    // Help, open at its contents.
    await openHelp("index.md");
    await shot("help");
    closeHelp();

    // --- Tutorial: your first module --------------------------------------
    $("new").click(); newKind("module"); $("newname").value = "Mill Creek";
    await shot("first-new", 0, 0, 1440, 140);
    await $("newgo").onclick(); await sleep(300);
    const owner = $("f-owner"); owner.value = "A. Modeller";
    owner.dispatchEvent(new Event("change")); await sleep(300);
    // The outline: a rectangle, then its sizes.
    key("g"); await sleep(100);
    const r = cr();
    await clickS(r.width * 0.15, r.height * 0.7);
    await move(r.width * 0.7, r.height * 0.3);
    await clickS(r.width * 0.7, r.height * 0.3);
    await shot("first-rectangle");
    key("Escape"); await sleep(100);
    const edges = view.sketch.lines.filter(l => l.kind === "edge");
    const bottom = edges[0], left = edges[3], right = edges[1];
    await clickS(...mid(bottom.a, bottom.b));
    key("D", {shiftKey: true}); await sleep(400);
    await shot("first-dimension");
    await typeIn("48");
    await clickS(...mid(left.a, left.b));
    key("D", {shiftKey: true}); await sleep(400);
    await typeIn("24");
    await clickS(...mid(bottom.a, bottom.b));
    key("H", {shiftKey: true}); await sleep(400);
    key("Escape"); await sleep(100);
    fit(); await sleep(200);
    await away();
    await shot("first-sized");
    // Endplates on the two ends.
    key("e"); await sleep(100);
    await clickS(...mid(left.a, left.b)); await sleep(300);
    await clickS(...mid(right.a, right.b)); await sleep(300);
    key("Escape"); await sleep(100);
    await away();
    await shot("first-endplates");
    // The main track, from one endplate's lead to the other's.
    key("t"); key("l"); await sleep(100);
    const leads = view.openEnds.filter(e => !view.endplates.some(p => Math.hypot(p.x - e.x, p.y - e.y) < 0.5));
    await clickS(sx(leads[0].x), sy(leads[0].y));
    await move(sx(leads[1].x), sy(leads[1].y));
    await clickS(sx(leads[1].x), sy(leads[1].y));
    key("Escape"); await sleep(100); key("Escape"); await sleep(100);
    await away();
    await shot("first-main");
    // A spur: an arc leaving the main partway along, then a straight.
    const A = view.endplates[0], B = view.endplates[1];
    key("a"); await sleep(100);
    await clickW(A.x + 12, A.y);
    await move(sx(A.x + 24), sy(A.y + 2));
    await shot("first-arc");
    await clickW(A.x + 24, A.y + 2);
    key("l"); await sleep(100);
    const end = view.openEnds.find(e => e.kind === "curve");
    await clickS(sx(end.x), sy(end.y));
    await move(sx(B.x - 12), sy(end.y + 4));
    await clickS(sx(B.x - 12), sy(end.y + 4));
    key("Escape"); await sleep(100); key("Escape"); await sleep(100);
    await away();
    await shot("first-spur");
    // The curve's radius set, and the spur's length.
    const arc = view.sketch.arcs.find(a => a.track), c = P(arc.c), pa = P(arc.a), pb = P(arc.b);
    const rad = Math.hypot(pa.x - c.x, pa.y - c.y);
    let t0 = Math.atan2(pa.y - c.y, pa.x - c.x), t1 = Math.atan2(pb.y - c.y, pb.x - c.x);
    if (Math.abs(t1 - t0) > Math.PI) t1 += t1 < t0 ? 2 * Math.PI : -2 * Math.PI;
    const tm = (t0 + t1) / 2;
    await clickW(c.x + rad * Math.cos(tm), c.y + rad * Math.sin(tm));
    key("D", {shiftKey: true}); await sleep(400);
    await shot("first-radius");
    await typeIn("30");
    const spur = view.sketch.lines.filter(l => l.track).find(l => l.a === arc.b || l.b === arc.b);
    await clickS(...mid(spur.a, spur.b));
    key("D", {shiftKey: true}); await sleep(400);
    await typeIn("10");
    key("Escape"); await sleep(200);
    await away();
    await shot("first-spur-sized");
    // Zoomed in on the turnout: rails, points and frog to scale.
    const j = view.junctions[0];
    const cx = sx((j.px + j.x) / 2), cy = sy((j.py + j.y) / 2 + 0.3);
    for (let i = 0; i < 12; i++) {
      canvas.dispatchEvent(new WheelEvent("wheel", {deltaY: -120, clientX: cx + cr().left, clientY: cy + cr().top, bubbles: true}));
      await sleep(30);
    }
    await away();
    await shot("first-turnout");
    fit(); await sleep(200);
    // Saved, with the path typed: a folder of modules in the home folder.
    key("S", {ctrlKey: true, shiftKey: true}); await sleep(300);
    pathIn().value = "~/Modules/Mill Creek.rjm";
    setStatus("");
    await shot("first-save");
    await pathGo(); await sleep(400);
    if (view.dirty) throw new Error("Mill Creek not saved: " + $("status").textContent);

    // --- Reference pages -------------------------------------------------
    // The spur given a grade, after saving, so the layout's Mill Creek is
    // level: the track is coloured by it.
    await clickS(...mid(spur.a, spur.b));
    key("L", {shiftKey: true}); await sleep(400);
    await typeIn("3");
    key("Escape"); await sleep(200);
    await away();
    await shot("ref-grade");
    // The Library, searched.
    key("o"); await sleep(1500);
    $("libsearch").value = "test"; $("libsearch").dispatchEvent(new Event("input")); await sleep(400);
    await shot("ref-library");
    key("Escape"); await sleep(200);

    // --- Tutorial: planning a show ----------------------------------------
    // Three more modules, from other members, and the hall, made here
    // without pictures. The pillar is a square of walls inside the room.
    const module = async (name, who, w, d, plates, curved) => {
      await call("new", name, w, d); await sleep(300); fit(); await sleep(100);
      owner.value = who; owner.dispatchEvent(new Event("change")); await sleep(200);
      key("e"); await sleep(50);
      for (const [x, y] of plates) await clickW(x, y);
      key("Escape"); await sleep(100);
      const leads = view.openEnds.filter(e => !view.endplates.some(p => Math.hypot(p.x - e.x, p.y - e.y) < 0.5));
      key("t"); key(curved ? "a" : "l"); await sleep(50);
      await clickW(leads[0].x, leads[0].y);
      await move(sx(leads[1].x), sy(leads[1].y));
      await clickW(leads[1].x, leads[1].y);
      key("Escape"); await sleep(100); key("Escape"); await sleep(100);
      if (view.openEnds.length !== 2) throw new Error(name + "'s track is not joined");
      await call("save-as", "~/Modules/" + name + ".rjm"); await sleep(200);
    };
    await module("Long straight", "B. Builder", 72, 24, [[0, 12], [72, 12]]);
    await module("Corner", "C. Carpenter", 60, 60, [[0, 30], [30, 0]], true);
    await module("Bridge", "D. Dispatcher", 36, 24, [[0, 12], [36, 12]]);
    $("new").click(); newKind("venue"); $("newname").value = "Grange hall";
    $("newwidth").value = "24'"; $("newdepth").value = "16'"; await $("newgo").onclick(); await sleep(300);
    fit(); await sleep(100);
    key("g"); await sleep(50);
    await clickW(258, 110); await move(sx(282), sy(134)); await clickW(282, 134);
    key("Escape"); await sleep(100); key("Escape"); await sleep(100);
    await away();
    await shot("ref-venue");
    await call("save-as", "~/Venues/Grange hall.rjv"); await sleep(200);

    // A new layout, and the modules added from their folder.
    $("new").click(); newKind("layout"); $("newname").value = "Spring show";
    await $("newgo").onclick(); await sleep(300);
    $("l-add").click(); await sleep(200);
    pathIn().value = "~/Modules/"; setStatus("");
    await shot("show-add");
    await pathGo(); await sleep(500);
    await away();
    await shot("show-added");
    // Where a module is, and where its endplates' tracks are, on the screen.
    const placeOf = inst => view.places.find(p => p.instance === inst);
    const middle = inst => { const b = flatBox(placeShapes(placeOf(inst)).outlines);
      return [sx((b.x0 + b.x1) / 2), sy((b.y0 + b.y1) / 2)]; };
    const plate = (inst, name) => { const sh = placeShapes(placeOf(inst)), e = sh.m.plates.find(e => e.name === name);
      const w = lflat(sh.t, e.tracks.length ? e.tracks : [e.x, e.y]); return [sx(w[0]), sy(w[1])]; };
    const drag = async (from, dx, dy) => {
      fire("pointerdown", from[0], from[1]);
      for (let i = 1; i <= 8; i++) { fire("pointermove", from[0] + dx * i / 8, from[1] + dy * i / 8); await sleep(30); }
      fire("pointerup", from[0] + dx, from[1] + dy); await sleep(400);
    };
    // Each brought roughly to its neighbour's endplate, and let go.
    const bring = async (inst, mine, other, theirs, jx, jy) => {
      const a = plate(inst, mine), b = plate(other, theirs);
      await drag(middle(inst), b[0] - a[0] + jx, b[1] - a[1] + jy);
    };
    key("Escape"); await sleep(50);
    await bring("Mill Creek", "A", "Long straight", "B", 6, -5);
    await away();
    await shot("show-join");
    await bring("Corner", "A", "Mill Creek", "B", 4, 4);
    await clickS(...middle("Bridge"));
    for (let i = 0; i < 6; i++) { key("r"); await sleep(150); }
    fit(); await sleep(200);
    await away();
    await shot("show-turned");
    await bring("Bridge", "A", "Corner", "B", 5, 3);
    key("Escape"); await sleep(100);
    if (view.connections.length !== 3) throw new Error("the modules did not all join");
    fit(); await sleep(200);
    await away();
    await shot("show-joined");
    // The hall, and the layout moved into it, beside the pillar.
    $("l-venue-pick").click(); await sleep(200);
    pathIn().value = "~/Venues/Grange hall.rjv"; await pathGo(); await sleep(500);
    fit(); await sleep(200);
    await away();
    await shot("show-venue");
    {
      const b = flatBox(placeShapes(placeOf("Corner")).outlines);
      const dx = 240 - b.x1, dy = 122 - (b.y0 + b.y1) / 2, p = middle("Mill Creek");
      canvas.dispatchEvent(new MouseEvent("dblclick", {clientX: p[0] + cr().left, clientY: p[1] + cr().top, bubbles: true}));
      await sleep(200);
      await drag(p, dx * cam.s, -dy * cam.s);
      key("Escape"); await sleep(200);
    }
    await away();
    await shot("show-placed");
    // Printed for setup, then saved.
    $("l-drawn").value = "A. Modeller"; await $("l-drawn").onchange({target: $("l-drawn")}); await sleep(100);
    key("p", {ctrlKey: true}); await sleep(300);
    pathIn().value = "~/Spring show.pdf"; setStatus("");
    await shot("show-print");
    await pathGo(); await sleep(800);
    await call("save-as", "~/Spring show.rjl");
    notes.push({checks: view.checks.map(c => c.where + ": " + c.text)});
  } catch (e) {
    notes.push(String(e) + "\n" + e.stack);
  }
  await window.rjReport(notes);
  await window.rjQuit();
};
