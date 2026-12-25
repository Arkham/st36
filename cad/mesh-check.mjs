import { buildSolid, measureVolume } from "./kernel.mjs";

// Extract the working sector from the actual prism, keeping its baked phase,
// centre and axial interval. The radial end cuts lie outside the engagement.
function sector(oc, parts, g, mate) {
  // Points per tooth in Cycloid.profile; also tells a pinion from its wheel.
  const per = g.n <= 60 ? 34 : 20;
  function find(s) {
    if (s.op === "paint") return find(s.solid);
    if (s.op === "cut") return find(s.base);
    if (s.op === "fuse") return s.items.map(find).find(Boolean);
    if (s.op === "prism" && s.outline.length === per * g.n) return s;
  }
  const spec = find(parts.find((p) => p.id === g.id).solid);
  if (!spec) throw Error("No cut gear: " + g.id);
  const angle = Math.atan2(mate.y - g.y, mate.x - g.x);
  const pitch = (2 * Math.PI) / g.n;
  const middle = Math.round((angle - g.angle) / pitch);
  const points = spec.outline;
  const index = ((middle - 2) * per - 1 + points.length * 100) % points.length;
  const outline = Array.from(
    { length: 4 * per + 1 },
    (_, i) => points[(index + i) % points.length],
  );
  const root = [...outline]
    .reverse()
    .map(([x, y]) => [g.x + (x - g.x) * 0.63, g.y + (y - g.y) * 0.63]);
  const shape = buildSolid(oc, {
    ...spec,
    holes: [],
    outline: [...outline, ...root.filter((_, i) => i % per === 0)],
  });
  if (!new oc.BRepCheck_Analyzer(shape).IsValid())
    throw Error("Invalid sector " + g.id);
  const axis = new oc.gp_Ax1(
    new oc.gp_Pnt(g.x, g.y, 0),
    new oc.gp_Dir(0, 0, 1),
  );
  return (t) => {
    const trsf = new oc.gp_Trsf();
    trsf.SetRotation(axis, t * pitch);
    return new oc.BRepBuilderAPI_Transform(shape, trsf, false).Shape();
  };
}
function common(oc, a, b) {
  const op = new oc.BRepAlgoAPI_Common(a, b);
  if (!op.IsDone()) throw Error("Tooth intersection failed");
  const volume = Math.abs(measureVolume(oc, op.Shape()));
  op.delete();
  return volume;
}

export function meshCheck(oc, parts, pairs) {
  return pairs.map(({ input, output }) => {
    const a = sector(oc, parts, input, output),
      b = sector(oc, parts, output, input);
    const samples = Array.from({ length: 16 }, (_, i) => {
      const phase = i / 16 - 0.5;
      const driver = a(phase);
      return {
        phase,
        free: common(oc, driver, b(-phase)),
        drive: common(oc, driver, b(0.035 - phase)),
        coast: common(oc, driver, b(-0.035 - phase)),
      };
    });
    const maxOverlap = Math.max(...samples.map((s) => s.free));
    const minBite = Math.min(...samples.flatMap((s) => [s.drive, s.coast]));
    const passed = maxOverlap < 1e-8 && minBite > 1e-9;
    console.log("Mesh", input.id, output.id, passed, maxOverlap, minBite);
    return { input, output, maxOverlap, minBite, passed, samples };
  });
}
