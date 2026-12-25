import { posedLeaf } from "../src/keyless-motion.js";
import { apart, boundingBox, buildSolid, measureVolume } from "./kernel.mjs";

export function describe(oc, shapes) {
  return shapes.map((shape) => ({ shape, box: boundingBox(oc, shape) }));
}

export function interference(oc, first, second) {
  let candidates = 0,
    volume = 0;
  for (const x of first)
    for (const y of second) {
      if (apart(x.box, y.box)) continue;
      candidates++;
      const common = new oc.BRepAlgoAPI_Common(x.shape, y.shape);
      if (!common.IsDone()) throw Error("Intersection failed");
      volume += Math.abs(measureVolume(oc, common.Shape()));
      common.delete();
    }
  if (!Number.isFinite(volume)) throw Error("Invalid intersection volume");
  return { candidates, volume };
}

// Turn a part about a line through a point, then slide it along the stem.
function turned(oc, shapes, point, direction, angle, slide = 0) {
  const turn = new oc.gp_Trsf(),
    move = new oc.gp_Trsf();
  turn.SetRotation(
    new oc.gp_Ax1(new oc.gp_Pnt(...point), new oc.gp_Dir(...direction)),
    angle,
  );
  move.SetTranslation(new oc.gp_Vec(slide, 0, 0));
  move.Multiply(turn);
  return describe(
    oc,
    shapes.map((s) => new oc.BRepBuilderAPI_Transform(s, move, false).Shape()),
  );
}
const spin = (oc, solids, id, { x, y, angle }) =>
  turned(oc, solids.get(id), [x, y, 0], [0, 0, 1], angle);
const onStem = (oc, solids, id, stemZ, angle, slide) =>
  turned(oc, solids.get(id), [0, 0, stemZ], [1, 0, 0], angle, slide);

export function clickSweep(oc, solids, poses) {
  const bridge = describe(oc, solids.get("barrelBridge"));
  return poses.map(({ click, ratchet, spring }, i) => {
    const wire = buildSolid(oc, spring);
    if (!new oc.BRepCheck_Analyzer(wire).IsValid())
      throw Error("Invalid click spring");
    const c = spin(oc, solids, "click", click),
      s = describe(oc, [wire]);
    const nose = interference(
      oc,
      c,
      spin(oc, solids, "ratchet", ratchet),
    ).volume;
    const seat = interference(oc, c, bridge).volume;
    const socket = interference(oc, s, bridge).volume;
    const stud = interference(oc, c, s).volume;
    const over = interference(
      oc,
      spin(oc, solids, "click", { ...click, angle: click.angle + 0.018 }),
      s,
    ).volume;
    const passed = Math.max(nose, seat, socket, stud) < 1e-5 && over > 1e-8;
    if (!passed) console.error("Click", i, { nose, seat, socket, stud, over });
    return { click, ratchet, nose, seat, socket, stud, over, passed };
  });
}
export function sweep(oc, solids, poses) {
  const support = describe(oc, solids.get("forkBridge"));
  return poses.map((pose, i) => {
    const fork = spin(oc, solids, "fork", pose.fork);
    const staff = spin(oc, solids, "staff", pose.balance);
    const wheel = interference(
      oc,
      fork,
      spin(oc, solids, "escape", pose.escape),
    );
    const roller = interference(oc, fork, staff);
    const bridge = interference(oc, [...fork, ...staff], support);
    const passed = Math.max(wheel.volume, roller.volume, bridge.volume) <= 1e-5;
    if (!passed)
      console.error("Escapement overlap", i, { wheel, roller, bridge });
    return { pose, wheel, roller, bridge, passed };
  });
}

// One tooth of backward slip. The clutch must ride clear of the held pinion,
// and a forward nudge from rest must still bite on the steep flanks.
export function slipSweep(oc, solids, poses, rest = poses[0]) {
  const ride = ({ turn, clutch, stemZ }, extra = 0) =>
    onStem(oc, solids, "clutch", stemZ, turn + extra, clutch);
  const pinion = describe(oc, solids.get("winding"));
  const others = ["plate", "setting"].map((id) => describe(oc, solids.get(id)));
  const drive = interference(oc, ride(rest, -0.06), pinion).volume;
  return poses.map((pose, i) => {
    const clutch = ride(pose),
      yoke = spin(oc, solids, "yoke", pose.yoke);
    const face = interference(oc, clutch, pinion).volume;
    const groove = interference(oc, clutch, yoke).volume;
    const nearby = Math.max(
      ...others.map((o) => interference(oc, clutch, o).volume),
    );
    const passed = Math.max(face, groove, nearby) < 1e-5 && drive > 1e-5;
    if (!passed) console.error("Slip", i, { face, groove, nearby, drive });
    return { ...pose, face, groove, nearby, drive, passed };
  });
}

// The crown wheel's teeth cross the pinion's at a right angle, so the planar
// gear check cannot cover them. Roll the solids through one pinion tooth.
export function windingSweep(oc, solids, { stemZ, pinion, crown }, phases) {
  const box = describe(oc, solids.get("crownWheel"))[0].box;
  const x = (box.xMin + box.xMax) / 2,
    y = (box.yMin + box.yMax) / 2;
  const pitch = (2 * Math.PI) / pinion;
  const overlap = (t, extra = 0) =>
    interference(
      oc,
      onStem(oc, solids, "winding", stemZ, (extra - t) * pitch),
      spin(oc, solids, "crownWheel", {
        x,
        y,
        angle: (t * 2 * Math.PI) / crown,
      }),
    ).volume;
  return phases.map((phase) => {
    const volume = overlap(phase);
    const drive = Math.min(overlap(phase, -0.2), overlap(phase, 0.2));
    const passed = volume < 1e-5 && drive > 1e-5;
    if (!passed) console.error("Winding", { phase, volume, drive });
    return { phase, volume, drive, passed };
  });
}

// Probe rigid overtravel, not spring force or torque.
export function stopCheck(oc, solids, a, b, radians) {
  const box = boundingBox(oc, solids.get("arbor")[0]);
  const turned = spin(oc, solids, a, {
    x: (box.xMin + box.xMax) / 2,
    y: (box.yMin + box.yMax) / 2,
    angle: radians,
  });
  const { volume } = interference(oc, turned, describe(oc, solids.get(b)));
  return { a, b, radians, volume };
}

function keylessPose(oc, solids, id, p, offset = 0) {
  if (id === "stem" || id === "clutch")
    return onStem(
      oc,
      solids,
      id,
      p.stemZ,
      p.turn,
      id === "stem" ? p.slide : p.clutch,
    );
  const { x, y, angle } = p[id === "settingBolt" ? "lever" : id];
  return spin(oc, solids, id, { x, y, angle: angle + offset });
}

export const pullMoving = ["stem", "clutch", "lever", "settingBolt", "yoke"];
export const pullFixed = [
  "winding",
  "plate",
  "setting",
  "intermediate",
  "crownWheel",
  "crownBolt",
  "washer",
  "barrelBridge",
  "jumperBolt",
];

// Every keyless part against its neighbours and each other as the crown is pulled.
export function pullSweep(oc, solids, poses, leaves) {
  const statics = pullFixed.map((id) => [id, describe(oc, solids.get(id))]);
  return poses.map((p) => {
    const others = [...statics];
    let volume = 0;
    const meet = (id, a) => {
      for (const [b, list] of others) {
        const hit = interference(oc, a, list).volume;
        if (hit > 1e-5) console.error("Pull", p.pull, id, b, hit);
        volume = Math.max(volume, hit);
      }
      others.push([id, a]);
    };
    for (const [id, spec] of Object.entries(leaves)) {
      const bend = id === "jumper" ? p.pull : p.shift;
      const solid = buildSolid(oc, posedLeaf(id, spec, bend));
      if (!new oc.BRepCheck_Analyzer(solid).IsValid())
        throw Error("Invalid " + id + " at " + p.pull);
      meet(id, describe(oc, [solid]));
    }
    for (const id of pullMoving) meet(id, keylessPose(oc, solids, id, p));
    return { pull: p.pull, volume, passed: volume < 1e-5 };
  });
}

// The clutch's face teeth against the setting wheel, with the crown out.
export function settingSweep(oc, solids, poses, pitch) {
  return poses.map((p) => {
    const clutch = keylessPose(oc, solids, "clutch", p);
    const common = (d) =>
      interference(oc, clutch, keylessPose(oc, solids, "setting", p, d * pitch))
        .volume;
    const free = common(0),
      bite = Math.min(common(-0.16), common(0.16));
    const passed = free < 1e-8 && bite > 1e-9;
    if (!passed) console.error("Setting", p.setting.angle, { free, bite });
    return { free, bite, passed };
  });
}
