import { test } from "node:test";
import assert from "node:assert/strict";
import { readFileSync as read } from "node:fs";
import { inflateSync } from "node:zlib";
import * as T from "three";
import { bendWire, detentSample, strikeSample } from "../src/ratchet.js";
import { flex } from "../src/flex.js";
import { bendLeaf, lift } from "../src/keyless-motion.js";
import { metal } from "../src/metal.js";
import { screwTipZ, surfaceFor } from "../src/finishes.js";
import initOC from "replicad-opencascadejs";
import { minimumGap, trial } from "../src/cad-lab.js";
import { describe, interference, slipSweep } from "../cad/sweep.mjs";
import { measureVolume } from "../cad/kernel.mjs";
import { loadElmExport } from "../cad/elm.mjs";
import { packMeshes, unpackMeshes } from "../cad/mesh-pack.mjs";
import { describeModel, digest } from "../cad/fingerprint.mjs";

const { parts, dataHash, brepHash, hash, report } = JSON.parse(
  read("public/cad-nominal.json"),
);
const compressed = read("public/cad-nominal.bin");
const raw = Buffer.from(
  unpackMeshes(
    inflateSync(compressed),
    parts.flatMap((p) => p.pieces),
  ),
);
const part = (id) => parts.find((p) => p.id === id);

test("the checked-in mesh matches the Elm assembly and CAD implementation", async () => {
  const { parts: assembly, hash: expected } = await describeModel();
  assert.equal(hash, expected);
  assert.equal(digest(compressed), dataHash);
  assert.equal(parts.length, assembly.length);
  for (const { solid, ...p } of assembly) {
    const { number, bounds, pieces, ...entry } = part(p.id);
    assert.equal(JSON.stringify(entry), JSON.stringify(p));
  }
});
test("native browser B-reps are indexed by the displayed pieces", async () => {
  const packed = read("public/cad-nominal.brep");
  assert.equal(digest(packed), brepHash);
  const bytes = inflateSync(packed);
  const oc = await initOC();
  let at = 0;
  for (const p of parts)
    for (const piece of p.pieces) {
      assert.ok(piece.bytes > 0);
      if (p.id === "barrelBridge") {
        const solid = new oc.TopoDS_Shape();
        oc.FS.writeFile("/bridge.brep", bytes.subarray(at, at + piece.bytes));
        assert.ok(
          oc.BinTools.Read(
            solid,
            "/bridge.brep",
            new oc.Message_ProgressRange(),
          ),
        );
        assert.ok(new oc.BRepCheck_Analyzer(solid).IsValid());
        assert.ok(Math.abs(measureVolume(oc, solid) - piece.volume) < 1e-6);
      }
      at += piece.bytes;
    }
  assert.equal(at, bytes.length);
});

function loadNative(oc) {
  const data = inflateSync(read("public/cad-nominal.brep"));
  const pieces = parts.flatMap((p) => p.pieces);
  const offsets = new Map();
  let at = 0;
  for (const piece of pieces) {
    offsets.set(piece, at);
    at += piece.bytes;
  }
  function native(id, index) {
    const piece = part(id).pieces.at(index);
    const start = offsets.get(piece);
    const shape = new oc.TopoDS_Shape();
    oc.FS.writeFile("/journal.brep", data.subarray(start, start + piece.bytes));
    assert.ok(
      oc.BinTools.Read(shape, "/journal.brep", new oc.Message_ProgressRange()),
    );
    return describe(oc, [shape]);
  }

  return native;
}

test("the roller hollow admits the centred guard but the locked flank blocks it", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const guard = native("fork", 2);
  const safety = native("staff", 2);
  assert.equal(interference(oc, guard, safety).volume, 0);
  const { balance } = (await loadElmExport("MotionExport"))[0];
  const axis = new oc.gp_Ax1(
    new oc.gp_Pnt(balance.x, balance.y, 0),
    new oc.gp_Dir(0, 0, 1),
  );
  const trsf = new oc.gp_Trsf();
  trsf.SetRotation(axis, Math.PI / 2);
  const turned = new oc.BRepBuilderAPI_Transform(
    safety[0].shape,
    trsf,
    false,
  ).Shape();
  assert.ok(interference(oc, guard, describe(oc, [turned])).volume > 1e-5);
});

test("retained balance fittings and roller jewel occupy distinct solids", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  for (const id of [
    "balance",
    "staff",
    "index",
    "regulator",
    "studCarrier",
    "hairspring",
  ]) {
    const pieces = part(id).pieces.map((_, i) => native(id, i));
    for (let i = 1; i < pieces.length; i++) {
      const hit = interference(oc, pieces[i], pieces.slice(0, i).flat());
      assert.ok(
        hit.volume < 1e-6,
        id + " piece " + i + " overlap " + hit.volume,
      );
    }
  }
});

test("each lyre rests on its cap and both ends catch on outward lift", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const specs = await loadElmExport("CadExport");
  for (const [spring, cap, support, dz] of [
    ["keeper", "upperCap", "cock", 0.025],
    ["lowerSpring", "lowerCap", "plate", -0.025],
  ]) {
    const leaf = native(spring, 0);
    const seat = native(support, -1);
    assert.ok(minimumGap(oc, leaf, native(cap, 0)) < 1e-6);
    assert.ok(interference(oc, leaf, seat).volume < 1e-7);
    const { x, y, rz } = specs.find((s) => s.id === spring).solid;
    const caught = new Set();
    trial(oc, [leaf, seat], 0, dz, ({ positions }) => {
      for (let i = 0; i < positions.length; i += 3) {
        const u = positions[i] - x,
          v = positions[i + 1] - y;
        const along = Math.sign(dz) * (u * Math.cos(rz) + v * Math.sin(rz));
        const across = v * Math.cos(rz) - u * Math.sin(rz);
        if (along < -1) caught.add("heel");
        if (along > 0.8) caught.add(across > 0 ? "left" : "right");
      }
    });
    assert.deepEqual(caught, new Set(["heel", "left", "right"]), spring);
  }
});

test("the unhooked lyre swings open on its heel but cannot be pulled out", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const { x, y, z, rz } = (await loadElmExport("CadExport")).find(
    (p) => p.id === "keeper",
  ).solid;
  const [c, s] = [Math.cos(rz), Math.sin(rz)];
  const leaf = native("keeper", 0)[0].shape;
  const block = native("cock", -1);
  const at = -1.225;
  const axis = new oc.gp_Ax1(
    new oc.gp_Pnt(x + at * c, y + at * s, z + 0.7),
    new oc.gp_Dir(s, -c, 0),
  );
  const pose = (angle, lift) => {
    const turn = new oc.gp_Trsf();
    turn.SetRotation(axis, T.MathUtils.degToRad(angle));
    const move = new oc.gp_Trsf();
    move.SetTranslationPart(new oc.gp_Vec(0, 0, lift));
    const moved = new oc.BRepBuilderAPI_Transform(
      leaf,
      move.Multiplied(turn),
      true,
    );
    return interference(oc, describe(oc, [moved.Shape()]), block).volume;
  };
  // Up to 40 um of play in the slot lets the flat ears turn.
  for (const angle of [15, 45, 90, 135, 160]) {
    const free = [0, -0.01, -0.02, -0.03, -0.04].map((dz) => pose(angle, dz));
    assert.ok(Math.min(...free) < 1e-7, angle + " degrees");
  }
  for (const angle of [0, 90, 160]) assert.ok(pose(angle, 0.1) > 1e-5, angle);
});

test("blued screws have tall heads and the release screw reaches through the bridge", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  for (const id of ["cockBolt", "barrelBolt0", "trainBolt1", "escapeBolt"]) {
    const { box } = native(id, 0)[0];
    assert.ok(Math.abs(box.xMax - box.xMin - 2) < 0.001, id);
    const { solid } = (await loadElmExport("CadExport")).find(
      (p) => p.id === id,
    );
    assert.ok(Math.abs(solid.solid.base.items[0].profile[0][1] + 1) < 1e-9, id);
  }
  const lengths = parts
    .filter((p) => /^(cock|barrel|train|escape)Bolt/.test(p.id))
    .map(({ id }) => native(id, 0)[0].box)
    .map((box) => box.zMax - box.zMin);
  assert.equal(lengths.length, 7);
  assert.ok(lengths.every((l) => Math.abs(l - lengths[0]) < 1e-3));
  const release = native("settingBolt", 0);
  const bridge = native("barrelBridge", 0);
  assert.ok(release[0].box.zMax > 2.8 && release[0].box.zMin < -0.8);
  assert.ok(release[0].box.zMax < bridge[0].box.zMax);
  assert.ok(minimumGap(oc, release, bridge) > 0.06);
  assert.ok(Math.abs(release[0].box.xMax - release[0].box.xMin - 1.6) < 0.001);
});

test("the fixed cock scale has one long division and a tangential minus", async () => {
  const oc = await initOC();
  const cock = loadNative(oc)("cock", 0);
  const { balance } = (await loadElmExport("MotionExport"))[0];
  function engraved(radius, offset) {
    const angle = T.MathUtils.degToRad(-34.7 + offset);
    const pin = new oc.BRepPrimAPI_MakeBox(
      new oc.gp_Pnt(
        balance.x + radius * Math.cos(angle) - 0.01,
        balance.y + radius * Math.sin(angle) - 0.01,
        3.11,
      ),
      0.02,
      0.02,
      0.02,
    ).Shape();
    return interference(oc, cock, describe(oc, [pin])).volume < 1e-7;
  }
  for (let i = -4; i <= 4; i++) {
    assert.ok(engraved(7.11, i * 2.18));
    assert.equal(engraved(7.48, i * 2.18), i === 0);
  }
  for (const sign of [-1, 1]) {
    assert.ok(engraved(7.86, sign * 13.6));
    assert.equal(engraved(8.07, sign * 12.05), sign < 0);
  }
});

test("CAD lab measures the staff and intersects displaced solids without changing nominal geometry", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const bodies = ["staff", "upperCap", "lowerCap"].map((id) => native(id, 0));
  for (const bearing of bodies.slice(1))
    assert.ok(Math.abs(minimumGap(oc, bodies[0], bearing) - 0.01) < 1e-7);
  for (const dz of [0.06, -0.06]) {
    const meshes = [];
    const hits = trial(oc, bodies, 0, dz, (m) => meshes.push(m));
    assert.deepEqual(
      hits.map((h) => h.part),
      [dz > 0 ? 1 : 2],
    );
    assert.ok(hits[0].volume > 1e-5 && meshes[0].indices.length > 0);
  }
  assert.deepEqual(
    trial(oc, bodies, 0, 0, () => assert.fail("Nominal collision")),
    [],
  );
});

test("burnished pivots are distinct from the teeth and fit between the endstones", () => {
  function bounds(piece) {
    const data = new Float32Array(
      raw.buffer,
      raw.byteOffset + piece.offset,
      piece.positions,
    );
    return new T.Box3().setFromArray(data);
  }
  function finish(id, piece) {
    return metal(
      id,
      piece.color,
      bounds(piece),
      part(id).pieces.indexOf(piece),
    );
  }
  const staff = part("staff").pieces[0];
  const ends = bounds(staff);
  for (const gap of [
    ends.min.z - bounds(part("lowerCap").pieces[0]).max.z,
    bounds(part("upperCap").pieces[0]).min.z - ends.max.z,
  ]) {
    assert.ok(Math.abs(gap - 0.01) < 1e-5);
  }
  for (const id of [
    "centre",
    "third",
    "fourth",
    "escape",
    "fork",
    "staff",
    "plate",
  ]) {
    const pieces = part(id).pieces;
    const polished = pieces.filter(
      (piece) => finish(id, piece).roughness < 0.08,
    );
    assert.equal(polished.length, id === "plate" ? 4 : 1, id);
    assert.equal(finish(id, polished[0]).metalness, 1);
    if (part(id).group === "Wheel train") {
      assert.ok(finish(id, pieces.at(-1)).roughness > 0.15);
      assert.ok(bounds(polished[0]).min.z < -0.5);
      assert.ok(bounds(polished[0]).max.z > 2.9);
    }
  }
});

test("the pallet and escape staffs have two shoulders and fit both pierced jewels", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  for (const [id, lowerIndex, upperIndex, clearance] of [
    ["fork", 5, 0, 0.012],
    ["escape", 4, -1, 0.01],
  ]) {
    const staff = native(id, 1);
    const lower = native("plate", lowerIndex);
    const upper = native(id + "Bridge", upperIndex);
    for (const jewel of [lower, upper]) {
      assert.ok(Math.abs(minimumGap(oc, staff, jewel) - clearance) < 1e-5, id);
      assert.ok(
        Math.min(staff[0].box.zMax, jewel[0].box.zMax) -
          Math.max(staff[0].box.zMin, jewel[0].box.zMin) >
          0.3,
        id,
      );
    }
    for (const dz of [-0.2, 0.08]) {
      const hits = trial(oc, [staff, lower, upper], 0, dz, () => {});
      assert.deepEqual(
        hits.map((h) => h.part),
        [dz < 0 ? 1 : 2],
        id,
      );
    }
  }
});

test("thread leads reach the underside of each head and reverse on the crown wheel", async () => {
  const screws = (await loadElmExport("CadExport")).filter((p) =>
    p.id.includes("Bolt"),
  );
  assert.equal(screws.length, 14);
  for (const screw of screws) {
    let body = screw.solid;
    while (body.solid) body = body.solid;
    const [head] = body.base.items;
    const thread = body.base.items.find((item) => item.op === "thread");
    const joint = { settingBolt: -0.03, clickBolt: -0.89 }[screw.id];
    assert.ok(
      Math.abs(
        thread.zMin +
          Math.abs(thread.pitch) * thread.turns -
          (joint ?? head.profile[0][1]),
      ) < 1e-7,
    );
    assert.equal(thread.pitch < 0, screw.id === "crownBolt");
    assert.ok(thread.major > thread.minor && thread.turns >= 4);
  }
});

test("the mainplate is one blank with separate stepped, tapered and blind cuts", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const blank = native("plate", 0);
  const solids = new oc.TopExp_Explorer(
    blank[0].shape,
    oc.TopAbs_ShapeEnum.TopAbs_SOLID,
  );
  assert.ok(solids.More());
  solids.Next();
  assert.ok(!solids.More(), "detached land on the mainplate");
  assert.ok(new oc.BRepCheck_Analyzer(blank[0].shape).IsValid());

  // Probe both sides of each shoulder in the baked solid, not its cutting tools.
  // Gather them first: one cut for every probe is far cheaper than one each.
  const size = 0.018;
  const probes = [];
  const check = (x, y, z, metal) => probes.push({ x, y, z, metal });
  const inside = (list) => {
    const comp = new oc.TopoDS_Compound();
    const builder = new oc.TopoDS_Builder();
    builder.MakeCompound(comp);
    for (const { x, y, z } of list) {
      const corner = new oc.gp_Pnt(...[x, y, z].map((v) => v - size / 2));
      builder.Add(
        comp,
        new oc.BRepPrimAPI_MakeBox(corner, size, size, size).Shape(),
      );
    }
    const { volume } = interference(oc, blank, describe(oc, [comp]));
    return volume / size ** 3;
  };

  const dial = -1.05;
  // Escape-bridge screw: the funnel narrows from the mouth to its pilot.
  const [x, y] = [-14.52, -7.29];
  for (const [z, open, wall] of [
    [0.05, 0.75, 0.83],
    [0.4, 0.66, 0.73],
    [0.62, 0.46, 0.56],
    [0.9, 0.4, 0.45],
  ]) {
    check(x + open, y, dial + z, false);
    check(x + wall, y, dial + z, true);
  }
  // Three holes near the rim that carry no part, and one that never existed.
  for (const [hx, hy] of [
    [0.76, -17],
    [-13.74, -10.62],
    [-16.95, 4.6],
  ]) {
    check(hx, hy, 0.6, false);
    check(hx + 0.72, hy, dial + 0.2, false);
    check(hx + 0.72, hy, dial + 0.5, true);
  }
  check(-13.4, 10.4, 0.6, true);
  // Case screws are tapped from the back into a funnel on the dial side.
  for (const [cx, cy] of [
    [12.624, -12.043],
    [-11.2, 13.404],
  ]) {
    for (const z of [dial + 0.2, 0, 1]) check(cx, cy, z, false);
    check(cx, cy + 0.66, 1, true);
  }
  // The broad cone at each dial foot closes down to the 1.15 mm bore.
  for (const [fx, fy] of [
    [9.73, -12.3],
    [-11.62, 10.25],
  ]) {
    check(fx, fy, dial + 0.5, false);
    check(fx - 1.2, fy, dial + 0.05, false);
    check(fx - 1.2, fy, dial + 0.25, true);
    check(fx - 0.63, fy, dial + 0.5, true);
  }
  for (const [radius, top] of [
    [3, -0.41],
    [6, -0.44],
  ]) {
    check(4.55 + radius, 8.36, top - 0.02, true);
    check(4.55 + radius, 8.36, top + 0.02, false);
  }
  // Plate face, balance ring, bridge shelf, rim sector and bearing lobe step down.
  for (const [px, py, floor] of [
    [2.46, -10.1, 0.92],
    [0.46, -10.1, 0.16],
    [-5.2, -16.8, 0.11],
    [-2.6, -11.5, 0.07],
  ]) {
    check(px, py, floor - 0.015, true);
    check(px, py, floor + 0.015, false);
  }
  // Six scallops around the rim; the one at 285.5° lies under the balance cock.
  for (const degrees of [22.5, 119.5, 147, 210, 285.5, 327.5]) {
    const a = T.MathUtils.degToRad(degrees);
    check(17.6 * Math.cos(a), 17.6 * Math.sin(a), 1.1, false);
    check(17.6 * Math.cos(a), 17.6 * Math.sin(a), 0.9, true);
  }
  // Nothing bridges the opening beside the centre jewel or the stem window.
  for (const z of [0.25, 0.45]) check(0.774, 1.42, z, false);
  check(16.6, 0.1, 0.4, false);
  for (const metal of [true, false]) {
    const list = probes.filter((p) => p.metal === metal);
    const right = (l) => Math.abs(inside(l) - (metal ? l.length : 0)) < 0.001;
    if (!right(list))
      assert.fail(JSON.stringify(list.filter((p) => !right([p]))));
  }
  const arbor = native("arbor", 0);
  // The arbor's lower journal runs in the pressed bush, not the plate itself.
  const bush = native("plate", 14);
  assert.ok(Math.abs(bush[0].box.xMax - bush[0].box.xMin - 2.16) < 1e-3);
  assert.ok(Math.abs(minimumGap(oc, bush, arbor) - 0.016) < 1e-6);
  assert.ok(minimumGap(oc, blank, arbor) > 0.05);
  const shift = new oc.gp_Trsf();
  shift.SetTranslationPart(new oc.gp_Vec(0.025, 0, 0));
  const displaced = new oc.BRepBuilderAPI_Transform(
    arbor[0].shape,
    shift,
    false,
  ).Shape();
  assert.ok(interference(oc, bush, describe(oc, [displaced])).volume > 1e-4);
  const fitted = [...blank];
  for (let i = 1; i < part("plate").pieces.length; i++) {
    const piece = native("plate", i);
    assert.ok(
      interference(oc, fitted, piece).volume < 1e-7,
      "retained piece " + i,
    );
    fitted.push(...piece);
  }
});

test("the dial face is flush to the edge with the casing step below it", () => {
  let faceRadius = 0;
  let bodyRadius = 0;
  for (const { offset, positions } of part("plate").pieces) {
    const xyz = new Float32Array(
      raw.buffer,
      raw.byteOffset + offset,
      positions,
    );
    for (let i = 0; i < xyz.length; i += 3) {
      const r = Math.hypot(xyz[i], xyz[i + 1]);
      const z = xyz[i + 2];
      if (r > 17) assert.ok(z >= -1.05 - 1e-5, "raised lip on the dial side");
      if (Math.abs(z + 1.05) < 1e-5) faceRadius = Math.max(faceRadius, r);
      if (z > -0.54999) bodyRadius = Math.max(bodyRadius, r);
    }
  }
  assert.ok(Math.abs(2 * faceRadius - 37.2) < 3e-4);
  assert.ok(Math.abs(2 * bodyRadius - 36.6) < 3e-4);
});

test("disassembly numbering and stack levels", () => {
  assert.equal(new Set(parts.map((p) => p.id)).size, 64);
  assert.deepEqual(
    parts.slice(0, 5).map((p) => p.id),
    ["secondsHand", "minuteHand", "hourHand", "dial", "hour"],
  );
  assert.equal(parts.at(-1).id, "plate");
  for (const retained of ["upper", "lower", "crown", "roller"])
    assert.equal(part(retained), undefined);
  assert.equal(part("stem").name, "Winding stem and crown");
  for (const [i, p] of parts.entries()) {
    assert.equal(p.number, i + 1);
    assert.ok(Number.isInteger(p.level));
  }
  for (const [earlier, later] of [
    ["cockBolt", "cock"],
    ["escapeBolt", "escapeBridge"],
    ["escapeBridge", "escape"],
    ["trainBolt2", "trainBridge"],
    ["forkBolt0", "forkBridge"],
    ["forkBolt1", "forkBridge"],
    ["forkBridge", "fork"],
    ["ratchetBolt", "ratchet"],
    ["crownBolt", "crownWheel"],
    ["lid", "spring"],
    ["spring", "drum"],
    ["keeper", "upperCap"],
    ["lowerSpring", "lowerCap"],
  ])
    assert.ok(part(earlier).number < part(later).number);
});
test("nonempty OCC solids, bounded triangles and full buffer coverage", () => {
  let offset = 0;
  for (const p of parts) {
    assert.ok(p.pieces.length);
    for (const piece of p.pieces) {
      assert.equal(piece.offset, offset);
      assert.ok(piece.volume > 0);
      const vertices = new Float32Array(
        raw.buffer,
        raw.byteOffset + offset,
        piece.positions,
      );
      offset += piece.positions * 4;
      const indices = new Uint32Array(
        raw.buffer,
        raw.byteOffset + offset,
        piece.indices,
      );
      offset += piece.indices * 4;
      assert.ok(vertices.every(Number.isFinite));
      assert.ok(indices.length > 0 && indices.length % 3 === 0);
      assert.ok(indices.every((i) => 3 * i < vertices.length));
    }
  }
  assert.equal(offset, raw.length);
});
test("packed meshes survive the round trip within 0.05 µm", () => {
  const xyz = [0, -18.30004, 0.00003, 3.2, 4.1, -5, 40, 0, 1, 2, 2, 2];
  const buffer = new ArrayBuffer(4 * (xyz.length + 6));
  new Float32Array(buffer, 0, xyz.length).set(xyz);
  new Uint32Array(buffer, 4 * xyz.length, 6).set([0, 1, 2, 3, 1, 0]);
  const piece = { offset: 0, positions: xyz.length, indices: 6 };
  const back = unpackMeshes(packMeshes(buffer, [piece]), [piece]);
  new Float32Array(back, 0, xyz.length).forEach((x, i) =>
    assert.ok(Math.abs(x - xyz[i]) < 5.3e-5),
  );
  assert.deepEqual(
    [...new Uint32Array(back, 4 * xyz.length, 6)],
    [0, 1, 2, 3, 1, 0],
  );
  assert.throws(() => unpackMeshes(new Uint8Array(3), [piece]), /layout/);
});
test("blued screws are blue to the tip and only the bright ones end in a mirror", () => {
  const box = new T.Box3(new T.Vector3(), new T.Vector3(1, 1, 1));
  const bright = ["ratchetBolt", "clickBolt", "crownBolt", "settingBolt"];
  for (const { id, pieces } of parts) {
    pieces.forEach((_, i) => {
      assert.equal(screwTipZ(id, i, box), bright.includes(id) ? 0 : null, id);
    });
    if (id.includes("Bolt") && !bright.includes(id)) {
      const surface = metal(id, null, box, 0).userData.surface;
      assert.equal(surface, "blued", id);
    }
  }
});

test("all finishes share at most three programs with identical source per key", () => {
  const box = new T.Box3(new T.Vector3(), new T.Vector3(1, 1, 1));
  const programs = new Map();
  for (const { id, pieces, turnings } of parts) {
    pieces.forEach(({ color }, i) => {
      const material = metal(id, color, box, i, turnings);
      const shader = { ...T.ShaderLib.standard, uniforms: {} };
      material.onBeforeCompile(shader);
      const key = material.customProgramCacheKey();
      const source = [shader.vertexShader, shader.fragmentShader];
      if (programs.has(key)) assert.deepEqual(source, programs.get(key), id);
      else programs.set(key, source);
    });
  }
  assert.ok(programs.size <= 3, `Compiled ${programs.size} finish variants`);
});

test("every solid has a surface and working parts keep their own finish", () => {
  const box = new T.Box3(new T.Vector3(), new T.Vector3(1, 1, 1));
  const assigned = Object.fromEntries(
    parts.map(({ id, pieces }) => [
      id,
      pieces.map(({ color }, i) => {
        const material = metal(id, color, box, i);
        assert.ok(material.userData.surface, id);
        if (material.userData.isRuby) {
          assert.ok(material.transparent && material.opacity < 1);
          assert.equal(material.blendDst, T.ConstantColorFactor);
          assert.ok(material.blendColor.r > material.blendColor.g);
        }
        return material.userData.surface;
      }),
    ]),
  );
  assert.deepEqual(assigned.centre, ["giltWheel", "pivot", "staked", "pinion"]);
  assert.deepEqual(assigned.cockBolt, ["blued"]);
  assert.deepEqual(assigned.ratchetBolt, ["screw"]);
  assert.deepEqual(assigned.jumper, ["polished"]);
  assert.deepEqual(assigned.yoke, ["polished", "turned"]);
  assert.deepEqual(assigned.lever, ["polished", "bright", "bright"]);
  assert.equal(assigned.cock.at(-1), "housing");
  assert.equal(assigned.plate.at(-1), "housing");
  assert.deepEqual(assigned.hairspring, [
    "ribbon",
    "chaton",
    "pivot",
    "turned",
    "gold",
  ]);
  assert.deepEqual(assigned.studCarrier, ["polished", "bright", "screw"]);
  assert.deepEqual(assigned.index, ["polished"]);
  assert.deepEqual(assigned.regulator, [
    "polished",
    "gold",
    "gold",
    "gold",
    "pivot",
    "pivot",
  ]);
  assert.deepEqual(assigned.staff, ["pivot", "turned", "bright", "pallet"]);
  assert.deepEqual(assigned.dial.slice(-3), ["lume", "brassPost", "brassPost"]);
  assert.deepEqual(assigned.balance, ["rim", "spokes", "chaton"]);
  assert.deepEqual(assigned.stem.slice(-4), [
    "stem",
    "rubber",
    "flutes",
    "bright",
  ]);
  assert.deepEqual(assigned.fork.slice(-2), ["pallet", "pallet"]);
});

test("the stem pilot stays visible in the plate recess throughout the pull", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const plate = native("plate", 0);
  const pilot = native("stem", 0);
  const { xMin, zMax } = pilot[0].box;
  const { stroke } = await loadElmExport("KeylessExport");
  // Slice just above the pilot to locate the first covered section of the bore.
  const strip = new oc.BRepPrimAPI_MakeBox(
    new oc.gp_Pnt(xMin, -0.01, zMax),
    2.2,
    0.02,
    0.2,
  ).Shape();
  const roof = new oc.BRepAlgoAPI_Common(plate[0].shape, strip).Shape();
  const exposed = describe(oc, [roof])[0].box.xMin - xMin;
  assert.ok(Math.abs(exposed - 1.25) < 0.001);
  assert.ok(exposed - stroke.at(-1).slide > 0.4);
  assert.ok(Math.abs(minimumGap(oc, plate, pilot) - 0.016) < 1e-5);
});

test("the stem enters the blind crown tube and the seal sits below the grip", () => {
  function bounds(piece) {
    return new T.Box3().setFromArray(
      new Float32Array(
        raw.buffer,
        raw.byteOffset + piece.offset,
        piece.positions,
      ),
    );
  }
  const [shaft, tube, seal, grip, cap] = part("stem")
    .pieces.slice(-5)
    .map(bounds);
  assert.ok(shaft.max.x > tube.min.x + 1.5 && shaft.max.x < tube.max.x);
  assert.ok(seal.min.x > tube.min.x && seal.max.x < tube.max.x);
  assert.ok(seal.max.y < grip.max.y);
  assert.equal(tube.max.x, grip.min.x);
  assert.equal(grip.max.x, cap.min.x);
  assert.ok(Math.abs(grip.max.y - grip.min.y - 6.08) < 0.001);
});

test("dial apertures reach the luminous backing, including all four subdial quarters", async () => {
  const specs = await loadElmExport("CadExport");
  const parts = specs.find((p) => p.id === "dial").solid.items;
  const { base, tools } = parts[0];
  const carrier = parts.at(-3).solid;
  assert.ok(Math.abs(base.height - 0.45) < 1e-6);
  assert.ok(Math.abs(base.zMin + base.height - carrier.zMin) < 1e-6);
  assert.equal(tools.length, 16);
  for (const t of tools) {
    assert.equal(t.op, "aperture");
    assert.ok(t.zMin < base.zMin && t.zMin + t.height > carrier.zMin);
    assert.ok(t.bevel > base.zMin - t.zMin);
  }
  for (const [x, y] of [
    [-10.25, -3.8],
    [-6.45, 0],
    [-10.25, 3.8],
    [-14.05, 0],
  ]) {
    assert.ok(
      tools.some((t) => {
        const box = new T.Box2().setFromPoints(
          t.outline.flat().map((p) => new T.Vector2(...p)),
        );
        return (
          box.getCenter(new T.Vector2()).distanceTo(new T.Vector2(x, y)) < 1e-5
        );
      }),
    );
  }
});

test("the three signatures share a measure with a more widely tracked second line", () => {
  const words = ["NUMENOR", "MAIRON", "PALANTIRI"];
  const ink = part("dial")
    .pieces.filter((p) => p.color === 0xf3eee0)
    .slice(8);
  const spacing = words.map((word) => {
    const letters = ink
      .splice(0, word.length)
      .map(({ offset, positions }) =>
        new T.Box3().setFromArray(
          new Float32Array(raw.buffer, raw.byteOffset + offset, positions),
        ),
      )
      .sort((a, b) => a.min.x - b.min.x);
    assert.ok(
      Math.abs(letters.at(-1).max.x - letters[0].min.x - 135 / 12.65) < 1e-4,
      word,
    );
    const gaps = letters
      .slice(1)
      .map((letter, i) => letter.min.x - letters[i].max.x);
    assert.ok(Math.min(...gaps) > 0.2, word);
    return gaps.reduce((a, b) => a + b, 0) / gaps.length;
  });
  assert.equal(ink.length, 0);
  assert.ok(spacing[1] > 1.7 * Math.max(spacing[0], spacing[2]));
});

test("two lyres, cut dial, raised letters and distinct metal finishes", () => {
  for (const id of ["keeper", "lowerSpring"])
    assert.equal(part(id).pieces.length, 1);
  assert.equal(
    part("dial").pieces.length,
    1 + 8 + "NUMENORMAIRONPALANTIRI".length + 1 + 2,
  );
  for (const id of ["secondsHand", "minuteHand", "hourHand"]) {
    const fill = part(id).pieces.filter((piece) => piece.color === 0xe5f1cd);
    assert.equal(fill.length, 1, id);
    assert.ok(fill[0].volume > 0);
  }
  const jewels = parts.flatMap((p) =>
    p.pieces.filter(
      (piece) =>
        piece.color === 0xaa1856 || /^(upper|lower)(Cap|Hole)$/.test(p.id),
    ),
  );
  assert.equal(jewels.length, 17);
  for (const id of ["trainBridge", "barrelBridge", "cock", "escapeBridge"])
    assert.equal(surfaceFor(id, null), "waves");
  for (const id of ["ratchet", "crownWheel"])
    assert.equal(surfaceFor(id, null), "sunburst");
  assert.ok(part("jumper").pieces[0].volume > 10);
  assert.ok(part("lever").pieces[0].volume > 2);
});

test("hairspring breathes up to the curb without shifting the stud", async () => {
  const specs = await loadElmExport("CadExport");
  const body = specs.find((p) => p.id === "hairspring").solid.items[0];
  const { inner, outer } = body.solid;
  const axis = { x: body.x, y: body.y };
  const pins = specs
    .find((p) => p.id === "regulator")
    .solid.items.slice(-2)
    .map((pin) => pin.solid);
  const center = inner.map(([x, y], i) => [
    (x + outer[i][0]) / 2,
    (y + outer[i][1]) / 2,
  ]);
  const sweep = 13 * 2 * Math.PI + 0.55;
  const start = Math.atan2(center[0][1], center[0][0]);
  const active = sweep - (52 * Math.PI) / 180;
  const rig = {
    inner: 0.589,
    outer: 6.55 * 0.57,
    start,
    curb: 4.33,
    active,
    sweep,
    bend: 0.46,
  };
  const geometry = new T.BufferGeometry();
  const coords = new Float32Array(
    center.flatMap(([x, y]) => [x + axis.x, y + axis.y, 0]),
  );
  const position = new T.BufferAttribute(coords.slice(), 3);
  geometry.setAttribute("position", position);
  geometry.setAttribute(
    "normal",
    new T.BufferAttribute(new Float32Array(coords.length), 3),
  );
  const mesh = { geometry, userData: {} };
  const point = (i) => new T.Vector2(position.getX(i), position.getY(i));
  const stud = point(center.length - 1);
  const bend = Math.floor(((active - rig.bend) / sweep) * (center.length - 1));
  const restRadius = point(bend).distanceTo(axis);
  for (const amplitude of [-320, -285, 285, 320]) {
    flex(mesh, axis, T.MathUtils.degToRad(amplitude), rig);
    assert.ok(stud.distanceTo(point(center.length - 1)) < 1e-5);
    assert.ok(
      (point(bend).distanceTo(axis) - restRadius) * Math.sign(amplitude) > 0.15,
    );
    for (const pin of pins) {
      const p = new T.Vector2(pin.x, pin.y);
      for (let i = bend; i < center.length - 1; i++) {
        const a = point(i),
          v = point(i + 1).sub(a);
        const t = T.MathUtils.clamp(
          p.clone().sub(a).dot(v) / v.lengthSq(),
          0,
          1,
        );
        assert.ok(a.addScaledVector(v, t).distanceTo(p) > pin.radius + 0.015);
      }
    }
  }
  flex(mesh, axis, 0, rig);
  assert.deepEqual(position.array, coords);
});

test("the centre arbor is a tube at the dial end and solid at the bridge", async () => {
  const oc = await initOC();
  const shaft = loadNative(oc)("centre", 1);
  const { zMin, zMax } = shaft[0].box;
  const filled = (r, z) => {
    const probe = new oc.BRepPrimAPI_MakeBox(
      new oc.gp_Pnt(r - 0.01, -0.01, z - 0.01),
      0.02,
      0.02,
      0.02,
    ).Shape();
    return interference(oc, shaft, describe(oc, [probe])).volume > 7e-6;
  };
  for (const z of [zMin + 0.1, -1, 0]) {
    assert.ok(!filled(0, z) && !filled(0.23, z), "blocked at " + z);
    assert.ok(filled(0.31, z), "no wall at " + z);
  }
  for (const z of [0.6, 1.5, zMax - 0.05]) assert.ok(filled(0, z));
});

test("the balance jewels are thin, domed toward the cap and clear of the pivots", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  for (const side of ["upper", "lower"]) {
    const jewel = native(side + "Hole", 0),
      cap = native(side + "Cap", 0);
    const { xMin, xMax, zMin, zMax } = jewel[0].box;
    assert.ok(Math.abs((zMax - zMin) / (xMax - xMin) - 0.3) < 0.01);
    const gap = minimumGap(oc, jewel, cap);
    assert.ok(gap > 0.005 && gap < 0.03, `${side} ${gap}`);
    assert.ok(
      Math.abs(minimumGap(oc, jewel, native("staff", 0)) - 0.01) < 1e-3,
    );
  }
});

test("the stem's square keeps rounded corners from the bar and fills the clutch", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const { offset, positions } = part("stem").pieces[1];
  const xyz = new Float32Array(raw.buffer, raw.byteOffset + offset, positions);
  let flats = 0,
    corners = 0;
  for (let i = 0; i < positions; i += 3) {
    const y = xyz[i + 1],
      z = xyz[i + 2] - 0.8;
    flats = Math.max(flats, Math.abs(y), Math.abs(z));
    corners = Math.max(corners, Math.hypot(y, z));
  }
  assert.ok(Math.abs(2 * flats - 0.9) < 1e-4);
  assert.ok(Math.abs(2 * corners - 1.195) < 1e-3);
  const gap = minimumGap(oc, native("stem", 1), native("clutch", 0));
  assert.ok(gap > 0.015 && gap < 0.03, String(gap));
});

test("the drum opens toward the dial, with its lid and steel teeth the right way round", async () => {
  const native = loadNative(await initOC());
  const [floor] = native("drum", 0),
    [body] = native("drum", 1),
    [lid] = native("lid", 0),
    [spring] = native("spring", 0);
  assert.ok(lid.box.zMax < spring.box.zMin && spring.box.zMax < floor.box.zMin);
  assert.ok(Math.abs(floor.box.zMax - body.box.zMax) < 1e-6);
  const { color } = metal(
    "drum",
    null,
    new T.Box3(new T.Vector3(), new T.Vector3(1, 1, 1)),
    1,
  );
  assert.ok(Math.abs(color.r - color.b) < 0.12, "gilt drum");
});

test("the exploded barrel opens in order, with the spring and arbor between lid and drum", () => {
  const levels = ["plate", "lid", "arbor", "spring", "drum", "centre"].map(
    (id) => part(id).level,
  );
  assert.ok(
    levels.every((level, i) => !i || level > levels[i - 1]),
    levels,
  );
});

test("the jumper screw is countersunk flush and the plate's oil cups face the dial", async () => {
  const native = loadNative(await initOC());
  const screw = native("jumperBolt", 0)[0].box,
    leaf = native("jumper", 0)[0].box;
  assert.ok(Math.abs(screw.zMin - leaf.zMin) < 0.02);
  const specs = await loadElmExport("CadExport");
  const jewels = specs
    .find((p) => p.id === "plate")
    .solid.items[0].items.filter((item) => item.color === 0xaa1856)
    .map((item) => item.solid.profile);
  assert.equal(jewels.length, 5);
  for (const profile of jewels) {
    const mouth = (z) =>
      Math.min(...profile.filter((p) => p[1] === z).map((p) => p[0]));
    const zs = profile.map((p) => p[1]);
    assert.ok(mouth(Math.min(...zs)) > mouth(Math.max(...zs)));
  }
});

test("the cannon pinion is closed by a shallow cone", () => {
  const { offset, positions } = part("cannon").pieces[1];
  const xyz = new Float32Array(raw.buffer, raw.byteOffset + offset, positions);
  let tip = [0, 0, 0];
  let shoulder = 0;
  for (let i = 0; i < positions; i += 3) {
    if (xyz[i + 2] < tip[2]) tip = xyz.slice(i, i + 3);
    if (Math.hypot(xyz[i], xyz[i + 1]) > 0.5)
      shoulder = Math.min(shoulder, xyz[i + 2]);
  }
  assert.ok(Math.hypot(tip[0], tip[1]) < 1e-4);
  assert.ok(Math.abs(shoulder - tip[2] - 0.07) < 1e-3);
});

test("the cannon bears on the post without binding inside the hour pipe", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const post = native("centre", 1),
    sleeve = native("cannon", 1),
    pipe = native("hour", 1);
  assert.ok(minimumGap(oc, post, sleeve) < 1e-6);
  assert.equal(interference(oc, post, sleeve).volume, 0);
  assert.equal(interference(oc, native("cannon", 0), sleeve).volume, 0);
  assert.ok(Math.abs(minimumGap(oc, pipe, sleeve) - 0.015) < 1e-6);
});

test("the crown screw seats on the retained bridge post, clear of the loose sleeve", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const post = native("barrelBridge", 3);
  const sleeve = native("washer", 0);
  const screw = native("crownBolt", 0);
  // Isolate the bearing land so the helical flanks cannot register as head contact.
  const { xMin, xMax, yMin, yMax } = sleeve[0].box;
  const start = new oc.gp_Pnt(
    (xMin + xMax) / 2 + 0.72,
    (yMin + yMax) / 2 - 0.05,
    3.3,
  );
  const probe = new oc.BRepPrimAPI_MakeBox(start, 0.76, 0.1, 0.18).Shape();
  const land = describe(oc, [
    new oc.BRepAlgoAPI_Common(screw[0].shape, probe).Shape(),
  ]);
  assert.ok(minimumGap(oc, post, land) < 1e-6);
  assert.ok(Math.abs(minimumGap(oc, sleeve, land) - 0.02) < 1e-6);
  assert.ok(Math.abs(minimumGap(oc, sleeve, post) - 0.01) < 1e-6);
  const hits = trial(oc, [land, post, sleeve], 0, -0.01, () => {});
  assert.deepEqual(
    hits.map((h) => h.part),
    [1],
  );
});

test("the setting wheels run on the full-size plate posts", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const gears = (await loadElmExport("GearExport")).map((p) => p.output);
  const posts = part("plate").pieces.map((_, i) => native("plate", i));
  for (const id of ["setting", "intermediate"]) {
    const { x, y } = gears.find((g) => g.id === id);
    const post = posts.find(
      ([{ box }]) =>
        Math.abs((box.xMin + box.xMax) / 2 - x) < 1e-3 &&
        Math.abs((box.yMin + box.yMax) / 2 - y) < 1e-3,
    );
    assert.ok(Math.abs(post[0].box.xMax - post[0].box.xMin - 1.34) < 0.001);
    const gap = minimumGap(oc, native(id, 0), post);
    assert.ok(gap > 0.015 && gap < 0.025, id + " " + gap);
  }
});

test("both pallet screws bear on the floors of their recessed seats", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const deck = part("forkBridge").pieces.flatMap((_, i) =>
    native("forkBridge", i),
  );
  for (const id of ["forkBolt0", "forkBolt1"]) {
    const screw = native(id, 0);
    assert.ok(minimumGap(oc, screw, deck) < 1e-6, id);
    assert.ok(interference(oc, screw, deck).volume < 1e-7, id);
    const [hit] = trial(oc, [screw, deck], 0, -0.015, () => {});
    assert.ok(hit.volume > 0.01, id);
  }
});

test("one pallet bridge pin locates it and the other clears a small spacing error", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const bridge = native("forkBridge", 1);
  const [a, b] = [native("plate", -3), native("plate", -2)];
  function overlap(pin, dx, dy) {
    const move = new oc.gp_Trsf();
    move.SetTranslationPart(new oc.gp_Vec(dx, dy, 0));
    const shifted = new oc.BRepBuilderAPI_Transform(pin[0].shape, move, false);
    return interference(oc, describe(oc, [shifted.Shape()]), bridge).volume;
  }
  assert.equal(interference(oc, [...a, ...b], bridge).volume, 0);
  for (const [x, y] of [
    [1, 0],
    [0, 1],
    [-0.7, 0.7],
  ]) {
    assert.ok(overlap(a, 0.04 * x, 0.04 * y) > 1e-5);
    assert.equal(overlap(b, 0.04 * x, 0.04 * y), 0);
    assert.ok(overlap(b, 0.08 * x, 0.08 * y) > 1e-5);
  }
});

test("each centre pinion leaf lines up with a raised stake in the wheel recess", async () => {
  const { output } = (await loadElmExport("GearExport")).find(
    ({ input }) => input.id === "drum",
  );
  const { offset, positions } = part("centre").pieces[2];
  const xyz = new Float32Array(raw.buffer, raw.byteOffset + offset, positions);
  const stakes = new Set();
  for (let i = 0; i < positions; i += 3) {
    const x = xyz[i] - output.x,
      y = xyz[i + 1] - output.y;
    if (Math.hypot(x, y) < 0.95 || Math.abs(xyz[i + 2] - 2.466) > 1e-5)
      continue;
    const pitch =
      ((Math.atan2(y, x) - output.angle) * output.n) / (2 * Math.PI);
    const leaf = Math.round(pitch);
    assert.ok(Math.abs(pitch - leaf) < 0.25);
    stakes.add(T.MathUtils.euclideanModulo(leaf, output.n));
  }
  assert.equal(stakes.size, 18);
});

test("the centre seat captures the web on both faces and clears the bridge jewel", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const wheel = native("centre", 0);
  const shaft = native("centre", 1);
  const seat = native("centre", 2);
  const pinion = native("centre", -1);
  assert.ok(
    interference(oc, shaft, [...wheel, ...seat, ...pinion]).volume < 1e-7,
  );
  assert.ok(interference(oc, seat, [...wheel, ...pinion]).volume < 1e-7);
  for (const dz of [-0.01, 0.01]) {
    const hits = trial(oc, [wheel, seat], 0, dz, () => {});
    assert.equal(hits.length, 1, `unrestrained web at ${dz} mm`);
  }
  const clearance = minimumGap(oc, shaft, native("trainBridge", 4));
  assert.ok(Math.abs(clearance - 0.017) < 1e-6);
});

test("the centre pinion spans the entire drum gear", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const pinion = native("centre", -1);
  const { solid } = (await loadElmExport("CadExport")).find(
    (p) => p.id === "drum",
  );
  const teeth = solid.items[1].base.items.find((item) => item.op === "prism");
  const face = pinion[0].box;
  assert.ok(teeth.zMin - face.zMin > 0.05);
  assert.ok(face.zMax - teeth.zMin - teeth.height > -1e-6);
});

test("wheels, centre post and closed cannon pinion have their full side profile", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const thick = (id) => {
    const { zMin, zMax } = native(id, 0)[0].box;
    return zMax - zMin;
  };
  for (const [id, mm] of [
    ["centre", 0.24],
    ["third", 0.3],
    ["fourth", 0.3],
    ["escape", 0.2],
  ])
    assert.ok(Math.abs(thick(id) - mm) < 2e-3, `${id} ${thick(id)}`);
  const probe = (x, z) =>
    describe(oc, [
      new oc.BRepPrimAPI_MakeBox(
        new oc.gp_Pnt(x - 0.01, -0.01, z - 0.01),
        0.02,
        0.02,
        0.02,
      ).Shape(),
    ]);
  const cannon = native("cannon", 1);
  assert.ok(interference(oc, cannon, probe(0, -2.3)).volume > 7e-6);
  assert.equal(interference(oc, cannon, probe(0, -1.5)).volume, 0);
  assert.ok(
    Math.abs(minimumGap(oc, native("centre", 1), native("plate", 1)) - 0.016) <
      1e-3,
  );
});

test("centre rim crosses above balance, barrel lid and third wheel", () => {
  function interval(id) {
    const { offset, positions } = part(id).pieces[0];
    const xyz = new Float32Array(
      raw.buffer,
      raw.byteOffset + offset,
      positions,
    );
    const z = xyz.filter((_, i) => i % 3 === 2);
    return [Math.min(...z), Math.max(...z)];
  }
  for (const id of ["balance", "lid", "third"]) {
    assert.ok(interval("centre")[0] > interval(id)[1], id);
    assert.ok(part("centre").level > part(id).level);
  }
  assert.ok(part("centre").number < part("lid").number);
  assert.ok(interval("centre")[1] < interval("trainBridge")[0]);
});

test("the train counts give six half-tooth releases per second and a 12:1 hour reduction", async () => {
  const pairs = await loadElmExport("GearExport");
  const ratio = (id) => {
    const p = pairs.find((p) => p.input.id === id);
    return p.input.n / p.output.n;
  };
  assert.equal(ratio("drum"), 132 / 18);
  assert.equal(ratio("centre") * ratio("third"), 60);
  assert.equal(ratio("fourth") * 15 * 2, 360);
  assert.equal(ratio("minute") * ratio("hour"), 12);
  if (report) {
    assert.equal(report.pairs, (parts.length * (parts.length - 1)) / 2);
    assert.equal(report.meshes.length, pairs.length);
    assert.equal(report.poses, (await loadElmExport("MotionExport")).length);
    assert.equal(
      report.clickPoses,
      (await loadElmExport("ClickExport")).length,
    );
    assert.equal(
      report.slipPoses,
      (await loadElmExport("KeylessExport")).slip.length,
    );
    assert.equal(report.windingPoses, 12);
    assert.equal(report.pullPoses, 33);
    assert.equal(report.settingPoses, 32);
  }
});

test("the keyless leaves bend at their free ends and return exactly to rest", () => {
  assert.ok(lift("jumper", 0.53) > lift("jumper", 1) + 0.15);
  for (const id of ["jumper", "yokeSpring"]) {
    const piece = part(id).pieces[0];
    const rest = new Float32Array(
      raw.buffer,
      raw.byteOffset + piece.offset,
      piece.positions,
    );
    const geo = new T.BufferGeometry();
    geo.setAttribute("position", new T.BufferAttribute(rest.slice(), 3));
    geo.setAttribute(
      "normal",
      new T.BufferAttribute(new Float32Array(rest.length), 3),
    );
    bendLeaf(geo, id, id === "jumper" ? 0.53 : 1);
    const pos = geo.attributes.position.array;
    let peak = 0;
    for (let i = 0; i < rest.length; i += 3) {
      if (rest[i + 1] < -8.41) assert.equal(pos[i], rest[i]);
      peak = Math.max(peak, rest[i] - pos[i]);
      assert.equal(pos[i + 2], rest[i + 2]);
    }
    assert.ok(peak > 0.14 && peak < 0.45, id);
    bendLeaf(geo, id, 0);
    assert.deepEqual(pos, rest);
  }
});

test("turning the crown back rides the clutch over one tooth and home", async () => {
  const oc = await initOC();
  const native = loadNative(oc);
  const { slip } = await loadElmExport("KeylessExport");
  const solids = new Map(
    ["clutch", "winding", "plate", "setting", "yoke"].map((id) => [
      id,
      part(id).pieces.map((_, i) => native(id, i)[0].shape),
    ]),
  );
  // The CAD verification sweeps all 33 poses. Here, rest and mid-climb will do.
  assert.ok(slipSweep(oc, solids, [slip[0], slip[16]]).every((c) => c.passed));
  assert.ok(slip[0].clutch === 0 && slip.at(-1).clutch === 0);
  const travel = Math.min(...slip.map((p) => p.clutch));
  assert.ok(travel < -0.23 && travel > -0.26);
  // Without that travel the ramps would pass through each other.
  const stuck = slipSweep(
    oc,
    solids,
    slip.slice(20, 21).map((p) => ({ ...p, clutch: 0 })),
  );
  assert.ok(stuck[0].face > 1e-3);
});

test("the dial rests on the plate and the winding pinion reaches the crown wheel", async () => {
  const native = loadNative(await initOC());
  const box = (id, i) => native(id, i)[0].box;
  const plate = box("plate", 0);
  const near = (a, b) => assert.ok(Math.abs(a - b) < 1e-3, `${a} ${b}`);
  near(plate.zMax - plate.zMin, 2.25);
  near(box("barrelBridge", 0).zMax - plate.zMin, 4.2);
  const dial = Math.max(
    ...part("dial")
      .pieces.map((_, i) => box("dial", i))
      .map((b) => b.zMax),
  );
  assert.ok(dial > plate.zMin);
  // The pinion's leaves stand inside the crown wheel's tooth band.
  assert.ok(box("winding", 0).zMax - box("crownWheel", 0).zMin > 0.2);
});

test("both winding wheels taper to their tooth bands and the crown wheel is deeper", () => {
  for (const id of ["ratchet", "crownWheel"]) {
    const piece = part(id).pieces[0];
    const xyz = new Float32Array(
      raw.buffer,
      raw.byteOffset + piece.offset,
      piece.positions,
    );
    const center = new T.Box3().setFromArray(xyz).getCenter(new T.Vector3());
    const z = [],
      rim = [];
    for (let i = 0; i < xyz.length; i += 3) {
      z.push(xyz[i + 2]);
      if (
        Math.hypot(xyz[i] - center.x, xyz[i + 1] - center.y) >
        (id === "ratchet" ? 6.4 : 4)
      )
        rim.push(xyz[i + 2]);
    }
    assert.ok(
      Math.abs(
        Math.max(...rim) - Math.min(...rim) - (id === "ratchet" ? 0.34 : 1.05),
      ) < 1e-5,
      id,
    );
    assert.ok(Math.abs(Math.max(...z) - Math.max(...rim) - 0.092) < 1e-5, id);
  }
});

test("the click points down at rest and swings up level when winding", async () => {
  const poses = await loadElmExport("ClickExport");
  assert.ok(poses.every((p) => p.ratchet.angle <= 0));
  const { solid } = (await loadElmExport("CadExport")).find(
    (p) => p.id === "click",
  );
  const angles = poses.map((p) => p.click.angle);
  assert.equal(angles[0], 0);
  assert.equal(angles.at(-1), 0);
  assert.ok(Math.abs(solid.rz + (48.75 * Math.PI) / 180) < 1e-9);
  assert.ok(Math.sin(solid.rz) < -0.7);
  assert.ok(Math.abs(Math.max(...angles) + solid.rz) < 0.04);
});

test("the winding wire follows the notch and returns exactly to its socket", async () => {
  const poses = await loadElmExport("ClickExport");
  const ends = (p) => p.spring.segments.flatMap((q) => [q[0], q.at(-1)]);
  const { click } = poses[0];
  const rest = new Float32Array(ends(poses[0]).flat());
  const geo = new T.BufferGeometry();
  geo.setAttribute("position", new T.BufferAttribute(rest.slice(), 3));
  const pos = geo.attributes.position.array;
  for (const pose of poses) {
    bendWire(geo, click, pose.click.angle);
    ends(pose).forEach((q, i) => {
      const error = Math.hypot(pos[3 * i] - q[0], pos[3 * i + 1] - q[1]);
      assert.ok(error < 1e-4, `${i}: ${error}`);
      if (q[2] < 2.9) assert.ok(Math.abs(pos[3 * i] - rest[3 * i]) < 1e-5);
    });
  }
  bendWire(geo, click, 0);
  assert.ok(pos.every((v, i) => Math.abs(v - rest[i]) < 1e-5));
});

test("ratchet impacts are short, distinct and decay without clipping", () => {
  const clip = strikeSample(48000, 0);
  assert.notDeepEqual(clip, strikeSample(48000, 1));
  assert.ok(Math.max(...clip) > 0.2 && clip.every((v) => Math.abs(v) < 1));
  assert.ok(clip.slice(-100).every((v) => Math.abs(v) < 0.0001));
});

test("the crown detent is a fuller sound than the ratchet and pull differs from push", () => {
  const energy = (pcm) => pcm.reduce((sum, v) => sum + v * v, 0);
  const pull = detentSample(48000, true),
    push = detentSample(48000, false);
  assert.notDeepEqual(pull, push);
  for (const clip of [pull, push]) {
    assert.ok(clip.every((v) => Math.abs(v) < 1));
    assert.ok(energy(clip) > 2 * energy(strikeSample(48000, 0)));
    assert.ok(clip.slice(-100).every((v) => Math.abs(v) < 0.001));
  }
});

test("the fixed mainspring has a punched eye, tight outer pack and free span", async () => {
  const { solid } = (await loadElmExport("CadExport")).find(
    (p) => p.id === "spring",
  );
  const { base, tools } = solid.solid;
  assert.equal(base.op, "ribbon");
  assert.equal(tools[0].op, "along-x");
  const radii = base.inner.map(([x, y], i) => {
    const r = Math.hypot(x, y);
    assert.ok(Math.abs(Math.hypot(...base.outer[i]) - r - 0.17) < 1e-6);
    return r;
  });
  const pitches = Array.from(
    { length: 11 },
    (_, i) => radii[36 * (i + 1)] - radii[36 * i],
  );
  assert.ok(pitches.every((t) => t > 0.17));
  assert.ok(Math.max(...pitches) > 1);
  assert.ok(pitches.slice(-7).every((t) => Math.abs(t - 0.185) < 1e-5));
  assert.ok(Math.hypot(...base.outer.at(-1)) > 7.71);
});

test("the anchored click spring is continuous and the collet and terminal clear the working coils", async () => {
  const specs = await loadElmExport("CadExport");
  const spec = (id) => specs.find((p) => p.id === id).solid;
  const wire = spec("clickSpring");
  assert.equal(wire.op, "wire");
  for (let i = 1; i < wire.segments.length; i++)
    assert.deepEqual(wire.segments[i][0], wire.segments[i - 1].at(-1));
  assert.ok(wire.segments[0][0][2] > 3.07);
  assert.ok(wire.segments.at(-1).at(-1)[2] < 2.82);
  const ribbon = spec("hairspring").items[0].solid;
  const radii = ribbon.inner.map(([x, y]) => Math.hypot(x, y));
  assert.ok(radii[0] < 0.67);
  assert.ok(radii.at(-1) > 4.5);
  assert.ok(radii.every((r, i) => !i || r > radii[i - 1]));
});
