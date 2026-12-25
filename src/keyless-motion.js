// Cantilever travel (mm) fitted to the 0.22 mm post and the two scallops
// in Keyless.jumperPlate. The crest is just past halfway through the pull.
const cam = [
  0, 0, 0, 0, 0, 0.006, 0.024, 0.042, 0.06, 0.078, 0.096, 0.112, 0.13, 0.144,
  0.158, 0.168, 0.174, 0.178, 0.176, 0.17, 0.158, 0.14, 0.114, 0.078, 0.028, 0,
  0, 0, 0, 0, 0, 0, 0,
];

export function lift(id, pull) {
  if (id === "yokeSpring") return 0.333 * pull;
  const t = pull * (cam.length - 1);
  const i = Math.min(Math.floor(t), cam.length - 2);
  return cam[i] + (cam[i + 1] - cam[i]) * (t - i);
}

// As in seiko-7009's service motion, the fixed end stays seated. Continue
// the tip tangent through the rigid head so the pockets keep their shape.
function weight(id, x, y) {
  const jumper = id === "jumper";
  if (x < (jumper ? 11.9 : 11.7)) return [0, 0];
  const length = jumper ? 6.5 : 3.86;
  const reach = Math.max(0, y + (jumper ? 3.3 : 8.41));
  const t = Math.min(1, reach / length);
  const scale = jumper ? 1 / (1 + (1.5 * 1.5) / length) : 1;
  const travel =
    (t * t * (3 - t)) / 2 + (Math.max(0, reach - length) * 1.5) / length;
  const slope = (1.5 * t * (2 - t)) / length;
  return [-scale * travel, scale * slope * (x - (jumper ? 13.11 : 12.1))];
}

export function posedLeaf(id, solid, pull) {
  if (solid.op === "cut")
    return { ...solid, base: posedLeaf(id, solid.base, pull) };
  const amount = lift(id, pull);
  const point = ([x, y]) => {
    const [dx, dy] = weight(id, x, y);
    return [x + amount * dx, y + amount * dy];
  };
  return {
    ...solid,
    loops: solid.loops.map((loop) => loop.map((segment) => segment.map(point))),
  };
}

export function bendLeaf(geo, id, pull) {
  const data = geo.userData;
  if ((data.pull ?? 0) === pull) return;
  const { position, normal } = geo.attributes;
  if (!data.rest) {
    data.rest = position.array.slice();
    data.restNormals = normal.array.slice();
    data.weights = new Float32Array(2 * position.count);
    for (let i = 0; i < position.count; i++)
      data.weights.set(weight(id, position.getX(i), position.getY(i)), 2 * i);
  }
  const amount = lift(id, pull);
  for (let i = 0; i < position.count; i++) {
    position.setXY(
      i,
      data.rest[3 * i] + amount * data.weights[2 * i],
      data.rest[3 * i + 1] + amount * data.weights[2 * i + 1],
    );
  }
  data.pull = pull;
  position.needsUpdate = true;
  if (pull) geo.computeVertexNormals();
  else {
    normal.array.set(data.restNormals);
    normal.needsUpdate = true;
  }
  geo.computeBoundingSphere();
}
