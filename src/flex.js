import * as T from "three";

const tau = 2 * Math.PI;
const smooth = T.MathUtils.smoothstep;

// Recover the unwrapped station so both edges of the ribbon follow one neutral line.
function stations(rest, origin, rig) {
  const { inner, outer, start, curb, active, sweep, bend } = rig;
  const weights = new Float32Array(rest.length);
  for (let i = 0; i < rest.length; i += 3) {
    const x = rest[i] - origin.x,
      y = rest[i + 1] - origin.y;
    const r = Math.hypot(x, y);
    const phi = Math.atan2(y, x) - start;
    const estimate = (sweep * (r - inner)) / (outer - inner);
    const turn = Math.min(
      Math.round((estimate - phi) / tau),
      Math.floor((sweep + 0.005 - phi) / tau),
    );
    const s = T.MathUtils.clamp(phi + turn * tau, 0, sweep);
    const t = Math.min(s / active, 1);
    const regular = inner + ((outer - inner) * s) / sweep;
    const elbow = smooth(s, active - bend, active);
    const radius =
      regular + elbow * (curb - inner - ((outer - inner) * active) / sweep);
    // Roll off through the outer bend, not at the last regular coil. The free
    // terminal can traverse the curb gap but the stud end stays seated.
    const free = 1 - smooth(radius, curb - 1.15, curb);
    const play =
      smooth(s, active - bend, active) * (1 - smooth(s, active, active + 0.36));
    weights[i] = 1 - t * t;
    weights[i + 1] = ((2 * t) / active) * free * smooth(s, 0, tau);
    weights[i + 2] = (0.044 * play) / (r * T.MathUtils.degToRad(320));
  }
  return weights;
}

export function flex(mesh, origin, angle, rig) {
  const data = mesh.geometry.userData;
  if (data.flex === angle) return;
  data.flex = angle;
  const { position, normal } = mesh.geometry.attributes;
  const rest = (data.rest ??= position.array.slice());
  const restNormal = (data.restNormal ??= normal.array.slice());
  if (angle === 0) {
    position.array.set(rest);
    normal.array.set(restNormal);
  } else {
    const weights = (data.weights ??= stations(rest, origin, rig));
    for (let i = 0; i < rest.length; i += 3) {
      const x = rest[i] - origin.x,
        y = rest[i + 1] - origin.y;
      const a = angle * weights[i];
      const c = Math.cos(a),
        s = Math.sin(a);
      // The local change in winding angle is balanced by a change in radius.
      const scale = 1 / (1 - angle * weights[i + 1]) + angle * weights[i + 2];
      position.setXY(
        i / 3,
        origin.x + scale * (c * x - s * y),
        origin.y + scale * (s * x + c * y),
      );
      normal.setXY(
        i / 3,
        c * restNormal[i] - s * restNormal[i + 1],
        s * restNormal[i] + c * restNormal[i + 1],
      );
    }
  }
  position.needsUpdate = true;
  normal.needsUpdate = true;
}
