// Perspective inspection stage adapted from seiko-7009/src/cad-stage.js.
import * as T from "three";

const areas = {
  train: ["centre", "third", "fourth", "escape", "drum", "lid", "arbor"],
  barrel: [
    "drum",
    "lid",
    "arbor",
    "spring",
    "ratchet",
    "ratchetBolt",
    "click",
    "clickBolt",
    "clickSpring",
    "crownWheel",
    "crownBolt",
  ],
  balance: ["staff", "balance", "hairspring", "index", "regulator"],
  escape: [
    "escape",
    "fork",
    "forkBridge",
    "staff",
    "balance",
    "hairspring",
    "index",
    "regulator",
    "studCarrier",
  ],
  upper: [
    "staff",
    "keeper",
    "cock",
    "upperSeat",
    "upperHole",
    "upperCap",
    "hairspring",
    "index",
    "regulator",
    "studCarrier",
  ],
  lower: [
    "staff",
    "lowerSpring",
    "plate",
    "lowerSeat",
    "lowerHole",
    "lowerCap",
  ],
};

export function housingOnly(id, area) {
  return (
    (area === "upper" && id === "cock") || (area === "lower" && id === "plate")
  );
}

export function inArea(entry, area) {
  if (!area) return true;
  if (area.includes("+")) return area.split("+").includes(entry.id);
  if (area === "keyless")
    return ["Keyless work", "Motion work"].includes(entry.group);
  return areas[area].includes(entry.id);
}

function makeMaterial(mesh) {
  const {
    color,
    metalness,
    userData: { isRuby, surface },
  } = mesh.userData.metal;
  const milled = ["plate", "waves", "nickel"].includes(surface);
  const mat = new T.MeshStandardMaterial({
    color: milled ? 0xe6e8ea : color,
    metalness: milled ? 0.82 : Math.min(0.9, metalness),
    roughness:
      surface === "rubber"
        ? 0.86
        : milled
          ? 0.33
          : isRuby
            ? 0.14
            : surface === "blued"
              ? 0.2
              : 0.3,
    side: isRuby ? T.FrontSide : T.DoubleSide,
    dithering: true,
    vertexColors: milled,
  });
  mat.userData = { milled, isRuby, surface };
  return mat;
}

function outline(mesh, mat) {
  const geo = mesh.geometry;
  const old = mesh.userData.edges;
  if (old?.userData.source === geo) return old;
  if (old) {
    mesh.remove(old);
    old.geometry.dispose();
    old.material.dispose();
  }
  const normals = geo.getAttribute("normal"),
    pos = geo.getAttribute("position");
  const shade = new Float32Array(pos.count * 3);
  const { min, max } = mesh.userData.preview.boundingBox;
  for (let i = 0; i < normals.count; i++) {
    const nz = normals.getZ(i),
      z = pos.getZ(i);
    const depth =
      mat.userData.surface === "plate"
        ? Math.max(0, nz > 0 ? max.z - z : z - min.z)
        : 0;
    shade.fill(
      (0.62 + 0.38 * Math.abs(nz)) / (1 + 1.35 * depth),
      3 * i,
      3 * i + 3,
    );
  }
  geo.setAttribute("color", new T.BufferAttribute(shade, 3));
  const edges = new T.LineSegments(
    new T.EdgesGeometry(geo, 35),
    new T.LineBasicMaterial({
      color: 0x534635,
      depthWrite: false,
      transparent: true,
      opacity: 0.44,
    }),
  );
  edges.raycast = () => {};
  edges.userData.source = geo;
  mesh.add(edges);
  mesh.userData.edges = edges;
  return edges;
}

export function cadMaterial(mesh, selected, transparent, flash) {
  const mat = (mesh.userData.cad ??= makeMaterial(mesh));
  const see = transparent && !selected;
  const highlight = selected && mat.userData.surface !== "rubber";
  if (mat.userData.milled) outline(mesh, mat).visible = !see;
  const blend = see || mat.userData.isRuby;
  mat.depthWrite = !see;
  if (mat.transparent !== blend) {
    mat.transparent = blend;
    mat.needsUpdate = true;
  }
  mat.opacity = see ? 0.28 : mat.userData.isRuby ? 0.73 : 1;
  mat.emissive.setHex(
    flash
      ? 0xe0e6ed
      : highlight
        ? 0x6b4714
        : mat.userData.isRuby
          ? 0x660b33
          : 0,
  );
  mat.emissiveIntensity = flash ? 0.35 * flash : highlight ? 0.45 : 0.18;
  return mat;
}

export class CadStage {
  camera = new T.PerspectiveCamera(34, 1, 0.025, 500);
  target = new T.Vector3();
  constructor(parts) {
    this.parts = parts;
    this.camera.up.set(0, 0, 1);
  }
  aim(state, w, h, zoom, dx, dy, rx, ry) {
    const solo = state.mode === "Part";
    const area = state.area;
    const part = this.parts[state.step - 1];
    const dial =
      area === "lower" || area === "keyless" || (solo && part.entry.level < 0);
    let theta = -1.63 + ry,
      phi = 0.87 + rx;
    let distance = 63 + state.spread * 0.45;
    this.target.set(1.2, 0, 1.25);
    if (solo || area) {
      const box = new T.Box3();
      if (solo) box.copy(part.bounds);
      else
        for (const p of this.parts)
          if (inArea(p.entry, area)) {
            if (housingOnly(p.entry.id, area))
              box.union(
                p.pivot.children[0].children.find(
                  (m) => m.userData.metal.userData.surface === "housing",
                ).userData.preview.boundingBox,
              );
            else if (area === "upper" && p.entry.id === "hairspring")
              box.union(
                p.pivot.children[0].children[3].userData.preview.boundingBox,
              );
            else box.union(p.bounds);
          }
      box.getCenter(this.target);
      const span = Math.max(...box.getSize(new T.Vector3()).toArray());
      distance = span * 2.35 + (solo ? 0 : state.spread * 0.34);
      theta = (solo && part.entry.id === "stem" ? -1.23 : -Math.PI / 2) + ry;
      phi = (dial ? 2.54 : 0.62) + rx;
      if (
        (solo && ["stem", "cannon"].includes(part.entry.id)) ||
        area.includes("+")
      )
        phi = 1.48 + rx;
      if (solo && part.entry.id === "staff") phi = 1.96 + rx;
      if (
        solo &&
        (["fork", "escape"].includes(part.entry.id) ||
          part.entry.id.includes("Bolt"))
      )
        phi = (dial ? Math.PI - 1.06 : 1.06) + rx;
    }
    const camera = this.camera;
    camera.aspect = w / h;
    const range = (distance * Math.max(1, 1.33 / camera.aspect)) / zoom;
    phi = T.MathUtils.clamp(phi, 0.005, Math.PI - 0.005);
    camera.position.set(
      this.target.x + range * Math.sin(phi) * Math.cos(theta),
      this.target.y + range * Math.sin(phi) * Math.sin(theta),
      this.target.z + range * Math.cos(phi),
    );
    camera.lookAt(this.target);
    camera.setViewOffset(w, h, -dx, -dy, w, h);
    return h / (2 * range * Math.tan(T.MathUtils.degToRad(17)));
  }
  render(renderer, scene) {
    const tone = renderer.toneMapping;
    renderer.toneMapping = T.NeutralToneMapping;
    scene.environmentIntensity = 0.74;
    renderer.render(scene, this.camera);
    renderer.toneMapping = tone;
  }
}
