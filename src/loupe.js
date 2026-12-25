import * as T from "three";
import { metal } from "./metal";

// The inspection lens lifts the working planes flush, without changing either tooth profile.
export function loupe(root, parts) {
  const hubs = [new T.Group(), new T.Group()];
  root.add(...hubs);
  for (const hub of hubs) {
    const disc = (r, z, h, color, jewelMetalness) => {
      const geo = new T.CylinderGeometry(r, r, h, 80).rotateX(Math.PI / 2);
      geo.computeBoundingBox();
      const finish =
        jewelMetalness == null
          ? metal("washer", null, geo.boundingBox)
          : new T.MeshStandardMaterial({
              color,
              metalness: jewelMetalness,
              roughness: 0.26,
            });
      const piece = new T.Mesh(geo, finish);
      piece.position.z = z + h / 2;
      hub.add(piece);
    };
    disc(1, 0, 0.055, 0x626978);
    disc(0.91, 0.055, 0.032, 0x171923);
    disc(0.82, 0.087, 0.08, 0xe8b85c);
    disc(0.71, 0.167, 0.05, 0x6d153f, 0.29);
    disc(0.64, 0.217, 0.05, 0xc54a81, 0.21);
    disc(0.42, 0.267, 0.04, 0x262430);
    const tip = new T.LatheGeometry(
      [
        [0.33, 0.307],
        [0.33, 0.35],
        [0.32, 0.37],
        [0.3, 0.38],
        [0, 0.38],
      ].map(([r, z]) => new T.Vector2(r, z)),
      80,
    ).rotateX(Math.PI / 2);
    tip.computeBoundingBox();
    hub.add(new T.Mesh(tip, metal("pivot", null, tip.boundingBox)));
  }
  const byId = new Map(parts.map((p) => [p.entry.id, p]));
  return (pair) => {
    for (const h of hubs) h.visible = !!pair;
    if (!pair) return;
    const { a, b, unit, x, y, tilt } = pair;
    const moduleSize = (2 * a.r) / a.n;
    root.rotation.set(tilt, 0, -Math.atan2(b.y - a.y, b.x - a.x));
    root.position.set(-a.x, -a.y, 0).applyQuaternion(root.quaternion);
    root.position.x += (x * moduleSize) / unit - a.r;
    root.position.y += (y * moduleSize) / unit;
    for (const [i, g] of [a, b].entries()) {
      const part = byId.get(g.id);
      const pieces = part.pivot.children[0].children;
      const pinion =
        g.id === "drum" ||
        (["centre", "third", "fourth", "escape", "minute"].includes(g.id) &&
          g.n <= 18);
      const gear = pieces.at(pinion ? -1 : 0);
      const stakedCentre = g.id === "centre" && !pinion;
      for (const p of pieces)
        p.visible = stakedCentre
          ? p !== pieces.at(-1)
          : p === gear || g.id === "drum";
      const box =
        gear.userData.preview?.boundingBox ?? gear.geometry.boundingBox;
      part.top = box.max.z;
      part.depth = box.max.z - box.min.z;
      const hub = hubs[i];
      hub.visible = !stakedCentre;
      if (stakedCentre) continue;
      hub.position.set(g.x, g.y, 0);
      hub.scale.setScalar(
        Math.max(
          Math.min(2.72 * moduleSize, g.r * 0.48),
          {
            drum: 1.29,
            crownWheel: 1.45,
            ratchet: 1.04,
            centre: 0.34,
            third: 0.34,
            fourth: 0.34,
            escape: 0.23,
            minute: 0.37,
            intermediate: 0.38,
            setting: 0.38,
            hour: 1.01,
            cannon: 0.59,
          }[g.id],
        ),
      );
    }
  };
}
