import { apart, measureVolume, tessellateShape } from "../cad/kernel.mjs";

export function minimumGap(oc, first, second) {
  let gap = Infinity;
  for (const a of first)
    for (const b of second) {
      const distance = new oc.BRepExtrema_DistShapeShape(a.shape, b.shape);
      try {
        if (!distance.IsDone()) throw Error("Distance calculation failed");
        gap = Math.min(gap, distance.Value());
      } finally {
        distance.delete();
      }
    }
  if (!Number.isFinite(gap)) throw Error("No measurable shapes");
  return gap;
}

// The lab is a reversible translation of one retained assembly. Keep the
// original shapes for subsequent sections, trials and nominal STEP exports.
export function trial(oc, bodies, part, dz, emit) {
  const transform = new oc.gp_Trsf();
  const vector = new oc.gp_Vec(0, 0, dz);
  transform.SetTranslationPart(vector);
  vector.delete();
  const hits = [];
  try {
    for (const { shape, box } of bodies[part]) {
      const moved = { ...box, zMin: box.zMin + dz, zMax: box.zMax + dz };
      const move = new oc.BRepBuilderAPI_Transform(shape, transform, false);
      const shifted = move.Shape();
      move.delete();
      try {
        for (const [i, list] of bodies.entries()) {
          if (i === part) continue;
          for (const other of list) {
            if (apart(moved, other.box)) continue;
            const common = new oc.BRepAlgoAPI_Common(shifted, other.shape);
            let overlap;
            try {
              if (!common.IsDone())
                throw Error("Intersection failed on part " + (i + 1));
              overlap = common.Shape();
              const volume = overlap.IsNull()
                ? 0
                : Math.abs(measureVolume(oc, overlap));
              if (!Number.isFinite(volume))
                throw Error("Invalid intersection volume");
              if (volume <= 1e-5) continue;
              hits.push({ part: i, volume });
              emit(tessellateShape(oc, overlap));
            } finally {
              overlap?.delete();
              common.delete();
            }
          }
        }
      } finally {
        shifted.delete();
      }
    }
  } finally {
    transform.delete();
  }
  return hits;
}
