import { minimumGap, trial } from "./cad-lab";
import initOC from "replicad-opencascadejs";
import wasmUrl from "replicad-opencascadejs/wasm?url";
import {
  boundingBox,
  exportStep,
  measureVolume,
  tessellateShape,
} from "../cad/kernel.mjs";

let ocPromise;
const bodies = [];
function getOC() {
  return (ocPromise ??= initOC({
    locateFile: (file) => (file.endsWith(".wasm") ? wasmUrl : file),
  }));
}

function sendMesh(oc, shape, part, piece, job) {
  const { positions, indices } = tessellateShape(oc, shape);
  self.postMessage({ type: "mesh", part, piece, positions, indices, job }, [
    positions.buffer,
    indices.buffer,
  ]);
}

function faceCount(oc, shape) {
  const faces = new oc.TopExp_Explorer(
    shape,
    oc.TopAbs_ShapeEnum.TopAbs_FACE,
    oc.TopAbs_ShapeEnum.TopAbs_SHAPE,
  );
  let count = 0;
  for (; faces.More(); faces.Next()) count++;
  faces.delete();
  return count;
}

// The bake validated these solids and meshed them for the page, so a matching
// fingerprint is enough: only cut or shifted solids need meshing here.
async function open(oc, { url, parts, hash }) {
  const response = await fetch(url);
  if (!response.ok) throw Error("Missing B-rep bundle. Run npm run elm.");
  const packed = await response.arrayBuffer();
  if (self.crypto.subtle) {
    const digest = new Uint8Array(
      await crypto.subtle.digest("SHA-256", packed),
    );
    if (
      Array.from(digest, (b) => b.toString(16).padStart(2, "0")).join("") !==
      hash
    )
      throw Error("B-rep bundle does not match the assembly.");
  }
  const bytes = new Uint8Array(
    await new Response(
      new Blob([packed])
        .stream()
        .pipeThrough(new DecompressionStream("deflate")),
    ).arrayBuffer(),
  );
  let cursor = 0;
  const counts = [];
  const path = "/piece.brep";
  for (const [part, pieces] of parts.entries()) {
    const list = [];
    let faces = 0;
    for (const length of pieces) {
      const shape = new oc.TopoDS_Shape();
      oc.FS.writeFile(path, bytes.subarray(cursor, cursor + length));
      cursor += length;
      const progress = new oc.Message_ProgressRange();
      const ok = oc.BinTools.Read(shape, path, progress);
      progress.delete();
      oc.FS.unlink(path);
      if (!ok || shape.IsNull())
        throw Error("Invalid B-rep in part " + (part + 1));
      list.push({ shape, box: boundingBox(oc, shape) });
      faces += faceCount(oc, shape);
    }
    bodies.push(list);
    counts.push(faces);
  }
  if (cursor !== bytes.length) throw Error("Incomplete B-rep index");
  self.postMessage({ type: "ready", counts });
}

function section(oc, { selected, axis, position, job }) {
  const end = [60, 60, 60];
  end["xyz".indexOf(axis)] = position;
  const tool = new oc.BRepPrimAPI_MakeBox(
    new oc.gp_Pnt(-60, -60, -60),
    new oc.gp_Pnt(...end),
  ).Shape();
  for (const [i, list] of bodies.entries()) {
    if (!selected.includes(i)) continue;
    for (const [j, { box, shape }] of list.entries()) {
      if (box[axis + "Max"] <= position) continue;
      if (box[axis + "Min"] >= position) {
        self.postMessage({ type: "empty", part: i, piece: j, job });
        continue;
      }
      const common = new oc.BRepAlgoAPI_Common(shape, tool);
      if (!common.IsDone()) throw Error("Section failed on part " + (i + 1));
      const cut = common.Shape();
      if (cut.IsNull() || measureVolume(oc, cut) < 1e-10)
        self.postMessage({ type: "empty", part: i, piece: j, job });
      else sendMesh(oc, cut, i, j, job);
      cut.delete();
      common.delete();
    }
  }
  tool.delete();
  self.postMessage({ type: "sectioned", job });
}

function exportPart(oc, part) {
  const step = exportStep(
    oc,
    bodies[part].map((b) => b.shape),
  );
  self.postMessage({ type: "step", part, step }, [step.buffer]);
}

self.onmessage = async ({ data }) => {
  try {
    const oc = await getOC();
    if (data.type === "open") await open(oc, data);
    if (data.type === "measure") {
      const gaps = data.pairs.map(({ key, a, b }) => ({
        key,
        mm: minimumGap(oc, bodies[a], bodies[b]),
      }));
      self.postMessage({ type: "measured", gaps });
    }
    if (data.type === "section") section(oc, data);
    if (data.type === "trial") {
      const { job, part, dz } = data;
      const hits = trial(oc, bodies, part, dz, ({ positions, indices }) =>
        self.postMessage({ type: "overlap", job, positions, indices }, [
          positions.buffer,
          indices.buffer,
        ]),
      );
      self.postMessage({ type: "trial", job, hits });
    }
    if (data.type === "export-step") exportPart(oc, data.part);
  } catch (error) {
    self.postMessage({
      type: "error",
      message: error.message || String(error),
      job: data.job,
    });
  }
};
