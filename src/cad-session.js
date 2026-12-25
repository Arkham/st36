import * as T from "three";
import { inArea } from "./cad-stage";
import { smoothNormals } from "./normals";

export function geometry(positions, indices) {
  const geo = new T.BufferGeometry();
  geo.setAttribute("position", new T.BufferAttribute(positions, 3));
  geo.setIndex(new T.BufferAttribute(indices, 1));
  geo.setAttribute(
    "normal",
    new T.BufferAttribute(smoothNormals(positions, indices), 3),
  );
  geo.computeBoundingBox();
  return geo;
}

export function cadSession(app, parts, meta, schedule, root) {
  let worker,
    ready = false,
    job = 0,
    key = "",
    status = "Open CASCADE · loading",
    exact = false;
  const appPairs = [
    "staff+upperCap",
    "staff+lowerCap",
    "staff+upperHole",
    "staff+lowerHole",
    "winding+crownWheel",
    "clutch+setting",
  ].map((key) => {
    const [a, b] = key
      .split("+")
      .map((id) => parts.findIndex((p) => p.entry.id === id));
    return { key, a, b };
  });
  const intersections = new T.Group();
  root.add(intersections);
  const red = new T.MeshBasicMaterial({
    color: 0xff2828,
    side: T.DoubleSide,
    depthTest: false,
    depthWrite: false,
    transparent: true,
  });
  let gaps = [],
    counts = [],
    pending = false;
  const meshes = parts.map((p) => p.pivot.children[0].children);
  const update = (message, busy = false) => {
    pending = busy;
    status = message;
    app.ports.cadStatus.send({
      message: status,
      ready: ready && !busy,
      counts,
      gaps,
    });
  };
  const normal = () =>
    update(
      "Open CASCADE · " +
        counts.reduce((sum, n) => sum + n, 0).toLocaleString() +
        " faces",
    );
  function handle({ data: m }) {
    if (m.job && m.job !== job) return;
    switch (m.type) {
      case "ready":
        ready = true;
        counts = m.counts;
        normal();
        schedule();
        worker.postMessage({ type: "measure", pairs: appPairs });
        break;
      case "measured":
        gaps = m.gaps;
        update(status, pending);
        schedule();
        break;
      case "sectioned":
        exact = true;
        update("Open CASCADE · solid section");
        schedule();
        break;
      case "overlap": {
        const mesh = new T.Mesh(geometry(m.positions, m.indices), red);
        mesh.renderOrder = 10;
        intersections.add(mesh);
        break;
      }
      case "trial": {
        const hits = m.hits.map(
          ({ part, volume }) =>
            parts[part].entry.name + " · " + volume.toPrecision(4) + " mm³",
        );
        intersections.visible = true;
        update(
          hits.length
            ? "Overlap: " + hits.join("; ")
            : "Clear · " + (parts.length - 1) + " components checked",
        );
        schedule();
        break;
      }
      case "error":
        update("CAD: " + m.message);
        break;
      case "empty":
        meshes[m.part][m.piece].userData.section = null;
        break;
      case "mesh": {
        meshes[m.part][m.piece].userData.section = geometry(
          m.positions,
          m.indices,
        );
        break;
      }
      case "step": {
        const link = document.createElement("a");
        link.href = URL.createObjectURL(
          new Blob([m.step], { type: "application/step" }),
        );
        link.download = `ST36-${parts[m.part].entry.id}.step`;
        link.click();
        setTimeout(() => URL.revokeObjectURL(link.href), 30000);
        normal();
        break;
      }
    }
  }
  function clearSection() {
    job++;
    exact = false;
    intersections.visible = false;
    for (const m of intersections.children) m.geometry.dispose();
    intersections.clear();
    for (const m of meshes.flat()) {
      m.userData.section?.dispose();
      delete m.userData.section;
    }
    if (ready) normal();
  }
  function sync(state) {
    const next =
      state.tab === "CAD"
        ? state.cadPage === "Lab"
          ? "lab:" + state.probe + ":" + state.shift
          : `${state.mode}:${state.step}:${state.section}:${state.cut}:${state.area}`
        : "";
    if (key !== next) {
      clearSection();
      key = next;
    }
    if (!key || worker) return;
    worker = new Worker(new URL("./cad-worker.js", import.meta.url), {
      type: "module",
    });
    worker.onmessage = handle;
    worker.onerror = (e) => update("CAD: " + e.message);
    worker.postMessage({
      type: "open",
      url: new URL("./cad-nominal.brep", document.baseURI).href,
      hash: meta.brepHash,
      parts: meta.parts.map((p) => p.pieces.map((piece) => piece.bytes)),
    });
  }
  app.ports.cadCommand.subscribe(({ action, state }) => {
    if (!ready) return;
    const part = state.mode === "Part" ? state.step - 1 : -1;
    if (action === "export-step") {
      update("Writing STEP…", true);
      worker.postMessage({ type: action, part });
      return;
    }
    clearSection();
    if (action === "trial") {
      update("Checking intersections…", true);
      worker.postMessage({
        type: "trial",
        job,
        part: parts.findIndex((p) => p.entry.id === state.probe),
        dz: state.shift / 1000,
      });
      schedule();
      return;
    }
    update("Cutting solids…", true);
    const axis = state.section.toLowerCase();
    worker.postMessage({
      type: "section",
      selected:
        part === -1
          ? parts.flatMap(({ entry }, i) =>
              inArea(entry, state.area) ? [i] : [],
            )
          : [part],
      axis,
      position: state.cut,
      job,
    });
  });
  return {
    sync,
    get exact() {
      return exact;
    },
    display(mesh, cad) {
      const data = mesh.userData;
      const cut = cad && exact ? data.section : undefined;
      mesh.geometry = cut ?? data.preview;
      if (cut === null) mesh.visible = false;
    },
  };
}
