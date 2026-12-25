import * as T from "three";
import { loupe } from "./loupe";
import { packRibbon } from "./spring-pack";
import { flex } from "./flex";
import { bendLeaf } from "./keyless-motion";
import { bendWire, ratchetSound } from "./ratchet";
import { cadSession, geometry } from "./cad-session";
import { CadStage, cadMaterial, inArea, housingOnly } from "./cad-stage";
import { lightStudio, metal } from "./metal";
import { finishes } from "./finishes";
import { prepareContactPass } from "./contact";
import { register, comparison } from "./photo-overlay";
import { unpackMeshes } from "../cad/mesh-pack.mjs";
import "./chrome";

const dialWorks = "Dial-side works";

function assemblyLayer({ group, id }) {
  if (group === "Dial & hands") return id.endsWith("Hand") ? "Hands" : "Dial";
  if (group === "Motion work" || group === "Keyless work") return dialWorks;
  return id === "escape" ? "Escapement" : group;
}

const describe = ({ pieces, ...entry }) => {
  const [min, max] = entry.bounds;
  return {
    ...entry,
    layer: assemblyLayer(entry),
    finish: finishes[entry.id][0],
    volume: pieces.reduce((total, p) => total + p.volume, 0).toFixed(3),
    solids: pieces.length,
    dimensions: max.map((v, i) => (v - min[i]).toFixed(1)).join("×"),
  };
};

async function loadMeshes(meta, progress) {
  // The address changes with the data, so an old copy never meets a new layout.
  const res = await fetch("./cad-nominal.bin?" + meta.dataHash.slice(0, 12));
  if (!res.ok) throw Error("CAD meshes: " + res.status);
  let received = 0;
  const counted = new TransformStream({
    transform(chunk, out) {
      received += chunk.length;
      progress(received / meta.size);
      out.enqueue(chunk);
    },
  });
  const bytes = await new Response(
    res.body
      .pipeThrough(counted)
      .pipeThrough(new DecompressionStream("deflate")),
  ).arrayBuffer();
  return unpackMeshes(
    new Uint8Array(bytes),
    meta.parts.flatMap((p) => p.pieces),
  );
}

function buildPart(entry, pieces, buffer) {
  const pivot = new T.Group(),
    model = new T.Group();
  pivot.add(model);
  const box = new T.Box3(),
    center = new T.Vector3();
  for (const [piece, part] of pieces.entries()) {
    const { offset, positions, indices, color } = part;
    const geo = geometry(
      new Float32Array(buffer, offset, positions),
      new Uint32Array(buffer, offset + 4 * positions, indices),
    );
    box.union(geo.boundingBox);
    const mesh = new T.Mesh(
      geo,
      metal(entry.id, color, geo.boundingBox, piece, entry.turnings),
    );
    mesh.userData.preview = geo;
    mesh.userData.part = entry;
    mesh.userData.metal = mesh.material;
    mesh.userData.illustration = new T.MeshStandardMaterial({
      color: mesh.material.userData.isRuby ? 0xffa1b6 : mesh.material.color,
      roughness: 0.93,
      metalness: 0.04,
    });
    model.add(mesh);
  }
  box.getCenter(center);
  model.position.copy(center).negate();
  const size = Math.max(...box.getSize(new T.Vector3()).toArray());
  return { entry, pivot, center, bounds: box, size };
}

// Elm starts before the meshes arrive. Its latest message waits for the stage.
function latest(port) {
  let value, listener;
  port.subscribe((next) => {
    value = next;
    listener?.(next);
  });
  return {
    subscribe(next) {
      queueMicrotask(() => {
        listener = next;
        if (value !== undefined) next(value);
      });
    },
  };
}

async function boot() {
  const meta = await fetch("./cad-nominal.json").then((r) => r.json());
  const entries = meta.parts.map(describe);
  const currentTab = () =>
    new URL(location.href).searchParams.get("tab") ?? "dial";
  const app = window.Elm.Main.init({
    node: document.getElementById("app"),
    flags: {
      parts: entries,
      tab: currentTab(),
      report: meta.report,
    },
  });
  const render = latest(app.ports.render),
    animate = latest(app.ports.animate);
  app.ports.pushTab.subscribe((tab) => {
    const url = new URL(location.href);
    url.searchParams.set("tab", tab);
    history.pushState(null, "", url);
  });
  window.addEventListener("popstate", () =>
    app.ports.popTab.send(currentTab()),
  );
  const loader = document.createElement("progress");
  loader.className = "loader";
  loader.setAttribute("aria-label", "Loading the movement");
  document.querySelector("#viewport").append(loader);
  const [buffer, studio] = await Promise.all([
    loadMeshes(meta, (part) => {
      loader.value = Math.min(1, part);
    }),
    createStudio(),
  ]);
  const parts = entries.map((entry, i) =>
    buildPart(entry, meta.parts[i].pieces, buffer),
  );
  await stage(app, parts, meta, studio, { render, animate });
  loader.remove();
  findStep(app).catch(console.warn);
}

// Too big for git, so not every copy has it. A cold server can take seconds to
// answer, so nothing waits for this. Vite answers a miss with a page.
async function findStep(app) {
  const { ok, headers } = await fetch("./st-36.step", { method: "HEAD" });
  app.ports.stepFound.send(ok && !/html/.test(headers.get("content-type")));
}

async function createStudio() {
  // Paint the controls before generating the environment map during the download.
  await new Promise((resolve) =>
    requestAnimationFrame(() => setTimeout(resolve, 0)),
  );
  const renderer = new T.WebGLRenderer({ antialias: true, alpha: true });
  renderer.setPixelRatio(Math.min(2, Math.max(1.25, devicePixelRatio)));
  const scene = new T.Scene();
  return { renderer, scene, light: lightStudio(scene, renderer) };
}

async function stage(app, parts, meta, studio, { render, animate }) {
  const host = document.querySelector("#viewport"),
    labels = document.querySelector("#labels");
  const { renderer, scene, light } = studio;
  const camera = new T.OrthographicCamera(),
    root = new T.Group();
  scene.add(root);
  parts.forEach((p) => root.add(p.pivot));
  const finish = await prepareContactPass(renderer, scene, camera);
  host.append(renderer.domElement);
  const inspection = new CadStage(parts);
  const compare = comparison(renderer, schedule);
  const mark = document.createElement("div");
  mark.className = "cycle-overlay";
  host.append(mark);
  const tags = [
    "Balance wheel",
    "Hairspring",
    "Roller jewel",
    "Pallet fork",
    "Escape wheel",
  ].map((name, i) => {
    const tag = document.createElement("div");
    tag.className = "bench-tag";
    const leader = document.createElement("div"),
      caption = document.createElement("span");
    leader.className = "leader";
    caption.className = i < 2 ? "tag-left" : "tag-right";
    caption.textContent = name;
    tag.append(leader, caption);
    mark.append(tag);
    return tag;
  });
  function pivotAt(mesh, axis, angle) {
    mesh.rotation.z = angle;
    mesh.position
      .set(axis.x, axis.y, 0)
      .applyQuaternion(mesh.quaternion)
      .negate();
    mesh.position.x += axis.x;
    mesh.position.y += axis.y;
  }
  const sound = ratchetSound();
  let frame;
  animate.subscribe((value) => {
    frame = value;
    schedule();
  });
  const session = cadSession(app, parts, meta, schedule, root);
  const inspect = loupe(root, parts);
  const ray = new T.Raycaster();
  let state,
    zoom = 1,
    dx = 0,
    dy = 0,
    rx = 0,
    ry = 0,
    width,
    height,
    drag,
    pending = false;
  const isolatedGroup = (s) =>
    s?.tab === "Back" &&
    ["Balance", "Barrel"].includes(s.selection) &&
    parts.every(
      ({ entry }) =>
        entry.layer === s.selection || s.hidden.includes(entry.layer),
    )
      ? s.selection
      : null;
  const reducedMotion = matchMedia("(prefers-reduced-motion: reduce)");
  const assembly = (s) =>
    s && !s.mode && (s.tab === "Dial" || s.tab === "Back");
  const operable = (s) =>
    assembly(s) ||
    (s?.tab === "CAD" &&
      !s.mode &&
      s.cadPage !== "Lab" &&
      s.control !== "Cycle" &&
      s.section === "Off" &&
      !s.spread);
  const unlock = () => {
    if (state?.audible && operable(state)) sound.unlock();
  };
  for (const gesture of ["pointerdown", "pointerup", "keydown", "wheel"])
    window.addEventListener(gesture, unlock, { passive: true, capture: true });
  const movable = (s) =>
    s &&
    s.tab !== "Overlay" &&
    s.mode !== "Sequence" &&
    !(s.tab === "Exploded" && !s.mode);
  let turning = null,
    draggedSide = null,
    sideOffset = false,
    lastScale = 0,
    lastLift = 0;
  function aim(next) {
    turning = null;
    if (
      !lastScale ||
      next.tab === "Meshing" ||
      next.tab === "CAD" ||
      state?.tab === "CAD" ||
      reducedMotion.matches ||
      !movable(state) ||
      !movable(next)
    )
      return;
    turning = {
      start: performance.now(),
      rotation: root.quaternion.clone(),
      position: root.position.clone(),
      scale: lastScale,
      lift: lastLift,
    };
  }
  function draw() {
    pending = false;
    if (!state || !width || !height || !frame) return;
    sound.sync(frame, state.audible && operable(state));
    if (state.mode === "Sequence") {
      const tall = width < height;
      const w = tall ? width : Math.floor(width / 2),
        h = tall ? Math.floor(height / 2) : height;
      renderView(
        w,
        h,
        { x: 0, y: tall ? height - h : 0, width: w, height: h },
        true,
      );
      renderView(
        w,
        h,
        { x: tall ? 0 : width - w, y: 0, width: w, height: h },
        false,
      );
    } else renderView(width, height, null, false);
  }
  const dialSide = ({ group, id }) =>
    ["Dial & hands", "Motion work", "Keyless work"].includes(group) ||
    id.startsWith("lower");
  // The jewel carriers stay with the assembled movement and the CAD tab.
  const displayed = (p) => !/^(upper|lower)Seat$/.test(p.entry.id);
  function renderView(w, h, rect, isolated) {
    const { tab, mode, step, reverse } = state;
    const selected =
      mode === "Sequence"
        ? parts.slice(step - 1, state.through).filter(displayed)
        : [parts[step - 1]];
    const active = selected[0];
    const diameter = active.bounds.max.x - active.bounds.min.x;
    const screwGroup = selected.length > 1 && active.entry.id.includes("Bolt");
    const spacing = screwGroup ? 1.28 * diameter : 0;
    const groupWidth = diameter + spacing * (selected.length - 1);
    const separation = state.spread / 100;
    const stack = mode === "Stack";
    const solo = mode === "Part" || isolated,
      sequence = mode === "Sequence" && !isolated;
    const pairView = tab === "Meshing";
    const { a, b, cycles } = state.pair;
    const moduleSize = (2 * a.r) / a.n;
    const bench = tab === "Escapement",
      cad = tab === "CAD";
    const showTerminals = bench || (cad && state.area === "balance");
    const running =
      stack ||
      bench ||
      assembly(state) ||
      (cad &&
        (state.control === "Cycle" ||
          (state.control === "Crown" && operable(state))));
    const { pose, controls } = frame;
    const focus = bench
      ? {
          "Full assembly": [{ x: -6.18, y: -8.3 }, 21],
          "Pallet stones": [{ x: -9.1, y: -5.5 }, 8.6],
          "Balance complete": [pose.balance, 18.2],
          Hairspring: [pose.balance, 13.1],
          "Roller jewel": [{ x: -5.52, y: -8.68 }, 5.7],
        }[state.lens]
      : null;
    renderer.clippingPlanes = [];
    const openBarrel = assembly(state) && state.selection === "Barrel";
    const tray = !mode && tab === "Exploded",
      overlay = !mode && tab === "Overlay";
    const dial = mode ? dialSide(active.entry) : tab === "Dial";
    const flip = (dial !== reverse) !== (assembly(state) && sideOffset);
    const elapsed = turning ? (performance.now() - turning.start) * 0.001 : 1;
    // Let the last specular highlights settle without snapping to the target.
    const ease =
      Math.exp(-9 * elapsed) * (1 - T.MathUtils.smoothstep(elapsed, 0.4, 0.73));
    if (ease) schedule();
    else turning = null;
    let file;
    let visible = () => true;
    const mobile = w <= 640;
    const shelf = parts.filter(displayed);
    const columns = mobile
      ? Math.min(6, Math.max(3, Math.floor(w / 84)))
      : Math.min(
          15,
          Math.max(5, Math.round(Math.sqrt(((shelf.length * w) / h) * 0.94))),
        );
    const rows = Math.ceil(shelf.length / columns),
      cw = w / columns,
      ch = h / rows;
    const lift = state.spread * (cad ? 0.014 : 0.043);
    const tilt = w > h ? -0.74 : -1.18;
    const span = (lift * 20 + 7) * Math.sin(2.12);
    const group = isolatedGroup(state);
    let scale = group
      ? (zoom * Math.min(w, h)) / (group === "Balance" ? 20.4 : 19.6)
      : pairView
        ? state.pair.unit / moduleSize
        : bench
          ? zoom * Math.min(w / focus[1], h / (focus[1] * 0.8))
          : cad && !solo
            ? (zoom * Math.min(w / 47, h / 43)) / (1 + separation * 0.42)
            : stack
              ? zoom *
                Math.min(
                  w / (39 + span * Math.cos(tilt)),
                  h / (37 - span * Math.sin(tilt)),
                )
              : tray
                ? 1
                : solo
                  ? zoom *
                    Math.min(
                      (Math.min(w, h) * 0.69) / active.size,
                      (0.86 * w) / groupWidth,
                    )
                  : Math.min(w / (assembly(state) ? 48 : 46), h / 40) * zoom;
    let liftZ = stack || (cad && !solo && state.section === "Off") ? lift : 0;
    if (turning) {
      liftZ = T.MathUtils.lerp(liftZ, turning.lift, ease);
      scale = T.MathUtils.lerp(scale, turning.scale, ease);
    }
    lastLift = liftZ;
    lastScale = scale;
    camera.position.set(0, 0, 100);
    camera.rotation.set(0, 0, 0);
    camera.near = 0.1;
    camera.far = 5000;
    camera.left = (-w / 2 - dx) / scale;
    camera.right = (w / 2 - dx) / scale;
    camera.top = (h / 2 + dy) / scale;
    camera.bottom = (-h / 2 + dy) / scale;
    camera.updateProjectionMatrix();
    root.rotation.set(rx, ry, 0);
    root.position.set(solo || tray ? 0 : -2.6, 0, 0);
    inspect(pairView ? state.pair : null);
    if (cad) {
      root.rotation.set(0, 0, 0);
      root.position.setScalar(0);
      lastScale = inspection.aim(state, w, h, zoom, dx, dy, rx, ry);
      visible = (p) => inArea(p, state.area);
    } else if (pairView) {
      visible = (p) => p.id === a.id || p.id === b.id;
    } else if (bench) {
      const angle = Math.atan2(
        pose.escape.y - pose.balance.y,
        pose.escape.x - pose.balance.x,
      );
      if (reverse) root.rotateX(Math.PI);
      root.rotateZ(-angle + 0.04);
      root.position
        .set(-focus[0].x, -focus[0].y, -1.1)
        .applyQuaternion(root.quaternion);
      visible = (p) =>
        [
          "fork",
          "escape",
          "staff",
          "balance",
          "hairspring",
          "studCarrier",
          "index",
          "regulator",
        ].includes(p.id) &&
        (state.lens !== "Balance complete" ||
          !["fork", "escape"].includes(p.id)) &&
        (!["Roller jewel", "Pallet stones"].includes(state.lens) ||
          ![
            "balance",
            "hairspring",
            "index",
            "regulator",
            "studCarrier",
          ].includes(p.id));
    } else if (stack) {
      root.position.setScalar(0);
      root.rotateZ(tilt).rotateY(2.12).rotateZ(Math.PI);
      if (reverse) root.rotateX(Math.PI);
      root.translateZ(-liftZ - 1.35);
    } else if (overlay) {
      root.rotation.set(0, 0, 0);
      root.position.setScalar(0);
      ({ visible, file } = register(camera, state, w, h, zoom, dx, dy));
    } else if (!tray && !solo) {
      if (flip) root.rotateX(Math.PI);
      if (group) {
        const center = group === "Balance" ? pose.balance : frame.drum;
        root.position
          .set(-center.x - (group === "Balance" ? 1.55 : 0), -center.y, -1.4)
          .applyQuaternion(root.quaternion);
      }
      visible = (p) =>
        sequence
          ? p.number >= step
          : !state.hidden.includes(p.layer) && !state.peeled.includes(p.layer);
    }
    if (turning) {
      root.quaternion.slerp(turning.rotation, ease);
      root.position.lerp(turning.position, ease);
    }
    if (cad && state.section !== "Off" && !session.exact) {
      const axis = state.section.toLowerCase();
      const normal = new T.Vector3();
      normal[axis] = -1;
      root.updateMatrix();
      renderer.clippingPlanes = [
        new T.Plane(normal, state.cut).applyMatrix4(root.matrix),
      ];
    }
    if (tray) {
      root.rotation.set(0, 0, 0);
      labels.style.gridTemplateColumns = `repeat(${columns},1fr)`;
      labels.style.gridTemplateRows = `repeat(${rows},1fr)`;
      camera.position.z = 1500;
    } else if (labels.style.gridTemplateColumns) {
      labels.style.gridTemplateColumns = "";
      labels.style.gridTemplateRows = "";
    }
    const spins = {
      secondsHand: frame.secondsHand,
      fourth: frame.seconds,
      minuteHand: frame.minutes,
      cannon: frame.minutes,
      centre: frame.centre,
      lever: controls.lever,
      settingBolt: controls.lever,
      yoke: controls.yoke,
      hourHand: frame.hours,
      hour: frame.hours,
      minute: frame.idler,
      intermediate: frame.intermediate,
      setting: frame.setting,
      third: frame.third,
      drum: frame.drum,
      arbor: frame.arbor,
      spring: frame.arbor,
      click: frame.click,
      ratchet: frame.arbor,
      ratchetBolt: frame.arbor,
      crownWheel: frame.crownWheel,
      lid: frame.drum,
      staff: pose.balance,
      balance: pose.balance,
      escape: pose.escape,
      fork: pose.fork,
    };
    for (const p of parts) {
      const { pivot, entry, size, center } = p;
      const chosen = selected.includes(p);
      pivot.visible = solo
        ? chosen
        : visible(entry) &&
          !((tray || sequence) && !displayed(p)) &&
          !(
            assembly(state) &&
            state.selection === dialWorks &&
            controls.bare &&
            ["jumper", "jumperBolt"].includes(entry.id)
          );
      if (!pivot.visible) continue;
      pivot.position.copy(center);
      const moved = cad && state.cadPage === "Lab" && state.probe === entry.id;
      if (moved) pivot.position.z += state.shift / 1000;
      pivot.rotation.set(0, 0, 0);
      pivot.scale.setScalar(1);
      if (tray) {
        const i = shelf.indexOf(p);
        const x = ((i % columns) + 0.5) * cw - w / 2,
          y = h / 2 - (Math.floor(i / columns) + 0.5) * ch + 10;
        pivot.position.set(x, y, 0);
        pivot.rotation.set(-0.42 + (dialSide(entry) ? Math.PI : 0), 0.12, 0);
        if (entry.id.includes("Bolt")) pivot.rotation.x = -0.81;
        const diameter = Math.min(cw * 0.79, (ch - 22) * 0.91);
        pivot.scale.setScalar(
          (diameter * (0.36 + 0.64 * Math.min(1, Math.sqrt(size / 19)))) / size,
        );
      } else if (solo && !cad) {
        pivot.position.setScalar(0);
        pivot.rotation.x = flip ? Math.PI : 0;
        if (entry.id === "staff") pivot.rotateY(1.94);
        if (entry.id === "cannon") pivot.rotateY(-1.32).rotateZ(Math.PI / 2);
        if (entry.id === "balance") pivot.rotateX(-0.45);
        if (screwGroup) {
          pivot.position.x =
            (selected.indexOf(p) - (selected.length - 1) / 2) * spacing;
          pivot.rotateX(-1.06);
        } else if (selected.length > 1) {
          // Preserve the jewel's depth in its carrier, including on the dial side.
          pivot.position
            .copy(center)
            .sub(active.center)
            .applyQuaternion(pivot.quaternion);
        } else if (entry.id.includes("Bolt")) pivot.rotateY(1.06);
        if (entry.id === "fork" || entry.id === "escape") pivot.rotateX(-0.83);
      }
      if (pairView) {
        const thickness = Math.min(1, (1.4 * moduleSize) / p.depth);
        pivot.scale.z = thickness;
        pivot.position.z = (center.z - p.top) * thickness;
        const g = entry.id === a.id ? a : b;
        const joint = new T.Vector3(g.x, g.y, 0);
        pivot.rotation.z = ((g === a ? 1 : -1) * cycles * 2 * Math.PI) / g.n;
        pivot.position.sub(joint).applyQuaternion(pivot.quaternion).add(joint);
      }
      if (running) {
        const spin = spins[entry.id];
        if (["stem", "clutch", "winding"].includes(entry.id)) {
          const axis = new T.Vector3(center.x, 0, controls.stemZ);
          pivot.rotation.x =
            entry.id === "winding" ? controls.wind : controls.turn;
          pivot.position.sub(axis).applyQuaternion(pivot.quaternion).add(axis);
          if (entry.id === "clutch") pivot.position.x += controls.clutch;
          else if (entry.id !== "winding") pivot.position.x += controls.slide;
        }
        if (spin) {
          const joint = new T.Vector3(spin.x, spin.y, 0);
          pivot.rotation.z = spin.angle;
          pivot.position
            .sub(joint)
            .applyQuaternion(pivot.quaternion)
            .add(joint);
        }
      }
      // Separate along the assembly axis after rotating around the working joints.
      pivot.position.z += entry.level * liftZ;
      const highlight = sequence && chosen;
      pivot.children[0].children.forEach((mesh, i) => {
        const stud = entry.id === "hairspring" && i >= 3;
        if (!pairView)
          mesh.visible =
            !showTerminals ||
            (entry.id !== "studCarrier" &&
              entry.id !== "index" &&
              (entry.id !== "regulator" ||
                mesh.userData.metal.userData.surface === "pivot"));
        if (
          cad &&
          (state.area === "upper" || state.area === "lower") &&
          entry.id === "staff"
        )
          mesh.visible = i === 0;
        if (cad && state.area === "upper" && entry.id === "hairspring")
          mesh.visible = stud;
        // The closed face of the drum would hide the mainspring from the back.
        if (entry.id === "drum" && i === 0)
          mesh.visible =
            !openBarrel && !(cad && state.area === "barrel" && !state.spread);
        if (cad && housingOnly(entry.id, state.area))
          mesh.visible = mesh.userData.metal.userData.surface === "housing";
        if (
          overlay &&
          entry.id === "stem" &&
          ["Plan", "BarrelBridge"].includes(state.photo)
        )
          mesh.visible = i < 3;
        session.display(mesh, cad);
        if (entry.id === "jumper" || entry.id === "yokeSpring")
          bendLeaf(
            mesh.geometry,
            entry.id,
            !running
              ? 0
              : entry.id === "jumper"
                ? controls.pull
                : controls.shift,
          );
        if (entry.id === "clickSpring")
          bendWire(mesh.geometry, frame.click, running ? frame.click.angle : 0);
        if (entry.id === "hairspring") {
          if (i === 0)
            flex(
              mesh,
              pose.balance,
              running ? pose.balance.angle : 0,
              frame.hairspring,
            );
          if (i > 0 && !stud)
            pivotAt(mesh, pose.balance, running ? pose.balance.angle : 0);
        }
        if (entry.id === "spring" && mesh.geometry === mesh.userData.preview) {
          packRibbon(mesh, frame.drum, {
            reference: frame.reference,
            current: openBarrel || stack ? frame.pack : frame.reference,
            phase: frame.reference.phase,
          });
        }
        if (cad) {
          mesh.material = cadMaterial(
            mesh,
            moved || solo,
            state.ghost,
            entry.id === "stem" && running ? controls.flash : 0,
          );
          return;
        }
        if (mesh.userData.edges) mesh.userData.edges.visible = false;
        mesh.material =
          state.metal || !stack
            ? mesh.userData.metal
            : mesh.userData.illustration;
        const ruby = mesh.material.userData.isRuby;
        const feedback =
          operable(state) && entry.id === "stem" ? controls.flash : 0;
        mesh.material.emissive.setHex(
          highlight ? 0xb24000 : ruby ? 0x660b33 : feedback ? 0x8a540c : 0,
        );
        mesh.material.emissiveIntensity =
          feedback || (ruby && !highlight ? 0.18 : 1);
      });
    }
    light(stack && state.metal, root.quaternion);
    if (cad) inspection.render(renderer, scene);
    else
      finish(
        scene,
        camera,
        scale,
        overlay,
        tray,
        overlay ? compare.target : null,
        rect,
        sequence ? selected.map((p) => p.pivot) : null,
      );
    mark.hidden = !(bench && state.labels && state.lens === "Full assembly");
    if (!mark.hidden) {
      const points = [
        [-8.24, -15.06, 1.71, -35, -48],
        [-1, -10, 2.05, -44, 54],
        [-5.01, -9.5, 1.07, 55, -120],
        [-7.35, -6.86, 0.95, 42, 90],
        [-12.52, -4.33, 0.74, 27, -60],
      ];
      points.forEach(([x, y, z, u, v], i) => {
        const at = new T.Vector3(x, y, z)
          .applyMatrix4(root.matrixWorld)
          .project(camera);
        const tag = tags[i];
        if (reverse && i !== 2) v = -v;
        tag.style.left = ((at.x + 1) * w) / 2 + u + "px";
        tag.style.top = ((1 - at.y) * h) / 2 + v + "px";
        tag.firstChild.style.width = Math.hypot(u, v) + "px";
        tag.firstChild.style.transform =
          "rotate(" + Math.atan2(-v, -u) + "rad)";
      });
    }
    if (overlay) compare.draw(file, state, zoom, dx, dy, w, h);
  }
  function schedule() {
    if (!pending) {
      pending = true;
      requestAnimationFrame(draw);
    }
  }
  function reset({ tab, mode }) {
    sideOffset = false;
    zoom = 1;
    dx = dy = ry = 0;
    const tilt =
      mode === "Sequence" || ["Dial", "Back", "Escapement"].includes(tab)
        ? 17
        : 5;
    rx = tab === "CAD" ? 0 : T.MathUtils.degToRad(-tilt);
    schedule();
  }
  function magnify(f) {
    if (state.tab === "Meshing") {
      app.ports.meshZoom.send(f);
      return;
    }
    const next = T.MathUtils.clamp(zoom * f, 0.48, 8);
    dx *= next / zoom;
    dy *= next / zoom;
    zoom = next;
    schedule();
  }
  render.subscribe((next) => {
    if (draggedSide === next.tab && assembly(next)) {
      sideOffset = !sideOffset;
      draggedSide = null;
    } else if (
      !state ||
      isolatedGroup(state) !== isolatedGroup(next) ||
      state.pair.a.id !== next.pair.a.id ||
      state.pair.b.id !== next.pair.b.id ||
      state.pair.fit !== next.pair.fit ||
      ["mode", "tab", "photo", "step", "lens", "area"].some(
        (k) => state[k] !== next[k],
      )
    ) {
      aim(next);
      reset(next);
    } else if (state.reverse !== next.reverse) aim(next);
    if (
      next.tab === "Overlay" &&
      (!state || state.zoomed !== next.zoomed || state.photo !== next.photo)
    ) {
      reset(next);
      zoom = next.zoomed ? 2 : 1;
    }
    state = next;
    session.sync(state);
    schedule();
  });
  app.ports.camera.subscribe((a) => {
    if (a === 0) {
      aim(state);
      reset(state);
    } else magnify(a);
  });
  new ResizeObserver(() => {
    width = host.clientWidth;
    height = host.clientHeight;
    renderer.setSize(width, height);
    if (width && height) app.ports.meshSize.send({ width, height });
    schedule();
  }).observe(host);
  const isPhoto = () => state.tab === "Overlay" && !state.mode;
  const stem = parts.find((p) => p.entry.id === "stem");
  const gripBox = stem.pivot.children[0].children.find(
    (mesh) => mesh.userData.metal.userData.surface === "flutes",
  ).geometry.boundingBox;
  const gripOffset = gripBox.getCenter(new T.Vector3()).x - stem.center.x;
  // Lock the gesture to the stem's direction at pointer-down, even in an oblique view.
  function grip(e) {
    if (!operable(state) || !stem.pivot.visible || !width || !height)
      return null;
    const bounds = host.getBoundingClientRect();
    const project = (x) => {
      const v = new T.Vector3(x + gripOffset, 0, 0)
        .applyMatrix4(stem.pivot.matrixWorld)
        .project(state.tab === "CAD" ? inspection.camera : camera);
      return new T.Vector2(
        bounds.left + ((1 + v.x) * bounds.width) / 2,
        bounds.top + ((1 - v.y) * bounds.height) / 2,
      );
    };
    const center = project(0);
    const axis = project(1).sub(center);
    const extent = axis.length();
    if (extent < 0.1) axis.set(1, 0);
    else axis.normalize();
    const delta = new T.Vector2(e.clientX, e.clientY).sub(center);
    const slop = e.pointerType === "touch" ? 14 : 5;
    const radius = (gripBox.max.y - gripBox.min.y) / 2;
    const along =
      (stem.bounds.max.x - stem.center.x - gripOffset) * extent +
      radius * Math.sqrt(Math.max(0, lastScale ** 2 - extent ** 2));
    if (
      Math.abs(delta.dot(axis)) > along + slop ||
      Math.abs(delta.cross(axis)) > radius * lastScale + slop
    )
      return null;
    return axis;
  }
  function crownMove(e) {
    const { axis, x0, y0 } = drag;
    const x = e.clientX - x0,
      y = e.clientY - y0;
    app.ports.crownDrag.send({
      along: x * axis.x + y * axis.y,
      across: x * axis.y - y * axis.x,
    });
  }
  host.onwheel = (e) => {
    e.preventDefault();
    if (!e.ctrlKey && !e.shiftKey && grip(e)) {
      const dy =
        e.deltaY * (e.deltaMode === 1 ? 16 : e.deltaMode === 2 ? height : 1);
      app.ports.crownTurn.send(-dy / 360);
    } else magnify(Math.exp(-e.deltaY * 0.0017));
  };
  const fingers = new Map();
  const distance = () => {
    const [a, b] = fingers.values();
    return Math.hypot(a.x - b.x, a.y - b.y);
  };
  host.onpointerdown = (e) => {
    turning = null;
    fingers.set(e.pointerId, { x: e.clientX, y: e.clientY });
    if (drag?.axis) app.ports.crownRelease.send(false);
    drag = {
      axis:
        !e.shiftKey && e.button === 0 && fingers.size === 1 ? grip(e) : null,
      x0: e.clientX,
      y0: e.clientY,
      x: e.clientX,
      y: e.clientY,
      d: 0,
      pan: isPhoto() || e.shiftKey || e.button !== 0,
    };
    host.setPointerCapture(e.pointerId);
  };
  host.oncontextmenu = (e) => e.preventDefault();
  host.onpointermove = (e) => {
    if (!drag) {
      host.classList.toggle("over-crown", !!grip(e));
      return;
    }
    if (!fingers.has(e.pointerId)) return;
    if (fingers.size === 2) {
      const old = distance();
      fingers.set(e.pointerId, { x: e.clientX, y: e.clientY });
      drag.d = 10;
      if (old > 0) magnify(distance() / old);
      return;
    }
    const x = e.clientX - drag.x,
      y = e.clientY - drag.y;
    drag.x = e.clientX;
    drag.y = e.clientY;
    drag.d += Math.abs(x) + Math.abs(y);
    if (drag.axis) {
      crownMove(e);
      return;
    }
    if (state.tab === "Meshing") {
      app.ports.meshDrag.send(x - y);
      return;
    }
    if (drag.pan) {
      dx += x;
      dy += y;
    } else if (state.tab === "CAD") {
      ry -= x * 0.008;
      rx = T.MathUtils.clamp(rx - y * 0.008, -Math.PI, Math.PI);
    } else {
      ry += x * 0.009;
      rx += y * 0.009;
      if (assembly(state) && !isolatedGroup(state) && !draggedSide) {
        const across = Math.cos(rx) * Math.cos(ry);
        if (sideOffset ? across > 0.015 : across < -0.015) {
          draggedSide = state.tab === "Dial" ? "Back" : "Dial";
          const url = new URL(location.href);
          url.searchParams.set("tab", draggedSide.toLowerCase());
          history.replaceState(null, "", url);
          app.ports.popTab.send(draggedSide.toLowerCase());
        }
      }
    }
    schedule();
  };
  host.onpointercancel = (e) => {
    if (drag?.axis) app.ports.crownRelease.send(false);
    fingers.delete(e.pointerId);
    drag = null;
  };
  host.onpointerup = (e) => {
    fingers.delete(e.pointerId);
    const click = drag?.d < 5;
    if (drag?.axis) {
      crownMove(e);
      app.ports.crownRelease.send(click);
      drag = null;
      return;
    }
    drag = null;
    if (
      !click ||
      ["Part", "Sequence"].includes(state.mode) ||
      isPhoto() ||
      state.tab === "Meshing" ||
      state.tab === "Escapement"
    )
      return;
    const b = host.getBoundingClientRect(),
      w = width,
      h = height;
    ray.setFromCamera(
      {
        x: (2 * (e.clientX - b.left)) / w - 1,
        y: 1 - (2 * (e.clientY - b.top)) / h,
      },
      state.tab === "CAD" ? inspection.camera : camera,
    );
    const hit = ray
      .intersectObjects(
        parts.map((p) => p.pivot).filter((p) => p.visible),
        true,
      )
      .find(
        ({ object, point }) =>
          object.visible &&
          object.userData.part &&
          renderer.clippingPlanes.every(
            (plane) => plane.distanceToPoint(point) >= 0,
          ),
      );
    if (hit) app.ports.picked.send(hit.object.userData.part.number);
  };
}
boot().catch((e) => {
  console.error(e);
  document.body.textContent =
    "Unable to load the ST36 model. Check the CAD bundle and WebGL 2 support.";
});
