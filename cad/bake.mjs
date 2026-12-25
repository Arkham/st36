import {
  readFileSync as read,
  writeFileSync as write,
  existsSync,
  mkdirSync,
  readdirSync,
  renameSync,
  rmSync,
  statSync,
  utimesSync,
} from "node:fs";
import { deflateSync } from "node:zlib";
import { describeModel, digest } from "./fingerprint.mjs";
import { apart } from "./kernel.mjs";
import { openPool } from "./pool.mjs";
import { packMeshes } from "./mesh-pack.mjs";
import { pullFixed, pullMoving } from "./sweep.mjs";

const { gearing, clickPoses, keyless, poses, parts, kernel, checks, hash } =
  await describeModel();
const base = "public/cad-nominal";
const cache = "elm-stuff/cad-cache/";
const step = process.argv.includes("--step");
const verify = step || process.argv.includes("--verify");
const fresh = process.argv.includes("--force");
if (
  !verify &&
  !fresh &&
  existsSync(base + ".json") &&
  existsSync(base + ".bin")
) {
  const meta = JSON.parse(read(base + ".json"));
  if (
    meta.hash === hash &&
    meta.dataHash === digest(read(base + ".bin")) &&
    existsSync(base + ".brep") &&
    digest(read(base + ".brep")) === meta.brepHash
  ) {
    console.log("CAD up to date");
    process.exit(0);
  }
}
mkdirSync(cache, { recursive: true });
const pool = openPool({
  file: "elm-stuff/cad-results.json",
  salt: checks,
  fresh,
});
const files = {},
  built = {};
let invalid = 0;
for (const { id, solid } of parts) {
  const path = (files[id] = cache + digest(kernel + JSON.stringify(solid)));
  const complete = [".json", ".bin", ".brep"].every((e) =>
    existsSync(path + e),
  );
  built[id] =
    complete && !fresh
      ? Promise.resolve()
      : pool
          .run("build " + id, { kind: "build", id, solid, path })
          .then((report) => {
            for (const line of report.invalid)
              console.error("Invalid solid", line);
            invalid += report.invalid.length;
          });
}

function pick(...ids) {
  return Object.fromEntries(ids.map((id) => [id, files[id]]));
}
async function split(kind, items, size, key, job) {
  const runs = [];
  for (let i = 0; i < items.length; i += size)
    runs.push(
      pool.check(`${kind} ${i}`, {
        kind,
        ...job,
        [key]: items.slice(i, i + size),
      }),
    );
  return (await Promise.all(runs)).flat();
}
async function verifyAll() {
  const boxes = Object.fromEntries(
    parts.map(({ id }) => [id, JSON.parse(read(files[id] + ".json")).boxes]),
  );
  const pairs = parts.flatMap(({ id: a }, i) =>
    parts.slice(i + 1).map(({ id: b }) => ({ a, b })),
  );
  const find = (id) => parts.find((p) => p.id === id);
  const stop = (a, b, radians) =>
    pool.check(`stop ${a} ${b}`, {
      kind: "stop",
      files: pick(a, b, "arbor"),
      a,
      b,
      radians,
    });
  const { stroke, mesh, slip } = keyless;
  const [
    fits,
    stops,
    meshes,
    motion,
    clickChecks,
    slipChecks,
    windingChecks,
    pullChecks,
    settingChecks,
  ] = await Promise.all([
    Promise.all(
      pairs.map(async ({ a, b }) => {
        const near = boxes[a].some((x) => boxes[b].some((y) => !apart(x, y)));
        const { candidates, volume } = near
          ? await pool.check(`pair ${a} ${b}`, {
              kind: "pair",
              a: files[a],
              b: files[b],
            })
          : { candidates: 0, volume: 0 };
        if (volume > 1e-5) console.error("Overlap", a, b, volume);
        return { a, b, candidates, volume };
      }),
    ),
    Promise.all([
      stop("spring", "arbor", 0.051),
      stop("spring", "drum", -0.008),
      stop("ratchet", "click", 0.019),
    ]),
    Promise.all(
      gearing.map((pair) =>
        pool.check(`mesh ${pair.input.id} ${pair.output.id}`, {
          kind: "mesh",
          parts: [find(pair.input.id), find(pair.output.id)],
          pair,
        }),
      ),
    ),
    split("escapement", poses, 6, "poses", {
      files: pick("fork", "staff", "escape", "forkBridge"),
    }),
    split("click", clickPoses, 5, "poses", {
      files: pick("click", "ratchet", "barrelBridge"),
    }),
    split("slip", slip, 7, "poses", {
      files: pick("clutch", "winding", "plate", "setting", "yoke"),
      rest: slip[0],
    }),
    split(
      "winding",
      Array.from({ length: 12 }, (_, i) => i / 12),
      4,
      "phases",
      {
        files: pick("winding", "crownWheel"),
        gear: keyless.winding,
      },
    ),
    split("pull", stroke, 2, "poses", {
      files: pick(...pullMoving, ...pullFixed),
      leaves: {
        jumper: find("jumper").solid,
        yokeSpring: find("yokeSpring").solid,
      },
    }),
    split("setting", mesh, 4, "poses", {
      files: pick("clutch", "setting"),
      pitch:
        Math.abs(mesh[1].setting.angle - mesh[0].setting.angle) * mesh.length,
    }),
  ]);
  const failed = [
    ["No contact at a winding stop", stops.some((s) => !(s.volume > 1e-8))],
    ["Assembly interference", fits.some((f) => f.volume > 1e-5)],
    ["Gear engagement failed", meshes.some((m) => !m.passed)],
    ["Escapement sweep failed", motion.some((m) => !m.passed)],
    ["Click release failed", clickChecks.some((m) => !m.passed)],
    ["Clutch slip failed", slipChecks.some((m) => !m.passed)],
    ["Winding mesh failed", windingChecks.some((m) => !m.passed)],
    ["Crown pull failed", pullChecks.some((m) => !m.passed)],
    ["Setting mesh failed", settingChecks.some((m) => !m.passed)],
  ].filter(([, bad]) => bad);
  if (failed.length) throw Error(failed.map(([name]) => name).join(", "));
  console.log(
    `${fits.length} pairs · ${meshes.length} meshes · ${motion.length} escapement, ${clickChecks.length} click, ${slipChecks.length} slip, ${windingChecks.length} winding, ${pullChecks.length} pull and ${settingChecks.length} setting poses`,
  );
  return {
    fits,
    stops,
    motion,
    meshes,
    clickChecks,
    slipChecks,
    windingChecks,
    pullChecks,
    settingChecks,
  };
}
const stepFile = "public/st-36.step";
async function writeStep() {
  // Kept aside until every check has passed.
  const path = "elm-stuff/st-36.step";
  const key = digest(checks + JSON.stringify(Object.values(files)));
  const stamp = "elm-stuff/st-36-step.json";
  const last = existsSync(stamp) ? JSON.parse(read(stamp)) : {};
  if (
    !fresh &&
    last.key === key &&
    existsSync(stepFile) &&
    digest(read(stepFile)) === last.sum
  )
    return () => {};
  const sum = await pool.run("step", {
    kind: "step",
    files: parts.map(({ id }) => files[id]),
    path,
  });
  return () => {
    renameSync(path, stepFile);
    write(stamp, JSON.stringify({ key, sum }));
  };
}

let result, publishStep;
try {
  await Promise.all(Object.values(built));
  if (invalid) throw Error(`${invalid} invalid solids`);
  [result, publishStep] = await Promise.all([
    verify ? verifyAll() : null,
    step ? writeStep() : null,
  ]);
} finally {
  await pool.close();
}

function extent(meshes) {
  const min = [Infinity, Infinity, Infinity],
    max = [-Infinity, -Infinity, -Infinity];
  for (const xyz of meshes)
    for (let i = 0; i < xyz.length; i++) {
      min[i % 3] = Math.min(min[i % 3], xyz[i]);
      max[i % 3] = Math.max(max[i % 3], xyz[i]);
    }
  return [min, max].map((v) => v.map((x) => +x.toFixed(4)));
}

const buffers = [],
  breps = [];
let offset = 0;
const metadata = parts.map(({ solid, ...part }, i) => {
  const path = files[part.id];
  const { pieces } = JSON.parse(read(path + ".json"));
  const mesh = new Uint8Array(read(path + ".bin")).buffer;
  buffers.push(Buffer.from(mesh));
  const start = offset;
  breps.push(read(path + ".brep"));
  for (const p of pieces) {
    p.offset = offset;
    offset += 4 * (p.positions + p.indices);
  }
  const bounds = extent(
    pieces.map((p) => new Float32Array(mesh, p.offset - start, p.positions)),
  );
  return { ...part, number: i + 1, bounds, pieces };
});
if (verify) {
  mkdirSync("dist", { recursive: true });
  publishStep?.();
  write(
    "dist/verification-report.json",
    JSON.stringify({ hash, ...result, parts: metadata }, null, 2),
  );
}
const previous = existsSync(base + ".json")
  ? JSON.parse(read(base + ".json"))
  : null;
const current = previous?.hash === hash;
const report = result && {
  pairs: result.fits.length,
  stops: result.stops.length,
  poses: result.motion.length,
  clickPoses: result.clickChecks.length,
  slipPoses: result.slipChecks.length,
  windingPoses: result.windingChecks.length,
  pullPoses: result.pullChecks.length,
  settingPoses: result.settingChecks.length,
  meshes: result.meshes.map(
    ({ input: a, output: b }) => a.id + " / " + b.id + " · " + a.n + ":" + b.n,
  ),
};
const { buffer: meshes } = new Uint8Array(Buffer.concat(buffers));
const data = deflateSync(
  packMeshes(
    meshes,
    metadata.flatMap((p) => p.pieces),
  ),
  { level: 9 },
);
const brepData = deflateSync(Buffer.concat(breps));
write(base + ".brep", brepData);
write(base + ".bin", data);
write(
  base + ".json",
  JSON.stringify({
    hash,
    size: data.length,
    dataHash: digest(data),
    brepHash: digest(brepData),
    parts: metadata,
    report: report ?? (current ? previous.report : null),
  }),
);
console.log(
  `${parts.length} components · ${Math.round(data.length / 1024)} KiB`,
);

// Solids from earlier designs stay for a day, in case an edit is undone.
const now = Date.now() / 1000;
for (const path of Object.values(files))
  for (const end of [".json", ".bin", ".brep"])
    utimesSync(path + end, now, now);
for (const name of readdirSync(cache))
  if (statSync(cache + name).mtimeMs / 1000 < now - 86400) rmSync(cache + name);
