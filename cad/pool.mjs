import {
  existsSync,
  readFileSync as read,
  writeFileSync as write,
} from "node:fs";
import { availableParallelism, totalmem } from "node:os";
import {
  Worker,
  isMainThread,
  parentPort,
  workerData,
} from "node:worker_threads";
import initOC from "replicad-opencascadejs";
import { digest } from "./fingerprint.mjs";
import {
  boundingBox,
  buildSolid,
  exportStep,
  measureVolume,
  tessellateShape,
  threaded,
} from "./kernel.mjs";
import { meshCheck } from "./mesh-check.mjs";
import {
  clickSweep,
  describe,
  interference,
  pullSweep,
  settingSweep,
  slipSweep,
  stopCheck,
  sweep,
  windingSweep,
} from "./sweep.mjs";

// Workers and remembered results follow seiko-7009/cad/bake-workers.mjs.
// A result is reused only while its solids, inputs, code and kernel all match.
export function openPool({ file, salt, fresh }) {
  const memory = Math.min(totalmem(), process.constrainedMemory() || Infinity);
  const limit = Number(
    process.env.CAD_WORKERS ??
      Math.max(
        1,
        Math.min(10, availableParallelism() - 1, Math.floor(memory / 2 ** 31)),
      ),
  );
  if (!Number.isInteger(limit) || limit < 1 || limit > 32)
    throw Error("CAD_WORKERS must be an integer from 1 to 32");
  const saved = existsSync(file) ? JSON.parse(read(file)) : {};
  const known = new Map(fresh ? [] : (saved.results ?? []));
  const times = saved.times ?? {};
  const queue = [],
    idle = [],
    workers = [];
  let failure,
    ran = 0,
    reused = 0;
  function spawn() {
    const worker = new Worker(new URL(import.meta.url), { workerData: "cad" });
    const seat = { worker, task: null };
    worker.on("message", ({ result, ms }) => {
      const { task } = seat;
      seat.task = null;
      times[task.name] = ms;
      if (process.env.CAD_TRACE) console.log(ms, task.name);
      task.resolve(result);
      take(seat);
    });
    worker.on("error", (error) => {
      failure = error;
      seat.task?.reject(error);
      for (const task of queue.splice(0)) task.reject(error);
    });
    workers.push(worker);
    return seat;
  }
  function take(seat) {
    if (!queue.length) return idle.push(seat);
    // The longest job last time goes first, so none is left to run alone.
    let next = 0;
    for (let i = 1; i < queue.length; i++)
      if (queue[i].cost > queue[next].cost) next = i;
    [seat.task] = queue.splice(next, 1);
    seat.worker.postMessage(seat.task.job);
  }
  function run(name, job) {
    if (failure) return Promise.reject(failure);
    ran++;
    return new Promise((resolve, reject) => {
      const cost = times[name] ?? Infinity;
      queue.push({ name, job, cost, resolve, reject });
      if (idle.length) take(idle.pop());
      else if (workers.length < limit) take(spawn());
    });
  }
  return {
    run,
    async check(name, job) {
      const key = digest(salt + JSON.stringify(job));
      const hit = known.get(key);
      if (hit) reused++;
      const result = hit ?? (await run(name, job));
      // Reinsert so that the oldest unused results are the ones dropped.
      known.delete(key);
      known.set(key, result);
      return result;
    },
    async close() {
      await Promise.all(workers.map((worker) => worker.terminate()));
      write(file, JSON.stringify({ results: [...known].slice(-6000), times }));
      console.log(
        `${ran} jobs on ${workers.length} workers · ${reused} results reused`,
      );
    },
  };
}

function work(oc) {
  const range = () => new oc.Message_ProgressRange();
  const loaded = new Map();
  // Solids travel between workers as the exact B-Rep files in the part cache.
  function load(path) {
    if (!loaded.has(path)) {
      const data = read(path + ".brep");
      let at = 0;
      const shapes = JSON.parse(read(path + ".json")).pieces.map((piece) => {
        const shape = new oc.TopoDS_Shape();
        oc.FS.writeFile("/in.brep", data.subarray(at, (at += piece.bytes)));
        if (!oc.BinTools.Read(shape, "/in.brep", range()))
          throw Error("Cannot read " + path);
        return shape;
      });
      loaded.set(path, shapes);
    }
    return loaded.get(path);
  }
  const boxed = new Map();
  function described(path) {
    if (!boxed.has(path)) boxed.set(path, describe(oc, load(path)));
    return boxed.get(path);
  }
  function build({ id, solid, path }) {
    const pieces = [],
      boxes = [],
      data = [],
      breps = [],
      invalid = [];
    function add(spec, color) {
      if (spec.op === "paint") return add(spec.solid, spec.color);
      if (spec.op === "fuse") {
        for (const item of spec.items) add(item, color);
        return;
      }
      if (
        spec.op === "transform" &&
        ["paint", "fuse"].includes(spec.solid.op)
      ) {
        const wrap = (solid) => ({ ...spec, solid });
        if (spec.solid.op === "paint")
          return add(wrap(spec.solid.solid), spec.solid.color);
        for (const item of spec.solid.items) add(wrap(item), color);
        return;
      }
      const shape = buildSolid(oc, spec);
      const volume = measureVolume(oc, shape);
      if (!new oc.BRepCheck_Analyzer(shape).IsValid() || !(volume > 1e-9))
        invalid.push(`${id} ${pieces.length} ${spec.op} ${volume}`);
      if (!oc.BinTools.Write(shape, "/out.brep", range()))
        throw Error("Cannot serialize " + id);
      const brep = Buffer.from(oc.FS.readFile("/out.brep"));
      boxes.push(boundingBox(oc, shape));
      const { positions, indices } = tessellateShape(oc, shape, threaded(spec));
      if (!indices.length || !positions.every(Number.isFinite))
        throw Error("Empty or invalid mesh: " + id);
      breps.push(brep);
      data.push(Buffer.from(positions.buffer), Buffer.from(indices.buffer));
      pieces.push({
        color,
        volume,
        bytes: brep.length,
        positions: positions.length,
        indices: indices.length,
      });
    }
    add(solid, null);
    if (!invalid.length) {
      write(path + ".bin", Buffer.concat(data));
      write(path + ".brep", Buffer.concat(breps));
      // Written last: its presence marks the entry as complete.
      write(path + ".json", JSON.stringify({ pieces, boxes }));
    }
    return { invalid };
  }
  const solids = (files) => ({ get: (id) => load(files[id]) });
  return {
    build,
    pair: ({ a, b }) => interference(oc, described(a), described(b)),
    stop: ({ files, a, b, radians }) =>
      stopCheck(oc, solids(files), a, b, radians),
    mesh: ({ parts, pair }) => meshCheck(oc, parts, [pair])[0],
    escapement: ({ files, poses }) => sweep(oc, solids(files), poses),
    click: ({ files, poses }) => clickSweep(oc, solids(files), poses),
    slip: ({ files, poses, rest }) => slipSweep(oc, solids(files), poses, rest),
    winding: ({ files, gear, phases }) =>
      windingSweep(oc, solids(files), gear, phases),
    pull: ({ files, poses, leaves }) =>
      pullSweep(oc, solids(files), poses, leaves),
    setting: ({ files, poses, pitch }) =>
      settingSweep(oc, solids(files), poses, pitch),
    step: ({ files, path }) => {
      const step = exportStep(oc, files.flatMap(load));
      write(path, step);
      return digest(step);
    },
  };
}

if (!isMainThread && workerData === "cad") {
  const ready = initOC().then(work);
  parentPort.on("message", async (job) => {
    const jobs = await ready;
    const start = performance.now();
    const result = jobs[job.kind](job);
    parentPort.postMessage({
      result,
      ms: Math.round(performance.now() - start),
    });
  });
}
