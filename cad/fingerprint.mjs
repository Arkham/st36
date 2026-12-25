import { createHash } from "node:crypto";
import { readFileSync } from "node:fs";
import { loadElmExport } from "./elm.mjs";

export const digest = (data) => createHash("sha256").update(data).digest("hex");

// Three scopes: what shapes a solid, what decides a check, and the whole model.
export async function describeModel() {
  const code = (...files) => files.map((f) => readFileSync(f, "utf8")).join("");
  const gearing = await loadElmExport("GearExport");
  const clickPoses = await loadElmExport("ClickExport");
  const keyless = await loadElmExport("KeylessExport");
  const poses = await loadElmExport("MotionExport");
  const parts = await loadElmExport("CadExport");
  const { version } = JSON.parse(
    code("node_modules/replicad-opencascadejs/package.json"),
  );
  const kernel = digest(version + code("cad/kernel.mjs", "cad/pool.mjs"));
  const checks = digest(
    kernel +
      code("cad/sweep.mjs", "cad/mesh-check.mjs", "src/keyless-motion.js"),
  );
  const hash = digest(
    checks + JSON.stringify([gearing, clickPoses, keyless, poses, parts]),
  );
  return { gearing, clickPoses, keyless, poses, parts, kernel, checks, hash };
}
