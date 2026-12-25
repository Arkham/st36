# Contributing

Start with the [setup instructions](README.md). For a visual bug, include the tab URL, selected part, browser and a screenshot. For a mechanical correction, include the part number, viewing side, and a reference or measurement. Link to source material rather than attaching someone else’s files.

## Where to make a change

- `src/Workshop.elm` holds the shared positions and heights in millimetres. `Bridges`, `Train`, `Plate`, `Keyless`, `Shock`, `Oscillator`, `Hairspring` and `Dial` define the parts. Change a part there rather than patching a rendered mesh.
- `src/CadExport.elm` sets the removal order and exploded levels.
- `src/Drive.elm` connects the crown, barrel, train and escapement. `src/Main.elm` handles navigation.
- `src/main.js` renders the movement, `src/metal.js` its finishes and `src/photo-overlay.js` the camera of each reference photo. A camera applies to the whole view, never to one part.
- `cad/kernel.mjs` builds and measures solids. `cad/sweep.mjs` and `cad/mesh-check.mjs` move them through their working positions.

Many hidden dimensions are estimates. Say in the pull request whether a new one is measured or guessed, and from what.

## Before opening a pull request

```sh
npm run format:check
npm run verify:cad
npm run build
npm test
```

Use `elm-format` for Elm files; the Nix shell includes it. `nix flake check` runs the format, build and test steps in a clean sandbox.

The checked-in `public/cad-nominal.*` files let a fresh checkout start without a CAD run. Do not edit them by hand. Include the regenerated files with any geometry change, and add a test that would catch the original problem. `cad/mesh-pack.mjs` packs the meshes to 0.1 µm for the download, and screw threads are meshed coarsely; the exact solids and STEP file are unaffected.

## CAD verification

`npm run verify:cad` checks every pair of parts for overlap, then moves the solids through the escapement cycle, the gear meshes, the click, the crown pull, hand setting, winding and backward slip. It writes `dist/verification-report.json`. `npm run export:step` does the same and writes `public/st-36.step`, about 260 MB and not kept in git; CI publishes it with the site.

Work runs on up to ten workers and results are remembered in `elm-stuff/` until a solid, its motion or the checking code changes. Set `CAD_WORKERS=1` to run serially or `CAD_TRACE=1` to log timings. `npm run bake:cad -- --verify` ignores everything remembered.

These are clearance checks on nominal geometry. They do not establish forces, tolerances or timekeeping.
