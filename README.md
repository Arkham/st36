# A working ST36 mechanical watch in Elm and CAD

An interactive model of the Sea-Gull ST36 (ST3600), a hand-wound movement with small seconds at nine. Wind it, set it, take it apart and compare it with photographs of the real thing.

**[Open it in your browser](https://arkham.github.io/st36/)**

- Elm defines the parts and their motion.
- Open CASCADE, via Replicad’s WebAssembly bindings, builds the solids and checks that they fit and move without colliding.
- Three.js renders the movement, and Vite serves the app.

## Run locally

With Node.js 22.13 or newer:

```sh
npm ci
npm run dev
```

With Nix, run `nix develop` first.

## Other stuff

[Contributing](CONTRIBUTING.md) · [Credits](CREDITS.md) · [MIT License](LICENSE)

An independent reconstruction, not a factory drawing or a service manual. Many hidden dimensions are estimates.
