// Polar form of clickWire in Bridges.elm: the pin turns with the click, the
// foot stays in the bridge, and the coil between them closes at constant length.
const pin = (69.6 * Math.PI) / 180;
const sweep = 2 * Math.PI - (85.4 * Math.PI) / 180;
export function bendWire(geometry, pivot, angle) {
  const data = geometry.userData;
  if ((data.angle ?? 0) === angle) return;
  const position = geometry.attributes.position;
  const rest = (data.rest ??= position.array.slice());
  for (let i = 0; i < position.count; i++) {
    const dx = rest[3 * i] - pivot.x,
      dy = rest[3 * i + 1] - pivot.y;
    const a = Math.atan2(dy, dx);
    const turned = a > pin && a < pin + 0.6;
    const back = (pin - a + 2 * Math.PI) % (2 * Math.PI);
    const s = turned ? 0 : Math.min(1, back / sweep);
    if (s === 1) {
      position.setXY(i, rest[3 * i], rest[3 * i + 1]);
      continue;
    }
    const r = Math.hypot(dx, dy) - 0.78 * angle * Math.sin(Math.PI * s) ** 2;
    const b = a + angle * (1 - s);
    position.setXY(i, pivot.x + r * Math.cos(b), pivot.y + r * Math.sin(b));
  }
  data.angle = angle;
  position.needsUpdate = true;
  geometry.computeVertexNormals();
  geometry.computeBoundingSphere();
}

// Short impact, then the higher ring of the pawl and a quieter rebound.
export function strikeSample(rate, variant) {
  const pcm = new Float32Array(Math.ceil(rate * 0.045));
  const pitch = 2 * Math.PI * (1 + 0.008 * (variant - 2));
  let seed = variant + 1;
  for (let i = 0; i < pcm.length; i++) {
    const t = i / rate;
    seed = (Math.imul(1664525, seed) + 1013904223) >>> 0;
    const noise = seed / 2147483648 - 1;
    const impact = (u) =>
      u < 0
        ? 0
        : noise * Math.exp(-2100 * u) * 0.5 +
          Math.sin(pitch * 4270 * u) * Math.exp(-620 * u) * 0.28 +
          Math.sin(pitch * 2310 * u) * Math.exp(-235 * u) * 0.19 +
          Math.sin(pitch * 930 * u) * Math.exp(-390 * u) * 0.13;
    pcm[i] = impact(t) + 0.23 * impact(t - 0.0028);
  }
  return pcm;
}

// The jumper drops into its notch: a sharp contact, the ring of the plate it is
// cut from, a low knock through the case, then two short bounces.
export function detentSample(rate, out) {
  const pcm = new Float32Array(Math.ceil(rate * 0.14));
  const tone = 2 * Math.PI * (out ? 1.07 : 0.93);
  const body = out ? 0.3 : 0.42;
  let seed = out ? 7 : 11;
  for (let i = 0; i < pcm.length; i++) {
    const t = i / rate;
    seed = (Math.imul(1664525, seed) + 1013904223) >>> 0;
    const noise = seed / 2147483648 - 1;
    const hit = (u) =>
      u < 0
        ? 0
        : noise * Math.exp(-1500 * u) * 0.42 +
          Math.sin(tone * 3350 * u) * Math.exp(-420 * u) * 0.24 +
          Math.sin(tone * 1720 * u) * Math.exp(-170 * u) * 0.3 +
          Math.sin(tone * 690 * u) * Math.exp(-95 * u) * body +
          Math.sin(tone * 235 * u) * Math.exp(-60 * u) * body * 0.7;
    pcm[i] = 0.62 * (hit(t) + 0.3 * hit(t - 0.0085) + 0.1 * hit(t - 0.0155));
  }
  return pcm;
}

// As in seiko-7009's AudioPad, unlock inside a gesture, not an animation frame.
export function ratchetSound() {
  let ctx,
    clips,
    notches,
    nextTime = 0;
  const last = { click: 0, clutch: 0, detent: 0 };
  function unlock() {
    if (!window.AudioContext || ctx?.state === "running") return;
    if (!ctx) {
      ctx = new AudioContext({ latencyHint: "interactive" });
      const load = (pcm) => {
        const buffer = ctx.createBuffer(1, pcm.length, ctx.sampleRate);
        buffer.copyToChannel(pcm, 0);
        return buffer;
      };
      clips = Array.from({ length: 5 }, (_, i) =>
        load(strikeSample(ctx.sampleRate, i)),
      );
      notches = [false, true].map((out) =>
        load(detentSample(ctx.sampleRate, out)),
      );
    }
    ctx.resume().catch(() => {});
  }
  function sync({ strikes, slips, detents, controls }, audible) {
    const notch = notches?.[controls.pull > 0.5 ? 1 : 0];
    play("detent", detents, audible, 0.55, 1, notch);
    play("click", strikes, audible, 0.26, 1);
    // The clutch is lighter and only the yoke spring drives it home.
    play("clutch", slips, audible, 0.07, 1.22);
  }
  function play(source, count, audible, gain, rate, clip) {
    const delta = count - last[source];
    last[source] = count;
    if (!audible || document.hidden || ctx?.state !== "running") return;
    // Don't replay a backlog after the browser has throttled the tab.
    for (let i = Math.min(5, delta); i > 0; i--) {
      const voice = ctx.createBufferSource(),
        level = ctx.createGain();
      voice.buffer = clip ?? clips[Math.abs(count - i) % clips.length];
      level.gain.value = gain;
      voice.playbackRate.value = rate;
      voice.connect(level).connect(ctx.destination);
      nextTime = Math.max(ctx.currentTime, nextTime);
      voice.start(nextTime);
      nextTime += 0.012;
    }
  }
  return { unlock, sync };
}
