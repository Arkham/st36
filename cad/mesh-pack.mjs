// Mesh data for the download: coordinates to 0.1 µm and triangle corners, each
// stored as the difference from a neighbour. Splitting those by byte puts the
// many zeros side by side, which deflates to a third of the raw arrays.
const quantum = 1e4;
const planes = 3;

const zigzag = (n) => (n << 1) ^ (n >> 31);
const unzigzag = (n) => (n >>> 1) ^ -(n & 1);

const views = (buffer, { offset, positions, indices }) => [
  new Float32Array(buffer, offset, positions),
  new Uint32Array(buffer, offset + 4 * positions, indices),
];
const total = (pieces, key) => pieces.reduce((n, p) => n + p[key], 0);

// The first corner follows the previous triangle's, the others the one before.
const neighbour = (i) => (i % 3 ? i - 1 : i - 3);

export function packMeshes(raw, pieces) {
  const count = raw.byteLength / 4;
  const bytes = new Uint8Array(planes * count);
  let k = 0;
  const put = (difference) => {
    const n = zigzag(difference);
    if (n < 0 || n >= 1 << (8 * planes))
      throw Error("Mesh value out of range: " + difference);
    for (let b = 0; b < planes; b++) bytes[b * count + k] = n >>> (8 * b);
    k++;
  };
  for (let axis = 0; axis < 3; axis++)
    for (const piece of pieces) {
      const [positions] = views(raw, piece);
      let last = 0;
      for (let i = axis; i < positions.length; i += 3) {
        const value = Math.round(positions[i] * quantum);
        put(value - last);
        last = value;
      }
    }
  for (const piece of pieces) {
    const [, indices] = views(raw, piece);
    for (let i = 0; i < indices.length; i++)
      put(indices[i] - (i ? indices[neighbour(i)] : 0));
  }
  return bytes;
}

export function unpackMeshes(bytes, pieces) {
  const count = total(pieces, "positions") + total(pieces, "indices");
  if (bytes.length !== planes * count)
    throw Error("CAD mesh data does not match its layout");
  const raw = new ArrayBuffer(4 * count);
  let k = 0;
  const take = () => {
    const n = bytes[k] | (bytes[count + k] << 8) | (bytes[2 * count + k] << 16);
    k++;
    return unzigzag(n);
  };
  for (let axis = 0; axis < 3; axis++)
    for (const piece of pieces) {
      const [positions] = views(raw, piece);
      let value = 0;
      for (let i = axis; i < positions.length; i += 3)
        positions[i] = (value += take()) / quantum;
    }
  for (const piece of pieces) {
    const [, indices] = views(raw, piece);
    for (let i = 0; i < indices.length; i++)
      indices[i] = take() + (i ? indices[neighbour(i)] : 0);
  }
  return raw;
}
