// Tray identities are stable across the baked preview and the native B-reps.
// Secondary pieces are listed in the order the solids are emitted by Elm.
const blueScrew = ["Blued steel", "blued"];
const brightScrew = ["Flat / mirror polish", "screw"];
const bridge = ["Waves / bevels", "waves", "machined"];
const train = [
  "Straight-grained gilt / cut steel",
  "giltWheel",
  "pivot",
  "pinion",
];
const windingWheel = ["Sunburst / polish", "sunburst"];
const lyre = ["Polished gold", "gold"];
const cap = ["Polished ruby", "cap"];
const bearing = ["Polished ruby", "bearing"];
const chaton = ["Turned gold", "chaton"];
const housing = ["Fine turning", "turned"];
const hand = ["Dark lacquer", "lacquer"];
const settingWheel = ["Cut silver", "silverWheel"];

export const finishes = {
  secondsHand: ["White enamel", "enamel"],
  minuteHand: hand,
  hourHand: hand,
  dial: ["Matte black / lume", "dial"],
  hour: ["Satin / bright pipe", "silverWheel", "bright"],
  cannon: ["Turned / polished", "pinion", "bright"],
  cockBolt: blueScrew,
  keeper: lyre,
  upperCap: cap,
  upperSeat: chaton,
  upperHole: bearing,
  index: ["Polished steel", "polished"],
  regulator: ["Polished / gold key", "polished", "gold"],
  studCarrier: ["Polished steel", "polished", "bright", "screw"],
  hairspring: ["Ribbon / stud", "ribbon", "chaton", "pivot", "turned", "gold"],
  balance: ["Turned / satin", "rim", "spokes", "chaton"],
  staff: ["Mirror / turned", "pivot", "turned", "bright", "pallet"],
  cock: bridge,
  forkBolt0: blueScrew,
  forkBolt1: blueScrew,
  forkBridge: ["Fine satin", "nickel", "nickel", "machined", "machined"],
  fork: ["Polished steel", "bright", "pivot", "bright", "bright", "turned"],
  ratchetBolt: brightScrew,
  ratchet: windingWheel,
  clickBolt: brightScrew,
  click: ["Black polish", "blackPolish"],
  clickSpring: ["Drawn wire", "wire"],
  crownBolt: brightScrew,
  crownWheel: windingWheel,
  washer: housing,
  barrelBolt0: blueScrew,
  barrelBolt1: blueScrew,
  barrelBridge: [
    "Waves / bevels",
    "waves",
    "machined",
    "machined",
    "turned",
    "turned",
    "turned",
    "turned",
    "bright",
  ],
  trainBolt0: blueScrew,
  trainBolt1: blueScrew,
  trainBolt2: blueScrew,
  trainBridge: bridge,
  escapeBolt: blueScrew,
  escapeBridge: bridge,
  centre: [
    "Straight-grained gilt / staked steel",
    "giltWheel",
    "pivot",
    "staked",
    "pinion",
  ],
  lid: housing,
  arbor: ["Bright steel", "bright"],
  spring: ["Tempered ribbon", "mainspring"],
  drum: ["Turned steel / polished interior", "barrel"],
  third: train,
  fourth: train,
  escape: ["Bright cut steel", "escape", "pivot", "pinion"],
  jumperBolt: blueScrew,
  jumper: ["Polished steel", "polished"],
  minute: ["Satin / pinion", "silverWheel", "pinion"],
  intermediate: settingWheel,
  setting: settingWheel,
  yokeSpring: ["Drawn spring", "wire"],
  yoke: ["Polished steel", "polished", "turned"],
  stem: [
    "Fluted / polished",
    "stem",
    "machined",
    "stem",
    "stem",
    "rubber",
    "flutes",
    "bright",
  ],
  winding: ["Burnished teeth", "pinion"],
  clutch: ["Burnished teeth", "pinion"],
  settingBolt: brightScrew,
  lever: ["Polished steel", "polished", "bright", "bright"],
  lowerSpring: lyre,
  lowerCap: cap,
  lowerSeat: chaton,
  lowerHole: bearing,
  plate: ["Light brushing", "plate"],
};

export function screwTipZ(id, piece, box) {
  return piece === 0 && finishes[id] === brightScrew ? box.min.z : null;
}

export function surfaceFor(id, paint, piece = 0) {
  if (paint === 0xd7dbe0) return "housing";
  if (paint === 0xdde5ee) return "pivot";
  if (paint === 0xaa1856)
    return id === "staff" || id === "fork" ? "pallet" : "bearing";
  if (paint === 0xe5f1cd) return "lume";
  if (paint === 0xf3eee0) return "ink";
  if (paint === 0xc2c8ce || paint === 0x8c959f) return "bright";
  if (paint === 0xb9c0c8) return "pinion";
  if (paint === 0xe8b85c)
    return id === "dial"
      ? "brassPost"
      : id === "regulator" || (id === "hairspring" && piece === 4)
        ? "gold"
        : "chaton";
  if (id === "plate" && piece > 0) return "machined";
  if (id === "pivot") return "pivot";
  const [, face, ...secondary] = finishes[id];
  return piece === 0
    ? face
    : (secondary[piece - 1] ?? secondary.at(-1) ?? face);
}
