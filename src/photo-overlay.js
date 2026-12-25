import { FullScreenQuad } from "three/addons/postprocessing/Pass.js";
import * as T from "three";

// One projection per photograph. Rows map assembled XYZ (mm) to unscaled image
// pixels. The optional w row is the perspective divisor, per millimetre: a close
// lens enlarges whatever is nearer to it.
const views = {
  Bridges: {
    file: "bridges.webp",
    size: 1000,
    x: [17.794801, 1.458756, -3.710171, 454.243078],
    y: [-0.113655, -15.894637, -6.891902, 482.715587],
    w: [-0.000288, 0.002588, -0.006052],
    visible: (p) => p.group !== "Dial & hands",
  },
  BarrelBridge: {
    file: "barrel-bridge.jpg",
    size: 930,
    x: [23.567818, -10.059611, -2.203504, 424.86596],
    y: [-9.882474, -22.614636, -5.15871, 721.16227],
    w: [0.000171, 0.000175, -0.004208],
    visible: (p) =>
      [
        "plate",
        "barrelBridge",
        "centre",
        "winding",
        "stem",
        "clutch",
        "settingBolt",
      ].includes(p.id) || p.group === "Barrel",
  },
  PlateBack: {
    file: "plate-back.jpg",
    size: 900,
    x: [24.676711, 2.344151, -2.118742, 374.276161],
    y: [1.221605, -23.992788, -15.949144, 616.461105],
    w: [-0.000868, 0.001448, -0.005058],
    visible: (p) =>
      p.group === "Mainplate" || ["settingBolt", "lever"].includes(p.id),
  },
  PlateDial: {
    file: "plate-dial.jpg",
    size: 960,
    x: [24.735, 5.3682, 0.8167, 452.7884],
    y: [-5.2951, 23.5849, 7.5516, 513.956],
    w: [0.000206, -0.000662, 0.002711],
    visible: (p) =>
      p.group === "Mainplate" ||
      [
        "drum",
        "arbor",
        "stem",
        "winding",
        "clutch",
        "lever",
        "settingBolt",
        "centre",
      ].includes(p.id),
  },
  Plan: {
    file: "plan.jpg",
    size: 1600,
    x: [37.18, 0, 0, 800],
    y: [0, 37.18, 0, 800],
    visible: (p) => ["plate", "fourth", "centre", "stem"].includes(p.id),
  },
  Cased: {
    file: "cased.jpg",
    size: 780,
    x: [20.667419, 0.429238, -0.641885, 379.435335],
    y: [0.014965, -20.392484, -3.985086, 383.722435],
    w: [-0.000389, 0.000382, -0.007972],
    visible: (p) => p.group !== "Dial & hands" && p.id !== "stem",
  },
  Shock: {
    file: "shock.webp",
    size: 280,
    x: [36.8, 0, 0, 297.97],
    y: [0, -35.5, 0, -214.42],
    visible: (p) => p.group !== "Dial & hands",
  },
  Works: {
    file: "works.webp",
    size: 880,
    x: [15.3851, -1.1739, 3.1333, 382.9964],
    y: [0.1853, 13.7492, 7.6864, 423.622],
    w: [-0.000036, -0.00221, 0.007188],
    visible: (p) => !["Dial & hands"].includes(p.group) && p.id !== "hour",
  },
  Train: {
    file: "train.jpg",
    size: 480,
    x: [-2.914597, -9.5471, -0.195621, 273.394404],
    y: [-9.525175, 2.928913, -0.578154, 201.769041],
    w: [0.000147, -0.000032, -0.000809],
    visible: (p) =>
      ["Wheel train", "Keyless work", "Mainplate", "Barrel"].includes(
        p.group,
      ) || ["barrelBridge", "barrelBolt0", "barrelBolt1"].includes(p.id),
  },
  Plate: {
    file: "plate.jpg",
    size: 480,
    x: [8.223157, -7.063211, -4.635891, 256.568805],
    y: [-7.203587, -8.079687, -3.43521, 243.57776],
    w: [-0.000682, 0.000975, -0.019946],
    visible: (p) =>
      ["Keyless work", "Mainplate"].includes(p.group) ||
      (p.id.startsWith("fork") && p.id !== "fork"),
  },
  ForkBridge: {
    file: "fork-bridge.jpg",
    size: 390,
    x: [19.5652, -15.5629, 0, 126.872],
    y: [-15.5629, -19.5652, 0, -43.075],
    visible: (p) => p.id === "forkBridge",
  },
  Keyless: {
    file: "keyless.jpg",
    size: 450,
    x: [9.7954, 0.0187, 0.6214, 239.2154],
    y: [-0.142, 9.4939, 2.4864, 237.9274],
    w: [-0.000008, -0.000502, 0.002509],
    visible: (p) =>
      p.group === "Mainplate" ||
      ["cannon", "stem", "winding", "clutch", "lever", "settingBolt"].includes(
        p.id,
      ),
  },
};
export function register(camera, state, w, h, zoom, dx, dy) {
  const {
    x,
    y,
    w: depth = [0, 0, 0],
    file,
    size,
    visible,
  } = views[state.photo];
  const scale = (Math.min(w, h) * zoom) / size;
  const back = x[0] * y[1] - x[1] * y[0] < 0;
  const divisor = [...depth, 1];
  const row = (r, f, t) =>
    r.map((v, i) => v * f + divisor[i] * (t - (size / 2) * f));
  camera.position.set(0, 0, back ? 100 : -100);
  camera.rotation.set(0, back ? 0 : Math.PI, 0);
  camera.updateMatrixWorld();
  camera.projectionMatrix
    .set(
      ...row(x, (2 * scale) / w, (2 * dx) / w),
      ...row(y, (-2 * scale) / h, (-2 * dy) / h),
      0,
      0,
      (back ? -1 : 1) / 50,
      0,
      ...divisor,
    )
    .multiply(camera.matrixWorld);
  camera.projectionMatrixInverse.copy(camera.projectionMatrix).invert();
  return { visible, file };
}

const fragmentShader = `
  varying vec2 v;
  uniform vec3 frame;
  uniform sampler2D photo, model;
  uniform float blend, background;
  uniform int mode;
  vec3 sceneAt(vec2 p){
    vec4 s=texture2D(model,(p-0.5)*frame.z+0.5-frame.xy*0.5);
    return sRGBTransferOETF(s).rgb+(1.-s.a)*vec3(background);
  }
  vec2 photoUV(vec2 p){
    vec2 size=vec2(textureSize(photo,0));
    return (p-.5)*vec2(1.,size.x/size.y)+.5;
  }
  vec2 grey(vec2 p){
    vec3 l=vec3(.299,.587,.114);
    return vec2(dot(texture2D(photo,photoUV(p)).rgb,l),dot(sceneAt(p),l));
  }
  void main(){
    vec2 imageUV=photoUV(v);
    if(any(lessThan(imageUV,vec2(0.)))||any(greaterThan(imageUV,vec2(1.)))) discard;
    if(mode==0){
      gl_FragColor=vec4(mix(texture2D(photo,imageUV).rgb,sceneAt(v),blend),1.);
      return;
    }
    vec2 pair=grey(v);
    if(mode==1){
      vec2 px=1./vec2(textureSize(model,0));
      vec2 dx=grey(v+vec2(px.x,0.))-grey(v-vec2(px.x,0.));
      vec2 dy=grey(v+vec2(0.,px.y))-grey(v-vec2(0.,px.y));
      pair=2.*(sqrt(dx*dx+dy*dy)-.039);
    }
    gl_FragColor=vec4(pair.x,pair.y,pair.y,1.);
  }`;

export function comparison(renderer, schedule) {
  const target = new T.WebGLRenderTarget(1, 1);
  const loader = new T.TextureLoader();
  const photos = new Map();
  const uniforms = {
    photo: { value: null },
    model: { value: target.texture },
    mode: { value: 0 },
    blend: { value: 0.5 },
    background: { value: 1 },
  };
  const mix = new FullScreenQuad(
    new T.ShaderMaterial({
      uniforms,
      fragmentShader,
      vertexShader: `
 varying vec2 v;
 uniform vec3 frame;
 void main(){
 v=(uv-0.5+0.5*frame.xy)/frame.z+0.5;
 gl_Position=vec4(position.xy,0.,1.);
 }`,
      depthTest: false,
      depthWrite: false,
    }),
  );
  uniforms.frame = { value: new T.Vector3() };
  return {
    target,
    draw(file, state, zoom, dx, dy, w, h) {
      if (!photos.has(file))
        photos.set(file, loader.load("./overlays/" + file, schedule));
      uniforms.photo.value = photos.get(file);
      uniforms.mode.value = state.compare;
      uniforms.background.value =
        file.endsWith(".webp") || file === "plan.jpg" ? 1 : 0.09;
      uniforms.blend.value = state.blend / 100;
      uniforms.frame.value.set((-2 * dx) / w, (2 * dy) / h, zoom);
      renderer.setRenderTarget(null);
      renderer.clear();
      mix.render(renderer);
    },
  };
}
