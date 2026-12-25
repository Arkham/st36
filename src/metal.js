import * as T from "three";
import { screwTipZ, surfaceFor } from "./finishes.js";

function studio(renderer) {
  const sky = new T.Mesh(
    new T.SphereGeometry(10, 64, 32),
    new T.ShaderMaterial({
      side: T.BackSide,
      vertexShader:
        "varying vec3 d; void main(){d=position; gl_Position=projectionMatrix*modelViewMatrix*vec4(position,1.);}",
      fragmentShader: `
        varying vec3 d;
        float lobe(vec3 at,float width){return exp((dot(normalize(d),normalize(at))-1.)*width);}
        void main(){
          float lift=abs(normalize(d).z);
          vec3 c=mix(vec3(.13,.13,.135),vec3(.56,.55,.545),lift*lift);
          c+=vec3(2.1,2.02,1.9)*lobe(vec3(.5,.75,.9),7.);
          c+=vec3(.72,.76,.84)*lobe(vec3(-.9,-.3,.5),6.);
          c+=vec3(1.5,1.52,1.6)*lobe(vec3(-.5,-.5,-.9),6.);
          gl_FragColor=vec4(c,1.);
        }`,
    }),
  );
  const generator = new T.PMREMGenerator(renderer);
  const map = generator.fromScene(new T.Scene().add(sky), 0.02);
  generator.dispose();
  sky.geometry.dispose();
  sky.material.dispose();
  return map;
}

export function lightStudio(scene, renderer) {
  scene.environment = studio(renderer).texture;
  const ambient = new T.AmbientLight(0xd8dfe9);
  const key = new T.DirectionalLight(0xfff5e6, 1.15);
  key.position.set(22, 26, 38);
  const fill = new T.DirectionalLight(0xd9dfe8, 0.5);
  fill.position.set(-28, -18, 22);
  const rim = new T.DirectionalLight(0xffd79d, 0.75);
  rim.position.set(4, -30, -16);
  const dialKey = new T.DirectionalLight(0xf3f6fc, 1.3);
  dialKey.position.set(-16, -14, -34);
  scene.add(key, fill, rim, dialKey, ambient);

  // Give oblique stacks broad fill without flattening the face-on reflections.
  const axis = new T.Vector3();
  return (stack, orientation) => {
    const z = axis.set(0, 0, 1).applyQuaternion(orientation).z;
    const grazing = stack ? 1 - z * z : 0;
    scene.environmentIntensity = 0.82 + 0.31 * grazing;
    ambient.intensity = 0.2 + 0.65 * grazing;
  };
}
// A repeatable, mipmapped scratch field lets the grain fade into the polish
// below pixel size instead of flickering as a wheel turns.
function grind() {
  const n = 512;
  const pixels = new Uint8Array(n * n);
  let seed = 0x3600;
  for (let i = 0; i < pixels.length; i++) {
    seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0;
    pixels[i] = seed >>> 24;
  }
  const field = new T.DataTexture(pixels, n, n, T.RedFormat);
  field.wrapS = field.wrapT = T.RepeatWrapping;
  field.minFilter = T.LinearMipMapLinearFilter;
  field.magFilter = T.LinearFilter;
  field.generateMipmaps = true;
  field.anisotropy = 4;
  field.needsUpdate = true;
  return field;
}
const scratches = grind();

// Cut all four decks in the assembled XY frame, before any exploded offsets.
const wavePath = `
 const float pitchMM=4.08;
 float row=uvMM.y/pitchMM+.515;
 float t=fract(row);
 float rise=t*pitchMM+.028;
 float pathX=sqrt(rise*(19.6-rise));
 float trace=uvMM.x-pathX;
`;

// Unit-space derivative of the shallow concave flutes. Only the raised
// deck carries the stamp; the lower sinks, walls and bevels stay polished.
const flutes = `
 float footprint=max(fwidth(row),.0001);
 float deck=smoothstep(extentZ.y-.002,extentZ.y-.0001,heightMM)*(1.-smoothstep(.12,.48,footprint));
 float seam=min(t,1.-t);
 float edge=1.-smoothstep(.0,.007+footprint,seam);
 float rake=.178*(2.*t-1.)*(1.-edge);
 // Narrow cuts between flat lands: about a quarter of each feed is groove.
 float lane=fract(trace/.38+.25*floor(row))-.5;
 float laneAA=fwidth(trace)/.38;
 float far=smoothstep(.3,.9,laneAA);
 float cut=mix(1.-smoothstep(.07,.17+laneAA,abs(lane)),.25,far);
 float ridges=cut*clamp(lane/.09,-1.,1.)*(1.-far);
 float rate=(9.8-rise)/pathX;
 vec3 grainView=normalMatrix*vec3(1.,-rate,0.);
 normal=normalize(normal-deck*(rake*normalize(acrossView)+.07*ridges*normalize(grainView)));
`;
// Seiko's corundum shader works in display space. The contact pass expects linear light.
const corundum = `
 vec3 N=normal;
 vec3 eye=vec3(vViewPosition.xy*projectionScale*13.,1.);
 vec3 R=reflect(normalize(vec3(-eye.xy*.046,-1.)),N);
 vec3 base=sRGBTransferOETF(diffuseColor).rgb;
 vec3 c;
   vec3 viewDir=normalize(vec3(-eye.xy*.012,1.));
   float fresnel=pow(1.-abs(dot(N,viewDir)),2.2);
   vec3 soft=normalize(vec3(.015,.61,1.));
   float window=pow(max(0.,dot(R,soft)),22.);
   float strip=pow(max(0.,dot(R,normalize(vec3(-.14,-.84,.56)))),35.);
   float cavity=clamp(.36+.54*N.z+.28*R.y,0.,1.);
   c=base*mix(.38,.86,cavity);
   float glare=clamp(.035+fresnel*.6+window*.72+strip,0.,1.);
   c=mix(c,vec3(1.,.89,.94),glare);
   diffuseColor.a=mix(opacity,1.,glare);
 outgoingLight=sRGBTransferEOTF(vec4(c,1.)).rgb+totalEmissiveRadiance;
`;

// A burnished journal reflects long studio strips, not a brushed grain.
// Broaden the reflected strips on subpixel pivots to keep them from sparkling.
const pivotFinish = `
 vec3 R=reflect(vec3(0.,0.,-1.),normal);
 vec2 q=uvMM-originMM;
 float face=smoothstep(.84,.99,abs(normal.z));
 vec2 slope=radialView.xy*length(q)/max(.0001,length(radialView));
 float field=dot(R.xy,vec2(.928,-.372))+.16+face*dot(slope,vec2(1.7,-.65));
 float aa=clamp(fwidth(field)*.55,.007,.33);
 float key=smoothstep(-aa,aa,field)*(1.-smoothstep(.54-aa,.54+aa,field));
 float rim=1.-smoothstep(.04,.076+aa,abs(field+.51));
 float strip=1.-smoothstep(.012,.025+aa,abs(field+.118));
 vec3 silver=vec3(.012,.017,.026)+vec3(.93,.96,1.)*(key+.68*rim+.84*strip);
 if(tip || surface==s_pivot) outgoingLight=.14*outgoingLight+.91*silver+totalEmissiveRadiance;
`;

const wheelFinish = `
 vec2 q=uvMM-originMM;
 float radius=length(q)/pieceRadius;
 float widthAA=max(.00015,fwidth(radius)*.55);
 float ring=1.-smoothstep(.92,.998,abs(stockNormal.z))*(1.-smoothstep(brushLimit-widthAA,brushLimit+widthAA,radius));
 vec3 reflection=reflect(vec3(0.,0.,-1.),normal);
 vec2 radial=normalize(radialView.xy+vec2(.00001,0.));
 vec2 panelAxis=vec2(.849,-.528);
 float oblique=dot(reflection.xy,panelAxis);
 float d=oblique+.37*dot(radial*radius,panelAxis)+.134;
 float flare=smoothstep(-.12,.135,sin(4.6*d));
 vec3 mirror=vec3(.014,.017,.023)+vec3(.89,.90,.92)*flare;
 mirror+=vec3(.079)*exp(-18.*abs(d));
 mirror*=.8+.23*abs(normal.z);
 float theta=atan(q.y,q.x)/6.2831853;
 vec2 azimuth=vec2(-q.y,q.x)/(6.2831853*max(.001,dot(q,q)));
 vec2 tracks=vec2(theta,radius);
 vec2 dx=vec2(dot(azimuth,dFdx(q)),dFdx(radius));
 vec2 dy=vec2(dot(azimuth,dFdy(q)),dFdy(radius));
 float rays=textureGrad(scratches,tracks*vec2(3.,.009),dx*vec2(3.,.009),dy*vec2(3.,.009)).r-.5;
 float silk=textureGrad(scratches,tracks*vec2(7.,.043),dx*vec2(7.,.043),dy*vec2(7.,.043)).r-.5;
 float fan=dot(radial,normalize(vec2(.83,.45)+reflection.xy*.52));
 vec3 satin=vec3(.457,.475,.504)*(.88+.22*fan*fan+.51*rays+.34*silk+.13*oblique);
 float bevel=1.-smoothstep(0.,.004+widthAA,abs(radius-brushLimit));
 outgoingLight=mix(satin,mirror,ring)+vec3(.12)*bevel+totalEmissiveRadiance;
`;

const silver = `vec3 R=reflect(vec3(0.,0.,-1.),normal);
 vec2 spot=vViewPosition.xy*projectionScale;
 float mirror=panels(R.xy-.58*spot+vec2(.015,.035));
 float strip=exp(-85.*pow(abs(R.x-.55*R.y+spot.x*.52+.23*spot.y+.16),2.));
 outgoingLight*=.73+.53*mirror+.28*strip;
 float gloss=pow(max(0.,cos(14.*(dot(R.xy,vec2(.91,.42))+.2*spot.x)-1.4)),9.);
 outgoingLight+=vec3(.13,.15,.18)*gloss;
 outgoingLight+=vec3(.85,.91,1.)*(.15*mirror*mirror+.2*strip);
 vec3 over=max(vec3(0.),outgoingLight-.72);
 outgoingLight=min(outgoingLight,vec3(.72))+.28*(1.-exp(-over/.35));`;
const gilt = `
 vec2 radial=uvMM-originMM;
 vec2 reflected=reflect(vec3(0.,0.,-1.),normal).xy;
 float azimuth=atan(radial.y,radial.x)+.72*reflected.x+.48*reflected.y;
 float fan=cos(2.*azimuth-2.9);
 float spec=pow(max(0.,cos(3.*azimuth+.95)),12.);
 float panel=panels(reflected-.38*vViewPosition.xy*projectionScale);
 vec3 hue=diffuseColor.rgb;
 outgoingLight=outgoingLight*.63+hue*(.32+.17*fan+.3*spec+.32*panel)*grain;
 outgoingLight+=vec3(1.,.86,.49)*(.34*spec+.22*pow(panel,3.));
 outgoingLight+=vec3(.53,.51,.37)*(.53+.47*cos(4.*azimuth))*(1.-abs(normal.z));
`;
// Train wheels are lapped flat: one straight grain across rim, arms and hub.
const grained = `
 vec2 reflected=reflect(vec3(0.,0.,-1.),normal).xy;
 float panel=panels(reflected-.38*vViewPosition.xy*projectionScale);
 vec3 hue=diffuseColor.rgb;
 outgoingLight=outgoingLight*.66+hue*(.37+.36*panel);
 outgoingLight+=vec3(1.,.86,.49)*.24*pow(panel,3.);
 outgoingLight*=1.+1.7*hairline;
`;
// The spring edges and polished drum floor catch the same studio strips.
const barrelLight = `
 vec2 direction=normalize(radialView.xy+vec2(.00001));
 float phase=atan(direction.y,direction.x)+dot(normal.xy,vec2(.84,.58));
 float band=pow(abs(cos(phase-.64)),18.);
 float glint=pow(abs(cos(phase+.98)),65.);
`;
const drumFinish =
  barrelLight +
  `
 vec2 radial=uvMM-originMM;
 if(stockNormal.z<-.9 || dot(stockNormal.xy,radial)<-.5){
   outgoingLight*=.78+.22*band;
   outgoingLight+=vec3(.81,.88,1.)*(.12+.6*band+.6*glint);
 }
`;
// A nearly edge-on facet can slip between samples as the hand advances.
// Measure its projected width from the axial rise of the dial-hand profile.
const lacquer = `
 vec3 ray=reflect(vec3(0.,0.,-1.),normal);
 vec2 r=ray.xy-.57*vViewPosition.xy*projectionScale;
 float panel=panels(r);
 float flash=exp(-120.*pow(abs(r.x+.54*r.y+.12),2.));
 outgoingLight*=.61+.66*panel+.29*flash;
 outgoingLight+=diffuseColor.rgb*(.15*panel*panel+.19*flash);
 outgoingLight+=vec3(.17*flash+.12*pow(1.-abs(normal.z),2.));
 float rise=abs(stockNormal.z)<.1 ? .034 : .103;
 float width=rise/max(1.e-6,length(vec2(dFdx(heightMM),dFdy(heightMM))));
 outgoingLight=mix(.52*diffuseColor.rgb+totalEmissiveRadiance,outgoingLight,smoothstep(.5,2.5,width));
 `;
const waves = `
 vec3 bounce=reflect(vec3(0.,0.,-1.),normal);
 float lobe=dot(bounce.xy,vec2(.25,.968))+.014*uvMM.x;
 float softbox=exp(-25.*pow(abs(lobe-.18),2.));
 float glint=exp(-410.*pow(abs(lobe+.03),2.));
 float lip=exp(-55.*t);
 float finish=(.6+.49*softbox+.16*glint+.3*lip-.29*edge)*(1.-.62*cut);
 grain=mix(.95,finish,deck);
 `;
const plate = `
 float crosswise=uvMM.x*.73-uvMM.y*.68;
 vec2 reflection=reflect(vec3(0.,0.,-1.),normal).xy-.54*vViewPosition.xy*projectionScale;
 float silver=dot(outgoingLight,vec3(.2126,.7152,.0722));
 float light=exp(-12.*pow(abs(dot(reflection,vec2(.68,.73))-.15),2.));
 outgoingLight=vec3(.935,.973,1.)*(.64*silver+.18+.22*light);
 // Bores are turned bright: shaded at the top, with a crescent opposite.
 float bore=1.-smoothstep(.93,.995,abs(stockNormal.z));
 float facing=dot(normalize(normal.xy+vec2(.00001)),vec2(.77,.64));
 float turned=.2+.3*smoothstep(-.8,.4,facing)+.52*smoothstep(.5,.96,facing)+.035*groove(heightMM*22.);
 outgoingLight=mix(outgoingLight,vec3(.95,.965,.985)*turned,.82*bore);
 grain=.99+.035*coverage*groove(crosswise*28.);
 `;
// Millimetre-space grain on exposed lands. Polished shoulders and bores
// must not inherit the grain on the deck above them.
const brushPattern = `
    vec3 stock=vec3(uvMM-originMM,heightMM-heightOrigin);
    float face=smoothstep(.92,.998,abs(stockNormal.z));
    float coverage=face;
    float feed=length(stock.xy);
    float grain=1.;
    if(surface==s_waves){
      stock=vec3(uvMM,heightMM);
      coverage*=smoothstep(extentZ.y-.002,extentZ.y-.0001,heightMM);
      ${wavePath}
      feed=trace;
      ${flutes}
      ${waves}
    }else if(surface==s_plate){
      coverage*=1.-smoothstep(.002,.012,min(abs(heightMM-extentZ.x),abs(heightMM-extentZ.y)));
      feed=dot(stock.xy,vec2(-.28,.96));
    }else if(surface==s_stem){
      coverage=1.-abs(stockNormal.x);
      feed=stock.x;
    }else if(surface==s_barrel){
      coverage*=step(0.,stockNormal.z);
    }else if(surface==s_housing){
      coverage*=smoothstep(.38,.399,abs(stock.z));
    }else if(surface==s_nickel || surface==s_giltWheel){
      feed=stock.x;
    }
    vec2 track=vec2(dot(stock,vec3(.86,-.46,.23)),feed);
    float sweep=texture2D(scratches,track*vec2(.0019,.017)).r-.5;
    float fine=texture2D(scratches,track*vec2(.005,.073)).r-.5;
    float silk=texture2D(scratches,track*vec2(.016,.221)).r-.5;
    float hairline=coverage*(.09*sweep+.18*fine+.11*silk);
    roughnessFactor=mix(.145,roughnessFactor+hairline*.32,coverage);
`;

// Fit the slope of the 36 rounded flutes in the transverse plane so the
// studio strips don't ripple across long, narrow tessellation triangles.
const gripNormal = `
 if(abs(stockNormal.x)<.1){
   vec2 radial=vec2(uvMM.y-originMM.y,heightMM-heightOrigin);
   float a=atan(radial.y,radial.x);
   float s=sin(36.*a);
   float slopeAngle=atan(s*(1.08+.51*s*s));
   normal=normalize(normalMatrix*vec3(0.,cos(a+slopeAngle),sin(a+slopeAngle)));
 }
`;

const clearPolish = `
 vec3 ray=reflect(vec3(0.,0.,-1.),normal);
 vec2 q=radialView.xy*length(uvMM-originMM)/max(.0001,length(radialView));
 float d=dot(ray.xy,vec2(.89,-.455))+.325*dot(q,vec2(.89,-.455))/pieceRadius+.195;
 float aa=max(.025,.65*fwidth(d));
 float flash=smoothstep(-aa,aa,sin(5.*d));
 vec3 mirror=vec3(.018,.022,.03)+vec3(.89,.9,.93)*flash;
 mirror*=.83+.17*abs(normal.z);
 if(surface==s_screw){
   float top=smoothstep(.01,.105,heightMM-heightOrigin);
   mirror=mix(vec3(.097,.11,.133),mirror,top);
 }
 if(!shaft && !tip) outgoingLight=.12*outgoingLight+.88*mirror+totalEmissiveRadiance;
`;
const bluePolish = `
 vec3 ray=reflect(vec3(0.,0.,-1.),normal);
 vec2 local=radialView.xy*length(uvMM-originMM)/max(.0001,length(radialView))/pieceRadius;
 float band=dot(ray.xy+.38*local,vec2(.82,.573));
 float gleam=smoothstep(-.25,.18,cos(6.4*band-1.65));
 float lip=1.-smoothstep(.015,.09,abs(abs(stockNormal.z)-.706));
 outgoingLight=outgoingLight*.26+mix(vec3(.001,.006,.02),vec3(.018,.109,.236),gleam);
 outgoingLight+=vec3(.28,.47,.72)*lip+vec3(.1,.16,.18)*pow(max(0.,cos(10.*band-.9)),18.);
`;
const springSteel = `
 vec3 ray=reflect(vec3(0.,0.,-1.),normal);
 float gleam=pow(max(0.,cos(6.4*ray.x-4.2*ray.y+1.3)),4.);
 outgoingLight=outgoingLight*(.72+.32*gleam)+vec3(.17,.19,.23)*gleam;
`;
const mainspring =
  barrelLight +
  `
 outgoingLight+=vec3(.81,.88,1.)*(.26*band+.32*glint)*abs(stockNormal.z);
`;
const dial = `
 float face=abs(stockNormal.z);
 float lip=1.-smoothstep(.01,.12,abs(face-.707));
 float visibleLip=smoothstep(.3,1.6,.052/max(.0001,length(vec2(dFdx(heightMM),dFdy(heightMM)))));
 grain=(.91+.055*noiseMM(uvMM*125.)*(1.-smoothstep(.004,.016,length(fwidth(uvMM)))))*mix(.28,1.,smoothstep(.1,.95,face));
 outgoingLight+=vec3(.09)*lip*visibleLip*max(0.,dot(normal,normalize(vec3(-.35,.73,.45))));
`;
// Recess floors keep the rings of the tool that cut them, and its bow-tie glare.
const turnedFloors = `
 if(turningCount>0 && stockNormal.z>.99 && heightMM<extentZ.y-.01){
   for(int i=0;i<turningCount;i++){
     vec4 pit=turnings[i];
     vec2 arm=uvMM-pit.xy;
     float d=length(arm);
     if(d<pit.z||d>pit.w)continue;
     float rings=texture2D(scratches,vec2(.0021*atan(arm.y,arm.x),d*.31)).r-.5;
     float coarse=texture2D(scratches,vec2(.0013,d*.083)).r-.5;
     vec2 across=normalize(arm+vec2(.0001));
     float glare=pow(abs(dot(across,normalize(vec2(.55,.83)+.4*reflect(vec3(0.,0.,-1.),normal).xy))),9.);
     outgoingLight*=.9+.34*rings+.2*coarse+.2*glare;
     break;
   }
 }
`;
const goldFan =
  "grain=.8+.24*cos(2.*atan(uvMM.y-originMM.y,uvMM.x-originMM.x)+normal.y*4.);";

function alloy(color, roughness) {
  return { color, roughness, metalness: 0.91, program: "polish" };
}
function brushed(color, roughness) {
  return { ...alloy(color, roughness), program: "brush" };
}
function coating(color) {
  return { color, metalness: 0.06, roughness: 0.86, program: "polish" };
}
function ruby(color, through) {
  return { color, metalness: 0.12, roughness: 0.14, through, program: "ruby" };
}

const mirrorSteel = { ...alloy(0xdde5ee, 0.055), metalness: 1 };
const mirrorTint = new T.Color(mirrorSteel.color).toArray().join(",");

const surfaces = {
  dial: coating(0x15161a),
  ink: coating(0xf3eee0),
  lume: coating(0xd4e1b9),
  enamel: coating(0xf8fbff),
  lacquer: alloy(0x3e444f, 0.205),
  cap: ruby(0x823065, [0.385, 0.085, 0.215]),
  bearing: ruby(0x712458, [0.255, 0.031, 0.14]),
  pallet: ruby(0xdf4480, [0.3, 0.045, 0.11]),
  pivot: mirrorSteel,
  waves: brushed(0xe2e5ea, 0.295),
  plate: brushed(0xe7edf6, 0.345),
  blued: alloy(0x104678, 0.16),
  screw: alloy(0xe6e8eb, 0.095),
  blackPolish: alloy(0xc6cbd1, 0.1),
  polished: alloy(0xe4e8ed, 0.085),
  sunburst: alloy(0xe3e7ee, 0.19),
  bright: alloy(0xced5de, 0.15),
  machined: alloy(0xb8bec7, 0.39),
  nickel: brushed(0xd4d6d8, 0.36),
  housing: brushed(0xd7dbe0, 0.29),
  turned: brushed(0xd7dbe0, 0.29),
  silverWheel: brushed(0xd8dce1, 0.3),
  escape: alloy(0xd1dae5, 0.19),
  pinion: alloy(0xc5ccd6, 0.17),
  staked: brushed(0x5b626b, 0.235),
  ribbon: alloy(0x87929e, 0.28),
  mainspring: alloy(0x87929e, 0.21),
  wire: alloy(0xb7c0ce, 0.18),
  stem: brushed(0xc8ced6, 0.265),
  rubber: coating(0x242526),
  flutes: alloy(0xcad0d7, 0.245),
  gold: alloy(0xf4bf54, 0.14),
  chaton: brushed(0xe8b85c, 0.22),
  rim: alloy(0xf2b853, 0.165),
  spokes: alloy(0xe3b65c, 0.32),
  giltWheel: brushed(0xf2b853, 0.26),
  barrel: brushed(0xc6ccd4, 0.32),
  brassPost: alloy(0xc89346, 0.32),
};

// Uniform branches let every part in a family share one linked program.
const names = Object.keys(surfaces);
const surfaceIds = names
  .map((name, i) => `const int s_${name}=${i};`)
  .join("\n");

const brushedLight = `
  if(surface==s_plate){ ${plate} }
  outgoingLight*=max(.09,grain);
  if(surface==s_giltWheel){ ${grained} }
  else if(surface==s_chaton){ ${gilt} }
  else if(surface==s_staked){
    float seat=length(uvMM-originMM)/pieceRadius;
    float faceLight=smoothstep(.88,.99,stockNormal.z);
    float ends=smoothstep(.77,.82,seat)*smoothstep(.12,.145,heightMM-heightOrigin);
    outgoingLight=outgoingLight*.64+vec3(.64,.67,.7)*ends*faceLight;
    outgoingLight+=vec3(.08,.09,.1)*pow(max(0.,normal.z),12.);
  }else{
    ${silver}
    if(surface==s_housing) outgoingLight+=vec3(.24,.25,.27)*(face-coverage)*(.42+.58*mirror);
    if(surface==s_barrel){ ${drumFinish} }
  }
  outgoingLight*=1.+hairline;
`;

const polish = `
  if(surface==s_flutes){ ${gripNormal} }
  bool tip=hasTip && abs(stockNormal.z)>.999 && abs(heightMM-tipZ)<.0001;
  bool shaft=hasTip && abs(heightMM-heightOrigin)>.20001;
  if(shaft){
    roughnessFactor=.29;
    diffuseColor.rgb=vec3(.48,.53,.59);
  }
  if(tip){
    roughnessFactor=${mirrorSteel.roughness};
    metalnessFactor=${mirrorSteel.metalness.toFixed(1)};
    diffuseColor.rgb=vec3(${mirrorTint});
  }
`;

const polishedLight = `
  float grain=1.;
  if(surface==s_dial){ ${dial} }
  else if(surface==s_enamel) grain=1.03+.18*normal.x;
  else if(surface==s_lacquer) grain=.54+1.3*abs(normal.x)+.83*abs(normal.y);
  else if(surface==s_rim){ ${goldFan} }
  outgoingLight*=max(.09,grain);
  // Keep derivative calculations in uniform branches across screw edges.
  if(hasTip || surface==s_pivot){ ${pivotFinish} }
  if(surface==s_screw || surface==s_blackPolish || surface==s_polished){ ${clearPolish} }
  else if(surface==s_lacquer){ ${lacquer} }
  else if(surface==s_blued){ ${bluePolish} }
  else if(surface==s_sunburst){ ${wheelFinish} }
  else if(surface==s_bright || surface==s_escape || surface==s_pinion || surface==s_flutes){
    ${silver}
  }else if(surface==s_ribbon || surface==s_wire || surface==s_mainspring){
    ${springSteel}
    if(surface==s_mainspring){ ${mainspring} }
  }else if(surface==s_gold || surface==s_rim || surface==s_spokes){
    ${gilt}
  }
`;

const programs = {
  brush: { prepare: brushPattern, light: brushedLight + turnedFloors },
  polish: { prepare: polish, light: polishedLight + turnedFloors },
  ruby: { prepare: "", light: corundum },
};
const maxTurnings = 16;

export function metal(id, paint, box, piece = 0, turnings = []) {
  const name = surfaceFor(id, paint, piece);
  const { color, roughness, metalness, program, through } = surfaces[name];
  const { prepare, light } = programs[program];
  const center = box.getCenter(new T.Vector3());
  const material = new T.MeshStandardMaterial({ color, roughness, metalness });
  material.userData.isRuby = !!through;
  if (through) {
    // Add the surface reflection to the metal seen through the ruby.
    // Channel-specific absorption preserves red without a second scene pass.
    material.transparent = true;
    material.opacity = 0.76;
    material.blending = T.CustomBlending;
    material.blendSrc = T.OneFactor;
    material.blendDst = T.ConstantColorFactor;
    material.blendColor.fromArray(through);
    material.blendSrcAlpha = T.OneFactor;
    material.blendDstAlpha = T.OneMinusSrcAlphaFactor;
  }
  material.userData.surface = name;
  const tipZ = screwTipZ(id, piece, box);
  const varyings =
    "varying vec2 uvMM;varying float heightMM;varying vec2 projectionScale;varying vec3 acrossView,stockNormal;";
  material.customProgramCacheKey = () => program;
  material.onBeforeCompile = (shader) => {
    shader.uniforms.surface = { value: names.indexOf(name) };
    shader.uniforms.tipZ = { value: tipZ ?? 0 };
    shader.uniforms.hasTip = { value: tipZ !== null };
    // The polished taper starts at the edge of the raised sunburst face.
    const radius = (box.max.x - box.min.x) / 2;
    shader.uniforms.brushLimit = {
      value: (id === "ratchet" ? 5.61 : 3.39) / radius,
    };
    shader.uniforms.scratches = { value: scratches };
    shader.uniforms.turningCount = { value: turnings.length };
    if (turnings.length) {
      const pits = new Float32Array(maxTurnings * 4);
      pits.set(turnings.flat());
      shader.uniforms.turnings = { value: pits };
    }
    shader.uniforms.heightOrigin = {
      value: tipZ === null ? center.z : box.max.z - 0.2,
    };
    shader.uniforms.pieceRadius = { value: radius };
    shader.uniforms.extentZ = {
      value: new T.Vector2(box.min.z, box.max.z),
    };
    shader.uniforms.originMM = { value: new T.Vector2(center.x, center.y) };
    shader.vertexShader =
      varyings +
      "uniform vec2 originMM;varying vec3 radialView;\n" +
      shader.vertexShader.replace(
        "#include <begin_vertex>",
        "#include <begin_vertex>\nuvMM=position.xy;stockNormal=normal;radialView=normalMatrix*vec3(position.xy-originMM,0.);heightMM=position.z;acrossView=normalMatrix*vec3(0.,1.,0.);projectionScale=vec2(projectionMatrix[0][0],projectionMatrix[1][1]);",
      );
    shader.fragmentShader =
      `${varyings}
${surfaceIds}
 uniform int surface, turningCount;
 uniform vec4 turnings[${maxTurnings}];
 uniform mat3 normalMatrix;
 varying vec3 radialView;
 uniform bool hasTip;
 uniform float brushLimit, heightOrigin, pieceRadius, tipZ;
 uniform vec2 originMM, extentZ;
 uniform sampler2D scratches;
 float panels(vec2 r){
   float across=dot(r,vec2(.55,.83)),along=dot(r,vec2(.83,-.55));
   float key=smoothstep(-.12,.16,across)*(1.-smoothstep(.16,.48,across));
   float strip=smoothstep(-.52,-.3,across)*(1.-smoothstep(-.3,-.08,across));
   return clamp((key+.65*strip)*(1.-.35*smoothstep(.1,.6,abs(along)))+.16*across,0.,1.);
 }

 float noiseMM(vec2 p){return fract(sin(dot(floor(p),vec2(12.9898,78.233)))*43758.545);}
 float groove(float f){return sin(f*6.2831853)*(1.-smoothstep(.32,.95,fwidth(f)));}
 ` +
      shader.fragmentShader
        .replace(
          "#include <normal_fragment_maps>",
          "#include <normal_fragment_maps>\n" + prepare,
        )
        .replace(
          "#include <opaque_fragment>",
          light + "\n#include <opaque_fragment>",
        );
  };
  return material;
}
