// SPDX-License-Identifier: Apache-2.0
import * as T from '../../vendor/three.module.mjs';
import {shell} from './shell.mjs';
import {boxes} from './variations.mjs';

// Coordinates in metres keep the scale of the fibres and the 55 mm tape
// constant when cartons of different sizes share the same instanced draw.
const vary = `
centroid varying vec2 sheet;
centroid varying vec2 faceUV;
flat varying vec2 sheetSize;
flat varying vec2 panel;
`;
const coords = `
  bool broad = panelIndex == 0.;
  bool lid = panelIndex == 2.;
  panel = vec2(panelIndex, cartonSpec.w);
  faceUV = uv;
  sheetSize = vec2(broad ? cartonSpec.z : cartonSpec.x, lid ? cartonSpec.z : cartonSpec.y);
  sheet = (uv-.5) * sheetSize;
  vMapUv = sheet/.29 + .5;
  vBumpMapUv = vMapUv;
`;
const printing = `
  vec2 edge = max(vec2(0.),.5-abs(faceUV-.5))*sheetSize;
  vec2 atlas = (vec2(min(panel.x,2.),panel.y)+vec2(faceUV.x,1.-faceUV.y))/vec2(3.,PANEL_ROWS);
  vec3 ink = texture2D(printMap,atlas).rgb;
  float dotGain = smoothstep(.001,.005,min(edge.x,edge.y));
  diffuseColor.rgb *= mix(vec3(1.),pow(ink,vec3(1.38))*.96+.04,dotGain);
  float top = step(1.5,panel.x)*(1.-step(2.5,panel.x));
  float endCap = step(.5,panel.x)*(1.-step(1.5,panel.x));
  float across = sheet.x + .002*sheet.y;
  float weave = sin(910.*across+sin(150.*sheet.y));
  float s = abs(across) + .00018*weave;
  float edgeWidth = max(.0002,fwidth(across));
  float tail = 1.-smoothstep(.068,.070,sheetSize.y*.5-sheet.y);
  float tape = (1.-smoothstep(.0275-edgeWidth,.0275+edgeWidth,s))*(top+endCap*tail);
  float split = 1.-smoothstep(.0006,.0014+edgeWidth,abs(sheet.x));
  float edgeLine = 1.-smoothstep(.0004,.0018+edgeWidth,abs(s-.0275));
  // Integrate the narrow edge ink over the pixel footprint. MSAA can
  // interpolate a fragment centre beyond the physical edge of the panel.
  float inkScale = min(1., .0023 / max(.00001, length(fwidth(sheet))));
  float edgeShadow = .28*exp(-min(edge.x,edge.y)*430.)*inkScale;
  float corrugation = sin(960.*sheet.x)*.012;
  diffuseColor.rgb *= 1.-split*.72*top*inkScale-edgeShadow+(corrugation-.1*edgeLine)*inkScale*(top+endCap*tail);
  diffuseColor.rgb = mix(diffuseColor.rgb,diffuseColor.rgb*vec3(.84,.88,.91)+.025,tape);
  if(panel.x>2.5) diffuseColor.rgb=vec3(.024,.011,.006);
  if(panel.x>3.5){
    float flute = .5+.5*cos(370.*faceUV.x+5.*faceUV.y);
    float liner = smoothstep(.35,.44,abs(faceUV.y-.5));
    diffuseColor.rgb=vec3(.38,.19,.075)*(.12+.45*flute+.55*liner)*(1.-.72*faceUV.y);
  }
`;

export function board({kraft,print,rows=boxes.length,environment=null}) {
  const mat=new T.MeshPhysicalMaterial({map:kraft,bumpMap:kraft,bumpScale:.00028,
    roughness:.89,metalness:0,clearcoat:1,clearcoatRoughness:.10,envMap:environment,envMapIntensity:.85});
  mat.defines.PANEL_ROWS=rows.toFixed(1);
  mat.onBeforeCompile=shader=>{
    shader.uniforms.printMap={value:print};
    shader.vertexShader=vary+'attribute float panelIndex; attribute vec4 cartonSpec;\n'+
      shader.vertexShader.replace('#include <uv_vertex>','#include <uv_vertex>\n'+coords);
    shader.fragmentShader=vary+'uniform sampler2D printMap;\n'+shader.fragmentShader
      .replace('#include <map_fragment>','#include <map_fragment>\n'+printing)
      .replace('#include <roughnessmap_fragment>',`#include <roughnessmap_fragment>
        roughnessFactor = mix(.89 + .08*diffuseColor.g, .18+.03*weave*inkScale, tape);`)
      .replace('#include <clearcoat_normal_fragment_maps>',`#include <clearcoat_normal_fragment_maps>
        // Packing film bridges the lid split and wrinkles across the seam.
        // Filter out ripples when the tape becomes subpixel.
        float ripple = sin(180.*sheet.y+sin(242.*across));
        float ridge = exp(-abs(across)*310.);
        float film = (.00015*ripple+.000035*weave-.00042*ridge)*inkScale;
        vec2 slope=vec2(dFdx(film),dFdy(film))/max(vec2(.000001),vec2(length(dFdx(sheet)),length(dFdy(sheet))));
        clearcoatNormal = perturbNormalArb(-vViewPosition,clearcoatNormal,slope,faceDirection);
        normal=normalize(mix(normal,clearcoatNormal,tape*.82));`)
      .replace('#include <lights_physical_fragment>',`#include <lights_physical_fragment>
        material.clearcoat *= tape;`);
  };
  return mat;
}

export function cartons(scene, stock, capacity) {
  const material=board(stock);
  const groups=new Map();
  function make(data) {
    const geometry=shell(data.cartonSize,data.handhold,capacity===1);
    const spec=new T.InstancedBufferAttribute(new Float32Array(4*capacity),4);
    geometry.setAttribute('cartonSpec',spec);
    const mesh=new T.InstancedMesh(geometry,material,capacity);
    mesh.castShadow=mesh.receiveShadow=true;
    mesh.layers.enable(1);
    mesh.count=0;
    scene.add(mesh);
    const group={mesh,spec};
    groups.set(data.kind,group);
    return group;
  }
  const matrix=new T.Matrix4();
  const scale=new T.Vector3();
  function add(data,x=0,z=0){
    const [width,depth,h]=data.cartonSize;
    const {mesh,spec}=groups.get(data.kind)??make(data);
    const i=mesh.count++;
    spec.setXYZW(i,width,h,depth,data.kind);
    matrix.makeRotationY(data.yaw).scale(scale.set(width,h,depth));
    matrix.setPosition(x+data.pickup[0],data.landing[2]*2+h/2,z-data.pickup[1]);
    mesh.setMatrixAt(i,matrix);
    return {mesh,i};
  }
  return {add,groups};
}
