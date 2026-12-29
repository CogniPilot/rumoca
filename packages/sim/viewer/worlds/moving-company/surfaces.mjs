import * as T from '../../vendor/three.module.mjs';

// Distribute the subdivisions over the bevel. The six face interiors each
// stay a single quad. The outer dimensions agree with the collision shell.
export function rounded(width, height, depth, radius, material) {
  const cuts = 7;
  const geometry = new T.BoxGeometry(2, 2, 2, cuts, cuts, cuts);
  const {position, normal, uv} = geometry.attributes;
  const half = new T.Vector3(width, height, depth).multiplyScalar(.5);
  const r = Math.min(radius, half.x, half.y, half.z);
  const p = new T.Vector3(), n = new T.Vector3();
  for (let i = 0; i < position.count; ++i) {
    p.fromBufferAttribute(position, i);
    n.set(...p.toArray().map(v => Math.sign(v) * Math.max(0, Math.abs(v) - 1/cuts))).normalize();
    p.set(Math.sign(p.x), Math.sign(p.y), Math.sign(p.z)).multiply(half.clone().addScalar(-r));
    p.addScaledVector(n, r);
    const u = normal.getX(i) ? -normal.getX(i)*p.z/depth : (normal.getZ(i) || 1)*p.x/width;
    const v = normal.getY(i) ? -normal.getY(i)*p.z/depth : p.y/height;
    position.setXYZ(i,p.x,p.y,p.z);
    normal.setXYZ(i,n.x,n.y,n.z);
    uv.setXY(i, .5+u, .5+v);
  }
  const mesh = new T.Mesh(geometry, material);
  mesh.castShadow = mesh.receiveShadow = true;
  return mesh;
}

// Retain the viewer's standard light, shadow, color space and fog passes.
export function surface(parameters, uniforms, declarations, finish) {
  const material = new T.MeshStandardMaterial(parameters);
  material.customProgramCacheKey = () => declarations + finish;
  material.onBeforeCompile = shader => {
    Object.assign(shader.uniforms, uniforms);
    shader.vertexShader = 'varying vec3 pointENU;\n' + shader.vertexShader.replace(
      '#include <project_vertex>',
      '#include <project_vertex>\n vec3 p = (modelMatrix * vec4(transformed,1.)).xyz; pointENU = vec3(p.x,-p.z,p.y);');
    shader.fragmentShader = 'varying vec3 pointENU;\n' + declarations + '\n' +
      shader.fragmentShader.replace('#include <opaque_fragment>', finish + '\n#include <opaque_fragment>');
  };
  return material;
}

export const patterns = `
float footprint(vec2 p, vec2 halfSize) {
  return length(max(abs(p)-halfSize,vec2(0.)));
}
float grain(vec2 v) {
  vec3 p = fract(vec3(v.xyx)*.1031);
  p += dot(p,p.yzx+33.33);
  return fract((p.x+p.y)*p.z) - .5;
}
float seam(float v, float w) {
  float pixel = max(.0001, fwidth(v));
  return clamp((w-abs(v))/pixel + .5, 0., 1.) * min(1.,2.*w/pixel);
}
float grout(vec2 m, float pitch) {
  vec2 g = (fract(m/pitch+.5)-.5)*pitch;
  return max(seam(g.x,.0020), seam(g.y,.0020));
}
`;

// An image-based studio rig. Broad ceiling and vertical softboxes provide
// smooth specular shapes on the visor, enamel, packing tape and porcelain.
export function studioMap(renderer, zUp=false) {
  const rig = new T.Scene();
  rig.background = new T.Color(.12,.15,.20);
  function panel(x,y,z,w,h,intensity) {
    const light = new T.Mesh(new T.PlaneGeometry(w,h),
      new T.MeshBasicMaterial({color: new T.Color(intensity,intensity,intensity)}));
    if(zUp)light.position.set(x,-z,y);
    else light.position.set(x,y,z);
    light.lookAt(0,0,0);
    rig.add(light);
  }
  panel(-3,5,-2,5,4,3);
  panel(1,1,4,1.6,4,1.3);
  panel(4,3,-1,2.5,4,2.8);
  panel(0,-4,0,9,9,.48);
  // The carry viewer looks towards the robot from the opposite side.
  if(zUp){
    panel(-4,2.4,2.55,1.6,3.6,4.1);
    panel(-3,2,-3.5,2.2,3.5,3.8);
  }
  const pmrem = new T.PMREMGenerator(renderer);
  const texture = pmrem.fromScene(rig,.02).texture;
  pmrem.dispose();
  for (const light of rig.children) {
    light.geometry.dispose();
    light.material.dispose();
  }
  return texture;
}

export function lightStudio(scene, renderer, fleet=false) {
  scene.environment = studioMap(renderer);
  const sun = new T.DirectionalLight(0xfff6e9, 1.97);
  sun.target.position.set(1.4,0,0);
  sun.position.set(-2.8,7,-3.4);
  sun.castShadow = true;
  sun.shadow.mapSize.set(2048,2048);
  Object.assign(sun.shadow.camera, {left:-5,right:5,top:5,bottom:-5,near:.2,far:22});
  sun.shadow.camera.updateProjectionMatrix();
  sun.shadow.normalBias = .004;
  sun.shadow.bias = -.00009;
  sun.shadow.radius = 6;
  sun.shadow.blurSamples = 12;
  const ambient = new T.HemisphereLight(0xf4faff,0xd3e0f1,1.03);
  sun.layers.enable(1);
  ambient.layers.enable(1);
  scene.add(sun,sun.target,ambient);
  renderer.shadowMap.type = fleet ? T.PCFSoftShadowMap : T.VSMShadowMap;
  renderer.shadowMap.autoUpdate = false;
  renderer.shadowMap.needsUpdate = true;
  return sun;
}
