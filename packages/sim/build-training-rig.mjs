// SPDX-License-Identifier: Apache-2.0
// Bake a rigid-link GLB from the same asset bindings and pose rows used by the ECS viewer.
import {readFileSync} from 'node:fs';
import {join} from 'node:path';
import {MeshoptSimplifier as simplify} from 'meshoptimizer';
import {Asset} from '../../modelica/packs/RumPakStd/Entities/Actor/Resources/Source/gltf-source.mjs';
import {creaseNormals} from './crease-normals.mjs';
import {Matrix4,Quaternion,Vector3} from './viewer/vendor/three.module.mjs';
import {validateScene} from './viewer/render-contract.mjs';

const [preview, source, destination] = process.argv.slice(2);
if (!destination) throw Error('Usage: node build-training-rig.mjs PREVIEW VENDOR_ASSETS OUTPUT.glb');
const scene = validateScene(JSON.parse(readFileSync(join(preview,'scene.json'))));
const trace = JSON.parse(readFileSync(join(preview,'poses.json')));
const pose = trace.poses[0];
if (pose.length !== scene.bodyNames.length*7 || trace.frame !== scene.frame) throw Error('Incompatible rest pose');
const output = Asset.empty();

function frame([x,y,z,w,i,j,k]) {
  return new Matrix4().makeRotationFromQuaternion(new Quaternion(i,j,k,w).normalize()).setPosition(x,y,z);
}

// Weld by position before simplifying the unindexed faces of binary STLs.
function readPart(part) {
  const bytes = readFileSync(join(source,part.mesh));
  const count = bytes.readUInt32LE(80);
  if (84+50*count !== bytes.length) throw Error('Invalid binary STL ' + part.mesh);
  const at = 7*(part.body-1);
  const transform = frame(pose.slice(at,at+7)).multiply(frame([...part.position,...part.quaternion]));
  const scale = new Vector3(...part.scale);
  const lookup = new Map(), vertices = [], indices = [];
  const point = new Vector3();
  for (let f=0; f<count; f++) {
    for (let c=0; c<3; c++) {
      const k = 96+f*50+c*12;
      const key = bytes.toString('hex',k,k+12);
      if (!lookup.has(key)) {
        point.set(bytes.readFloatLE(k),bytes.readFloatLE(k+4),bytes.readFloatLE(k+8))
          .multiply(scale).applyMatrix4(transform);
        lookup.set(key,vertices.length/3);
        vertices.push(point.x,point.z,-point.y);
      }
      indices.push(lookup.get(key));
    }
  }
  const positions = new Float32Array(vertices);
  return {indices:new Uint32Array(indices), positions, part, size:simplify.getScale(positions,3)};
}

function group(id) {
  if (id < 5) return 1;
  if (id <= 6) return 5;
  if (id <= 29) return id<10 ? 7 : id<12 ? 10 : 13;
  if (id <= 52) return id<33 ? 30 : id<35 ? 33 : 36;
  if (id <= 58) return id<56 ? 53 : id<57 ? 56 : 58;
  return id<62 ? 59 : id<63 ? 62 : 64;
}

function finish({mesh,color}) {
  if (/\/(finger_abad|thumb_abad|[lr]_thumb_roll)\.stl$/i.test(mesh)) return [.21,.215,.22];
  if (/\/(?:[lr]_palm|finger_|thumb_)/i.test(mesh)) return [.85,.843,.835];
  return color[0] < .2 ? [.015,.023,.032] : [.87,.88,.89];
}

function simplifyLevel(parts, budget, level, z0) {
  const selected = parts.filter(part => part.size > [0,0,.035,.071,.10][level]);
  const area = selected.reduce((total,p) => total + p.size**1.65,0);
  const groups = new Map();
  let faces = 0;
  for (const {positions, indices, part, size} of selected) {
    const target = Math.max(level===4 ? 8 : 12, Math.round(budget*size**1.65/area));
    // A purely proportional triangle quota disproportionately destroys small parts.
    // Limit surface error in metres and preserve the boundaries of close meshes.
    const error = level===0 ? .00008 : .0005;
    const [compact] = simplify.simplify(indices,positions,3,Math.min(target*3,indices.length),
      level<=1 ? error/size : 1, level<=1 ? ['LockBorder'] : ['Prune']);
    const link = group(part.body);
    const optional = presentation.hiddenVisuals.includes(part.mesh);
    const key = optional ? part.mesh : link;
    if (!groups.has(key)) groups.set(key,{link,optional,positions:[],indices:[],colors:[],normals:[]});
    const data = groups.get(key);
    const offset = data.positions.length/3;
    const color = finish(part);
    const surface = creaseNormals(positions,compact,level<2 ? Math.PI*.215 : Math.PI);
    for (const i of surface.vertices) {
      data.positions.push(positions[i*3],positions[i*3+1]-z0,positions[i*3+2]);
      data.colors.push(...color);
    }
    for (const value of surface.normals) data.normals.push(value);
    for (const i of surface.indices) data.indices.push(offset+i);
    faces += compact.length/3;
  }
  for (const data of groups.values()) {
    const {link,optional} = data;
    if (!data.indices.length) continue;
    const attributes = {POSITION:output.add(data.positions,'VEC3',5126,true),
      NORMAL:output.add(data.normals,'VEC3'),
      COLOR_0:output.add(data.colors,'VEC3')};
    const indices = output.add(data.indices,'SCALAR',data.positions.length/3 < 65536 ? 5123 : 5125);
    const mesh = output.doc.meshes.push({primitives:[{attributes,indices,material:0}]})-1;
    const pivot = pose.slice(7*(link-1),7*(link-1)+3);
    pivot[2] -= z0;
    const name = scene.bodyNames[link-1]+(optional?'_camera':'')+'_L'+level;
    const index = output.nodes.push({mesh,name,extras:{link,level,pivot,optional}})-1;
    output.doc.scenes[0].nodes.push(index);
  }
  console.log('LOD',level,faces,'triangles');
}

await simplify.ready;
const presentation = JSON.parse(readFileSync(new URL(
  '../../modelica/packs/RumPakStd/Entities/AgibotA3Ultra/Resources/presentation.json',import.meta.url)));
const parts = scene.visuals.map(readPart);
let z0 = Infinity;
for (const {positions} of parts) {
  for (let i=1; i<positions.length; i+=3) z0 = Math.min(z0,positions[i]);
}
output.doc.materials.push({pbrMetallicRoughness:{metallicFactor:.14,roughnessFactor:.34}});
output.doc.scenes[0].extras = {levels:[{pixels:630,band:200},{pixels:230,band:96},{pixels:84,band:40},{pixels:27,band:18}]};
[96000,36000,6600,1400,400].forEach((budget,i) => simplifyLevel(parts,budget,i,z0));
output.save(destination);
