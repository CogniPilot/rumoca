// Offline clearance check for the baked mesh driven by the compiled flight session.
// Run with node packages/lab/check-f16-gear.mjs PATH_TO_SIM_SESSIONS [F16.glb].
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {pathToFileURL} from 'node:url';
import {Matrix4, Quaternion, Vector3} from './viewer/vendor/three.module.mjs';
import {GLTFLoader} from './viewer/vendor/gltf-loader.mjs';

const [directory, model] = process.argv.slice(2);
assert(directory, 'Specify the prepared sim/sessions directory');
const base = pathToFileURL(directory + '/');
const {placements,version} = JSON.parse(await readFile(new URL('index.json',base)));
const entry = placements.find(p => p.entity === 'F16' && p.spawn === 'ils10');
assert(entry, 'Missing F-16 approach placement');
const {default:init, Player} = await import(new URL(version + '/rumoca_lab.js',base));
await init({module_or_path:await readFile(new URL(version + '/rumoca_lab_bg.wasm',base))});
const session = new Player(await readFile(new URL(entry.sha256 + '.rumsim',base)),
  entry.entity, entry.preset, entry.links.length);
const bytes = await readFile(model ?? new URL(
  '../../modelica/packs/RumPakStd/Entities/F16/Resources/Visualization/F16.glb', import.meta.url));
const loader = new GLTFLoader();
loader.register(() => ({name:'skipImages',loadTexture:async () => null}));
const {scene} = await loader.parseAsync(Uint8Array.from(bytes).buffer, '');
scene.updateMatrixWorld();

// A single convex bound fills in the concave underside of the curved door.
// Split across its local breadth and retain all three vertices of every face,
// including triangles which straddle the split.
function doorSections(vertices,indices) {
  const y = vertices.map(v => v.y);
  const middle = (Math.min(...y)+Math.max(...y))/2;
  const sides = [new Set(),new Set()];
  assert.equal(indices.length%3,0);
  for (let i=0; i<indices.length; i+=3) {
    const a = indices[i], b = indices[i+1], c = indices[i+2];
    const side = sides[y[a]+y[b]+y[c]<3*middle ? 0 : 1];
    side.add(a).add(b).add(c);
  }
  return sides.filter(s => s.size).map(s => Array.from(s,i => vertices[i]));
}

function mesh(name,door=false) {
  const node = scene.getObjectByName(name);
  const slot = 1 + entry.links.indexOf(name);
  assert(slot && node, 'Missing link ' + name);
  const inverse = node.matrixWorld.clone().invert();
  const vertices = [], sections = [];
  node.traverse(part => {
    if (!part.isMesh) return;
    const relative = new Matrix4().multiplyMatrices(inverse,part.matrixWorld);
    const points = part.geometry.getAttribute('position');
    const local = door ? [] : vertices;
    for (let i=0; i<points.count; i++) {
      const {x,y,z} = new Vector3().fromBufferAttribute(points,i).applyMatrix4(relative);
      local.push(new Vector3(-z,-x,y)); // glTF to body forward, left, up
    }
    if (!door) return;
    // Keep protruding lights and ribs separate from the main sheet.
    const indices = part.geometry.getIndex()?.array ?? Array.from(local.keys());
    sections.push(...doorSections(local,indices));
  });
  assert(door ? sections.length : vertices.length, name + ' has no geometry');
  if (!door) return {name,slot,vertices};
  return sections.map(points => ({name,slot,vertices:points,planes:new Map()}));
}

const up = new Vector3(0,0,1);
const parts = ['Nose', 'MainLeft', 'MainRight'].map((name,i) => {
  const link = part => mesh(name.replace(/^(Nose|Main)/,'$1'+part),part==='GearDoor');
  return {door:link('GearDoor'),leg:link('Gear'),wheel:link('Wheel'),stroke:i ? .21 : .19};
});

function pose(data,slot) {
  const p = 7*slot;
  return {origin:new Vector3().fromArray(data,p),
    rotation:new Quaternion(data[p+4],data[p+5],data[p+6],data[p+3])};
}

function transformed(part,frame,base,travel=0) {
  const {origin,rotation} = pose(frame,part.slot);
  origin.sub(base.origin).applyQuaternion(base.rotation);
  rotation.premultiply(base.rotation);
  const points = part.vertices.map(v => v.clone().applyQuaternion(rotation).add(origin));
  if (travel && part.name === 'NoseWheel') {
    // Cover the full steering arc. The chord error at 3 degrees is below 0.1 mm.
    for (let deg=-24; deg<=24; deg+=3) {
      if (deg === 0) continue;
      const yaw = rotation.clone().multiply(new Quaternion().setFromAxisAngle(up,deg*Math.PI/180));
      for (const v of part.vertices) points.push(v.clone().applyQuaternion(yaw).add(origin));
    }
  }
  return {name:part.name,points,travel,planes:part.planes};
}

function limits(part,axis) {
  const {points,travel} = part;
  const bounds = part.bounds ??= new Map();
  if (bounds.has(axis)) return bounds.get(axis);
  let lo=Infinity, hi=-Infinity;
  for (const v of points) {
    const d = v.dot(axis);
    lo = Math.min(lo,d);
    hi = Math.max(hi,d);
  }
  // Projecting both stroke endpoints covers all intermediate compression.
  const range = [lo+Math.min(0,travel*axis.z),hi+Math.max(0,travel*axis.z)];
  bounds.set(axis,range);
  return range;
}

const axes = [new Vector3(1,0,0), new Vector3(0,1,0), up];
for (let i=1;i<36;i++) {
  const a = i*Math.PI/36;
  axes.push(new Vector3(0,Math.sin(a),Math.cos(a)));
}
// The main legs sweep aft of the last door rib. Include oblique planes
// to separate the compressed tyre from the tapered rear corner.
for (const axis of axes.slice(1)) {
  for (const dx of [-.06,.06,-.2,.2,-.4,.4]) {
    axes.push(new Vector3(dx,axis.y,axis.z).normalize());
  }
}

// A gap between vertex projections separates the entire meshes, including ribs,
// braces, lamp housings and tyre sidewalls. Never assume a particular door angle.
function separated(a,b,t) {
  const clears = axis => {
    const [minA,maxA] = limits(a,axis);
    const [minB,maxB] = limits(b,axis);
    return minA-maxB>.025 || minB-maxA>.025;
  };
  // Recheck the last successful separating plane against the current pose.
  const last = a.planes.get(b.name);
  if (last && clears(last)) return;
  const next = axes.find(clears);
  assert(next,`${a.name} and ${b.name} lack 25 mm clearance at ${t.toFixed(3)} s`);
  a.planes.set(b.name,next);
}

// A probe penetrating the middle of a triangle must fail, even when every
// vertex lies far from the split and each half would pass a vertex-only test.
const crossing = [new Vector3(-1,-1,0),new Vector3(1,-1,0),new Vector3(0,1,0)];
const [strip] = doorSections(crossing,[0,1,2]);
assert.throws(() => separated(
  {name:'crossing face',points:strip,travel:0,planes:new Map()},
  {name:'probe',points:[new Vector3(0,0,0)],travel:0},0),/lack 25 mm clearance/);

function check(frame,t,extension) {
  const root = pose(frame,0);
  root.rotation.invert();
  const doors = [], gear = [];
  for (const {door,leg,wheel,stroke} of parts) {
    doors.push(door.map(part => transformed(part,frame,root)));
    const travel = extension>.95 ? stroke : 0;
    for (const part of [leg,wheel]) gear.push(transformed(part,frame,root,travel));
  }
  for (const [i,door] of doors.entries()) {
    for (const other of [...doors.slice(i+1).flat(),...gear]) {
      for (const section of door) separated(section,other,t);
    }
  }
}

const gear = session.instrument_names().indexOf('landingGearExtension');
assert(gear>=0);
try {
  let previous = 1, folded = false;
  for (let i=0;i<=1760;i++) {
    if (i===1 || i===881) session.key('KeyG',true);
    if (i===3 || i===883) session.key('KeyG',false);
    const frame = session.frame(i ? .005 : 0);
    const extension = session.instruments()[gear];
    assert(i<=880 ? extension<=previous+1e-6 : extension>=previous-1e-6);
    previous = extension;
    folded ||= extension < 1e-5;
    check(frame,session.time(),extension);
  }
  assert(folded && previous>.99999, 'Expected full retraction and extension');
  console.log('F-16 doors clear all legs and wheels at 1,761 poses (including travel and steering).');
} finally {
  session.free();
}
