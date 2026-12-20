import {readFile, writeFile} from 'node:fs/promises';
import {createHash} from 'node:crypto';
import {dirname, join} from 'node:path';

const [urdfPath, scenePath, pairsPath, output, modelica] = process.argv.slice(2);
if (!urdfPath || !scenePath || !pairsPath || !output || !modelica) {
  throw new Error('Usage: node packages/sim/import-sonic-collision-geometry.mjs SONIC_089_URDF SCENE_JSON PAIRS_JSON OUTPUT_JSON Sonic089CollisionGeometry.mo');
}

function transform(point, translation, [roll, pitch, yaw]) {
  const [x, y, z] = point;
  const [cr, cp, cy] = [roll, pitch, yaw].map(Math.cos);
  const [sr, sp, sy] = [roll, pitch, yaw].map(Math.sin);
  const rY = cr * y - sr * z, rZ = sr * y + cr * z;
  const pX = cp * x + sp * rZ;
  return [cy * pX - sy * rY + translation[0], sy * pX + cy * rY + translation[1], -sp * x + cp * rZ + translation[2]];
}

// This reader handles the pinned training file and its exact body frames.
// The 089 and P1 ankle roll joints share local axes, mount rotation and origin.
const urdf = await readFile(urdfPath, 'utf8');
const scene = JSON.parse(await readFile(scenePath, 'utf8'));
const pairManifest = JSON.parse(await readFile(pairsPath, 'utf8'));
const revisionDigest = 'a85eef849d65105f5c222961589445f94b7d26e1726eba24b4781212423e441a';
if (createHash('sha256').update(urdf).digest('hex') !== revisionDigest || pairManifest.asset_sha256 !== revisionDigest) {
  throw new Error('Expected the pinned SONIC 089 training URDF and collision exclusions');
}
const values = (attributes, name) => attributes.match(new RegExp(`\\b${name}="([^"]+)"`))[1].trim().split(/\s+/).map(Number);
const aliasesByLink = {head_pitch_Link:'ultra_head_pitch_Link', left_hand_Link:'left_wrist_yaw_Link', right_hand_Link:'right_wrist_yaw_Link'};
const bodyIndex = name => scene.bodyNames.indexOf(aliasesByLink[name] ?? name) + 1;
const pairKey = (a, b) => `${Math.min(a,b)}:${Math.max(a,b)}`;
const exclusions = new Set(pairManifest.pairs.map(({body1, body2}) => pairKey(bodyIndex(body1), bodyIndex(body2))));
for (const [, joint] of urdf.matchAll(/<joint\b[^>]*>([\s\S]*?)<\/joint>/g)) {
  const a = bodyIndex(joint.match(/<parent link="([^"]+)"/)[1]);
  const b = bodyIndex(joint.match(/<child link="([^"]+)"/)[1]);
  if (a && b) exclusions.add(pairKey(a, b));
}

async function meshData(uri) {
  const bytes = await readFile(join(dirname(urdfPath), uri));
  const digest = createHash('sha256').update(bytes).digest('hex');
  if (pairManifest.collision_mesh_sha256[uri] !== digest) throw new Error(`Collision mesh checksum differs for ${uri}`);
  const n = bytes.readUInt32LE(80);
  if (n * 50 + 84 !== bytes.length) throw new Error(`Invalid collision STL ${uri}`);
  const points = [], faces = [], indices = new Map();
  for (let face=0; face<n; face++) {
    const triangle = [];
    for (let vertex=0; vertex<3; vertex++) {
      const offset=96+50*face+12*vertex;
      const point=[bytes.readFloatLE(offset),bytes.readFloatLE(offset+4),bytes.readFloatLE(offset+8)];
      const key=point.join(',');
      if (!indices.has(key)) {points.push(point);indices.set(key,points.length);}
      triangle.push(indices.get(key));
    }
    faces.push(triangle);
  }
  return {points,faces};
}

async function collider(body, shape) {
  const origin = shape.match(/<origin\s+([^>]+)>/)[1];
  const center = values(origin, 'xyz'), rotation = values(origin, 'rpy');
  const capsule = shape.match(/<capsule\s+([^>]+)>/), sphere = shape.match(/<sphere\s+([^>]+)>/);
  const mesh = shape.match(/<mesh\s+[^>]*filename="([^"]+)"/);
  let kind, points, faces, radius = 0;
  if (capsule) {
    kind = 'Capsule';
    radius = values(capsule[1], 'radius')[0];
    const half = values(capsule[1], 'length')[0] / 2;
    points = [[0, 0, -half], [0, 0, half]];
  } else if (sphere) {
    kind = 'Sphere';
    radius = values(sphere[1], 'radius')[0];
    points = [[0,0,0]];
  } else if (mesh) {
    kind = 'TriangleMesh';
    ({points,faces} = await meshData(mesh[1]));
  } else {
    kind = 'Box';
    const half = values(shape.match(/<box\s+([^>]+)>/)[1], 'size').map(value => value / 2);
    points = Array.from({length: 8}, (_, index) => half.map((extent, axis) => (index & (1 << axis)) ? extent : -extent));
  }
  return {body,kind,center,radius,points:points.map(point => transform(point, center, rotation)),faces};
}

const allShapes = [];
for (const [, name, link] of urdf.matchAll(/<link name="([^"]+)">([\s\S]*?)<\/link>/g)) {
  const body = bodyIndex(name);
  const parts = Array.from(link.matchAll(/<collision\b[^>]*>([\s\S]*?)<\/collision>/g));
  if (parts.length && !body) throw new Error(`No preview body for training link ${name}`);
  allShapes.push(...await Promise.all(parts.map(([,shape]) => collider(body,shape))));
}
const soleBodies = [bodyIndex('left_ankle_roll_Link'),bodyIndex('right_ankle_roll_Link')];
const shapes = allShapes.filter(shape=>soleBodies.includes(shape.body));
if (shapes.length !== 34 || shapes.filter(shape => shape.radius > 0).length !== 22) throw new Error('Unexpected 089 sole geometry');
const selfPairs = [];
for (let a=0;a<allShapes.length;a++)for (let b=a+1;b<allShapes.length;b++) {
  const first=allShapes[a].body, second=allShapes[b].body;
  if(first!==second&&!exclusions.has(pairKey(first,second)))selfPairs.push([a+1,b+1]);
}
await writeFile(output,JSON.stringify({sourceDigest:revisionDigest,shapes:allShapes,selfPairs}));

const maxVertices = Math.max(...allShapes.map(shape=>shape.points.length));
const centers = allShapes.map(({points})=>[0,1,2].map(i=>points.reduce((sum,point)=>sum+point[i],0)/points.length));
const bounds = allShapes.map(({points,radius},j)=>radius+Math.max(...points.map(point=>
  Math.hypot(...point.map((x,i)=>x-centers[j][i])))));
const packed = allShapes.map(({points})=>Array.from({length:maxVertices},(_,i)=>points[Math.min(i,points.length-1)]));
const literal = value => Array.isArray(value) ? `{${value.map(literal).join(',')}}` : String(value);
await writeFile(modelica,`// Geometry derived from SONIC 089, URDF SHA-256 ${revisionDigest}.
within;
record Sonic089CollisionGeometry
  extends Rumoca.MultiBodyLie.Geometry.ConvexColliders(
    final shapes=${allShapes.length}, final maxVertices=${maxVertices}, final pairs=${selfPairs.length},
    body=${literal(allShapes.map(shape=>shape.body))},
    pair=${literal(selfPairs)}, center=${literal(centers)}, bound=${literal(bounds)},
    sweep=${literal(allShapes.map(shape=>shape.radius))}, vertices=${literal(packed)});
end Sonic089CollisionGeometry;
`);
