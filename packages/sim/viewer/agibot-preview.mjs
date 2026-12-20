import {attachLinkVisual, createMultibodyRig, drawEnuLinkPoses} from './multibody-visuals.mjs';
import {validateScene, validateTrace} from './render-contract.mjs';

// Load the vendor assets and pose trace for this preview.
async function readAsset(path, signal) {
  const response = await fetch(new URL(path, import.meta.url), {signal});
  if (!response.ok) throw new Error(`AgiBot preview asset unavailable (${response.status})`);
  return response;
}

function stlGeometry(THREE, bytes) {
  const data = new DataView(bytes);
  const faces = data.getUint32(80, true);
  if (84 + faces * 50 !== bytes.byteLength) throw new Error('Invalid binary AgiBot STL');
  const positions = new Float32Array(faces * 9);
  const normals = new Float32Array(faces * 9);
  for (let face = 0; face < faces; face++) {
    const start = 84 + face * 50;
    for (let vertex = 0; vertex < 3; vertex++) {
      for (let axis = 0; axis < 3; axis++) {
        const slot = face * 9 + vertex * 3 + axis;
        positions[slot] = data.getFloat32(start + 12 + vertex * 12 + axis * 4, true);
        normals[slot] = data.getFloat32(start + axis * 4, true);
      }
    }
  }
  return new THREE.BufferGeometry()
    .setAttribute('position', new THREE.BufferAttribute(positions, 3))
    .setAttribute('normal', new THREE.BufferAttribute(normals, 3));
}

export async function openAgibotPreview(THREE, scene, site, signal, {wristCameras = false} = {}) {
  const [manifest, trajectory] = await Promise.all([
    readAsset('./agibot-preview/scene.json', signal).then(response => response.json()).then(validateScene),
    readAsset('./agibot-preview/poses.json', signal).then(response => response.json()),
  ]);
  const {times, poses, source} = validateTrace(trajectory, manifest.bodyNames.length);
  const frames = poses.map(frame => Float32Array.from(frame));
  const {group, bodies} = createMultibodyRig(THREE, 'AGIBOT A3 Ultra', manifest.bodyNames);
  group.position.set(site[0], site[1], site[2]);
  const geometry = new Map();
  const materials = new Map();
  const getMesh = path => {
    if (!geometry.has(path)) {
      geometry.set(path, readAsset(`./agibot-preview/${path}`, signal)
        .then(response => response.arrayBuffer()).then(bytes => stlGeometry(THREE, bytes)));
    }
    return geometry.get(path);
  };
  const visuals = manifest.visuals.filter(({mesh}) => wristCameras || !/\/(left|right)_hand_camera_Link\.STL$/i.test(mesh));
  await Promise.all(visuals.map(async visual => {
    const key = visual.color.join(',');
    if (!materials.has(key)) {
      const [r, g, b, opacity] = visual.color;
      materials.set(key, new THREE.MeshStandardMaterial({color: new THREE.Color(r, g, b), opacity,
        transparent: opacity < 1, roughness: .55, metalness: .18}));
    }
    const object = attachLinkVisual(THREE, bodies[visual.body - 1], await getMesh(visual.mesh), materials.get(key), visual);
    object.updateMatrix();
    object.matrixAutoUpdate = false;
  }));
  scene.add(group);
  signal.addEventListener('abort', () => {
    group.removeFromParent();
    for (const material of materials.values()) material.dispose();
    for (const pending of geometry.values()) void pending.then(value => value.dispose());
  }, {once:true});
  let time = times[0];
  let shown;
  let next = 1;
  const duration = times.at(-1) - times[0];
  const target = {position: new THREE.Vector3(), quaternion: new THREE.Quaternion()};
  function draw(elapsed) {
    time += elapsed;
    if (time >= times.at(-1)) {
      time = times[0] + (time - times[0]) % duration;
      next = 1;
    }
    if (time === shown) return;
    shown = time;
    while (next + 1 < times.length && times[next] < time) next++;
    const prior = frames[next - 1];
    const following = frames[next];
    const blend = (time - times[next - 1]) / (times[next] - times[next - 1]);
    drawEnuLinkPoses(bodies, prior, following, blend, target);
  }
  draw(0);
  return {draw, group, source};
}
