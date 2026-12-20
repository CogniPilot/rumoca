import {addMultibodyToScene, attachInteractionViews, attachLinkVisual, createMultibodyRig, drawEnuLinkPoses, setMultibodyCollisionPrimitives, setMultibodySpatialInertia} from './threejs_renderer/multibody.mjs';
import {terrainProbeLimit, validateScene, validateTrace, validateCollisionPrimitives} from './render-contract.mjs';
import {agibotServoMotion} from './agibot-audio.mjs';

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

function supportPlanes(site, heading, heightAt) {
  const c = Math.cos(heading), s = Math.sin(heading);
  const slope = [0, 0], planes = [];
  return (centers, positions, bodyCenters = []) => {
    const colliderCount = centers.length / 3;
    const count = colliderCount + 1 + bodyCenters.length / 3;
    for (let index = 0; index < count; index++) {
      const point = index < colliderCount ? centers : index === colliderCount ? positions : bodyCenters;
      const k = index < colliderCount ? 3 * index : 3 * Math.max(0, index - colliderCount - 1);
      const x = point[k], y = point[k + 1], z = point[k + 2];
      const surface = heightAt(site[0] + c*x - s*y, site[1] + s*x + c*y, site[2] + z, slope) - site[2];
      const nx = -(c*slope[0] + s*slope[1]), ny = s*slope[0] - c*slope[1];
      const normalLength = Math.hypot(nx, ny, 1), out = 4 * index;
      planes[out] = nx / normalLength;
      planes[out + 1] = ny / normalLength;
      planes[out + 2] = 1 / normalLength;
      planes[out + 3] = -(nx*x + ny*y + surface) / normalLength;
    }
    planes.length = 4 * count;
    return JSON.stringify(planes);
  };
}

function startWalking(THREE, group, bodies, signal, report, sampleSupport, servoMotion, colliderCount) {
  let command = 'reset';
  let support;
  let simulationTime, paused = false;

  const controls = 'W/S walk · A/D turn · V camera';
  const matrix = new THREE.Matrix4();
  const frame = new Float32Array(bodies.length * 7);
  const quaternion = new THREE.Quaternion();
  let timer;
  signal.addEventListener('abort', () => clearTimeout(timer), {once:true});
  async function step() {
    if (signal.aborted) return;
    if (paused || document.hidden) {
      timer = setTimeout(step, 250);
      return;
    }
    const started = performance.now();
    let interval = 20;
    const action = command;
    command = 'idle';
    try {
      const url = new URL('./agibot-preview/walk', import.meta.url);
      url.searchParams.set('command', action);
      const response = await fetch(url, {method: 'POST', signal, body: action === 'reset' ? undefined : support});
      if (response.status === 503) {
        if (command === 'idle') command = action;
        return;
      }
      if (!response.ok) throw new Error(await response.text());
      const {positions, rotations, motion, fallen, contactCenters, soleCenters, bodyContactCenters,
        footCollisionGeometry, spatialInertia, time} = await response.json();
      if (positions?.length !== bodies.length * 3 || rotations?.length !== bodies.length * 9 ||
          !positions.every(Number.isFinite) || !rotations.every(Number.isFinite)) {
        throw new Error('Invalid AgiBot pose from the walking runtime');
      }
      if (footCollisionGeometry) setMultibodyCollisionPrimitives(THREE, group, bodies, validateCollisionPrimitives(footCollisionGeometry, bodies.length));
      if (spatialInertia?.length === 36 * bodies.length && spatialInertia.every(Number.isFinite)) {
        setMultibodySpatialInertia(group, bodies, spatialInertia);
      }
      if (contactCenters !== undefined) {
        if (!Array.isArray(contactCenters) || contactCenters.length === 0 ||
            contactCenters.length !== 3 * colliderCount || colliderCount >= terrainProbeLimit ||
            !contactCenters.every(Number.isFinite)) throw new Error('Invalid AgiBot terrain probe centers');
        support = sampleSupport(contactCenters, positions);
      } else if (Array.isArray(soleCenters) && soleCenters.length > 0 && soleCenters.length % 3 === 0 &&
          soleCenters.length < terrainProbeLimit * 3 && soleCenters.every(Number.isFinite)) {
        const bodyCenters = Array.isArray(bodyContactCenters) &&
          soleCenters.length + bodyContactCenters.length < terrainProbeLimit * 3 &&
          bodyContactCenters.length % 3 === 0 && bodyContactCenters.every(Number.isFinite) ? bodyContactCenters : [];
        support = sampleSupport(soleCenters, positions, bodyCenters);
      }
      for (let index = 0; index < bodies.length; index++) {
        const r = index * 9, p = index * 3, out = index * 7;
        matrix.set(rotations[r], rotations[r + 1], rotations[r + 2], 0,
          rotations[r + 3], rotations[r + 4], rotations[r + 5], 0,
          rotations[r + 6], rotations[r + 7], rotations[r + 8], 0, 0, 0, 0, 1);
        quaternion.setFromRotationMatrix(matrix).normalize();
        frame[out] = positions[p];
        frame[out + 1] = positions[p + 1];
        frame[out + 2] = positions[p + 2];
        frame[out + 3] = quaternion.w;
        frame[out + 4] = quaternion.x;
        frame[out + 5] = quaternion.y;
        frame[out + 6] = quaternion.z;
      }
      drawEnuLinkPoses(bodies, frame, frame, 0);
      simulationTime = time;
      servoMotion.sample(time, fallen || action === 'reset');
      report(fallen ? 'AgiBot fell · Use Respawn to recover' : `AgiBot SONIC · ${motion} · ${controls}`);
    } catch (error) {
      if (!signal.aborted) report(error.message);
      interval = 1000;
    } finally {
      if (!signal.aborted) timer = setTimeout(step, Math.max(0, interval - (performance.now() - started)));
    }
  }
  void step();
  return {
    command(action) { command = action; },
    clock() { return simulationTime; },
    setPaused(value) { paused = value; },
  };
}

export async function openAgibotPreview(THREE, scene, site, signal, {wristCameras = false, walking = false, heading = 0, heightAt, report} = {}) {
  const [manifest, trajectory] = await Promise.all([
    readAsset('./agibot-preview/scene.json', signal).then(response => response.json()).then(validateScene),
    walking ? null : readAsset('./agibot-preview/poses.json', signal).then(response => response.json()),
  ]);
  const {group, bodies} = createMultibodyRig(THREE, 'AGIBOT A3 Ultra', manifest.bodyNames, manifest.physics);
  group.position.set(site[0], site[1], site[2]);
  group.rotation.z = heading;
  const views = attachInteractionViews(THREE,bodies,manifest.interaction?.views ?? []);
  const commands = manifest.interaction?.commands ?? [];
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
  const buildVisual = async visual => {
    const key = visual.color.join(',');
    if (!materials.has(key)) {
      const [r, g, b, opacity] = visual.color;
      materials.set(key, new THREE.MeshStandardMaterial({color: new THREE.Color(r, g, b), opacity,
        transparent: opacity < 1, roughness: .55, metalness: .18}));
    }
    const object = attachLinkVisual(THREE, bodies[visual.body - 1], await getMesh(visual.mesh), materials.get(key), visual);
    object.updateMatrix();
    object.matrixAutoUpdate = false;
  };
  signal.addEventListener('abort', () => {
    group.removeFromParent();
    for (const material of materials.values()) material.dispose();
    for (const pending of geometry.values()) void pending.then(value => value.dispose(), () => {});
  }, {once:true});
  if (walking) {
    const handParts = new Set(visuals.filter(({body}) => /^(L|R)_/.test(manifest.bodyNames[body - 1])));
    await Promise.all(visuals.filter(visual => !handParts.has(visual)).map(buildVisual));
    signal.throwIfAborted();
    addMultibodyToScene(scene, group);
    void Promise.all([...handParts].map(buildVisual)).catch(error => {
      if (!signal.aborted) console.warn('Loading AgiBot hand meshes', error);
    });
    const servoMotion = agibotServoMotion(THREE, bodies);
    const controller = startWalking(THREE, group, bodies, signal, report, supportPlanes(site, heading, heightAt),
      servoMotion, manifest.physics?.colliders?.length);
    return {...controller, group, views, commands, servoMotion, source: 'Starting AgiBot SONIC walking policy'};
  }
  const {times, poses, source} = validateTrace(trajectory, manifest.bodyNames.length);
  const frames = poses.map(frame => Float32Array.from(frame));
  await Promise.all(visuals.map(buildVisual));
  signal.throwIfAborted();
  addMultibodyToScene(scene, group);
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
  return {draw, group, source, views, commands};
}
