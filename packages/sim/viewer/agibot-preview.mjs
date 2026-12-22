import {walkingContactCenters} from './agibot-contact.mjs';
import {guardSampler} from './island-obstacles.mjs';
import {addMultibodyToScene, attachLinkVisual, createMultibodyRig, drawEnuLinkPoses} from './multibody-visuals.mjs';
import {validateScene, validateTrace} from './render-contract.mjs';
import {agibotServoMotion} from './agibot-audio.mjs';
import {bindCameraViews} from './presentation-system.mjs';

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

export function walkingWind(site, heading, windAt) {
  const c = Math.cos(heading), s = Math.sin(heading);
  return (x, y) => {
    const [e, n, up] = windAt(site[0] + c*x - s*y, site[1] + s*x + c*y);
    return [c*e + s*n, -s*e + c*n, up];
  };
}

export function supportPlanes(site, heading, heightAt, guards) {
  const sampleGuard = guards && guardSampler(guards), normal = [0, 0, 0];
  const c = Math.cos(heading), s = Math.sin(heading);
  const slope = [0, 0], planes = [];
  return (centers, positions, bodyCenters) => {
    const pelvis = centers.length / 3;
    const count = pelvis + 1 + bodyCenters.length / 3;
    for (let index = 0; index < count; index++) {
      const point = index < pelvis ? centers : index === pelvis ? positions : bodyCenters;
      const k = index < pelvis ? 3 * index : 3 * Math.max(0, index - pelvis - 1);
      const x = point[k], y = point[k + 1], z = point[k + 2];
      const east = site[0] + c*x - s*y, north = site[1] + s*x + c*y;
      const surface = heightAt(east, north, site[2] + z, slope) - site[2];
      const length = Math.hypot(slope[0], slope[1], 1);
      const groundGap = (z - surface) / length;
      // The pelvis plane measures height for the fall detector. It must
      // always reference the ground, even when a hand touches a rope.
      const railGap = index === pelvis ? undefined : sampleGuard?.(east, north, site[2] + z, groundGap, normal);
      if (railGap === undefined) {
        normal[0] = -slope[0] / length;
        normal[1] = -slope[1] / length;
        normal[2] = 1 / length;
      }
      const out = 4 * index;
      planes[out] = c*normal[0] + s*normal[1];
      planes[out + 1] = -s*normal[0] + c*normal[1];
      planes[out + 2] = normal[2];
      planes[out + 3] = (railGap ?? groundGap) - planes[out]*x - planes[out + 1]*y - normal[2]*z;
    }
    planes.length = 4 * count;
    return JSON.stringify(planes);
  };
}

function startWalking(THREE, bodies, signal, report, sampleSupport, servoMotion, sampleWind, collisionRig) {
  let command = 'reset';
  let support, wind;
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
      if (wind && action !== 'reset') wind.forEach((v, i) => url.searchParams.set('wind' + 'XYZ'[i], v));
      const response = await fetch(url, {method: 'POST', signal, body: action === 'reset' ? undefined : support});
      if (response.status === 503) {
        if (command === 'idle') command = action;
        return;
      }
      if (!response.ok) throw new Error(await response.text());
      const snapshot = await response.json();
      const {positions, rotations, motion, fallen, time} = snapshot;
      if (positions?.length !== bodies.length * 3 || rotations?.length !== bodies.length * 9 ||
          !positions.every(Number.isFinite) || !rotations.every(Number.isFinite)) {
        throw new Error('Invalid AgiBot pose from the walking runtime');
      }
      const contacts = walkingContactCenters(snapshot);
      if (contacts) {
        support = sampleSupport(contacts.primary, positions, contacts.secondary);
        collisionRig.userData.walkingHullCount = contacts.hulls ? contacts.primary.length / 3 : 0;
        wind = sampleWind?.(positions[0], positions[1]);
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

export async function openAgibotPreview(THREE, scene, site, signal, {wristCameras = false, walking = false, heading = 0, heightAt, guards, windAt, report} = {}) {
  const [manifest, trajectory, presentation] = await Promise.all([
    readAsset('./agibot-preview/scene.json', signal).then(response => response.json()).then(validateScene),
    walking ? null : readAsset('./agibot-preview/poses.json', signal).then(response => response.json()),
    readAsset('./agibot-preview/presentation.json', signal).then(response => response.json()),
  ]);
  if (presentation.version !== 1) throw Error('Unsupported AgiBot presentation version');
  const {group, bodies} = createMultibodyRig(THREE, 'AGIBOT A3 Ultra', manifest.bodyNames, manifest.physics);
  group.position.set(site[0], site[1], site[2]);
  group.rotation.z = heading;
  const anchors = {root: group};
  for (const [name, definition] of Object.entries(presentation.anchors)) {
    if (definition.body) {
      anchors[name] = bodies[manifest.bodyNames.indexOf(definition.body)];
      continue;
    }
    const visual = manifest.visuals.find(({mesh}) => mesh === definition.mesh);
    if (!visual) continue;
    const anchor = new THREE.Object3D();
    anchor.position.fromArray(visual.position);
    const [w, x, y, z] = visual.quaternion;
    anchor.quaternion.set(x, y, z, w).normalize();
    anchor.translateX(definition.forwardOffset ?? 0);
    bodies[visual.body - 1].add(anchor);
    anchors[name] = anchor;
  }
  const geometry = new Map();
  const materials = new Map();
  const getMesh = path => {
    if (!geometry.has(path)) {
      geometry.set(path, readAsset(`./agibot-preview/${path}`, signal)
        .then(response => response.arrayBuffer()).then(bytes => stlGeometry(THREE, bytes)));
    }
    return geometry.get(path);
  };
  const visuals = manifest.visuals.filter(({mesh}) => wristCameras || !presentation.hiddenVisuals.includes(mesh));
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
  const views = bindCameraViews(presentation.cameras, anchors);
  const eye = anchors.eye;
  const components = {views, actions: presentation.actions};
  if (walking) {
    const handParts = new Set(visuals.filter(({body}) => /^(L|R)_/.test(manifest.bodyNames[body - 1])));
    await Promise.all(visuals.filter(visual => !handParts.has(visual)).map(buildVisual));
    signal.throwIfAborted();
    addMultibodyToScene(scene, group);
    void Promise.all([...handParts].map(buildVisual)).catch(error => {
      if (!signal.aborted) console.warn('Loading AgiBot hand meshes', error);
    });
    const servoMotion = agibotServoMotion(THREE, bodies, presentation.audio);
    const controller = startWalking(THREE, bodies, signal, report, supportPlanes(site, heading, heightAt, guards), servoMotion,
      windAt && walkingWind(site, heading, windAt), group);
    return {...controller, ...components, group, eye, audio: servoMotion.audio,
      source: 'Starting AgiBot SONIC walking policy', root: bodies[0]};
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
  return {draw, ...components, group, source, eye};
}
