import {startWalking, supportPlanes, walkingWind} from './agibot-walking.mjs';
import {addMultibodyToScene, attachLinkVisual, createMultibodyRig, drawEnuLinkPoses} from './multibody-visuals.mjs';
import {validateScene, validateTrace} from './render-contract.mjs';
import {ServoTick,ServoJoint,ServoVoice,servoRig} from './gui-charts.mjs';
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

export {walkingWind, supportPlanes} from './agibot-walking.mjs';

export function agibotServoMotion(bodies, audio) {
  const byName = new Map(bodies.map(body => [body.name, body]));
  const definition = audio.find(sound => sound.id === servoRig.channel);
  const channels = servoRig.chains.flatMap((chain, index) => {
    const links = chain.filter(Boolean).map(name => byName.get(name)?.quaternion);
    const transform = byName.get(servoRig.emitters[index]);
    if (!definition || !transform || !links.every(Boolean)) return [];
    const joints = links.slice(1).map((child, i) => ({parent: links[i], child}));
    return [{joints, transform, speed: 0}];
  });
  let prior, updatedMs = -Infinity;
  const clip = definition && new URL(definition.clip, new URL('./assets/audio/', import.meta.url));
  const emitters = channels.map(channel => ({
    transform: channel.transform,
    settings: {...definition, clip},
    sample() {
      const {volume, pitch, frequency} = ServoVoice({speed: channel.speed, nowMs: performance.now(), updatedMs});
      return {volume, speed: pitch, frequency};
    },
  }));
  return {
    audio: {emitters},
    sample(time, reset) {
      if (!Number.isFinite(time)) return;
      const {samplePose, interval} = ServoTick({clockSeconds: time, priorSeconds: prior ?? time,
        first: Number(prior === undefined), reset: Number(!!reset)});
      if (!samplePose) return;
      for (const channel of channels) {
        let fastest = 0;
        for (const joint of channel.joints) {
          const {parent: p, child: c, last: q} = joint;
          joint.last = ServoJoint({pw: p.w, px: p.x, py: p.y, pz: p.z, cw: c.w, cx: c.x, cy: c.y, cz: c.z,
            oldW: q?.w ?? 1, oldX: q?.x ?? 0, oldY: q?.y ?? 0, oldZ: q?.z ?? 0, interval, fastest});
          fastest = joint.last.speed;
        }
        channel.speed = fastest;
      }
      prior = time;
      updatedMs = performance.now();
    },
  };
}

function walkingVisual(THREE, bodies, servoMotion, group) {
  const matrix = new THREE.Matrix4(), quaternion = new THREE.Quaternion();
  const frame = new Float32Array(bodies.length * 7);
  return ({positions, rotations, time, fallen}, action, contacts) => {
    if (contacts) group.userData.walkingHullCount = contacts.hulls ? contacts.primary.length / 3 : 0;
    for (let index = 0; index < bodies.length; index++) {
      const r = index * 9, p = index * 3, out = index * 7;
      matrix.set(rotations[r], rotations[r+1], rotations[r+2], 0,
        rotations[r+3], rotations[r+4], rotations[r+5], 0,
        rotations[r+6], rotations[r+7], rotations[r+8], 0, 0, 0, 0, 1);
      quaternion.setFromRotationMatrix(matrix).normalize();
      frame.set([positions[p],positions[p+1],positions[p+2],quaternion.w,quaternion.x,quaternion.y,quaternion.z],out);
    }
    drawEnuLinkPoses(bodies, frame, frame, 0);
    servoMotion.sample(time, fallen || action === 'reset');
  };
}

export async function loadAgibotModel(THREE, signal, {wristCameras = false, walking = false} = {}) {
  const [manifest, trajectory, presentation] = await Promise.all([
    readAsset('./agibot-preview/scene.json', signal).then(response => response.json()).then(validateScene),
    walking ? null : readAsset('./agibot-preview/poses.json', signal).then(response => response.json()),
    readAsset('./agibot-preview/presentation.json', signal).then(response => response.json()),
  ]);
  if (presentation.version !== 1) throw Error('Unsupported AgiBot presentation version');
  const {group, bodies} = createMultibodyRig(THREE, 'AGIBOT A3 Ultra', manifest.bodyNames, manifest.physics);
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
  await Promise.all(visuals.map(buildVisual));
  signal.throwIfAborted();
  const views = bindCameraViews(presentation.cameras, anchors);
  return {manifest, trajectory, presentation, group, bodies, eye: anchors.eye, views};
}

export async function openAgibotPreview(THREE, scene, site, signal, options = {}) {
  const {walking = false, heading = 0, heightAt, guards, windAt, report} = options;
  const {manifest, trajectory, presentation, group, bodies, eye, views} =
    options.model ?? await loadAgibotModel(THREE, signal, options);
  signal.throwIfAborted();
  group.position.fromArray(site);
  group.rotation.z = heading;
  const components = {views, actions: presentation.actions};
  if (walking) {
    const servoMotion = agibotServoMotion(bodies, presentation.audio);
    const controller = await startWalking({bodyCount:bodies.length, signal, report,
      sampleSupport:supportPlanes(site, heading, heightAt, guards),
      sampleWind:windAt && walkingWind(site, heading, windAt),
      present:walkingVisual(THREE, bodies, servoMotion, group),
    });
    signal.throwIfAborted();
    addMultibodyToScene(scene, group);
    return {...controller, ...components, group, eye, audio: servoMotion.audio,
      source: 'AgiBot SONIC walking policy', root: bodies[0]};
  }
  const {times, poses, source} = validateTrace(trajectory, manifest.bodyNames.length);
  const frames = poses.map(frame => Float32Array.from(frame));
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
  addMultibodyToScene(scene, group);
  return {draw, ...components, group, source, eye};
}
