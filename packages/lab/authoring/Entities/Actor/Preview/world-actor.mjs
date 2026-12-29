import {Group, Mesh, Vector3} from './vendor/three.module.mjs';
import {GLTFLoader} from './vendor/gltf-loader.mjs';
import {loadFmuIndex, openFmuSession} from './fmu-session.mjs';
import {actorInstance, angleNames} from './actor-instance.mjs';
import {portraitViewer,releaseActor} from './actor-portrait.mjs';
import {spawnEditor} from './spawn-person.mjs';

const neutralPose = {r: [0, 0, 0], q: [1, 0, 0, 0]};

// Publish a standing pose as ordinary meshes so every viewport consumes the same geometry.
function standingGeometry(visual, includeWardrobe) {
  const root = new Group(), vertex = new Vector3();
  visual.root.updateMatrixWorld(true);
  visual.root.traverse(node => {
    if (!node.isSkinnedMesh) return;
    node.skeleton?.dispose();
  });
  visual.root.traverse(node => {
    if (!node.isSkinnedMesh || (!node.visible && !includeWardrobe)) return;
    const geometry = node.geometry;
    const positions = geometry.getAttribute('position');
    for (let i = 0; i < positions.count; i++) {
      vertex.fromBufferAttribute(positions, i);
      node.applyBoneTransform(i, vertex);
      positions.setXYZ(i, vertex.x, vertex.y, vertex.z);
    }
    geometry.deleteAttribute('skinIndex');
    geometry.deleteAttribute('skinWeight');
    geometry.computeVertexNormals();
    geometry.computeBoundingSphere();
    geometry.computeBoundingBox();
    const mesh = new Mesh(geometry, node.material);
    mesh.name = node.name;
    mesh.visible = node.visible;
    mesh.matrix.copy(node.matrixWorld);
    mesh.matrixAutoUpdate = false;
    mesh.castShadow = mesh.receiveShadow = true;
    root.add(mesh);
  });
  root.name = 'Actor';
  return root;
}

const base = new URL('pedestrian/', import.meta.url);

async function loadIndex(response) {
  if (!response.ok) throw new Error('Character Studio assets are unavailable.');
  const manifest = await response.json();
  return loadFmuIndex(new URL(manifest.index, base), manifest.sha256);
}

async function fitActor(index, loader, config, signal, includeWardrobe) {
  const sim = await openFmuSession({index, base});
  try {
    sim.set_inputs(JSON.stringify([...Object.entries(config).map(([key, value]) => ['appearance.' + key, value]), ['previewPose', 1]]));
    sim.step(.02);
    const visual = await actorInstance(sim, loader, {includeWardrobe});
    signal.throwIfAborted();
    visual.update(neutralPose, [], 0, sim.read_values(JSON.stringify(angleNames)));
    return standingGeometry(visual, includeWardrobe);
  } finally {
    sim.free();
  }
}

export async function fittedWardrobe(signal) {
  const index = await loadIndex(await fetch(new URL('manifest.json', base), {signal}));
  return fitActor(index, new GLTFLoader(), {seed:1, outfit:1, hair:1, body:1, color:1, brows:1}, signal, true);
}

export async function mountWorldActorStudio(attach, signal) {
  const [manifestResponse, templateResponse] = await Promise.all([
    fetch(new URL('manifest.json', base), {signal}),
    fetch(new URL('pedestrian.html', import.meta.url), {signal}),
  ]);
  if (!templateResponse.ok) throw new Error('Character Studio assets are unavailable.');
  const index = await loadIndex(manifestResponse);
  const template = new DOMParser().parseFromString(await templateResponse.text(), 'text/html');
  const dialog = template.querySelector('#actor-editor');
  const style = template.querySelector('#actor-editor-style');
  signal.throwIfAborted();
  document.head.append(style);
  document.body.append(dialog);
  signal.addEventListener('abort', () => { dialog.remove(); style.remove(); }, {once: true});
  const loader = new GLTFLoader();
  const portrait = portraitViewer(index, base, loader, dialog.querySelector('#portrait'), signal);
  return spawnEditor(async config => {
    const actor = await fitActor(index, loader, config, signal, false);
    await attach(actor, config);
  }, portrait, {dialog, button: null});
}

// Keep the placement frame so the live session, camera and editor share one actor.
export async function editWorldActor(body, signal, redraw) {
  const open = await mountWorldActorStudio(actor => {
    releaseActor(body);
    body.clear().add(actor);
    redraw();
  }, signal);
  signal.addEventListener('abort', () => releaseActor(body), {once:true});
  return open;
}
