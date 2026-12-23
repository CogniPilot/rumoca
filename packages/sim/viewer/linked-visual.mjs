import {Group, Vector3} from './vendor/three.module.mjs';
import {GLTFLoader} from './vendor/gltf-loader.mjs';
import {vehicleLamps} from './vehicle-lights.mjs';

// Modelica's body and link frames use +X forward in the Three.js scene.
// The source asset uses -Z forward with Y up. Keep the import correction
// inside the posed node so subsequent simulation poses do not overwrite it.
function part(template, center) {
  const exportNode = template.clone(true);
  if (center) exportNode.position.set(0, 0, 0);
  const posed = new Group();
  posed.rotation.y = -Math.PI / 2;
  posed.add(exportNode);
  return posed;
}

export function linkedVisual(scene, {body, links}) {
  function find(name) {
    const node = scene.getObjectByName(name);
    if (!node || node.parent !== scene) throw Error('Vehicle GLB is missing root node ' + name + '.');
    return node;
  }
  const chassis = find(body);
  const wheels = links.map(find);
  return () => {
    const body = part(chassis, false);
    return {body, links: wheels.map(wheel => part(wheel, true)), lights: vehicleLamps(body.children[0])};
  };
}

export async function loadLinkedVisual({url, ...parts}) {
  const {scene} = await new GLTFLoader().loadAsync(url.href);
  if (parts.body === undefined) return () => ({body:scene.clone(true), links:[]});
  return linkedVisual(scene, parts);
}

function namedNode(root, name) {
  const node = root.getObjectByName(name);
  if (!node) throw Error('The GLB is missing node ' + name + '.');
  return node;
}

// An authored cable mesh runs from y=0 to y=1 in its local frame. Its end
// targets can live anywhere in the asset, including on Rendered links.
function bindCables(body, cables) {
  const bindings = cables.map(([mesh,start,end]) =>
    [namedNode(body,mesh),namedNode(body,start),namedNode(body,end)]);
  const tip = new Vector3(), direction = new Vector3(), up = new Vector3(0,1,0);
  return () => {
    for (const [mesh,start,end] of bindings) {
      start.getWorldPosition(mesh.position);
      end.getWorldPosition(tip);
      mesh.parent.worldToLocal(mesh.position);
      mesh.parent.worldToLocal(tip);
      direction.copy(tip).sub(mesh.position);
      const length = direction.length();
      mesh.scale.y = length;
      if (length > 1e-6) mesh.quaternion.setFromUnitVectors(up,direction.divideScalar(length));
    }
  };
}

export async function loadRenderedAsset(url, {links = [], cables = []} = {}) {
  const {scene:body} = await new GLTFLoader().loadAsync(url.href);
  return {body, poseLinks:links.map(name => namedNode(body,name)), update:bindCables(body,cables)};
}
