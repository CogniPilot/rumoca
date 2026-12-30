import {Group, Quaternion, Vector3} from './frames.mjs';
import {loadModel} from './library-model.mjs';
import {vehicleLamps} from './vehicle-lights.mjs';

// Modelica's body and link frames use +X forward in the Three.js scene.
// The source asset uses -Z forward with Y up. Keep the import correction
// inside the posed node so subsequent simulation poses do not overwrite it.
export const glbForward = -Math.PI / 2;

function part(template, center) {
  const exportNode = template.clone(true);
  if (center) exportNode.position.set(0, 0, 0);
  const posed = new Group();
  posed.rotation.y = glbForward;
  posed.add(exportNode);
  return posed;
}

// A scalar Modelica readout can pose any number of local glTF hinges.
// Keep the authored rest orientation and group parts by the signal they share.
export function bindHinges(body, read) {
  const groups = new Map();
  const turn = new Quaternion();
  body.traverse(node => {
    const hinge = node.userData.rumocaHinge;
    if (!hinge) return;
    const {signal, angle, axis} = hinge;
    if (typeof signal !== 'string' || !signal || !Number.isFinite(angle) ||
        !Array.isArray(axis) || axis.length !== 3 || !axis.every(Number.isFinite) ||
        Math.hypot(...axis) < 1e-6) throw Error('Invalid hinge on ' + node.name);
    if (!groups.has(signal)) groups.set(signal, []);
    groups.get(signal).push({node, rest:node.quaternion.clone(), axis:new Vector3(...axis).normalize(), angle});
  });
  return () => {
    for (const [signal, parts] of groups) {
      const value = read(signal);
      if (!Number.isFinite(value)) continue;
      for (const {node, rest, axis, angle} of parts) {
        node.quaternion.multiplyQuaternions(rest, turn.setFromAxisAngle(axis, value * angle));
      }
    }
  };
}

export function linkedVisual(scene, {body, links}) {
  function find(name) {
    const node = scene.getObjectByName(name);
    if (!node || node.parent !== scene) throw Error('Vehicle GLB is missing root node ' + name + '.');
    return node;
  }
  const chassis = find(body);
  const parts = links.map(find);
  return () => {
    const body = part(chassis, false);
    return {body, links: parts.map(node => part(node, true)), lights: vehicleLamps(body.children[0])};
  };
}

export async function loadLinkedVisual({url, ...parts}) {
  const {scene} = await loadModel(url);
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
export function bindCables(body, cables) {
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
  const {scene:body} = await loadModel(url);
  return {body, poseLinks:links.map(name => namedNode(body,name)), update:bindCables(body,cables)};
}
