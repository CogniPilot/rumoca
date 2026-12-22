import {Group} from './vendor/three.module.mjs';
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
