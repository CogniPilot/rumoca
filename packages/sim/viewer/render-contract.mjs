import {validateInteraction} from './model-interaction.mjs';

// The browser adapter and other renderers receive the same ENU link rows.
export const sceneFormat = 'rumoca.render.scene.v1';
export const traceFormat = 'rumoca.render.trace.v1';
export const linkPoseColumns = 7;
export const terrainProbeLimit = 96;

const finiteVector = (values, count) => Array.isArray(values) && values.length === count && values.every(Number.isFinite);

export function validateCollisionPrimitives(shapes, bodyCount) {
  const expected = {Sphere:1,Capsule:2,Box:8};
  if (!Array.isArray(shapes) || shapes.some(shape => {
    if (!Number.isInteger(shape?.body) || shape.body < 1 || shape.body > bodyCount || !finiteVector(shape.center,3) ||
        !Number.isFinite(shape.radius) || shape.radius < 0 || !Array.isArray(shape.points) ||
        shape.points.some(point=>!finiteVector(point,3))) return true;
    const kind = shape.kind ?? (shape.radius > 0 ? 'Capsule' : 'Box');
    if (kind !== 'TriangleMesh') return shape.points.length !== expected[kind];
    return shape.points.length<3 || !Array.isArray(shape.faces) || !shape.faces.length || shape.faces.some(face =>
      !Array.isArray(face) || face.length!==3 || face.some(i=>!Number.isInteger(i)||i<1||i>shape.points.length));
  })) {
    throw new Error('Invalid render collision primitives');
  }
  return shapes;
}

export function validateScene(scene) {
  if (scene.format !== sceneFormat || scene.frame !== 'ENU') throw new Error('Unsupported render scene format');
  const {bodyNames, visuals} = scene;
  if (!Array.isArray(bodyNames) || !bodyNames.length || bodyNames.some(name => typeof name !== 'string' || !name)
      || new Set(bodyNames).size !== bodyNames.length || !Array.isArray(visuals)) {
    throw new Error('Invalid render scene link table');
  }
  for (const part of visuals) {
    if (!Number.isInteger(part.body) || part.body < 1 || part.body > bodyNames.length
        || typeof part.mesh !== 'string' || !/^[A-Za-z0-9_.-]+(?:\/[A-Za-z0-9_.-]+)*$/.test(part.mesh)
        || part.mesh.split('/').some(segment => segment === '.' || segment === '..')
        || !finiteVector(part.position, 3) || !finiteVector(part.quaternion, 4)
        || !finiteVector(part.scale, 3) || !finiteVector(part.color, 4)) {
      throw new Error('Invalid render scene mesh binding');
    }
  }
  if (scene.interaction !== undefined) validateInteraction(scene.interaction,bodyNames.length);
  if (scene.physics !== undefined) {
    const {links, spheres, colliders, spatialInertia} = scene.physics ?? {};
    if (!Array.isArray(links) || links.length !== bodyNames.length || links.some((link, i) =>
      !Number.isInteger(link?.parent) || link.parent < 0 || link.parent > i || !finiteVector(link.center, 3) ||
      (link.joint !== null && (!link.parent || typeof link.joint?.name !== 'string' ||
        !finiteVector(link.joint.axis, 3) || !(Math.hypot(...link.joint.axis) > 0))))) {
      throw new Error('Invalid render scene physics links');
    }
    if (!Array.isArray(spheres) || spheres.some(shape => !Number.isInteger(shape?.body) ||
      shape.body < 1 || shape.body > bodyNames.length || !finiteVector(shape.center, 3) ||
      !Number.isFinite(shape.radius) || shape.radius <= 0)) {
      throw new Error('Invalid render scene collision spheres');
    }
    if (colliders) validateCollisionPrimitives(colliders,bodyNames.length);
    if (spatialInertia && !finiteVector(spatialInertia,36*bodyNames.length)) throw new Error('Invalid spatial inertia rows');
  }
  return scene;
}

export function validateTrace(trace, bodyCount) {
  if (trace.format !== traceFormat || trace.frame !== 'ENU' || typeof trace.source !== 'string') {
    throw new Error('Unsupported render trace format');
  }
  const {times, poses} = trace;
  if (!Array.isArray(times) || times.length < 2 || !Array.isArray(poses) || poses.length !== times.length
      || times.some((time, i) => !Number.isFinite(time) || (i > 0 && time <= times[i - 1]))
      || poses.some(frame => !finiteVector(frame, bodyCount * linkPoseColumns))) {
    throw new Error('Invalid render link-pose trace');
  }
  return trace;
}
