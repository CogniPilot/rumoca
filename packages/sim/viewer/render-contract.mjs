// The browser adapter and other renderers receive the same ENU link rows.
export const sceneFormat = 'rumoca.render.scene.v1';
export const traceFormat = 'rumoca.render.trace.v1';
export const linkPoseColumns = 7;

const finiteVector = (values, count) => Array.isArray(values) && values.length === count && values.every(Number.isFinite);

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
