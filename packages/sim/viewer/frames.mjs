// One home for the frame change between a Modelica pose and the viewer's scene.
//
// The pose contract (ROADMAP §3.3, P1a): `r` is the position in ENU metres
// (east, north, up) and `q` a scalar-first unit quaternion {w, x, y, z} that
// rotates the entity's body frame into ENU. The scene is three.js's Y-up frame,
// so east is x, up is y and north is -z: the ENU frame turned -90 degrees about
// east. Render, nameplates, the camera and the inspector all go through here, so
// no world converts poses on its own.
import * as T from './vendor/three.module.mjs';

// The scene frame relative to ENU: a rotation of -90 degrees about east.
const enuToSceneRotation = new T.Quaternion().setFromAxisAngle(new T.Vector3(1, 0, 0), -Math.PI / 2);
const sceneToEnuRotation = enuToSceneRotation.clone().invert();

/** An ENU point (east, north, up) as a scene point. */
export function enuToScene(east, north, up, target = new T.Vector3()) {
  return target.set(east, up, -north);
}

/** A scene point as ENU, [east, north, up]. */
export function sceneToEnu(point) {
  return [point.x, -point.z, point.y];
}

/** An ENU orientation, scalar first [w, x, y, z], as a scene quaternion. */
export function enuQuaternionToScene([w, x, y, z], target = new T.Quaternion()) {
  // q_scene = c * q_enu * c^-1, with c the ENU-to-scene rotation (three.js order is x, y, z, w).
  return target.copy(enuToSceneRotation).multiply(new T.Quaternion(x, y, z, w)).multiply(sceneToEnuRotation);
}

/** A scene quaternion as an ENU orientation, scalar first [w, x, y, z]. */
export function sceneQuaternionToEnu(quaternion) {
  const q = sceneToEnuRotation.clone().multiply(quaternion).multiply(enuToSceneRotation);
  return [q.w, q.x, q.y, q.z];
}

/** Optical camera axes (right, down, forward) into ENU, scalar first. */
export function opticalCameraQuaternion(cameraQuaternion) {
  const q = sceneToEnuRotation.clone().multiply(cameraQuaternion).multiply(new T.Quaternion(1,0,0,0));
  return [q.w,q.x,q.y,q.z];
}

/** Place an object at a pose {r: [e, n, u], q: [w, x, y, z]}. */
export function poseToScene({r, q}, object) {
  enuToScene(r[0], r[1], r[2], object.position);
  enuQuaternionToScene(q, object.quaternion);
  return object;
}

/** Place an object at link `k` of a link-pose array (rows of [e, n, u, w, x, y, z], P1a's linkPose). */
export function linkToScene(links, k, object) {
  const row = k * 7;
  return poseToScene({r: [links[row], links[row + 1], links[row + 2]],
    q: [links[row + 3], links[row + 4], links[row + 5], links[row + 6]]}, object);
}

/** Move a nested render link to an absolute scene pose. */
export function placeChild(node, pose, inverse) {
  node.position.copy(node.parent.worldToLocal(pose.position));
  node.quaternion.copy(node.parent.getWorldQuaternion(inverse).invert().multiply(pose.quaternion));
}
