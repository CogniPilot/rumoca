// Bind Rumoca.Rendering.SceneFrame to either renderer's scene objects.
import {rendererChoice} from './renderer-choice.mjs';
import {sceneDirection, sceneEnu, sceneLinkAxis, sceneOptical} from './generated/scene-projections.mjs';
import {poseAt} from './render-system.mjs';

export const useThree = typeof location === 'undefined' ||
  rendererChoice(new URL(location.href)) === 'three';
// Standalone previews use the coordinate frame without the Earth shaders.
const threeKit = () => import('./vendor/three.module.mjs');
export let threeMaterials;
export async function loadThree() {
  const [kit, materials] = await Promise.all([
    threeKit(), import('./generated/earth-materials.mjs'),
  ]);
  threeMaterials = materials;
  return kit;
}
export const sceneKit = useThree
  ? await threeKit()
  : await (await import('./modelica-gltf.mjs')).sceneBindings();
const T = sceneKit;
export const {BackSide, Box3, ClampToEdgeWrapping, Color, FrontSide, Frustum, Group, Matrix3,
  Matrix4, MirroredRepeatWrapping, PerspectiveCamera, Quaternion, RepeatWrapping, SRGBColorSpace,
  Sphere, StaticDrawUsage, TextureLoader, Vector3, Vector4} = T;

/** An ENU point (east, north, up) as a scene point. */
export function enuToScene(east, north, up, target = new T.Vector3()) {
  const {x, y, z} = sceneDirection(east, north, up);
  return target.set(x, y, z);
}

/** A scene point as ENU, [east, north, up]. */
export function sceneToEnu({x, y, z}) {
  const {east, north, up} = sceneEnu(x, y, z);
  return [east, north, up];
}

/** An ENU orientation, scalar first [w, x, y, z], as a scene quaternion. */
export function enuQuaternionToScene([w, east, north, up], target = new T.Quaternion()) {
  const {x, y, z} = sceneDirection(east, north, up);
  return target.set(x, y, z, w);
}

/** A scene quaternion as an ENU orientation, scalar first [w, x, y, z]. */
export function sceneQuaternionToEnu({x, y, z, w}) {
  const {east, north, up} = sceneEnu(x, y, z);
  return [w, east, north, up];
}

/** Optical camera axes (right, down, forward) into ENU, scalar first. */
export function opticalCameraQuaternion(camera) {
  const {w,x,y,z} = sceneOptical(camera.x, camera.y, camera.z, camera.w);
  return [w,x,y,z];
}

/** Place an object at a pose {r: [e, n, u], q: [w, x, y, z]}. */
export function poseToScene({r, q}, object) {
  enuToScene(r[0], r[1], r[2], object.position);
  enuQuaternionToScene(q, object.quaternion);
  return object;
}

/** Place an object at link `k` of a link-pose array (rows of [e, n, u, w, x, y, z], P1a's linkPose). */
export function linkToScene(links, k, object) {
  return poseToScene(poseAt(links, k), object);
}

/** MJCF links authored forward-left-up keep their mesh axes below the glTF root. */
export function linkMeshRotation(frame, yaw = 0) {
  const {x, y, z, w} = sceneLinkAxis(Number(frame === 'FLU'), yaw);
  return new T.Quaternion(x, y, z, w);
}

/** Move a nested render link to an absolute scene pose. */
export function placeChild(node, pose, inverse) {
  node.position.copy(node.parent.worldToLocal(pose.position));
  node.quaternion.copy(node.parent.getWorldQuaternion(inverse).invert().multiply(pose.quaternion));
}

/** Bind the scene hierarchy once. Native carriers consume one dense pose per model. */
export function bindLinkPoses(body, parts, axis, signal) {
  if (T.native) {
    const links = new T.native.SceneLinks(body.frame, axis);
    for (const part of parts) links.bind(part.frame);
    signal?.addEventListener('abort', () => links.free(), {once:true});
    return values => links.pose(values);
  }
  const link = new T.Object3D(), inverse = new T.Quaternion();
  return values => {
    linkToScene(values, 0, body);
    for (let row = 1; row <= parts.length; row++) {
      linkToScene(values, row, link);
      link.quaternion.multiply(axis);
      placeChild(parts[row - 1], link, inverse);
    }
  };
}
