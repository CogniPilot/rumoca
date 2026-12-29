import {Frustum, Matrix4, PerspectiveCamera, Vector3} from './frames.mjs';
import {cameraCapture, cameraDepth, cameraReflection} from './generated/scene-projections.mjs';
import {modelicaWaterTarget} from './modelica-water-target.mjs';

// Bind one camera convention across solid geometry and the water captures.
export function writeRasterCamera(rasterProjection, frame, projection, camera) {
  const data = rasterProjection(projection.elements, camera.near, camera.far, camera.matrixWorld.elements);
  projection.fromArray(data.subarray(0, 16));
  frame.set(data.subarray(16, 32));
  frame.set(data.subarray(32, 35), 24);
  frame.set(data.subarray(35), 180);
}

export function modelicaReflections(device, format, rasterProjection) {
  const camera = new PerspectiveCamera();
  const aim = new Vector3(), frustum = new Frustum(), projection = new Matrix4();
  const target = modelicaWaterTarget(device, format, 'Modelica water reflection');
  let enabled = false;

  function prepare(eye, tide, scale, viewport) {
    const capture = cameraCapture(viewport?.width ?? -1, viewport?.height ?? -1, scale, 0);
    enabled = Boolean(capture.enabled);
    const views = target.resize(capture.columns, capture.rows);
    if (enabled) {
      camera.copy(eye, false);
      eye.getWorldDirection(aim).add(eye.position);
      camera.up.setFromMatrixColumn(eye.matrixWorld, 1);
      const mirror = cameraReflection(tide, eye.position.z, aim.z, camera.up.z);
      camera.position.z = mirror.eye;
      aim.z = mirror.aim;
      camera.up.z = mirror.vertical;
      camera.lookAt(aim);
      camera.updateMatrixWorld();
      projection.multiplyMatrices(camera.projectionMatrix, camera.matrixWorldInverse);
      frustum.setFromProjectionMatrix(projection);
    }
    return {...views, projection, enabled};
  }

  return {
    prepare,
    intersects(object) {
      return enabled && (!object.frustumCulled || frustum.intersectsObject(object));
    },
    depth(point) {
      const m = camera.matrixWorldInverse.elements;
      return cameraDepth(m[2], m[6], m[10], m[14], point.x, point.y, point.z).depth;
    },
    begin: commands => target.begin(commands),
    write(frame, mirrorFrame) {
      mirrorFrame.set(frame);
      writeRasterCamera(rasterProjection, mirrorFrame, projection, camera);
      mirrorFrame[47] = 1;
    },
  };
}
