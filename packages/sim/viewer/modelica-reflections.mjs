import {Frustum, Matrix4, PerspectiveCamera, Vector3} from './vendor/three.module.mjs';
import {modelicaWaterTarget} from './modelica-water-target.mjs';

export function modelicaReflections(device, format) {
  const camera = new PerspectiveCamera();
  const aim = new Vector3(), frustum = new Frustum(), projection = new Matrix4();
  const target = modelicaWaterTarget(device, format, 'Modelica water reflection');
  let enabled = false;

  function prepare(eye, tide, scale) {
    enabled = scale > 0;
    const views = target.resize(enabled ? Math.round(512 * scale) : 1, enabled ? Math.round(320 * scale) : 1);
    if (enabled) {
      camera.copy(eye, false);
      eye.getWorldDirection(aim).add(eye.position);
      camera.position.z = 2 * tide - eye.position.z;
      aim.z = 2 * tide - aim.z;
      camera.up.setFromMatrixColumn(eye.matrixWorld, 1);
      camera.up.z *= -1;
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
      return m[2] * point.x + m[6] * point.y + m[10] * point.z + m[14];
    },
    begin: commands => target.begin(commands),
    write(frame, mirrorFrame) {
      mirrorFrame.set(frame);
      projection.toArray(mirrorFrame);
      camera.position.toArray(mirrorFrame, 24);
      mirrorFrame[47] = 1;
    },
  };
}
