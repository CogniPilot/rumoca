import {Color, DirectionalLight, HemisphereLight, PCFSoftShadowMap, Vector3} from '../../vendor/three.module.mjs';

export function mountDaylight(scene, renderer) {
  scene.background = new Color(0x9fc4e8);
  const ambient = new HemisphereLight(0xdfeaff, 0x4a4a42, 1.6);
  const sun = new DirectionalLight(0xfff2dc, 2.4);
  sun.position.set(40, 80, 30);
  scene.add(ambient, sun, sun.target);

  const frame = {sun: new Vector3(40, -30, 80).normalize(), sunLight: sun, yUp: true};
  const direction = new Vector3(), target = new Vector3();
  const shadowRight = new Vector3(), shadowUp = new Vector3();
  let recenterDistance = 0, texelSize = 0, lastPose;

  function invalidate() {
    if (sun.castShadow) sun.shadow.needsUpdate = true;
  }

  function pointSun([east, north, up]) {
    frame.sun.set(east, north, up).normalize();
    direction.set(east, up, -north).setLength(190);
    sun.position.copy(sun.target.position).add(direction);
    invalidate();
  }

  return {
    frame,
    configure(profile) {
      if (!profile) return;
      scene.background.set(profile.sky);
      ambient.color.set(profile.ambient.sky);
      ambient.groundColor.set(profile.ambient.ground);
      ambient.intensity = profile.ambient.intensity;
      sun.color.set(profile.sun.color);
      sun.intensity = profile.sun.intensity;
      pointSun(profile.sun.directionENU);
      if (!profile.shadows) return;
      const {span, size} = profile.shadows;
      recenterDistance = span / 24;
      texelSize = span / size;
      shadowRight.set(0, 1, 0).cross(direction);
      if (shadowRight.lengthSq() < 1e-6) shadowRight.set(1, 0, 0);
      shadowRight.normalize();
      shadowUp.crossVectors(direction, shadowRight).normalize();
      renderer.shadowMap.enabled = true;
      renderer.shadowMap.type = PCFSoftShadowMap;
      sun.castShadow = true;
      sun.shadow.autoUpdate = false;
      sun.shadow.mapSize.set(size, size);
      sun.shadow.bias = -.00013;
      sun.shadow.normalBias = .055;
      const half = span / 2;
      Object.assign(sun.shadow.camera, {left: -half, right: half, top: half, bottom: -half, near: 1, far: 420});
      sun.shadow.camera.updateProjectionMatrix();
      invalidate();
    },
    setSun([east, north, up]) {
      pointSun([east, north, up]);
      sun.intensity = 2.4 * Math.max(0, up);
    },
    setLighting({sun: direction, key, fill, color}) {
      pointSun(direction);
      sun.color.set(color);
      sun.intensity = key;
      ambient.intensity = fill;
    },
    invalidate,
    follow(east, up, south, pose) {
      if (!recenterDistance) return;
      target.set(east, up, south);
      if (target.distanceToSquared(sun.target.position) >= recenterDistance ** 2) {
        for (const axis of [shadowRight, shadowUp]) {
          const offset = target.dot(axis);
          target.addScaledVector(axis, Math.round(offset / texelSize) * texelSize - offset);
        }
        sun.target.position.copy(target);
        sun.position.copy(target).add(direction);
        invalidate();
      }

      // Moving meshes both cast and receive these shadows. A reused map
      // belongs to the same rendered pose, including the moving links.
      if (!lastPose || lastPose.length !== pose.length || pose.some((value, index) => value !== lastPose[index])) {
        lastPose = pose.slice();
        invalidate();
      }
    },
  };
}
