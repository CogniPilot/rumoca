import {Color, DirectionalLight, HemisphereLight, PCFSoftShadowMap, Vector3} from '../../vendor/three.module.mjs';

export function mountDaylight(scene, renderer) {
  scene.background = new Color(0x9fc4e8);
  const ambient = new HemisphereLight(0xdfeaff, 0x4a4a42, 1.6);
  const sun = new DirectionalLight(0xfff2dc, 2.4);
  sun.position.set(40, 80, 30);
  scene.add(ambient, sun, sun.target);

  const direction = new Vector3(), target = new Vector3(), lastCaster = new Vector3(Infinity, Infinity, Infinity);
  let shadowCell = 0, lastYaw = 0, lastUpdate = 0;

  function invalidate() {
    if (sun.castShadow) sun.shadow.needsUpdate = true;
  }

  return {
    configure(profile) {
      if (!profile) return;
      scene.background.set(profile.sky);
      ambient.color.set(profile.ambient.sky);
      ambient.groundColor.set(profile.ambient.ground);
      ambient.intensity = profile.ambient.intensity;
      sun.color.set(profile.sun.color);
      sun.intensity = profile.sun.intensity;
      const [east, north, up] = profile.sun.directionENU;
      direction.set(east, up, -north).setLength(190);
      sun.position.copy(direction);
      if (!profile.shadows) return;
      const {span, size} = profile.shadows;
      shadowCell = span / 24;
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
    invalidate,
    follow(east, up, south, yaw) {
      if (!shadowCell) return;
      const cell = coordinate => Math.round(coordinate / shadowCell) * shadowCell;
      target.set(cell(east), cell(up), cell(south));
      const movedCell = !target.equals(sun.target.position);
      if (movedCell) {
        sun.target.position.copy(target);
        sun.position.copy(target).add(direction);
      }
      const now = performance.now();
      if (!movedCell && now - lastUpdate < 50) return;
      if (!movedCell && Math.hypot(lastCaster.x - east, lastCaster.y - up, lastCaster.z - south) < .3
          && Math.abs(yaw - lastYaw) < .08) return;
      lastCaster.set(east, up, south);
      lastYaw = yaw;
      lastUpdate = now;
      invalidate();
    },
  };
}
