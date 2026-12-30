import {sceneKit} from '../../frames.mjs';
import {shadowSample, sunShadow} from '../../generated/scene-projections.mjs';

function shadowPass(light, renderer, {Vector3, PCFSoftShadowMap}) {
  const {shadow, target} = light;
  const direction = light.position.clone(), center = new Vector3();
  const right = new Vector3(), up = new Vector3();
  let snap, texel, recenter;

  function invalidate() {
    if (light.castShadow) shadow.needsUpdate = true;
  }

  function point(axis, span, size, fit, refresh = true) {
    direction.copy(axis);
    if (fit) direction.setLength(fit.lightDistance);
    light.position.copy(target.position).add(direction);
    if (!fit) return;
    if (shadow.map && shadow.mapSize.x !== size) {
      shadow.dispose();
      shadow.map = shadow.mapPass = null;
    }
    snap ||= !light.castShadow || texel !== fit.texel || shadow.mapSize.x !== size;
    light.castShadow = fit.enabled > 0;
    if (!light.castShadow) return;
    recenter = fit.recenter;
    texel = fit.texel;
    right.set(0, 1, 0).cross(direction);
    if (right.lengthSq() < 1e-6) right.set(1, 0, 0);
    right.normalize();
    up.crossVectors(direction, right).normalize();
    shadow.bias = fit.bias;
    shadow.normalBias = fit.normalBias;
    if (snap || refresh) invalidate();
    if (!snap) return;
    renderer.shadowMap.enabled = true;
    renderer.shadowMap.type = PCFSoftShadowMap;
    shadow.autoUpdate = false;
    shadow.mapSize.set(size, size);
    const half = span / 2;
    Object.assign(shadow.camera, {left: -half, right: half, top: half, bottom: -half,
      near: fit.nearPlane, far: fit.farPlane});
    shadow.camera.updateProjectionMatrix();
  }

  function follow(east, height, south) {
    if (!light.castShadow) return;
    center.set(east, height, south);
    if (!snap && center.distanceToSquared(target.position) < recenter ** 2) return;
    snap = false;
    for (const axis of [right, up]) {
      const offset = center.dot(axis);
      center.addScaledVector(axis, Math.round(offset / texel) * texel - offset);
    }
    target.position.copy(center);
    light.position.copy(center).add(direction);
    invalidate();
  }

  return {point, follow, invalidate};
}

export function mountDaylight(scene, renderer, kit = sceneKit) {
  const {Color, DirectionalLight, HemisphereLight, Vector3} = kit;
  scene.background ??= new Color(0x9fc4e8);
  const ambient = new HemisphereLight(0xdfeaff, 0x4a4a42, 1.6);
  const sun = new DirectionalLight(0xfff2dc, 2.4);
  sun.position.set(40, 80, 30);
  // Three's getShadowMask samples both projections. Only the sun emits light.
  const local = new DirectionalLight(0xffffff, 0);
  local.visible = false;
  scene.add(ambient, sun, sun.target, local, local.target);
  const district = shadowPass(sun, renderer, kit), subject = shadowPass(local, renderer, kit);
  const frame = {sun: new Vector3(40, -30, 80).normalize(), sunLight: sun, yUp: true};
  const direction = sun.position.clone().normalize();
  const sampledSun = new Vector3();
  let lastPose, coverage, lastSample;

  function invalidate() {
    district.invalidate();
    subject.invalidate();
  }

  function refreshDistrict(sample, fit, size) {
    if (sample && lastSample && sample.sceneryRevision === lastSample.sceneryRevision) {
      const {eye, subject, terrainTop, time} = sample;
      const change = frame.sun.distanceTo(sampledSun);
      if (!shadowSample(eye, subject, terrainTop, fit.farSplit, time, lastSample.time, change, size).refresh) return false;
    }
    sampledSun.copy(frame.sun);
    lastSample = sample;
    return true;
  }

  function fitShadow({span, size, fit = sunShadow(span, size, frame.sun.z)}, sample) {
    coverage = {span, size};
    district.point(direction, span, size, fit, refreshDistrict(sample, fit, size));
    const {nearSpan, nearSize} = fit;
    subject.point(direction, nearSpan, nearSize, sunShadow(nearSpan, nearSize, frame.sun.z));
    local.visible = local.castShadow;
  }

  function pointSun([east, north, up], settings = coverage, sample) {
    frame.sun.set(east, north, up).normalize();
    direction.set(east, up, -north);
    if (settings) fitShadow(settings, sample);
    else district.point(direction);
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
      pointSun(profile.sun.directionENU, profile.shadows);
    },
    shadows: fitShadow,
    setSun([east, north, up]) {
      pointSun([east, north, up]);
      sun.intensity = 2.4 * Math.max(0, up);
    },
    setLighting({sun: direction, key, fill, color}, settings, sample) {
      pointSun(direction, settings, sample);
      sun.color.set(color);
      sun.intensity = key;
      ambient.intensity = fill;
    },
    invalidate,
    dispose() {
      scene.remove(ambient, sun, sun.target, local, local.target);
      sun.shadow.dispose();
      local.shadow.dispose();
    },
    follow(east, up, south, pose) {
      if (!sun.castShadow) return;
      district.follow(east, up, south);
      subject.follow(east, up, south);
      // Moving meshes both cast and receive these shadows. A reused map
      // belongs to the same rendered pose, including the moving links.
      if (pose && (!lastPose || lastPose.length !== pose.length || pose.some((value, index) => value !== lastPose[index]))) {
        lastPose = pose.slice();
        invalidate();
      }
    },
  };
}
