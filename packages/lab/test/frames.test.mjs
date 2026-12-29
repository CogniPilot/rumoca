// The one pose frame change (viewer/frames.mjs): ENU poses land where the
// worlds have always drawn them, and the quaternion's scalar-first order is held.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import test from 'node:test';
import * as T from '../viewer/vendor/three.module.mjs';
import {deckPose, deckPlanarRates, deckTwist} from '../viewer/generated/earth-materials.mjs';
import {bindLinkPoses, enuQuaternionToScene, enuToScene, linkMeshRotation, linkToScene,
  opticalCameraQuaternion, placeChild, poseToScene, sceneQuaternionToEnu, sceneToEnu} from '../viewer/frames.mjs';
import {enuEulerQuaternion, renderedEntity, renderedLayout, yawOf} from '../viewer/render-system.mjs';

const close = (a, b, what) => assert.ok(Math.abs(a - b) < 1e-12, `${what}: ${a} vs ${b}`);
// A quaternion and its negation are the same rotation.
const sameRotation = (a, b, what) => close(Math.abs(a.dot(b)), 1, what);

test('vessel deck interpolation crosses the angular seam in both directions', () => {
  const a=179*Math.PI/180;
  const pose=deckPose(1,3,4,a,-a,.1, 3,7,5,-a,a,-.1, .5);
  const expected=[2,5,4.5,Math.PI,-Math.PI,0];
  assert.deepEqual(Object.keys(pose),['east','north','up','yaw','roll','pitch']);
  Object.values(pose).forEach((v,i)=>close(v,expected[i],'deck component '+i));
  const rates=deckPlanarRates(1,2,-.5, 2,0,.5, .25);
  assert.deepEqual(rates,{ve:1.25,vn:1.5,yawRate:-.25});
});

test('vessel angular velocity uses bow-up pitch and the displayed bearing', () => {
  const motion=deckTwist(0,0,0,0,0,0, 1,-2,.3,.04,.08,.05, .1,Math.PI/2,Math.PI/6, 0,0,0,0);
  const expected=[10,-20,3,.5,.4*Math.sqrt(3),.8];
  assert.deepEqual(Object.keys(motion),['ve','vn','vu','we','wn','wu']);
  Object.values(motion).forEach((v,i)=>close(v,expected[i],'deck velocity '+i));
});

test('stale deck reports and teleports reject only untrusted motion', () => {
  const sample=(dt,east,roll,measured=0)=>deckTwist(0,0,0,0,0,0, east,0,.1,0,roll,0,
    dt,0,0, measured,4,-3,.25);
  for(const dt of [0,.005,.65,1]) {
    const motion=sample(dt,1,.05,1);
    assert.deepEqual([motion.ve,motion.vn,motion.vu,motion.we,motion.wu],[4,-3,0,0,.25]);
  }
  const jump=sample(.1,4,.05);
  assert.equal(jump.ve,0);
  assert.equal(jump.vu,0);
  close(jump.we,.5,'valid rotation during a position jump');
  const spin=sample(.1,1,1.6);
  assert.equal(spin.we,0);
  assert.equal(spin.ve,10);
  assert.equal(spin.vu,1);
  const heave=sample(.1,1,.05,1);
  assert.deepEqual([heave.ve,heave.vn,heave.vu,heave.wu],[4,-3,1,.25]);
});

test('the shared ENU replay matches the Bevy scene', async () => {
  const fixture = new URL('../../../crates/rumoca-lab-bevy/tests/render-replay.json', import.meta.url);
  const layout = renderedLayout([
    {name: 'render.id', dimensions: [1]}, {name: 'render.pose', dimensions: [1, 7]},
    {name: 'render.meshId', dimensions: [1]},
  ]);
  for (const {row: [id, meshId, ...pose], translation, forward} of JSON.parse(await readFile(fixture, 'utf8'))) {
    const frame = renderedEntity(layout, Float64Array.of(id, ...pose, meshId), 0);
    const object = poseToScene(frame, new T.Object3D());
    assert.equal(frame.id, id);
    assert.equal(frame.meshId, meshId);
    assert.ok(object.position.distanceTo(new T.Vector3(...translation)) < 1e-12);
    assert.ok(new T.Vector3(1, 0, 0).applyQuaternion(object.quaternion).distanceTo(new T.Vector3(...forward)) < 1e-12);
  }
});

test('an ENU point lands where City draws it: east, up, minus north', () => {
  const point = enuToScene(3, 4, 5);
  assert.deepEqual([point.x, point.y, point.z], [3, 5, -4]);
  assert.deepEqual(sceneToEnu(point), [3, 4, 5]);
});

test('the identity orientation draws body x east (+x), body y north (-z) and body z up (+y)', () => {
  const scene = enuQuaternionToScene([1, 0, 0, 0]);
  for (const [body, expected] of [[[1, 0, 0], [1, 0, 0]], [[0, 1, 0], [0, 0, -1]], [[0, 0, 1], [0, 1, 0]]]) {
    // A body vector, written in scene axes, then turned by the scene orientation.
    const drawn = enuToScene(...body).applyQuaternion(scene);
    drawn.toArray().forEach((value, i) => close(value, expected[i], `body ${body} axis ${i}`));
  }
});

test('a rotated body vector is drawn where its ENU image is', () => {
  // A yaw of 30 degrees about up, then a pitch, as an ENU rotation.
  const enu = new T.Quaternion().setFromAxisAngle(new T.Vector3(0, 0, 1), Math.PI / 6)
    .multiply(new T.Quaternion().setFromAxisAngle(new T.Vector3(0, 1, 0), 0.2));
  const body = new T.Vector3(1, 0.5, -0.25);
  const enuImage = body.clone().applyQuaternion(enu);
  const expected = enuToScene(enuImage.x, enuImage.y, enuImage.z);
  // Draw: the scene rotation applied to the body vector expressed in scene axes.
  const scene = enuQuaternionToScene([enu.w, enu.x, enu.y, enu.z]);
  const bodyInScene = enuToScene(body.x, body.y, body.z).applyQuaternion(scene);
  close(bodyInScene.x, expected.x, 'x');
  close(bodyInScene.y, expected.y, 'y');
  close(bodyInScene.z, expected.z, 'z');
});

test('a 90 degree yaw and a 30 degree pitch: the scene forward is (e, u, -n) of the ENU forward, for a pose and a link', () => {
  // Body x forward. Yaw +90 degrees about up (body x to north), then pitch 30 degrees nose up about body y.
  const yaw = new T.Quaternion().setFromAxisAngle(new T.Vector3(0, 0, 1), Math.PI / 2);
  const pitch = new T.Quaternion().setFromAxisAngle(new T.Vector3(0, 1, 0), -Math.PI / 6);
  const enu = yaw.clone().multiply(pitch);
  const forwardEnu = new T.Vector3(1, 0, 0).applyQuaternion(enu);
  close(forwardEnu.x, 0, 'ENU forward east');
  close(forwardEnu.y, Math.cos(Math.PI / 6), 'ENU forward north');
  close(forwardEnu.z, Math.sin(Math.PI / 6), 'ENU forward up');
  const expected = enuToScene(forwardEnu.x, forwardEnu.y, forwardEnu.z);
  const q = [enu.w, enu.x, enu.y, enu.z];
  const posed = poseToScene({r: [0, 0, 0], q}, new T.Object3D());
  const linked = linkToScene(Float64Array.of(5, 6, 7, ...q), 0, new T.Object3D());
  for (const [object, what] of [[posed, 'pose'], [linked, 'link']]) {
    // The body's forward, written in scene axes, turned by the object's scene orientation.
    const forwardScene = enuToScene(1, 0, 0).applyQuaternion(object.quaternion);
    forwardScene.toArray().forEach((value, i) => close(value, expected.getComponent(i), `${what} forward axis ${i}`));
  }
  assert.deepEqual(linked.position.toArray(), enuToScene(5, 6, 7).toArray(), 'the link row places its position');
});

test('nested FLU links follow absolute Modelica poses under the glTF conversion node', () => {
  const parent = new T.Object3D(), foot = new T.Object3D();
  parent.quaternion.set(0.5, -0.5, -0.5, -0.5);
  parent.position.set(10, 0.8, -4);
  parent.add(foot);
  const half = Math.SQRT1_2;
  const target = linkToScene([10, 4.1, 0.035, half, 0, 0, half], 0, new T.Object3D());
  target.quaternion.multiply(linkMeshRotation('FLU', Math.PI / 2));
  placeChild(foot, target, new T.Quaternion());
  const point = foot.localToWorld(new T.Vector3(0.1, 0, -0.035));
  close(point.distanceTo(enuToScene(10, 4.2, 0)), 0, 'rotated toe touches the ground');
  sameRotation(linkMeshRotation(undefined, Math.PI / 2),
    new T.Quaternion(0, half, 0, half), 'standard glTF yaw');
});

test('scene and ENU orientations round-trip, scalar first', () => {
  const enu = [Math.cos(0.4), 0.1, -0.3, Math.sqrt(1 - Math.cos(0.4) ** 2 - 0.1 - 0)];
  const norm = Math.hypot(...enu);
  const unit = enu.map(v => v / norm);
  const back = sceneQuaternionToEnu(enuQuaternionToScene(unit));
  sameRotation(new T.Quaternion(back[1], back[2], back[3], back[0]), new T.Quaternion(unit[1], unit[2], unit[3], unit[0]), 'round trip');
});

test('a pose and a link row place an object the same way', () => {
  const pose = {r: [10, 20, 2], q: [Math.cos(0.3), 0, 0, Math.sin(0.3)]};
  const a = poseToScene(pose, new T.Object3D());
  const b = linkToScene(Float64Array.of(0, 0, 0, 1, 0, 0, 0, ...pose.r, ...pose.q), 1, new T.Object3D());
  assert.deepEqual(a.position.toArray(), b.position.toArray());
  sameRotation(a.quaternion, b.quaternion, 'link 1');
});

test('the scalar-first order matters: reading it as scalar-last draws a different rotation', () => {
  const q = [Math.cos(0.3), 0, 0, Math.sin(0.3)];
  const right = enuQuaternionToScene(q);
  const wrongNorm = Math.hypot(q[1], q[2], q[3], q[0]);
  const wrong = enuQuaternionToScene([q[3], q[0], q[1], q[2]].map(v => v / wrongNorm));
  assert.ok(Math.abs(Math.abs(right.dot(wrong)) - 1) > 1e-3, 'a swapped order must not pass as the same rotation');
});

test('bound pose rows preserve absolute links as their shared parent moves', () => {
  const body = new T.Group(), mesh = new T.Group(), trim = new T.Group(), tip = new T.Group();
  body.add(mesh);
  mesh.rotation.x = -Math.PI / 2;
  mesh.add(trim);
  trim.add(tip);
  const apply = bindLinkPoses(body, [trim, tip], linkMeshRotation('FLU', 0));
  const h = Math.SQRT1_2;
  for (const x of [8, 9]) {
    apply(Float64Array.of(x, 10, 12, h, 0, 0, h,
      x, 12, 12, 1, 0, 0, 0,
      x + 0.002, 12, 12, h, 0, h, 0));
    const world = tip.getWorldPosition(new T.Vector3());
    close(world.distanceTo(enuToScene(x + 0.002, 12, 12)), 0, 'absolute tip');
    const facing = new T.Quaternion(0, 0, -h, h).multiply(new T.Quaternion(-h, 0, 0, h));
    sameRotation(tip.getWorldQuaternion(new T.Quaternion()), facing, 'tip orientation');
  }
});

test('an unrotated scene camera has its optical axis pointing north in ENU', () => {
  const [w,x,y,z] = opticalCameraQuaternion(new T.Quaternion());
  const direction = new T.Vector3(0, 0, 1).applyQuaternion(new T.Quaternion(x,y,z,w));
  close(direction.distanceTo(new T.Vector3(0, 1, 0)), 0, 'camera forward');
});

test('rolled and pitched poses preserve heading and the complete optical triad', () => {
  for (const yaw of [-3.13, -.45, .9, 3.13]) {
    const attitude = enuEulerQuaternion(.68, -.47, yaw);
    const [w, x, y, z] = attitude;
    const rotation = new T.Quaternion().setFromEuler(new T.Euler(.68, -.47, yaw, 'ZYX'));
    sameRotation(new T.Quaternion(x, y, z, w), rotation, 'body');
    close(yawOf(attitude), yaw, 'horizontal bearing');
    const camera = enuQuaternionToScene(attitude);
    const [a, b, c, d] = opticalCameraQuaternion(camera);
    const optical = new T.Quaternion(b, c, d, a);
    for (const [axis, scene] of [[[1,0,0],[1,0,0]], [[0,1,0],[0,-1,0]], [[0,0,1],[0,0,-1]]]) {
      const measured = new T.Vector3(...axis).applyQuaternion(optical);
      const expected = sceneToEnu(new T.Vector3(...scene).applyQuaternion(camera));
      close(measured.distanceTo(new T.Vector3(...expected)), 0, 'optical axis');
    }
  }
});
