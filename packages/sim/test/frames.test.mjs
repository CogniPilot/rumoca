// The one pose frame change (viewer/frames.mjs): ENU poses land where the
// worlds have always drawn them, and the quaternion's scalar-first order is held.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import test from 'node:test';
import * as T from '../viewer/vendor/three.module.mjs';
import {enuQuaternionToScene, enuToScene, linkToScene, poseToScene, sceneQuaternionToEnu, sceneToEnu} from '../viewer/frames.mjs';
import {renderedEntity, renderedLayout} from '../viewer/render-system.mjs';

const close = (a, b, what) => assert.ok(Math.abs(a - b) < 1e-12, `${what}: ${a} vs ${b}`);
// A quaternion and its negation are the same rotation.
const sameRotation = (a, b, what) => close(Math.abs(a.dot(b)), 1, what);

test('the shared ENU replay matches the Bevy scene', async () => {
  const fixture = new URL('../../../examples/bevy-world/tests/render-replay.json', import.meta.url);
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
