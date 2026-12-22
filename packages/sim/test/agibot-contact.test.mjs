import assert from 'node:assert/strict';
import test from 'node:test';
import {validWalkingSupport, walkingContactCenters} from '../viewer/agibot-contact.mjs';
import {supportPlanes} from '../viewer/agibot-preview.mjs';

test('the CUDA hull runner receives 65 support planes followed by the pelvis plane', () => {
  const contactCenters = Array.from({length: 65}, (_, i) => [i, 0, 10]).flat();
  const contacts = walkingContactCenters({contactCenters});
  assert.deepEqual(contacts, {primary: contactCenters, secondary: [], hulls: true});
  const heightAt = (x, _y, _z, slope) => {
    slope[0] = x < 64 ? .1 : .2;
    return slope[0] * x;
  };
  const sample = supportPlanes([0, 0, 0], 0, heightAt);
  const planes = JSON.parse(sample(contacts.primary, [0, 0, 11], contacts.secondary));
  assert.ok(validWalkingSupport(planes));
  assert.equal(planes.length, 66 * 4);
  assert.ok(Math.abs(planes[64 * 4] + .2 / Math.hypot(1, .2)) < 1e-10);
  assert.ok(Math.abs(planes[65 * 4] + .1 / Math.hypot(1, .1)) < 1e-10);
  assert.ok(!validWalkingSupport([...planes, 0, 0, 1, 0]));
});

test('the sphere runner keeps the pelvis between the sole and body planes', () => {
  const soleCenters = new Array(26 * 3).fill(0);
  const bodyContactCenters = [2, 0, 0, 3, 0, 0];
  const contacts = walkingContactCenters({soleCenters, bodyContactCenters});
  assert.equal(contacts.hulls, false);
  const sample = supportPlanes([0, 0, 0], 0, x => x);
  const planes = JSON.parse(sample(contacts.primary, [1, 0, 0], contacts.secondary));
  assert.ok(validWalkingSupport(planes));
  assert.deepEqual([26, 27, 28].map(row => planes[4 * row + 3]), [-1, -2, -3]);
});
