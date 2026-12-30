import assert from 'node:assert/strict';
import test from 'node:test';
import {validWalkingSupport, walkingContactCenters} from '../viewer/agibot-contact.mjs';
import {ServoVoice} from '../viewer/gui-charts.mjs';
import {agibotServoMotion, supportPlanes} from '../viewer/agibot-preview.mjs';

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

test('A3 servo audio rejects rigid motion, duplicate ticks and stale limb poses', () => {
  const names = ['hip_roll','hip_yaw','knee','ankle_pitch','ankle_roll'];
  const bodies = names.map(name => ({name: 'left_'+name+'_Link', quaternion: {w:1,x:0,y:0,z:0}}));
  const motion = agibotServoMotion(bodies, [{id:'servo',clip:'servo.opus'}]);
  assert.equal(motion.audio.emitters.length,1);
  const [limb] = motion.audio.emitters;
  assert.equal(limb.transform,bodies[3]);
  motion.sample(0);
  for (const body of bodies) Object.assign(body.quaternion,{w:Math.SQRT1_2,z:Math.SQRT1_2});
  motion.sample(.02);
  assert.equal(limb.sample().volume,0);
  Object.assign(bodies[2].quaternion,{w:1,z:0});
  motion.sample(.02);
  assert.equal(limb.sample().volume,0);
  motion.sample(.04);
  assert.deepEqual(limb.sample(),{volume:.25,speed:2.02,frequency:2400});
  motion.sample(.04,true);
  assert.equal(limb.sample().volume,0);
  assert.equal(ServoVoice({speed:10,updatedMs:90,nowMs:440}).volume,0);
  assert.equal(ServoVoice({speed:10,updatedMs:90,nowMs:439}).volume,.25);
});
