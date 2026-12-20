import assert from 'node:assert/strict';
import {test} from 'node:test';
import {sceneFormat, traceFormat, validateScene, validateTrace, validateCollisionPrimitives} from '../viewer/render-contract.mjs';
import {commandForKey} from '../viewer/model-interaction.mjs';

const scene = {format:sceneFormat, frame:'ENU', bodyNames:['root', 'arm'], visuals:[{
  body:2, mesh:'meshes/arm.STL', position:[0, 0, 0], quaternion:[1, 0, 0, 0],
  scale:[1, 1, 1], color:[.4, .4, .4, 1],
}]};
const frame = [1, 2, 3, 1, 0, 0, 0, 4, 5, 6, 1, 0, 0, 0];
const trace = {format:traceFormat, frame:'ENU', source:'Modelica', times:[0, .5], poses:[frame, frame]};

test('a scene and its trace share ordered ENU link rows', () => {
  assert.equal(validateScene(scene), scene);
  assert.equal(validateTrace(trace, scene.bodyNames.length), trace);
});

test('the render adapter rejects incompatible frames and link layouts', () => {
  assert.throws(() => validateScene({...scene, frame:'Y-up'}), /format/);
  assert.throws(() => validateScene({...scene, visuals:[{...scene.visuals[0], body:3}]}), /binding/);
  assert.throws(() => validateScene({...scene, visuals:[{...scene.visuals[0], mesh:'../outside.STL'}]}), /binding/);
  assert.throws(() => validateTrace(trace, 3), /trace/);
  assert.throws(() => validateTrace({...trace, times:[.5, .5]}, 2), /trace/);
});

test('physics links and sphere owners follow the render body order', () => {
  const physics = {links: [
    {parent: 0, center: [0, 0, 0], joint: null},
    {parent: 1, center: [0, .2, 0], joint: {name: 'shoulder', axis: [0, 1, 0]}},
  ], spheres: [{body: 2, center: [0, 0, .4], radius: .06}]};
  assert.equal(validateScene({...scene, physics}).physics, physics);
  assert.throws(() => validateScene({...scene, physics: {...physics, links: physics.links.toReversed()}}), /physics links/);
  assert.throws(() => validateScene({...scene, physics: {...physics, spheres: [{...physics.spheres[0], body: 3}]}}), /spheres/);
});

test('capsules, boxes, and indexed meshes belong to the declared links', () => {
  const capsule = {body: 2, center: [0, 0, 0], radius: .015, points: [[-.03, 0, 0], [.03, 0, 0]]};
  const box = {body: 2, center: [0, 0, 0], radius: 0, points: Array.from({length: 8}, (_, i) =>
    [0, 1, 2].map(axis => (i & (1 << axis)) ? .04 : -.04))};
  const mesh={body:2,kind:'TriangleMesh',center:[0,0,0],radius:0,
    points:[[0,0,0],[0,1,0],[0,0,1]],faces:[[1,2,3]]};
  assert.deepEqual(validateCollisionPrimitives([capsule, box, mesh], 2), [capsule, box, mesh]);
  assert.throws(() => validateCollisionPrimitives([{...capsule, body: 3}], 2), /collision primitives/);
  assert.throws(() => validateCollisionPrimitives([{...box, points: capsule.points}], 2), /collision primitives/);
  assert.throws(() => validateCollisionPrimitives([{...mesh, faces:[[0,1,2]]}], 2), /collision primitives/);
});

test('camera mounts and command intents are independent of mesh assets', () => {
  const mounted={id:'eye',label:'Eye',kind:'mounted',body:2,position:[.03,0,0],quaternion:[1,0,0,0],fieldOfView:72};
  const commands=[{id:'ahead',label:'Walk ahead',intent:'forward'}];
  const interaction={views:[mounted],commands};
  assert.equal(validateScene({...scene,visuals:[],interaction}).interaction,interaction);
  assert.equal(commandForKey(commands,'KeyW').id,'ahead');
  assert.equal(commandForKey(commands,'ArrowUp').id,'ahead');
  assert.equal(commandForKey(commands,'KeyS'),undefined);
  assert.throws(()=>validateScene({...scene,interaction:{...interaction,views:[{...mounted,body:3}]}}),/camera view/);
  assert.throws(()=>validateScene({...scene,interaction:{...interaction,commands:[...commands,...commands]}}),/interaction table/);
});
