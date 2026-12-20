import assert from 'node:assert/strict';
import {test} from 'node:test';
import {sceneFormat, traceFormat, validateScene, validateTrace} from '../viewer/render-contract.mjs';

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
