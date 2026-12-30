import assert from 'node:assert/strict';
import test from 'node:test';
import {readFile} from 'node:fs/promises';
import {join} from 'node:path';
import {pathToFileURL} from 'node:url';
import {buildScene} from '../build-weather-runtime.mjs';
import {frameMeter} from '../viewer/world-hud.mjs';

const folder=buildScene();
const runtime=await import(pathToFileURL(join(folder,'rumoca_scene.js')));
await runtime.default({module_or_path:await readFile(join(folder,'rumoca_scene_bg.wasm'))});

test('the session FPS overlay omits simulation diagnostics even on a held state', () => {
  const label={};
  const frame=frameMeter(label,undefined,runtime,{fpsOnly:true});
  for (let i=0;i<=60;i++) frame(1000*i/60,0);
  assert.equal(label.textContent,'60 FPS');
  assert.equal(label.title,undefined);
});

test('repainting behind a held state counts toward FPS only', () => {
  const label={};
  const frame=frameMeter(label,undefined,runtime);
  for (let i=0;i<=60;i++) frame(1000*i/60,Math.floor(i/6)/10);
  assert.equal(label.textContent,'60 FPS · 10 new states/s · 1.00× real time');
  for (let i=1;i<=60;i++) frame(1000+1000*i/60,1+i/60);
  assert.equal(label.textContent,'60 FPS · 60 new states/s · 1.00× real time');
  for (let i=1;i<=60;i++) frame(2000+1000*i/60,2);
  assert.equal(label.textContent,'60 FPS · 0 new states/s · 0.00× real time');
});

test('hidden ticks do not count as draws and a restart does not add elapsed time', () => {
  const label={};
  const frame=frameMeter(label,undefined,runtime);
  frame(0,52);
  frame(100,52.5,false);
  frame(250,52.5);
  frame(500,0);
  frame(750,.5);
  assert.equal(frame(1000,.5),4);
  assert.equal(label.textContent,'4 FPS · 2 new states/s · 1.00× real time');
});
