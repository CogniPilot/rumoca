// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import test from 'node:test';
import {departureFrame} from '../viewer/earth-grid.mjs';
import {landscapeAudio,mountLandscape} from '../viewer/model-audio.mjs';

const flush = () => new Promise(resolve => setImmediate(resolve));
const near = (a,b) => assert.ok(Math.abs(a-b)<1e-9,a+' vs '+b);
const clips = {outdoor:'outdoor-ambiance', city:'city-outside', wind:'wind-whoosh',
  crickets:'crickets', gale:'wind1'};

function observation(urban, elevation=175) {
  const cues = Object.entries(clips).map(([id,name]) => [id,
    'modelica://RumPakStd/Resources/Audio/Effects/'+name+'.opus']);
  return {side:2,width:1024,ground:Array(4).fill(elevation),urban,...Object.fromEntries(cues)};
}

function levels(sound) {
  return Object.fromEntries(sound.emitters.map(e => [
    e.settings.clip.pathname.split('/').at(-1).slice(0,-5), e.sample().volume
  ]));
}

test('survey mix follows sun elevation, terrain-relative altitude and wind speed', () => {
  const sound = landscapeAudio(observation([0,0,0,0]));
  const listener = {x:0,y:177,z:0};
  sound.update(listener,0.4);
  near(levels(sound)['outdoor-ambiance'],0.34);
  near(levels(sound).crickets,0);
  sound.update(listener,-0.3);
  near(levels(sound)['outdoor-ambiance'],0);
  near(levels(sound).crickets,0.25);
  sound.update({...listener,y:275},-0.3,{east:0,north:0});
  near(levels(sound).crickets,0);
  near(levels(sound)['wind-whoosh'],0.325);
  sound.update({...listener,y:275},0.4,{east:12,north:16});
  near(levels(sound)['wind-whoosh'],0);
  near(levels(sound).wind1,0.515);
});

test('a rotated launch frame crosses mapped street pages without restarting the loops',async () => {
  const origin = {blockSpan:1024,elevation:175,
    departures:[{runway:'09',east:-400,north:-256,length:1500,heading:90}]};
  const frame = departureFrame(origin,'09');
  const requests = [], attached = [];
  const district = {frame,origin,async ambience({id}) {
    requests.push(id);
    return observation(id==='-1,0' ? [0,1,0,0] : [1,1,0,1]);
  }};
  const controller = new AbortController();
  const mix = mountLandscape({attach:s=>attached.push(s)},{district},controller.signal);
  const listen = (east,south,height=2) => {
    const [x,north] = frame.local(east,south);
    mix.update({x,z:-north,y:height},0.4);
  };
  listen(-512,256);
  listen(-512,256);
  await flush();
  listen(-512,256);
  near(levels(attached[0])['city-outside'],0.31*Math.sqrt(0.5*0.75));
  listen(512,256);
  near(levels(attached[0])['city-outside'],0.31*Math.sqrt(0.75));
  await flush();
  listen(512,256);
  near(levels(attached[0])['city-outside'],0.31*Math.sqrt(0.875));
  listen(512,256,100);
  near(levels(attached[0])['city-outside'],0);
  listen(-512,256);
  assert.deepEqual(requests,['-1,0','0,0']);
  assert.equal(attached.length,1);
  assert.equal(attached[0].emitters.length,5);
  controller.abort();
});

test('late sound pages cannot attach to a closed flight', async () => {
  const controller = new AbortController();
  const origin = {blockSpan:1024,elevation:0};
  const district = {origin,frame:departureFrame(origin),ambience:async()=>observation([0,0,0,0])};
  const attached = [];
  const mix = mountLandscape({attach:s=>attached.push(s)},{district},controller.signal);
  mix.update({x:1,y:2,z:3},0.8);
  controller.abort();
  await flush();
  assert.equal(attached.length,0);
});
