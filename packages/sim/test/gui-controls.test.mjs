import assert from 'node:assert/strict';
import {test} from 'node:test';
import widgets, {timeline} from '../viewer/gui-actions.mjs';
import {timingCategories} from '../viewer/worker-profile.mjs';
import {launcher} from '../viewer/gui-launcher.mjs';
import {layers, style} from '../viewer/gui-charts.mjs';
import {mapLayout, preferences, section} from '../viewer/session-controls.mjs';

test('Modelica menu hierarchy and renderer options have shared sources', () => {
  assert.deepEqual(section('').map(([id]) => id), ['controls','instruments','settings','menu']);
  assert.equal(widgets.renderer.choiceSource, launcher.renderer.choiceSource);
  assert.equal(launcher.renderer.choiceSource, 'renderers');
  for (const [id, widget] of Object.entries(widgets)) {
    if (widget.role === 'selector' && !widget.choiceSource) {
      assert(widget.choices.some(opt => opt.value === widget.initialValue), id);
    }
  }
});

test('training opens at the launcher and stays out of vehicle sessions', () => {
  assert.equal(launcher.training.role, 'link');
  assert.equal(new URL(launcher.training.href, 'https://localhost/').searchParams.get('training'), 'choose');
  assert.equal(widgets.training, undefined);
  assert.deepEqual(section('menu').map(([id]) => id), ['pause','respawn','spawn','mainMenu']);
});

test('the timing panel and worker wire keys follow the generated Modelica description', () => {
  const {phases, ranges, initialMs} = timeline;
  assert.deepEqual(Object.keys(timingCategories), phases.map(p => p.phase));
  assert.equal(new Set(phases.map(p => p.pattern)).size, phases.length);
  assert.ok(phases.every(p => /^[a-f0-9]{6}$/i.test(p.color) && timingCategories[p.phase] === p.label));
  assert.deepEqual(ranges.map(r => r.durationMs), [0, 2000, 10000]);
  assert.ok(ranges.some(r => r.durationMs === initialMs && initialMs > 0));
  assert.equal(timeline.targetHz, 60);
});

test('HUD choices and pins restore individually and reset to Modelica defaults', () => {
  const entries = new Map();
  const storage = {
    getItem: key => entries.get(key),
    setItem: (key, value) => entries.set(key, value),
    removeItem: key => entries.delete(key),
  };
  const prefs = preferences(storage);
  prefs.select('sky', 'sunset');
  prefs.select('sky', 'invalid');
  prefs.pin('map');
  const restored = preferences(storage);
  assert.equal(restored.value('sky'), 'sunset');
  assert.equal(restored.pinned('map'), !widgets.map.pinned);
  restored.reset();
  assert.equal(entries.size, 0);
  assert.equal(preferences(storage).value('sky'), widgets.sky.initialValue);
  assert.equal(preferences(undefined).pinned('map'), widgets.map.pinned);
});

test('the chart keeps images, spawn labels and ownship registered after resize and zoom', () => {
  const points = [[3,-15],[-42,-6.5],[36,34],[-182,105],[31.875,30.25],[16,18]].map(positionENU => ({positionENU}));
  const layer = layers['RumPakStd.Worlds.Ocean.World'];
  const here = points[0].positionENU;
  for (const [w,h] of [[304,200],[250,200],[304,150]]) {
    const {bounds:[x,y,width,height],marks,tags} = mapLayout(points,here,w,h,{layer});
    const expected = ([e,n]) => [x+(e-layer.west)/(layer.east-layer.west)*width, y+(layer.north-n)/(layer.north-layer.south)*height];
    for (const [i,p] of points.entries()) {
      const [u,v] = expected(p.positionENU);
      assert.ok(Math.hypot(u-marks[i][0],v-marks[i][1])<1e-5);
      assert.ok(u>=0 && v>=0 && u<=w && v<=h);
      assert.ok(tags.slice(0,i).every(([a,b]) => Math.hypot(a-tags[i][0],b-tags[i][1])>=style.markerSize));
    }
    assert.deepEqual(marks.at(-1),marks[0]);
    const follow = mapLayout(points,here,w,h,{layer,steps:1,follow:true});
    assert.deepEqual(follow.marks.at(-1), [w/2,h/2]);
    assert.equal(follow.width, Math.round(layer.span/2));
  }
  const grid = mapLayout([],here,240,120);
  assert.equal(grid.bounds,undefined);
  assert.deepEqual(grid.marks,[[120,60]]);
});

test('fit shows every survey edge, including airports and optional city packs', () => {
  assert.equal(layers['RumPakStd.Worlds.PurdueAirport.World'].east, 12100);
  assert.ok(layers['RumPakCities.Worlds.Indianapolis.World']);
  for (const layer of Object.values(layers)) {
    for (const [w,h] of [[304,200],[180,285]]) {
      const home = [layer.west+1,layer.south+1];
      const fit = mapLayout([],home,w,h,{layer});
      const [x,y,width,height] = fit.bounds;
      assert.ok(x>=0 && y>=0 && x+width<=w && y+height<=h);
      const farther = mapLayout([],home,w,h,{layer,steps:-1});
      assert.equal(farther.bounds[2],width/2);
      assert.equal(mapLayout([],home,w,h,{layer,follow:true}).width,layer.span);
    }
  }
});
