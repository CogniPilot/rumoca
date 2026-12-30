import assert from 'node:assert/strict';
import test from 'node:test';
import {streetClock, streetRules} from '../viewer/generated/scene-projections.mjs';
import {observeStreetClock} from '../viewer/street-clock.mjs';
import {mountPageScene} from '../viewer/empty-world.mjs';
import {Group, Vector3} from '../viewer/frames.mjs';
import {mountActivity} from '../viewer/worlds/city/districts.mjs';

const address = 'ws://127.0.0.1:32001/traffic';
const terrainId = 'ab'.repeat(32);
const snapshot = {version:1, terrainId, rules:streetRules, generation:7, tick:104, seconds:83.5, sunUp:-0.1};

function observe(options = {}) {
  const canvas = {dataset:{}};
  const abort = new AbortController();
  const sockets = [], warnings = [];
  let elapsed = 0, redraws = 0;
  const clock = observeStreetClock({
    address, terrainId, canvas, signal:abort.signal, now:() => elapsed,
    redraw:() => redraws++, warn:message => warnings.push(message),
    connect(url) {
      const socket = {
        url, closed:false,
        close() { this.closed = true; this.onclose(); },
        emit(data) { this.onmessage({data}); },
        sendFrame(fields) { this.emit(JSON.stringify({...snapshot,...fields})); },
      };
      sockets.push(socket);
      return socket;
    },
    ...options,
  });
  return {
    clock, sockets, warnings, signal:abort.signal, data:canvas.dataset, redraws:() => redraws,
    advance:seconds => { elapsed += seconds; }, stop:() => abort.abort(),
  };
}

test('solo has no owner, explicit traffic requires a pinned survey and an explicit socket URL', () => {
  const solo = observe({address:null});
  assert.equal(solo.clock, undefined);
  assert.equal(solo.sockets.length, 0);
  assert.deepEqual(solo.data, {});
  for (const options of [
    {address:''}, {address:'/traffic'}, {address:'https://example.org/traffic'},
    {address:'ws://user:password@example.org'}, {address:address+'#part'}, {address:address+'#'},
    {address:'ws://:123'}, {terrainId:undefined}, {terrainId:'a'}, {terrainId:terrainId.toUpperCase()},
  ]) {
    const viewer = observe(options);
    assert.equal(viewer.sockets.length, 0);
    assert.equal(viewer.clock.sample(), undefined);
    assert.equal(viewer.data.trafficStatus, 'address' in options ? 'invalid' : 'unavailable');
    assert.equal(viewer.warnings.length, 1);
    viewer.stop();
  }
});

test('late join snaps, accepted ticks interpolate together and a new generation restarts immediately', () => {
  const viewer = observe({address:'wss://example.org/traffic'});
  const {clock, data, sockets:[socket]} = viewer;
  assert.equal(socket.url, 'wss://example.org/traffic');
  assert.equal(data.trafficStatus, 'connecting');
  socket.onopen();
  assert.equal(data.trafficStatus, 'waiting');
  assert.equal(clock.sample(), undefined);
  viewer.advance(123);
  socket.sendFrame();
  assert.deepEqual(data, {trafficStatus:'live', trafficTick:'104', trafficGeneration:'7'});
  assert.equal(clock.sample().seconds, 83.5);
  assert.equal(clock.sample().sunUp, -0.1);
  viewer.advance(1);
  socket.sendFrame({tick:105, seconds:83.55, sunUp:0.1});
  const count = viewer.redraws();
  viewer.advance(1/32);
  const expected = {};
  streetClock(expected, 83.5, 83.55, -0.1, 0.1, 1/32);
  assert.deepEqual(clock.sample(), expected);
  assert.ok(expected.seconds > 83.5 && expected.seconds < 83.55);
  assert.ok(viewer.redraws() > count);
  viewer.advance(5);
  assert.equal(clock.sample().seconds, 83.55);
  assert.equal(clock.sample().sunUp, 0.1);
  socket.sendFrame({generation:8, tick:1, seconds:0, sunUp:0.75});
  assert.equal(clock.sample().seconds, 0);
  assert.equal(clock.sample().sunUp, 0.75);
  assert.equal(data.trafficGeneration, '8');
  assert.equal(data.trafficTick, '1');
  viewer.stop();
  assert.equal(socket.closed, true);
  assert.equal(clock.sample(), undefined);
  assert.deepEqual(data, {});
});

test('stale ticks cannot move the clock backwards or revive invalidated actors', () => {
  const {clock, sockets:[socket], data, stop} = observe();
  socket.sendFrame();
  socket.sendFrame({tick:103, seconds:99});
  socket.sendFrame({tick:104, seconds:98});
  socket.sendFrame({generation:6, tick:110, seconds:102});
  socket.sendFrame({tick:106, seconds:40});
  assert.equal(data.trafficTick, '104');
  assert.equal(clock.sample().seconds, 83.5);
  socket.emit('null');
  assert.deepEqual(data, {trafficStatus:'waiting'});
  socket.sendFrame({tick:100});
  assert.equal(clock.sample(), undefined);
  socket.sendFrame({tick:105, seconds:84});
  assert.equal(clock.sample().seconds, 84);
  stop();
});

test('street actors use the remote hour and station even when the local scene is paused at night', () => {
  const {clock, sockets:[socket], signal, stop} = observe();
  const scene = new Group();
  const route = {id:5, walk:false, speed:1, offset:0, activity:[0,1], threshold:0.5,
    points:[[0,0,0,0],[10,0,0,10],[10,10,0,20],[0,10,0,30],[0,0,0,40]]};
  const draw = mountActivity(scene,[route],undefined,new Group(),signal,undefined,undefined,clock);
  const group = scene.children[0];
  const eye = new Vector3();
  draw(eye, 0, 1);
  assert.equal(group.visible, false);
  socket.sendFrame({seconds:10, sunUp:0.8});
  draw(eye, 0, -1);
  assert.equal(group.visible, true);
  const routeRoot = scene.getObjectByName('Route 5');
  assert.equal(routeRoot.position.x, 10);
  socket.emit('null');
  draw(eye, 15, 1);
  assert.equal(group.visible, false);
  socket.sendFrame({tick:105, seconds:20, sunUp:-0.8});
  draw(eye, 15, 1);
  assert.equal(routeRoot.visible, false);
  stop();
  assert.equal(scene.children.length, 0);
});

test('incorrect pins, malformed data and invalid clock fields stop the stream', () => {
  for (const fields of [
    {terrainId:'f'.repeat(64)}, {rules:'0'.repeat(64)}, {terrainId:terrainId.toUpperCase()},
    {version:2}, {extra:true}, {sunUp:undefined}, {rules:null}, {tick:0}, {generation:-1},
    {tick:2**53}, {generation:1.5}, {seconds:1e9+1}, {seconds:-1}, {seconds:'3'},
    {sunUp:1.01}, {sunUp:-2}, {sunUp:null}, '[', '[]', new Uint8Array(8),
  ]) {
    const {clock, sockets:[socket], data, warnings, stop} = observe();
    socket.sendFrame();
    if (typeof fields === 'string' || ArrayBuffer.isView(fields)) socket.emit(fields);
    else socket.sendFrame({...fields, tick:fields.tick ?? 105});
    assert.equal(socket.closed, true);
    assert.equal(clock.sample(), undefined);
    assert.ok(['mismatch','invalid'].includes(data.trafficStatus));
    assert.equal(warnings.length, 1);
    socket.sendFrame({tick:106});
    assert.equal(clock.sample(), undefined);
    stop();
  }
});

test('failed scene startup closes the live traffic stream and preserves the original error', async () => {
  const failure = new Error('HUD unavailable');
  let viewer;
  await assert.rejects(mountPageScene(new EventTarget(), async signal => {
    viewer = observe({signal});
    viewer.sockets[0].sendFrame();
    assert.equal(viewer.data.trafficStatus, 'live');
    throw failure;
  }), error => error === failure);
  assert.equal(viewer.sockets[0].closed, true);
  assert.equal(viewer.clock.sample(), undefined);
  assert.deepEqual(viewer.data, {});
});

test('leaving during startup cancels traffic retries and a cached page keeps its scene', async t => {
  t.mock.timers.enable({apis:['setTimeout']});
  const page = new EventTarget();
  let viewer;
  const loading = mountPageScene(page, async signal => {
    viewer = observe({signal});
    viewer.sockets[0].onclose();
    await Promise.resolve();
    signal.throwIfAborted();
  });
  page.dispatchEvent(Object.assign(new Event('pagehide'), {persisted:true}));
  assert.equal(viewer.data.trafficStatus, 'disconnected');
  page.dispatchEvent(new Event('pagehide'));
  await assert.rejects(loading, {name:'AbortError'});
  t.mock.timers.tick(5000);
  assert.equal(viewer.sockets.length, 1);
  assert.deepEqual(viewer.data, {});
});

test('disconnect hides actors, reconnect snaps, abort cancels the next retry', t => {
  t.mock.timers.enable({apis:['setTimeout']});
  const {clock, sockets, data, stop} = observe();
  const [first] = sockets;
  first.sendFrame();
  first.close();
  assert.deepEqual(data, {trafficStatus:'disconnected'});
  assert.equal(clock.sample(), undefined);
  t.mock.timers.tick(1000);
  assert.equal(sockets.length, 2);
  first.sendFrame({tick:130});
  assert.equal(clock.sample(), undefined);
  sockets[1].sendFrame({generation:1, tick:1, seconds:2});
  assert.equal(clock.sample().seconds, 2);
  sockets[1].close();
  stop();
  t.mock.timers.tick(5000);
  assert.equal(sockets.length, 2);
  assert.deepEqual(data, {});
});
