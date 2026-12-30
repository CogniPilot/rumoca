import assert from 'node:assert/strict';
import {test} from 'node:test';
import * as T from '../viewer/vendor/three.module.mjs';
import {remoteDetail} from '../viewer/match-detail.mjs';
import {deckLights} from '../viewer/worlds/city/flight-lights.mjs';

import {readFile} from 'node:fs/promises';
import {join} from 'node:path';
import {pathToFileURL} from 'node:url';
import {buildScene} from '../build-weather-runtime.mjs';
import {groundGrid} from '../viewer/ground-grid.mjs';

const folder=buildScene();
const runtime=await import(pathToFileURL(join(folder,'rumoca_scene.js')));
await runtime.default({module_or_path:await readFile(join(folder,'rumoca_scene_bg.wasm'))});

test('reference ground batches preserve ENU coordinates in the Y-up scene', () => {
  const grid = groundGrid(runtime, undefined, T.MeshBasicMaterial);
  const scene = new T.Scene();
  scene.add(grid);
  assert.equal(grid.children.length, 3);
  const [floor, axes, lines] = grid.children.map(mesh => mesh.geometry);
  assert.equal(floor.index.count, 6);
  assert.equal(axes.index.count, 12);
  assert.equal(lines.index.count, 512 * 12);
  const north = grid.localToWorld(new T.Vector3().fromBufferAttribute(axes.attributes.position, 6));
  assert.ok(Math.abs(north.z + 256) < 1e-5 && Math.abs(north.y + 0.002) < 1e-5);
  grid.dispose();
  assert.equal(scene.children.length, 0);
});

test('Helmet contacts and external nameplates follow the same camera and observer', t => {
  const markers=new runtime.FlightMarkers();
  t.after(()=>markers.free());
  const matrix=new T.Matrix4().elements;
  const observer=[1,1,0,1,1,100,false];
  const position=Float64Array.of(.5,0,.25);
  assert.equal(markers.begin(matrix,800,600,observer,true,true),true);
  for(const [seat,health,distance] of [[0,100,700],[1,100,0],[2,0,100],[3,100,undefined]]) {
    assert.equal(markers.track(seat,2,health,distance,position),undefined);
  }
  assert.deepEqual([...markers.contactRows()],[.5,.25,1,700,3]);
  assert.equal(markers.begin(matrix,800,600,observer,false,true),false);
  assert.deepEqual([...markers.track(0,2,100,700,position)],[600,166]);
  assert.equal(markers.contactRows().length,0);
});

test('Cockpit lights have stable counts before instrument power and leave with the scene', () => {
  const scene = new T.Scene();
  const session = new AbortController();
  const {lamp,flood} = deckLights(scene,session.signal);
  assert.deepEqual(scene.children,[lamp,lamp.target,flood]);
  assert.ok(lamp.visible && flood.visible);
  assert.equal(lamp.intensity + flood.intensity,0);
  session.abort();
  assert.equal(scene.children.length,0);
});

test('Remote aircraft keep their silhouette and lights, zoom restores detail without restoring damage', () => {
  const camera = new T.PerspectiveCamera(90,1);
  const remote = new T.Group();
  const geometry = new T.BoxGeometry();
  const metal = new T.MeshStandardMaterial();
  const lamp = new T.MeshStandardMaterial({emissive:0xff0033});
  function part(size, material=metal) {
    const mesh = new T.Mesh(geometry,material);
    mesh.scale.setScalar(size);
    remote.add(mesh);
    return mesh;
  }
  const hull=part(10), bolt=part(.2), snapped=part(.3), beacon=part(.1,lamp);
  const mounted=part(.15);
  snapped.visible=false;
  remote.position.z=-1000;
  const detail=remoteDetail([remote],runtime);
  mounted.add(new T.Object3D());
  const reset=detail(camera,1000);
  assert.ok(!bolt.visible && !snapped.visible);
  assert.ok(hull.visible && beacon.visible && mounted.visible);
  reset();
  assert.ok(bolt.visible && !snapped.visible);
  camera.zoom=10;
  camera.updateProjectionMatrix();
  const resetZoom=detail(camera,1000);
  assert.ok(bolt.visible && !snapped.visible);
  resetZoom();
  assert.ok(bolt.visible && !snapped.visible);
  remote.position.z=-1e5;
  const resetFar=detail(camera,1000);
  assert.ok(hull.visible && !bolt.visible);
  resetFar();
  geometry.dispose();
  metal.dispose();
  lamp.dispose();
});

test('Canvas chart waits for decoded pixels and keeps loaded coverage while zooming', async t => {
  const {worldChart} = await import('../viewer/chart-imagery.mjs');
  const session = new AbortController();
  const requested=[], pending=new Map(), closed=[], painted=[];
  const originals=new Map(['fetch','createImageBitmap','Image'].map(k=>[k,globalThis[k]]));
  t.after(()=>{
    for(const [k,v] of originals) {
      if(v===undefined) delete globalThis[k];
      else globalThis[k]=v;
    }
  });
  globalThis.Image=class {addEventListener(){}};
  globalThis.fetch=async url=>{
    const key=url.pathname.split('/').pop();
    requested.push(key);
    return {ok:true,blob:async()=>key};
  };
  globalThis.createImageBitmap=name=>new Promise(resolve=>{
    pending.set(name,()=>resolve({name,close:()=>closed.push(name)}));
  });
  const tick=()=>new Promise(resolve=>setImmediate(resolve));
  const world={id:'Worlds.PurdueAirport.World',model:'RumPakStd.Worlds.PurdueAirport.World'};
  let redraw=0;
  const chart=worldChart(world,session.signal,()=>redraw++);
  function draw(range) {
    chart.draw([0,0],range,range,0,x=>x,image=>painted.push(image.name));
    return painted.splice(0);
  }
  assert.deepEqual(draw(18000),[]);
  await tick();
  pending.get('lafayette.jpg')();
  await tick();
  assert.deepEqual(draw(5000),['lafayette.jpg']);
  pending.get('chart.jpg')();
  await tick();
  assert.deepEqual(draw(5000),['chart.jpg']);
  assert.deepEqual(draw(18000),['lafayette.jpg','chart.jpg']);
  draw(95000);
  await tick();
  session.abort();
  pending.get('midwest.png')();
  await tick();
  assert.deepEqual(requested,['lafayette.jpg','chart.jpg','midwest.png']);
  assert.deepEqual(closed,requested);
  assert.equal(redraw,2);
});
