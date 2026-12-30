// Exercise Simulation.Systems.Render and SceneFrame.ReadLayout without a runtime.
import assert from 'node:assert/strict';
import test from 'node:test';
import {readFile} from 'node:fs/promises';
import {GLTFLoader} from '../viewer/vendor/gltf-loader.mjs';
import {linkedVisual} from '../viewer/linked-visual.mjs';
import * as T from '../viewer/vendor/three.module.mjs';
import {entityLinks, entityPose, renderPrefix, renderedLayout, scalarOutputs} from '../viewer/render-system.mjs';
import {renderedScene} from '../viewer/rendered.mjs';
import {addCatalogEntity} from '../viewer/catalog-view.mjs';
import {viewMaterials} from '../viewer/material-bindings.mjs';
import {airframeShadow} from '../viewer/worlds/city/airfield-shadow.mjs';
import {courseRenderFrame} from '../viewer/regatta-render-system.mjs';

const variables = [
  {name: 'speed', causality: 'output'},
  {name: 'gear', causality: 'output'},
  {name: 'chassisENU', causality: 'output', dimensions: [3]},
  {name: 'drive', causality: 'input'},
  {name: 'render.id', causality: 'local', dimensions: [2]},
  {name: 'render.pose', causality: 'local', dimensions: [2, 7]},
  {name: 'render.nLinks', causality: 'local', dimensions: [2]},
  {name: 'render.linkPose', causality: 'local', dimensions: [2, 4, 7]},
  {name: 'render.meshId', causality: 'parameter', type: 'Int64', dimensions: [2], start: ['3', '0']},
  {name: 'render.scale', causality: 'parameter', dimensions: [2], start: [2, 1]},
  {name: 'system.render.id', causality: 'local', dimensions: [1]},
  {name: 'system.render.pose', causality: 'local', dimensions: [1, 7]},
];

// One read of the layout's names: ids 7 and 9; entity 1 at (1, 2, 3) turned
// 90 degrees left about up, two active links; entity 2 at the origin, none.
function read(layout) {
  const values = new Float64Array(layout.names.length);
  const at = name => layout.names.indexOf(name);
  values[at('render.id[1]')] = 7;
  values[at('render.id[2]')] = 9;
  const s = Math.SQRT1_2;
  [1, 2, 3, s, 0, 0, s].forEach((value, j) => { values[at('render.pose[1,' + (j + 1) + ']')] = value; });
  values[at('render.pose[2,4]')] = 1;
  values[at('render.nLinks[1]')] = 2;
  [[5, 0, 0.4, 1, 0, 0, 0], [6, 0, 0.4, 1, 0, 0, 0], [99, 99, 99, 1, 0, 0, 0]].forEach((row, k) =>
    row.forEach((value, j) => { values[at('render.linkPose[1,' + (k + 1) + ',' + (j + 1) + ']')] = value; }));
  return values;
}

test('the layout finds the Render System by prefix, with no entity names', () => {
  const layout = renderedLayout(variables);
  assert.equal(layout.count, 2);
  assert.equal(layout.maxLinks, 4);
  assert.equal(layout.names.length, 2 + 2 * 7 + 2 + 2 * 4 * 7);
  assert.ok(layout.names.every(name => name.startsWith('render.')), 'reads only render.*');
  assert.deepEqual(layout.entities, [{meshId: 3, scale: 2}, {meshId: 0, scale: 1}]);
  // FMI 3 serialises arrays row-major: pose[1,7] comes before pose[2,1].
  assert.deepEqual(layout.names.slice(2, 10), ['render.pose[1,1]', 'render.pose[1,2]', 'render.pose[1,3]', 'render.pose[1,4]',
    'render.pose[1,5]', 'render.pose[1,6]', 'render.pose[1,7]', 'render.pose[2,1]']);
  // Another prefix is another Render System.
  assert.equal(renderedLayout(variables, 'system.render').count, 1);
});

test('poses, ids and only the active links come from one read', () => {
  const layout = renderedLayout(variables);
  const values = read(layout);
  assert.deepEqual(entityPose(layout, values, 0), {id: 7, r: [1, 2, 3], q: [Math.SQRT1_2, 0, 0, Math.SQRT1_2]});
  assert.deepEqual(entityPose(layout, values, 1).id, 9);
  assert.deepEqual(entityLinks(layout, values, 0).map(link => link.r), [[5, 0, 0.4], [6, 0, 0.4]], 'row 3 is masked');
  assert.deepEqual(entityLinks(layout, values, 1), []);
});

test('the external course uses the Render System when it publishes the resolved mesh rows', () => {
  const fields = new Map(Object.entries({
    'useFleetCourse': 1,
    'activeBuoys': 1,
    'render.id': [7, 8, 9],
    'render.meshId': [2, 3, 0],
    'render.pose': [21, 22, 0.3, 1, 0, 0, 0, 24, 25, 0.6, 1, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0],
  }));
  const race = {has: name => fields.has(name), get: name => fields.get(name)};
  assert.deepEqual(courseRenderFrame(race), {
    marks: [{id: 7, mesh: 2, r: [21, 22, 0.3], q: [1, 0, 0, 0]}],
    launch: {id: 8, mesh: 3, r: [24, 25, 0.6], q: [1, 0, 0, 0]},
  });
});

test('a world without links, meshes or scales still renders', () => {
  const layout = renderedLayout([{name: 'render.id', dimensions: [3]}, {name: 'render.pose', dimensions: [3, 7]}]);
  assert.equal(layout.names.length, 3 + 21);
  assert.equal(layout.maxLinks, 0);
  const values = new Float64Array(24);
  values[2] = 12;
  assert.equal(entityPose(layout, values, 2).id, 12);
  assert.deepEqual(entityLinks(layout, values, 0), []);
  assert.deepEqual(layout.entities[0], {meshId: 0, scale: 1});
});

test('a malformed Render System is refused by name', () => {
  assert.throws(() => renderedLayout([{name: 'chassisENU', dimensions: [3]}]), /no render\.pose/);
  const id = {name: 'render.id', dimensions: [2]};
  assert.throws(() => renderedLayout([{name: 'render.pose', dimensions: [2, 6]}]), /render\.pose must be \[n,7\]; it is \[2,6\]/);
  assert.throws(() => renderedLayout([{name: 'render.pose', dimensions: [2, 7]}]), /no render\.id/);
  assert.throws(() => renderedLayout([{name: 'render.pose', dimensions: [2, 7]}, {name: 'render.id', dimensions: [3]}]),
    /render\.id must be \[2\]; it is \[3\]/);
  assert.throws(() => renderedLayout([id, {name: 'render.pose', dimensions: [2, 7]}, {name: 'render.linkPose', dimensions: [2, 4, 7]}]),
    /needs render\.nLinks/);
  assert.throws(() => renderedLayout([id, {name: 'render.pose', dimensions: [2, 7]}, {name: 'render.nLinks', dimensions: [2]},
    {name: 'render.linkPose', dimensions: [2, 4, 6]}]), /render\.linkPose must be \[2,4,7\]; it is \[2,4,6\]/);
});

test('the scene places each body and its active links through frames.mjs', () => {
  const layout = renderedLayout(variables);
  const scene = new T.Scene();
  const drawn = renderedScene(scene, layout);
  drawn.update(read(layout));
  const [body, , , , , second] = scene.children;
  // ENU (1, 2, 3) is scene (1, 3, -2); a quarter turn left about up turns the
  // body's forward (scene +x) to north (scene -z).
  assert.deepEqual(body.position.toArray(), [1, 3, -2]);
  const forward = new T.Vector3(1, 0, 0).applyQuaternion(body.quaternion);
  assert.ok(forward.distanceTo(new T.Vector3(0, 0, -1)) < 1e-12, 'forward points north');
  const links = scene.children.slice(1, 5);
  assert.deepEqual(links.map(link => link.visible), [true, true, false, false]);
  assert.deepEqual(links[1].position.toArray(), [6, 0.4, -0]);
  assert.deepEqual(second.position.toArray(), [0, 0, -0]);
  drawn.remove();
  assert.equal(scene.children.length, 0);
});

test('the missing mesh has a forward marker and clips live discs to the declared link capacity', () => {
  const scene = new T.Scene();
  const layout = renderedLayout(variables);
  const drawn = renderedScene(scene, layout);
  const values = read(layout);
  const [body, ...links] = scene.children;
  const [box] = body.children, [nose] = box.children;
  const {width, height, depth} = box.geometry.parameters;
  assert.deepEqual([width, height, depth, box.position.y], [4, 1.6, 2, 1.2]);
  assert.equal(box.material.color.getHex(), 0x6f7f5a);
  assert.deepEqual(nose.position.toArray(), [2,.2,0]);
  assert.equal(nose.material.color.getHex(), 0x1b222b);
  const {radiusTop, radiusBottom, radialSegments} = links[0].children[0].geometry.parameters;
  assert.deepEqual([radiusTop, radiusBottom, radialSegments], [.4, .4, 20]);
  for (const [reported, active] of [[9,4], [1.5,2], [1.49,1], [-1,0]]) {
    values[layout.offsets.nLinks] = reported;
    drawn.update(values);
    assert.equal(links.slice(0, layout.maxLinks).filter(row => row.visible).length, active);
  }
  drawn.remove();
});

test('catalog RDD2 casts from the frame and sharp blades, never from the swept discs', async t => {
  const base = new URL('../../../modelica/packs/RumPakStd/Entities/Rdd2/', import.meta.url);
  const metadata = JSON.parse(await readFile(new URL('model.json', base), 'utf8'));
  const file = metadata.preview.scene;
  const bytes = await readFile(new URL('Resources/Visualization/' + file, base));
  const saved = new Map(['self','createImageBitmap'].map(key => [key,globalThis[key]]));
  t.after(() => {
    for (const [key,value] of saved) {
      if (value === undefined) delete globalThis[key];
      else globalThis[key] = value;
    }
  });
  globalThis.self = globalThis;
  globalThis.createImageBitmap = async () => ({width:1,height:1});
  const fetch = globalThis.fetch;
  t.mock.method(globalThis, 'fetch', (url,options) => String(url).endsWith(file + '.gz')
    ? new Response(bytes, {headers:{'content-encoding':'gzip'}}) : fetch(url,options));
  const scene = new T.Scene(), scope = new AbortController();
  t.after(() => scope.abort());
  const entity = {...metadata, kind:'Entities', id:'Entities.Rdd2.Plant', resources:[{name:file}]};
  const {body} = await addCatalogEntity(scene, entity, {}, {positionENU:[0,0,0]}, scope.signal);
  viewMaterials(T, scene, undefined, scope.signal).apply(scene, true);
  const frame = body.getObjectByName('RDD2_Airframe');
  assert.ok(frame.castShadow && frame.receiveShadow);
  for (const name of entity.visualization.links) {
    const sharp = body.getObjectByName(name + '_Sharp'), swept = body.getObjectByName(name + '_Swept');
    assert.ok(sharp.castShadow && sharp.receiveShadow);
    assert.ok(swept.material.transparent && !swept.castShadow);
  }
});

test('linked and replacement meshes keep material shadow roles across the airfield and scene passes', async t => {
  const scene = new T.Scene(), layout = renderedLayout(variables);
  const mesh = (userData, props = {}) => new T.Mesh(new T.BoxGeometry(), new T.MeshStandardMaterial({...props,userData}));
  const body = mesh({castsShadow:false}), gear = mesh({receivesShadow:false});
  const ghost = mesh({}, {transparent:true, opacity:.3, depthWrite:false});
  const glass = mesh({castsShadow:true,receivesShadow:false}, {transparent:true,opacity:.6});
  body.add(ghost,glass);
  const visual = {body, links:[gear]};
  const replacement = mesh({}, {alphaTest:.25}), wheel = mesh({castsShadow:false,receivesShadow:false});
  replacement.add(wheel);
  const loadMesh = async () => ({body:replacement, poseLinks:[wheel], update() {}});
  const drawn = renderedScene(scene, layout, {visuals:[() => visual], shadows:true, loadMesh});
  const roles = mesh => [mesh.castShadow,mesh.receiveShadow];
  assert.deepEqual(roles(body), [false,true]);
  assert.deepEqual(roles(gear), [true,false]);
  assert.deepEqual(roles(glass), [true,false]);
  assert.equal(ghost.castShadow, false);
  const scope = new AbortController();
  t.after(() => scope.abort());
  airframeShadow(scene, {}, visual, drawn.body(0), scope.signal);
  assert.deepEqual([body,gear,ghost,glass].map(m => m.layers.isEnabled(8)), [false,true,false,true]);
  drawn.update(read(layout));
  await Promise.resolve();
  assert.equal(drawn.body(0).children[0], replacement);
  assert.deepEqual(roles(replacement), [true,true]);
  assert.deepEqual(roles(wheel), [false,false]);
});

async function defenderAsset() {
  const base = new URL('../../../modelica/packs/RumPakStd/Entities/Defender110/', import.meta.url);
  const {visualization} = JSON.parse(await readFile(new URL('model.json', base), 'utf8'));
  const bytes = await readFile(new URL('Resources/Visualization/' + visualization.glb, base));
  const {scene: asset} = await new GLTFLoader().parseAsync(Uint8Array.from(bytes).buffer, '');
  return {asset, visualization};
}

test('the Defender GLB uses the chassis pose and independent wheel and gauge pivots', async () => {
  const {asset, visualization} = await defenderAsset();
  const create = linkedVisual(asset, visualization);
  const scene = new T.Scene();
  const linkCount = visualization.links.length;
  assert.equal(linkCount, 6);
  const layout = renderedLayout(variables.map(variable => variable.name === 'render.linkPose'
    ? {...variable, dimensions: [2, linkCount, 7]} : variable));
  const values = read(layout);
  values[layout.offsets.nLinks] = linkCount;
  for (let slot = 0; slot < linkCount; slot++) {
    values.set([slot, slot * 2, 1, 1, 0, 0, 0], layout.offsets.links + slot * 7);
  }
  const drawn = renderedScene(scene, layout, {visuals: [create]});
  drawn.update(values);
  scene.updateMatrixWorld();
  const chassis = drawn.body(0).getObjectByName('Chassis');
  assert.ok(chassis.getObjectByName('SteeringWheel'));
  const forward = new T.Vector3(0, 0, -1).transformDirection(chassis.matrixWorld);
  assert.ok(forward.distanceTo(new T.Vector3(0, 0, -1)) < 1e-12);
  for (const [slot, name] of visualization.links.entries()) {
    const part = scene.children[slot + 1].getObjectByName(name);
    const {r: [east, north, up]} = entityLinks(layout, values, 0)[slot];
    assert.deepEqual(part.getWorldPosition(new T.Vector3()).toArray(), [east, up, -north || 0]);
  }
});

test('a meshId the world computes is read each step; a parameter one comes from the index', async () => {
  const computed = [{name: 'world.render.pose', dimensions: [2, 7]}, {name: 'world.render.id', causality: 'local', dimensions: [2]},
    {name: 'world.render.meshId', causality: 'local', dimensions: [2]}];
  const layout = renderedLayout(computed, 'world.render');
  assert.deepEqual(layout.names.slice(-2), ['world.render.meshId[1]', 'world.render.meshId[2]']);
  assert.equal(layout.offsets.meshId, 2 + 14);
  const asked = [];
  const scene = new T.Scene();
  const drawn = renderedScene(scene, layout, {loadMesh: id => { asked.push(id); return Promise.reject(new Error('none')); }});
  const values = new Float64Array(layout.names.length);
  values[layout.offsets.pose + 3] = values[layout.offsets.pose + 7 + 3] = 1;
  // A computed meshId arrives as a Real; it is rounded, and asked for once it names a mesh.
  drawn.update(values);
  assert.deepEqual(asked, [], 'no mesh named at the first step');
  values[layout.offsets.meshId] = 3.9999999;
  drawn.update(values);
  drawn.update(values);
  assert.deepEqual(asked, [4], 'entity 1 asks once, at the step that names mesh 4; entity 2 (0) keeps its placeholder');
  assert.equal(renderedLayout(variables).offsets.meshId, -1, 'a parameter meshId is not read');
});

test('the root Render System stays primary alongside carried and nested entities',()=>{
  const carried = [{name:'carried.pose',dimensions:[6,7]}, {name:'carried.id',dimensions:[6]}];
  for (const fields of [[...carried,...variables],[...variables,...carried]]) {
    const layout = renderedLayout(fields,renderPrefix(fields));
    assert.equal(layout.prefix,'render');
    assert.equal(layout.count,2);
    assert.equal(layout.maxLinks,4);
    assert.equal(renderedLayout(fields,'carried').count,6);
  }
});

test('the one Render System is found by its shape, wherever the world puts it', () => {
  assert.equal(renderPrefix(variables.filter(variable => !variable.name.startsWith('system.'))), 'render');
  assert.equal(renderPrefix([{name: 'world.render.pose', dimensions: [3, 7]}, {name: 'world.render.id', dimensions: [3]},
    {name: 'plant.pose', dimensions: [7]}]), 'world.render');
  assert.throws(() => renderPrefix([{name: 'chassisENU', dimensions: [3]}]), /no Render System/);
  assert.throws(() => renderPrefix([{name: 'a.pose', dimensions: [1, 7]}, {name: 'a.id'}, {name: 'b.pose', dimensions: [1, 7]}, {name: 'b.id'}]),
    /more than one Render System: a, b/);
});

test('the readout lists top-level scalar outputs only', () => {
  assert.deepEqual(scalarOutputs(variables), ['speed', 'gear']);
});

test('Defender lights follow the lighting switch, brake and engaged gear', async () => {
  const {lampState}=await import('../viewer/vehicle-lights.mjs');
  assert.deepEqual(lampState('auto', false, 0, 1),
    {beam: 0, position: false, daytime: true, stop: false, reverse: false});
  assert.deepEqual(lampState('auto', true, 0, 1),
    {beam: 1, position: true, daytime: false, stop: false, reverse: false});
  assert.deepEqual(lampState('off', true, 1, -1),
    {beam: 0, position: false, daytime: false, stop: true, reverse: true});
  assert.equal(lampState('high', true, .001, 1).stop, false);
  assert.equal(lampState('high', true, 0, 1).beam, 2);
  assert.equal(lampState('position', true, 0, 1).beam, 0);
  assert.equal(lampState('auto', .065).daytime, true);
  assert.equal(lampState('auto', .064).beam, 1);
  assert.equal(lampState('off', -1, .024).stop, false);
  assert.equal(lampState('off', -1, .025).stop, true);
});

test('the drive panel binds two beam pivots and private lenses to the Defender asset', async () => {
  const {vehicleLamps,lampState} = await import('../viewer/vehicle-lights.mjs');
  const {asset} = await defenderAsset();
  const root = new T.Group();
  root.rotation.y = Math.PI / 2;
  root.add(asset);
  const lens = name => root.getObjectsByProperty('isMesh', true).find(mesh => mesh.material.name === name).material;
  const shared = lens('Headlights');
  const scope = new AbortController();
  const apply = vehicleLamps(root, scope.signal);
  assert.notEqual(lens('Headlights'), shared);
  const beams = root.getObjectsByProperty('isSpotLight', true);
  assert.equal(beams.length, 2);
  apply(lampState('auto', .5, 0, 1));
  assert.equal(lens('DaytimeRunningLights').emissiveIntensity, 1.8);
  assert.ok(beams.every(beam => !beam.visible));
  apply(lampState('auto', 0, .025, -1));
  assert.equal(lens('Headlights').emissiveIntensity, 3);
  assert.equal(lens('BrakeLights').emissiveIntensity, 3.3);
  assert.equal(lens('ReverseLights').emissiveIntensity, 2.4);
  assert.ok(beams.every(beam => beam.visible && beam.intensity === 340 && beam.distance === 48));
  apply(lampState('high', .8, 0, 1));
  for (const beam of beams) {
    assert.equal(beam.intensity, 650);
    assert.equal(beam.distance, 85);
    assert.match(beam.parent.name, /^(Left|Right)HeadlampOrigin$/);
    assert.deepEqual(beam.target.position.toArray(), [0, -.7, -32]);
  }
  scope.abort();
  assert.equal(lens('Headlights'), shared);
  assert.equal(root.getObjectsByProperty('isSpotLight', true).length, 0);
});
