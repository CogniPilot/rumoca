import assert from 'node:assert/strict';
import test from 'node:test';
import {createHash} from 'node:crypto';
import {gzipSync} from 'node:zlib';
import {modelBytes} from '../viewer/library-model.mjs';
import {districtContacts, districtShore, readPacked, recipeReader, unpackContacts, unpackShore} from '../viewer/district-data.mjs';
import {addCatalogWorld, catalogPlacement, loadDistrictActivity} from '../viewer/catalog-view.mjs';
import {Group} from '../viewer/frames.mjs';
import {districtObstacles} from '../viewer/worlds/city/districts.mjs';

const tile = {minX:-100, maxX:100, minZ:-100, maxZ:100};
const boxes = [[18, 5, 3272.625, .25, .25, 2, 0], [2, 1, 3273, 1, 2, 1.5, -0.625]];
const packed = Buffer.alloc(56);
boxes.flat().forEach((x,i) => packed.writeFloatLE(x, i*4));
const data = bytes => 'data:application/octet-stream;base64,' + bytes.toString('base64');

test('shoreline payload preserves each east/north pair independently of visual tiles', async () => {
  const waterTriangles = [[[-3.25, 14], [366, 50], [0, 11]]];
  const raw = Buffer.alloc(24);
  waterTriangles.flat(2).forEach((value, i) => raw.writeFloatLE(value, i * 4));
  const shore = data(gzipSync(raw));
  const hashes = {[shore]:createHash('sha256').update(raw).digest('hex')};
  const inline = await districtShore({waterTriangles});
  assert.deepEqual(inline, new Float64Array(waterTriangles.flat(2)));
  assert.deepEqual(await districtShore({shore, hashes}), inline);
  assert.equal(await districtShore({}), undefined);
  await assert.rejects(districtShore({shore, waterTriangles}), /one shoreline/);
  await assert.rejects(districtShore({shore, hashes:{[shore]:'wrong'}}), /mismatch/);
  await assert.rejects(districtShore({waterTriangles:[[[1, 2]]]}), /triangle/);
  assert.throws(() => unpackShore(raw.subarray(1)), /length/);
  raw.writeFloatLE(NaN);
  assert.throws(() => unpackShore(raw), /Invalid/);
});

test('compressed and decoded inputs supply the original contact and recipe bytes', async () => {
  for (const body of [packed, gzipSync(packed)]) {
    assert.deepEqual([...await readPacked(data(body))], [...packed]);
    const map = {contacts:data(body), tiles:[{...tile, boxCount:1}, {...tile}, {...tile, boxCount:1}]};
    const contacts = await districtContacts(map, undefined, new AbortController().signal);
    assert.deepEqual([...contacts], boxes.flat());
    structuredClone(contacts, {transfer:[contacts.buffer]});
    const hits = districtObstacles(map, 0, 0, 2);
    assert.deepEqual(hits.map(row => Array.from(row)), [boxes[1], boxes[0]]);
  }
});

test('inline obstacle tiles keep their original order in the physics buffer', async () => {
  const map = {tiles:[{...tile, obstacles:boxes}]};
  assert.deepEqual([...await districtContacts(map)], boxes.flat());
  assert.deepEqual(districtObstacles(map, 0, 0, 1), [boxes[1]]);
});

test('incomplete, mixed and invalid collision records fail before the player starts', async () => {
  assert.throws(() => unpackContacts([{boxCount:1}], packed), /length/);
  assert.throws(() => unpackContacts([{boxCount:-2}], packed), /tile/);
  assert.throws(() => unpackContacts([{boxCount:2, obstacles:boxes}], packed), /tile/);
  const broken = Buffer.from(packed);
  broken.writeFloatLE(NaN, 20);
  assert.throws(() => unpackContacts([{boxCount:2}], broken), /contact/);
  await assert.rejects(districtContacts({tiles:[{boxCount:1}]}), /Missing/);
});

test('pins decoded content across encodings and rejects a mismatched world', async () => {
  const digest = createHash('sha256').update(packed).digest('hex');
  const url = data(gzipSync(packed));
  assert.deepEqual([...await readPacked(url, undefined, digest)], [...packed]);
  assert.deepEqual([...await readPacked(data(packed), undefined, digest)], [...packed]);
  await assert.rejects(readPacked(url, undefined, '0'.repeat(64)), /Terrain data mismatch/);
  await assert.rejects(districtContacts({contacts:url, tiles:[], hashes:{}}), /Missing terrain digest/);
});

test('a shared launch rejects a different survey before opening any scenery', async t => {
  const world = {id:'Worlds.Sample.World', kind:'Worlds', spawnPoints:[{id:'start'}],
    preview:{terrainId:'a'.repeat(64)}};
  const requests = [];
  t.mock.method(globalThis, 'fetch', async url => {
    requests.push(url.pathname);
    return Response.json([world]);
  });
  const query = new URLSearchParams({placement:world.id, terrainId:'b'.repeat(64)});
  await assert.rejects(catalogPlacement(null, query, new AbortController().signal), /different terrain snapshot/);
  await assert.rejects(addCatalogWorld(new Group(), world, world.spawnPoints[0]), /Missing tile index/);
  assert.equal(requests.length, 1);
  assert.match(requests[0], /library\/catalog\.json$/);
});

test('the survey index pins the ordered static layers independently of the primary model', async t => {
  const layers = ['trees.glb', 'river.glb'];
  const world = {id:'Worlds.Sample.World', key:'Sample', resources:[{name:'Sample.glb'}],
    preview:{tiles:'tiles.json',layers}};
  const mesh = name => Buffer.from(JSON.stringify({asset:{version:'2.0'}, scenes:[{name}], scene:0}));
  const sha = bytes => createHash('sha256').update(bytes).digest('hex');
  const hashes = Object.fromEntries(layers.map(file => [file, sha(mesh(file))]));
  const requests = [];
  let index;
  t.mock.method(globalThis, 'fetch', async url => {
    const file = url.pathname.split('/').at(-1);
    requests.push(file);
    return new Response(file === 'tiles.json' ? index : gzipSync(mesh(file.replace(/\.gz$/, ''))));
  });
  function open(metadata) {
    requests.length = 0;
    index = Buffer.from(JSON.stringify({tiles:[tile], ...metadata}));
    world.preview.terrainId = sha(index);
    return addCatalogWorld(new Group(), world, {positionENU:[500,500,10]}, new AbortController().signal);
  }

  for (const wrong of [layers.toReversed(), layers.slice(1), [...layers,'roads.glb']]) {
    await assert.rejects(open({layers:wrong,hashes}), /terrain layers/);
    assert.deepEqual(requests, ['tiles.json']);
  }
  for (const path of ['../trees.glb', 'nested/trees.glb', '/trees.glb', 'https://example.org/trees.glb', '..']) {
    world.preview.layers = [path];
    await assert.rejects(open({layers:[path], hashes:{[path]:hashes['trees.glb']}}), /Invalid district resource/);
    assert.deepEqual(requests, ['tiles.json']);
  }
  world.preview.layers = layers;
  for (const incomplete of [undefined, {'trees.glb':hashes['trees.glb']}]) {
    await assert.rejects(open({layers,hashes:incomplete}), /Missing terrain digest/);
    assert.deepEqual(requests, ['tiles.json']);
  }
  await assert.rejects(open({layers,hashes:{...hashes,'river.glb':sha(mesh('old'))}}), /mismatch.*river\.glb/);
  const {scenery} = await open({layers,hashes});
  assert.deepEqual(requests, ['tiles.json','Sample.glb.gz','trees.glb.gz','river.glb.gz']);
  assert.equal(scenery.children.length, 3);
  await open({hashes:{}});
});

test('verified street routes determine which pedestrian and car meshes are required', async t => {
  const actors = ['Person.glb', 'vehicle.glb'];
  const activity = 'activity.json.gz';
  const root = new URL('https://example.org/library/models/Survey/');
  const sha = bytes => createHash('sha256').update(bytes).digest('hex');
  const mesh = file => JSON.stringify({asset:{version:'2.0'}, scenes:[{name:file.split('.')[0]}], scene:0});
  const hashes = Object.fromEntries(actors.map(file => [file,sha(mesh(file))]));
  let routes;
  const requests = [];
  t.mock.method(globalThis, 'fetch', async url => {
    const file = url.pathname.split('/').at(-1);
    requests.push(file);
    return new Response(file === 'legacy.json' ? routes : gzipSync(file === activity ? routes : mesh(file.replace(/\.gz$/, ''))));
  });
  function open(walk, overrides={}) {
    requests.length = 0;
    routes = JSON.stringify({routes:walk.map(walk => ({walk}))});
    hashes[activity] = sha(routes);
    const map = {activity,actors,hashes,...overrides};
    return loadDistrictActivity({root,map}, 'legacy.json', new AbortController().signal);
  }
  await assert.rejects(open([], {activity:undefined}), /Missing.*activity/);
  assert.deepEqual(requests, []);
  await assert.rejects(open([true,false], {hashes:undefined}), /Missing terrain digest/);
  await assert.rejects(open([true,false], {hashes:{...hashes,[activity]:sha('old')}}), /mismatch.*activity/);
  for (const invalid of [null,actors.toReversed(),actors.slice(1),[...actors,'other.glb']]) {
    await assert.rejects(open([true,false], {actors:invalid}), /terrain actors/);
    assert.deepEqual(requests, [activity]);
  }
  for (const file of actors) {
    for (const value of [undefined, hashes[file].toUpperCase()]) {
      await assert.rejects(open([true,false], {hashes:{...hashes,[file]:value}}), /Missing terrain digest/);
      assert.deepEqual(requests, [activity]);
    }
    await assert.rejects(open([true,false], {hashes:{...hashes,[file]:sha('old')}}), /mismatch.*glb/);
  }
  const {person,car} = await open([false,true,true]);
  assert.equal(person.name,'Person');
  assert.equal(car.name,'vehicle');
  assert.deepEqual(requests,[activity,'Person.glb.gz','vehicle.glb.gz']);
  await open([false], {actors:['vehicle.glb']});
  assert.deepEqual(requests,[activity,'vehicle.glb.gz']);
  await open([true], {activity:undefined,actors:undefined,hashes:undefined});
  assert.deepEqual(requests,['legacy.json','Person.glb.gz']);
});

test('near and far share verified inputs, with bounded retention on revisits', async t => {
  const fetches = [];
  const id = text => createHash('sha256').update(text).digest('hex');
  t.mock.method(globalThis,'fetch',async url => {
    fetches.push(url);
    return new Response(url);
  });
  const read = recipeReader(2);
  const controller = new AbortController();
  const request = key => read(key, controller.signal, id(key));
  const first = await request('a');
  await request('b');
  assert.equal(await request('a'), first);
  await request('c');
  assert.equal(await request('a'), first);
  await request('b');
  assert.deepEqual(fetches, ['a','b','c','b']);
  await assert.rejects(read('a', controller.signal, id('d')), /mismatch/);
  assert.deepEqual([...await request('d')], [...Buffer.from('d')]);
  controller.abort();
  await assert.rejects(request('d'), {name:'AbortError'});
});

test('streamed scenery verifies the decoded mesh before rendering it', async () => {
  const bytes = Buffer.from('mesh');
  const digest = createHash('sha256').update(bytes).digest('hex');
  assert.deepEqual(Buffer.from(await modelBytes(data(bytes), {digest})), bytes);
  await assert.rejects(modelBytes(data(Buffer.from('stale')), {digest}), /mismatch/);
});
