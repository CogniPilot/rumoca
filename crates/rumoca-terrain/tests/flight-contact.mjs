// Run against an installed Lab site with bay, airport, lake and pedestrian bridge starts.
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {gunzipSync} from 'node:zlib';
import {districtShore, unpackShore} from '../../../packages/lab/viewer/district-data.mjs';

const [site] = process.argv.slice(2);
if (!site) throw Error('Usage: node flight-contact.mjs <staged-web-root>');
const sessions = resolve(site, 'sim/sessions');
const read = path => JSON.parse(readFileSync(path));
const {version, placements} = read(resolve(sessions, 'index.json'));
const catalog = read(resolve(site, 'library/catalog.json'));
const runtime = resolve(sessions, version);
const {default:init, Player} = await import(pathToFileURL(resolve(runtime, 'rumoca_lab.js')));
await init({module_or_path:readFileSync(resolve(runtime, 'rumoca_lab_bg.wasm'))});

function openPlayer(entry) {
  const setup = [entry.entity, entry.preset, entry.links.length];
  return entry.browser
    ? Player.prepared(gunzipSync(readFileSync(resolve(sessions, entry.browser.sha256 + '.programs'))),
        Buffer.from(entry.sha256, 'hex'), ...setup, () => {})
    : new Player(readFileSync(resolve(sessions, entry.sha256 + '.rumsim')), ...setup);
}

function checkDrone(district, spawn, elevation) {
  const entry = placements.find(e => e.entity === 'Rdd2' && e.spawn === spawn
    && e.world === 'RumPakCities.Worlds.' + district + '.World');
  assert.ok(entry, 'Missing drone placement ' + spawn);
  const player = openPlayer(entry);
  try {
    const up = player.frame(0)[2];
    const index = player.instrument_names().indexOf('height');
    assert.ok(index >= 0);
    const height = player.instruments()[index];
    // The first reading must use the upper surface before streamed props arrive.
    assert.ok(Math.abs(up - height - elevation) < .03, spawn + ' elevation ' + (up - height));
    if (spawn === 'lake') checkWaterImpact(player, index);
    console.log(spawn, 'RDD2 clearance passed');
  } finally {
    player.free();
  }
}

function checkWaterImpact(player, height) {
  const impact = player.instrument_names().indexOf('impactTime');
  assert.ok(impact >= 0);
  assert.equal(player.instruments()[impact], -1);
  player.key('ShiftLeft', true);
  player.key('KeyC', true);
  player.frame(.02);
  player.key('KeyC', false);
  player.key('ShiftLeft', false);
  // Take shorter steps near the water so frame sampling cannot hide immersion.
  for (let i = 0; i < 200 && player.instruments()[impact] < 0; ++i) {
    player.frame(player.instruments()[height] > 2 ? .05 : .002);
  }
  assert.ok(player.instruments()[impact] > 0, 'Missing water contact');
  const clearance = player.instruments()[height];
  assert.ok(clearance > .17 && clearance < .31, 'Skids missed water at ' + clearance);
  player.key('Home', true);
  player.frame(0);
  assert.equal(player.instruments()[impact], -1);
}

async function check(spawn, wet, flood = false) {
  const entry = placements.find(e => e.entity === 'F16' && e.spawn === spawn && e.fidelity?.id === 'medium');
  assert.ok(entry, 'Missing placement ' + spawn);
  const world = catalog.find(w => w.id === entry.world || 'RumPakStd.' + w.id === entry.world);
  const root = resolve(site, 'library/models', world.id);
  const map = read(resolve(root, world.preview.tiles));
  const shore = map.shore ? unpackShore(gunzipSync(readFileSync(resolve(root, map.shore))))
    : await districtShore(map);
  assert.ok(shore?.length, 'Missing water geometry');
  const player = openPlayer(entry);
  try {
    // Put only the test runway under water to exercise the real wheel-load event.
    const [x, y] = entry.positionEnu;
    player.mount_water(flood ? new Float64Array([x-50,y-50, x+50,y-50, x,y+50]) : shore);
    player.frame(0);
    const ditch = player.instrument_names().indexOf('ditchTime');
    assert.ok(ditch >= 0);
    assert.equal(player.instruments()[ditch], -1);
    player.frame(.02);
    const commands = new Map(player.submitted_inputs());
    for (let i = 1; i <= 4; ++i) assert.equal(commands.get('overWater[' + i + ']'), +wet);
    assert.equal(player.instruments()[ditch] >= 0, flood);
    player.key('Home', true);
    player.frame(0);
    assert.equal(player.instruments()[ditch], -1);
    console.log(spawn, flood ? 'wheel impact and reset' : 'mapped body and gear contacts', 'passed');
  } finally {
    player.free();
  }
}

await check('bay', true);
await check('runway10', false);
await check('runway10', true, true);
checkDrone('TapawingoSurvey', 'bridge', 168.42);
checkDrone('TapawingoSurvey', 'park', 161.18);
checkDrone('BearLakeSurvey', 'lake', 2889.598);
