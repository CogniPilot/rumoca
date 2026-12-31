import assert from 'node:assert/strict';
import {createRequire} from 'node:module';
import {requireWebGL2} from './webgl-probe.mjs';

// Chooses City on the setup page, starts it, and drives the Defender with the
// keyboard. The drive is judged on the model's outputs as the page reports
// them, not on pixels. The City page must load nothing of Ocean's.
const [trial] = process.argv.slice(2);
if (!trial) throw new Error('Usage: PLAYWRIGHT_MODULE=... node packages/lab/check-city.mjs SIM_URL');
const {chromium} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright');
const browser = await chromium.launch({
  executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE,
  // The page draws with WebGL; a headless browser may need to be told how.
  args: (process.env.PLAYWRIGHT_CHROMIUM_ARGS ?? '').split(' ').filter(Boolean),
});
try {
  await requireWebGL2(browser);
} catch (error) {
  await browser.close();
  throw error;
}
try {
  const context = await browser.newContext({ignoreHTTPSErrors: true, viewport: {width: 960, height: 600}});
  const page = await context.newPage();
  const origin = new URL(trial).origin;
  const failures = [], sources = new Map();
  let record = false;
  page.on('response', response => {
    const url = new URL(response.url());
    // Textures unpacked from the scene file are read back as blobs; they are not requests to the server.
    if (url.origin !== origin || url.protocol === 'blob:') return;
    if (response.status() >= 400 && !(response.status() === 404 && url.pathname.endsWith('/sim/coastal-drive/pack.json'))) failures.push(response.status() + ' ' + url.pathname);
    if (record) sources.set(url.pathname, response.headers()['x-sim-source'] ?? null);
  });
  page.on('requestfailed', request => failures.push('failed ' + request.url()));
  page.on('pageerror', error => failures.push('page error ' + error.message));

  // The setup page offers City with its one system, and starts it on City's page. Below that system
  // it lists every other entity of the library's catalog, each as a preview, and a world without one.
  await page.goto(new URL('./ocean.html', trial).href);
  await page.waitForSelector('#vehiclePicker[open]');
  await page.waitForFunction(() => !document.getElementById('scenario-download').disabled, null, {timeout: 60000});
  // The setup page is left for another page: a module it was still loading
  // would be cut off and counted as a failed request.
  await page.waitForLoadState('networkidle');
  assert.equal(await page.locator('#worldType option[value="city"]').textContent(), 'City');
  const catalog = await page.evaluate(async () => (await fetch('../library/catalog.json')).json());
  const previews = catalog.filter(entry => entry.kind === 'Entities' && entry.key && entry.key !== 'Defender110')
    .map(({key, name}) => [key === 'Actor' ? 'actor' : key, name + ' (preview)', false]);
  assert.ok(previews.length > 0, 'the library publishes other entities');
  await page.selectOption('#worldType', 'city');
  await page.waitForFunction(() => document.getElementById('vehicleType').value === 'defender');
  assert.deepEqual(await page.$$eval('#vehicleType option', options => options.map(option => [option.value, option.textContent, option.disabled])),
    [['defender', 'Defender 110', false], ...previews, ['none', 'None (preview)', false]]);
  assert.equal(await page.$eval('#pickFleet', button => button.disabled), false, 'City offers multiplayer');
  record = true;
  await Promise.all([page.waitForURL(url => url.pathname.endsWith('/sim/city.html')), page.click('#launchFleet')]);
  assert.equal(new URL(page.url()).searchParams.get('system'), 'defender');

  const state = () => page.$eval('#readout', readout => ({...readout.dataset}));
  const until = (test, what, given = null) => page.waitForFunction(test, given, {timeout: 120000, polling: 250})
    .catch(async () => { throw new Error(what + ' did not happen; state ' + JSON.stringify(await state())); });
  await until(() => document.getElementById('startupScreen').hidden, 'the City page starting');
  assert.equal(await page.locator('#crtOverlay').isVisible(), false, 'a fresh City uses the clean view');
  const start = await state();
  assert.ok(['Red', 'Amber', 'Green'].includes(start.northSouth) && ['Red', 'Amber', 'Green'].includes(start.eastWest), 'both signals show an aspect');

  // Accelerate, steer right, brake to a stop, then reverse.
  await page.keyboard.down('KeyW');
  // It reaches 4 m/s after about 2 m, a little more or less with the engine's speed at the key press: wait for both.
  await until(from => {
    const {speed, east, north} = document.getElementById('readout').dataset;
    return Number(speed) > 4 && Math.hypot(east - from.east, north - from.north) > 2;
  }, 'accelerating past 4 m/s and travelling 2 m', start);
  const moving = await state();
  await page.keyboard.down('KeyD');
  // The readout's yaw is the Rendered pose's, counterclockwise from east, so steering right lowers it.
  await page.waitForFunction(yaw => Number(document.getElementById('readout').dataset.yaw) < yaw - 0.3, Number(moving.yaw), {timeout: 120000, polling: 250});
  await page.keyboard.up('KeyD');
  await page.keyboard.up('KeyW');
  const turned = await state();
  assert.ok(moving.yaw - turned.yaw > 0.3, 'steering right turns the vehicle clockwise');
  await page.keyboard.down('KeyS');
  await until(() => Math.abs(Number(document.getElementById('readout').dataset.speed)) < 0.05, 'braking to a stop');
  await page.keyboard.up('KeyS');
  await page.keyboard.press('KeyR');
  await page.keyboard.down('KeyW');
  await until(() => Number(document.getElementById('readout').dataset.speed) < -1, 'reversing');
  await page.keyboard.up('KeyW');
  assert.equal((await state()).gear, '-1');

  // Nothing of Ocean's was loaded: every file came from this package, the runtime or the library.
  assert.deepEqual(failures, [], 'every request of the City page succeeds');
  const bySource = {};
  for (const [path, source] of sources) (bySource[source] ??= []).push(path);
  assert.deepEqual(Object.keys(bySource).sort(), ['library', 'runtime', 'sim'], 'unlabelled or foreign files: ' + JSON.stringify(Object.fromEntries(Object.entries(bySource).filter(([source]) => !['library', 'runtime', 'sim'].includes(source)))));
  const maneuverEffects = new Set(['tire-skid.opus', 'suspension-impact.opus']
    .map(name => '/library/models/Entities.Defender110.Plant/audio/' + name));
  // The radio reads its track list at the start: its controls stay disabled until the list is there.
  // No music is loaded until someone plays it.
  assert.deepEqual(bySource.library.filter(path => !maneuverEffects.has(path)).sort(), [
    '/library/audio/index.json',
    '/library/models/Entities.Defender110.Plant/audio/engine-loop.opus',
    '/library/models/Entities.Defender110.Plant/audio/engine-start.opus',
    '/library/models/Entities.Defender110.Plant/audio/tire-roll.opus',
    '/library/models/Entities.Defender110.Plant/defender-110.glb.gz',
    '/library/models/Entities.Defender110.Plant/model.json',
    '/library/models/Worlds.City.World/City.glb.gz',
    '/library/models/Worlds.City.World/manifest.json',
    '/library/models/Worlds.City.World/model.json',
  ]);
  console.log('City passed: chosen on the setup page and driven (accelerate, turn, stop, reverse) on its own page; ' + sources.size
    + ' files, ' + Object.entries(bySource).map(([source, paths]) => paths.length + ' from ' + source).join(', ') + ', none from Ocean Web.');
} finally {
  await browser.close();
}
