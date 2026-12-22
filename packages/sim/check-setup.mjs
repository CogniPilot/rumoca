import assert from 'node:assert/strict';
import {mkdtemp, readFile, rm, writeFile} from 'node:fs/promises';
import {createRequire} from 'node:module';
import {tmpdir} from 'node:os';
import {join} from 'node:path';

// The setup page in headless Chromium: the worlds and systems it offers, and
// saving, loading and refusing scenario files.
const [trial] = process.argv.slice(2);
if (!trial) throw new Error('Usage: PLAYWRIGHT_MODULE=... node packages/sim/check-setup.mjs SIM_URL');
const {chromium} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright');
const browser = await chromium.launch({executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE});
const work = await mkdtemp(join(tmpdir(), 'rumoca-sim-setup-'));
try {
  const context = await browser.newContext({ignoreHTTPSErrors: true, viewport: {width: 1440, height: 900}, acceptDownloads: true});
  const page = await context.newPage();
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(new URL('ocean.html?menu=1', trial).href);
  await page.waitForSelector('#vehiclePicker[open]');
  await page.waitForFunction(() => !document.getElementById('scenario-download').disabled, null, {timeout: 60000});
  const state = () => page.evaluate(() => ({
    worlds: [...document.getElementById('worldType').options].map(option => [option.value, option.textContent, option.disabled, option.hidden]),
    world: document.getElementById('worldType').value,
    systems: [...document.getElementById('vehicleType').options].map(option => [option.value, option.disabled]),
    system: document.getElementById('vehicleType').value,
  }));
  const status = pattern => page.waitForFunction(source => new RegExp(source).test(document.getElementById('scenario-status').textContent), pattern.source);
  // The scenario tools sit under Advanced, which the page closes when the mode or world changes.
  const advanced = () => page.evaluate(() => { document.getElementById('entryOptions').open = true; });
  const save = async () => {
    await advanced();
    const [download] = await Promise.all([page.waitForEvent('download'), page.click('#scenario-download')]);
    assert.equal(download.suggestedFilename(), 'RumocaSimScenario.mo');
    return readFile(await download.path(), 'utf8');
  };
  const load = async (name, text) => {
    await advanced();
    await writeFile(join(work, name), text);
    await page.setInputFiles('#scenario-file', join(work, name));
  };

  // Empty World and the published pack's worlds are available.
  const first = await state();
  for (const [id, name] of [['ocean', 'Open Ocean'], ['basin', 'IIHR Wave Basin'], ['city', 'City'], ['empty', 'Empty World']]) {
    assert.ok(first.worlds.some(option => option[0] === id && option[1] === name && !option[2] && !option[3]));
  }
  assert.ok(first.systems.length >= 12 && first.systems.every(([, disabled]) => !disabled), 'all Ocean systems enabled');

  // A saved Ocean scenario names its world and system, and loads back.
  await page.selectOption('#vehicleType', 'drone');
  const ocean = await save();
  assert.match(ocean, /redeclare model Environment = RumPakStd\.Worlds\.Outdoor\.Ocean\.World,\n    redeclare model PlatformType = RumPakStd\.Entities\.Multirotor\.Rdd2\.System\);/);
  await page.selectOption('#vehicleType', 'hobie');
  await load('Ocean.mo', ocean);
  await status(/^Scenario loaded/);
  assert.equal((await state()).system, 'drone', 'loading restores the system');

  // A scenario for a world this viewer does not present, or not saved here, is refused and the selection kept.
  await load('Farm.mo', ocean.replace('Worlds.Outdoor.Ocean.World', 'Worlds.Outdoor.Farm.World'));
  await status(/world is unavailable/);
  await load('Old.mo', ocean.replaceAll('RumocaSimScenario', 'OceanScenario'));
  await status(/saved from Rumoca Sim/);
  assert.deepEqual([(await state()).world, (await state()).system], ['ocean', 'drone']);

  // City lists its one system; going back to Ocean restores Ocean's.
  await page.selectOption('#worldType', 'city');
  await page.waitForFunction(() => document.getElementById('vehicleType').value === 'defender');
  assert.deepEqual((await state()).systems, [['defender', false]]);
  const city = await save();
  assert.match(city, /redeclare model Environment = RumPakStd\.Worlds\.Outdoor\.City\.World,\n    redeclare model PlatformType = RumPakStd\.Entities\.GroundVehicle\.Defender110\.System\);/);
  await page.selectOption('#worldType', 'ocean');
  await page.waitForFunction(() => document.getElementById('vehicleType').options.length >= 12);
  assert.ok((await state()).systems.every(([system, disabled]) => system !== 'defender' && !disabled), 'Ocean lists its own systems again');

  // A saved City scenario selects City and its system from Ocean.
  await load('City.mo', city);
  await page.waitForFunction(() => document.getElementById('worldType').value === 'city' && document.getElementById('vehicleType').value === 'defender');
  assert.deepEqual((await state()).systems, [['defender', false]]);

  // The model basin holds its vessel: one choice, no multiplayer and no scenario file. Chosen while
  // Multiplayer is on, it puts the page back in Solo.
  await page.selectOption('#worldType', 'ocean');
  await page.click('#pickFleet');
  await page.waitForFunction(() => document.getElementById('pickFleet').getAttribute('aria-pressed') === 'true');
  await page.selectOption('#worldType', 'basin');
  await page.waitForFunction(() => document.getElementById('vehicleType').value === 'vessel');
  assert.deepEqual(await page.$$eval('#vehicleType option', options => options.map(option => [option.value, option.textContent, option.disabled])),
    [['vessel', 'ONR Tumblehome', false]]);
  assert.deepEqual(await page.evaluate(() => ['pickSolo', 'pickFleet'].map(id => {
    const button = document.getElementById(id);
    return [button.getAttribute('aria-pressed'), button.disabled];
  })), [['true', false], ['false', true]], 'the basin is entered alone');
  await advanced();
  await page.click('#scenario-download');
  await status(/holds its own vessel/);
  // Starting it opens the basin's page.
  await Promise.all([page.waitForURL(url => url.pathname.endsWith('/sim/onrt.html') && url.search === ''), page.click('#launchFleet')]);
  assert.equal(await page.title(), 'ONR Tumblehome · Rumoca Sim');

  assert.deepEqual(errors, []);
  console.log('Setup passed: Ocean, the model basin and City offered with their systems; scenarios saved, loaded and refused; the basin opens its page.');
} finally {
  await rm(work, {recursive: true, force: true});
  await browser.close();
}
