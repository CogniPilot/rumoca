import assert from 'node:assert/strict';
import {mkdtemp, readFile, rm, writeFile} from 'node:fs/promises';
import {createRequire} from 'node:module';
import {tmpdir} from 'node:os';
import {join} from 'node:path';

// The setup page in headless Chromium: the worlds and systems it offers, and
// saving, loading and refusing scenario files.
const [trial] = process.argv.slice(2);
if (!trial) throw new Error('Usage: PLAYWRIGHT_MODULE=... node packages/lab/check-setup.mjs SIM_URL');
const {chromium} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright');
const browser = await chromium.launch({executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE});
const work = await mkdtemp(join(tmpdir(), 'rumoca-sim-setup-'));
try {
  const context = await browser.newContext({ignoreHTTPSErrors: true, viewport: {width: 1440, height: 900}, acceptDownloads: true});
  const page = await context.newPage();
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(new URL('ocean.html?menu=1', trial).href);
  await page.waitForSelector('#cards .card');
  assert.ok(new URL(page.url()).pathname.endsWith('/library/'));
  const counts = await page.evaluate(async()=>{
    const rows=(await Promise.all(['./catalog.json','./documentation/catalog.json']
      .map(async path=> (await fetch(path)).json()))).flat();
    return Object.fromEntries(['Entities','Worlds','Systems','Components'].map(kind=>{
      const matches=rows.filter(r=>r.kind===kind);
      return [kind,[matches.length,matches.filter(r=>r.thumbnail).length]];
    }));
  });
  for (const [name,[count,images]] of Object.entries(counts)) {
    assert.ok(count>0,name);
    if (name==='Worlds') await page.evaluate(()=>window.scrollTo(0,460));
    await page.click('#nav-'+name.toLowerCase());
    await page.waitForFunction(name=>document.getElementById('heading').textContent===name,name);
    assert.equal(await page.evaluate(()=>window.scrollY),0,name+' opens at the heading');
    if (name==='Worlds') {
      await page.goBack();
      assert.equal(await page.textContent('#heading'),'Entities');
      assert.equal(await page.evaluate(()=>window.scrollY),460);
      await page.goForward();
      assert.equal(await page.textContent('#heading'),'Worlds');
    }
    assert.equal(await page.locator('#cards .card').count(),count);
    assert.equal(await page.locator('#cards .thumb img').count(),images);
    await page.$$eval('#cards img',items=>Promise.all(items.map(item=>{item.loading='eager'; return item.decode();})));
  }
  assert.equal(await page.isVisible('#ready'),false);
  await page.fill('#search','RenderedSlot');
  await page.click('[data-model="Rumoca.Simulation.Core.RenderedPort"]');
  await page.waitForSelector('.model-documentation article p');
  assert.match(await page.textContent('.model-documentation table'),/linkPose/);
  assert.equal(await page.locator('.model-documentation header a').count(),2);
  assert.equal(await page.isVisible('#launchFleet'),false);
  await page.click('#closeDetails');
  await page.click('#nav-systems');
  await page.click('[data-model="Rumoca.Simulation.Systems.Altimetry"]');
  await page.waitForSelector('.model-documentation article p');
  await page.click('#closeDetails');
  await page.click('#nav-entities');
  await page.getByRole('button',{name:'Aircraft',exact:true}).click();
  assert.equal(await page.locator('#cards [data-model*=".Defender110."]').count(),0);
  await page.click('#cards [data-model="Entities.F16.F16"]');
  await page.waitForSelector('.model-documentation article p');
  assert.equal(await page.inputValue('#worldType'),'purdue-airport');
  assert.equal(await page.inputValue('#entrySpawn'),'runway10');
  await page.selectOption('#entryRenderer','ray');
  if (await page.isVisible('#watchMatch')) {
    const match = new URL(await page.locator('#watchMatch').evaluate(a=>a.href));
    assert.equal(match.searchParams.get('pilot'),'match');
    assert.equal(match.searchParams.get('spawn'),'west-lead');
  }
  await page.click('#closeDetails');
  await page.click('#nav-worlds');
  await page.click('#cards [data-model="Worlds.PurdueAirport.World"]');
  await page.waitForSelector('.model-documentation article p');
  assert.equal(await page.inputValue('#vehicleType'),'none');
  assert.equal(await page.textContent('#launchFleet'),'Explore world');
  await page.click('#closeDetails');
  await page.click('#launch');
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
    assert.equal(download.suggestedFilename(), 'RumocaLabScenario.mo');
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
  assert.match(ocean, /redeclare model Environment = RumPakStd\.Worlds\.Ocean\.World,\n    redeclare model PlatformType = RumPakStd\.Entities\.Rdd2\.Standalone\);/);
  await page.selectOption('#vehicleType', 'hobie');
  await load('Ocean.mo', ocean);
  await status(/^Scenario loaded/);
  assert.equal((await state()).system, 'drone', 'loading restores the system');

  // A scenario for a world this viewer does not present, or not saved here, is refused and the selection kept.
  await load('Unknown.mo', ocean.replace('Worlds.Ocean.World', 'Worlds.Unknown.World'));
  await status(/world is unavailable/);
  await load('Old.mo', ocean.replaceAll('RumocaLabScenario', 'OceanScenario'));
  await status(/saved from Rumoca Lab/);
  assert.deepEqual([(await state()).world, (await state()).system], ['ocean', 'drone']);

  // City and Ocean put their live systems before unrelated previews.
  await page.selectOption('#worldType', 'city');
  await page.waitForFunction(() => document.getElementById('vehicleType').value === 'defender');
  assert.ok((await state()).systems.some(([key,disabled])=>key==='defender' && !disabled));
  const city = await save();
  assert.match(city, /redeclare model Environment = RumPakStd\.Worlds\.City\.World,\n    redeclare model PlatformType = RumPakStd\.Entities\.Defender110\.System,\s+system\(spawn\(positionENU=\{0,-4,0\},heading=0\)\)\);/);
  await page.selectOption('#worldType', 'ocean');
  await page.waitForFunction(() => document.getElementById('vehicleType').options.length >= 12);
  assert.ok((await state()).systems.some(([system, disabled]) => system === 'hobie' && !disabled), 'Ocean lists its own systems again');

  // A saved City scenario selects City and its system from Ocean.
  await load('City.mo', city);
  await page.waitForFunction(() => document.getElementById('worldType').value === 'city' && document.getElementById('vehicleType').value === 'defender');
  assert.ok((await state()).systems.some(([key,disabled])=>key==='defender' && !disabled));

  // The model basin holds its vessel: one choice, no multiplayer and no scenario file. Chosen while
  // Multiplayer is on, it puts the page back in Solo.
  await page.selectOption('#worldType', 'ocean');
  await page.click('#pickFleet');
  await page.waitForFunction(() => document.getElementById('pickFleet').getAttribute('aria-pressed') === 'true');
  await page.selectOption('#worldType', 'basin');
  await page.waitForFunction(() => document.getElementById('vehicleType').value === 'vessel');
  assert.deepEqual(await page.$$eval('#vehicleType option[value=vessel]', options => options.map(option => [option.value, option.textContent, option.disabled])),
    [['vessel', 'ONR Tumblehome', false]]);
  assert.deepEqual(await page.evaluate(() => ['pickSolo', 'pickFleet'].map(id => {
    const button = document.getElementById(id);
    return [button.getAttribute('aria-pressed'), button.disabled];
  })), [['true', false], ['false', true]], 'the basin is entered alone');
  await advanced();
  await page.click('#scenario-download');
  await status(/holds its own vessel/);
  // Starting it opens the basin's page.
  await Promise.all([page.waitForURL(url => url.pathname.endsWith('/sim/onrt.html')), page.click('#launchFleet')]);
  assert.equal(await page.title(), 'ONR Tumblehome · Rumoca Lab');

  assert.deepEqual(errors, []);
  console.log('Setup passed: Ocean, the model basin and City offered with their systems; scenarios saved, loaded and refused; the basin opens its page.');
} finally {
  await rm(work, {recursive: true, force: true});
  await browser.close();
}
