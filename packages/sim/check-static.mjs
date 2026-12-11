import assert from 'node:assert/strict';
import {createReadStream} from 'node:fs';
import {stat} from 'node:fs/promises';
import {createServer} from 'node:http';
import {createRequire} from 'node:module';
import {extname, join, resolve, sep} from 'node:path';
import {pipeline} from 'node:stream/promises';
import {libraryMusic, librarySounds} from './site.mjs';

// The built site as a static host serves it: plain files under a path
// prefix, with no rule of this package's server. The setup page must load
// with every request answered from under the prefix, and Ocean, City and the
// model basin must start.
const [sitePath, prefix = '/rumoca/'] = process.argv.slice(2);
if (!sitePath) throw new Error('Usage: PLAYWRIGHT_MODULE=... node packages/sim/check-static.mjs SITE_FOLDER [PREFIX]');
const root = resolve(sitePath);
const types = {
  '.webmanifest': 'application/manifest+json', '.css': 'text/css', '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8',
  '.mjs': 'text/javascript; charset=utf-8', '.json': 'application/json', '.wasm': 'application/wasm', '.svg': 'image/svg+xml',
  '.png': 'image/png', '.webp': 'image/webp', '.jpg': 'image/jpeg', '.mp3': 'audio/mpeg', '.wav': 'audio/wav',
};
const server = createServer((request, response) => {
  void (async () => {
    const path = decodeURIComponent(new URL(request.url, 'http://localhost').pathname);
    const inside = path.startsWith(prefix) && resolve(root, path.slice(prefix.length) + (path.endsWith('/') ? 'index.html' : ''));
    const info = inside && inside.startsWith(root + sep) ? await stat(inside).catch(() => null) : null;
    if (!info?.isFile()) { response.writeHead(404).end('Not found'); return; }
    response.writeHead(200, {'Content-Type': types[extname(inside)] ?? 'application/octet-stream', 'Content-Length': info.size});
    await pipeline(createReadStream(inside), response);
  })().catch(() => response.destroy());
});
await new Promise(done => server.listen(0, '127.0.0.1', done));
const origin = 'http://127.0.0.1:' + server.address().port;

const {chromium} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright');
const browser = await chromium.launch({
  executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE,
  args: (process.env.PLAYWRIGHT_CHROMIUM_ARGS ?? '').split(' ').filter(Boolean),
});
try {
  // Starts one system of Ocean from the setup page, in a fresh browser context.
  async function start(system) {
    const context = await browser.newContext({viewport: {width: 960, height: 640}});
    const page = await context.newPage();
    const loaded = new Set(), failures = [], addresses = new Map();
    page.on('response', response => {
      // A blob is made by the page itself, not fetched from the host.
      const url = new URL(response.url());
      if (url.protocol === 'blob:' || url.origin !== origin) return;
      if (response.status() >= 400) failures.push(response.status() + ' ' + url.pathname);
      else loaded.add(url.pathname);
      if (/\.m?js$/.test(url.pathname)) addresses.set(url.pathname, (addresses.get(url.pathname) ?? new Set()).add(url.search));
    });
    page.on('requestfailed', request => failures.push('failed ' + request.url()));
    page.on('pageerror', error => failures.push('page error ' + error.message));

    await page.goto(origin + prefix + 'sim/');
    await page.waitForSelector('#vehiclePicker[open]');
    await page.waitForFunction(() => !document.getElementById('scenario-download').disabled, null, {timeout: 60000});
    await page.waitForLoadState('networkidle');
    assert.deepEqual(failures, [], 'every request of the setup page is answered');
    const setup = loaded.size;
    assert.ok(loaded.has(prefix + 'library/catalog.json'), 'the setup page reads the library catalog beside /sim');

    // The system starts: its runtime and scene come from the same static files.
    await page.selectOption('#vehicleType', system);
    await page.click('#launchFleet');
    const outcome = await (await page.waitForFunction(() => {
      const retry = document.getElementById('startupRetry');
      if (retry && !retry.hidden) return 'failed: ' + document.getElementById('startupStatus')?.textContent;
      return document.getElementById('startupScreen')?.hidden && !document.getElementById('vehiclePicker').open && document.querySelector('canvas#view') ? 'started' : false;
    }, null, {timeout: 400000, polling: 700})).jsonValue();
    assert.equal(outcome, 'started', system);
    assert.deepEqual(failures, [], 'every request of the ' + system + ' start is answered');
    assert.deepEqual([...loaded].filter(path => !path.startsWith(prefix)), [], 'nothing is requested from outside the prefix');

    // A module is loaded from one address: a second address would be a second copy of it with its own state.
    const twice = [...addresses].filter(([, searches]) => searches.size > 1).map(([path, searches]) => path + ' as ' + [...searches].join(' and '));
    assert.deepEqual(twice, [], 'no module is loaded from two addresses');
    const stamped = [...addresses].filter(([, searches]) => [...searches][0].startsWith('?v=')).length;
    assert.ok(stamped > 100, 'the modules carry the site version, ' + stamped + ' of ' + addresses.size);
    const isolated = await page.evaluate(() => crossOriginIsolated);
    await context.close();
    return system + ' started after ' + loaded.size + ' files (' + setup + ' for the setup page)' + (isolated ? ', cross-origin isolated' : '');
  }
  // A boat, and the system whose runtime is the largest and comes with a threaded build.
  const started = [];
  for (const system of ['hobie', 'microduck']) started.push(await start(system));

  // City starts on its own page from the same static files: its modules, its
  // runtime built from the library, and its scene from the library beside /sim.
  async function startCity() {
    const context = await browser.newContext({viewport: {width: 960, height: 640}});
    const page = await context.newPage();
    const loaded = new Set(), failures = [];
    page.on('response', response => {
      const url = new URL(response.url());
      if (url.protocol === 'blob:' || url.origin !== origin) return;
      if (response.status() >= 400) failures.push(response.status() + ' ' + url.pathname);
      else loaded.add(url.pathname);
    });
    page.on('requestfailed', request => failures.push('failed ' + request.url()));
    page.on('pageerror', error => failures.push('page error ' + error.message));

    await page.goto(origin + prefix + 'sim/');
    await page.waitForSelector('#vehiclePicker[open]');
    await page.waitForFunction(() => !document.getElementById('scenario-download').disabled, null, {timeout: 60000});
    await page.selectOption('#worldType', 'city');
    await page.waitForFunction(() => document.getElementById('vehicleType').value === 'defender');
    await Promise.all([page.waitForURL(url => url.pathname === prefix + 'sim/worlds/city/'), page.click('#launchFleet')]);
    const speed = () => Number(document.getElementById('readout').dataset.speed);
    await page.waitForFunction(() => !document.getElementById('readout').hidden, null, {timeout: 120000, polling: 250});
    await page.keyboard.down('KeyW');
    await page.waitForFunction('(' + speed + ')() > 4', null, {timeout: 120000, polling: 250});
    await page.keyboard.up('KeyW');
    assert.deepEqual(failures, [], 'every request of the City start is answered');
    assert.deepEqual([...loaded].filter(path => !path.startsWith(prefix)), [], 'nothing is requested from outside the prefix');
    assert.ok(loaded.has(prefix + 'sim/runtime/manifest.json'), 'City runs the runtime published with /sim');
    assert.ok([...loaded].some(path => path.startsWith(prefix + 'library/models/Worlds.City.World/')), 'City shows the scene from the library beside /sim');
    await context.close();
    return 'City started and the Defender drove after ' + loaded.size + ' files';
  }
  started.push(await startCity());

  // The model basin opens on its own page from the same static files: its two
  // components, the hull and the experiment records, and its clock runs.
  async function startBasin() {
    const context = await browser.newContext({viewport: {width: 960, height: 640}});
    const page = await context.newPage();
    const loaded = new Set(), failures = [];
    page.on('response', response => {
      const url = new URL(response.url());
      if (url.protocol === 'blob:' || url.origin !== origin) return;
      if (response.status() >= 400) failures.push(response.status() + ' ' + url.pathname);
      else loaded.add(url.pathname);
    });
    page.on('requestfailed', request => failures.push('failed ' + request.url()));
    page.on('pageerror', error => failures.push('page error ' + error.message));

    await page.goto(origin + prefix + 'sim/');
    await page.waitForSelector('#vehiclePicker[open]');
    await page.waitForFunction(() => !document.getElementById('scenario-download').disabled, null, {timeout: 60000});
    await page.selectOption('#worldType', 'basin');
    await page.waitForFunction(() => document.getElementById('vehicleType').value === 'vessel');
    await Promise.all([page.waitForURL(url => url.pathname === prefix + 'sim/onrt.html'), page.click('#launchFleet')]);
    // The readout shows the run's clock once the vessel and the wave solver have loaded.
    const clock = () => Number(/^([\d.]+) \//.exec(document.getElementById('readout').textContent)?.[1]);
    await page.waitForFunction('(' + clock + ')() > 0', null, {timeout: 120000, polling: 250});
    const before = await page.evaluate(clock);
    await page.waitForFunction('(' + clock + ')() > ' + before, null, {timeout: 120000, polling: 250});
    assert.deepEqual(failures, [], 'every request of the basin start is answered');
    assert.deepEqual([...loaded].filter(path => !path.startsWith(prefix)), [], 'nothing is requested from outside the prefix');
    for (const file of ['fmi3/OnrTumblehome.wasm', 'fmi3/OnrtWake.wasm', 'assets/onrt/geometry.bin', 'assets/onrt/Case3.12-000_EFD.dat']) {
      assert.ok(loaded.has(prefix + 'sim/' + file), 'the basin loads ' + file);
    }
    assert.equal(await page.locator('a[href*="onrt-propeller"]').count(), 0, 'the basin page offers no page that is not published');
    if (process.env.SIM_BASIN_SCREENSHOT) await page.screenshot({path: process.env.SIM_BASIN_SCREENSHOT});
    await context.close();
    return 'the model basin opened and its run advanced after ' + loaded.size + ' files';
  }
  started.push(await startBasin());

  // The radio's recordings are published once, by the library, at the address the radio asks for.
  const radio = await (await fetch(origin + prefix + 'sim/music-radio.mjs')).text();
  assert.match(radio, /'\.\.\/library\/audio\/Music\/'/);
  for (const track of libraryMusic) {
    assert.equal((await fetch(origin + prefix + 'library/audio/Music/' + track, {method: 'HEAD'})).status, 200, track + ' is in the library');
    assert.equal((await fetch(origin + prefix + 'sim/assets/audio/' + track, {method: 'HEAD'})).status, 404, track + ' is not published twice');
  }
  // So is each sound a module of the pinned viewer asks the library for.
  for (const {file, library, module} of librarySounds) {
    assert.ok((await (await fetch(origin + prefix + 'sim/' + module)).text()).includes("'../library/" + library + "'"), module + ' asks the library for ' + file);
    assert.equal((await fetch(origin + prefix + 'library/' + library, {method: 'HEAD'})).status, 200, file + ' is in the library');
    assert.equal((await fetch(origin + prefix + 'sim/assets/audio/' + file, {method: 'HEAD'})).status, 404, file + ' is not published twice');
  }
  console.log('Static site passed under ' + prefix + ', every file a plain file under the prefix and the page not cross-origin isolated: ' + started.join('; ') + '.');
} finally {
  await browser.close();
  server.close();
}
