import assert from 'node:assert/strict';
import {createReadStream} from 'node:fs';
import {readFile, stat} from 'node:fs/promises';
import {createServer} from 'node:http';
import {createRequire} from 'node:module';
import {requireWebGL2} from './webgl-probe.mjs';
import {extname, join, resolve, sep} from 'node:path';
import {pipeline} from 'node:stream/promises';
import {libraryMusic, librarySounds} from './site.mjs';

// The built site as a static host serves it: plain files under a path
// prefix, with no rule of this package's server. The setup page must load
// with every request answered from under the prefix, and Ocean, City and the
// model basin must start. The site publishes its WebAssembly only as .wasm.gz,
// and its worker decompresses it; the library publishes its 3D models only as
// .glb.gz, and /sim and the library page unpack them. Every page here runs
// under that worker, the playground is cross-origin isolated and /sim is not,
// an invitation link survives the first visit's reload, and a browser without
// service workers is told so.
const [sitePath, prefix = '/rumoca/'] = process.argv.slice(2);
if (!sitePath) throw new Error('Usage: PLAYWRIGHT_MODULE=... node packages/lab/check-static.mjs SITE_FOLDER [PREFIX]');
const root = resolve(sitePath);
const types = {
  '.webmanifest': 'application/manifest+json', '.css': 'text/css', '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8',
  '.mjs': 'text/javascript; charset=utf-8', '.json': 'application/json', '.wasm': 'application/wasm', '.svg': 'image/svg+xml',
  '.png': 'image/png', '.webp': 'image/webp', '.jpg': 'image/jpeg', '.mp3': 'audio/mpeg', '.opus': 'audio/ogg', '.wav': 'audio/wav',
  '.gz': 'application/gzip',
};
// Requests for a plain module, or a library model's plain .glb: there is none to
// serve, and neither the worker nor a page asks for one.
const plainModules = new Set();
// Today's workers, as a returning visitor has them: at their plain addresses,
// isolating every page they control (as the deployed ones do) and asking the
// host for x.wasm as it is. While a check installs one, the server answers its
// address with this stand-in.
const standIn = `self.addEventListener('install', () => self.skipWaiting());
self.addEventListener('activate', event => event.waitUntil(self.clients.claim()));
self.addEventListener('fetch', event => event.respondWith(fetch(event.request).then(response => {
  if (response.status === 0) return response;
  const headers = new Headers(response.headers);
  headers.set('Cross-Origin-Embedder-Policy', 'require-corp');
  headers.set('Cross-Origin-Opener-Policy', 'same-origin');
  headers.set('Cross-Origin-Resource-Policy', 'cross-origin');
  return new Response(response.body, {status: response.status, statusText: response.statusText, headers});
})));`;
let standInFor = null;
const server = createServer((request, response) => {
  void (async () => {
    const url = new URL(request.url, 'http://localhost');
    const path = decodeURIComponent(url.pathname);
    if (path === standInFor && !url.search) {
      response.writeHead(200, {'Content-Type': 'text/javascript', 'Content-Length': Buffer.byteLength(standIn)}).end(standIn);
      return;
    }
    if (path.endsWith('.wasm') || (path.endsWith('.glb') && path.startsWith(prefix + 'library/models/'))) plainModules.add(path);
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
  await requireWebGL2(browser);
} catch (error) {
  await browser.close();
  throw error;
}
try {
  // A fresh browser's first visit registers the site's worker and reloads
  // under it; the checks below then measure a page that runs under it.
  // The reloaded page is left to finish loading: a check that opens its own
  // page next would otherwise cut off what this one was still loading, and
  // count it as a failed request.
  async function enroll(page, address = origin + prefix + 'sim/ocean.html') {
    await page.goto(address);
    await page.waitForFunction(() => navigator.serviceWorker?.controller, null, {timeout: 60000});
    await page.waitForLoadState('networkidle');
  }

  // What a world's HUD shows: the visible elements with an id in the HUD's
  // regions, and those City hides by name (each marked data-world-hidden),
  // with everything inside them.
  const hudCensus = () => {
    const shown = node => { const box = node.getBoundingClientRect(); return box.width > 0 && box.height > 0 && !node.closest('[hidden]') && getComputedStyle(node).visibility !== 'hidden'; };
    const regions = [...document.querySelectorAll('body > header, body > footer, body > aside, body > section, body > details')];
    const marked = [...document.querySelectorAll('[data-world-hidden]')];
    return {
      visible: regions.flatMap(region => [region, ...region.querySelectorAll('[id]')]).filter(node => node.id && shown(node)).map(node => node.id),
      hidden: marked.flatMap(node => [node, ...node.querySelectorAll('[id]')]).map(node => node.id).filter(Boolean),
    };
  };
  let oceanHud;

  // Starts one system of Ocean from the setup page, in a fresh browser context.
  async function start(system) {
    const context = await browser.newContext({viewport: {width: 960, height: 640}});
    const page = await context.newPage();
    await enroll(page);
    const loaded = new Set(), failures = [], addresses = new Map();
    page.on('response', response => {
      // A blob is made by the page itself, not fetched from the host.
      const url = new URL(response.url());
      if (url.protocol === 'blob:' || url.origin !== origin) return;
      if (response.status() >= 400 && !(response.status() === 404 && url.pathname.endsWith('/sim/coastal-drive/pack.json'))) failures.push(response.status() + ' ' + url.pathname);
      else loaded.add(url.pathname);
      if (/\.m?js$/.test(url.pathname)) addresses.set(url.pathname, (addresses.get(url.pathname) ?? new Set()).add(url.search));
    });
    page.on('requestfailed', request => failures.push('failed ' + request.url()));
    page.on('pageerror', error => failures.push('page error ' + error.message));

    await page.goto(origin + prefix + 'sim/ocean.html');
    await page.waitForSelector('#vehiclePicker[open]');
    await page.waitForFunction(() => !document.getElementById('scenario-download').disabled, null, {timeout: 60000});
    await page.waitForLoadState('networkidle');
    assert.deepEqual(failures, [], 'every request of the setup page is answered');
    const setup = loaded.size;
    assert.ok(loaded.has(prefix + 'library/catalog.json'), 'the setup page reads the library catalog beside /sim');
    assert.ok(loaded.has(prefix + 'sim/packs.json'), 'the setup page reads the list of staged packs /sim publishes');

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
    assert.equal(await page.evaluate(() => crossOriginIsolated), false, '/sim is not cross-origin isolated');
    if (system === 'hobie') oceanHud = await page.evaluate(hudCensus);
    await context.close();
    return system + ' started after ' + loaded.size + ' files (' + setup + ' for the setup page)';
  }
  // A boat, and the system whose runtime is the largest and comes with a threaded build.
  const started = [];
  for (const system of ['hobie', 'microduck']) started.push(await start(system));

  // City starts on its own page from the same static files: its modules, its
  // runtime built from the library, and its scene from the library beside /sim.
  async function startCity() {
    const context = await browser.newContext({viewport: {width: 960, height: 640}});
    const page = await context.newPage();
    await enroll(page);
    const loaded = new Set(), failures = [];
    page.on('response', response => {
      const url = new URL(response.url());
      if (url.protocol === 'blob:' || url.origin !== origin) return;
      if (response.status() >= 400 && !(response.status() === 404 && url.pathname.endsWith('/sim/coastal-drive/pack.json'))) failures.push(response.status() + ' ' + url.pathname);
      else loaded.add(url.pathname);
    });
    page.on('requestfailed', request => failures.push('failed ' + request.url()));
    page.on('pageerror', error => failures.push('page error ' + error.message));

    await page.goto(origin + prefix + 'sim/ocean.html');
    await page.waitForSelector('#vehiclePicker[open]');
    await page.waitForFunction(() => !document.getElementById('scenario-download').disabled, null, {timeout: 60000});
    // The setup page is left for another page: a module it was still loading
    // would be cut off and counted as a failed request.
    await page.waitForLoadState('networkidle');
    await page.selectOption('#worldType', 'city');
    await page.waitForFunction(() => document.getElementById('vehicleType').value === 'defender');
    await Promise.all([page.waitForURL(url => url.pathname === prefix + 'sim/city.html'), page.click('#launchFleet')]);
    const speed = () => Number(document.getElementById('readout').dataset.speed);
    await page.waitForFunction(() => document.getElementById('startupScreen').hidden, null, {timeout: 120000, polling: 250});
    await page.keyboard.down('KeyW');
    await page.waitForFunction('(' + speed + ')() > 4', null, {timeout: 120000, polling: 250});
    await page.keyboard.up('KeyW');
    // City shows Ocean's HUD: the readout that drives is the HUD's, and every
    // control Ocean's HUD shows, City shows too unless it hides it by name.
    const hud = await page.evaluate(hudCensus);
    // The dataset carries raw speed. The Defender panel supplies labels, units and precision.
    const readoutText = await page.locator('#hudReadouts #readout').textContent();
    assert.match(readoutText, /(^| · )Speed -?\d+\.\d km\/h( · |\n|$)/, "City shows the Defender's speed in km/h");
    assert.match(readoutText, /(^| · )Gear -?\d+( · |\n|$)/, "City shows the Defender's gear");
    for (const id of ['hudReadouts', 'readout', 'hudMinimize', 'collapsePanel', 'hudInstruments', 'hudMore']) assert.ok(hud.visible.includes(id), 'City shows ' + id);
    assert.deepEqual(oceanHud.visible.filter(id => !hud.visible.includes(id) && !hud.hidden.includes(id)), [],
      "City shows each control of Ocean's HUD it does not hide by name");
    // And its page is Ocean's: the same elements, less the setup controls the entry page adds.
    const ids = async path => new Set([...(await (await fetch(origin + prefix + path)).text()).matchAll(/\sid="([^"]+)"/g)].map(match => match[1]));
    const [ocean, city, setup] = await Promise.all(['sim/ocean.html', 'sim/city.html'].map(ids)
      .concat(readFile(new URL('./scenario-controls.html', import.meta.url), 'utf8').then(text => new Set([...text.matchAll(/\sid="([^"]+)"/g)].map(match => match[1])))));
    assert.deepEqual([...city].sort(), [...ocean].filter(id => !setup.has(id)).sort(), "City's page has the Ocean page's elements");
    assert.deepEqual(failures, [], 'every request of the City start is answered');
    assert.deepEqual([...loaded].filter(path => !path.startsWith(prefix)), [], 'nothing is requested from outside the prefix');
    assert.ok(loaded.has(prefix + 'sim/runtime/manifest.json'), 'City runs the runtime published with /sim');
    assert.ok(loaded.has(prefix + 'library/models/Worlds.City.World/City.glb.gz'), 'City shows the scene from the library beside /sim, unpacked from its .glb.gz');
    await context.close();
    return 'City started and the Defender drove after ' + loaded.size + ' files';
  }
  started.push(await startCity());

  // The roller MicroDuck runs the runtime built from the library with this
  // commit, as the page loads it (microduck-runtime.mjs): its manifest names
  // the library model and the build it came from, the page loads that index,
  // and the duck rolls under its policy. The pinned archive's roller folder,
  // a different model, fails here.
  async function startRollers() {
    const context = await browser.newContext({viewport: {width: 960, height: 640}});
    const page = await context.newPage();
    await enroll(page);
    const loaded = new Set(), failures = [];
    page.on('response', response => {
      const url = new URL(response.url());
      if (url.protocol === 'blob:' || url.origin !== origin) return;
      if (response.status() >= 400 && !(response.status() === 404 && url.pathname.endsWith('/sim/coastal-drive/pack.json'))) failures.push(response.status() + ' ' + url.pathname);
      else loaded.add(url.pathname);
    });
    page.on('pageerror', error => failures.push('page error ' + error.message));
    const run = await page.evaluate(async () => {
      const manifest = await (await fetch(new URL('./microduck/rollers/manifest.json', location.href), {cache: 'no-cache'})).json();
      const {openMicroduck} = await import(new URL('./microduck-runtime.mjs', location.href).href);
      const duck = await openMicroduck(true, true);
      const start = Array.from(duck.frame().rig);
      for (let step = 0; step < 50; step++) await duck.advance([0.3, 0, 0], new Float64Array(21), 'roller');
      const end = duck.frame();
      const moved = start.reduce((most, value, at) => Math.max(most, Math.abs(value - end.rig[at])), 0);
      return {manifest, moved, time: end.time, rollers: end.rollers === true};
    });
    assert.deepEqual(failures, [], 'every request of the roller MicroDuck start is answered');
    assert.match(run.manifest.builtFrom?.model ?? '', /^RumPakStd[._]Worlds[._]Ocean[._]MicroDuckRollerSystem$/, 'the roller runtime is the library model');
    assert.match(run.manifest.builtFrom.rumocaCommit, /^[0-9a-f]{40}$/, 'the roller runtime names the rumoca commit it was built by');
    assert.ok(loaded.has(prefix + 'sim/microduck/rollers/' + run.manifest.index), 'the page loads the library index its manifest names');
    assert.ok(run.rollers && run.time > 0, 'the duck runs on its rollers');
    assert.ok(run.moved > 1e-3, 'the duck moves under its roller policy (largest pose change ' + run.moved + ')');
    await context.close();
    return 'MicroDuck rolled on ' + run.manifest.builtFrom.model + ' built by rumoca ' + run.manifest.builtFrom.rumocaCommit.slice(0, 9);
  }
  started.push(await startRollers());

  // The Hobie 16's rigging as James picked it: in the running scene the jib
  // sheets' braid is red throughout (it was mostly cream, and read as white
  // flashes), and the deck hardware's steel is rough enough not to flip from
  // dark to white between frames. The page shares its own boat under mpdebug=1.
  async function checkHobieRigging() {
    const context = await browser.newContext({viewport: {width: 960, height: 640}});
    const page = await context.newPage();
    await enroll(page);
    await page.goto(origin + prefix + 'sim/?boat=Hobie16&spawn=launch&mpdebug=1');
    await page.waitForFunction(() => globalThis.oceanOwnBoat, null, {timeout: 400000, polling: 700});
    const rigging = await page.evaluate(() => {
      const steel = 0xacb7bb, roughness = [];
      let jib;
      globalThis.oceanOwnBoat.group.traverse(object => {
        if (!object.isMesh) return;
        if (object.name === 'Jib sheets') jib = object.material;
        for (const material of [object.material].flat()) if (material?.color?.getHex() === steel) roughness.push(material.roughness);
      });
      const canvas = jib?.map?.image;
      if (!canvas?.getContext) return {jib: Boolean(jib), roughness};
      const {data} = canvas.getContext('2d').getImageData(0, 0, canvas.width, canvas.height);
      let red = 0;
      for (let at = 0; at < data.length; at += 4) if (data[at] - data[at + 1] > 60 && data[at] - data[at + 2] > 60) red++;
      return {jib: true, red: red / (data.length / 4), roughness};
    });
    assert.ok(rigging.jib, 'the Hobie has its jib sheets');
    assert.ok(rigging.red > 0.95, 'the jib sheets are red rope throughout (red fraction ' + rigging.red + ')');
    assert.ok(rigging.roughness.length > 0, 'the Hobie has its deck hardware steel');
    assert.ok(rigging.roughness.every(value => value >= 0.5), 'the deck hardware steel is rough (' + rigging.roughness.join(', ') + ')');
    await context.close();
    return 'the Hobie 16 has red jib sheets (' + (100 * rigging.red).toFixed(1) + '% red) and rough deck hardware ('
      + Math.min(...rigging.roughness) + ' or more)';
  }
  started.push(await checkHobieRigging());

  // The model basin opens on its own page from the same static files: its two
  // components, the hull and the experiment records, and its clock runs.
  async function startBasin() {
    const context = await browser.newContext({viewport: {width: 960, height: 640}});
    const page = await context.newPage();
    await enroll(page);
    const loaded = new Set(), failures = [];
    page.on('response', response => {
      const url = new URL(response.url());
      if (url.protocol === 'blob:' || url.origin !== origin) return;
      if (response.status() >= 400 && !(response.status() === 404 && url.pathname.endsWith('/sim/coastal-drive/pack.json'))) failures.push(response.status() + ' ' + url.pathname);
      else loaded.add(url.pathname);
    });
    page.on('requestfailed', request => failures.push('failed ' + request.url()));
    page.on('pageerror', error => failures.push('page error ' + error.message));

    await page.goto(origin + prefix + 'sim/ocean.html');
    await page.waitForSelector('#vehiclePicker[open]');
    await page.waitForFunction(() => !document.getElementById('scenario-download').disabled, null, {timeout: 60000});
    // The setup page is left for another page: a module it was still loading
    // would be cut off and counted as a failed request.
    await page.waitForLoadState('networkidle');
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
    assert.deepEqual([...loaded].filter(path => /_EFD\.dat$/i.test(path)), [], 'the basin requests no measured trial record');
    for (const file of ['fmi3/OnrTumblehome.wasm', 'fmi3/OnrtWake.wasm', 'assets/onrt/geometry.bin']) {
      assert.ok(loaded.has(prefix + 'sim/' + file), 'the basin loads ' + file);
    }
    assert.equal(await page.locator('a[href*="onrt-propeller"]').count(), 0, 'the basin page offers no page that is not published');
    if (process.env.SIM_BASIN_SCREENSHOT) await page.screenshot({path: process.env.SIM_BASIN_SCREENSHOT});
    await page.click('#hudMusic');
    await page.waitForFunction(() => document.querySelector('#musicTrack')?.options.length > 0);
    assert.equal(await page.locator('#musicTrack option').count(),libraryMusic.length);
    await page.selectOption('#musicGenre','Tropical');
    const current=()=>page.locator('#musicTrack').inputValue();
    const first=await current();
    await page.click('#musicNext');
    assert.notEqual(await current(),first);
    await page.click('#musicPrevious');
    assert.equal(await current(),first);
    assert.equal(new URL(await page.locator('#theme').getAttribute('src')).pathname,prefix+'library/audio/'+first);
    await page.locator('#musicVolume').evaluate(input=>{input.value=0;input.dispatchEvent(new Event('input'));});
    await page.click('#music');
    await page.waitForFunction(()=>document.getElementById('theme').currentTime>0);
    await page.click('#music');
    assert.equal(await page.locator('#theme').evaluate(media=>media.paused),true);
    await context.close();
    return 'the model basin opened and its run advanced after ' + loaded.size + ' files';
  }
  started.push(await startBasin());

  // A page and what it loads, in a fresh browser that enrolls first.
  async function visit(address, ready, timeout = 180000) {
    const context = await browser.newContext({viewport: {width: 960, height: 640}});
    const page = await context.newPage();
    await enroll(page, address);
    const failures = [], modules = [];
    page.on('response', response => {
      const url = new URL(response.url());
      if (url.protocol === 'blob:' || url.origin !== origin) return;
      if (response.status() >= 400 && !(response.status() === 404 && url.pathname.endsWith('/sim/coastal-drive/pack.json'))) failures.push(response.status() + ' ' + url.pathname);
      else if (url.pathname.endsWith('.wasm')) modules.push(url.pathname);
    });
    page.on('pageerror', error => failures.push('page error ' + error.message));
    await page.goto(address);
    await page.waitForFunction(ready, null, {timeout, polling: 500});
    await page.waitForLoadState('networkidle');
    const isolated = await page.evaluate(() => crossOriginIsolated);
    assert.deepEqual(failures, [], 'every request of ' + address + ' is answered');
    await context.close();
    return {modules, isolated};
  }

  // The playground compiles with the compiler's module, cross-origin isolated as before.
  const playground = await visit(origin + prefix, () => document.getElementById('outputRuntimeStatus')?.dataset.tone === 'ready');
  assert.equal(playground.isolated, true, 'the playground is cross-origin isolated');
  assert.ok(playground.modules.length > 0, 'the playground loads its compiler module');
  started.push('the playground ran its compiler (' + playground.modules.length + ' modules), cross-origin isolated');

  // A user guide page registers the worker from its book's head and loads its
  // widgets' modules and the compiler's from the gzipped files.
  {
    const context = await browser.newContext();
    const page = await context.newPage();
    const guide = origin + prefix + 'user-guide/language/arrays-pde.html';
    await enroll(page, guide);
    const compiled = await page.evaluate(async () => Promise.all(['../assets/naca-flow/flow.wasm', '../../pkg/release-full-web/rumoca_bind_wasm_bg.wasm']
      .map(async path => { const reply = await fetch(new URL(path, document.baseURI)); return reply.ok && WebAssembly.compile(await reply.arrayBuffer()).then(() => path); })));
    assert.deepEqual(compiled, ['../assets/naca-flow/flow.wasm', '../../pkg/release-full-web/rumoca_bind_wasm_bg.wasm'], 'the guide compiles its modules');
    assert.equal(await page.evaluate(() => crossOriginIsolated), false, 'the guide is not cross-origin isolated');
    await context.close();
    started.push('a user guide page compiled its flow and compiler modules');
  }

  // A returning visitor: the browser already has today's worker for the site,
  // for fw/ and for sitl/, at their plain addresses. Each page must come up
  // under the version that loads gzipped modules, and /sim must compile the
  // compiler's module and read a library model on its first load.
  {
    const context = await browser.newContext();
    const page = await context.newPage();
    const install = async (address, scope) => {
      standInFor = new URL(address).pathname;
      await page.evaluate(async ([address, scope]) => {
        const registration = await navigator.serviceWorker.register(address, {scope});
        const worker = registration.installing ?? registration.waiting ?? registration.active;
        if (worker.state !== 'activated') await new Promise(done => worker.addEventListener('statechange', () => worker.state === 'activated' && done()));
      }, [address, scope]);
      standInFor = null;
    };
    await page.goto(origin + prefix + 'library/');
    await install(origin + prefix + 'coi-serviceworker.js', prefix);
    await install(origin + prefix + 'sim/fw/sw.js', prefix + 'sim/fw/');
    await install(origin + prefix + 'sim/sitl/sw.js', prefix + 'sim/sitl/');
    const gz = address => new URL(address).searchParams.get('gz') === '1';
    await page.goto(origin + prefix + 'sim/ocean.html');
    await page.waitForFunction(() => new URL(navigator.serviceWorker?.controller?.scriptURL ?? location.href).searchParams.get('gz') === '1', null, {timeout: 60000});
    const module = await page.evaluate(async () => {
      const reply = await fetch(new URL('../pkg/release-full-web/rumoca_bind_wasm_bg.wasm', location.href));
      return reply.ok && WebAssembly.compile(await reply.arrayBuffer()).then(() => 'compiled');
    });
    assert.equal(module, 'compiled', 'a returning visitor compiles the site\'s modules on the first visit');
    const model = await page.evaluate(async () => {
      const {modelBytes} = await import(new URL('library-model.mjs', location.href).href);
      return String.fromCharCode(...new Uint8Array(await modelBytes(new URL('../library/models/Worlds.City.World/City.glb', location.href))).slice(0, 4));
    });
    assert.equal(model, 'glTF', 'a returning visitor reads a library model on the first visit');
    const firmware = await page.evaluate(async () => {
      const {installIsolation} = await import(new URL('firmware-mode.mjs', location.href).href);
      await installIsolation(new URL('./', location.href));
      return (await navigator.serviceWorker.getRegistration(new URL('fw/', location.href).href)).active.scriptURL;
    });
    assert.ok(gz(firmware), 'entering a firmware replaces the older fw/ worker: ' + firmware);
    await page.goto(origin + prefix + 'sim/sitl/');
    await page.waitForFunction(() => new URL(navigator.serviceWorker?.controller?.scriptURL ?? location.href).searchParams.get('gz') === '1', null, {timeout: 60000});
    assert.ok(gz(await page.evaluate(() => navigator.serviceWorker.controller.scriptURL)), 'the SITL page replaces the older sitl/ worker');
    await context.close();
    started.push('a returning visitor with the older workers was moved onto the new ones, compiled the modules and read a library model');
  }

  // A reference page opens as formatted documentation, without downloading source or a compiler.
  {
    const context = await browser.newContext();
    const page = await context.newPage();
    const source = [];
    page.on('request',request => {
      if (/\.(?:mo|wasm)(?:\.gz)?$/.test(new URL(request.url()).pathname)) source.push(request.url());
    });
    await page.goto(origin+prefix+'library/reference.html?class=Rumoca');
    await page.locator('#class-documentation p').first().waitFor();
    assert.match(await page.locator('#class-documentation a').first().getAttribute('href'),/class=Rumoca\.Simulation\.Systems/);
    assert.equal(await page.locator('#source-text').textContent(),'');
    assert.deepEqual(source,[]);
    await page.locator('#class-source summary').click();
    await page.waitForFunction(() => document.querySelector('#source-text').textContent.includes('package Rumoca'));
    assert.equal(source.length,1);
    assert.ok(source[0].startsWith(origin+prefix+'library/ref/'));
    const sanitized = await page.evaluate(async () => {
      const {safeDocumentation} = await import('./reference-sources.mjs');
      const article = document.createElement('article');
      const html = '<h2 onclick="alert(1)" id="class-name">Intro</h2><p>Read <b>this</b>.</p>'
        + '<a href="jav&#x61;script:alert(2)">inactive</a><style>body{display:none}</style>'
        + '<svg onload="alert(3)"></svg><script>alert(4)</script><iframe srcdoc="x"></iframe>';
      article.append(safeDocumentation(html));
      return article.innerHTML;
    });
    assert.equal(sanitized,'<h2 id="doc-class-name">Intro</h2><p>Read <b>this</b>.</p><a>inactive</a>');
    await context.close();
    started.push('the library rendered safe documentation before the user requested Modelica source');
  }

  // The library page's link to a 3D model saves the model unpacked.
  {
    const context = await browser.newContext({acceptDownloads: true});
    const page = await context.newPage();
    await page.goto(origin + prefix + 'library/#worlds');
    await page.locator('#cards button', {has: page.locator('strong', {hasText: /^City$/})}).click();
    const model = page.locator('a', {hasText: /^City\.glb$/});
    const resources = page.locator('#details details', {has: model});
    await resources.locator('summary').click();
    const [download] = await Promise.all([page.waitForEvent('download'), resources.locator(model).click()]);
    assert.equal(download.suggestedFilename(), 'City.glb', 'the library page saves a model under its own name');
    assert.equal((await readFile(await download.path())).subarray(0, 4).toString('latin1'), 'glTF', 'the library page saves a model unpacked');
    await context.close();
    started.push('the library page saved a 3D model unpacked');
  }

  // An invitation opened in a fresh browser: the first visit's reload keeps the
  // address with its room, and City starts under the worker.
  {
    const context = await browser.newContext({viewport: {width: 960, height: 640}});
    const page = await context.newPage();
    const invitation = origin + prefix + 'sim/city.html?system=defender&room=check-room&join=1';
    await page.goto(invitation);
    await page.waitForFunction(() => navigator.serviceWorker?.controller, null, {timeout: 60000});
    assert.equal(page.url(), invitation, 'the reload keeps the invitation');
    await page.waitForFunction(() => document.getElementById('startupScreen').hidden, null, {timeout: 180000, polling: 250});
    await context.close();
    started.push('an invitation link survived the first visit');
  }

  // Every page under the worker asked for modules through it. (Without a
  // worker, below, a book's live example asks the host and fails.)
  assert.deepEqual([...plainModules], [], 'no page asks the host for a plain module');

  // Without service workers, a page says so instead of failing on a missing module.
  {
    const context = await browser.newContext({serviceWorkers: 'block'});
    const page = await context.newPage();
    await page.goto(origin + prefix + 'sim/ocean.html', {waitUntil: 'commit'});
    const note = await page.waitForSelector('[role="alert"]', {timeout: 30000});
    assert.match(await note.textContent(), /needs a service worker/);
    // A book's page is read without the worker: it keeps its text, and the
    // note speaks of its live examples.
    for (const book of ['user-guide/', 'dev-guide/']) {
      await page.goto(origin + prefix + book, {waitUntil: 'load'});
      const bookNote = await page.waitForSelector('[role="alert"]', {timeout: 30000});
      assert.match(await bookNote.textContent(), /live examples on this page need a service worker/, book);
      const headings = await page.locator('main h1, main h2').count();
      assert.ok(headings > 0, book + ' keeps its headings without a worker: ' + headings);
    }
    await context.close();
    started.push('a book page without service workers kept its headings');
  }


  if ((await stat(join(root, 'labs/f16/index.html')).catch(() => null))?.isFile()) {
    const {checkFlightLab} = await import('../playground/labs/f16/check.mjs');
    const page = await browser.newPage();
    try {
      const count = await checkFlightLab(page, origin + prefix + 'labs/f16/');
      started.push(count + ' notebook cells on the published Pyodide wheel');
    } finally {
      await page.close();
    }
  }

  const music = await (await fetch(origin + prefix + 'library/audio/index.json')).json();
  assert.deepEqual(music.filter(t=>t.genre && t.file.startsWith('Music/')).map(t=>t.file),libraryMusic);
  {
    const effects = music.filter(t=>t.file.startsWith('Effects/'));
    const page = await browser.newPage();
    await page.goto(origin + prefix + 'library/audio.html');
    const type = page.getByLabel('Audio type');
    const titles = page.locator('.recording:visible h2');
    assert.equal(await type.inputValue(),'Music');
    assert.equal(await titles.count(),libraryMusic.length);
    await page.selectOption('#tag','Tropical');
    await page.selectOption('#musicOrder','title');
    const displayOrder = () => titles.evaluateAll(nodes=>nodes.sort((a,b)=>
      a.getBoundingClientRect().top-b.getBoundingClientRect().top).map(node=>node.textContent));
    assert.deepEqual(await displayOrder(),music.filter(t=>t.genre==='Tropical').map(t=>t.title).sort());
    await page.fill('#audioSearch','tiki mixer');
    assert.deepEqual(await titles.allTextContents(),['Tiki Bar Mixer']);
    await type.selectOption({label:'Sound effects'});
    assert.equal(await titles.count(),effects.length);
    const files = await page.locator('audio').evaluateAll(players=>players.map(p=>p.getAttribute('src')));
    assert.deepEqual(files.sort(),effects.map(t=>'audio/'+t.file).sort());
    for (const effect of effects) {
      assert.ok(effect.tags.length, effect.file+' has tags');
      assert.ok((await stat(join(root,'library/audio',effect.file))).size>0, effect.file+' is packaged');
    }
    await page.selectOption('#effectOrder','artist');
    const byArtist = new Intl.Collator('en',{numeric:true,sensitivity:'base'}).compare;
    assert.deepEqual(await displayOrder(),effects.sort((a,b)=>
      byArtist(a.artist,b.artist)||byArtist(a.title,b.title)).map(t=>t.title));
    await page.selectOption('#tag','Impact');
    await page.fill('#audioSearch','apache-2.0 ground');
    assert.deepEqual(await titles.allTextContents(),['Ground impact']);
    await page.locator('.recording:visible audio').evaluate(async player=>{
      player.muted=true;
      await player.play();
      player.pause();
    });
    await page.fill('#audioSearch','missing-sound');
    assert.equal(await titles.count(),0);
    await page.click('#clearFilters');
    assert.equal(await titles.count(),effects.length);
    await type.selectOption('Music');
    assert.equal(await page.inputValue('#musicOrder'),'title');
    assert.equal(await page.inputValue('#tag'),'Tropical');
    assert.deepEqual(await titles.allTextContents(),['Tiki Bar Mixer']);
    await page.close();
    started.push('Shared audio filtered music and sound effects and played a packaged effect');
  }
  for (const file of libraryMusic) {
    assert.equal((await fetch(origin + prefix + 'library/audio/' + file,{method:'HEAD'})).status,200,file+' is in the local library');
    const name=file.split('/').at(-1);
    assert.equal((await fetch(origin + prefix + 'sim/assets/audio/' + name,{method:'HEAD'})).status,404,name+' is published only once');
    assert.equal((await fetch(origin + prefix + 'sim/assets/audio/' + name.replace(/\.opus$/,'.mp3'),{method:'HEAD'})).status,404,name+' replaces the original MP3');
  }
  // So is each sound a module of the pinned viewer asks the library for.
  for (const {file, library, module} of librarySounds) {
    assert.ok((await (await fetch(origin + prefix + 'sim/' + module)).text()).includes("'../library/" + library + "'"), module + ' asks the library for ' + file);
    assert.equal((await fetch(origin + prefix + 'library/' + library, {method: 'HEAD'})).status, 200, file + ' is in the library');
    assert.equal((await fetch(origin + prefix + 'sim/assets/audio/' + file, {method: 'HEAD'})).status, 404, file + ' is not published twice');
  }
  console.log('Static site passed under ' + prefix + ', every file a plain file under the prefix, every module gzipped and /sim not cross-origin isolated: ' + started.join('; ') + '.');
} finally {
  await browser.close();
  server.close();
}
