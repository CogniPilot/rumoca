import assert from 'node:assert/strict';
import {createRequire} from 'node:module';
import worlds from './viewer/world-hosts.json' with {type:'json'};

// Loads the setup page in a fresh browser and checks where every file of the
// page came from: nothing unexpected is requested, and nothing fails to load.
const [trial] = process.argv.slice(2);
if (!trial) throw new Error('Usage: PLAYWRIGHT_MODULE=... node packages/lab/check-cold-requests.mjs SIM_URL');
const {chromium} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright');
const browser = await chromium.launch({executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE});
try {
  const context = await browser.newContext({ignoreHTTPSErrors: true});
  const page = await context.newPage();
  const origin = new URL(trial).origin;
  const sources = new Map();
  const failures = [];
  page.on('response', response => {
    const url = new URL(response.url());
    if (url.origin !== origin) return;
    if (response.status() >= 400 && !(response.status() === 404 && url.pathname.endsWith('/sim/coastal-drive/pack.json'))) failures.push(response.status() + ' ' + url.pathname);
    if (response.status() === 404 && url.pathname.endsWith('/sim/coastal-drive/pack.json')) return;
    sources.set(url.pathname, response.headers()['x-sim-source'] ?? null);
  });
  page.on('requestfailed', request => failures.push('failed ' + request.url()));
  page.on('pageerror', error => failures.push('page error ' + error.message));
  await page.goto(new URL('./ocean.html', trial).href);
  await page.waitForSelector('#vehiclePicker[open]');
  await page.waitForFunction(() => !document.getElementById('scenario-download').disabled, null, {timeout: 60000});
  await page.waitForLoadState('networkidle');

  assert.deepEqual(failures, [], 'every request of the setup page succeeds');
  const known = new Set(['sim', 'ocean-web', 'ocean-web-pages', 'library', 'runtime']);
  const bySource = {};
  for (const [path, source] of sources) {
    assert.ok(known.has(source), path + ' has a known source, not ' + source);
    (bySource[source] ??= []).push(path);
  }
  const fromShell = (bySource.sim ?? []).filter(path => !/\/sim\/(setup\.(mjs|css)|scenario\.mjs|manifest\.webmanifest)$/.test(path));
  for (const path of ['/sim/vendor/three.module.mjs', '/sim/fleet-network.mjs', '/sim/fmi3/instance.mjs']) {
    assert.ok(fromShell.includes(path), path + ' is loaded from this package');
  }
  // From the library the setup page reads the catalog and the model of each world it presents, nothing else.
  const catalog = await page.evaluate(async () => (await fetch('../library/catalog.json')).json());
  const presented = new Set(Object.values(worlds).map(world => world.model));
  assert.deepEqual((bySource.library ?? []).sort(), ['/library/catalog.json',
    ...catalog.filter(entry => presented.has(entry.model)).map(entry => '/library/' + entry.source)].sort());
  console.log('Cold requests passed: ' + sources.size + ' files; ' + Object.entries(bySource).map(([source, paths]) => paths.length + ' from ' + source).join(', ') + '.');
} finally {
  await browser.close();
}
