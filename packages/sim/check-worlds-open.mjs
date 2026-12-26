// /sim smoke: the ocean and driving runtimes open from the page's own
// modules, in Chromium and in Firefox, for a fresh visitor and for a returning one (the same
// profile, so the site's service worker hands over as it does for a returning
// user). Neither needs WebGL. Run before deploy against the built site
// folder (served here under /rumoca/ on 127.0.0.1, a secure context, so the
// service worker runs) and after deploy against the live URL. Prints what each
// browser saw; exits nonzero if any world fails to open within the bound.
//
//   node packages/sim/check-worlds-open.mjs gh-pages
//   node packages/sim/check-worlds-open.mjs https://cognipilot.github.io/rumoca/
import {createReadStream} from 'node:fs';
import {stat} from 'node:fs/promises';
import {createServer} from 'node:http';
import {createRequire} from 'node:module';
import {extname, join, normalize, resolve, sep} from 'node:path';
import {generatedRoots} from './site.mjs';

const {chromium, firefox} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright-core');
const target = process.argv[2];
if (!target) throw new Error('Usage: node packages/sim/check-worlds-open.mjs SITE_FOLDER|SITE_URL');
const bound = Number(process.env.SIM_SMOKE_TIMEOUT_MS ?? 60000);
const engines = (process.env.SIM_SMOKE_BROWSERS ?? 'chromium,firefox').split(',');
// These archive entries use separate viewers or contain no world worker.
const oceanWorlds = generatedRoots.filter(root => !['microduck', 'electrode', 'network-config.json'].includes(root));
const defaultWorlds = [...oceanWorlds, 'city', 'purdue-airport'];
if (process.env.SIM_SMOKE_CITIES === '1') defaultWorlds.push('indianapolis');
const worlds = (process.env.SIM_SMOKE_WORLDS ?? defaultWorlds.join(',')).split(',');
const launch = {chromium: () => chromium.launch(), firefox: () => firefox.launch()};
const types = {
  '.html': 'text/html', '.js': 'text/javascript', '.mjs': 'text/javascript', '.json': 'application/json',
  '.wasm': 'application/wasm', '.gz': 'application/gzip', '.css': 'text/css', '.svg': 'image/svg+xml',
  '.png': 'image/png', '.jpg': 'image/jpeg', '.glb': 'model/gltf-binary', '.bin': 'application/octet-stream',
};

/** Serve a built site folder as GitHub Pages does, under /rumoca/. */
async function serve(folder) {
  const root = resolve(folder);
  const server = createServer(async (request, response) => {
    const path = decodeURIComponent(new URL(request.url, 'http://local').pathname);
    if (!path.startsWith('/rumoca/')) return response.writeHead(404).end();
    let file = normalize(join(root, path.slice('/rumoca/'.length)));
    if (file !== root && !file.startsWith(root + sep)) return response.writeHead(403).end();
    try {
      if ((await stat(file)).isDirectory()) file = join(file, 'index.html');
      await stat(file);
    } catch {
      return response.writeHead(404).end();
    }
    response.writeHead(200, {'content-type': types[extname(file)] ?? 'application/octet-stream'});
    createReadStream(file).pipe(response);
  });
  await new Promise(done => server.listen(0, '127.0.0.1', done));
  return {server, site: `http://127.0.0.1:${server.address().port}/rumoca/`};
}

async function visit(context, page, label) {
  const tab = await context.newPage();
  const errors = [];
  tab.on('pageerror', error => errors.push(error.message.slice(0, 300)));
  tab.on('console', message => message.type() === 'error' && errors.push(message.text().slice(0, 300)));
  await tab.goto(page, {waitUntil: 'load', timeout: bound});
  // The site's service worker answers the models' requests: wait until it controls the page.
  await tab.waitForFunction(() => navigator.serviceWorker?.controller, undefined, {timeout: bound}).catch(() => {});
  const controller = await tab.evaluate(() => navigator.serviceWorker?.controller?.scriptURL ?? null);
  const results = {};
  for (const world of worlds) {
    results[world] = await tab.evaluate(async ([world, bound]) => {
      const abort = new AbortController();
      const started = performance.now();
      const raceCourse = world.startsWith('race-');
      const mode = raceCourse ? world.slice(5) : world;
      const opening = ['city', 'indianapolis', 'purdue-airport'].includes(mode)
        ? import(new URL('worlds/city/runtime.mjs', location.href).href).then(async city => {
          const {session} = await city.openRuntime(mode);
          try {
            session.step(0.02);
          } finally {
            session.free();
          }
        })
        : import(new URL('world-view.mjs', location.href).href).then(view =>
          view.openWorld(mode, 0.45, 0, 1, {signal: abort.signal, raceCourse}));
      const outcome = await Promise.race([
        opening.then(() => 'open', error => `error: ${error?.message ?? error}`),
        new Promise(done => setTimeout(() => done('timeout'), bound)),
      ]);
      abort.abort(Error('smoke done'));
      return {outcome, seconds: Math.round(performance.now() - started) / 1000};
    }, [world, bound]);
  }
  await tab.close();
  return {label, controller, results, errors: errors.slice(0, 8)};
}

const local = /^https?:\/\//.test(target) ? undefined : await serve(target);
const site = (local?.site ?? target).replace(/\/?$/, '/');
let failed = false;
try {
  for (const engine of engines) {
    const browser = await launch[engine]();
    try {
      const context = await browser.newContext();
      for (const label of ['fresh', 'returning']) {
        const seen = await visit(context, new URL('sim/ocean.html', site).href, label);
        const bad = Object.entries(seen.results).filter(([, result]) => result.outcome !== 'open');
        failed ||= bad.length > 0;
        console.log(JSON.stringify({engine, version: browser.version(), ...seen}));
        for (const [world, result] of bad) {
          console.error(`::error::${engine} (${label}): the ${world} world did not open: ${result.outcome}`);
        }
      }
    } finally {
      await browser.close();
    }
  }
} finally {
  local?.server.close();
}
process.exit(failed ? 1 : 0);
