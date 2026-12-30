import {generateViews} from './build-weather-runtime.mjs';
import {createServer} from 'node:https';
import {createReadStream} from 'node:fs';
import {readFile, stat} from 'node:fs/promises';
import {extname, join, resolve, sep} from 'node:path';
import {parseArgs} from 'node:util';
import {pipeline} from 'node:stream/promises';
import {fileURLToPath} from 'node:url';
import {contentOf, describeSite, siteRootFiles, stagedPack} from './site.mjs';
import {serveGfsWeather} from './gfs-weather.mjs';

const {positionals, values} = parseArgs({
  allowPositionals: true,
  options: {
    host: {type: 'string', default: '127.0.0.1'},
    cert: {type: 'string'},
    key: {type: 'string'},
    // The runtimes built by build-runtime.mjs, published as /sim/runtime/.
    runtime: {type: 'string'},
    // The library MicroDuck's roller runtime, published as /sim/microduck/rollers/.
    microduck: {type: 'string'},
    speech: {type: 'string'}, sessions: {type: 'string'}, 'session-player': {type: 'string'},
    'bevy-hud': {type: 'string'},
    'planet-shaders': {type: 'string'},
    scene: {type: 'string'},
    // CI unpacks the same generated Modelica files used by the static build,
    // the exported scenes among them: no generator runs here.
    'prebuilt-views': {type: 'boolean'},
    'actor-studio': {type: 'string'},
    // A staged world pack, WORLD=FOLDER, published as /sim/WORLD/ (site.mjs).
    pack: {type: 'string', multiple: true, default: []},
  },
});
const [viewerPath, libraryPath, pagesPath] = positionals;
const {host, cert, key} = values;
const tls = cert && key ? {cert: await readFile(cert), key: await readFile(key)} : undefined;
if (!viewerPath || !libraryPath || !pagesPath || !values.runtime || !values.microduck || !cert || !key) {
  throw new Error('Usage: node packages/lab/serve.mjs OCEAN_CHECKOUT LIBRARY_BUILD GENERATED_FOLDER --runtime RUNTIME_BUILD --microduck MICRODUCK_ROLLERS_BUILD [--pack WORLD=STAGED_FOLDER]... [--actor-studio DIRECTORY] [--speech DIRECTORY] [--scene DIRECTORY] [--host ADDRESS] --cert FILE --key FILE');
}

const library = resolve(libraryPath);
const playground = fileURLToPath(new URL('../playground/', import.meta.url));
await stat(join(library, 'catalog.json'));
if (!values['prebuilt-views']) generateViews();
// What /sim holds, shared with the static build (site.mjs).
const site = await describeSite({ocean: viewerPath, generated: pagesPath, runtime: values.runtime, microduck: values.microduck,
  speech: values.speech, sessions: values.sessions, sessionPlayer: values['session-player'],
  actorStudio: values['actor-studio'], planetShaders: values['planet-shaders'], scene: values.scene, bevyHud: values['bevy-hud'], packs: values.pack.map(stagedPack),
  prebuiltViews: values['prebuilt-views']});

const types = {
  '.webmanifest': 'application/manifest+json', '.css': 'text/css', '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8',
  '.mjs': 'text/javascript; charset=utf-8', '.json': 'application/json', '.mo': 'text/plain; charset=utf-8',
  '.wasm': 'application/wasm', '.svg': 'image/svg+xml', '.png': 'image/png', '.webp': 'image/webp',
  '.wav': 'audio/wav', '.jpg': 'image/jpeg', '.mp3': 'audio/mpeg', '.opus': 'audio/ogg', '.wav': 'audio/wav',
};

async function sendFile(full, request, response, source) {
  const info = await stat(full).catch(() => null);
  if (!info?.isFile()) return false;
  response.writeHead(200, {
    'Content-Type': types[extname(full)] || 'application/octet-stream', 'Content-Length': info.size, 'X-Sim-Source': source,
  });
  if (request.method === 'HEAD') response.end();
  else await pipeline(createReadStream(full), response);
  return true;
}

async function handle(request, response) {
  if (request.method !== 'GET' && request.method !== 'HEAD') {
    response.writeHead(405, {Allow: 'GET, HEAD'}).end();
    return;
  }
  const url = new URL(request.url, 'https://localhost');
  if (url.pathname === '/sim/weather/gfs') return await serveGfsWeather(request, response, url);
  if (url.pathname === '/' || url.pathname === '/sim' || url.pathname === '/library') {
    response.writeHead(302, {Location: (url.pathname.startsWith('/library') ? '/library/' : '/sim/') + url.search}).end();
    return;
  }
  // The gzip loader that fw/ and sitl/'s workers import, at the site's root as
  // on Pages (with the site's worker). Here the modules are served plain, and
  // the loader passes them through.
  const rootFile = siteRootFiles.find(file => url.pathname === '/' + file);
  if (rootFile && await sendFile(join(playground, rootFile), request, response, 'playground')) return;
  if (url.pathname.startsWith('/library/')) {
    const file = decodeURIComponent(url.pathname.slice(9)) || 'index.html';
    const full = resolve(library, file);
    if (full.startsWith(library + sep) && await sendFile(full, request, response, 'library')) return;
  }
  if (url.pathname.startsWith('/sim/')) {
    const path = decodeURIComponent(url.pathname.slice(5));
    const entry = site.entry(path);
    if (entry?.file) {
      if (await sendFile(entry.file, request, response, entry.source)) return;
      throw new Error('A file of /sim could not be read: ' + path);
    }
    if (entry) {
      response.writeHead(200, {'Content-Type': types[extname(path) || '.html'] || 'application/octet-stream', 'X-Sim-Source': entry.source})
        .end(request.method === 'HEAD' ? undefined : await contentOf(entry));
      return;
    }
  }
  response.writeHead(404).end('File not found');
}

const port = Number(process.env.PORT ?? '4173');
const listener = (request, response) => {
  void handle(request, response).catch(error => {
    console.error(error.message);
    if (!response.headersSent) response.writeHead(502).end('The local trial could not load this resource.');
    else response.destroy(error);
  });
};
const server = createServer(tls, listener);
server.listen(port, host, () => {
  console.log('Open https://' + host + ':' + port + '/sim/');
  console.log('Site version ' + site.version);
});
