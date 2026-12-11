import {createServer} from 'node:https';
import {createReadStream} from 'node:fs';
import {readdir, readFile, stat} from 'node:fs/promises';
import {execFileSync} from 'node:child_process';
import {extname, join, resolve, sep} from 'node:path';
import {fileURLToPath} from 'node:url';
import {Readable} from 'node:stream';
import {parseArgs} from 'node:util';
import {pipeline} from 'node:stream/promises';

const packageDir = fileURLToPath(new URL('.', import.meta.url));
const expectedOcean = 'abbde1a61cb44de3579c8c23f4d504054557f307';
const remoteAssets = new URL('https://cognipilot.github.io/ocean_web/');
const {positionals, values} = parseArgs({
  allowPositionals: true,
  options: {
    host: {type: 'string', default: '127.0.0.1'},
    cert: {type: 'string'},
    key: {type: 'string'},
    runtime: {type: 'string'},
  },
});
const [viewerPath, libraryPath, pagesPath] = positionals;
const {host, cert, key} = values;
// A runtime built by build-runtime.mjs, served at /sim/runtime/.
const runtime = values.runtime ? resolve(values.runtime) : null;
const tls = cert && key ? {cert: await readFile(cert), key: await readFile(key)} : undefined;
if (!viewerPath || !libraryPath || !cert || !key) {
  throw new Error('Usage: node packages/sim/serve.mjs OCEAN_CHECKOUT LIBRARY_BUILD [OCEAN_PAGES_BUILD] [--host ADDRESS] [--runtime RUNTIME_BUILD] --cert FILE --key FILE');
}

const ocean = resolve(viewerPath);
const viewer = join(ocean, 'viewer');
const library = resolve(libraryPath);
const pages = pagesPath ? resolve(pagesPath) : null;
const revision = execFileSync('git', ['-C', ocean, 'rev-parse', 'HEAD'], {encoding: 'utf8'}).trim();
if (revision !== expectedOcean) throw new Error('Check out Ocean Web ' + expectedOcean + '.');
await stat(join(library, 'catalog.json'));
const launchMarkup = await readFile(join(packageDir, 'scenario-controls.html'), 'utf8');

// packages/sim/viewer is /sim/ as served. Each file in it is served from here
// and never from the Ocean Web checkout; every other viewer file is served
// from the checkout and never from here.
const shell = join(packageDir, 'viewer');
const moved = new Set((await readdir(shell, {recursive: true, withFileTypes: true}))
  .filter(entry => entry.isFile())
  .map(entry => join(entry.parentPath, entry.name).slice(shell.length + 1).split(sep).join('/')));

function insert(html, marker, insertion) {
  if (!html.includes(marker)) throw new Error('Ocean viewer markup changed: ' + marker);
  return html.replace(marker, insertion + marker);
}

function rumocaBrand(content) {
  return content.replaceAll(/Ocean Web/gi, 'Rumoca Sim')
    .replaceAll(/ocean_web · ocean robotics/gi, 'Rumoca Sim')
    .replaceAll('Back to ocean_web', 'Back to Rumoca Sim');
}

let index = rumocaBrand(await readFile(join(viewer, 'index.html'), 'utf8'));
index = index.replace('<body>', '<body data-default-runtime="world">');
const controlsEnd = '</details></div>\n<div class="entry-actions">';
const controls = '</details>' + launchMarkup + '</div>\n<div class="entry-actions">';
if (!index.includes(controlsEnd)) throw new Error('Ocean entry controls markup changed.');
index = index.replace(controlsEnd, controls);
index = insert(index, '</head>', '<link rel="stylesheet" href="./setup.css"><link rel="manifest" href="./manifest.webmanifest">');
index = insert(index, '<script type="module" src="sailing-live.mjs', '<script type="module" src="./setup.mjs"></script>');
index = index.replace('name="ocean-electrode-url" content=""', 'name="ocean-electrode-url" content="/sim/electrode/"');

const types = {
  '.webmanifest': 'application/manifest+json', '.css': 'text/css', '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8',
  '.mjs': 'text/javascript; charset=utf-8', '.json': 'application/json', '.mo': 'text/plain; charset=utf-8',
  '.wasm': 'application/wasm', '.svg': 'image/svg+xml', '.png': 'image/png', '.webp': 'image/webp',
  '.jpg': 'image/jpeg', '.mp3': 'audio/mpeg', '.wav': 'audio/wav',
};

function inside(root, file) {
  const full = resolve(root, file);
  return full.startsWith(root + sep) ? full : null;
}

async function sendFile(root, file, request, response, source) {
  const full = inside(root, file);
  if (!full) return false;
  const info = await stat(full).catch(() => null);
  if (!info?.isFile()) return false;
  response.writeHead(200, {
    'Content-Type': types[extname(full)] || 'application/octet-stream', 'Content-Length': info.size, 'X-Sim-Source': source,
  });
  if (request.method === 'HEAD') response.end();
  else await pipeline(createReadStream(full), response);
  return true;
}

const generatedRoots = new Set([
  'world', 'sailing', 'sloop', 'submarine', 'flight', 'motorboat', 'whaler', 'habitat', 'microduck',
  'race-world', 'race-sailing', 'race-sloop', 'race-submarine', 'race-flight', 'race-motorboat',
  'race-whaler', 'race-habitat', 'electrode', 'network-config.json',
]);

async function remote(file, request, response) {
  const url = new URL(remoteAssets);
  url.pathname += file;
  const asset = await fetch(url, {method: request.method, redirect: 'error', signal: AbortSignal.timeout(30000)});
  if (!asset.ok) return false;
  response.writeHead(asset.status, {
    'Content-Type': asset.headers.get('content-type') ?? 'application/octet-stream', 'X-Sim-Source': 'ocean-web-pages',
  });
  if (asset.body) await pipeline(Readable.fromWeb(asset.body), response);
  else response.end();
  return true;
}

async function handle(request, response) {
  if (request.method !== 'GET' && request.method !== 'HEAD') {
    response.writeHead(405, {Allow: 'GET, HEAD'}).end();
    return;
  }
  const url = new URL(request.url, 'https://localhost');
  if (url.pathname === '/' || url.pathname === '/sim' || url.pathname === '/library') {
    response.writeHead(302, {Location: (url.pathname.startsWith('/library') ? '/library/' : '/sim/') + url.search}).end();
    return;
  }
  if (url.pathname === '/sim/' || url.pathname === '/sim/index.html') {
    response.writeHead(200, {'Content-Type': types['.html'], 'X-Sim-Source': 'ocean-web'})
      .end(request.method === 'HEAD' ? undefined : index);
    return;
  }
  if (url.pathname.startsWith('/library/')) {
    const file = decodeURIComponent(url.pathname.slice(9)) || 'index.html';
    if (await sendFile(library, file, request, response, 'library')) return;
  }
  if (url.pathname.startsWith('/sim/')) {
    const path = decodeURIComponent(url.pathname.slice(5));
    // A directory address is its index page.
    const file = path.endsWith('/') ? path + 'index.html' : path;
    if (file.split('/').some(part => part === '..' || part.startsWith('.'))) {
      response.writeHead(404).end();
      return;
    }
    if (runtime && file.startsWith('runtime/')) {
      if (await sendFile(runtime, file.slice(8), request, response, 'runtime')) return;
      response.writeHead(404).end('File not found');
      return;
    }
    if (moved.has(file)) {
      if (await sendFile(shell, file, request, response, 'sim')) return;
      throw new Error('A moved viewer file could not be read: ' + file);
    }
    const brandModules = ['sailing-live.mjs', 'wreck-volume.mjs'];
    if (file.endsWith('.html') || brandModules.includes(file)) {
      const full = inside(viewer, file);
      const info = full && await stat(full).catch(() => null);
      if (info?.isFile()) {
        const content = rumocaBrand(await readFile(full, 'utf8'));
        response.writeHead(200, {'Content-Type': types[extname(file)], 'X-Sim-Source': 'ocean-web'})
          .end(request.method === 'HEAD' ? undefined : content);
        return;
      }
    }
    if (await sendFile(viewer, file, request, response, 'ocean-web')) return;
    if (pages && await sendFile(pages, file, request, response, 'ocean-web-pages')) return;
    if (!pages && generatedRoots.has(file.split('/')[0]) && await remote(file, request, response)) return;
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
  console.log(pages ? 'Component assets: ' + pages : 'Component assets: existing Ocean Web Pages build');
});
