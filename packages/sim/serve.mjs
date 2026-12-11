import {createServer} from 'node:https';
import {createReadStream} from 'node:fs';
import {readFile, stat} from 'node:fs/promises';
import {extname, join, resolve, sep} from 'node:path';
import {Readable} from 'node:stream';
import {parseArgs} from 'node:util';
import {pipeline} from 'node:stream/promises';
import {describeSite, generatedRoots} from './site.mjs';

const remoteAssets = new URL('https://cognipilot.github.io/ocean_web/');
const {positionals, values} = parseArgs({
  allowPositionals: true,
  options: {
    host: {type: 'string', default: '127.0.0.1'},
    cert: {type: 'string'},
    key: {type: 'string'},
  },
});
const [viewerPath, libraryPath, pagesPath] = positionals;
const {host, cert, key} = values;
const tls = cert && key ? {cert: await readFile(cert), key: await readFile(key)} : undefined;
if (!viewerPath || !libraryPath || !cert || !key) {
  throw new Error('Usage: node packages/sim/serve.mjs OCEAN_CHECKOUT LIBRARY_BUILD [OCEAN_PAGES_BUILD] [--host ADDRESS] --cert FILE --key FILE');
}

const library = resolve(libraryPath);
await stat(join(library, 'catalog.json'));
// What /sim holds, shared with the static build (site.mjs).
const site = await describeSite({ocean: viewerPath, generated: pagesPath});

const types = {
  '.webmanifest': 'application/manifest+json', '.css': 'text/css', '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8',
  '.mjs': 'text/javascript; charset=utf-8', '.json': 'application/json', '.mo': 'text/plain; charset=utf-8',
  '.wasm': 'application/wasm', '.svg': 'image/svg+xml', '.png': 'image/png', '.webp': 'image/webp',
  '.jpg': 'image/jpeg', '.mp3': 'audio/mpeg', '.wav': 'audio/wav',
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
      response.writeHead(200, {'Content-Type': types[extname(path) || '.html'], 'X-Sim-Source': entry.source})
        .end(request.method === 'HEAD' ? undefined : await entry.text());
      return;
    }
    // Without a local copy, Ocean Web's generated folders come from its published site.
    if (!site.hasGenerated && generatedRoots.includes(path.split('/')[0]) && await remote(path, request, response)) return;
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
  console.log(site.hasGenerated ? 'Generated folders: ' + resolve(pagesPath) : 'Generated folders: Ocean Web’s published site');
});
