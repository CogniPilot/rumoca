import {createServer} from 'node:http';
import {createReadStream, existsSync} from 'node:fs';
import {spawn} from 'node:child_process';
import {pipeline} from 'node:stream/promises';
import {createGzip} from 'node:zlib';
import {movingCompany} from './moving-company.mjs';
import {readFile, stat} from 'node:fs/promises';
import {extname, join, resolve, sep} from 'node:path';
import {createInterface} from 'node:readline';
import {fileURLToPath} from 'node:url';
import {parseArgs} from 'node:util';
import {validWalkingSupport} from './viewer/agibot-contact.mjs';
import {serveGfsWeather} from './gfs-weather.mjs';
import {astronomyFiles, cityPage, oceanContacts, published, stagedPacks, starterPage, versioned, withVersion} from './site.mjs';
import {modelMetadata} from '../../infra/modelica_models/model-metadata.mjs';
import {generateViews} from './build-weather-runtime.mjs';

const {positionals: [inputPath, previewPath], values: {port, staged, 'agibot-runner': agibotRunner,
  'modelica-shader': modelicaShader, 'modelica-ocean-shader': modelicaOceanShader,
  'modelica-vertex-shader': modelicaVertexShader, 'modelica-ray-shader': modelicaRayShader, 'bevy-hud': bevyHudPath}} = parseArgs({
  allowPositionals: true,
  options: {staged: {type: 'boolean'}, port: {type: 'string', default: '4184'}, 'agibot-runner': {type: 'string'},
    'modelica-shader': {type: 'string'}, 'modelica-ocean-shader': {type: 'string'},
    'modelica-vertex-shader': {type: 'string'}, 'modelica-ray-shader': {type: 'string'},
    'bevy-hud': {type: 'string'}},
});
if (!inputPath || !previewPath) throw new Error('Usage: node packages/lab/serve-ocean-preview.mjs SIM_INPUTS_OR_SITE PREVIEW_DATA [--staged] [--port NUMBER] [--agibot-runner EXECUTABLE] [--modelica-shader FILE] [--modelica-ocean-shader FILE] [--modelica-vertex-shader FILE] [--modelica-ray-shader FILE] [--bevy-hud DIRECTORY]');

if (!staged) generateViews();
const viewer = fileURLToPath(new URL('./viewer/', import.meta.url));
const playground = fileURLToPath(new URL('../playground/', import.meta.url));
const agibot = fileURLToPath(new URL('../../modelica/packs/RumPakStd/Entities/AgibotA3Ultra/Resources/', import.meta.url));
const content = fileURLToPath(new URL('../../modelica/packs/RumPakStd/', import.meta.url));
const audio = fileURLToPath(new URL('../../modelica/packs/RumPakStd/Resources/Audio/', import.meta.url));
const input = resolve(inputPath), preview = resolve(previewPath);
const generated = join(input, 'generated'), ocean = join(input, 'ocean_web/viewer');
const version = Date.now().toString(16);
const shaderFile = modelicaShader && resolve(modelicaShader);
const shaderInfo = shaderFile && await stat(shaderFile);
if (shaderInfo && !shaderInfo.isFile()) throw new Error('The Modelica shader path must be a file.');
const oceanShaderFile = modelicaOceanShader && resolve(modelicaOceanShader);
const oceanShaderInfo = oceanShaderFile && await stat(oceanShaderFile);
if (oceanShaderInfo && !oceanShaderInfo.isFile()) throw new Error('The Modelica Ocean shader path must be a file.');
const vertexShaderFile = modelicaVertexShader && resolve(modelicaVertexShader);
const vertexShaderInfo = vertexShaderFile && await stat(vertexShaderFile);
if (vertexShaderInfo && !vertexShaderInfo.isFile()) throw new Error('The Modelica vertex shader path must be a file.');
const rayShaderFile = modelicaRayShader && resolve(modelicaRayShader);
const rayShaderInfo = rayShaderFile && await stat(rayShaderFile);
if (rayShaderInfo && !rayShaderInfo.isFile()) throw new Error('The Modelica ray shader path must be a file.');
const bevyHud = bevyHudPath && resolve(bevyHudPath);
if (bevyHud && (!await fileIn(bevyHud, 'bevy_hud.js') || !await fileIn(bevyHud, 'bevy_hud_bg.wasm')))
  throw new Error('The Bevy HUD directory must contain bevy_hud.js and bevy_hud_bg.wasm.');
const previewAddress = agibotRunner ? '/sim/?control=agibot' : '/sim/?control=microduck&agibot=1';
const mime = {'.html':'text/html; charset=utf-8','.css':'text/css','.mjs':'text/javascript','.js':'text/javascript',
  '.json':'application/json','.xml':'application/xml','.wasm':'application/wasm','.svg':'image/svg+xml',
  '.png':'image/png','.jpg':'image/jpeg','.webp':'image/webp','.glb':'model/gltf-binary','.mp3':'audio/mpeg','.opus':'audio/ogg','.wav':'audio/wav',
  '.wgsl':'text/plain; charset=utf-8'};

async function fileIn(root, path) {
  const file = resolve(root, path);
  if (!file.startsWith(resolve(root) + sep)) return null;
  const info = await stat(file).catch(() => null);
  return info?.isFile() ? {file, size: info.size} : null;
}

let scenesReady = false;
function prepareScene(folder, name, standalone) {
  if (scenesReady) return;
  const metadata = modelMetadata(folder, standalone ? standalone + '.json' : 'model.json');
  const source = join(folder, 'Resources/Source', standalone, name.slice(0, -4) + '.blend');
  if (metadata.matchAsset !== name && !existsSync(source)) return;
  generateViews(undefined, {meshesOnly:true});
  scenesReady = true;
}

async function entry(path) {
  if (bevyHud && path.startsWith('/sim/assets/bevy-hud/'))
    return fileIn(bevyHud, path.slice('/sim/assets/bevy-hud/'.length));
  if (path === '/sim/assets/modelica-render/OceanView.wgsl' && oceanShaderInfo)
    return {file: oceanShaderFile, size: oceanShaderInfo.size};
  if (path === '/sim/assets/modelica-render/viewport-vertex.wgsl' && vertexShaderInfo)
    return {file: vertexShaderFile, size: vertexShaderInfo.size};
  if (path === '/sim/assets/modelica-render/ray-triangle.wgsl' && rayShaderInfo)
    return {file: rayShaderFile, size: rayShaderInfo.size};
  if (/^\/sim\/assets\/modelica-render\/(?:weather|deck)\.wasm$/.test(path))
    return fileIn(preview, path.slice('/sim/assets/'.length));
  if (path === '/sim/assets/modelica-render/surface.wgsl' && shaderInfo)
    return {file: shaderFile, size: shaderInfo.size};
  if (/^\/sim\/assets\/modelica-render\/[A-Za-z0-9_-]+\.wgsl$/.test(path))
    return fileIn(join(viewer, '../generated/shaders'), path.slice('/sim/assets/modelica-render/'.length));
  if (path.startsWith('/sim/agibot-preview/')) {
    const relative = path.slice('/sim/agibot-preview/'.length);
    if (relative === 'scene.json' || relative === 'poses.json') return fileIn(preview, relative);
    if (relative === 'presentation.json') return fileIn(agibot, relative);
    if (relative === 'LICENSE.txt') return fileIn(join(preview, 'vendor'), relative);
    if (relative.startsWith('meshes/')) return fileIn(join(preview, 'vendor/a3_ultra_p1d0'), relative);
    return null;
  }
  if (path === '/wasm-gzip.js' || path === '/coi-serviceworker.js') return fileIn(playground, path.slice(1));
  if (path.startsWith('/sim/assets/astronomy/')) {
    const name = path.slice('/sim/assets/astronomy/'.length);
    return astronomyFiles.includes(name) ? fileIn(join(content, 'Resources/Astronomy'), name) : null;
  }
  if (path.startsWith('/library/audio/')) return fileIn(audio, path.slice('/library/audio/'.length));
  const modelAsset = /^\/library\/models\/(Worlds|Entities)\.(\w+)(\.\w+)?\/((?:audio\/)?[^/]+)$/.exec(path);
  if (modelAsset) {
    const [, kind, model, entry, name] = modelAsset;
    const standalone = entry ? '' : model;
    const folder = join(content, kind, entry ? model : '');
    if (name.startsWith('audio/')) return fileIn(join(folder, 'Resources/Audio'), name.slice(6));
    if (name === 'model.json') return fileIn(folder, standalone ? standalone + '.json' : name);
    const source = join(folder, 'Resources/Visualization', standalone);
    // The published library packs GLBs. Serve the same byte format directly
    // from an editable checkout without a second set of files on disk.
    if (name.endsWith('.glb.gz')) {
      const filename = name.slice(0, -3);
      let asset = await fileIn(source, filename);
      if (!asset) {
        prepareScene(folder, filename, standalone);
        asset = await fileIn(source, filename);
      }
      return asset && {...asset, pack: true};
    }
    return fileIn(source, name);
  }
  if (!path.startsWith('/sim/')) return null;
  const relative = path.slice('/sim/'.length) || 'index.html';
  if (relative === 'spawn-pack.json') return fileIn(content, relative);
  if (relative.startsWith('actor-studio/')) return fileIn(preview, relative);
  if (!published(relative)) return null;
  const rollerPath = 'microduck/rollers/';
  if (relative.startsWith(rollerPath)) {
    const runtime = join(preview, 'microduck-runtime');
    if (await fileIn(runtime, 'manifest.json')) return fileIn(runtime, relative.slice(rollerPath.length));
  }
  const candidate = relative.endsWith('/') ? relative + 'index.html' : relative;
  return await fileIn(viewer, candidate) ?? await fileIn(generated, candidate) ?? await fileIn(ocean, candidate);
}

const walkingCommands = new Set(['idle', 'forward', 'backward', 'left', 'right', 'reset']);
let walkingProcess;
let walkingResponse;

function openWalkingProcess() {
  const process = spawn(resolve(agibotRunner), [join(preview, 'sonic-policy')], {stdio: ['pipe', 'pipe', 'inherit']});
  const abandon = () => {
    if (walkingProcess !== process) return;
    walkingProcess = undefined;
    walkingResponse?.writeHead(502).end('AgiBot policy process stopped');
    walkingResponse = undefined;
  };
  process.once('exit', abandon);
  process.once('error', abandon);
  process.stdin.on('error', abandon);
  createInterface({input: process.stdout}).on('line', line => {
    if (walkingProcess !== process || !walkingResponse || !line.startsWith('@{')) return;
    walkingResponse.writeHead(200, {'Content-Type': 'application/json', 'Cache-Control': 'no-store'}).end(line.slice(1));
    walkingResponse = undefined;
  });
  return process;
}

async function walkAgibot(request, response, command) {
  if (!agibotRunner) return response.writeHead(404).end('AgiBot policy runtime unavailable');
  if (request.method !== 'POST') return response.writeHead(405).end();
  if (request.headers['sec-fetch-site'] === 'cross-site') return response.writeHead(403).end();
  if (!walkingCommands.has(command)) return response.writeHead(400).end('Invalid AgiBot command');
  const chunks = [];
  let length = 0;
  for await (const chunk of request) {
    length += chunk.length;
    if (length > 8192) return response.writeHead(413).end('AgiBot contact sample is too large');
    chunks.push(chunk);
  }
  let support = [];
  if (length) {
    try { support = JSON.parse(Buffer.concat(chunks).toString()); }
    catch { return response.writeHead(400).end('Invalid AgiBot contact sample'); }
    if (!validWalkingSupport(support)) {
      return response.writeHead(400).end('Invalid AgiBot contact sample');
    }
  }
  const query = new URL(request.url, 'http://localhost').searchParams;
  const wind = ['windX', 'windY', 'windZ'].map(key => Number(query.get(key) ?? 0));
  if (wind.some(v => !Number.isFinite(v) || Math.abs(v) > 150)) return response.writeHead(400).end('Invalid wind');
  if (walkingResponse) return response.writeHead(503).end('AgiBot is processing a step');
  walkingResponse = response;
  walkingProcess ??= openWalkingProcess();
  walkingProcess.stdin.write([command, ...support, 'wind', ...wind].join(' ') + '\n');
}

function assetHeaders(asset) {
  return {'Content-Type': mime[extname(asset.file)] ?? 'application/octet-stream',
    'Cross-Origin-Opener-Policy': 'same-origin', 'Cross-Origin-Embedder-Policy': 'require-corp',
    'Cache-Control': 'no-store'};
}

async function serveStaged(path, request, response) {
  const relative = path.slice(1) + (path.endsWith('/') ? 'index.html' : '');
  const asset = await fileIn(input, relative);
  if (!asset) return response.writeHead(404).end('Preview resource unavailable');
  const headers = assetHeaders(asset);
  if (agibotRunner && ['sim/city.html', 'sim/ocean.html'].includes(relative)) {
    const page = await readFile(asset.file, 'utf8');
    response.writeHead(200, headers);
    return response.end(request.method === 'HEAD' ? undefined :
      page.replace('<body', '<body data-agibot-walking="true"'));
  }
  return sendFile(asset, headers, request, response);
}

function sendFile(asset, headers, request, response) {
  response.writeHead(200, {...headers, 'Content-Length': asset.size});
  if (request.method === 'HEAD') response.end();
  else createReadStream(asset.file).pipe(response);
}

const server = createServer(async (request, response) => {
  try {
    const url = new URL(request.url, 'http://localhost');
    const path = decodeURIComponent(url.pathname);
    if (path === '/sim/agibot-preview/walk') return await walkAgibot(request, response, url.searchParams.get('command'));
    if (path === '/' || path === '/sim') return response.writeHead(302, {Location: '/sim/' + url.search}).end();
    if (request.method !== 'GET' && request.method !== 'HEAD') return response.writeHead(405).end();
    if (path === '/sim/weather/gfs') return await serveGfsWeather(request, response, url);
    if (staged) return await serveStaged(path, request, response);
    if (path === '/sim/ocean-contacts.json') {
      const data = await oceanContacts(ocean);
      response.writeHead(200, {'Content-Type': mime['.json'], 'Cache-Control': 'no-store'});
      return response.end(request.method === 'HEAD' ? undefined : data);
    }
    if (path === '/sim/moving-company.json') {
      const data = await movingCompany();
      response.writeHead(200, {'Content-Type': mime['.json'], 'Cache-Control': 'no-store'});
      return response.end(request.method === 'HEAD' ? undefined : JSON.stringify(data));
    }
    const gui = bevyHud ? ' data-bevy-hud="true"' : '';
    const renderer = shaderFile ? ' data-modelica-renderer="true"' : '';
    if (/^\/sim\/(city|empty|indianapolis|purdue-airport)\.html$/.test(path)) {
      const world = path.slice('/sim/'.length, -'.html'.length);
      const walking = world === 'city' && agibotRunner ? ' data-agibot-walking="true"' : '';
      const empty = world === 'empty' && vertexShaderFile ? ' data-modelica-empty="true"' : '';
      const ray = world === 'purdue-airport' && shaderFile && oceanShaderFile && rayShaderFile
        ? ' data-modelica-ray="true"' : '';
      const page = (await cityPage(viewer, world)).replace(`<body data-world="${world}">`, `<body data-world="${world}"${walking}${renderer}${gui}${empty}${ray}>`);
      response.writeHead(200, {'Content-Type': mime['.html'], 'Cache-Control':'no-store',
        'Cross-Origin-Opener-Policy':'same-origin','Cross-Origin-Embedder-Policy':'require-corp'});
      return response.end(request.method === 'HEAD' ? undefined : withVersion(world + '.html', page, version));
    }
    if (path === '/sim/' + stagedPacks) {
      const coastal = await fileIn(generated, 'coastal-drive/pack.json');
      response.writeHead(200, {'Content-Type': mime['.json'], 'Cache-Control': 'no-store'});
      return response.end(request.method === 'HEAD' ? undefined : JSON.stringify(coastal ? ['coastal-drive'] : []));
    }
    if (path === '/sim/' || path === '/sim/index.html') {
      response.writeHead(200, {'Content-Type':mime['.html'], 'Cache-Control':'no-store'});
      return response.end(request.method === 'HEAD' ? undefined : withVersion('index.html', await starterPage({actorStudio:await fileIn(preview, 'actor-studio/world-actor.mjs')}), version));
    }
    const asset = await entry(path === '/sim/ocean.html' ? '/sim/index.html' : path);
    if (!asset) return response.writeHead(404).end('Preview resource unavailable');
    const headers = assetHeaders(asset);
    if (asset.pack) {
      response.writeHead(200, {...headers, 'Content-Type': 'application/gzip'});
      if (request.method === 'HEAD') return response.end();
      return await pipeline(createReadStream(asset.file), createGzip({level: 1}), response);
    }
    if (path === '/sim/ocean.html') {
      const walking = agibotRunner ? ' data-agibot-walking="true"' : '';
      const oceanRenderer = shaderFile && oceanShaderFile ? ' data-modelica-ocean="true"' : '';
      const ray = oceanRenderer && rayShaderFile ? ' data-modelica-ray="true"' : '';
      const page = (await readFile(asset.file, 'utf8')).replace('<body>', `<body data-default-runtime="world"${walking}${renderer}${gui}${oceanRenderer}${ray}>`);
      return response.writeHead(200, headers).end(request.method === 'HEAD' ? undefined : withVersion('ocean.html', page, version));
    }
    const relative = path.slice('/sim/'.length);
    if (path.startsWith('/sim/') && versioned(relative)) {
      const source = withVersion(relative, await readFile(asset.file, 'utf8'), version);
      return response.writeHead(200, headers).end(request.method === 'HEAD' ? undefined : source);
    }
    sendFile(asset, headers, request, response);
  } catch (error) {
    if (!response.headersSent) response.writeHead(500).end(error.message);
    else response.destroy(error);
  }
});

server.on('close', () => walkingProcess?.kill());
server.listen(Number(port), '127.0.0.1', () => console.log(`Ocean preview at http://127.0.0.1:${port}${previewAddress}`));
