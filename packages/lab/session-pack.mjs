// Publish the same immutable session images consumed by the native launcher.
import {createHash} from 'node:crypto';
import {createReadStream} from 'node:fs';
import {mkdir, readdir, readFile, rename, stat, writeFile} from 'node:fs/promises';
import {pathToFileURL} from 'node:url';
import {gzipSync} from 'node:zlib';
import {join, resolve} from 'node:path';

async function fileDigest(path) {
  const h = createHash('sha256');
  for await (const chunk of createReadStream(path)) h.update(chunk);
  return h.digest('hex');
}

function validFidelity(f) {
  return f === undefined || (f && typeof f.id === 'string' && /^[a-z][a-z0-9-]*$/.test(f.id)
    && f.id !== 'full' && typeof f.label === 'string' && f.label.trim()
    && (f.detail === undefined || typeof f.detail === 'string'));
}

function placementKey(entry) {
  return [entry.world,entry.entity,entry.spawn].join('/');
}

export function sessionKey(entry) {
  const base = placementKey(entry);
  return entry.fidelity ? base + '/' + entry.fidelity.id : base;
}

export function matchesSession(pattern, session) {
  return pattern.test(sessionKey(session)) || (session.fidelity && pattern.test(placementKey(session)));
}

async function manifest(folder, file) {
  const {scene, panel, ...entry} = JSON.parse(await readFile(join(folder,file),'utf8'));
  entry.hasControls ??= panel != null;
  if (typeof entry.hasControls !== 'boolean' || entry.schema !== 1 || typeof scene !== 'string' ||
      !/^[a-f0-9]{64}$/.test(entry.sha256) ||
      ![entry.entity,entry.world,entry.spawn].every(s => typeof s === 'string' && s.length) ||
      entry.positionEnu?.length !== 3 || !entry.positionEnu.every(Number.isFinite) ||
      !Number.isFinite(entry.heading) || typeof entry.preset !== 'boolean' ||
      !Array.isArray(entry.links) || !entry.links.every(s => typeof s === 'string')) {
    throw Error('Invalid session manifest ' + file);
  }
  if (!validFidelity(entry.fidelity)) throw Error('Invalid model fidelity in ' + file);
  // Match native placement filenames and still accept older scene-only manifests.
  const identity = JSON.stringify([entry.world,entry.entity,entry.spawn,entry.fidelity?.id ?? null,scene]);
  const filename = text => createHash('sha256').update(text).digest('hex') + '.json';
  if (file !== filename(identity) && file !== filename(scene)) throw Error('Invalid session manifest ' + file);
  if (entry.browser !== undefined) throw Error('Browser programs must be paired by the session packer.');
  return {...entry,scene};
}

const names = ['rumoca_lab.js', 'rumoca_lab_bg.wasm'];

async function runtimeVersion(player) {
  const runtime = createHash('sha256');
  for (const name of names) runtime.update(await fileDigest(resolve(player,name)));
  return runtime.digest('hex').slice(0,16);
}

// The native scene remains portable. Only a matching Wasm backend can replay
// its optional inventory of emitted programs.
export async function prepareBrowser(folder, player, pattern) {
  if (!folder || !player) throw Error('Supply --sessions and --session-player together.');
  const match = new RegExp(pattern);
  const version = await runtimeVersion(player);
  const {default:init, Player} = await import(pathToFileURL(resolve(player,names[0])));
  await init({module_or_path:await readFile(resolve(player,names[1]))});
  const cache = resolve(folder, '.browser', version);
  await mkdir(cache, {recursive:true});
  let count = 0;
  for (const name of (await readdir(folder)).sort()) {
    if (!/^[a-f0-9]{64}\.json$/.test(name)) continue;
    const entry = await manifest(folder,name);
    const key = sessionKey(entry);
    if (!matchesSession(match, entry)) continue;
    count++;
    const path = resolve(cache,entry.sha256 + '.programs');
    if (await cachedDigest(path)) continue;
    const bytes = await readFile(resolve(folder,entry.sha256 + '.rumsim'));
    if (createHash('sha256').update(bytes).digest('hex') !== entry.sha256) throw Error('Damaged session for ' + key);
    const archive = gzipSync(Player.precompile(bytes), {level:3});
    const part = path + '.' + process.pid + '.tmp';
    const sha256 = createHash('sha256').update(archive).digest('hex');
    await writeFile(part,archive);
    await writeFile(part + '.sha256',sha256);
    await rename(part,path);
    await rename(part + '.sha256',path + '.sha256');
    console.log('Prepared ' + key + ' (' + archive.length + ' bytes)');
  }
  if (!count) throw Error('No sessions match --precompile ' + pattern);
}

// A missing, interrupted or corrupted optional cache entry falls back to
// the native image. Never assign a new public digest to corrupted bytes.
async function cachedDigest(file) {
  try {
    const expected = await readFile(file + '.sha256','utf8');
    if (/^[a-f0-9]{64}$/.test(expected) && expected === await fileDigest(file)) return expected;
  } catch (error) {
    if (error.code !== 'ENOENT') throw error;
  }
}

export async function addSessions(add, folder, player) {
  if (!folder && !player) return;
  if (!folder || !player) throw Error('Supply --sessions and --session-player together.');
  const version = await runtimeVersion(player);
  for (const name of names) add('sessions/' + version + '/' + name, {source:'sim', file:resolve(player,name)});

  const entries = new Map();
  for (const name of (await readdir(folder)).sort()) {
    if (!/^[a-f0-9]{64}\.json$/.test(name)) continue;
    const session = await manifest(folder,name);
    const key = sessionKey(session);
    if (entries.has(key)) throw Error('Multiple prepared sessions for ' + key);
    const image = session.sha256 + '.rumsim', file = resolve(folder,image);
    if (await fileDigest(file) !== session.sha256) throw Error('Damaged session for ' + key);
    add('sessions/' + image, {source:'sim', file});
    const product = resolve(folder,'.browser',version,session.sha256 + '.programs');
    const sha256 = await cachedDigest(product);
    if (sha256) {
      session.browser = {sha256,bytes:(await stat(product)).size};
      add('sessions/' + sha256 + '.programs', {source:'sim', file:product});
    }
    entries.set(key, {...session, bytes:(await stat(file)).size});
  }
  if (!entries.size) throw Error('No prepared placements in ' + folder);
  for (const session of entries.values()) {
    if (!session.fidelity) continue;
    const base = entries.get(placementKey(session));
    if (!base || JSON.stringify(base.links) !== JSON.stringify(session.links) ||
        base.heading !== session.heading || !base.positionEnu.every((x,i) => session.positionEnu[i] === x)) {
      throw Error('Model fidelity requires a matching default placement for ' + sessionKey(session));
    }
  }
  const index = JSON.stringify({version, placements:[...entries.values()]});
  add('sessions/index.json', {source:'sim', text:() => index});
}
