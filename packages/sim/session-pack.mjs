// Publish the same immutable session images consumed by the native launcher.
import {createHash} from 'node:crypto';
import {createReadStream} from 'node:fs';
import {readdir, readFile, stat} from 'node:fs/promises';
import {join, resolve} from 'node:path';

async function fileDigest(path) {
  const h = createHash('sha256');
  for await (const chunk of createReadStream(path)) h.update(chunk);
  return h.digest('hex');
}

async function manifest(folder, file) {
  const {scene, panel, ...entry} = JSON.parse(await readFile(join(folder,file),'utf8'));
  entry.hasControls ??= panel != null;
  if (typeof entry.hasControls !== 'boolean' || entry.schema !== 1 || typeof scene !== 'string' ||
      createHash('sha256').update(scene).digest('hex') + '.json' !== file ||
      !/^[a-f0-9]{64}$/.test(entry.sha256) ||
      ![entry.entity,entry.world,entry.spawn].every(s => typeof s === 'string' && s.length) ||
      entry.positionEnu?.length !== 3 || !entry.positionEnu.every(Number.isFinite) ||
      !Number.isFinite(entry.heading) || typeof entry.preset !== 'boolean' ||
      !Array.isArray(entry.links) || !entry.links.every(s => typeof s === 'string')) {
    throw Error('Invalid session manifest ' + file);
  }
  return entry;
}

export async function addSessions(add, folder, player) {
  if (!folder && !player) return;
  if (!folder || !player) throw Error('Supply --sessions and --session-player together.');
  const names = ['rumoca_view.js', 'rumoca_view_bg.wasm'];
  const runtime = createHash('sha256');
  for (const name of names) runtime.update(await fileDigest(resolve(player,name)));
  const version = runtime.digest('hex').slice(0,16);
  for (const name of names) add('sessions/' + version + '/' + name, {source:'sim', file:resolve(player,name)});

  const entries = new Map();
  for (const name of (await readdir(folder)).sort()) {
    if (!/^[a-f0-9]{64}\.json$/.test(name)) continue;
    const session = await manifest(folder,name);
    const key = [session.world,session.entity,session.spawn].join('/');
    if (entries.has(key)) throw Error('Multiple prepared sessions for ' + key);
    const image = session.sha256 + '.rumsim', file = resolve(folder,image);
    if (await fileDigest(file) !== session.sha256) throw Error('Damaged session for ' + key);
    add('sessions/' + image, {source:'sim', file});
    entries.set(key, {...session, bytes:(await stat(file)).size});
  }
  if (!entries.size) throw Error('No prepared placements in ' + folder);
  const index = JSON.stringify({version, placements:[...entries.values()]});
  add('sessions/index.json', {source:'sim', text:() => index});
}
