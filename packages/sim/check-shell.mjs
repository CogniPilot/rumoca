import assert from 'node:assert/strict';
import {readdir, readFile} from 'node:fs/promises';
import {join, resolve, sep} from 'node:path';
import {fileURLToPath} from 'node:url';

// The viewer files in this package: each came from the pinned Ocean Web
// checkout unchanged, and the server serves it from here and nowhere else.
const [viewerPath, trial] = process.argv.slice(2);
if (!viewerPath || !trial) throw new Error('Usage: node packages/sim/check-shell.mjs OCEAN_CHECKOUT SIM_URL');
const shell = fileURLToPath(new URL('./viewer', import.meta.url));
const pinned = join(resolve(viewerPath), 'viewer');
const base = new URL(trial);
const moved = (await readdir(shell, {recursive: true, withFileTypes: true}))
  .filter(entry => entry.isFile())
  .map(entry => join(entry.parentPath, entry.name).slice(shell.length + 1).split(sep).join('/'))
  .sort();
assert.ok(moved.length > 0, 'the package holds viewer files');

// The one edit made in the move: the name of the application in a message.
const renamed = new Map([['fleet-repository-catalog.mjs', text => text.replace('an Ocean Web', 'a Rumoca Sim')]]);

async function served(path) {
  const response = await fetch(new URL(path, base));
  assert.ok(response.ok, path + ' returned ' + response.status);
  return {source: response.headers.get('x-sim-source'), bytes: Buffer.from(await response.arrayBuffer())};
}

for (const path of moved) {
  const here = await readFile(join(shell, path));
  const there = await readFile(join(pinned, path)).catch(() => null);
  assert.ok(there, path + ' came from the pinned checkout');
  const rename = renamed.get(path);
  const expected = rename ? Buffer.from(rename(there.toString('utf8'))) : there;
  assert.ok(here.equals(expected), path + ' is unchanged from the pinned checkout');
  const response = await served(path);
  assert.equal(response.source, 'sim', path + ' is served from this package');
  assert.ok(response.bytes.equals(here), path + ' is served as stored');
}
for (const path of ['index.html', 'sailing-live.mjs', 'fleet-menu.mjs']) {
  assert.ok(!moved.includes(path), path + ' has not moved');
  assert.equal((await served(path)).source, 'ocean-web', path + ' is served from the pinned checkout');
}
assert.equal((await served('setup.mjs')).source, 'sim');
console.log('Shell passed: ' + moved.length + ' viewer files are unchanged from the pin and served only from this package.');
