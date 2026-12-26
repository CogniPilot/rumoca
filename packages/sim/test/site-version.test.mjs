// The site's version in module addresses (site.mjs, withVersion): every module
// of this package that a page or module reaches is reached at one address, so a
// browser never loads two copies of it, each with its own state.
import assert from 'node:assert/strict';
import {mkdtemp, readdir, readFile, rm, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join, posix} from 'node:path';
import test from 'node:test';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {cityPage, oceanPage, published, versioned, withVersion} from '../site.mjs';

const viewer = fileURLToPath(new URL('../viewer/', import.meta.url));
const version = '0123456789abcdef';
const moduleAddress = /(['"])(\.{1,2}\/[^'"\s?]+\.m?js)(\?[^'"\s]*)?\1/g;
const scriptAddress = /<script\b[^>]*\bsrc="([^"?:]+\.m?js)(\?[^"]*)?"/g;

test('a module the package\'s pages and modules import has one address', async () => {
  const files = (await readdir(viewer, {recursive: true})).map(path => path.split('\\').join('/'))
    .filter(path => /\.(html|m?js)$/.test(path) && published(path));
  const addresses = new Map();
  const reach = (from, address, search) => {
    const path = posix.normalize(posix.join(posix.dirname(from), address));
    addresses.set(path, (addresses.get(path) ?? new Set()).add(search ?? ''));
  };
  for (const path of files) {
    const stored = await readFile(viewer + path, 'utf8');
    const served = versioned(path) ? withVersion(path, stored, version) : stored;
    if (path.endsWith('.html')) for (const [, address, search] of served.matchAll(scriptAddress)) reach(path, address, search);
    else for (const [, , address, search] of served.matchAll(moduleAddress)) reach(path, address, search);
  }
  assert.ok(addresses.get('vendor/three.module.mjs')?.size, 'three.js is imported by the package');
  const twice = [...addresses].filter(([, searches]) => searches.size > 1).map(([path, searches]) => path + ' as ' + [...searches].join(' and '));
  assert.deepEqual(twice, [], 'no module is reached at two addresses');
});

// The world table names modules in its JSON, whose addresses withVersion does
// not rewrite: worlds.mjs gives them its own version.
test('a module the world table names has the address its importers use', async () => {
  const folder = await mkdtemp(join(tmpdir(), 'world-modules-'));
  try {
    const module = join(folder, 'named.mjs');
    await writeFile(module, 'export const fleetProtocol = import.meta.url;\n');
    const address = pathToFileURL(module).href;
    const table = {here: {protocol: address, picker: address}};
    for (const search of ['?v=' + version, '']) {
      const worlds = await import('../viewer/worlds.mjs' + search);
      assert.equal(await worlds.worldProtocol('here', table), address + search);
      assert.equal((await worlds.worldPicker('here', table)).fleetProtocol, address + search);
    }
  } finally { await rm(folder, {recursive: true}); }
});

test('the Ocean entry starts after setup and is absent from other worlds', async () => {
  const page = withVersion('ocean.html', await oceanPage(viewer), version);
  const modules = Array.from(page.matchAll(scriptAddress), ([, path]) => posix.basename(path));
  assert.deepEqual(modules.slice(-2), ['setup.mjs', 'ocean-entry.mjs']);
  assert.equal(modules.filter(name => name === 'ocean-entry.mjs').length, 1);
  for (const world of ['city', 'empty']) {
    assert.ok(!(await cityPage(viewer, world)).includes('ocean-entry.mjs'));
  }
});
