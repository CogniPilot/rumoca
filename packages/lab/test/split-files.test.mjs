import assert from 'node:assert/strict';
import {mkdtemp, rm, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import test from 'node:test';
import {gzipSync} from 'node:zlib';
import {contentOf} from '../site.mjs';
import {splitLocators} from '../split-files.mjs';
import {fieldBytes} from '../viewer/wreck-field-bytes.mjs';

const folder = 'assets/wreck-flow/mesh-inspection/';
const data = Buffer.from(Array.from({length: 5000}, (_, i) => (i * i * 31) >> 3 & 255));
const packed = gzipSync(data);

// The site's files for one wreck, published with a limit of `limit` bytes for one file.
async function publish(t, limit) {
  const root = await mkdtemp(join(tmpdir(), 'rumoca-split-'));
  t.after(() => rm(root, {recursive: true, force: true}));
  const files = {'a-locator.bin.gz': packed, 'a-game.json': JSON.stringify({site: 'a', file: 'a-locator.bin.gz'})};
  const entries = new Map();
  for (const [name, bytes] of Object.entries(files)) {
    await writeFile(join(root, name), bytes);
    entries.set(folder + name, {source: 'ocean-web', file: join(root, name)});
  }
  await splitLocators(entries, limit);
  t.mock.method(globalThis, 'fetch', async url => {
    const entry = entries.get(url.href.split('/viewer/')[1]);
    return entry ? new Response(await contentOf(entry)) : new Response('', {status: 404});
  });
  return {entries, game: JSON.parse(await contentOf(entries.get(folder + 'a-game.json')))};
}

test('a locator over the limit is published in parts that the viewer joins', async t => {
  const limit = Math.ceil(packed.length / 2.5);
  const {entries, game} = await publish(t, limit);
  assert.equal(game.fileParts.length, 3);
  assert.ok(!entries.has(folder + game.file), 'the whole file is not published');
  const parts = await Promise.all(game.fileParts.map(({file}) => contentOf(entries.get(folder + file))));
  assert.ok(parts.every(part => part.length <= limit));
  assert.deepEqual(Buffer.concat(parts), packed);
  assert.deepEqual(Buffer.from(await fieldBytes(game.file, game.fileParts)), data);
});

test('a missing, short or misplaced part is refused by name', async t => {
  const {entries, game} = await publish(t, Math.ceil(packed.length / 2.5));
  const [first, second] = game.fileParts.map(({file}) => folder + file);
  const refused = message => assert.rejects(fieldBytes(game.file, game.fileParts), message);
  const bytes = await contentOf(entries.get(second));
  entries.set(second, {bytes: () => bytes.subarray(0, -1)});
  await refused(/a-locator\.bin\.gz\.part2 is not the part of a-locator\.bin\.gz its record lists/);
  entries.set(second, entries.get(first));
  await refused(/part2 is not the part/);
  entries.delete(second);
  await refused(/Could not load a-locator\.bin\.gz\.part2/);
});

test('a locator within the limit is published as it is', async t => {
  const {entries, game} = await publish(t, packed.length);
  assert.equal(game.fileParts, undefined);
  assert.equal(entries.size, 2);
  assert.deepEqual(await contentOf(entries.get(folder + game.file)), packed);
  assert.deepEqual(Buffer.from(await fieldBytes(game.file, game.fileParts)), data);
});
