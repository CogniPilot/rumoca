import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {mkdtemp, readFile, rm, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import test from 'node:test';
import {gzipSync} from 'node:zlib';
import {largestFile} from '../../asset-site/site.mjs';
import {addAstronomy, astronomyFiles, contentOf, published} from '../site.mjs';
import {splitLocators} from '../split-files.mjs';
import {fieldBytes, recordedBytes} from '../viewer/wreck-field-bytes.mjs';

const folder = 'assets/wreck-flow/mesh-inspection/';
const data = Buffer.from(Array.from({length: 5000}, (_, i) => (i * i * 31) >> 3 & 255));
const packed = gzipSync(data);

// Answers the viewer's requests from `entries`, the site's files by path, and returns the signal of each.
function serve(t, entries) {
  const signals = [];
  t.mock.method(globalThis, 'fetch', async (url, {signal}) => {
    signals.push(signal);
    const entry = entries.get(url.href.split('/viewer/')[1]);
    return entry ? new Response(await contentOf(entry)) : new Response('', {status: 404});
  });
  return signals;
}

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
  serve(t, entries);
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

const sky = 'assets/astronomy/', skyAddress = new URL('../viewer/' + sky, import.meta.url);
const repository = new URL('../../../', import.meta.url);
const sha256 = bytes => createHash('sha256').update(Buffer.from(bytes)).digest('hex');
// The digest the library records for the kernel as NAIF distributes it.
const recordedKernel = async () => /\bsha256 = "([0-9a-f]{64})"/.exec(
  await readFile(new URL('modelica/packs/RumPakStd/Astronomy/De440s.mo', repository), 'utf8'))[1];

test('the planetary kernel is published in parts that the viewer joins to the kernel the library records', async t => {
  const entries = new Map();
  await addAstronomy(entries, (path, entry) => published(path) && entries.set(path, entry));
  const record = JSON.parse(await contentOf(entries.get(sky + 'de440s.json')));
  assert.ok(!entries.has(sky + record.file), 'the whole kernel is not published');
  assert.ok(record.fileParts.length > 1);
  for (const {file} of record.fileParts) {
    assert.ok((await contentOf(entries.get(sky + file))).length <= largestFile, file + ' is within the limit of a host');
  }
  const signals = serve(t, entries), {signal} = new AbortController();
  assert.equal(sha256(await recordedBytes('de440s.json', skyAddress, signal)), await recordedKernel());
  assert.deepEqual(signals, Array(1 + record.fileParts.length).fill(signal), 'every request carries the signal');

  const [first, second] = record.fileParts.map(({file}) => sky + file);
  const part = entries.get(second);
  entries.set(second, entries.get(first));
  await assert.rejects(recordedBytes('de440s.json', skyAddress), /de440s\.bsp\.part2 is not the part of de440s\.bsp its record lists/);
  entries.set(second, part);
  entries.delete(sky + 'de440s.json');
  await assert.rejects(recordedBytes('de440s.json', skyAddress), /Could not load de440s\.json/);
});

test('a server without the limit serves the kernel whole and the viewer reads it through the same record', async t => {
  const folder = new URL('modelica/packs/RumPakStd/Resources/Astronomy/', repository);
  serve(t, new Map(astronomyFiles.map(name => [sky + name, {file: new URL(name, folder)}])));
  assert.equal(sha256(await recordedBytes('de440s.json', skyAddress)), await recordedKernel());
});

test('a record that names a file the site does not hold is refused', async t => {
  const root = await mkdtemp(join(tmpdir(), 'rumoca-split-'));
  t.after(() => rm(root, {recursive: true, force: true}));
  await writeFile(join(root, 'a-game.json'), JSON.stringify({site: 'a', file: 'a-locator.bin.gz'}));
  const entries = new Map([[folder + 'a-game.json', {source: 'ocean-web', file: join(root, 'a-game.json')}]]);
  await assert.rejects(splitLocators(entries), /a-game\.json names a-locator\.bin\.gz, which the site does not hold/);
});
