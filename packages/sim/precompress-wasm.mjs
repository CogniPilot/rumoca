import {readFile, readdir, unlink, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {gzipSync, constants} from 'node:zlib';

// Publishes every WebAssembly module of a built site gzip-compressed: x.wasm
// becomes x.wasm.gz, and the plain file is removed. The site's worker
// (packages/playground/coi-serviceworker.js) answers a request for x.wasm from
// x.wasm.gz, so a page loads its modules as before.
const [site] = process.argv.slice(2);
if (!site) throw new Error('Usage: node packages/sim/precompress-wasm.mjs SITE_FOLDER');
const files = (await readdir(site, {recursive: true, withFileTypes: true}))
  .filter(entry => entry.isFile() && entry.name.endsWith('.wasm'))
  .map(entry => join(entry.parentPath, entry.name));
if (!files.length) throw new Error(site + ' holds no .wasm to compress.');
let before = 0, after = 0;
for (const file of files) {
  const bytes = await readFile(file);
  const packed = gzipSync(bytes, {level: constants.Z_BEST_COMPRESSION});
  await writeFile(file + '.gz', packed);
  await unlink(file);
  before += bytes.length;
  after += packed.length;
}
const mb = bytes => (bytes / 1e6).toFixed(1) + ' MB';
console.log('Compressed ' + files.length + ' WebAssembly modules: ' + mb(before) + ' -> ' + mb(after) + '.');
