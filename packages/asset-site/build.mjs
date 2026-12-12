import {mkdir, rm, writeFile} from 'node:fs/promises';
import {dirname, join, resolve} from 'node:path';
import {address, files, headersFile, largestFile} from './site.mjs';

// Writes the asset site into a folder for the host's CLI to upload, with a
// manifest of what it holds (not uploaded: it is written beside the folder).
const [outPath] = process.argv.slice(2);
if (!outPath) throw new Error('Usage: node packages/asset-site/build.mjs SITE_FOLDER');
const out = resolve(outPath);
await rm(out, {recursive: true, force: true});
const manifest = [];
for (const {name, bytes} of files) {
  if (bytes.length > largestFile) throw new Error(name + ' is ' + bytes.length + ' bytes, over the host\'s limit of ' + largestFile + ' for one file.');
  const path = address(bytes, name);
  await mkdir(dirname(join(out, path)), {recursive: true});
  await writeFile(join(out, path), bytes);
  manifest.push({path, bytes: bytes.length});
}
await writeFile(join(out, '_headers'), headersFile);
await writeFile(out + '.manifest.json', JSON.stringify(manifest, null, 1) + '\n');
console.log('Asset site: ' + manifest.length + ' file' + (manifest.length === 1 ? '' : 's') + ', '
  + manifest.reduce((sum, file) => sum + file.bytes, 0) + ' bytes, in ' + out + '.');
