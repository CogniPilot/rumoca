import {copyFile, mkdir, readdir, readFile, rm, stat, writeFile} from 'node:fs/promises';
import {dirname, join, resolve} from 'node:path';
import {parseArgs} from 'node:util';
import {contentOf, describeSite, libraryMusic} from './site.mjs';

// Writes /sim as plain files into a folder that is published as a static
// site, then measures that whole folder against the host's size limit.
const {positionals: [sitePath], values} = parseArgs({
  allowPositionals: true,
  options: {ocean: {type: 'string'}, generated: {type: 'string'}},
});
if (!sitePath || !values.ocean || !values.generated) {
  throw new Error('Usage: node packages/sim/build.mjs SITE_FOLDER --ocean OCEAN_CHECKOUT --generated GENERATED_FOLDER');
}
// GitHub Pages publishes at most 1 GB. The build stops short of it so that a
// site which only just fits is not published.
const budget = 950e6;

const site = await describeSite({ocean: values.ocean, generated: values.generated});
const out = join(resolve(sitePath), 'sim');

// The radio plays these from the library beside /sim. Each must be there, and be the recording Ocean Web has.
for (const track of libraryMusic) {
  const published = await readFile(join(resolve(sitePath), 'library/audio/Music', track)).catch(() => null);
  if (!published?.equals(await readFile(site.pinnedMusic(track)))) {
    throw new Error('The library beside /sim does not publish ' + track + ' as Ocean Web has it. Build the library into ' + join(sitePath, 'library') + ' first.');
  }
}
await rm(out, {recursive: true, force: true});
const bySource = {};
for (const path of site.paths()) {
  const entry = site.entry(path), target = join(out, path);
  await mkdir(dirname(target), {recursive: true});
  if (entry.file) await copyFile(entry.file, target);
  else await writeFile(target, await contentOf(entry));
  const part = bySource[entry.source] ??= {files: 0, bytes: 0};
  part.files++;
  part.bytes += (await stat(target)).size;
}

async function bytesUnder(folder) {
  let total = 0;
  for (const entry of await readdir(folder, {recursive: true, withFileTypes: true})) {
    if (entry.isFile()) total += (await stat(join(entry.parentPath, entry.name))).size;
  }
  return total;
}
const megabytes = bytes => (bytes / 1e6).toFixed(1) + ' MB';
const sim = await bytesUnder(out), whole = await bytesUnder(resolve(sitePath));
console.log('/sim: ' + megabytes(sim) + ' in ' + site.paths().length + ' files. '
  + Object.entries(bySource).map(([source, part]) => source + ' ' + megabytes(part.bytes) + ' (' + part.files + ')').join(', ') + '.');
console.log('Whole site: ' + megabytes(whole) + ' of a ' + megabytes(budget) + ' budget; the rest of the site is ' + megabytes(whole - sim) + '.');
if (whole > budget) {
  throw new Error('The site is ' + megabytes(whole - budget) + ' over its budget. Publish less, or the host will refuse it.');
}
