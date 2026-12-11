import {copyFile, mkdir, readFile, rm, stat, writeFile} from 'node:fs/promises';
import {dirname, join, resolve} from 'node:path';
import {parseArgs} from 'node:util';
import {contentOf, describeSite, libraryMusic} from './site.mjs';

// Writes /sim as plain files into a folder that is published as a static
// site. site-size.mjs measures the finished folder against the host's limit.
const {positionals: [sitePath], values} = parseArgs({
  allowPositionals: true,
  options: {ocean: {type: 'string'}, generated: {type: 'string'}, runtime: {type: 'string'}},
});
if (!sitePath || !values.ocean || !values.generated || !values.runtime) {
  throw new Error('Usage: node packages/sim/build.mjs SITE_FOLDER --ocean OCEAN_CHECKOUT --generated GENERATED_FOLDER --runtime RUNTIME_BUILD');
}
const site = await describeSite({ocean: values.ocean, generated: values.generated, runtime: values.runtime});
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

const megabytes = bytes => (bytes / 1e6).toFixed(1) + ' MB';
const total = Object.values(bySource).reduce((sum, part) => sum + part.bytes, 0);
console.log('/sim version ' + site.version + ': ' + megabytes(total) + ' in ' + site.paths().length + ' files. '
  + Object.entries(bySource).map(([source, part]) => source + ' ' + megabytes(part.bytes) + ' (' + part.files + ')').join(', ') + '.');
