import {execFileSync} from 'node:child_process';
import {mkdir, rm, writeFile} from 'node:fs/promises';
import {join, resolve} from 'node:path';
import {parseArgs} from 'node:util';
import {generatedArchive, oceanRepository, pinnedOcean} from './site.mjs';
import {unpackGenerated} from './unpack-generated.mjs';

// Fetches what build.mjs needs besides this repository: the pinned Ocean Web
// checkout and the pinned archive of its generated folders. Writes
// WORK/ocean_web and WORK/generated.
const {positionals: [workPath], values} = parseArgs({
  allowPositionals: true,
  options: {
    // Another copy of the repository, or of the archive, in place of the published ones.
    repository: {type: 'string', default: oceanRepository},
    archive: {type: 'string', default: generatedArchive.address},
  },
});
if (!workPath) throw new Error('Usage: node packages/sim/fetch-inputs.mjs WORK_FOLDER [--repository URL_OR_PATH] [--archive URL_OR_FILE]');
const work = resolve(workPath);
await mkdir(work, {recursive: true});

// One commit, not the history.
const ocean = join(work, 'ocean_web');
await rm(ocean, {recursive: true, force: true});
const git = (...args) => execFileSync('git', args, {stdio: ['ignore', 'ignore', 'inherit']});
git('init', '--quiet', ocean);
git('-C', ocean, 'fetch', '--quiet', '--depth', '1', values.repository, pinnedOcean);
git('-C', ocean, 'checkout', '--quiet', '--detach', 'FETCH_HEAD');

let archive = values.archive;
if (/^https:/.test(archive)) {
  const response = await fetch(archive, {redirect: 'follow', signal: AbortSignal.timeout(600000)});
  if (!response.ok) throw new Error(archive + ' returned ' + response.status + '.');
  archive = join(work, generatedArchive.file);
  await writeFile(archive, response.body);
}
console.log(await unpackGenerated(archive, join(work, 'generated')));
console.log('Ocean Web ' + pinnedOcean + ' is in ' + ocean + '.');
