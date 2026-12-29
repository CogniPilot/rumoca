import { execFileSync } from 'node:child_process';
import { copyFile, cp, mkdir, mkdtemp, readFile, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { generateViews } from '../../packages/lab/build-weather-runtime.mjs';
import { assembleLibrary, builtinSourcePacks } from './assemble-library.mjs';

const [version, directory, option] = process.argv.slice(2);
if (!directory || !/^[\w.-]+$/.test(version) || (option && option !== '--standard'))
  throw Error('Usage: node package-library.mjs VERSION OUTPUT_DIRECTORY [--standard]');
const standard = option === '--standard';
const name = (standard ? 'rumoca-standard-' : 'rumoca-library-') + version;
const output = resolve(directory, name + '.zip');
const repository = fileURLToPath(new URL('../../', import.meta.url));
const scratch = await mkdtemp(join(tmpdir(), 'rumoca-release-'));
try {
  const packageRoot = join(scratch, name);
  await assembleLibrary(packageRoot, standard ? builtinSourcePacks : [], {includeTests: standard});
  for (const packageName of standard ? ['Rumoca', 'RumPakStd'] : ['Rumoca']) {
    const path = join(packageRoot, packageName, 'package.mo');
    const source = await readFile(path, 'utf8');
    const released = source.replace('annotation(uses(', 'annotation(version="' + version + '", uses(')
      .replace('uses(Rumoca,', 'uses(Rumoca(version="' + version + '"),');
    if (released === source) throw Error('Missing package annotation in ' + path);
    await writeFile(path, released);
  }
  if (standard) {
    generateViews(scratch, {packAssets: true});
    generateViews(scratch, {meshesOnly: true});
    await cp(join(scratch, 'modelica/packs/RumPakStd'), join(packageRoot, 'RumPakStd'), {recursive: true});
    const manifest = join(packageRoot, 'RumPakStd/source-pack.json');
    const pack = JSON.parse(await readFile(manifest, 'utf8'));
    await writeFile(manifest, JSON.stringify({...pack, requiresRumoca: version}, null, 2) + '\n');
  }
  for (const file of ['LICENSE', 'NOTICE']) await copyFile(join(repository, file), join(packageRoot, file));
  await mkdir(resolve(directory), {recursive: true});
  const archive = join(scratch, name + '.zip');
  execFileSync('zip', ['-qr', archive, name], {cwd: scratch});
  await copyFile(archive, output);
} finally {
  await rm(scratch, {recursive: true, force: true});
}
