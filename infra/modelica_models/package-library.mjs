import { execFileSync } from 'node:child_process';
import { copyFile, mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { assembleLibrary, builtinSourcePacks } from '../../content/assemble-library.mjs';

const [version, directory] = process.argv.slice(2);
if (!directory || !/^[\w.-]+$/.test(version)) throw Error('Expected a version and an output directory');
const name = 'rumoca-library-' + version;
const output = resolve(directory, name + '.zip');
const repository = fileURLToPath(new URL('../../', import.meta.url));
const scratch = await mkdtemp(join(tmpdir(), 'rumoca-release-'));
try {
  const packageRoot = join(scratch, name);
  await assembleLibrary(packageRoot, builtinSourcePacks, {includeTests: true});
  for (const file of ['LICENSE', 'NOTICE']) await copyFile(join(repository, file), join(packageRoot, file));
  await mkdir(resolve(directory), {recursive: true});
  const archive = join(scratch, name + '.zip');
  execFileSync('zip', ['-qr', archive, name], {cwd: scratch});
  await copyFile(archive, output);
} finally {
  await rm(scratch, {recursive: true, force: true});
}
