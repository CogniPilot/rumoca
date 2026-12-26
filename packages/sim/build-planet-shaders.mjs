import {execFileSync} from 'node:child_process';
import {copyFile, mkdir, mkdtemp, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join, resolve} from 'node:path';
import {fileURLToPath} from 'node:url';

const [compiler, library, destination] = process.argv.slice(2);
if (!destination) throw new Error('Usage: node packages/sim/build-planet-shaders.mjs COMPILER LIBRARY_ROOT OUTPUT_DIR');
const target = fileURLToPath(new URL('../../modelica/Rumoca/Rendering/Resources/Targets/wgsl-function', import.meta.url));
const work = await mkdtemp(join(tmpdir(), 'rumoca-planet-shaders-'));
try {
  await mkdir(destination, {recursive: true});
  for (const [className, filename] of [['Rumoca.Rendering.PlanetRay', 'planet-ray'],
    ['Rumoca.Atmosphere.Earth.PlanetAir', 'planet-air']]) {
    const output = join(work, filename);
    execFileSync(compiler, ['compile', join(library, 'Rumoca/package.mo'), '--source-root', resolve(library),
      '-m', className, '--target', target, '-o', output], {stdio: 'inherit'});
    await copyFile(join(output, className.replaceAll('.', '_') + '.wgsl'), join(destination, filename + '.wgsl'));
  }
} finally {
  await rm(work, {recursive: true, force: true});
}
