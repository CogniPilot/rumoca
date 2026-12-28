// SPDX-License-Identifier: Apache-2.0
import {execFileSync} from 'node:child_process';
import {copyFile, mkdtemp, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {fileURLToPath} from 'node:url';

const [compiler] = process.argv.slice(2);
if (!compiler) throw Error('Usage: node packages/sim/build-render-lod.mjs RUMOCA');
const root = fileURLToPath(new URL('../../modelica/Rumoca/Rendering/', import.meta.url));
const temp = await mkdtemp(join(tmpdir(), 'rumoca-lod-'));
try {
  const entry = join(temp, 'LevelOfDetail.mo');
  await copyFile(join(root,'LevelOfDetail.mo'), entry);
  execFileSync(compiler, ['compile',entry,'-m','Rumoca.Rendering.LevelOfDetail','--target',
    join(root,'Resources/Targets/view-function'),'-o',temp], {stdio:'inherit'});
  await copyFile(join(temp,'Rumoca_Rendering_LevelOfDetail.mjs'), new URL('./viewer/level-of-detail.mjs',import.meta.url));
} finally {
  await rm(temp,{recursive:true,force:true});
}
