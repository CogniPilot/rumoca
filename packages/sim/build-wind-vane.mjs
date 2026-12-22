// Build the independent rooftop instrument alongside the site's other library FMUs.
import {execFileSync} from 'node:child_process';
import {join} from 'node:path';

const [compiler, work, jco, library] = process.argv.slice(2);
if (!library) throw Error('Usage: node packages/sim/build-wind-vane.mjs COMPILER WORK_DIR JCO_TRANSPILE ASSEMBLED_LIBRARY');
const out = join(work,'vane-fmu');
execFileSync(compiler,['compile',join(library,'Rumoca/package.mo'),'--source-root',library,
  '-m','RumPakStd.Entities.Sensors.WindVane','--target','fmi-ls-wasm','-o',out],{stdio:'inherit'});
const revision = execFileSync('git',['rev-parse','HEAD'],{encoding:'utf8'}).trim();
execFileSync(process.execPath,['packages/sim/build-runtime.mjs',join(out,'RumPakStd_Entities_Sensors_WindVane.fmu'),
  join(work,'city-runtime','wind-vane'),'--jco',jco,'--built-from',revision,'--library',library],{stdio:'inherit'});
