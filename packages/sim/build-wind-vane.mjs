// Build the independent rooftop instrument alongside the site's other library FMUs.
import {execFileSync} from 'node:child_process';
import {join} from 'node:path';

const [compiler, work, jco] = process.argv.slice(2);
if (!jco) throw Error('Usage: node packages/sim/build-wind-vane.mjs COMPILER WORK_DIR JCO_TRANSPILE');
const out = join(work,'vane-fmu');
execFileSync(compiler,['compile','modelica/Rumoca/package.mo','--source-root','modelica',
  '-m','Rumoca.Systems.Sensors.WindVane','--target','fmi-ls-wasm','-o',out],{stdio:'inherit'});
const revision = execFileSync('git',['rev-parse','HEAD'],{encoding:'utf8'}).trim();
execFileSync(process.execPath,['packages/sim/build-runtime.mjs',join(out,'Rumoca_Systems_Sensors_WindVane.fmu'),
  join(work,'city-runtime','wind-vane'),'--jco',jco,'--built-from',revision,'--library','modelica'],{stdio:'inherit'});
