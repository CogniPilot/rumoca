import {spawnSync} from 'node:child_process';
import {mkdtempSync, rmSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {discoverModels} from './library-scenarios.mjs';

const [compiler, library] = process.argv.slice(2);
if (!library) throw Error('Usage: node packages/sim/check-library-scenarios.mjs RUMOCA ASSEMBLED_LIBRARY');

const examples = join(library, 'Rumoca/Simulation/Examples');
const models = discoverModels(compiler, examples, {hasExperiment: true});
const dryDrifter = 'Rumoca.Simulation.Examples.DrifterOnLand';
const scratch = mkdtempSync(join(tmpdir(), 'rumoca-scenario-check-'));
try {
  for (const model of models) {
    console.log(`Checking library Scenario ${model}`);
    const result = spawnSync(compiler, ['sim', join(library, 'Rumoca/package.mo'), '--source-root', library,
      '-m', model, '-o', join(scratch, `${model}.html`)], {
      encoding: 'utf8', stdio: ['ignore', 'inherit', 'pipe'], timeout: 180_000,
    });
    if (result.stderr) process.stderr.write(result.stderr);
    if (result.error) throw result.error;
    // This example deliberately places a water-fed entity in a dry world.
    if (model === dryDrifter) {
      if (result.status !== 1 || !result.stderr.includes('Modelica assert failed') ||
          !result.stderr.includes('this world provides no water')) {
        throw Error(`${model} did not reach the NoWater assertion`);
      }
    } else if (result.status !== 0) {
      throw Error(`${model} failed to simulate (${result.signal ?? result.status})`);
    }
  }
} finally {
  rmSync(scratch, {recursive: true, force: true});
}
