// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import {mkdtemp, readFile, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';

const [signalsFmu, oceanFmu, microduckWeb, jcoModule] = process.argv.slice(2);
assert(jcoModule, 'Usage: node check-ocean-microduck-signals.mjs SIGNALS.fmu OCEAN.fmu MICRODUCK_WEB JCO_MODULE');
const {buildFmu, writeBuildFiles} = await import(pathToFileURL(resolve(microduckWeb,'scripts/build-fmu.mjs')));
const {loadFmuIndex, openFmuSession} = await import(pathToFileURL(resolve(microduckWeb,'site/fmu-session.js')));
const directory = await mkdtemp(join(tmpdir(),'rumoca-microduck-signals-'));
const fetch = async url => new Response(await readFile(new URL(url)));

async function open(archive, folder) {
  const {files,indexFile,indexSha256} = await buildFmu(await readFile(archive),{jco:resolve(jcoModule)});
  const destination = join(directory,folder);
  await writeBuildFiles(destination,files);
  const base = pathToFileURL(join(destination,indexFile));
  const index = await loadFmuIndex(base,indexSha256,{fetch});
  return openFmuSession({index,base,fetch});
}

function elements(name,...dimensions) {
  let indices = [[]];
  for (const count of dimensions) {
    indices = indices.flatMap(prefix => Array.from({length:count},(_,i)=>[...prefix,i+1]));
  }
  return indices.map(index => name+'['+index.join(',')+']');
}

const controls = ['forwardVelocity','lateralVelocity','steeringRate',...elements('policyAction',14),
  ...elements('previousPolicyAction',14),...elements('previousCommand',3),'hasPreviousPositionCommand',
  ...elements('previousPositionCommand',15)];
const fields = [...elements('bodyPosition',15,3),...elements('bodyRotation',15,3,3),...elements('groundProbe',17,3),
  ...elements('jointPosition',15),...elements('jointVelocity',15),...elements('policyJointHome',14),
  ...elements('policyObservation',61),...elements('positionCommand',15),...elements('filteredCommand',3)];
let ocean, signals;
try {
  ocean = await open(oceanFmu,'ocean');
  signals = await open(signalsFmu,'signals');
  const oceanControl = ocean.bind_inputs(JSON.stringify(controls));
  const signalControl = signals.bind_inputs(JSON.stringify(controls));
  const drive = ocean.bind_inputs('["usePolicyController","usePolicyPosition"]');
  ocean.write_bound(drive,Float64Array.of(1,1));
  const stateRead = ocean.bind_outputs(JSON.stringify([...elements('plant.trunk.r_0',3),...elements('plant.trunk.Q',4),
    ...elements('jointPosition',15),...elements('plant.trunk.v_0',3),...elements('plant.trunk.w_a',3),...elements('jointVelocity',15)]));
  const stateWrite = signals.bind_inputs(JSON.stringify([...elements('position',22),...elements('velocity',21)]));
  const original = ocean.bind_outputs(JSON.stringify([...fields,'fallen']));
  const measured = signals.bind_outputs(JSON.stringify([...fields,'poseFallen']));
  const servoStart = fields.indexOf('positionCommand[1]');
  const commandStart = fields.indexOf('filteredCommand[1]');
  let previousAction = new Float64Array(14), previousCommand = new Float64Array(3), previousServo = new Float64Array(15);
  let maxError = 0;
  const fallStates = new Set();
  for (let tick=0; tick<75; tick++) {
    const action = Float64Array.from(previousAction,(_,i)=>0.085*Math.sin(0.12*tick+0.25*i));
    const inputs = Float64Array.of(0.27,0.03,-0.24,...action,...previousAction,...previousCommand,Number(tick>0),...previousServo);
    ocean.write_bound(oceanControl,inputs);
    signals.write_bound(signalControl,inputs);
    const state = ocean.read_bound(stateRead);
    const norm = Math.hypot(...state.subarray(3,7));
    for (let i=3; i<7; i++) state[i] /= norm;
    state[16] += 5*Math.PI/180; // Convert the viewer's jaw angle back to the physical joint angle.
    signals.write_bound(stateWrite,state);
    const expected = ocean.read_bound(original), actual = signals.read_bound(measured);
    for (let i=0; i<fields.length; i++) {
      const delta = Math.abs(actual[i]-expected[i]);
      assert(delta<1e-9, fields[i]+' differs by '+delta+' at tick '+tick);
      maxError = Math.max(maxError,delta);
    }
    assert.equal(actual.at(-1),expected.at(-1),'Fall indication at tick '+tick);
    fallStates.add(actual.at(-1));
    previousServo = expected.slice(servoStart,servoStart+15);
    previousCommand = expected.slice(commandStart,commandStart+3);
    previousAction = action;
    // The Boolean history input propagates to the nested Modelica controller during doStep.
    ocean.advance_to((tick+1)*0.02);
    signals.advance_to((tick+1)*0.02);
  }
  assert.equal(fallStates.size,2,'The reference must exercise both upright and fallen poses');
  console.log(JSON.stringify({ticks:75,valuesPerTick:fields.length+1,maxError}));
} finally {
  signals?.free();
  ocean?.free();
  await rm(directory,{recursive:true,force:true});
}
