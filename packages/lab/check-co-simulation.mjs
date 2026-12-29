import assert from 'node:assert/strict';
import {coSimulationClock,requireComponentCoSimulation,requireDirectCoSimulation} from './viewer/fmi3/co-simulation.mjs';

const component={fmiVersion:'3.0',exports:['fmi:fmi3/co-simulation@3.0.0']};
requireComponentCoSimulation(component);
assert.throws(()=>requireComponentCoSimulation({...component,exports:['fmi:fmi3/model-exchange@3.0.0']}),/Co-Simulation/);
assert.throws(()=>requireDirectCoSimulation({profile:'model-exchange'},'test'),/Co-Simulation/);

const calls=[];
let status=1;
const clock=coSimulationClock('test',(from,size)=>{calls.push([from,size]);return status;});
for(const size of [0,-.01,Infinity,NaN])assert.throws(()=>clock.step(size),RangeError);
clock.advanceTo(0);
assert.deepEqual(calls,[]);
clock.step(.02);
assert.equal(clock.time(),.02);
assert.throws(()=>clock.advanceTo(0),RangeError);
assert.throws(()=>clock.step(Number.MIN_VALUE),RangeError);
status=3;
assert.throws(()=>clock.advanceTo(.04),/status 3/);
status=0;
assert.throws(()=>clock.advanceTo(.04),/status 3/);
assert.deepEqual(calls,[[0,.02],[.02,.02]]);
assert.equal(clock.time(),.02);
clock.reset();
clock.advanceTo(.01);
assert.equal(clock.time(),.01);

console.log('FMI 3 Co-Simulation export validation, direct stepping, and fault recovery passed.');
