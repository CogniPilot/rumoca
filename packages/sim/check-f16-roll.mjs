import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {pathToFileURL} from 'node:url';
import {loadFmuIndex,openFmuSession} from './viewer/fmu-session.mjs';

const [root] = process.argv.slice(2);
const base = pathToFileURL(root + '/');
const fetch = async url => new Response(await readFile(new URL(url)));
const {index: file, sha256} = await (await fetch(new URL('manifest.json',base))).json();
const index = await loadFmuIndex(new URL(file,base).href,sha256,{fetch});
// A half-second keyboard input followed by hands-off recovery, in simulation time.
// Compare rates in body axes, independent of the horizon or camera interpolation.
async function pulse(sas, direction) {
  const session = await openFmuSession({index,base,fetch,parameters:{cloudStart:1,cloudAirspeed:190}});
  const degree = Math.PI / 180;
  try {
    const rates = session.bind_outputs(JSON.stringify(['aircraft.plant.state[7]','hudBank','crashTime']));
    session.set_inputs(JSON.stringify([['gearCommand',0],['sasCommand',sas]]));
    const samples = [];
    for (let i=0;i<150;i++) {
      if (i===50 || i===75) session.set_inputs(JSON.stringify([['aileronCommand',i===50 ? -direction*10*degree : 0]]));
      session.step(.02);
      const [p,bank,crash] = session.read_bound(rates);
      assert(crash<0 && Number.isFinite(p) && Number.isFinite(bank));
      samples.push(p/degree);
    }
    const peak = Math.max(...samples.map(Math.abs));
    const release = samples[74];
    const afterHalf = samples[99], afterOne = samples[124];
    console.log({sas,direction,peak,release,afterHalf,afterOne});
    assert(direction*release>0);
    assert(Math.abs(afterOne)<Math.abs(release));
    return peak;
  } finally {
    session.free();
  }
}
for (const direction of [-1,1]) {
  const direct = await pulse(0,direction);
  const damped = await pulse(1,direction);
  assert(damped<direct);
}
