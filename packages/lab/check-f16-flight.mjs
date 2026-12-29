import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {pathToFileURL} from 'node:url';
import {loadFmuIndex,openFmuSession} from './viewer/fmu-session.mjs';

const [root] = process.argv.slice(2);
const base = pathToFileURL(root + '/');
const fetch = async url => new Response(await readFile(new URL(url)));
const {index: file, sha256} = await (await fetch(new URL('manifest.json',base))).json();
const index = await loadFmuIndex(new URL(file,base).href,sha256,{fetch});
const session = await openFmuSession({index,base,fetch,parameters:{cloudStart:1,cloudAirspeed:112}});
const outputs = ['angleOfAttack','flightPathAngle','altitudeMSL','hudBank','render.pose[1,1]',
  'render.pose[1,2]','crashTime','landingGearExtension'];
const inputs = ['elevatorCommand','engineCutoffCommand','gearCommand','throttle'];

// F-16A/B flight manual, flameout glide, clean at 7 degrees AoA.
// https://info.publicintelligence.net/USAF-F16.pdf#page=452
function glide(cutoff, gearDown = false) {
  session.reset();
  const y = session.bind_outputs(JSON.stringify(outputs));
  const u = session.bind_inputs(JSON.stringify(inputs));
  const dt = .02, deg = 180/Math.PI;
  let integral = 0, slow = 0, start, angle = 0, samples = 0;
  while (session.time() < 340) {
    const [alpha,gamma,h,bank,east,north,crash,gear] = session.read_bound(y);
    assert(crash < 0 && Math.abs(bank) < 1 && Number.isFinite(h), JSON.stringify({crash,h,bank,t:session.time()}));
    if (h <= 2050) {
      assert(gearDown ? gear > .99 : gear < .01);
      start ??= {h,east,north};
      angle += alpha*deg;
      samples++;
      if (start.h-h >= 1524) {
        const nm = Math.hypot(east-start.east,north-start.north)/1852;
        const meanAlpha = angle/samples;
        console.log({cutoff,gearDown,meanAlpha,nm,dropMeters:start.h-h,seconds:(samples-1)*dt});
        assert(Math.abs(meanAlpha-7) < .15);
        return nm;
      }
    }
    // Trim to AoA with short-period flight path damping.
    slow += .002*(gamma*deg-slow);
    const error = alpha*deg-7+.38*(gamma*deg-slow);
    integral = Math.max(-5,Math.min(5,integral+error*dt));
    const elevator = -3+.33*error+.45*integral;
    session.write_bound(u,Float64Array.of(elevator/deg,cutoff,Number(gearDown),0));
    session.step(dt);
  }
  assert.fail('Did not complete a 5000 ft descent');
}
const flameout = glide(1);
const idle = glide(0);
assert(Math.abs(flameout-7) <= .7);
assert(idle > flameout);
const gearOut = glide(1, true);
assert(gearOut < flameout);
