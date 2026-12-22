import {loadFmuIndex,openFmuSession} from './fmu-session.mjs';

// Sample the same local ENU wind tile as other island objects. The FMU owns yaw and inertia.
export async function stationVane(mesh,east,north,sampleWind,signal) {
  const base=new URL('runtime/wind-vane/',import.meta.url);
  const response=await fetch(new URL('manifest.json',base),{signal});
  if (!response.ok) throw Error('Wind vane runtime unavailable ('+response.status+')');
  const manifest=await response.json();
  const index=await loadFmuIndex(new URL(manifest.index,base),manifest.sha256);
  const sim=await openFmuSession({base,index,instanceName:'lighthouseVane'});
  if (signal.aborted) { sim.free();return; }
  signal.addEventListener('abort',()=>sim.free(),{once:true});
  const inputs=sim.bind_inputs('["windEast","windNorth"]'),heading=sim.bind_outputs('["tailAngle"]');
  let last;
  return time=>{
    const elapsed=time-(last??time);
    last=time;
    if (elapsed<=0) return;
    sim.write_bound(inputs,sampleWind(east,north).slice(0,2));
    // During a clock resync only the current wind sample is known.
    let remaining=Math.min(elapsed,1);
    while (remaining>1e-8) {
      const dt=Math.min(.04,remaining);
      sim.step(dt);
      remaining-=dt;
    }
    mesh.rotation.z=sim.read_bound(heading)[0];
  };
}
