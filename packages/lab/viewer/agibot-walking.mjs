import {walkingDeckContact,walkingGround,walkingHeading,walkingLocal,walkingStart,walkingTangent,walkingWorld} from './generated/scene-projections.mjs';
import {oceanLegend,WalkingPoll} from './gui-actions.mjs';
import {walkingContactCenters} from './agibot-contact.mjs';
import {guardSampler} from './island-obstacles.mjs';

export function walkingSite(walk,spawn,bed,demo) {
  const [[x0,y0],[x1,y1]]=walk.centerline;
  const ramp=spawn==='island-ramp'&&walk.ramp?.patches.find(p=>p.alongX&&!p.step&&p.sw>p.se);
  const {x,y,heading}=walkingStart(Number(!demo),Number(!!ramp),x0,y0,x1,y1,
    ramp?.x0??0,ramp?.y0??0,ramp?.y1??0,demo?.x??0,demo?.y??0);
  return {site:[x,y,walk.heightAt(x,y)??walk.deckHeight],heading,
    heightAt(east,north,up,slope){
      const deck=walk.heightAt(east,north,slope,up);
      return deck!==null&&walkingDeckContact(up,deck).supported?deck:bed.surfaceHeight(east,north,slope);
    }};
}

export function walkingWind(site, heading, windAt) {
  const {c,s} = walkingHeading(heading);
  return (x, y) => {
    const point = walkingWorld(c,s,site[0],site[1],0,x,y,0);
    const [e,n,up] = windAt(point.x,point.y);
    const v = walkingLocal(c,s,0,0,0,e,n,up,0,0);
    return [v.x,v.y,v.z];
  };
}

export function supportPlanes(site, heading, heightAt, guards) {
  const sampleGuard = guards && guardSampler(guards), normal = [0, 0, 0];
  const {c,s} = walkingHeading(heading);
  const slope = [0, 0], planes = [];
  return (centers, positions, bodyCenters) => {
    const pelvis = centers.length / 3;
    const count = pelvis + 1 + bodyCenters.length / 3;
    for (let index = 0; index < count; index++) {
      const point = index < pelvis ? centers : index === pelvis ? positions : bodyCenters;
      const k = index < pelvis ? 3 * index : 3 * Math.max(0, index - pelvis - 1);
      const x = point[k], y = point[k + 1], z = point[k + 2];
      const world = walkingWorld(c,s,site[0],site[1],site[2],x,y,z);
      const surface = heightAt(world.x,world.y,world.z,slope);
      const ground = walkingGround(z,surface,site[2],slope[0],slope[1]);
      // The pelvis is the fall detector's ground reference even when a hand touches a rail.
      const railGap = index === pelvis ? undefined : sampleGuard?.(world.x,world.y,world.z,ground.gap,normal);
      const [nx,ny,nz] = railGap === undefined ? [ground.nx,ground.ny,ground.nz] : normal;
      const plane = walkingTangent(c,s,x,y,z,nx,ny,nz,railGap??ground.gap);
      const out = 4 * index;
      planes[out] = plane.a;
      planes[out+1] = plane.b;
      planes[out+2] = nz;
      planes[out+3] = plane.d;
    }
    planes.length = 4 * count;
    return JSON.stringify(planes);
  };
}

export async function startWalking({bodyCount, signal, report, sampleSupport, sampleWind, present}) {
  let command = 'reset';
  let support, wind;
  let simulationTime, paused = false;
  let resolvePose, rejectPose;
  const firstPose = new Promise((resolve, reject) => { resolvePose = resolve; rejectPose = reject; });

  const poll=(failed,elapsedMs)=>WalkingPoll({paused:Number(paused),hidden:Number(document.hidden),
    failed:Number(failed),started:Number(simulationTime!==undefined),elapsedMs});
  let timer;
  signal.addEventListener('abort', () => {
    clearTimeout(timer);
    rejectPose(signal.reason);
  }, {once:true});
  async function step() {
    if (signal.aborted) return;
    const wait=poll(false,0);
    if (wait.suspended) {
      timer = setTimeout(step,wait.delayMs);
      return;
    }
    const started = performance.now();
    let failed=false;
    const action = command;
    command = 'idle';
    try {
      const url = new URL('./agibot-preview/walk', import.meta.url);
      url.searchParams.set('command', action);
      if (wind && action !== 'reset') wind.forEach((v, i) => url.searchParams.set('wind' + 'XYZ'[i], v));
      const response = await fetch(url, {method: 'POST', signal, body: action === 'reset' ? undefined : support});
      if (response.status === 503) {
        if (command === 'idle') command = action;
        return;
      }
      if (!response.ok) throw new Error(await response.text());
      const snapshot = await response.json();
      const {positions, rotations, motion, fallen, time} = snapshot;
      if (!Number.isFinite(time) || positions?.length !== bodyCount * 3 || rotations?.length !== bodyCount * 9 ||
          !positions.every(Number.isFinite) || !rotations.every(Number.isFinite)) {
        throw new Error('Invalid AgiBot pose from the walking runtime');
      }
      const contacts = walkingContactCenters(snapshot);
      if (contacts) {
        support = sampleSupport(contacts.primary, positions, contacts.secondary);
        wind = sampleWind?.(positions[0], positions[1]);
      }
      present(snapshot, action, contacts);
      report(fallen ? oceanLegend.fallen : [oceanLegend.walkingSource,motion,oceanLegend.walkKeys].join(' · '));
      simulationTime = time;
      resolvePose();
    } catch (error) {
      failed=true;
      rejectPose(error);
      if (!signal.aborted) report(error.message);
    } finally {
      const next=poll(failed,performance.now()-started);
      if (!signal.aborted && next.retry) timer=setTimeout(step,next.delayMs);
    }
  }
  void step();
  await firstPose;
  return {
    command(action) { command = action; },
    clock() { return simulationTime; },
    setPaused(value) { paused = value; },
  };
}
