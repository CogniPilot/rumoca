import {walkingContactCenters} from './agibot-contact.mjs';
import {guardSampler} from './island-obstacles.mjs';

export function walkingWind(site, heading, windAt) {
  const c = Math.cos(heading), s = Math.sin(heading);
  return (x, y) => {
    const [e, n, up] = windAt(site[0] + c*x - s*y, site[1] + s*x + c*y);
    return [c*e + s*n, -s*e + c*n, up];
  };
}

export function supportPlanes(site, heading, heightAt, guards) {
  const sampleGuard = guards && guardSampler(guards), normal = [0, 0, 0];
  const c = Math.cos(heading), s = Math.sin(heading);
  const slope = [0, 0], planes = [];
  return (centers, positions, bodyCenters) => {
    const pelvis = centers.length / 3;
    const count = pelvis + 1 + bodyCenters.length / 3;
    for (let index = 0; index < count; index++) {
      const point = index < pelvis ? centers : index === pelvis ? positions : bodyCenters;
      const k = index < pelvis ? 3 * index : 3 * Math.max(0, index - pelvis - 1);
      const x = point[k], y = point[k + 1], z = point[k + 2];
      const east = site[0] + c*x - s*y, north = site[1] + s*x + c*y;
      const surface = heightAt(east, north, site[2] + z, slope) - site[2];
      const length = Math.hypot(slope[0], slope[1], 1);
      const groundGap = (z - surface) / length;
      // The pelvis plane measures height for the fall detector. It must
      // always reference the ground, even when a hand touches a rope.
      const railGap = index === pelvis ? undefined : sampleGuard?.(east, north, site[2] + z, groundGap, normal);
      if (railGap === undefined) {
        normal[0] = -slope[0] / length;
        normal[1] = -slope[1] / length;
        normal[2] = 1 / length;
      }
      const out = 4 * index;
      planes[out] = c*normal[0] + s*normal[1];
      planes[out + 1] = -s*normal[0] + c*normal[1];
      planes[out + 2] = normal[2];
      planes[out + 3] = (railGap ?? groundGap) - planes[out]*x - planes[out + 1]*y - normal[2]*z;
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

  const controls = 'W/S walk · A/D turn · V camera';
  let timer;
  signal.addEventListener('abort', () => {
    clearTimeout(timer);
    rejectPose(signal.reason);
  }, {once:true});
  async function step() {
    if (signal.aborted) return;
    if (paused || document.hidden) {
      timer = setTimeout(step, 250);
      return;
    }
    const started = performance.now();
    let interval = 20, retry = true;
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
      report(fallen ? 'AgiBot fell · Use Respawn to recover' : `AgiBot SONIC · ${motion} · ${controls}`);
      simulationTime = time;
      resolvePose();
    } catch (error) {
      if (simulationTime === undefined) {
        retry = false;
        rejectPose(error);
      }
      if (!signal.aborted) report(error.message);
      interval = 1000;
    } finally {
      if (!signal.aborted && retry) timer = setTimeout(step, Math.max(0, interval - (performance.now() - started)));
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
