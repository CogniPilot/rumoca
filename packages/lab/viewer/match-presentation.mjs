import {FlightSample, FormationFrame, PilotCue} from './generated/flight.mjs';

// The worker has a compact arena status. The display also has the event log
// and committed sample times. Both bind to the same transition rules.
function decision(from, to, nowMs = 0, dueMs = 0, force = false) {
  const arena = to.arena, previous = from?.arena ?? arena;
  const cue = arena.pilots.some((pilot, i) => {
    const prior = previous.pilots[i] ?? pilot;
    return PilotCue({
      previousHealth:prior.health, health:pilot.health, previousRack:prior.rack, rack:pilot.rack,
      previousFlash:prior.flash, flash:pilot.flash, previousChaff:prior.defense.chaff,
      chaff:pilot.defense.chaff, previousFlares:prior.defense.flares, flares:pilot.defense.flares,
    }).changed;
  });
  return FormationFrame({
    nowMs, dueMs, budgetMs:to.budgetMs, forced:Number(!!force), hasPrevious:Number(!!from),
    previousFocus:from?.focus ?? to.focus, focus:to.focus,
    previousWinner:previous.winner ?? -1, winner:arena.winner ?? -1,
    previousCount:previous.pilots.length, count:arena.pilots.length, pilotCue:Number(cue),
    previousEvent:previous.events?.at(-1)?.id ?? -1, latestEvent:arena.events?.at(-1)?.id ?? -1,
    previousElapsed:previous.elapsed, elapsed:arena.elapsed, earlier:from?.time ?? to.time, later:to.time,
  });
}

export function matchPresentation() {
  let sent, due = 0;
  return function present(now, arena, focus, force, budgetMs = 0) {
    const next = {arena, focus, budgetMs, time:arena.elapsed};
    const {publish, nextDueMs} = decision(sent, next, now, due, force);
    due = nextDueMs;
    if (publish) sent = next;
    return Boolean(publish);
  };
}

// Rendering can run faster than a committed formation. Draw bodies, stores,
// effects and cockpit readings from one interval, with cuts on discrete events.
export function matchPlayback(api, signal) {
  let readouts;
  signal.addEventListener('abort', () => readouts?.free(), {once:true});
  function bind(names) {
    readouts?.free();
    readouts = new api.FlightReadouts(names);
  }
  function prepare(from, to) {
    if (!decision(from, to).blend) return;
    const prior = new Map(from.arena.shots.map(s => [s.id, s]));
    return t => {
      const blend = (earlier, later) => FlightSample({earlier, later, fraction:t}).value;
      const presentationTime = blend(from.time, to.time);
      const fleet = to.fleet.map((current,i) => {
        const before = from.fleet[i];
        const poses = api.samplePoses(before.poses, current.poses, t, false);
        const carried = current.carried && api.samplePoses(before.carried, current.carried, t, true);
        return {...current, poses, carried};
      });
      const shots = to.arena.shots.map(shot => {
        const origin = prior.get(shot.id)?.position;
        if (!origin) return shot;
        const position = shot.position.map((v,i) => blend(origin[i],v));
        return {...shot, position};
      });
      const arena = {...to.arena, elapsed:presentationTime, shots};
      const instruments = readouts.sample(from.instruments, to.instruments, t);
      return {...to, presentationTime, fleet, arena, instruments, poses:fleet[to.focus].poses};
    };
  }
  return {bind, prepare};
}
