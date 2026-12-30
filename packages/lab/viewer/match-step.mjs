import {FleetClock,FleetComponent,FleetDeadline,FleetDispatch,FleetObservation} from './generated/flight.mjs';
import volumes from './vehicle-volumes.json' with {type:'json'};

// Each worker can expose a different instrument order. Resolve the fields
// once per seat, then send only the outputs used by its shared flow materials.
export function fleetFlow(slots) {
  const fields = new Set();
  for (const box of volumes) {
    if (!box.fleet) continue;
    for (const name of [box.drive,box.stopAt,box.lengthDrive,box.spreadDrive]) {
      if (name && Number.isInteger(slots[name])) fields.add(name);
    }
  }
  const sample = {};
  return instruments => {
    for (const name of fields) sample[name] = instruments[slots[name]];
    return sample;
  };
}

// Same row layout as traffic/arena/frame.rs. Rigid-body observations, discrete
// switches and the six eight-channel mount poses all belong to the same tick.
export const carriedSlots = 6;
const carriedChannels = carriedSlots * 8;
export function fleetWriter(roster, firing) {
  const stride = 7 + 6 + carriedChannels;
  const values = new Float64Array(stride * roster.length);
  return function pack(frames) {
    for (let i = 0; i < frames.length; i++) {
      const {slots, manual} = roster[i];
      const {poses, instruments, carried} = frames[i];
      const flight = FleetObservation({
        hudHeading:instruments[slots.hudHeading],hudPitch:instruments[slots.hudPitch],
        height:instruments[slots.heightAboveAirport],crashTime:instruments[slots.crashTime],
        terrain:instruments[slots.terrainAlert]??0,pullUp:instruments[slots.pullUpAlert]??0,
      });
      roster[i].flight = flight;
      const offset = i * stride;
      values.set(poses.subarray(0, 3), offset);
      values[offset+3] = flight.heading;
      values[offset+4] = flight.pitch;
      values[offset+5] = instruments[slots.hudBank];
      values[offset+6] = instruments[slots.heightAboveAirport];
      values[offset+7] = flight.crashed;
      values[offset+8] = +manual;
      values[offset+9] = +(manual && firing('missile'));
      values[offset+10] = +(manual && firing('cannon'));
      values[offset+11] = +(manual && firing('flare'));
      values[offset+12] = +(manual && firing('chaff'));
      if (carried) {
        if (carried.length !== carriedChannels) throw Error('Incomplete mount poses');
        values.set(carried, offset+13);
      } else values.fill(0, offset+13, offset+stride);
    }
    return values;
  };
}

// Compare the same component snapshot the player last accepted, including
// damage incurred between samples while the controller holds a reference.
export function fleetCommand(seat,pilot,batch) {
  const changed=pilot.components.some((health,i)=>health!==seat.components[i]);
  const command=FleetDispatch({sampling:+batch.sample,manual:+seat.manual,
    departing:seat.departing,changed:+changed});
  let loss;
  if(command.sendDamage){
    seat.components=pilot.components;
    loss=Float64Array.from(pilot.components,health=>FleetComponent({health}).damage);
  }
  return {step:batch.stepSize,count:batch.count,budgetMs:batch.budgetMs,loss,
    follow:command.follow?pilot.reference:undefined};
}

// The worker retains only the unconsumed part of the current sample window.
export function fleetClock(reduced) {
  let remaining = 0;
  return rate => {
    const packet = FleetClock({reduced:+reduced,remaining,rate,batching:1});
    remaining = packet.nextRemaining;
    const {stepSize,count,budgetMs,periodMs} = packet;
    return {sample:!!packet.sampleInputs,stepSize,count,budgetMs,periodMs};
  };
}

export function fleetDeadline(previous, now, periodMs, rate) {
  return now + FleetDeadline({lateMs:now-previous,periodMs,rate,batching:1}).delayMs;
}
