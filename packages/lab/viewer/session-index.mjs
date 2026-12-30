import widgets, {fidelityOrder} from './gui-actions.mjs';
import {tileSpawn} from './generated/scene-projections.mjs';

const base = widgets.fidelity.initialValue;
const defaultHeading = tileSpawn(0,0,0,0,0,0,0,0).compass;
const ranks = new Map(fidelityOrder.map((id, rank) => [id, rank]));

export async function sessionIndex(signal) {
  if (!document.body.hasAttribute('data-sessions')) return;
  return fetchSessionIndex(signal);
}

export async function fetchSessionIndex(signal) {
  const url = new URL('./sessions/index.json', import.meta.url);
  const response = await fetch(url, {signal, cache:'no-cache'});
  if (!response.ok) throw Error('Cannot load the prepared sessions.');
  const {version, placements} = await response.json();
  if (!/^[a-f0-9]{16}$/.test(version) || !Array.isArray(placements)) {
    throw Error('Unknown session index format.');
  }
  return {version,placements};
}

// The placement key includes the fidelity. A default lookup must still
// return the full model when a variant happens to sort ahead of it.
export function sessionsAt(index, world, entity, point) {
  if (!index || !entity || !point) return [];
  const model = world.environment ?? world.model;
  const links = JSON.stringify(entity.visualization?.links ?? []);
  // Native catalogs store single precision metres and radians.
  const same = (a,b) => Math.fround(a) === Math.fround(b);
  return index.placements.filter(p =>
    p.world === model && p.entity === entity.key && p.spawn === point.id &&
    point.positionENU.every((x,i) => same(x,p.positionEnu[i])) &&
    same(point.heading ?? defaultHeading,p.heading) && JSON.stringify(p.links) === links);
}

export function sessionAt(index, world, entity, point, fidelity = base) {
  return sessionsAt(index,world,entity,point).find(p => (p.fidelity?.id ?? base) === fidelity);
}

// The file order is sorted by digest. Present the reference first and then
// the progressively cheaper tiers, keeping custom pack choices accessible.
export function physicsChoices(entries) {
  const rank = entry => ranks.get(entry.fidelity.id) ?? ranks.size;
  const compare = (a,b) => a < b ? -1 : a > b ? 1 : 0;
  return entries.filter(entry => entry.fidelity).sort((a,b) =>
    rank(a)-rank(b) || compare(a.fidelity.label,b.fidelity.label) || compare(a.fidelity.id,b.fidelity.id));
}

export function selectPhysics(entries, requested) {
  const id=requested || base;
  const entry=entries.find(row => (row.fidelity?.id ?? base) === id);
  if (!entry) throw Error('Physics setting “'+id+'” is unavailable at this start.');
  return entry;
}
