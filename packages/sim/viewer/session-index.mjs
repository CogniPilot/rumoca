export async function sessionIndex(signal) {
  if (!document.body.hasAttribute('data-sessions')) return;
  const url = new URL('./sessions/index.json', import.meta.url);
  const response = await fetch(url, {signal, cache:'no-cache'});
  if (!response.ok) throw Error('Cannot load the prepared sessions.');
  const {version, placements} = await response.json();
  if (!/^[a-f0-9]{16}$/.test(version) || !Array.isArray(placements)) {
    throw Error('Unknown session index format.');
  }
  return {version,placements};
}

export function sessionAt(index, world, entity, point) {
  if (!index || !entity || !point) return;
  const model = world.environment ?? world.model;
  const entry = index.placements.find(p => p.world === model && p.entity === entity.key && p.spawn === point.id);
  if (!entry) return;
  // Native catalogs store single precision metres and radians.
  const same = (a,b) => Math.fround(a) === Math.fround(b);
  if (!point.positionENU.every((x,i) => same(x,entry.positionEnu[i])) ||
      !same(point.heading ?? Math.PI/2,entry.heading) ||
      JSON.stringify(entry.links) !== JSON.stringify(entity.visualization?.links ?? [])) return;
  return entry;
}
