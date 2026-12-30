// Explicit world, room, scenario and training URLs still belong to their hosts.
export function catalogLanding(address) {
  const params = address.searchParams;
  if (['training','join','room','fleet','host'].some(name=>params.has(name))) return;
  const menu = params.get('menu');
  const home = !/ocean\.html$/.test(address.pathname) &&
    [...params.keys()].every(key=>['renderer','method','choose','revision','pack'].includes(key));
  if (!home && menu!=='1' && menu!=='solo') return;
  const target = new URL('../library/',address);
  for (const key of ['renderer','method','choose','spawn','selected','revision','pack']) {
    for (const value of params.getAll(key)) target.searchParams.append(key,key==='pack'?new URL(value,address):value);
  }
  target.searchParams.set('sim','1');
  target.hash=address.hash;
  return target;
}
