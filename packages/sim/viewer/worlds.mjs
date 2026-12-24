// The worlds this viewer presents. Each has the library model it stands for,
// the page that presents it, the module that states its multiplayer protocol
// id, and the library system behind each system the page offers. A world may
// also name a module that gives the setup page its spawn points and map. A
// page that is not listed here is not a world and cannot join a multiplayer
// room.
//
// A world whose own model holds its vessel names that vessel instead of
// entities: its page offers no choice of system, and it has no multiplayer
// rooms.
export const worlds = Object.freeze({
  ocean: {
    model: 'RumPakStd.Worlds.Ocean.World',
    page: './ocean.html',
    protocol: './fleet-protocol.mjs',
    picker: './ocean-picker.mjs',
    entities: {
      hobie: 'Hobie16',
      sloop: 'PilothouseSloop',
      diver: 'ScubaDiver',
      motorboat: 'SeaRaySundancer320',
      whaler: 'BostonWhaler190',
      drone: 'Rdd2',
      sub: 'Piccard',
      whale: 'Humpback',
      shark: 'GreatWhite',
      manta: 'MantaRay',
      gull: 'HerringGull',
      microduck: 'Microduck',
    },
  },
  city: {
    model: 'RumPakStd.Worlds.City.World',
    page: './city.html',
    protocol: './worlds/city/protocol.mjs',
    previewOnly: ['agibot'],
    entities: {
      defender: 'Defender110',
      agibot: 'AgibotA3Ultra',
    },
  },
  indianapolis: {
    model: 'RumPakCities.Worlds.Indianapolis.World',
    previousModel: 'RumPakStd.Worlds.Indianapolis.World',
    page: './indianapolis.html',
    entities: {defender: 'Defender110'},
    solo: true,
  },
  empty: {
    model: 'RumPakStd.Worlds.Empty.World',
    page: './empty.html',
    emptyPage: './',
    entities: {defender: 'Defender110'},
    solo: true,
  },
  'coastal-drive': {
    model: 'RumPakStd.Worlds.CoastalDrive.World',
    page: './coastal-drive/index.html',
    manifest: './coastal-drive/pack.json',
    entities: {'defender-110': 'Defender110'},
    solo: true,
  },
  basin: {
    model: 'RumPakStd.Worlds.IihrWaveBasin.World',
    page: './onrt.html',
    vessel: 'ONR Tumblehome',
  },
});

// The one system the setup page lists for a world that holds its vessel.
export const heldVessel = 'vessel';
export const noEntity = 'none';

const root = new URL('./', import.meta.url);
const pagePath = address => new URL(address, root).pathname.replace(/\/index\.html$/, '/');

// The world a page presents, or undefined for any other page.
export function pageWorld(address = globalThis.location?.href, table = worlds) {
  if (!address) return undefined;
  const path = pagePath(address);
  return Object.keys(table).find(id => [table[id].page, table[id].emptyPage]
    .some(page => page && pagePath(page) === path));
}

function known(world, table) {
  if (typeof world !== 'string' || !Object.hasOwn(table, world)) throw new Error('This page does not present a world.');
  return world;
}

// Whether a world has multiplayer rooms: every world that systems enter.
export function worldRooms(world, table = worlds) {
  const entry = table[known(world, table)];
  return !entry.vessel && !entry.solo;
}

// Optional worlds are selectable once the site publishes their separately
// staged pack. The site lists the packs it holds (packs.json, site.mjs), so a
// page asks for a pack's manifest only when the site has it.
const read=address=>fetch(new URL(address,root),{signal:AbortSignal.timeout(3000)})
  .then(response=>{ if(!response.ok)throw new Error(address+' returned '+response.status); return response.json(); });
let coastalCatalog;
export function stagedCoastalWorld() {
  const id='coastal-drive', entry=worlds[id];
  return coastalCatalog ??= read('./packs.json')
    .then(staged=>staged.includes(id)?read(entry.manifest):null)
    .then(pack=>{
      const model=pack?.schema===1&&pack.worlds?.find(world=>world.id===id);
      const entities=pack?.entities?.filter(entity=>Object.hasOwn(entry.entities,entity.id)
        && entity.drives?.some(drive=>drive.world===id))??[];
      if(!model||!entities.length)return null;
      const labels=Object.fromEntries(entities.map(entity=>[entity.id,entity.name??entity.id]));
      return {id,...entry,name:model.name??model.id,labels};
    })
    .catch(()=>null);
}

export function catalogModelId(model) {
  return model.replace(/^RumPakStd\./, '');
}

export function modelAssetUrl(id, file) {
  return new URL(file, new URL('../library/models/' + id + '/', root));
}

export async function modelMetadata(id) {
  const response = await fetch(modelAssetUrl(id, 'model.json'));
  if (!response.ok) throw new Error('Missing model metadata for ' + id);
  return response.json();
}

export async function modelDisplayName(id) {
  return (await modelMetadata(id)).name;
}

let emptyDrive;
export function hasEmptyDrive() {
  return emptyDrive ??= fetch(new URL('./runtime/empty/manifest.json', root), {method:'HEAD', signal:AbortSignal.timeout(3000)})
    .then(response=>response.ok).catch(()=>false);
}

function withRooms(world, table) {
  if (!worldRooms(world, table)) throw new Error('This world has no multiplayer rooms.');
  return world;
}

// The network name of a room or directory topic in a world. Names of
// different worlds never coincide, so players in different worlds never meet.
export function worldChannel(world, name, table = worlds) {
  if (typeof name !== 'string' || !name) throw new Error('A room needs a name.');
  return withRooms(world, table) + '/' + name;
}

// A world's multiplayer protocol id. Players whose ids differ cannot share a
// room; the server list shows such a server as another version.
export async function worldProtocol(world, table = worlds) {
  const {fleetProtocol} = await import(new URL(table[withRooms(world, table)].protocol, root).href);
  if (typeof fleetProtocol !== 'string' || !fleetProtocol) throw new Error('This world states no multiplayer protocol.');
  return fleetProtocol;
}

// What a world adds to the setup page: `spawnPoints(system, multiplayer)` and
// `map(canvas, choose, signal)`. A world that names no module adds nothing.
export async function worldPicker(world, table = worlds) {
  const {picker} = table[known(world, table)];
  return picker ? import(new URL(picker, root).href) : {};
}

// Where a chosen setup starts: null when this page presents the world, and
// otherwise the address of the world's page. With a room, the address is an
// invitation to it: the world's page joins the room. A world that holds its
// vessel starts on its page as it is.
export function launchAddress(world, system, spawnPoint, room, here = globalThis.location?.href, table = worlds) {
  const entry = table[known(world, table)];
  const isEmpty = system === noEntity && entry.emptyPage;
  if (!isEmpty && !(entry.vessel ? system === heldVessel : Object.hasOwn(entry.entities, system))) throw new Error('This entity is unavailable in this world.');
  if (room) withRooms(world, table);
  const address = new URL(isEmpty ? entry.emptyPage : entry.page, new URL('./', here));
  if (pagePath(here) === pagePath(address)) return null;
  if (isEmpty || entry.vessel) {
    for (const pack of new URL(here).searchParams.getAll('pack')) address.searchParams.append('pack',new URL(pack,here).href);
    return address.href;
  }
  if (entry.manifest) {
    address.searchParams.set('world', world);
    address.searchParams.set('entity', system);
  } else address.searchParams.set('system', system);
  for (const pack of new URL(here).searchParams.getAll('pack')) address.searchParams.append('pack',new URL(pack,here).href);
  if (spawnPoint) address.searchParams.set('spawn', spawnPoint);
  if (room) {
    address.searchParams.set('room', room.room);
    address.searchParams.set('join', '1');
    address.searchParams.set('fleet', String(room.fleet));
    if (room.name) address.searchParams.set('fleetName', room.name);
    if (room.host) address.searchParams.set('host', '1');
  }
  return address.href;
}
