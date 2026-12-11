// The worlds this viewer presents. Each has the library model it stands for,
// the page that presents it, the module that states its multiplayer protocol
// id, and the library system behind each system the page offers. A world may
// also name a module that gives the setup page its spawn points and map. A
// page that is not listed here is not a world and cannot join a multiplayer
// room.
export const worlds = Object.freeze({
  ocean: {
    model: 'Rumoca.Worlds.Ocean.World',
    page: './',
    protocol: './fleet-protocol.mjs',
    picker: './ocean-picker.mjs',
    systems: {
      hobie: 'Sailboat.Hobie16',
      sloop: 'Sailboat.PilothouseSloop',
      diver: 'Diver.ScubaDiver',
      motorboat: 'Powerboat.SeaRaySundancer320',
      whaler: 'Powerboat.BostonWhaler190',
      drone: 'Multirotor.Rdd2',
      sub: 'Submarine.Piccard',
      whale: 'MarineAnimal.Humpback',
      shark: 'MarineAnimal.GreatWhite',
      manta: 'MarineAnimal.MantaRay',
      gull: 'Bird.HerringGull',
      microduck: 'Humanoid.Microduck',
    },
  },
  city: {
    model: 'Rumoca.Worlds.City.World',
    page: './worlds/city/',
    protocol: './worlds/city/protocol.mjs',
    systems: {
      defender: 'GroundVehicle.Defender110',
    },
  },
});

const root = new URL('./', import.meta.url);
const pagePath = address => new URL(address, root).pathname.replace(/\/index\.html$/, '/');

// The world a page presents, or undefined for any other page.
export function pageWorld(address = globalThis.location?.href, table = worlds) {
  if (!address) return undefined;
  const path = pagePath(address);
  return Object.keys(table).find(id => pagePath(table[id].page) === path);
}

function known(world, table) {
  if (typeof world !== 'string' || !Object.hasOwn(table, world)) throw new Error('This page does not present a world.');
  return world;
}

// The network name of a room or directory topic in a world. Names of
// different worlds never coincide, so players in different worlds never meet.
export function worldChannel(world, name, table = worlds) {
  if (typeof name !== 'string' || !name) throw new Error('A room needs a name.');
  return known(world, table) + '/' + name;
}

// A world's multiplayer protocol id. Players whose ids differ cannot share a
// room; the server list shows such a server as another version.
export async function worldProtocol(world, table = worlds) {
  const {fleetProtocol} = await import(new URL(table[known(world, table)].protocol, root).href);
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
// invitation to it: the world's page joins the room.
export function launchAddress(world, system, spawnPoint, room, here = globalThis.location?.href, table = worlds) {
  const entry = table[known(world, table)];
  if (!Object.hasOwn(entry.systems, system)) throw new Error('This system is unavailable in this world.');
  if (pageWorld(here, table) === world) return null;
  const address = new URL(entry.page, new URL('./', here));
  address.searchParams.set('system', system);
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
