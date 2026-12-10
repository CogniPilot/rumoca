// The worlds this viewer presents. Each has the library model it stands for,
// the page that presents it, and the library system behind each system the
// page offers. A page that is not listed here is not a world and cannot join
// a multiplayer room.
export const worlds = Object.freeze({
  ocean: {
    model: 'Rumoca.Worlds.Ocean.World',
    page: './',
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

// Where a chosen setup starts: null when this page presents the world, and
// otherwise the address of the world's page.
export function launchAddress(world, system, spawnPoint, here = globalThis.location?.href, table = worlds) {
  const entry = table[known(world, table)];
  if (!Object.hasOwn(entry.systems, system)) throw new Error('This system is unavailable in this world.');
  if (pageWorld(here, table) === world) return null;
  const address = new URL(entry.page, new URL('./', here));
  address.searchParams.set('system', system);
  if (spawnPoint) address.searchParams.set('spawn', spawnPoint);
  return address.href;
}
