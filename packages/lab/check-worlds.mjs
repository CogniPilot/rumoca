import assert from 'node:assert/strict';
import {joinFleetRoom} from './viewer/fleet-room.mjs';
import {heldVessel, launchAddress, noEntity, pageWorld, worldChannel, worldRooms, worlds} from './viewer/worlds.mjs';

// A second world, as the table will hold one: its own page and systems.
const table = {...worlds, quarry: {model: 'RumPakStd.Worlds.Quarry.World', page: './worlds/quarry/', entities: {drone: 'Rdd2'}}};
const sim = new URL('./viewer/', import.meta.url).href;

// A page presents the world whose page it is, and no other page presents one.
assert.equal(pageWorld(sim, table), 'empty');
assert.equal(pageWorld(sim + 'empty.html', table), 'empty');
assert.equal(pageWorld(sim + 'purdue-airport.html?system=f16', table), 'purdue-airport');
assert.equal(pageWorld(sim + 'ocean.html?menu=1#top', table), 'ocean');
assert.equal(pageWorld(sim + 'worlds/quarry/', table), 'quarry');
assert.equal(pageWorld(sim + 'worlds/quarry/index.html', table), 'quarry');
assert.equal(pageWorld(sim + 'onrt.html', table), 'basin');
for (const other of ['onrt-propeller.html', 'yru-tunnel.html', 'worlds/', 'worlds/quarry/extra.html', 'sitl/']) {
  assert.equal(pageWorld(sim + other, table), undefined, other + ' is not a world');
}
assert.equal(pageWorld(undefined, table), undefined);

// A room or topic is named within its world.
assert.equal(worldChannel('ocean', 'regatta', table), 'ocean/regatta');
assert.notEqual(worldChannel('ocean', 'regatta', table), worldChannel('quarry', 'regatta', table));
assert.throws(() => worldChannel(undefined, 'regatta', table), /does not present a world/);
assert.throws(() => worldChannel('tunnel', 'regatta', table), /does not present a world/);
assert.throws(() => worldChannel('toString', 'regatta', table), /does not present a world/);
// A world that holds its vessel has no rooms.
assert.deepEqual(Object.keys(table).filter(world => !worldRooms(world, table)), ['indianapolis', 'purdue-airport', 'empty', 'coastal-drive', 'basin']);
assert.throws(() => worldChannel('basin', 'regatta', table), /no multiplayer rooms/);
assert.throws(() => worldChannel('ocean', '', table), /needs a name/);

// The room module joins the network room and the same-browser channel under that name.
function joined(world) {
  const names = {};
  const Native = globalThis.BroadcastChannel;
  globalThis.BroadcastChannel = function (name) {
    names.local = name;
    return {postMessage() {}, close() {}};
  };
  try {
    const network = {getPeers: () => ({}), reannounce() {}, leave() {}};
    const transport = {selfId: 'a', joinRoom: (config, name) => { names.network = name; return network; }};
    joinFleetRoom(transport, {appId: 'check'}, 'regatta', undefined, world).leave();
  } finally {
    globalThis.BroadcastChannel = Native;
  }
  return names;
}
assert.deepEqual(joined('ocean'), {local: 'ocean-web/check/ocean/regatta', network: 'ocean/regatta'});
// Node has no page, so a room without a stated world is refused, as it is on a page that is not a world.
assert.throws(() => joined(undefined), /does not present a world/);
assert.throws(() => joined('quarry'), /does not present a world/);
assert.throws(() => joined('basin'), /no multiplayer rooms/);

// A setup starts on this page when it presents the chosen world, and on the world's page otherwise.
assert.equal(launchAddress('ocean', 'hobie', 'harbor-1', undefined, sim + 'ocean.html?menu=1', table), null);
assert.equal(launchAddress('quarry', 'drone', 'pad-2', undefined, sim, table), sim + 'worlds/quarry/?system=drone&spawn=pad-2');
assert.equal(launchAddress('quarry', 'drone', '', {room: 'regatta', fleet: 3}, sim, table), sim + 'worlds/quarry/?system=drone&room=regatta&join=1&fleet=3');
assert.equal(launchAddress('quarry', 'drone', '', {room: 'n-abc', fleet: 1, name: 'Pit lane', host: true}, sim, table),
  sim + 'worlds/quarry/?system=drone&room=n-abc&join=1&fleet=1&fleetName=Pit+lane&host=1');
assert.equal(launchAddress('quarry', 'drone', '', undefined, sim + 'index.html', table), sim + 'worlds/quarry/?system=drone');
assert.equal(launchAddress('empty', 'defender', '', undefined, sim, table), sim + 'empty.html?system=defender');
assert.equal(launchAddress('empty', noEntity, '', undefined, sim + 'ocean.html', table), sim + '?empty=1');
assert.equal(launchAddress('empty', noEntity, '', undefined, sim + 'empty.html', table), sim + '?empty=1');
assert.equal(launchAddress('empty', noEntity, '', undefined, sim, table), null);
assert.equal(launchAddress('coastal-drive', 'defender-110', '', undefined, sim + 'index.html?pack=extra.json', table),
  sim + 'coastal-drive/index.html?world=coastal-drive&entity=defender-110&pack='+encodeURIComponent(sim+'extra.json'));
assert.throws(() => launchAddress('coastal-drive', 'defender-110', '', {room: 'regatta', fleet: 1}, sim, table), /no multiplayer rooms/);
assert.throws(() => launchAddress('quarry', 'hobie', '', undefined, sim, table), /entity is unavailable/);
assert.throws(() => launchAddress('tunnel', 'model', '', undefined, sim, table), /does not present a world/);
// A world that holds its vessel starts on its page as it is, alone.
assert.equal(launchAddress('basin', heldVessel, '', undefined, sim, table), sim + 'onrt.html');
assert.equal(launchAddress('basin', heldVessel, '', undefined, sim + 'onrt.html', table), null);
assert.throws(() => launchAddress('basin', 'hobie', '', undefined, sim, table), /entity is unavailable/);
assert.throws(() => launchAddress('basin', heldVessel, '', {room: 'regatta', fleet: 1}, sim, table), /no multiplayer rooms/);

console.log('Worlds passed: pages, room names and launch addresses for ' + Object.keys(table).join(' and ') + '.');
