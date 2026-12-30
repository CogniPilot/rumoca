import assert from 'node:assert/strict';
import {createRequire} from 'node:module';

// Two pages of one browser join a room through the served room module. On the
// Ocean page they meet; a page that is not a world cannot join at all.
const [trial] = process.argv.slice(2);
if (!trial) throw new Error('Usage: PLAYWRIGHT_MODULE=... node packages/lab/check-world-rooms.mjs SIM_URL');
const {chromium} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright');

// Joins without a signaling service: pages of one browser find each other on the same-browser channel.
async function join(room) {
  const {joinFleetRoom} = await import('./fleet-room.mjs');
  const network = {getPeers: () => ({}), reannounce() {}, leave() {}, makeAction: () => ({send: async () => {}})};
  const transport = {selfId: crypto.randomUUID(), joinRoom: (config, name) => { window.networkRoom = name; return network; }};
  window.peers = new Set();
  window.fleet = joinFleetRoom(transport, {appId: 'check'}, room);
  window.fleet.onPeerJoin = peer => window.peers.add(peer);
  return window.networkRoom;
}

const browser = await chromium.launch({executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE});
try {
  const context = await browser.newContext({ignoreHTTPSErrors: true});
  const open = async path => {
    const page = await context.newPage();
    // The address and the room module are all this check needs; no page's own content is loaded.
    await page.route(url => /\.html$|\/$/.test(url.pathname), route => route.fulfill({contentType: 'text/html', body: '<title>Room check</title>'}));
    await page.goto(new URL(path, trial).href, {waitUntil: 'domcontentloaded'});
    return page;
  };
  const room = 'check-' + Date.now().toString(36);
  const first = await open('./ocean.html'), second = await open('./ocean.html?menu=configure');
  assert.equal(await first.evaluate(join, room), 'ocean/' + room);
  assert.equal(await second.evaluate(join, room), 'ocean/' + room);
  await Promise.all([first, second].map(page => page.waitForFunction(() => window.peers.size === 1, null, {timeout: 20000})));

  const alone = await open('./ocean.html');
  await alone.evaluate(join, room + '-other');
  await alone.waitForTimeout(3000);
  assert.equal(await alone.evaluate(() => window.peers.size), 0, 'a page in another room meets nobody');
  assert.equal(await first.evaluate(() => window.peers.size), 1, 'and is not seen from the first room');

  const basin = await open('./onrt.html');
  await assert.rejects(basin.evaluate(join, room), /no multiplayer rooms/, 'the model basin, which holds its vessel, cannot join a room');
  const other = await open('./wreck-mesh.html');
  await assert.rejects(other.evaluate(join, room), /does not present a world/, 'a page that is not a world cannot join a room');
  console.log('World rooms passed: two Ocean pages met in ocean/' + room + '; another room, the model basin and a page that is not a world did not join them.');
} finally {
  await browser.close();
}
