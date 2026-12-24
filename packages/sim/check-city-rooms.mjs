import assert from 'node:assert/strict';
import {createRequire} from 'node:module';
import {requireWebGL2} from './webgl-probe.mjs';

// City multiplayer in one headless browser: two City pages given one room see
// each other move; a page of another world given the same room name does not
// join them; a page that speaks another protocol version is refused in words;
// and a City server hosted from the setup page is listed there under City
// only, and joining it from the list lands on the City page in that room.
const [trial] = process.argv.slice(2);
if (!trial) throw new Error('Usage: PLAYWRIGHT_MODULE=... node packages/sim/check-city-rooms.mjs SIM_URL');
const {chromium} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright');
const browser = await chromium.launch({
  executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE,
  args: (process.env.PLAYWRIGHT_CHROMIUM_ARGS ?? '').split(' ').filter(Boolean),
});
try {
  await requireWebGL2(browser);
} catch (error) {
  await browser.close();
  throw error;
}

// Joins a room through the served room module on a blank page at an address, without a signaling service:
// pages of one browser find each other on the same-browser channel. Says hello with the given protocol id.
async function joinBare([room, protocol]) {
  const {joinFleetRoom} = await import(new URL('/sim/fleet-room.mjs', location.href).href);
  const network = {getPeers: () => ({}), reannounce() {}, leave() {}, makeAction: () => ({send: async () => {}})};
  const transport = {selfId: crypto.randomUUID(), joinRoom: () => network};
  window.met = new Set();
  const joined = joinFleetRoom(transport, {appId: 'rumoca-sim'}, room);
  const hello = joined.makeAction('city-hello');
  joined.onPeerJoin = peer => { window.met.add(peer); if (protocol) void hello.send(protocol, {target: peer}); };
}

try {
  const context = await browser.newContext({ignoreHTTPSErrors: true, viewport: {width: 800, height: 500}});
  const errors = [];
  const room = 'check-' + Date.now().toString(36);
  const city = async () => {
    const page = await context.newPage();
    page.on('pageerror', error => errors.push(error.message));
    await page.goto(new URL('./city.html?system=defender&room=' + room + '&join=1', trial).href);
    await page.waitForFunction(() => document.getElementById('startupScreen').hidden, null, {timeout: 120000, polling: 250});
    return page;
  };
  const bare = async (path, protocol) => {
    const page = await context.newPage();
    const address = new URL(path, trial);
    await page.route(url => url.pathname === address.pathname, route => route.fulfill({contentType: 'text/html', body: '<title>Room check</title>'}));
    await page.goto(address.href);
    await page.evaluate(joinBare, [room, protocol]);
    return page;
  };
  const state = page => page.$eval('#readout', readout => ({...readout.dataset, text: readout.textContent}));

  // Two City pages in one room see each other, and each sees the other move.
  const first = await city(), second = await city();
  for (const page of [first, second]) {
    await page.waitForFunction(() => document.getElementById('readout').dataset.players === '2' && document.getElementById('readout').dataset.peerNorth !== '',
      null, {timeout: 120000, polling: 250});
  }
  const before = await state(second);
  await first.bringToFront();
  await first.keyboard.down('KeyW');
  await second.waitForFunction(north => Math.abs(Number(document.getElementById('readout').dataset.peerNorth) - north) > 2,
    Number(before.peerNorth), {timeout: 120000, polling: 250});
  await first.keyboard.up('KeyW');
  const driver = await state(first), watcher = await state(second);
  assert.ok(Math.abs(watcher.peerNorth - driver.north) < 5 && Math.abs(watcher.peerEast - driver.east) < 5,
    'the watcher draws the driver near where the driver is: ' + JSON.stringify([watcher.peerEast, watcher.peerNorth, driver.east, driver.north]));
  assert.match(watcher.text, /2 players/);

  // A page of another world given the same room name joins a different room.
  const ocean = await bare('./ocean.html');
  await ocean.waitForTimeout(4000);
  assert.equal(await ocean.evaluate(() => window.met.size), 0, 'the Ocean page meets nobody');
  assert.equal((await state(first)).players, '2', 'and City still has its two players');

  // A City page that speaks another protocol version is not let in, and both sides are told why.
  const old = await bare('./city.html', 'city-pose@0:defender@0');
  await first.waitForFunction(() => /another version of Rumoca Sim/.test(document.getElementById('readout').textContent), null, {timeout: 60000, polling: 250});
  assert.equal((await state(first)).players, '2', 'the other version is not counted as a player');

  // Host a City server from the setup page.
  const setup = async () => {
    const page = await context.newPage();
    page.on('pageerror', error => errors.push(error.message));
    await page.goto(new URL('./ocean.html', trial).href);
    await page.waitForSelector('#vehiclePicker[open]');
    await page.waitForFunction(() => !document.getElementById('scenario-download').disabled, null, {timeout: 60000});
    await page.selectOption('#worldType', 'city');
    await page.waitForFunction(() => document.getElementById('vehicleType').value === 'defender');
    await page.click('#pickFleet');
    return page;
  };
  const server = 'Check ' + room.slice(-4);
  const host = await setup();
  await host.check('#fleetBrowser input[value="host"]');
  await host.fill('#fleetName', server);
  await Promise.all([host.waitForURL(url => url.pathname.endsWith('/sim/city.html')), host.click('#launchFleet')]);
  const hosted = new URL(host.url()).searchParams;
  assert.equal(hosted.get('join'), '1');
  assert.equal(hosted.get('fleetName'), server);
  await host.waitForFunction(() => /waiting for other players/.test(document.getElementById('readout').textContent), null, {timeout: 120000, polling: 250});

  // The setup page lists it under City and not under Ocean, and joining it lands in the host's room.
  const guest = await setup();
  const listed = name => [...document.querySelectorAll('#publicFleets label')].some(label => label.textContent === name);
  await guest.waitForFunction(listed, server, {timeout: 60000, polling: 250});
  await guest.selectOption('#worldType', 'ocean');
  await guest.waitForTimeout(15000);
  assert.equal(await guest.evaluate(listed, server), false, 'Ocean\'s list does not show the City server');
  await guest.selectOption('#worldType', 'city');
  await guest.waitForFunction(listed, server, {timeout: 60000, polling: 250});
  await guest.check('#publicFleets input[value="' + hosted.get('room') + '"]');
  await Promise.all([guest.waitForURL(url => url.pathname.endsWith('/sim/city.html')), guest.click('#launchFleet')]);
  assert.equal(new URL(guest.url()).searchParams.get('room'), hosted.get('room'));
  for (const page of [host, guest]) {
    await page.waitForFunction(() => /2 players/.test(document.getElementById('readout').textContent), null, {timeout: 120000, polling: 250});
  }

  assert.deepEqual(errors, []);
  console.log('City rooms passed: two City pages met in ' + room + ' and one saw the other drive; an Ocean page with the same room name met nobody; another protocol version was refused in words; '
    + 'a City server hosted from the setup page was listed under City and not under Ocean, and a guest joined it from the list.');
} finally {
  await browser.close();
}
