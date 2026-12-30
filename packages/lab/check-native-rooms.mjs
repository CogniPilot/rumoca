// Cross the real Trystero WebRTC wire with the native peer, without a public relay or game server.
import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {createRequire} from 'node:module';
import {setTimeout as delay} from 'node:timers/promises';

const [url, binary] = process.argv.slice(2);
if (!binary) throw Error('Usage: node check-native-rooms.mjs SIM_URL PATH_TO_PEER_CHECK');
const require = createRequire(import.meta.url);
const {chromium} = require(process.env.PLAYWRIGHT_MODULE ?? 'playwright-core');
const {WebSocketServer} = require(process.env.WS_MODULE ?? 'ws');

function relay(client) {
  const subscriptions = new Map();
  client.forward = event => {
    for (const [key, filter] of subscriptions) {
      if (filter.kinds && !filter.kinds.includes(event.kind)) continue;
      if (filter['#x'] && !event.tags.some(([k,v]) => k === 'x' && filter['#x'].includes(v))) continue;
      client.send(JSON.stringify(['EVENT', key, event]));
    }
  };
  client.on('message', message => {
    const [op, arg, filter] = JSON.parse(message);
    if (op === 'REQ') {
      subscriptions.set(arg, filter);
      client.send(JSON.stringify(['EOSE', arg]));
    } else if (op === 'EVENT') {
      for (const receiver of server.clients) receiver.forward(arg);
      client.send(JSON.stringify(['OK', arg.id, true, '']));
    } else if (op === 'CLOSE') subscriptions.delete(arg);
  });
}

const browser = await chromium.launch({
  executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE,
  args: (process.env.PLAYWRIGHT_CHROMIUM_ARGS ?? '').split(' ').filter(Boolean),
});
const server = new WebSocketServer({port: 0, host: '127.0.0.1', maxPayload: 65536});
server.on('connection', relay);
await once(server, 'listening');
const {port} = server.address();
const native = spawn(binary, [String(port)], {stdio: ['ignore','pipe','inherit']});
const exit = once(native, 'exit');
let log = '';
native.stdout.on('data', text => { log += text; console.log(String(text).trim()); });

async function expectNative(message) {
  for (let n = 0; n < 250 && native.exitCode === null && !log.includes(message); n++) await delay(65);
  assert.ok(log.includes(message), 'native expected ' + message + ', received ' + log);
}

try {
  const page = await browser.newPage();
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  // Keep Chromium's local address space and avoid starting the vehicle simulation.
  await page.goto(new URL('./fleet-defaults.json', url).href);
  await page.evaluate(async port => {
    history.replaceState(null, '', './city.html');
    localStorage.setItem('ocean-web-network-v1', JSON.stringify({
      discoveryRelays: ['ws://127.0.0.1:' + port], stunServers: [], allowRelayFallback: false
    }));
    const {observeDirectory} = await import('./fleet-directory.mjs');
    window.closeDirectory = new AbortController();
    observeDirectory({signal:closeDirectory.signal, getFleet:() => ({fleet:8,count:3})});
    observeDirectory({signal:closeDirectory.signal,
      onList: list => {window.listings = list;}});
    const {joinCity,renderFrame} = await import('./worlds/city/peers.mjs');
    const frame = renderFrame(6);
    window.startPeer = async () => {
      window.got = null;
      const session = await joinCity({room:'regatta',fleet:7}, {frame});
      const pose = [12.5,-7,0,1,0,0,0];
      const data = [0,...pose,6,...Array(6).fill(pose).flat()];
      data[frame.links+35] = 15;
      const timer = setInterval(() => {
        session.send(data,performance.now());
        const remote = [...session.poses(performance.now())][0]?.[2];
        if (remote) window.got = [remote[frame.pose],remote[frame.links+15],session.count];
      }, 40);
      window.endPeer = () => {clearInterval(timer);return session.leave();};
    };
  }, port);
  await page.waitForFunction(() => listings.some(row => row.fleet === 7), null, {timeout:20000});
  await expectNative('discovered');
  for (let n = 1; n <= 2; n++) {
    await page.evaluate(() => startPeer());
    await page.waitForFunction(() => !!window.got, null, {timeout:30000});
    assert.deepEqual(await page.evaluate(() => got), [-2.75,9.25,2]);
    await expectNative('received ' + n);
    await page.evaluate(() => endPeer());
    if (n === 1) await expectNative('left');
  }
  await page.evaluate(() => closeDirectory.abort());
  assert.deepEqual(errors, []);
  assert.equal((await exit)[0], 0);
  console.log('City discovery, poses, six links, leave and rejoin passed between Rust and Chromium.');
} finally {
  if (native.exitCode === null) native.kill();
  await browser.close();
  for (const client of server.clients) client.terminate();
  server.close();
}
