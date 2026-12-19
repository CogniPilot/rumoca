// The pinned ArduPilot streams the page's telemetry on its own: with ArduPilot's default parameters and
// viewer/sitl/rdd2.parm, ATTITUDE, GLOBAL_POSITION_INT and SYS_STATUS arrive on serial0 without the ground
// station asking for them. A stream-rate parameter the build does not register sets nothing, and then only
// HEARTBEAT arrives, so this fails when rdd2.parm and the pinned build disagree on those names.
//
// The firmware runs unmodified in a headless browser against a stationary vehicle: each servo datagram is
// answered with one sensor line at its frame time. Nothing is sent to the firmware's serial port.
// It fetches what the page fetches: the pinned build and ArduPilot's default parameters at that commit.
//
//   PLAYWRIGHT_MODULE=... node packages/sim/check-sitl-telemetry.mjs
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {createServer} from 'node:http';
import {extname, join, normalize, sep} from 'node:path';
import {fileURLToPath} from 'node:url';

if (!process.env.PLAYWRIGHT_MODULE) throw new Error('Usage: PLAYWRIGHT_MODULE=... node packages/sim/check-sitl-telemetry.mjs');
const {chromium} = await import(process.env.PLAYWRIGHT_MODULE + '/index.mjs');
const viewer = fileURLToPath(new URL('./viewer/', import.meta.url));
const types = {'.html': 'text/html', '.mjs': 'text/javascript', '.js': 'text/javascript', '.parm': 'text/plain', '.json': 'application/json'};
const probe = String.raw`<!doctype html><meta charset="utf-8"><title>SITL telemetry</title>
<script type="module">
const ap = new Worker('/viewer/sitl/ardupilot-worker.mjs', {type: 'module'});
const link = new MessageChannel();
const counts = {}, logs = []; let datagrams = 0, buffer = new Uint8Array(0);
window.probe = {counts, logs, get datagrams() { return datagrams; }, isolated: crossOriginIsolated};
// A stationary vehicle on the ground: answer each servo datagram with one sensor line at its frame time.
link.port2.onmessage = ({data}) => {
  const bytes = data instanceof Uint8Array ? data : new Uint8Array(data), view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
  if (bytes.length < 8) return;
  const rate = view.getUint16(2, true) || 1200, frame = view.getUint32(4, true);
  datagrams++;
  const line = JSON.stringify({timestamp: frame / rate, imu: {gyro: [0, 0, 0], accel_body: [0, 0, -9.80665]}, position: [0, 0, 0], attitude: [0, 0, 0], velocity: [0, 0, 0]}) + '\n';
  link.port2.postMessage(new TextEncoder().encode('\n' + line));
};
ap.onmessage = ({data}) => {
  if (data.type === 'log' || data.type === 'build') logs.push(data.type === 'log' ? data.text : 'build ' + data.id + ' ' + data.commit);
  if (data.type !== 'mavlink') return;
  const joined = new Uint8Array(buffer.length + data.bytes.length); joined.set(buffer); joined.set(data.bytes, buffer.length); buffer = joined;
  let i = 0;
  while (i < buffer.length) {
    if (buffer[i] !== 0xFD) { i++; continue; }
    if (i + 12 > buffer.length) break;
    const length = buffer[i + 1], signed = buffer[i + 2] & 1, total = 12 + length + (signed ? 13 : 0);
    if (i + total > buffer.length) break;
    const id = buffer[i + 7] | buffer[i + 8] << 8 | buffer[i + 9] << 16;
    counts[id] = (counts[id] ?? 0) + 1; i += total;
  }
  buffer = buffer.slice(i);
};
ap.onerror = e => logs.push('worker error ' + e.message);
ap.postMessage({type: 'start', physics: link.port1, speedup: 1}, [link.port1]);
</script>`;
// pthreads need a cross-origin isolated page; the firmware and the default parameters come from other origins.
const isolation = {'cross-origin-opener-policy': 'same-origin', 'cross-origin-embedder-policy': 'credentialless'};
const server = createServer(async (request, response) => {
  const path = normalize(decodeURIComponent(new URL(request.url, 'http://localhost').pathname));
  if (path === '/probe.html') { response.writeHead(200, {'content-type': types['.html'], ...isolation}); response.end(probe); return; }
  const file = join(viewer, path.replace(/^\/viewer\//, ''));
  if (!path.startsWith('/viewer/') || !file.startsWith(viewer.endsWith(sep) ? viewer : viewer + sep)) { response.writeHead(404); response.end(); return; }
  try {
    const bytes = await readFile(file);
    response.writeHead(200, {'content-type': types[extname(file)] ?? 'application/octet-stream', ...isolation});
    response.end(bytes);
  } catch { response.writeHead(404); response.end(); }
}).listen(0, '127.0.0.1');
await new Promise(resolve => server.once('listening', resolve));
const browser = await chromium.launch();
try {
  const page = await browser.newPage();
  await page.goto('http://127.0.0.1:' + server.address().port + '/probe.html');
  const read = () => page.evaluate(() => ({counts: {...window.probe.counts}, datagrams: window.probe.datagrams, isolated: window.probe.isolated, logs: window.probe.logs.slice(0, 20)}));
  // HEARTBEAT 0, SYS_STATUS 1, ATTITUDE 30, GLOBAL_POSITION_INT 33.
  const streamed = state => [1, 30, 33].every(id => (state.counts[id] ?? 0) >= 5);
  let state = await read();
  for (let waited = 0; waited < 90 && !streamed(state); waited += 2) { await page.waitForTimeout(2000); state = await read(); }
  const context = JSON.stringify(state);
  assert.ok(state.isolated, 'the probe page is cross-origin isolated');
  assert.ok(state.datagrams > 0, 'ArduPilot sent servo datagrams to its simulator: ' + context);
  assert.ok((state.counts[0] ?? 0) > 0, 'ArduPilot sent a HEARTBEAT: ' + context);
  assert.ok(streamed(state), 'SYS_STATUS, ATTITUDE and GLOBAL_POSITION_INT each arrived five times unrequested: ' + context);
  console.log('SITL telemetry passed: SYS_STATUS ' + state.counts[1] + ', ATTITUDE ' + state.counts[30] + ', GLOBAL_POSITION_INT ' + state.counts[33]
    + ' unrequested, over ' + state.counts[0] + ' heartbeats.');
} finally {
  await browser.close();
  server.close();
}
