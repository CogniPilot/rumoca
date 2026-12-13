// ArduPilot, unmodified, from the builds autopilot_wasm publishes (GPLv3; fetched at run time, never part of
// this repository). Emscripten's socket layer opens a WebSocket per UDP destination through the global
// WebSocket constructor, so this Worker supplies one before loading the module: the datagrams ArduPilot's
// JSON backend sends to its simulator port go to the plant Worker as bytes, and the plant's sensor lines
// come back as socket messages. ArduPilot sees an ordinary UDP peer.
import {worldOrigin} from '../geo-origin.mjs';
import {fetchChecked, findBuild} from './builds.mjs';
import {pinnedBuild} from './pinned.mjs';
let physics, physicsSocket;
const pendingLines = [];
class SimulatorSocket {
  static CONNECTING = 0; static OPEN = 1; static CLOSING = 2; static CLOSED = 3;
  CONNECTING = 0; OPEN = 1; CLOSING = 2; CLOSED = 3;
  constructor(url) {
    this.url = url; this.readyState = 0; this.binaryType = 'arraybuffer'; this.isSimulator = /:9002(\/|$)/.test(url);
    if (this.isSimulator) physicsSocket = this;
    setTimeout(() => {
      this.readyState = 1; this.onopen?.({});
      if (this.isSimulator) while (pendingLines.length) this.onmessage?.({data: pendingLines.shift()});
    }, 0);
  }
  send(data) {
    const bytes = new Uint8Array(data instanceof ArrayBuffer ? data : data.buffer.slice(data.byteOffset, data.byteOffset + data.byteLength));
    // Emscripten announces a bound socket's port in a first 10-byte message; it is not a datagram.
    if (bytes.length === 10 && bytes[0] === 255 && bytes[1] === 255 && bytes[2] === 255 && bytes[3] === 255 && bytes[4] === 112) return;
    if (this.isSimulator) physics.postMessage(bytes);
  }
  close() { this.readyState = 3; this.onclose?.({}); }
  addEventListener(type, fn) { this['on' + type] = fn; }
}
globalThis.WebSocket = SimulatorSocket;

let logged = 0, ap, serialRead, serialWrite, ser, out;
addEventListener('error', e => postMessage({type: 'log', text: 'ArduPilot worker error: ' + (e.message ?? e)}));
addEventListener('unhandledrejection', e => postMessage({type: 'log', text: 'ArduPilot worker error: ' + (e.reason?.message ?? e.reason)}));
onmessage = async ({data}) => {
  if (data.type === 'start') {
    physics = data.physics;
    physics.onmessage = ({data: bytes}) => {
      const buffer = bytes.buffer.slice(bytes.byteOffset, bytes.byteOffset + bytes.byteLength);
      if (physicsSocket?.readyState === 1) physicsSocket.onmessage?.({data: buffer}); else pendingLines.push(buffer);
    };
    // The firmware comes only from autopilot_wasm's builds list at its fixed address (never from the page's
    // address): fetched, checked against its SHA-256, and run from a Blob (pthread Workers must be same-origin;
    // each receives the compiled module by message). The build CI flies is pinned with its own hashes too, so a
    // changed list cannot change what runs by default.
    const id = data.build ?? pinnedBuild.id, pinned = id === pinnedBuild.id;
    const build = await findBuild('ardupilot', id, 'copter'), {entry, base} = build;
    const [js, wasm] = await fetchChecked(build, pinned ? pinnedBuild.sha256 : undefined);
    // ArduPilot's own default copter parameters come from upstream at the build's commit (GPLv3, like the
    // firmware), then the RDD2 airframe's parameters from this folder override them.
    const text = async url => { const response = await fetch(url); if (!response.ok) throw new Error(url + ': ' + response.status); return response.text(); };
    const [defaults, rdd2] = await Promise.all([
      text('https://raw.githubusercontent.com/ArduPilot/ardupilot/' + entry.commit + '/Tools/autotest/default_params/copter.parm'),
      text(new URL('rdd2.parm', import.meta.url))]);
    const moduleBlob = new Blob([js], {type: 'text/javascript'});
    const {default: factory} = await import(URL.createObjectURL(moduleBlob));
    postMessage({type: 'build', id: entry.id, label: entry.label, pinned, commit: entry.commit, license: entry.license, source: new URL('SOURCE.md', base).href,
      sha256: Object.fromEntries([entry.module, entry.wasm].map(name => [name, entry.files[name].sha256]))});
    ap = await factory({
      arguments: ['--model', 'JSON', '--speedup', String(data.speedup ?? 1), '-I0', '--serial0', 'wasm', '--serial1', 'none', '--serial2', 'none', '--defaults', '/copter.parm,/rdd2.parm',
        // Home is the world's origin on the Earth (sea level, facing north), so ArduPilot's position is the map's.
        '--home', [worldOrigin.latitude, worldOrigin.longitude, 0, 0].join(',')],
      preRun: [m => { m.FS.writeFile('/copter.parm', defaults); m.FS.writeFile('/rdd2.parm', rdd2); }], print: () => {}, printErr: text => { if (logged++ < 20) postMessage({type: 'log', text: 'ArduPilot: ' + text}); },
      // The glue resolves its .wasm next to its own URL, which is a blob here; name the published copy (already in hand).
      mainScriptUrlOrBlob: moduleBlob, wasmBinary: new Uint8Array(wasm), locateFile: name => {
        // The glue may ask only for the .wasm, which is already checked and in hand.
        if (name !== entry.wasm) throw new Error('ArduPilot asked for ' + name + ', which was not checked');
        return new URL(name, base).href;
      },
    });
    serialRead = ap.cwrap('ardupilot_serial_read', 'number', ['number', 'number', 'number']);
    serialWrite = ap.cwrap('ardupilot_serial_write', 'number', ['number', 'number', 'number']);
    ser = ap._ardupilot_malloc(65536); out = ap._ardupilot_malloc(1024);
    setInterval(() => { const m = serialRead(0, ser, 65536); if (m > 0) postMessage({type: 'mavlink', bytes: ap.HEAPU8.slice(ser, ser + m)}); }, 20);
  } else if (data.type === 'mavlink') {
    ap.HEAPU8.set(data.bytes, out); serialWrite(0, out, data.bytes.length);
  }
};
