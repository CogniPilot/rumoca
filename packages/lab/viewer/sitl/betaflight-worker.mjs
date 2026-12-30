// Betaflight, unmodified, from the builds autopilot_wasm publishes (GPLv3; fetched at run time, never part of
// this repository). Its SITL target talks to a simulator over UDP, as it does with Gazebo; the build links in
// autopilot_wasm's in-memory socket shim, so its ports are reached through globalThis.sitlNet: simulator state
// (port 9003) and RC (9004) come from the plant Worker as bytes, and the motor packets it sends to port 9002 go
// back as four floats in a shared buffer the plant reads on its own clock. Betaflight sees ordinary UDP peers.
//
// Betaflight must find its EEPROM when it boots (one it creates on a first boot leaves its motor output stalled),
// so the page runs this Worker twice: once with {mode: 'config'} to write the configuration with Betaflight's own
// --config, which it returns as bytes, then with {mode: 'fly'} and those bytes.
import {fetchChecked, findBuild} from './builds.mjs';
import {pinnedBetaflight} from './pinned.mjs';

const say = text => postMessage({type: 'log', text: 'Betaflight: ' + text});
addEventListener('error', e => say('worker error: ' + (e.message ?? e)));
addEventListener('unhandledrejection', e => say('worker error: ' + (e.reason?.message ?? e.reason)));

onmessage = async ({data}) => {
  if (data.type !== 'start') return;
  const pinned = data.build === pinnedBetaflight.id;
  const build = await findBuild('betaflight', data.build), {entry, base} = build;
  const [js, wasm] = await fetchChecked(build, pinned ? pinnedBetaflight.sha256 : undefined);
  postMessage({type: 'build', id: entry.id, label: entry.label, pinned, commit: entry.commit, license: entry.license, source: new URL('SOURCE.md', base).href,
    sha256: Object.fromEntries([entry.module, entry.wasm].map(name => [name, entry.files[name].sha256]))});
  const moduleBlob = new Blob([js], {type: 'text/javascript'});
  const {default: factory} = await import(URL.createObjectURL(moduleBlob));
  const files = {
    mainScriptUrlOrBlob: moduleBlob, wasmBinary: new Uint8Array(wasm),
    locateFile: name => { if (name !== entry.wasm) throw new Error('Betaflight asked for ' + name + ', which was not checked'); return new URL(name, base).href; },
  };
  if (data.mode === 'config') {
    // Betaflight's CLI commands from the page, applied and saved by Betaflight itself; it says when it is done.
    let instance;
    const saved = new Promise(done => { files.print = text => { if (/Config file processed, EEPROM saved/.test(text)) done(); }; });
    instance = await factory({...files, printErr: () => {}, arguments: ['--config', '/setup.txt'], preRun: [m => m.FS.writeFile('/setup.txt', data.config)]});
    await saved;
    const bytes = instance.FS.readFile('eeprom.bin');
    postMessage({type: 'eeprom', bytes}, [bytes.buffer]);
    return;
  }
  const motors = new Float32Array(data.motors), physics = data.physics;
  globalThis.sitlNet = {onSend(port, bytes) {
    if (port !== 9002 || bytes.length !== 16) return;
    const v = new DataView(bytes.buffer, bytes.byteOffset, 16);
    for (let k = 0; k < 4; k++) motors[k] = v.getFloat32(4 * k, true);
  }};
  let logged = 0;
  await factory({...files, arguments: [], print: () => {}, printErr: text => { if (logged++ < 20) say(text); },
    preRun: [m => m.FS.writeFile('eeprom.bin', new Uint8Array(data.eeprom))]});
  // Start the plant once Betaflight listens on both simulator ports.
  const ready = setInterval(() => {
    if (![9003, 9004].every(p => globalThis.sitlNet.bound?.().includes(p))) return;
    clearInterval(ready);
    physics.onmessage = ({data: {port, bytes}}) => globalThis.sitlNet.deliver(port, bytes);
    physics.postMessage({type: 'ready'});
    say('listening on its simulator ports');
  }, 50);
};
