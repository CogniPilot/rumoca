// PX4, from the builds autopilot_wasm publishes (BSD-3-Clause, with autopilot_wasm's patch set; fetched at run time,
// never part of this repository). The build links in autopilot_wasm's in-memory socket shim, so PX4's sockets are
// reached through globalThis.sitlNet: simulator_mavlink connects to its simulator on TCP 4560, which carries the
// plant Worker's bytes both ways, and its ground-station link listens on UDP 18570, which carries the page's MAVLink.
// PX4 boots from the startup file its build ships (the flattened rcS for its airframe), checked like the module.
import {fetchChecked, fetchExtra, findBuild} from './builds.mjs';
import {pinnedPx4} from './pinned.mjs';

const say = text => postMessage({type: 'log', text: 'PX4: ' + text});
addEventListener('error', e => say('worker error: ' + (e.message ?? e)));
addEventListener('unhandledrejection', e => say('worker error: ' + (e.reason?.message ?? e.reason)));

onmessage = async ({data}) => {
  if (data.type === 'mavlink') { globalThis.sitlNet?.deliver?.(18570, data.bytes); return; }
  if (data.type !== 'start') return;
  const pinned = Boolean(pinnedPx4) && data.build === pinnedPx4.id;
  const build = await findBuild('px4', data.build), {entry, base} = build;
  const [[js, wasm], startup] = await Promise.all([fetchChecked(build, pinned ? pinnedPx4.sha256 : undefined),
    fetchExtra(build, 'startup', pinned ? pinnedPx4.sha256 : undefined)]);
  postMessage({type: 'build', id: entry.id, label: entry.label, pinned, commit: entry.commit, license: entry.license, source: new URL('SOURCE.md', base).href,
    sha256: Object.fromEntries(Object.entries({...entry.files, ...entry.extraFiles}).map(([name, file]) => [name, file.sha256]))});
  const physics = data.physics;
  globalThis.sitlNet = {onSend(port, bytes) {
    if (port === 4560) physics.postMessage({port, bytes});
    else if (port === 18570) postMessage({type: 'mavlink', bytes});
  }};
  const moduleBlob = new Blob([js], {type: 'text/javascript'});
  const {default: createPX4} = await import(URL.createObjectURL(moduleBlob));
  let logged = 0;
  await createPX4({
    arguments: ['-d', '-s', 'startup'], mainScriptUrlOrBlob: moduleBlob, wasmBinary: new Uint8Array(wasm),
    locateFile: name => { if (name !== entry.wasm) throw new Error('PX4 asked for ' + name + ', which was not checked'); return new URL(name, base).href; },
    print: text => { if (/ERROR|Ready for takeoff|Armed|Disarmed|Takeoff detected|Landing detected/.test(text) && logged++ < 40) say(text.replace(/\x1b\[[0-9;]*m/g, '')); },
    printErr: text => { if (logged++ < 40) say(text.replace(/\x1b\[[0-9;]*m/g, '')); },
    preRun: [m => { m.FS.mkdir('/px4'); m.FS.mkdir('/px4/fs'); m.FS.writeFile('/px4/startup', new Uint8Array(startup)); m.FS.chdir('/px4'); }],
  });
  // Start the plant once simulator_mavlink has connected to it.
  const ready = setInterval(() => {
    if (!globalThis.sitlNet.connected?.().includes(4560)) return;
    clearInterval(ready);
    physics.onmessage = ({data: {port, bytes}}) => globalThis.sitlNet.deliver(port, bytes);
    physics.postMessage({type: 'ready'});
    say('connected to its simulator');
  }, 20);
};
