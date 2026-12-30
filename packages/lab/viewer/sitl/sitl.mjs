// The software-in-the-loop page: ArduPilot, Betaflight or PX4 flies the rumoca RDD2 plant. Their
// WebAssembly builds run on threads, so they need a cross-origin isolated page; sw.js isolates this folder only, so on a first visit the page
// installs it and loads once more under it.
import {commandLong, framer, gcsHeartbeat, parser, positionTargetLocal, readHeartbeat, readStatusText, setMode} from './mavlink.mjs';
import {pilotSlots} from './pilot.mjs';
import {buildsUrl} from './pinned.mjs';
import {electrodeAddress, groundStation} from './ground.mjs';
const $ = id => document.getElementById(id), state = {isolated: crossOriginIsolated};
const log = text => { const t = state.time ? state.time.toFixed(1) + ' s  ' : ''; $('log').textContent += t + text + '\n'; $('log').scrollTop = 1e9; };
window.sitlState = state;
// Betaflight's own CLI commands for the RDD2: ARM on AUX1, ANGLE on AUX2 (declared before the start below runs).
const betaflightConfig = 'aux 0 0 0 1700 2100 0 0\naux 1 1 1 1700 2100 0 0\nsave\n';
async function isolate() {
  // The isolation worker that fetches the site's gzipped WebAssembly is registered as sw.js?gz=1; a page under an
  // older one is isolated but cannot load the site's modules.
  const current = navigator.serviceWorker?.controller;
  if (crossOriginIsolated && current && new URL(current.scriptURL).searchParams.get('gz') === '1') { sessionStorage.removeItem('sitl-isolating'); return true; }
  if (!('serviceWorker' in navigator)) { log('This browser cannot run ArduPilot here: it has no service workers.'); return false; }
  if (sessionStorage.getItem('sitl-isolating')) {
    sessionStorage.removeItem('sitl-isolating');
    log('This page could not be isolated, so ArduPilot (which runs on threads) cannot start. A private window can block service workers.');
    return false;
  }
  const registration = await navigator.serviceWorker.register(new URL('sw.js?gz=1', import.meta.url), {scope: './'});
  const worker = registration.installing ?? registration.waiting ?? registration.active;
  if (worker.state !== 'activated') await new Promise(done => worker.addEventListener('statechange', () => { if (worker.state === 'activated') done(); }));
  sessionStorage.setItem('sitl-isolating', '1');
  location.reload();
  return false;
}
// Which firmware runs: the build the address names among the fixed builds list (by default the pinned ArduPilot
// build). A Betaflight build there runs under Betaflight; anything else goes to ArduPilot, which checks it.
if (await isolate()) {
  const id = new URLSearchParams(location.search).get('build');
  const firmware = id && await fetch(buildsUrl).then(r => r.json()).then(index => index.builds.find(b => b.id === id)?.firmware).catch(() => undefined);
  if (firmware === 'betaflight') startBetaflight(id); else if (firmware === 'px4') startPx4(id); else start();
}

// Electrode Web, when it is served beside this page, is the ground station for either firmware.
function offerGroundStation(link) {
  fetch(electrodeAddress(location), {method: 'HEAD'}).then(response => {
    if (!response.ok) return;
    $('groundStation').hidden = false;
    $('groundStation').onclick = () => { link.open(); log('Ground station opened in its own window.'); };
  }).catch(() => {});
  window.sitlGround = link;
}

function start() {
const modes = {0: 'STABILIZE', 2: 'ALT_HOLD', 3: 'AUTO', 4: 'GUIDED', 5: 'LOITER', 6: 'RTL', 9: 'LAND', 16: 'POSHOLD'};
const params = new URLSearchParams(location.search);
const ap = new Worker(new URL('ardupilot-worker.mjs', import.meta.url), {type: 'module'}), plant = new Worker(new URL('plant-worker.mjs', import.meta.url), {type: 'module'});
const link = new MessageChannel();
plant.postMessage({type: 'start', physics: link.port2}, [link.port2]);
ap.postMessage({type: 'start', physics: link.port1, speedup: params.get('speedup') ?? 1, build: params.get('build') ?? undefined}, [link.port1]);
log('Starting ArduPilot and the RDD2 plant…');

// MAVLink 2 (mavlink.mjs): SET_MODE and COMMAND_LONG out; HEARTBEAT and STATUSTEXT in.
const frame = framer(255, 190), send = (id, payload) => ap.postMessage({type: 'mavlink', bytes: frame(id, payload)});
const receive = parser(({msgid, component, body}) => {
  if (msgid === 0 && component === 1) {
    Object.assign(state, readHeartbeat(body)); state.heartbeats = (state.heartbeats ?? 0) + 1;
    // Ask for GLOBAL_POSITION_INT five times a second (MAV_CMD_SET_MESSAGE_INTERVAL), until it arrives.
    if (state.latitude === undefined && state.heartbeats % 5 === 1) send(76, commandLong(511, [33, 200000, 0, 0, 0, 0, 0]));
  }
  // GLOBAL_POSITION_INT: where ArduPilot believes it is on the Earth.
  if (msgid === 33 && component === 1) { const d = new DataView(body.buffer); state.latitude = d.getInt32(4, true) / 1e7; state.longitude = d.getInt32(8, true) / 1e7; }
  if (msgid === 253) log('ArduPilot: ' + readStatusText(body));
});
const ground = groundStation({state: () => state, pilot: {goto(point) { send(11, setMode(4)); send(84, positionTargetLocal(point)); }}});
offerGroundStation(ground);
ap.onmessage = ({data}) => {
  if (data.type === 'log') { log(data.text); return; }
  if (data.type === 'build') {
    state.build = data.id; state.sha256 = data.sha256; state.pinned = data.pinned;
    const a = document.createElement('a'); a.href = data.source; a.textContent = data.label;
    $('build').replaceChildren('ArduPilot: ', a, ' (' + data.license + ', unmodified upstream ' + data.commit.slice(0, 9) + ')' +
      (data.pinned ? '' : '. Not the build this page is tested with.'));
    return;
  }
  receive(data.bytes); show();
};
plant.onmessage = ({data}) => { Object.assign(state, data); show(); ground.update(); };
function show() {
  window.sitlState = state;
  $('mode').textContent = state.mode === undefined ? '…' : modes[state.mode] ?? state.mode;
  $('armed').textContent = state.armed === undefined ? '…' : state.armed ? 'ARMED' : 'disarmed';
  $('armed').style.color = state.armed ? 'var(--warn)' : '';
  if (state.height !== undefined) $('height').textContent = state.height.toFixed(2) + ' m';
  if (state.tilt !== undefined) $('tilt').textContent = state.tilt.toFixed(1) + '°';
  if (state.time !== undefined) $('time').textContent = state.time.toFixed(0) + ' s';
  if (state.time && state.wall) $('rtf').textContent = (state.time / state.wall).toFixed(1) + '× real time';
  const ready = state.time > 20 && state.heartbeats;
  $('takeoff').disabled = !ready || state.armed; $('land').disabled = $('rtl').disabled = !state.armed;
}
let arming;
window.takeoff = () => {
  log('GUIDED, arming (ArduPilot arms once its EKF has a position)…');
  send(11, setMode(4)); clearInterval(arming);
  arming = setInterval(() => {
    if (state.armed) { clearInterval(arming); send(76, commandLong(22, [0, 0, 0, 0, 0, 0, 10])); state.takeoffSent = state.time; log('Armed; take off to 10 m.'); }
    else send(76, commandLong(400, [1, 0, 0, 0, 0, 0, 0]));
  }, 1000);
};
$('takeoff').onclick = window.takeoff;
$('land').onclick = () => { send(11, setMode(9)); log('LAND'); };
$('rtl').onclick = () => { send(11, setMode(6)); log('RTL'); };
if (params.get('auto')) { const t = setInterval(() => { if (state.time > 20 && !state.takeoffClicked) { state.takeoffClicked = true; window.takeoff(); clearInterval(t); } }, 500); }
show();
}

// Betaflight: one Worker writes its EEPROM with Betaflight's own CLI (ARM on AUX1, ANGLE on AUX2), and is closed;
// a second flies with those bytes. The plant keeps the clock and holds the height the buttons ask for: Betaflight
// is a rate and attitude controller, with no altitude hold or autonomous modes.
async function startBetaflight(id) {
  document.querySelector('h1').textContent = 'RDD2 with Betaflight';
  const run = mode => new Worker(new URL('betaflight-worker.mjs', import.meta.url), {type: 'module', name: 'betaflight-' + mode});
  const onBuild = w => new Promise((done, fail) => {
    w.onmessage = ({data}) => {
      if (data.type === 'log') log(data.text);
      if (data.type === 'eeprom') done(data.bytes);
      if (data.type === 'build') {
        Object.assign(state, {build: data.id, sha256: data.sha256, pinned: data.pinned, firmware: 'betaflight'});
        const a = document.createElement('a'); a.href = data.source; a.textContent = data.label;
        $('build').replaceChildren('Betaflight: ', a, ' (' + data.license + ', unmodified upstream ' + data.commit.slice(0, 9) +
          (data.pinned ? ')' : '). Not the build this page is tested with.'));
      }
    };
    w.onerror = e => fail(new Error(e.message));
  });
  log('Configuring Betaflight (ARM on AUX1, ANGLE on AUX2)…');
  const setup = run('config'), saved = onBuild(setup);
  setup.postMessage({type: 'start', mode: 'config', build: id, config: betaflightConfig});
  const eeprom = await saved;
  setup.terminate();
  const motors = new SharedArrayBuffer(16), pilotBuffer = new SharedArrayBuffer(4 * pilotSlots.length), pilot = new Int32Array(pilotBuffer);
  const bf = run('fly'), plant = new Worker(new URL('plant-worker.mjs', import.meta.url), {type: 'module'}), link = new MessageChannel();
  onBuild(bf).catch(error => log('Betaflight could not start: ' + error.message));
  plant.postMessage({type: 'start', protocol: 'betaflight', physics: link.port2, motors, pilot: pilotBuffer}, [link.port2]);
  bf.postMessage({type: 'start', mode: 'fly', build: id, eeprom, physics: link.port1, motors}, [link.port1, eeprom.buffer]);
  log('Starting Betaflight and the RDD2 plant…');
  $('takeoff').textContent = 'Take off to 2 m'; $('land').textContent = 'Land'; $('rtl').hidden = true;
  $('mode').textContent = 'ANGLE';
  let landing;
  const fly = height => { clearInterval(landing); Atomics.store(pilot, pilotSlots.heightCm, height); Atomics.store(pilot, pilotSlots.command, 1); };
  window.takeoff = () => { fly(200); state.takeoffSent = state.time; log('Armed (AUX1); climbing to 2 m in ANGLE mode.'); };
  $('takeoff').onclick = window.takeoff;
  $('land').onclick = () => {
    log('Landing');
    // Down at 0.5 m/s, then disarm on the ground.
    clearInterval(landing);
    landing = setInterval(() => {
      const h = Atomics.load(pilot, pilotSlots.heightCm) - 10;
      Atomics.store(pilot, pilotSlots.heightCm, Math.max(-50, h));
      if (h <= -50 && state.height < 0.15) { clearInterval(landing); Atomics.store(pilot, pilotSlots.command, 0); log('Disarmed'); }
    }, 200);
  };
  const params = new URLSearchParams(location.search);
  const ground = groundStation({state: () => state, pilot: null, reason: 'Betaflight has no position control, so it cannot fly a mission. Use the buttons on the SITL page.'});
  offerGroundStation(ground);
  plant.onmessage = ({data}) => {
    Object.assign(state, data);
    ground.update();
    $('armed').textContent = state.armed ? 'ARMED' : 'disarmed'; $('armed').style.color = state.armed ? 'var(--warn)' : '';
    $('height').textContent = state.height.toFixed(2) + ' m'; $('tilt').textContent = state.tilt.toFixed(1) + '°';
    $('time').textContent = state.time.toFixed(0) + ' s'; $('rtf').textContent = (state.time / state.wall).toFixed(1) + '× real time';
    // Betaflight refuses to arm in its boot grace, and an arm switch already on then blocks arming until toggled.
    $('takeoff').disabled = state.time < 8 || Atomics.load(pilot, pilotSlots.command) === 1; $('land').disabled = !state.armed;
    if (params.get('auto') && !state.takeoffClicked && state.time > 8) { state.takeoffClicked = true; window.takeoff(); }
  };
}

// PX4: its own Worker, and the plant Worker on PX4's simulator link (plant-px4.mjs). The page is PX4's ground station
// on UDP 18570: PX4 takes a ground station as its partner only after its first packet, so the page sends a HEARTBEAT
// every second from the start. Take off asks for PX4's takeoff (to its default height) and arms; Land asks it to land.
function startPx4(id) {
  document.querySelector('h1').textContent = 'RDD2 with PX4';
  const px4 = new Worker(new URL('px4-worker.mjs', import.meta.url), {type: 'module'}), plant = new Worker(new URL('plant-worker.mjs', import.meta.url), {type: 'module'});
  const link = new MessageChannel();
  const params = new URLSearchParams(location.search);
  plant.postMessage({type: 'start', protocol: 'px4', physics: link.port2, speedup: params.get('speedup') ?? 1}, [link.port2]);
  px4.postMessage({type: 'start', build: id, physics: link.port1}, [link.port1]);
  log('Starting PX4 and the RDD2 plant…');
  const ground = groundStation({state: () => state, pilot: null, reason: 'This page does not fly a ground station route under PX4 yet. Use Take off and Land on the SITL page.'});
  offerGroundStation(ground);
  const frame = framer(255, 190), send = (msgid, payload) => px4.postMessage({type: 'mavlink', bytes: frame(msgid, payload)});
  setInterval(() => send(0, gcsHeartbeat()), 1000);
  // PX4's custom mode: main mode in bits 16-23, sub mode in bits 24-31.
  const mainModes = {1: 'MANUAL', 2: 'ALTCTL', 3: 'POSCTL', 5: 'ACRO', 6: 'OFFBOARD', 7: 'STABILIZED'};
  const autoModes = {2: 'TAKEOFF', 3: 'HOLD', 4: 'MISSION', 5: 'RTL', 6: 'LAND'};
  const modeName = m => { const main = (m >> 16) & 0xff, sub = (m >> 24) & 0xff; return main === 4 ? autoModes[sub] ?? 'AUTO' : mainModes[main] ?? String(main); };
  const receive = parser(({msgid, system, component, body}) => {
    if (system !== 1 || component !== 1) return;
    if (msgid === 0) { const {mode, armed} = readHeartbeat(body); Object.assign(state, {modeName: modeName(mode), fcArmed: armed}); state.heartbeats = (state.heartbeats ?? 0) + 1; }
    if (msgid === 253) log('PX4: ' + readStatusText(body));
  });
  px4.onmessage = ({data}) => {
    if (data.type === 'log') { log(data.text); if (/Ready for takeoff/.test(data.text)) state.ready = true; return; }
    if (data.type === 'mavlink') { receive(data.bytes); show(); return; }
    if (data.type === 'build') {
      Object.assign(state, {build: data.id, sha256: data.sha256, pinned: data.pinned, firmware: 'px4'});
      const a = document.createElement('a'); a.href = data.source; a.textContent = data.label;
      $('build').replaceChildren('PX4: ', a, ' (' + data.license + ', upstream ' + data.commit.slice(0, 9) + ' with autopilot_wasm\'s patch set' +
        (data.pinned ? ')' : '). Not the build this page is tested with.'));
    }
  };
  plant.onmessage = ({data}) => { Object.assign(state, data); show(); ground.update(); };
  $('takeoff').textContent = 'Take off'; $('rtl').hidden = true;
  const nan = Number.NaN;
  window.takeoff = () => {
    // NaN parameters keep PX4's own values: its takeoff height (MIS_TAKEOFF_ALT) and the current position and yaw.
    send(76, commandLong(22, [nan, 0, 0, nan, nan, nan, nan])); send(76, commandLong(400, [1]));
    state.takeoffSent = state.time; log('Takeoff and arm sent.');
  };
  $('takeoff').onclick = window.takeoff;
  $('land').onclick = () => { send(76, commandLong(21, [0, 0, 0, nan, nan, nan, nan])); log('LAND'); };
  function show() {
    window.sitlState = state;
    $('mode').textContent = state.modeName ?? '…';
    $('armed').textContent = state.fcArmed === undefined ? '…' : state.fcArmed ? 'ARMED' : 'disarmed'; $('armed').style.color = state.fcArmed ? 'var(--warn)' : '';
    if (state.height !== undefined) $('height').textContent = state.height.toFixed(2) + ' m';
    if (state.tilt !== undefined) $('tilt').textContent = state.tilt.toFixed(1) + '°';
    if (state.time !== undefined) $('time').textContent = state.time.toFixed(0) + ' s';
    if (state.time && state.wall) $('rtf').textContent = (state.time / state.wall).toFixed(1) + '× real time';
    $('takeoff').disabled = !state.ready || state.fcArmed; $('land').disabled = !state.fcArmed;
    if (params.get('auto') && state.ready && state.heartbeats && !state.takeoffClicked) { state.takeoffClicked = true; window.takeoff(); }
  }
}
