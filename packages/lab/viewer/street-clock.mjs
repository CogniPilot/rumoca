import {streetAdmission, streetClock, streetRules} from './generated/scene-projections.mjs';

const digest = /^[0-9a-f]{64}$/;
const integer = value => Number.isSafeInteger(value) && value >= 1;
const inRange = (value, low, high) => Number.isFinite(value) && value >= low && value <= high;

function validPacket(p) {
  return p && typeof p === 'object' && Object.keys(p).length === 7 && p.version === 1 &&
    typeof p.terrainId === 'string' && digest.test(p.terrainId) &&
    typeof p.rules === 'string' && digest.test(p.rules) && integer(p.generation) && integer(p.tick) &&
    inRange(p.seconds, 0, 1e9) && inRange(p.sunUp, -1, 1);
}

function endpoint(address) {
  if (!/^wss?:\/\/[^/?#@\s]+(?:[/?][^#\s]*)?$/i.test(address)) return;
  const url = URL.parse(address);
  if (url && !url.username && !url.password && !url.hash) return url.href;
}

// The socket carries an authoritative clock only. Each client evaluates its
// verified local routes and chooses visible actors from its own camera.
export function observeStreetClock({
  address, terrainId, canvas, signal, redraw,
  connect = url => new WebSocket(url), now = () => performance.now() / 1000,
  warn = message => console.warn(message),
}) {
  if (address == null) return;
  const data = canvas.dataset;
  const output = {}, admission = {};
  let socket, retry, accepted, first, last, arrival;

  function status(value) {
    data.trafficStatus = value;
    if (last) {
      data.trafficGeneration = String(last.generation);
      data.trafficTick = String(last.tick);
    } else {
      delete data.trafficGeneration;
      delete data.trafficTick;
    }
    redraw();
  }

  function clear(value) {
    first = last = undefined;
    status(value);
  }

  function close() {
    const current = socket;
    socket = undefined;
    current?.close();
  }

  function reject(value, message) {
    close();
    clear(value);
    warn(message);
  }

  function receive(text) {
    let packet;
    try {
      if (typeof text === 'string') packet = JSON.parse(text);
    } catch {
      // Invalid JSON follows the same fail-closed path as an invalid envelope.
    }
    if (packet === null) return clear('waiting');
    if (!validPacket(packet)) return reject('invalid', 'Invalid traffic clock packet');
    if (packet.terrainId !== terrainId || packet.rules !== streetRules) {
      return reject('mismatch', 'Traffic requires the same terrain snapshot and street rules');
    }
    streetAdmission(admission, accepted?.generation ?? 0, accepted?.tick ?? 0, accepted?.seconds ?? 0,
      packet.generation, packet.tick, packet.seconds);
    if (!admission.accept) return;
    first = admission.snap || !last ? packet : last;
    accepted = last = packet;
    arrival = now();
    status('live');
  }

  function open() {
    if (signal.aborted) return;
    status('connecting');
    let connection;
    try {
      socket = connection = connect(url);
    } catch (error) {
      return reject('invalid', 'Cannot open traffic stream: ' + error.message);
    }
    connection.onopen = () => {
      if (socket === connection) clear('waiting');
    };
    connection.onmessage = event => {
      if (socket === connection) receive(event.data);
    };
    connection.onerror = () => {
      if (socket === connection) warn('Traffic clock connection interrupted');
    };
    connection.onclose = () => {
      if (socket !== connection) return;
      socket = undefined;
      accepted = undefined;
      clear('disconnected');
      retry = setTimeout(open, 1000);
    };
  }

  function sample() {
    if (!last) return;
    const elapsed = now() - arrival;
    streetClock(output, first.seconds, last.seconds, first.sunUp, last.sunUp, elapsed);
    if (first !== last && elapsed < output.period) redraw();
    return output;
  }

  if (signal.aborted) return {sample};
  signal.addEventListener('abort', () => {
    clearTimeout(retry);
    close();
    first = last = undefined;
    delete data.trafficStatus;
    delete data.trafficGeneration;
    delete data.trafficTick;
  }, {once:true});
  const url = endpoint(address);
  if (!url) reject('invalid', 'Traffic requires a ws:// or wss:// URL without credentials or a fragment');
  else if (typeof terrainId !== 'string' || !digest.test(terrainId)) {
    reject('unavailable', 'Traffic requires a pinned survey with verified activity');
  } else open();
  return {sample};
}
