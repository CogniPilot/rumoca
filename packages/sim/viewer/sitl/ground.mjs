// Electrode Web as the ground station of the SITL page. This page is cross-origin isolated, so it cannot hold
// Electrode in a frame as the game does; Electrode opens in its own window and the two talk over a same-origin
// BroadcastChannel with a fresh random name. The messages are the game's: telemetry ten times a second, and
// upload, start and hold commands, each answered with a result.

/** Waypoints the ground station may send: one to seven, within 1 km of the origin and 1 to 120 m up (east, north, up). */
const validRoute = points => Array.isArray(points) && points.length >= 1 && points.length <= 7 &&
  points.every(point => Array.isArray(point) && point.length === 3 && point.every(Number.isFinite) &&
    Math.abs(point[0]) <= 1000 && Math.abs(point[1]) <= 1000 && point[2] >= 1 && point[2] <= 120);

/** Where Electrode Web is served beside this page; on a loopback host `?electrode=` may name another path. */
export function electrodeAddress(location) {
  const local = new URLSearchParams(location.search).get('electrode');
  const loopback = ['localhost', '127.0.0.1', '[::1]'].includes(location.hostname);
  return new URL(local && loopback ? local : '../electrode/', location.href);
}

/**
 * The ground station link. `state()` gives the vehicle as the page knows it: `time`, `position`, `velocity` and
 * `attitude` (east, north, up; roll, pitch, yaw) and `armed`. `pilot` flies to a waypoint with `goto([e, n, u])`,
 * or is null with `reason` when the firmware has no position control.
 */
export function groundStation({state, pilot, reason, open = (url, name) => window.open(url, name)}) {
  let channel, route = [], sequence = 0, phase = 'idle', lastSent = -Infinity;
  const answer = (id, ok, message) => channel?.postMessage({type: 'commandResult', id, ok, message});
  function command({id, command: name, waypoints}) {
    if (!Number.isSafeInteger(id)) return;
    if (!pilot) { answer(id, false, reason); return; }
    if (name === 'upload') {
      if (!validRoute(waypoints)) { answer(id, false, 'Enter 1–7 ENU waypoints within 1 km of the origin and 1–120 m up.'); return; }
      route = waypoints; sequence = 0; phase = 'loaded';
      answer(id, true, 'Mission uploaded.');
    } else if (name === 'start') {
      if (!route.length) { answer(id, false, 'Upload a mission first.'); return; }
      if (!state().armed) { answer(id, false, 'Take off on the SITL page before starting.'); return; }
      if (phase === 'complete') sequence = 0;
      phase = 'active'; pilot.goto(route[sequence]);
      answer(id, true, 'Mission started.');
    } else if (name === 'hold') {
      if (phase === 'active' || phase === 'complete') { phase = 'holding'; pilot.goto(state().position); }
      answer(id, true, 'Holding position.');
    } else answer(id, false, 'This ground station command is not available on the SITL page.');
  }
  return {
    /** Open Electrode in its own window, talking over a channel named for this session. */
    open() {
      channel?.close();
      const name = 'ocean-gcs-' + Array.from(crypto.getRandomValues(new Uint8Array(12)), b => b.toString(16).padStart(2, '0')).join('');
      channel = new BroadcastChannel(name);
      channel.onmessage = ({data}) => { if (data?.type === 'command') command(data); };
      const url = electrodeAddress(location);
      for (const [key, value] of [['airframe', 'drone'], ['connect', '0'], ['oceanChannel', name]]) url.searchParams.set(key, value);
      open(url.href, name);
      return name;
    },
    /** Called with each new vehicle state: advance the route and send telemetry at most ten times a second. */
    update() {
      const now = state();
      if (!channel || !now.position) return;
      if (phase === 'active') {
        const [e, n, u] = route[sequence], [x, y, z] = now.position;
        if (Math.hypot(x - e, y - n) < 0.6 && Math.abs(z - u) < 0.3 && Math.hypot(...now.velocity) < 0.65) {
          if (sequence + 1 === route.length) phase = 'complete'; else pilot.goto(route[++sequence]);
        }
      }
      if (now.time - lastSent < 0.1 && now.time >= lastSent) return;
      lastSent = now.time;
      channel.postMessage({type: 'telemetry', time: now.time, position: now.position, velocity: now.velocity, attitude: now.attitude,
        armed: Boolean(now.armed), mission: {state: phase, sequence, waypoints: route}});
    },
    close() { channel?.close(); channel = undefined; },
  };
}
