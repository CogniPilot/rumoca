// The rumoca RDD2 plant for a firmware in its own Worker. Only Apache-2.0 code runs here; the two exchange bytes.
// ArduPilot (JSON simulator protocol): each servo packet steps the plant and is answered with one JSON sensor
// line. Betaflight (its Gazebo protocol): the plant runs on its own clock, as Gazebo does, since Betaflight paces
// its scheduler to the rate state arrives; see betaflight() below. PX4 (simulator_mavlink): plant-px4.mjs.
import {loadInstance} from '../fmi3/instance.mjs';
import {geodetic} from '../geo-origin.mjs';
import {pilotSlots} from './pilot.mjs';
import {px4} from './plant-px4.mjs';
const frd = v => [v[0], -v[1], -v[2]], ned = v => [v[1], v[0], -v[2]];
const apToRdd2 = a => [a[0], a[3], a[1], a[2]]; // ArduPilot quad X FR,RL,FL,RR -> RDD2 FR,RR,RL,FL
function attitudeNedFrd(R) {
  const r = (i, j) => R[3 * i + j];
  const m = [[r(1, 0), -r(1, 1), -r(1, 2)], [r(0, 0), -r(0, 1), -r(0, 2)], [-r(2, 0), r(2, 1), r(2, 2)]];
  return [Math.atan2(m[2][1], m[2][2]), -Math.asin(Math.max(-1, Math.min(1, m[2][0]))), Math.atan2(m[1][0], m[0][0])];
}
const enc = new TextEncoder();
let plant, physics, frames = 0, plantMs = 0, t0, lastFrame = -1, lastLine, repeats = 0, held = 0, replies = 0, refused = 0;
// Position and velocity east, north, up; attitude roll, pitch and yaw of the body (forward, left, up) in that frame.
const report = (pos, R, gyro, vw, extra) => postMessage({type: 'state', time: plant.time, height: pos[2], x: pos[0], y: pos[1], tilt: Math.acos(Math.min(1, R[8])) * 180 / Math.PI,
  position: Array.from(pos), velocity: vw, attitude: [Math.atan2(R[7], R[8]), -Math.asin(Math.max(-1, Math.min(1, R[6]))), Math.atan2(R[3], R[0])],
  heading: (90 - Math.atan2(R[3], R[0]) * 180 / Math.PI + 360) % 360, yawRate: gyro[2] * 180 / Math.PI,
  wall: (performance.now() - t0) / 1000, plantShare: plantMs / (performance.now() - t0), frames, ...extra});
onmessage = async ({data}) => {
  if (data.type !== 'start') return;
  physics = data.physics;
  plant = await loadInstance('Rdd2ArduPilot', {'commands.motor': [0, 0, 0, 0]});
  t0 = performance.now();
  if (data.protocol === 'px4') { px4({physics, plant, report, speedup: Number(data.speedup) || 1}); return; }
  if (data.protocol === 'betaflight') { physics.onmessage = ({data: m}) => { if (m.type === 'ready') betaflight(data); }; return; }
  physics.onmessage = ({data: bytes}) => {
    // A servo packet: magic 18458, a loop rate, a frame count and 16 (or 32) PWM channels. Anything else is counted and ignored.
    const v = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
    if (bytes.byteLength < 40 || v.getUint16(0, true) !== 18458 || v.getUint16(2, true) === 0) { refused++; return; }
    const rate = v.getUint16(2, true), frame = v.getUint32(4, true);
    // ArduPilot reads one sensor line per frame, and the first line it ever reads only starts its buffer (SIM_JSON
    // parses the line between the last two line ends). So until it first moves past frame 0, a repeated frame is
    // answered again. After that a repeat only means a reply is late; the reply still arrives and is read, and a
    // second answer would wait in its socket and leave every later reading one frame old.
    if (frame === lastFrame && lastLine) {
      repeats++;
      if (frame === 0) { replies++; physics.postMessage(lastLine); } else held++;
      return;
    }
    lastFrame = frame;
    const u = [0, 1, 2, 3].map(k => Math.min(1, Math.max(0, (v.getUint16(8 + 2 * k, true) - 1000) / 1000)));
    const f0 = performance.now();
    plant.set('commands.motor', apToRdd2(u));
    plant.advance(1 / rate);
    const [pos, vel, R, gyro, acc] = ['positionEnu', 'velocityBodyFlu', 'bodyToWorld', 'gyroFlu', 'specificForceFlu'].map(k => plant.get(k));
    plantMs += performance.now() - f0;
    const vw = [0, 1, 2].map(i => R[3 * i] * vel[0] + R[3 * i + 1] * vel[1] + R[3 * i + 2] * vel[2]);
    replies++;
    physics.postMessage(lastLine = enc.encode(JSON.stringify({timestamp: plant.time, imu: {gyro: frd(gyro), accel_body: frd(acc)},
      position: ned(pos), attitude: attitudeNedFrd(R), velocity: ned(vw),
      rc: {rc_1: 1500, rc_2: 1500, rc_3: 1000, rc_4: 1500, rc_5: 1000}}) + '\n'));
    // backlog: replies beyond one per frame stepped, i.e. lines that wait in ArduPilot's socket and age every reading
    // it takes. Only frame 0's primer repeats may add to it, so it stays at a small constant.
    if (++frames % 120 === 0) report(pos, R, gyro, vw, {refused, repeats, held, backlog: replies - frames});
  };
};

// Betaflight. Every millisecond of wall time the plant steps once with Betaflight's latest motor outputs (a shared
// buffer its Worker writes) and sends Betaflight's Gazebo state packet; every 20 ms of sim time an RC packet from
// the pilot below. A Worker's timers are clamped to 4 ms, so the clock is Atomics.wait, and it never yields: the
// page's pilot commands also arrive in a shared buffer. A step that runs late is not caught up in a burst; the
// simulation then runs slower than real time, and Betaflight follows it.
const bfToRdd2 = m => [m[1], m[0], m[2], m[3]]; // RDD2 FR, RR, RL, FL <- Betaflight motor 2, 1, 3, 4 (same spin per position)
function quaternion(R) { // body FLU -> world ENU, from the row-major matrix
  const [a, b, c, d, e, f, g, h, i] = R, tr = a + e + i;
  if (tr > 0) { const s = Math.sqrt(tr + 1) * 2; return [s / 4, (h - f) / s, (c - g) / s, (d - b) / s]; }
  if (a > e && a > i) { const s = Math.sqrt(1 + a - e - i) * 2; return [(h - f) / s, s / 4, (b + d) / s, (c + g) / s]; }
  if (e > i) { const s = Math.sqrt(1 + e - a - i) * 2; return [(c - g) / s, (b + d) / s, s / 4, (f + h) / s]; }
  const s = Math.sqrt(1 + i - a - e) * 2; return [(d - b) / s, (c + g) / s, (f + h) / s, s / 4];
}
// Betaflight's virtual GPS is mirrored around the world origin (its Gazebo bridge's convention), on the same Earth as the map.
function betaflight({motors: motorBuffer, pilot: pilotBuffer}) {
  const motors = new Float32Array(motorBuffer), pilot = new Int32Array(pilotBuffer), tick = new Int32Array(new SharedArrayBuffer(4));
  const dt = 0.001, fdm = new DataView(new ArrayBuffer(144)), rc = new DataView(new ArrayBuffer(40));
  let integral = 0, lastRc = -1, armedSince = -1, switchOnAt = -1, toggles = 0, next = performance.now(), out = [0, 0, 0, 0];
  for (;;) {
    const wait = next - performance.now();
    if (wait > 0) Atomics.wait(tick, 0, 0, wait);
    next = Math.max(next + 1, performance.now() - 20);
    const f0 = performance.now();
    out = [0, 1, 2, 3].map(k => Math.min(1, Math.max(0, motors[k])));
    plant.set('commands.motor', bfToRdd2(out));
    plant.advance(dt);
    const [pos, vel, R, gyro, acc] = ['positionEnu', 'velocityBodyFlu', 'bodyToWorld', 'gyroFlu', 'specificForceFlu'].map(k => plant.get(k));
    plantMs += performance.now() - f0;
    const vw = [0, 1, 2].map(r => R[3 * r] * vel[0] + R[3 * r + 1] * vel[1] + R[3 * r + 2] * vel[2]);
    if (plant.time - lastRc >= 0.02) {
      // The pilot: AUX1 arms, AUX2 is ANGLE mode. Betaflight arms only with throttle low, so the climb starts a second
      // after it has armed (its motors spin); Betaflight has no altitude hold, so throttle holds the commanded height (PI).
      // It refuses to arm during its boot grace, and an arm switch that is already on then keeps it disarmed until the
      // switch is toggled: if it has not armed 2 s after the switch went on, the switch goes off for 0.5 s and on again.
      lastRc = plant.time;
      const flying = pilot[pilotSlots.command] === 1, spinning = out.some(m => m > 0);
      if (!flying) { armedSince = -1; switchOnAt = -1; integral = 0; }
      else {
        if (switchOnAt < 0) switchOnAt = plant.time;
        if (spinning && armedSince < 0) armedSince = plant.time;
        if (!spinning && armedSince < 0 && plant.time - switchOnAt > 2) { switchOnAt = plant.time + 0.5; toggles++; }
      }
      const armSwitch = flying && plant.time >= switchOnAt;
      const climbing = flying && armedSince >= 0 && plant.time - armedSince >= 1, err = pilot[pilotSlots.heightCm] / 100 - pos[2];
      if (climbing) integral = Math.max(-300, Math.min(300, integral + err * 0.02));
      const throttle = climbing ? Math.max(1000, Math.min(1900, 1500 + 120 * err - 80 * vw[2] + 40 * integral)) : 1000;
      const ch = [1500 + pilot[pilotSlots.roll], 1500 + pilot[pilotSlots.pitch], throttle, 1500 + pilot[pilotSlots.yaw], armSwitch ? 2000 : 1000, 2000];
      rc.setFloat64(0, plant.time, true);
      for (let k = 0; k < 16; k++) rc.setUint16(8 + 2 * k, Math.round(ch[k] ?? 1500), true);
      physics.postMessage({port: 9004, bytes: new Uint8Array(rc.buffer.slice(0))});
    }
    // Betaflight's Gazebo bridge conventions (sitl_gyro.h, sitl_attitude.h): FRD rates and specific force, the
    // body->world quaternion conjugated by Rx(pi), ENU velocity, a virtual GPS mirrored around its origin.
    const [w, x, y, z] = quaternion(R);
    [plant.time, gyro[0], -gyro[1], -gyro[2], acc[0], -acc[1], -acc[2], w, x, -y, -z, ...vw,
      ...(({latitude, longitude}) => [longitude, latitude])(geodetic(-pos[0], -pos[1])), pos[2], 101325].forEach((v, k) => fdm.setFloat64(8 * k, v, true));
    physics.postMessage({port: 9003, bytes: new Uint8Array(fdm.buffer.slice(0))});
    // "armed" here means the motors spin: Betaflight idles them when armed, unless motor_stop is set, in which case an
    // armed, idle Betaflight would read as disarmed. The RDD2 configuration leaves motor_stop off.
    if (++frames % 100 === 0) report(pos, R, gyro, vw, {armed: out.some(m => m > 0), motors: out, armToggles: toggles});
  }
}
