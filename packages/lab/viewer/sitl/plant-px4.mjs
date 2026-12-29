// The rumoca RDD2 plant for PX4's simulator_mavlink (Apache-2.0; PX4 runs in its own Worker). PX4 connects to the
// simulator on TCP 4560 and they exchange MAVLink 2 in lockstep: each HIL_ACTUATOR_CONTROLS from PX4 steps the plant
// 4 ms and is answered with HIL_SENSOR, and with HIL_GPS every 25th step. PX4 marks a sensor whose readings repeat
// exactly as stale, so the readings carry small seeded noise, the same on every run.
import {framer} from './mavlink.mjs';
const frame = framer(1, 51); // the simulator's own system and component ids
const dt = 0.004, gpsEvery = 25;
const home = {lat: 47.397742, lon: 8.545594, alt: 488.0}, magNed = [0.214, 0.011, 0.425];
const frd = v => [v[0], -v[1], -v[2]], ned = v => [v[1], v[0], -v[2]];
const px4ToRdd2 = a => [a[0], a[3], a[1], a[2]]; // PX4 quad X: FR, RL, FL, RR -> RDD2 FR, RR, RL, FL
const mul = (A, B) => [0, 1, 2].flatMap(i => [0, 1, 2].map(j => A[3 * i] * B[j] + A[3 * i + 1] * B[3 + j] + A[3 * i + 2] * B[6 + j]));
const nedFromEnu = [0, 1, 0, 1, 0, 0, 0, 0, -1], fluFromFrd = [1, 0, 0, 0, -1, 0, 0, 0, -1];

export function px4({physics, plant, report, speedup = 1}) {
  let seed = 0x5eed;
  const uniform = () => { seed = (seed + 0x6d2b79f5) | 0; let x = Math.imul(seed ^ (seed >>> 15), 1 | seed); x = (x + Math.imul(x ^ (x >>> 7), 61 | x)) ^ x; return ((x ^ (x >>> 14)) >>> 0) / 4294967296; };
  const gauss = s => s * Math.sqrt(-2 * Math.log(uniform() || 1e-12)) * Math.cos(2 * Math.PI * uniform());
  let t = 0, steps = 0, replies = 0, stalls = 0, waiting = false, lastSent = 0, motors = [0, 0, 0, 0], start, late = 0, lag = 0, maxLag = 0;
  // Lockstep would run as fast as the page can; pace simulated time to the wall clock times the page's speedup.
  const next = () => { const ahead = t / speedup - (performance.now() - start) / 1000; setTimeout(step, ahead > 0 ? ahead * 1000 : 0); };
  const send = bytes => physics.postMessage({port: 4560, bytes});
  function step() {
    plant.set('commands.motor', px4ToRdd2(motors));
    plant.advance(dt); t += dt; steps++;
    const [pos, vel, R, gyro, acc] = ['positionEnu', 'velocityBodyFlu', 'bodyToWorld', 'gyroFlu', 'specificForceFlu'].map(k => plant.get(k));
    const Rnf = mul(mul(nedFromEnu, R), fluFromFrd); // body FRD -> world NED
    const magFrd = [0, 1, 2].map(j => Rnf[j] * magNed[0] + Rnf[3 + j] * magNed[1] + Rnf[6 + j] * magNed[2]);
    const vw = [0, 1, 2].map(i => R[3 * i] * vel[0] + R[3 * i + 1] * vel[1] + R[3 * i + 2] * vel[2]);
    const h = home.alt + pos[2], pressure = 101325 * Math.pow(1 - 2.25577e-5 * h, 5.25588) / 100;
    const a = frd(acc), g = frd(gyro);
    // HIL_SENSOR: time, FRD specific force and rates, FRD magnetic field (gauss), pressure (hPa), altitude, temperature.
    const sensor = new DataView(new ArrayBuffer(65));
    sensor.setBigUint64(0, BigInt(Math.round(t * 1e6)), true);
    [a[0] + gauss(0.02), a[1] + gauss(0.02), a[2] + gauss(0.02), g[0] + gauss(0.001), g[1] + gauss(0.001), g[2] + gauss(0.001),
      magFrd[0] + gauss(0.002), magFrd[1] + gauss(0.002), magFrd[2] + gauss(0.002), pressure + gauss(0.02), 0, h + gauss(0.1), 25]
      .forEach((x, k) => sensor.setFloat32(8 + 4 * k, x, true));
    sensor.setUint32(60, 0x1bff, true); // every field but differential pressure (bit 10): the RDD2 has no pitot tube
    send(frame(107, sensor.buffer));
    if (steps % gpsEvery === 0) {
      const n = ned(vw), gps = new DataView(new ArrayBuffer(39));
      gps.setBigUint64(0, BigInt(Math.round(t * 1e6)), true);
      gps.setInt32(8, Math.round((home.lat + pos[1] / 111320) * 1e7), true);
      gps.setInt32(12, Math.round((home.lon + pos[0] / (111320 * Math.cos(home.lat * Math.PI / 180))) * 1e7), true);
      gps.setInt32(16, Math.round(h * 1000), true);
      gps.setUint16(20, 30, true); gps.setUint16(22, 40, true); gps.setUint16(24, Math.round(Math.hypot(n[0], n[1]) * 100), true);
      gps.setInt16(26, Math.round(n[0] * 100), true); gps.setInt16(28, Math.round(n[1] * 100), true); gps.setInt16(30, Math.round(n[2] * 100), true);
      gps.setUint16(32, 65535, true); gps.setUint8(34, 3); gps.setUint8(35, 10);
      send(frame(113, gps.buffer));
    }
    waiting = true; lastSent = performance.now();
    if (steps % 120 === 0) report(pos, R, gyro, vw, {frames: steps, replies, stalls, late, lag, maxLag, motors, armed: motors.some(m => m > 0.01)});
  }
  physics.onmessage = ({data}) => {
    if (data.type === 'ready') { start = performance.now(); step(); setInterval(watchdog, 10); return; }
    const bytes = data.bytes;
    for (let i = 0; i + 12 <= bytes.length;) {
      if (bytes[i] !== 0xfd) { i++; continue; }
      const len = bytes[i + 1], msgid = bytes[i + 7] | bytes[i + 8] << 8 | bytes[i + 9] << 16;
      if (msgid === 93) { // HIL_ACTUATOR_CONTROLS: controls[16] after time_usec
        const body = new Uint8Array(81); body.set(bytes.subarray(i + 10, i + 10 + len));
        const view = new DataView(body.buffer);
        motors = [0, 1, 2, 3].map(k => Math.min(1, Math.max(0, view.getFloat32(16 + 4 * k, true))));
        // lag: how many steps older than the plant's newest sensor message the taken reply is (its time_usec). A reply
        // that arrives while none is awaited is counted as late and not taken, so lag cannot build up over stalls.
        const replyTime = Number(view.getBigUint64(0, true));
        if (waiting) { lag = Math.round((t * 1e6 - replyTime) / (dt * 1e6)); maxLag = Math.max(maxLag, lag); replies++; waiting = false; next(); } else late++;
      }
      i += 12 + len + (bytes[i + 2] & 1 ? 13 : 0);
    }
  };
  // PX4 does not answer the first sensor messages while it starts; step on after 50 ms without an answer.
  function watchdog() { if (waiting && performance.now() - lastSent > 50) { stalls++; waiting = false; next(); } }
}
