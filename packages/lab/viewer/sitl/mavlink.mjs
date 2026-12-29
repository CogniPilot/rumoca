// Minimal MAVLink 2 for the SITL page (Apache-2.0): framing with each message's CRC_EXTRA, a parser for a byte
// stream, and the few payloads the page's ground station sends. The plant's PX4 simulator link frames its HIL
// messages with the same code.
const crcExtra = {0: 50, 11: 89, 76: 152, 77: 143, 84: 143, 93: 47, 107: 108, 113: 124, 253: 83};

export function x25(bytes, crc = 0xffff) {
  for (const b of bytes) { let t = (b ^ (crc & 0xff)) & 0xff; t = (t ^ (t << 4)) & 0xff; crc = ((crc >> 8) ^ (t << 8) ^ (t << 3) ^ (t >> 4)) & 0xffff; }
  return crc;
}

/** A framer for one sender: (msgid, payload bytes) -> a MAVLink 2 frame, with its own sequence numbers. */
export function framer(system, component) {
  let seq = 0;
  return (msgid, payload) => {
    // A message without a CRC_EXTRA here would go out with a wrong checksum, which the receiver drops silently.
    if (!(msgid in crcExtra)) throw new Error('MAVLink message ' + msgid + ' has no CRC_EXTRA in mavlink.mjs');
    const p = [...new Uint8Array(payload.buffer ?? payload, payload.byteOffset ?? 0, payload.byteLength)];
    const head = [p.length, 0, 0, seq++ & 0xff, system, component, msgid & 0xff, (msgid >> 8) & 0xff, msgid >> 16];
    const crc = x25([crcExtra[msgid]], x25([...head, ...p]));
    return new Uint8Array([0xfd, ...head, ...p, crc & 0xff, crc >> 8]);
  };
}

/** A parser: feed it bytes as they arrive; it calls onFrame({msgid, system, component, body}) per whole frame.
 *  `body` is zero-extended to 255 bytes, since MAVLink 2 drops trailing zero bytes from a payload. */
export function parser(onFrame) {
  let pending = new Uint8Array(0);
  return bytes => {
    const all = new Uint8Array(pending.length + bytes.length); all.set(pending); all.set(bytes, pending.length);
    let i = 0;
    while (i + 12 <= all.length) {
      if (all[i] !== 0xfd) { i++; continue; }
      const len = all[i + 1], total = 12 + len + (all[i + 2] & 1 ? 13 : 0);
      if (i + total > all.length) break;
      const body = new Uint8Array(255); body.set(all.subarray(i + 10, i + 10 + len));
      onFrame({msgid: all[i + 7] | all[i + 8] << 8 | all[i + 9] << 16, system: all[i + 5], component: all[i + 6], body});
      i += total;
    }
    pending = all.slice(i);
  };
}

/** COMMAND_LONG (76) to system 1, component 1. */
export function commandLong(command, params) {
  const d = new DataView(new ArrayBuffer(33));
  for (let k = 0; k < 7; k++) d.setFloat32(4 * k, params[k] ?? 0, true);
  d.setUint16(28, command, true); d.setUint8(30, 1); d.setUint8(31, 1);
  return new Uint8Array(d.buffer);
}
/** SET_MODE (11) for system 1: custom mode, with the custom-mode flag set. */
export function setMode(mode) {
  const d = new DataView(new ArrayBuffer(6)); d.setUint32(0, mode, true); d.setUint8(4, 1); d.setUint8(5, 1);
  return new Uint8Array(d.buffer);
}
/** SET_POSITION_TARGET_LOCAL_NED (84) for system 1: a position only (type mask 0xDF8) in the local frame, given east, north, up. */
export function positionTargetLocal([east, north, up]) {
  const d = new DataView(new ArrayBuffer(53));
  d.setFloat32(4, north, true); d.setFloat32(8, east, true); d.setFloat32(12, -up, true);
  d.setUint16(48, 0xdf8, true); d.setUint8(50, 1); d.setUint8(51, 1); d.setUint8(52, 1);
  return new Uint8Array(d.buffer);
}
/** A ground station's HEARTBEAT (0): type GCS, autopilot invalid, MAVLink version 3. */
export function gcsHeartbeat() {
  const d = new DataView(new ArrayBuffer(9)); d.setUint8(4, 6); d.setUint8(5, 8); d.setUint8(8, 3);
  return new Uint8Array(d.buffer);
}
/** What a HEARTBEAT says: custom mode, and whether the motors are armed. */
export const readHeartbeat = body => ({mode: new DataView(body.buffer).getUint32(0, true), armed: !!(body[6] & 128)});
/** A STATUSTEXT's text. */
export const readStatusText = body => new TextDecoder().decode(body.subarray(1, 51)).replace(/\0.*$/s, '');
