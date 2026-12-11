const windowMs = 10_000;
export const motionStatsEnabled = new URLSearchParams(globalThis.location?.search).get('netstats') === '1';

export class PeerMotionStats {
  constructor(T) {
    this.position = new T.Vector3();
    this.previousPosition = new T.Vector3();
    this.previousRotation = new T.Quaternion();
    this.packetIntervals = new Array(512);
    this.renderIntervals = new Array(2400);
    this.packetIndex = this.renderIndex = 0;
  }

  receive(sent, arrival) {
    if (this.sent !== undefined && sent <= this.sent) return;
    if (this.arrival !== undefined && arrival - this.arrival <= windowMs) {
      const sendMs = sent - this.sent;
      const arrivalMs = arrival - this.arrival;
      this.packetIntervals[this.packetIndex++ % this.packetIntervals.length] = {arrival, sendMs, arrivalMs};
    }
    this.sent = sent;
    this.arrival = arrival;
  }

  render(now, body, cursor, joint = body) {
    if (!body?.visible) {
      this.drawnAt = undefined;
      return;
    }
    body.getWorldPosition(this.position);
    const rotation = joint.quaternion;
    if (this.drawnAt !== undefined && now - this.drawnAt <= 250 && this.body === body) {
      const positionJump = this.position.distanceTo(this.previousPosition);
      const angleJump = rotation.angleTo(this.previousRotation);
      this.renderIntervals[this.renderIndex++ % this.renderIntervals.length] =
        {now, held: this.cursor === cursor, positionJump, angleJump};
    }
    this.previousPosition.copy(this.position);
    this.previousRotation.copy(rotation);
    this.body = body;
    this.cursor = cursor;
    this.drawnAt = now;
  }

  summary(now) {
    const packets = this.packetIntervals.filter(row => now - row.arrival <= windowMs);
    const renders = this.renderIntervals.filter(row => now - row.now <= windowMs);
    const p95 = values => values.sort((a, b) => a - b)[Math.ceil(.95 * values.length) - 1];
    return {
      packetIntervals: packets.length,
      sendHz: packets.length ? 1000 * packets.length / packets.reduce((ms, row) => ms + row.sendMs, 0) : undefined,
      p95ArrivalMs: p95(packets.map(row => row.arrivalMs)),
      p95JitterMs: p95(packets.map(row => Math.abs(row.arrivalMs - row.sendMs))),
      renderIntervals: renders.length,
      heldIntervals: renders.filter(row => row.held).length,
      p95JumpM: p95(renders.map(row => row.positionJump)),
      p95AngleRad: p95(renders.map(row => row.angleJump)),
    };
  }
}
