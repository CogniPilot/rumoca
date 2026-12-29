// When a peer's WebRTC offer goes unanswered (lost, or crossed with this player's own), no join error comes back, so
// the player would wait at 'Rediscovering peers' without being told why. A guest knows its room has a host while the
// server list shows that room (a listing lasts 35 s after its last refresh, so a host who left soon stops counting).
// If the room stays listed for `after` ms and no peer has connected, the connection failed. A connected peer clears
// it, and losing every peer while the room is still listed starts the wait again.
export function peerExpectation(after = 30000) {
  let since = null;
  return {
    /** {listed: the room is in the server list now, connected: some peer is connected, now: ms} -> failed? */
    update({listed, connected, now}) {
      if (!listed || connected) { since = null; return false; }
      if (since === null) since = now;
      return now - since >= after;
    },
  };
}
