// A guest whose server stays listed but whom no peer joins is told the connection failed after 30 s
// (viewer/fleet-peer-expectation.mjs): a peer's unanswered offer raises no join error, so nothing else would say so.
// Run as `node scripts/check-fleet-peer-expectation.mjs`.
import assert from 'node:assert/strict';
import {peerExpectation} from './viewer/fleet-peer-expectation.mjs';

const at = (expectation, steps) => steps.map(([now, listed, connected]) => expectation.update({now, listed, connected}));

// The room stays listed and nobody connects: told at 30 s, not before.
assert.deepEqual(at(peerExpectation(), [[0, true, false], [29999, true, false], [30000, true, false]]), [false, false, true]);
// Alone in a room nobody lists (or a host-less one): never told, however long.
assert.deepEqual(at(peerExpectation(), [[0, false, false], [60000, false, false], [600000, false, false]]), [false, false, false]);
// A peer connects: cleared at once. It leaves while the room is still listed: the 30 s start again from then.
assert.deepEqual(at(peerExpectation(), [[0, true, false], [30000, true, false], [31000, true, true], [40000, true, false],
  [69999, true, false], [70000, true, false]]), [false, true, false, false, false, true]);
// A stale listing (the host left, so its row expired and the room is no longer listed) clears the wait and starts it over.
assert.deepEqual(at(peerExpectation(), [[0, true, false], [20000, false, false], [25000, true, false], [54999, true, false],
  [55000, true, false]]), [false, false, false, false, true]);
console.log('A guest of a listed server with no peer is told the connection failed after 30 s; alone, connected or with a stale listing, it is not.');
