import {namedRoomChannel, namedRoomId, observeDirectory, privateRoom, publicChannel, publicRoom, validFleetRoom} from '../../fleet-directory.mjs';
import {fleetNetwork, fleetSignaling, fleetTurnLoader, loadHostFleetNetwork, multiplayerUnavailable} from '../../fleet-network.mjs';
import {joinFleetRoom} from '../../fleet-room.mjs';
import {PeerTimeline} from '../../fleet-timeline.mjs';
import settings from '../../fleet-defaults.json' with {type:'json'};
import {fleetProtocol} from './protocol.mjs';

// Other players in City. A page joins the room its address names, sends its
// entity's Rendered rows ten times a second, and holds each other player's on a
// timeline so they are drawn between samples.

// A pose frame is one entity's Rendered rows, in rendered.mjs's read order:
// its id, the pose {e, n, u, qw, qx, qy, qz}, the active link count, `maxLinks`
// link rows of the same layout, and last the sender's clock in seconds.
// Nothing in it names a vehicle.
export function renderFrame(maxLinks) {
  return Object.freeze({length: 1 + 7 + 1 + 7 * maxLinks + 1, id: 0, pose: 1, nLinks: 8, links: 9, stamp: 9 + 7 * maxLinks, maxLinks});
}
const sendPeriod = settings.rendered.periodMs;

// Trystero delivers binary actions as bytes. A same-browser channel preserves the typed array.
export function readRenderFrame(data, frame) {
  let values;
  if (data instanceof Float32Array) values = data;
  else if (data instanceof Uint8Array && data.byteLength === 4 * frame.length) {
    const view = new DataView(data.buffer, data.byteOffset, data.byteLength);
    values = Float32Array.from({length: frame.length}, (_, i) => view.getFloat32(4 * i, true));
  } else if (Array.isArray(data) && data.length === frame.length && data.every(Number.isFinite)) {
    values = Float32Array.from(data);
  }
  if (values?.length !== frame.length || !values.every(Number.isFinite)) return;
  const count = values[frame.nLinks], id = values[frame.id];
  if (!Number.isInteger(count) || count < 0 || count > frame.maxLinks ||
      !Number.isInteger(id) || id < 0 || values[frame.stamp] < 0) return;
  for (let i = -1; i < count; i++) {
    const offset = (i < 0 ? frame.pose : frame.links + i * 7) + 3;
    const norm = Math.hypot(...values.subarray(offset, offset + 4));
    if (norm < .5 || norm > 1.5) return;
  }
  return values;
}

// The room an address asks for: its name, public fleet number and, for a
// named server, the name shown in the server list.
export function requestedRoom(address) {
  const parameters = new URL(address).searchParams;
  if (parameters.get('join') !== '1') return null;
  const room = parameters.get('room')?.trim() ?? '';
  const fleet = Number(parameters.get('fleet') ?? 1);
  if (!validFleetRoom(room) || !Number.isSafeInteger(fleet) || fleet < 1 || fleet > 1000000) throw new Error('This invitation names no valid room.');
  return {room, fleet, name: parameters.get('fleetName') ?? ''};
}

// Joins the room. `password` is asked for only when the room is private.
// `onChange` is told when the players or the status line change. `frame` is
// the renderFrame every player in the room sends.
export async function joinCity({room, fleet, name}, {password, onChange, host = false, frame}) {
  const unavailable = multiplayerUnavailable();
  if (unavailable) throw new Error(unavailable);
  const named = namedRoomId(room);
  const channel = !named ? (room === publicRoom ? publicChannel(fleet) : room)
    : privateRoom(room) ? await namedRoomChannel(room, await password()) : room;
  await loadHostFleetNetwork();
  const network = fleetNetwork();
  const transport = await fleetSignaling(network);
  const config = {
    appId: settings.rendered.appId,
    relayConfig: {urls: network.signaling === 'torrent' ? network.torrentTrackers : network.discoveryRelays},
    rtcConfig: {iceServers: network.stunServers.map(urls => ({urls}))},
  };
  const turn = fleetTurnLoader(network);
  if (turn.load) config.loadTurnServers = turn.load;
  const joined = joinFleetRoom(transport, config, channel);

  const peers = new Map(), refused = new Set();
  let status = 'Connected · waiting for other players';
  const report = () => {
    const count = peers.size + 1;
    status = refused.size ? 'A player on another version of Rumoca Sim could not join. Reload to update.'
      : count > 1 ? count + ' players' : 'Connected · waiting for other players';
    onChange?.();
  };

  // Players agree on the protocol id before any pose is accepted.
  const hello = joined.makeAction(settings.rendered.hello), poses = joined.makeAction(settings.rendered.pose, {latest: true});
  hello.onMessage = (id, {peerId}) => {
    if (id === fleetProtocol) {
      if (!peers.has(peerId)) peers.set(peerId, new PeerTimeline(frame.stamp, sendPeriod));
    } else {
      peers.delete(peerId);
      refused.add(peerId);
    }
    report();
  };
  poses.onMessage = (data, {peerId}) => {
    const timeline = peers.get(peerId);
    const values = timeline && readRenderFrame(data, frame);
    if (values) timeline.receive(values, performance.now());
  };
  joined.onPeerJoin = id => { void hello.send(fleetProtocol, {target: id}); };
  joined.onPeerLeave = id => { peers.delete(id); refused.delete(id); report(); };

  // The server list shows this room while this page is in it.
  const listing = new AbortController();
  observeDirectory({signal: listing.signal, getFleet: () => {
    const count = peers.size + 1;
    if (named) return host || peers.size ? {id: room, name, count} : null;
    return room === publicRoom ? {fleet, count} : null;
  }});

  let sentAt = -Infinity;
  return {
    get status() { return status; },
    get count() { return peers.size + 1; },
    // Sends this page's pose when one is due.
    send(values, now) {
      if (now - sentAt < sendPeriod) return;
      sentAt = now;
      const data = new Float32Array(frame.length);
      data.set(values);
      data[frame.stamp] = now / 1000;
      void poses.send(data);
    },
    // Each other player's pose now: the two samples around the presentation time and how far between them.
    *poses(now) {
      for (const [id, timeline] of peers) {
        if (!timeline.samples.length) continue;
        const {left, right, fraction} = timeline.at(now);
        yield [id, left, right, Math.min(1, Math.max(0, fraction))];
      }
    },
    leave() { listing.abort(); return joined.leave(); },
  };
}
