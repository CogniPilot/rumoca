// What City players must agree on to share a room: the pose frame's layout
// (peers.mjs renderFrame: one entity's Rendered rows) and the system each
// drives. A page with another id is not let into a room.
import settings from '../../fleet-defaults.json' with {type:'json'};
export const fleetProtocol = settings.rooms.city.protocol;
