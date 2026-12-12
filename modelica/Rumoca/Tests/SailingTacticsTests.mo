within Rumoca.Tests;
model SailingTacticsTests "Penalty turns owed by newBreach: two for a give-way incident (RRS 44.1), one for a mark touch alone"
  import Rumoca.Marine.Sailing.SailingTactics.newBreach;
  constant Real pi = Modelica.Constants.pi;
  constant Real upwind = 0;
  // One active Hobie 16 (type 1) on starboard tack, heading pi/2, 3 m east.
  constant Real traffic[1,9] = {{1, 3, 0, pi/2, 0, 0, 0, 0, 1}};
  Real giveWay, markOnly, both, rightOfWay, continuing, none;
equation
  // On port tack (heading -pi/2) the own boat must keep clear of the starboard boat.
  giveWay = newBreach({0,0}, -pi/2, upwind, traffic, {20}, {0}, 0, 0);
  markOnly = newBreach({0,0}, -pi/2, upwind, traffic, {0}, {0}, 2, 0);
  both = newBreach({0,0}, -pi/2, upwind, traffic, {20}, {0}, 2, 0);
  // On starboard tack against a port-tack boat the own boat holds right of way.
  rightOfWay = newBreach({0,0}, pi/2, upwind, {{1, 3, 0, -pi/2, 0, 0, 0, 0, 1}}, {20}, {0}, 0, 0);
  continuing = newBreach({0,0}, -pi/2, upwind, traffic, {20}, {20}, 2, 2);
  none = newBreach({0,0}, -pi/2, upwind, traffic, {0}, {0}, 0, 0);
  assert(giveWay == 2, "a new give-way incident owes two turns (RRS 44.1)");
  assert(markOnly == 1, "touching a mark alone owes one turn");
  assert(both == 2, "an incident and a mark touch together owe two turns");
  assert(rightOfWay == 0, "the right-of-way boat owes nothing for the same contact");
  assert(continuing == 0, "an ongoing contact or mark touch is not a new breach");
  assert(none == 0, "no contact owes nothing");
end SailingTacticsTests;
