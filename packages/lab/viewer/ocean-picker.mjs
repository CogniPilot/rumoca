import {harborMap} from './harbor-map.mjs';
import {chartNavigation} from './harbor-map-input.mjs';
import {fixedSpawnPoints} from './harbor-sites.mjs';

// What Ocean adds to the setup page: where each system may start, and the
// harbour chart to choose a start on.

// In a fleet, a submarine or a diver may also start from a cruiser there.
const alongside = {
  sub: 'Choose a cruiser hoist in this fleet…',
  diver: 'Dive alongside a cruiser in this fleet…',
};

export function spawnPoints(system, multiplayer) {
  const points = fixedSpawnPoints(system);
  return multiplayer && alongside[system] ? [...points, {id: 'choose-hoist', label: alongside[system]}] : points;
}

export function map(canvas, choose, signal) {
  const chart = harborMap(canvas, null, null, null, undefined, signal);
  chartNavigation(canvas, chart, choose, signal);
  return chart;
}
