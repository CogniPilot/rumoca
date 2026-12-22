import {readFile, writeFile} from 'node:fs/promises';

const [input, output] = process.argv.slice(2);
if (!input || !output) throw new Error('Usage: node build-signal-cycle.mjs <trace.csv> <signal-cycle.json>');

const [header, ...records] = (await readFile(input, 'utf8')).trim().split(/\r?\n/);
if (header !== 'time,northSouth,eastWest,cycleTime') throw new Error('Expected a SignalController trace');

const aspects = [null, 'Red', 'Amber', 'Green'];
// Phase changes are events, so the trace holds the values just before and
// just after each one at (nearly) the same instant. Times are snapped to the
// microsecond and the value after the event is kept.
const snap = time => Math.round(time * 1e6) / 1e6;
const byTime = new Map();
for (const [index, record] of records.entries()) {
  const [time, northSouth, eastWest, cycleTime] = record.split(',').map(Number);
  if (!Number.isFinite(time) || !Number.isFinite(cycleTime) ||
      !aspects[northSouth] || !aspects[eastWest] || (northSouth !== 1 && eastWest !== 1)) {
    throw new Error(`Invalid signal trace at CSV line ${index + 2}`);
  }
  byTime.set(snap(time), {time: snap(time), cycleTime, northSouth, eastWest});
}
const rows = [...byTime.values()];
const wraps = rows.filter((row, index) => index === 0 || row.cycleTime < rows[index - 1].cycleTime)
  .map(({time}) => time);
const [, period, secondWrap] = wraps;
if (wraps[0] !== 0 || !period || secondWrap !== 2 * period) {
  throw new Error('The signal trace must cover two complete, equal cycles starting at zero');
}

function transitions(start) {
  const phases = [];
  for (const {time, northSouth, eastWest} of rows) {
    if (time < start || time >= start + period) continue;
    const ns = aspects[northSouth], ew = aspects[eastWest];
    const previous = phases.at(-1);
    if (!previous || ns !== previous[1] || ew !== previous[2]) phases.push([time - start, ns, ew]);
  }
  return phases;
}

const phases = transitions(0);
if (JSON.stringify(phases) !== JSON.stringify(transitions(period))) {
  throw new Error('The simulated phases differ between cycles');
}
await writeFile(output, JSON.stringify({period, phases}) + '\n');
