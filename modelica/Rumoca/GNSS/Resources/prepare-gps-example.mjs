import {readFile, writeFile} from 'node:fs/promises';
import {dirname, join} from 'node:path';

const [input, epoch, durationText, output] = process.argv.slice(2);
if (!input || !output || !/^\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d$/.test(epoch)) {
  throw new Error('Usage: node prepare-gps-example.mjs <RINEX 3 nav> <GPS epoch YYYY-MM-DDThh:mm:ss> <duration seconds> <ReferenceNavigation.mo>');
}

const weekSeconds = 604800;
const gpsEpoch = Date.UTC(1980, 0, 6);
// The date fields in this RINEX record are already on the GPS time scale.
const start = (Date.parse(epoch + 'Z') - gpsEpoch) / 1000;
const duration = Number(durationText);
if (!Number.isFinite(start) || !Number.isFinite(duration) || duration <= 0) {
  throw new Error('The requested GPS time and duration must be finite and the duration positive.');
}

function fields(line, offset, count = 4) {
  return Array.from({length: count}, (_, index) => {
    const field = line?.slice(offset + index * 19, offset + (index + 1) * 19).trim();
    return field ? Number(field.replace(/[dD]/g, 'E')) : NaN;
  });
}

function recordAt(lines, index) {
  const first = lines[index];
  const prn = Number(first.slice(1, 3));
  const [year, month, day, hour, minute, second] = first.slice(4, 23).trim().split(/\s+/).map(Number);
  const [af0, af1, af2] = fields(first, 23, 3);
  const [, radiusSin, meanMotionCorrection, meanAnomaly0] = fields(lines[index + 1], 4);
  const [latitudeCos, e, latitudeSin, sqrtA] = fields(lines[index + 2], 4);
  const [toe, inclinationCos, ascendingNode0, inclinationSin] = fields(lines[index + 3], 4);
  const [inclination0, radiusCos, argumentOfPerigee, ascendingNodeRate] = fields(lines[index + 4], 4);
  const [inclinationRate, , week] = fields(lines[index + 5], 4);
  const [, health, groupDelay] = fields(lines[index + 6], 4);
  const [transmittedTow, fitHours] = fields(lines[index + 7], 4);
  const clockEpoch = (Date.UTC(year, month - 1, day, hour, minute, second) - gpsEpoch) / 1000;
  const toc = clockEpoch - week * weekSeconds;
  const fitHalfSpan = (fitHours > 0 ? fitHours : 4) * 1800;
  const nav = {prn, week, toe, toc, fitHalfSpan, sqrtA, e, meanAnomaly0, meanMotionCorrection,
    argumentOfPerigee, ascendingNode0, ascendingNodeRate, inclination0, inclinationRate,
    latitudeCos, latitudeSin, radiusCos, radiusSin, inclinationCos, inclinationSin, af0, af1, af2, groupDelay};
  if (Object.values(nav).some(value => !Number.isFinite(value)) || !Number.isInteger(health) ||
      prn < 1 || prn > 32 || !Number.isInteger(week) || week < 0 || sqrtA <= 0 || e < 0 || e >= 0.5) {
    throw new Error(`Invalid GPS navigation record at line ${index + 1}`);
  }
  const orbitEpoch = week * weekSeconds + toe;
  // Some merged archives leave the transmission epoch unknown. Select only
  // records at or before the scenario start in that case as well.
  const transmission = transmittedTow >= 0 && transmittedTow < 2 * weekSeconds
    ? transmittedTow + weekSeconds * Math.round((orbitEpoch - transmittedTow) / weekSeconds)
    : orbitEpoch;
  return {nav: {...nav, healthy: health === 0}, orbitEpoch, transmission};
}

const text = await readFile(input, 'utf8');
const lines = text.split(/\r?\n/);
const headerEnd = lines.findIndex(line => line.includes('END OF HEADER'));
if (!/^\s*3\./.test(lines[0]) || headerEnd < 0) throw new Error('Expected a RINEX 3 navigation file');

const available = new Map();
for (let index = headerEnd + 1; index < lines.length; index++) {
  if (!/^G\d\d /.test(lines[index])) continue;
  const row = recordAt(lines, index);
  const {nav, orbitEpoch, transmission} = row;
  if (transmission > start || start - orbitEpoch < -nav.fitHalfSpan ||
      start + duration - orbitEpoch > nav.fitHalfSpan) continue;
  const previous = available.get(nav.prn);
  if (!previous || transmission > previous.transmission ||
      (transmission === previous.transmission && orbitEpoch > previous.orbitEpoch)) available.set(nav.prn, row);
}
const selected = [...available.values()].sort((a, b) => a.nav.prn - b.nav.prn);
if (!selected.length) throw new Error('No GPS records cover the requested scenario.');

const week = Math.floor(start / weekSeconds);
const tow = start - week * weekSeconds;
const records = selected.map(({nav}) => '    GpsEphemeris(' + Object.entries(nav)
  .map(([name, value]) => `${name}=${value}`).join(',\n      ') + ')');
await writeFile(output, `within Rumoca.GNSS.Examples;
package ReferenceNavigation "Archived GPS LNAV data for ${epoch} GPS time"
  constant Integer week = ${week};
  constant Real startTow(unit="s") = ${tow};
  constant Integer nSatellites = ${selected.length};
  constant GpsEphemeris nav[nSatellites] = {
${records.join(',\n')}
  };
end ReferenceNavigation;
`);

const channels = selected.map(({nav}, index) => `  GpsL1Satellite gps${String(nav.prn).padStart(2, '0')}(
    nav=ReferenceNavigation.nav[${index + 1}],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);`);
const navigation = selected.map(({nav}, index) =>
  `  navigation[${index + 1},:] = gps${String(nav.prn).padStart(2, '0')}.navigation;`);
await writeFile(join(dirname(output), 'ReferenceReceiver.mo'), `within Rumoca.GNSS.Examples;
block ReferenceReceiver "GPS receiver for the archived broadcast constellation"
  extends UrbanGpsReceiver(week=ReferenceNavigation.week,startTow=ReferenceNavigation.startTow);
  output Real navigation[ReferenceNavigation.nSatellites,5];
${channels.join('\n')}
equation
${navigation.join('\n')}
end ReferenceReceiver;
`);
