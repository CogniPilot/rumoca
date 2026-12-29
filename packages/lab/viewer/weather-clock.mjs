function calendar(timeZone) {
  return new Intl.DateTimeFormat('en-CA', {timeZone, hourCycle: 'h23',
    year: 'numeric', month: '2-digit', day: '2-digit', hour: '2-digit', minute: '2-digit', second: '2-digit'});
}

function localTimestamp(date, zone) {
  const parts = Object.fromEntries(zone.formatToParts(date).map(({type, value}) => [type, value]));
  return parts.year + '-' + parts.month + '-' + parts.day + 'T' + parts.hour + ':' + parts.minute + ':' + parts.second;
}

export function clockInputValue(utc, timeZone) {
  return localTimestamp(new Date(utc * 1000), calendar(timeZone)).slice(0, 16);
}

export function utcFromClockInput(value, timeZone) {
  if (!/^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}(?::\d{2})?$/.test(value)) return NaN;
  const wall = value.length === 16 ? value + ':00' : value;
  const nominal = Date.parse(wall + 'Z');
  if (!Number.isFinite(nominal)) return NaN;
  const zone = calendar(timeZone);
  const candidates = [-86400000, 0, 86400000].map(delta => {
    const probe = nominal + delta;
    const offset = Date.parse(localTimestamp(new Date(probe), zone) + 'Z') - probe;
    return nominal - offset;
  }).filter(candidate => localTimestamp(new Date(candidate), zone) === wall);
  // At a repeated wall time use the earlier occurrence. A skipped time has no occurrence.
  return candidates.length ? Math.min(...candidates) / 1000 : NaN;
}
