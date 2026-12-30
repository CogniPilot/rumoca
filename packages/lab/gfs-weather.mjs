const dataset = 'https://thredds.ucar.edu/thredds/dodsC/grib/NCEP/GFS/Global_0p25deg/Best';
const cloudVariable = 'Total_cloud_cover_entire_atmosphere';
const pointVariables = {
  kelvin: ['Temperature_height_above_ground', 0, 'height_above_ground3', 2],
  east: ['u-component_of_wind_height_above_ground', 0, 'height_above_ground2', 10],
  north: ['v-component_of_wind_height_above_ground', 0, 'height_above_ground2', 10],
  precipitation: ['Precipitation_rate_surface'],
  snow: ['Categorical_Snow_surface'],
  low: ['Low_cloud_cover_low_cloud'],
  middle: ['Medium_cloud_cover_middle_cloud'],
  high: ['High_cloud_cover_high_cloud'],
};

async function gfsText(extension, query = '') {
  const response = await fetch(dataset + extension + (query ? '?' + encodeURIComponent(query) : ''),
    {signal: AbortSignal.timeout(15000)});
  if (!response.ok) throw new Error('NOAA GFS archive returned HTTP ' + response.status + '.');
  return response.text();
}

function dapArray(text, path) {
  const body = text.split(/^-{5,}\s*$/m)[1];
  const lines = body?.trim().split(/\r?\n/) ?? [];
  const start = lines.findIndex(line => line.startsWith(path + '['));
  if (start === -1) throw new Error('GFS response is missing ' + path + '.');
  const values = [];
  for (let row = start + 1; lines[row]?.trim(); row++) {
    const samples = lines[row].replace(/^(?:\[\d+\])+\s*,\s*/, '').split(',');
    for (const sample of samples) values.push(Number(sample.trim()));
  }
  if (!values.length || values.some(value => !Number.isFinite(value))) throw new Error('Invalid GFS array ' + path + '.');
  return values;
}

let catalogue;
let coverage;
function cached(entry, key, maxAge, load) {
  if (entry?.key === key && entry.expires > Date.now()) return entry;
  const next = {key, expires: Date.now() + maxAge, value: Promise.resolve().then(load)};
  next.value.catch(() => {next.expires = 0;});
  return next;
}

async function forecastSlot(utc) {
  catalogue = cached(catalogue, 'time', 5 * 60 * 1000, async () => {
    const [attributes, axis] = await Promise.all([gfsText('.das'), gfsText('.ascii', 'time')]);
    const origin = Date.parse(attributes.match(/^\s+time\s*\{\s*String units "Hour since ([^"]+)"/m)?.[1]) / 1000;
    const hours = dapArray(axis, 'time');
    if (!Number.isFinite(origin)) throw new Error('Invalid GFS time reference.');
    return {origin, hours};
  });
  const {origin, hours} = await catalogue.value;
  const hour = (utc - origin) / 3600;
  if (hour < hours[0] || hour > hours.at(-1)) throw new RangeError('The requested UTC is outside the GFS archive.');
  const index = hours.findLastIndex(value => value <= hour);
  return {utc: origin + hours[index] * 3600, hour: hours[index], index};
}

function verifyGridTime(contents, variable, hour) {
  if (dapArray(contents, variable + '.time')[0] !== hour) {
    catalogue = undefined;
    throw new Error('The GFS archive changed during the request. Refresh the forecast.');
  }
}

async function fetchCoverage(slot) {
  const width = 360, height = 181;
  const text = await gfsText('.ascii', cloudVariable + '[' + slot.index + '][0:4:720][0:4:1439]');
  verifyGridTime(text, cloudVariable, slot.hour);
  const values = dapArray(text, cloudVariable + '.' + cloudVariable);
  if (values.length !== width * height) throw new Error('The global cloud grid has an unexpected shape.');
  const cloud = Buffer.allocUnsafe(values.length);
  for (let y = 0; y < height; y++) for (let x = 0; x < width; x++) {
    cloud[y * width + x] = Math.round(255 * Math.min(100, Math.max(0, values[y * width + (x + 180) % width])) / 100);
  }
  return {width, height, cells: cloud.toString('base64')};
}

async function fetchPoint(slot, latitude, longitude) {
  const lat = Math.round((90 - latitude) * 4), lon = Math.round(((360 + longitude) % 360) * 4) % 1440;
  const query = ([variable, level]) => variable + '[' + slot.index + ']' +
    (level === undefined ? '' : '[' + level + ']') + '[' + lat + '][' + lon + ']';
  const text = await gfsText('.ascii', Object.values(pointVariables).map(query).join(','));
  const fields = Object.fromEntries(Object.entries(pointVariables).map(([key, [variable, , heightAxis, height]]) => {
    verifyGridTime(text, variable, slot.hour);
    if (heightAxis && dapArray(text, variable + '.' + heightAxis)[0] !== height) throw new Error('Unexpected GFS measurement height.');
    if (dapArray(text, variable + '.lat')[0] !== 90 - lat / 4 || dapArray(text, variable + '.lon')[0] !== lon / 4) {
      throw new Error('Unexpected GFS grid location.');
    }
    return [key, dapArray(text, variable + '.' + variable)[0]];
  }));
  const precipitation = Math.max(0, fields.precipitation) * 3600;
  return {east: fields.east, north: fields.north, kelvin: fields.kelvin,
    rain: fields.snow > 0.5 ? 0 : precipitation, snow: fields.snow > 0.5 ? precipitation : 0,
    low: fields.low / 100, middle: fields.middle / 100, high: fields.high / 100};
}

export async function gfsSnapshot({latitude, longitude, utc = Date.now() / 1000}) {
  if (![latitude, longitude, utc].every(Number.isFinite) || Math.abs(latitude) > 90 || Math.abs(longitude) > 180) {
    throw new RangeError('A valid latitude, longitude and UTC are required.');
  }
  const slot = await forecastSlot(utc);
  coverage = cached(coverage, String(slot.utc), 30 * 60 * 1000, () => fetchCoverage(slot));
  const [values, clouds] = await Promise.all([fetchPoint(slot, latitude, longitude), coverage.value]);
  return {version: 1, source: 'NOAA GFS via NSF Unidata THREDDS', epoch: utc, frames: [{utc: slot.utc, values, clouds}]};
}

export async function serveGfsWeather(request, response, url) {
  const number = name => url.searchParams.has(name) ? Number(url.searchParams.get(name)) : undefined;
  const headers = {'Content-Type': 'application/json', 'Cache-Control': 'no-store',
    'Cross-Origin-Resource-Policy': 'same-origin'};
  try {
    const value = await gfsSnapshot({latitude: number('latitude'), longitude: number('longitude'), utc: number('utc')});
    response.writeHead(200, headers).end(request.method === 'HEAD' ? undefined : JSON.stringify(value));
  } catch (error) {
    response.writeHead(error instanceof RangeError ? 400 : 502, headers).end(JSON.stringify({error: error.message}));
  }
}
