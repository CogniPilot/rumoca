// Where the simulated world is on the Earth, and the satellite imagery under its map. The world's east, north, up
// metres are a local tangent plane at `worldOrigin`: open Atlantic, with no island there, so the island, harbor
// and wrecks of the simulation are drawn over the imagery as its own overlay. Over a few kilometres the plane
// and the ellipsoid differ by well under a metre, so a spherical local projection is used.

/** The world origin in the Atlantic, southeast of Portland, Maine. */
export const worldOrigin = Object.freeze({
  latitude: 42, longitude: -67, timeZone: 'America/New_York', timeZoneLabel: 'World local time (Eastern)',
});
const earthRadius = 6371008.8, toRadians = Math.PI / 180;

/** Latitude and longitude in degrees of a point `east`, `north` metres from the origin. */
export function geodetic(east, north, origin = worldOrigin) {
  const latitude = origin.latitude + north / earthRadius / toRadians;
  return {latitude, longitude: origin.longitude + east / (earthRadius * Math.cos(origin.latitude * toRadians)) / toRadians};
}

/** East and north metres from the origin of a latitude and longitude in degrees. */
export function local(latitude, longitude, origin = worldOrigin) {
  return [(longitude - origin.longitude) * toRadians * earthRadius * Math.cos(origin.latitude * toRadians),
    (latitude - origin.latitude) * toRadians * earthRadius];
}

/** A latitude and longitude as text, such as 30.0000° N 40.0000° W. */
export const geodeticText = ({latitude, longitude}) => Math.abs(latitude).toFixed(4) + '° ' + (latitude < 0 ? 'S' : 'N') + ' ' +
  Math.abs(longitude).toFixed(4) + '° ' + (longitude < 0 ? 'W' : 'E');

// Web Mercator tiles (the XYZ scheme), as the imagery service serves them.
const tileLongitude = (x, z) => x / 2 ** z * 360 - 180;
const tileLatitude = (y, z) => Math.atan(Math.sinh(Math.PI * (1 - 2 * y / 2 ** z))) / toRadians;
function tileIndex(latitude, longitude, z) {
  const n = 2 ** z, phi = latitude * toRadians;
  return [Math.floor((longitude + 180) / 360 * n), Math.floor((1 - Math.log(Math.tan(phi) + 1 / Math.cos(phi)) / Math.PI) / 2 * n)];
}

/**
 * Sentinel-2 cloudless 2016 by EOX IT Services GmbH, CC BY 4.0. Later years of this mosaic carry a non-commercial
 * licence, so the 2016 one is used. Its imagery has 10 m pixels; open ocean is a flat fill.
 */
export const satelliteImagery = Object.freeze({
  url: (z, x, y) => 'https://tiles.maps.eox.at/wmts/1.0.0/s2cloudless_3857/default/g/' + z + '/' + y + '/' + x + '.jpg',
  minZoom: 3, maxZoom: 14,
  attribution: 'Sentinel-2 cloudless 2016 by EOX IT Services GmbH (contains modified Copernicus Sentinel data 2016), CC BY 4.0, https://s2maps.eu',
});

/**
 * The tiles that cover a map view, each with its west, south, east and north edges in local metres. `metresPerPixel`
 * sets the zoom: the coarsest whose pixels are no larger than the map's.
 */
export function viewTiles({west, south, east, north}, metresPerPixel, imagery = satelliteImagery, origin = worldOrigin) {
  const equator = 2 * Math.PI * earthRadius / 256, scale = Math.cos(origin.latitude * toRadians);
  let z = Math.ceil(Math.log2(equator * scale / Math.max(metresPerPixel, 1e-6)));
  z = Math.max(imagery.minZoom, Math.min(imagery.maxZoom, z));
  const corner = (e, n) => { const g = geodetic(e, n, origin); return tileIndex(g.latitude, g.longitude, z); };
  const [x0, y0] = corner(west, north), [x1, y1] = corner(east, south), n = 2 ** z, tiles = [];
  if ((x1 - x0 + 1) * (y1 - y0 + 1) > 400) return {z, tiles};
  for (let x = x0; x <= x1; x++) for (let y = Math.max(0, y0); y <= Math.min(n - 1, y1); y++) {
    const wrapped = ((x % n) + n) % n;
    const [w, s] = local(tileLatitude(y + 1, z), tileLongitude(x, z), origin), [e, nn] = local(tileLatitude(y, z), tileLongitude(x + 1, z), origin);
    tiles.push({key: z + '/' + wrapped + '/' + y, url: imagery.url(z, wrapped, y), west: w, south: s, east: e, north: nn});
  }
  return {z, tiles};
}
