import {GeoLabel, GeoOffset, GeoPoint, TileCell, TileIndex, TileWindow, TileZoom, oceanMap} from './gui-charts.mjs';
import sites from './earth-sites.json' with {type:'json'};
// Where the simulated world is on the Earth, and the satellite imagery under its map. The world's east, north, up
// metres are a local tangent plane at `worldOrigin`: open Atlantic, with no island there, so the island, harbor
// and wrecks of the simulation are drawn over the imagery as its own overlay. Over a few kilometres the plane
// and the ellipsoid differ by well under a metre, so a spherical local projection is used.

/** The world origin in the Atlantic, southeast of Portland, Maine. */
export const worldOrigin = Object.freeze({
  ...sites[oceanMap.world], timeZoneLabel: oceanMap.timeZoneLabel,
});

/** Latitude and longitude in degrees of a point east and north of the origin, in metres. */
export function geodetic(east, north, origin = worldOrigin) {
  return GeoPoint({latitude0: origin.latitude, longitude0: origin.longitude, east, north});
}

export function local(latitude, longitude, origin = worldOrigin) {
  const offset = GeoOffset({latitude0: origin.latitude, longitude0: origin.longitude, latitude, longitude});
  return [offset.east, offset.north];
}

const latitudeLabels = [oceanMap.northLabel, oceanMap.southLabel];
const longitudeLabels = [oceanMap.eastLabel, oceanMap.westLabel];
const separators = [oceanMap.coordinateSeparator, oceanMap.markerSeparator];

export function geodeticText({latitude, longitude}, marker = false) {
  const {lat, lon, south, west, decimals, separator} = GeoLabel({
    latitude, longitude, marker: Number(marker), precision: oceanMap.precision, markerPrecision: oceanMap.markerPrecision,
  });
  return lat.toFixed(decimals) + latitudeLabels[south] + separators[separator] + lon.toFixed(decimals) + longitudeLabels[west];
}

/**
 * Sentinel-2 cloudless 2016 by EOX IT Services GmbH, CC BY 4.0. Later years of this mosaic carry a non-commercial
 * licence, so the 2016 one is used. Its imagery has 10 m pixels; open ocean is a flat fill.
 */
export const satelliteImagery = Object.freeze({
  url: (z, x, y) => 'https://tiles.maps.eox.at/wmts/1.0.0/s2cloudless_3857/default/g/' + z + '/' + y + '/' + x + '.jpg',
  minZoom: oceanMap.minZoom, maxZoom: oceanMap.maxZoom, attribution: oceanMap.attribution,
});

/**
 * The tiles that cover a map view, each with its west, south, east and north edges in local metres. `metresPerPixel`
 * sets the zoom: the coarsest whose pixels are no larger than the map's.
 */
export function viewTiles({west, south, east, north}, metresPerPixel, imagery = satelliteImagery, origin = worldOrigin) {
  const {zoom: z, span} = TileZoom({latitude: origin.latitude, metresPerPixel, minimum: imagery.minZoom, maximum: imagery.maxZoom});
  const corner = (e, n) => TileIndex({...geodetic(e, n, origin), span});
  const {column: x0, row: y0} = corner(west, north), {column: x1, row: y1} = corner(east, south);
  const {firstRow, rows, count} = TileWindow({x0, y0, x1, y1, span});
  const tiles = Array.from({length: count}, (_, slot) => {
    const tile = TileCell({slot, x0, firstRow, rows, span});
    const [west, south] = local(tile.south, tile.west, origin), [east, north] = local(tile.north, tile.east, origin);
    return {key: z + '/' + tile.column + '/' + tile.row, url: imagery.url(z, tile.column, tile.row), west, south, east, north};
  });
  return {z, tiles};
}
