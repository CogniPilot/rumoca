import {worldOrigin} from './geo-origin.mjs';
import {cameraWorldEye, cameraWorldFrame, cameraWorldLens, cameraWorldOrbit, cameraWorldZoom, geoAxis, geoSite} from './generated/scene-projections.mjs';

const settings = cameraWorldZoom(0, 1);
export const {earthRadius, polar: polarRatio} = settings;
export const planetRange = Object.freeze({min: settings.minimum, initial: settings.initialRange,
  max: settings.maximum, remote: settings.remoteMinimum});

export function planetFrame({latitude, longitude}) {
  const site = geoSite(latitude, longitude, 0, 0, 0);
  const frame = cameraWorldFrame(site.latitude, site.longitude);
  return {east: [frame.ex, frame.ey, 0], north: [frame.nx, frame.ny, frame.nz],
    up: [frame.ux, frame.uy, frame.uz], origin: [frame.ox, frame.oy, frame.oz]};
}
const ocean = planetFrame(worldOrigin);
export const {east, north, up, origin: planetOrigin} = ocean;

export function planetDistance(value) {
  return cameraWorldZoom(Number(value) || planetRange.initial, 1).overview;
}

export function planetBlend(distance) {
  return cameraWorldZoom(distance, 1).opacity;
}

export function planetOrbitOffset(distance, bearing, tilt) {
  const offset = cameraWorldOrbit(distance, bearing, tilt);
  return [offset.east, offset.north, offset.up];
}

export function enuDirectionToEcef(x, y, z, {east, north, up} = ocean) {
  return east.map((component, i) => geoAxis(component, north[i], up[i], x, y, z).component);
}

export function eyeToPlanet(x, y, z, frame = ocean) {
  const p = cameraWorldEye(...frame.origin, ...enuDirectionToEcef(x, y, z, frame));
  return {eye: [p.x, p.y, p.z], squaredOffset: p.squaredOffset};
}

export function directionToEnu(x, y, z, {east, north, up} = ocean) {
  return [east, north, up].map(frame => geoAxis(...frame, x, y, z).component);
}

export function planetTangent(fov, distance) {
  return cameraWorldLens(fov, distance, 1).vertical;
}
