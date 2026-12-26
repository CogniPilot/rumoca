import {worldOrigin} from './geo-origin.mjs';

// WGS84 tangent frame, matching Rumoca.Geodesy.wgs84Ecef and ecefToEnuRotation.
export const earthRadius = 6378137;
export const polarRatio = 1 - 1 / 298.257223563;
const eccentricitySquared = 1 - polarRatio ** 2;
const radians = Math.PI / 180;
export function planetFrame({latitude, longitude}) {
  const lat = latitude * radians, lon = longitude * radians;
  const east = [-Math.sin(lon), Math.cos(lon), 0];
  const north = [-Math.sin(lat) * Math.cos(lon), -Math.sin(lat) * Math.sin(lon), Math.cos(lat)];
  const up = [Math.cos(lat) * Math.cos(lon), Math.cos(lat) * Math.sin(lon), Math.sin(lat)];
  const prime = 1 / Math.sqrt(1 - eccentricitySquared * Math.sin(lat) ** 2);
  const origin = [prime * up[0], prime * up[1], prime * up[2] * polarRatio ** 2];
  return {east, north, up, origin};
}
export const {east, north, up, origin: planetOrigin} = planetFrame(worldOrigin);
export const planetRange = Object.freeze({min: 38, initial: 115, max: 384400000});
const clamp = (x, a, b) => Math.max(a, Math.min(x, b));
const smooth = x => clamp(x, 0, 1) ** 2 * (3 - 2 * clamp(x, 0, 1));

export function planetDistance(value) {
  return clamp(Number(value) || planetRange.initial, planetRange.min, planetRange.max);
}

export function planetBlend(distance) {
  return smooth((distance - 650) / 1750);
}

export function planetOrbitOffset(distance, bearing, tilt) {
  const overhead = smooth(Math.log(distance / 450) / Math.log(10000000 / 450));
  const pitch = tilt + (1.565 - tilt) * overhead;
  const horizontal = distance * Math.cos(pitch);
  return [horizontal * Math.cos(bearing), horizontal * Math.sin(bearing), distance * Math.sin(pitch)];
}

export function enuDirectionToEcef(x, y, z) {
  return east.map((component, i) => component * x + north[i] * y + up[i] * z);
}

export function eyeToPlanet(x, y, z) {
  const displacement = enuDirectionToEcef(x / earthRadius, y / earthRadius, z / earthRadius);
  const eye = planetOrigin.map((component, i) => component + displacement[i]);
  return {eye, squaredOffset: eye[0] ** 2 + eye[1] ** 2 + (eye[2] / polarRatio) ** 2 - 1};
}

export function directionToEnu(x, y, z) {
  return [east, north, up].map(frame => frame[0] * x + frame[1] * y + frame[2] * z);
}

export function planetTangent(fov, distance) {
  return Math.min(Math.tan(fov * Math.PI / 360), Math.max(.03, 11000000 / distance));
}
