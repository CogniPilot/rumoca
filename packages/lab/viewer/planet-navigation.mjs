import {worldOrigin} from './geo-origin.mjs';
import {directionToEnu, enuDirectionToEcef, eyeToPlanet, planetFrame, planetOrbitOffset,
  planetRange, planetTangent} from './planet-camera.mjs';
import {cameraPointer, cameraSurfaceHit, cameraWorldDirection, cameraLocalTarget, cameraWorldZoom,
  geoArc, geoDisplacement, geoPickRay} from './generated/scene-projections.mjs';

export function planetNavigation(T, camera, viewport, homeTarget, site = worldOrigin) {
  const localTarget = new T.Vector3();
  const from = new T.Vector3(), to = new T.Vector3(), normal = new T.Vector3();
  const rotation = new T.Quaternion();
  const direction = new T.Vector3(), eye = new T.Vector3();
  const home = planetFrame(site);
  let focus = home, anchor, travel;

  function surface(x, y, regional) {
    const bounds = viewport.getBoundingClientRect();
    const tangent = planetTangent(camera.fov, camera.position.length());
    const ray = cameraPointer(x - bounds.left, y - bounds.top, bounds.width, bounds.height, tangent, camera.aspect);
    direction.set(ray.right, ray.up, -1).applyQuaternion(camera.quaternion);
    if (!regional) {
      const {distance} = cameraSurfaceHit(0, camera.position.z, direction.z, 0, 0);
      if (distance >= 0) return camera.position.clone().addScaledVector(direction,distance);
      return;
    }
    // The displayed ellipsoid becomes a unit sphere in polar-scaled ECEF.
    const [dx, dy, dz] = enuDirectionToEcef(direction.x, direction.y, direction.z, home);
    const {eye: position} = eyeToPlanet(camera.position.x, camera.position.y, camera.position.z, home);
    const hit = geoPickRay(...position, dx, dy, dz);
    eye.set(hit.ox, hit.oy, hit.oz);
    direction.set(hit.ux, hit.uy, hit.uz);
    const {distance} = cameraSurfaceHit(1, 0, 0, hit.center, hit.radiusSquared);
    if (distance >= 0) return eye.clone().addScaledVector(direction,distance);
  }

  function place(distance, angle, tilt) {
    const offset = planetOrbitOffset(distance, angle, tilt);
    if (focus === home) {
      direction.copy(homeTarget()).add(localTarget);
      camera.position.copy(direction).add(eye.fromArray(offset));
      camera.up.set(0, 0, 1);
    } else {
      const center = geoDisplacement(...home.origin, ...focus.origin);
      const displacement = enuDirectionToEcef(...offset, focus);
      direction.fromArray(directionToEnu(center.x, center.y, center.z, home));
      camera.position.copy(direction).add(eye.fromArray(directionToEnu(...displacement, home)));
      camera.up.fromArray(directionToEnu(...focus.up, home));
    }
    camera.lookAt(direction);
    camera.updateMatrixWorld();
  }

  function rotated(axis, arc) {
    rotation.set(arc.qx, arc.qy, arc.qz, arc.qw);
    normal.fromArray(axis).applyQuaternion(rotation);
    return cameraWorldDirection(normal.x, normal.y, normal.z, site.latitude, site.longitude);
  }

  function applyAnchor(distance, angle, tilt) {
    place(distance, angle, tilt);
    if (!anchor) return;
    const point = surface(anchor.x, anchor.y, anchor.regional);
    if (!point) return;
    if (anchor.regional) {
      from.copy(point).normalize();
      to.copy(anchor.surface).normalize();
      const arc = geoArc(from.x, from.y, from.z, to.x, to.y, to.z, 1);
      if (!arc.moved) return;
      const target = rotated(focus.up, arc);
      focus = target.atHome ? home : planetFrame(target);
    } else {
      localTarget.add(anchor.surface.clone().sub(point));
      localTarget.multiplyScalar(cameraLocalTarget(localTarget.length()).scale);
    }
    place(distance, angle, tilt);
  }

  function begin(x, y, distance) {
    const regional = !!cameraWorldZoom(distance, 1).regional;
    const point = surface(x, y, regional);
    anchor = point ? {x, y, surface: point, regional} : undefined;
  }
  function drag(x, y) {
    if (anchor) Object.assign(anchor, {x, y});
  }
  function flyTo(geographic) {
    const destination = geographic === site ? home : planetFrame(geographic);
    travel = {destination, start: focus.up};
    anchor = undefined;
    localTarget.set(0, 0, 0);
  }
  function fly(fraction) {
    if (!travel) return;
    const arc = geoArc(...travel.start, ...travel.destination.up, fraction);
    if (arc.complete) {
      focus = travel.destination;
      travel = undefined;
      return;
    }
    focus = planetFrame(rotated(travel.start, arc));
  }
  return {applyAnchor, begin, drag, clear() {anchor = undefined;},
    flyTo, fly, cancelFlight() {travel = undefined;},
    reset() {focus = home; localTarget.set(0, 0, 0); anchor = undefined; travel = undefined;},
    get atIsland() {return focus === home;},
    get minDistance() {return cameraWorldZoom(planetRange.min, Number(focus === home)).range;}};
}
