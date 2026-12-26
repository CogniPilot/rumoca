import {worldOrigin} from './geo-origin.mjs';
import {directionToEnu, earthRadius, enuDirectionToEcef, eyeToPlanet, planetFrame, planetOrbitOffset,
  planetOrigin, planetTangent, polarRatio} from './planet-camera.mjs';

// The global image supports regional views. The authored island owns close views.
const minimumRemoteRange = 250000;

export function planetNavigation(T, camera, viewport, homeTarget) {
  const localTarget = new T.Vector3();
  const ray = new T.Ray(), sphere = new T.Sphere(new T.Vector3(), 1), hit = new T.Vector3();
  const from = new T.Vector3(), to = new T.Vector3(), normal = new T.Vector3();
  const rotation = new T.Quaternion();
  const direction = new T.Vector3(), eye = new T.Vector3();
  const screen = new T.Vector2();
  const plane = new T.Plane(new T.Vector3(0, 0, 1), -2);
  const home = planetFrame(worldOrigin);
  let focus = home, anchor, travel;

  function normalized(x, y) {
    const bounds = viewport.getBoundingClientRect();
    return screen.set(2 * (x - bounds.left) / bounds.width - 1, 1 - 2 * (y - bounds.top) / bounds.height);
  }

  function surface(x, y, regional) {
    const {x: u, y: v} = normalized(x, y);
    if (!regional) {
      ray.origin.copy(camera.position);
      ray.direction.set(u, v, .5).unproject(camera).sub(camera.position).normalize();
      return ray.intersectPlane(plane, hit)?.clone();
    }
    const tangent = planetTangent(camera.fov, camera.position.length());
    direction.set(u * tangent * camera.aspect, v * tangent, -1).applyQuaternion(camera.quaternion);
    const [dx, dy, dz] = enuDirectionToEcef(direction.x, direction.y, direction.z);
    const {eye: position} = eyeToPlanet(camera.position.x, camera.position.y, camera.position.z);
    ray.origin.set(position[0], position[1], position[2] / polarRatio);
    ray.direction.set(dx, dy, dz / polarRatio).normalize();
    return ray.intersectSphere(sphere, hit)?.clone();
  }

  function place(distance, angle, tilt) {
    const offset = planetOrbitOffset(distance, angle, tilt);
    if (focus === home) {
      direction.copy(homeTarget()).add(localTarget);
      camera.position.copy(direction).add(eye.fromArray(offset));
      camera.up.set(0, 0, 1);
    } else {
      const center = focus.origin.map((value, i) => (value - planetOrigin[i]) * earthRadius);
      const displacement = offset.map((_, i) => focus.east[i]*offset[0] + focus.north[i]*offset[1] + focus.up[i]*offset[2]);
      direction.fromArray(directionToEnu(...center));
      camera.position.copy(direction).add(eye.fromArray(directionToEnu(...displacement)));
      camera.up.fromArray(directionToEnu(...focus.up));
    }
    camera.lookAt(direction);
    camera.updateMatrixWorld();
  }

  function applyAnchor(distance, angle, tilt) {
    place(distance, angle, tilt);
    if (!anchor) return;
    const point = surface(anchor.x, anchor.y, anchor.regional);
    if (!point) return;
    if (anchor.regional) {
      from.copy(point).normalize();
      to.copy(anchor.surface).normalize();
      if (from.distanceToSquared(to) < 1e-18) return;
      rotation.setFromUnitVectors(from, to);
      normal.fromArray(focus.up).applyQuaternion(rotation);
      const latitude = Math.asin(normal.z) * 180 / Math.PI;
      const longitude = Math.atan2(normal.y, normal.x) * 180 / Math.PI;
      focus = Math.hypot(latitude-worldOrigin.latitude, longitude-worldOrigin.longitude) < .05
        ? home : planetFrame({latitude, longitude});
    } else {
      localTarget.add(anchor.surface.clone().sub(point)).clampLength(0, 55);
    }
    place(distance, angle, tilt);
  }

  function begin(x, y, distance) {
    const regional = distance >= minimumRemoteRange;
    const point = surface(x, y, regional);
    anchor = point ? {x, y, surface: point, regional} : undefined;
  }
  function drag(x, y) {
    if (anchor) Object.assign(anchor, {x, y});
  }
  function flyTo(geographic) {
    const destination = geographic === worldOrigin ? home : planetFrame(geographic);
    const start = new T.Vector3(...focus.up);
    const end = new T.Vector3(...destination.up);
    travel = {destination, start, rotation: new T.Quaternion().setFromUnitVectors(start, end)};
    anchor = undefined;
    localTarget.set(0, 0, 0);
  }
  function fly(fraction) {
    if (!travel) return;
    if (fraction >= 1) {
      focus = travel.destination;
      travel = undefined;
      return;
    }
    normal.copy(travel.start).applyQuaternion(rotation.identity().slerp(travel.rotation, fraction));
    focus = planetFrame({latitude: Math.asin(normal.z)*180/Math.PI, longitude: Math.atan2(normal.y,normal.x)*180/Math.PI});
  }
  return {applyAnchor, begin, drag, clear() {anchor = undefined;},
    flyTo, fly, cancelFlight() {travel = undefined;},
    reset() {focus = home; localTarget.set(0, 0, 0); anchor = undefined; travel = undefined;},
    get atIsland() {return focus === home;}, get minDistance() {return focus === home ? 38 : minimumRemoteRange;}};
}
