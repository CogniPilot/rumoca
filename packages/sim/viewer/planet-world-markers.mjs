import {directionToEnu, earthRadius, planetFrame, planetOrigin, planetTangent} from './planet-camera.mjs';
import {worlds} from './worlds.mjs';

export function mountPlanetWorldMarkers(T, canvas, signal, enter) {
  const container = document.createElement('div');
  container.className = 'planet-world-markers';
  canvas.after(container);
  signal.addEventListener('abort', () => container.remove(), {once: true});
  const markers = [];
  const point = new T.Vector3(), view = new T.Vector3(), eye = new T.Vector3();
  const direction = new T.Vector3();
  for (const [id, world] of Object.entries(worlds)) {
    if (!world.geographic) continue;
    const {name, latitude, longitude} = world.geographic;
    const {origin, up} = planetFrame(world.geographic);
    const position = directionToEnu(...origin.map((value, i) => (value - planetOrigin[i]) * earthRadius));
    const button = document.createElement('button');
    button.type = 'button';
    button.className = 'planet-world-marker';
    button.setAttribute('aria-label', name);
    const label = document.createElement('span');
    label.className = 'planet-map-name';
    label.textContent = name + ' · ' + Math.abs(latitude).toFixed(2) + (latitude < 0 ? '° S, ' : '° N, ') +
      Math.abs(longitude).toFixed(2) + (longitude < 0 ? '° W' : '° E');
    button.append(label);
    button.ondblclick = () => enter(id, world);
    button.onkeydown = event => {
      if (event.key === 'Enter' || event.key === ' ') {
        event.preventDefault();
        enter(id, world);
      }
    };
    container.append(button);
    markers.push({button, position, normal: directionToEnu(...up)});
  }
  return function drawMarkers(camera, show) {
    container.hidden = !show;
    if (!show) return;
    const tangent = planetTangent(camera.fov, camera.position.length());
    for (const {button, position, normal} of markers) {
      point.fromArray(position);
      view.copy(point).applyMatrix4(camera.matrixWorldInverse);
      eye.copy(camera.position).sub(point);
      const px = view.x / (-view.z * tangent * camera.aspect);
      const py = view.y / (-view.z * tangent);
      button.hidden = view.z >= 0 || Math.abs(px) >= .98 || Math.abs(py) >= .98 || eye.dot(direction.fromArray(normal)) <= 0;
      if (!button.hidden) {
        button.style.left = (px + 1) * 50 + '%';
        button.style.top = (1 - py) * 50 + '%';
      }
    }
  };
}
