import {cameraWorldLens, geoDisplacement, geoMarker} from './generated/scene-projections.mjs';
import {geodeticText} from './geo-origin.mjs';
import {oceanMap} from './gui-charts.mjs';
import {directionToEnu, planetFrame, planetOrigin} from './planet-camera.mjs';
import {worlds} from './worlds.mjs';

export function mountPlanetWorldMarkers(T, canvas, signal, enter) {
  const container = document.createElement('div');
  container.className = 'planet-world-markers';
  canvas.after(container);
  signal.addEventListener('abort', () => container.remove(), {once: true});
  const markers = [];
  const view = new T.Vector3();
  for (const [id, world] of Object.entries(worlds)) {
    if (!world.geographic) continue;
    const {name} = world.geographic;
    const {origin, up} = planetFrame(world.geographic);
    const {x, y, z} = geoDisplacement(...planetOrigin, ...origin);
    const position = directionToEnu(x, y, z);
    const button = document.createElement('button');
    button.type = 'button';
    button.className = 'planet-world-marker';
    button.setAttribute('aria-label', name);
    const label = document.createElement('span');
    label.className = 'planet-map-name';
    label.textContent = name + oceanMap.nameSeparator + geodeticText(world.geographic, true);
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
    const eye = camera.position;
    const {horizontal, vertical} = cameraWorldLens(camera.fov, eye.length(), camera.aspect);
    for (const {button, position, normal} of markers) {
      view.fromArray(position).applyMatrix4(camera.matrixWorldInverse);
      const marker = geoMarker(view.x, view.y, view.z, horizontal, vertical, eye.x, eye.y, eye.z, ...position, ...normal);
      button.hidden = !marker.shown;
      if (!button.hidden) {
        button.style.left = marker.left + '%';
        button.style.top = marker.top + '%';
      }
    }
  };
}
