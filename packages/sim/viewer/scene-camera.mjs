import guiActions from './gui-actions.json' with {type:'json'};
import * as T from './vendor/three.module.mjs';
import {cameraSystem, modelCameraComponents} from './camera-system.mjs';
import {acceptsSceneKey, addCameraOptions, bindCameraViews, cycleCameraOption} from './presentation-system.mjs';
import {trainingCameraDrag} from './training-camera.mjs';

const fallback = {
  id: 'orbit', label: 'Orbit', mode: 'orbit', anchor: 'root', frame: 'root',
  forward: [1, 0, 0], up: [0, 0, 1], offset: [0, 0, 1],
  orbit: {angle: 2.55, tilt: .38, distance: 11, minDistance: 2, maxDistance: 180},
  fovDegrees: 50,
};

export async function emptyWorldCameraViews() {
  const response = await fetch(new URL('./empty-world-cameras.json', import.meta.url));
  if (!response.ok) throw Error('Empty World camera views could not be loaded.');
  return response.json();
}

// Presets use ENU coordinates in the world or in the selected entity's frame.
function cameraScope({body, views: declarations, initialView}, camera) {
  const root = new T.Group();
  root.rotation.x = -Math.PI / 2;
  body?.add(root);
  const anchors = {root};
  const declared = bindCameraViews(declarations ?? [], anchors);
  const views = declared.size ? declared : bindCameraViews([fallback], anchors);
  return {
    body, views, selected: views.has(initialView) ? initialView : views.keys().next().value,
    rig: cameraSystem(T, camera, id => modelCameraComponents(views.get(id))),
  };
}

export function mountSceneCamera(canvas, camera, {world, signal, redraw, arrowNavigation = true}) {
  const panel = document.createElement('details');
  panel.className = 'scene-camera';
  const summary = document.createElement('summary');
  summary.textContent = 'Camera';
  const controls = document.createElement('div');
  controls.className = 'scene-camera-controls';
  const targetLabel = document.createElement('strong');
  const label = document.createElement('label');
  label.textContent = 'View';
  const menu = document.createElement('select');
  menu.setAttribute('aria-label', 'Camera view');
  label.append(menu);
  const actions = document.createElement('div');
  actions.className = 'scene-camera-actions';
  controls.append(targetLabel, label, actions);
  panel.append(summary, controls);

  const defaultNear = camera.near;
  const scopes = new WeakMap();
  const worldScope = {views: world.views};
  let scope;
  function select(label, target) {
    const source = target ?? worldScope;
    if (!scopes.has(source)) scopes.set(source, cameraScope(source, camera));
    scope = scopes.get(source);
    targetLabel.textContent = target ? label : world.label;
    addCameraOptions(menu, scope.views, scope.selected, {exclusive: true});
    scope.rig.select(scope.selected);
    previous.disabled = next.disabled = scope.views.size < 2;
    redraw();
  }
  function cycle(direction) {
    const views = [...scope.views.keys()];
    cycleCameraOption(menu, direction < 0 ? views.reverse() : views);
  }
  function reset() {
    scope.rig.reset(scope.selected);
    redraw();
  }
  function addAction(text, action) {
    const button = document.createElement('button');
    button.type = 'button';
    button.textContent = text;
    button.addEventListener('click', action, {signal});
    actions.append(button);
    return button;
  }
  const previous = addAction('Previous', () => cycle(-1));
  const next = addAction('Next', () => cycle(1));
  addAction('Reset view', reset);
  menu.addEventListener('change', () => {
    scope.selected = menu.value;
    scope.rig.select(scope.selected);
    redraw();
  }, {signal});
  trainingCameraDrag(canvas, signal, {
    orbit(dx, dy) { scope?.rig.turn(dx * .008, dy * .008); redraw(); },
    pan(dx, dy) { scope?.rig.pan(dx, dy, canvas.clientHeight); redraw(); },
  });
  canvas.addEventListener('wheel', event => {
    event.preventDefault();
    const pixels = event.deltaY * ([1, 16, canvas.clientHeight][event.deltaMode] ?? 1);
    scope?.rig.zoom(Math.exp(pixels * .001));
    redraw();
  }, {passive: false, signal});
  canvas.addEventListener('keydown', event => {
    if (!arrowNavigation) return;
    const dx = Number(event.key === 'ArrowRight') - Number(event.key === 'ArrowLeft');
    const dy = Number(event.key === 'ArrowDown') - Number(event.key === 'ArrowUp');
    if (!scope || (!dx && !dy)) return;
    event.preventDefault();
    if (event.shiftKey) scope.rig.pan(dx * 20, dy * 20, canvas.clientHeight);
    else scope.rig.turn(dx * .16, dy * .16);
    redraw();
  }, {signal});
  addEventListener('keydown', event => {
    if (scope && acceptsSceneKey(event) && event.code === guiActions.cycleCamera.key && !event.repeat) cycle(event.shiftKey ? -1 : 1);
  }, {signal});

  return {panel, select, cycle, reset, resetWorld() { select(world.label); reset(); }, draw() {
    if (!scope) return;
    const {rig, selected, views} = scope;
    const view = views.get(selected);
    const {mount} = rig.select(selected);
    // Keep the subject framed on the narrower axis when turning a phone.
    const fit = scope.body && view.mode === 'orbit' && camera.aspect < 1;
    const fov = fit ? Math.min(100, 360 / Math.PI * Math.atan(
      Math.tan(view.fovDegrees * Math.PI / 360) / camera.aspect)) : view.fovDegrees;
    rig.projection(fov, view.near ?? defaultNear);
    rig.place(view);
    rig.apply(view.orbit?.distance ?? mount.range, 0, false);
    return view.mode === 'firstPerson' && !view.showBody ? scope.body : undefined;
  }};
}
