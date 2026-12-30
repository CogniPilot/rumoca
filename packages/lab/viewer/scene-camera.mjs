import guiActions, {cameraControls, orbitFallback} from './gui-actions.mjs';
import {cameraGesture, cameraFraming} from './generated/scene-projections.mjs';
import {sceneKit as T} from './frames.mjs';
import {cameraSystem, modelCameraComponents} from './camera-system.mjs';
import {acceptsSceneKey, addCameraOptions, bindCameraViews, cameraChoice, cycleCameraOption} from './presentation-system.mjs';
import {trainingCameraDrag} from './training-camera.mjs';

export {emptyWorldCameraViews} from './gui-actions.mjs';

// Presets use ENU coordinates in the world or in the selected entity's frame.
function cameraScope({body, views: declarations, initialView}, camera) {
  const root = new T.Group();
  root.rotation.x = -Math.PI / 2;
  body?.add(root);
  const world = new T.Group();
  world.rotation.x = -Math.PI / 2;
  const anchors = {root,world};
  const declared = bindCameraViews(declarations ?? [], anchors);
  const views = declared.size ? declared : bindCameraViews([orbitFallback], anchors);
  const {selected, canCycle} = cameraChoice(views, initialView);
  return {
    body, views, selected, canCycle,
    rig: cameraSystem(T, camera, id => modelCameraComponents(views.get(id))),
  };
}

export function mountSceneCamera(canvas, camera, {world, signal, redraw, planet, ground = () => 0, arrowNavigation = true}) {
  const panel = document.createElement('details');
  panel.className = 'scene-camera';
  const summary = document.createElement('summary');
  summary.textContent = cameraControls.title;
  const controls = document.createElement('div');
  controls.className = 'scene-camera-controls';
  const targetLabel = document.createElement('strong');
  const label = document.createElement('label');
  label.textContent = cameraControls.selector;
  const menu = document.createElement('select');
  menu.setAttribute('aria-label', cameraControls.accessibleName);
  label.append(menu);
  const actions = document.createElement('div');
  actions.className = 'scene-camera-actions';
  controls.append(targetLabel, label, actions);
  panel.append(summary, controls);

  const defaultNear = camera.near;
  const gesture = (x, y, keyboard=0, wheel=0, mode=0) =>
    cameraGesture(x, y, keyboard, wheel, mode, canvas.clientHeight);
  function move(x, y, keyboard, pan) {
    const input = gesture(x, y, keyboard);
    if (pan) scope?.rig.pan(input.panX, input.panY, canvas.clientHeight);
    else scope?.rig.turn(input.turnX, input.turnY);
    redraw();
  }
  const subjectPosition = new T.Vector3();
  const scopes = new WeakMap();
  const worldScope = {views: world.views};
  let scope;
  const angles={yaw:0,lift:0,offset:0};
  const sight=new T.Vector3(),gaze=new T.Vector3();
  function look(yaw,pitch=0){
    angles.yaw=yaw;
    angles.lift=pitch;
    redraw();
  }
  function select(label, target) {
    const source = target ?? worldScope;
    if (!scopes.has(source)) scopes.set(source, cameraScope(source, camera));
    scope = scopes.get(source);
    targetLabel.textContent = target ? label : world.label;
    addCameraOptions(menu, scope.views, scope.selected, {exclusive: true});
    reset();
    previous.disabled = next.disabled = !scope.canCycle;
    redraw();
  }
  function impact(target, terminal) {
    const subject = scopes.get(target);
    if (!subject) return;
    const choice = cameraChoice(subject.views, subject.selected, terminal, subject.priorView);
    if (!choice.changed) return;
    subject.selected = choice.selected;
    subject.priorView = choice.prior;
    if (scope === subject) {
      menu.value = subject.selected;
      reset();
    }
  }
  function cycle(direction) {
    cycleCameraOption(menu, scope.views.keys(), direction);
  }
  function reset() {
    planet?.reset();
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
  const previous = addAction(cameraControls.previous, () => cycle(-1));
  const next = addAction(cameraControls.next, () => cycle(1));
  addAction(cameraControls.lookUp, () => {
    if (!scope) return;
    const {mount, orbit, look} = scope.rig.select(scope.selected);
    if (mount.tracked) look.pitch = gesture(0, 0).lookUp;
    else orbit.tilt = mount.minTilt;
    redraw();
  });
  addAction(cameraControls.reset, reset);
  menu.addEventListener('change', () => {
    scope.selected = menu.value;
    reset();
  }, {signal});
  trainingCameraDrag(canvas, signal, {
    grab: planet && {...planet, drag(x,y) { planet.drag(x,y); redraw(); }},
    orbit(dx, dy) { move(dx, dy, 0, false); },
    pan(dx, dy) { move(dx, dy, 0, true); },
  });
  canvas.addEventListener('wheel', event => {
    event.preventDefault();
    scope?.rig.zoom(gesture(0, 0, 0, event.deltaY, event.deltaMode).scale);
    redraw();
  }, {passive: false, signal});
  canvas.addEventListener('keydown', event => {
    if (!arrowNavigation) return;
    const [right, left, up, down] = cameraControls.arrows;
    const dx = Number(event.key === right) - Number(event.key === left);
    const dy = Number(event.key === down) - Number(event.key === up);
    if (!scope || (!dx && !dy)) return;
    event.preventDefault();
    move(dx, dy, 1, event.shiftKey);
  }, {signal});
  addEventListener('keydown', event => {
    if (scope && acceptsSceneKey(event) && event.code === guiActions.cycleCamera.key && !event.repeat) cycle(event.shiftKey ? -1 : 1);
  }, {signal});

  return {panel, select, look, angles, impact, get viewId(){return scope?.selected;},
    get onboard(){return !!scope?.views.get(scope.selected)?.onboard;},
    cycle, reset, resetWorld() { select(world.label); }, draw() {
    if (!scope) return;
    const {rig, selected, views} = scope;
    const view = views.get(selected);
    const {mount, orbit} = rig.select(selected);
    const near = view.near ?? defaultNear;
    const fit = Number(Boolean(scope.body && view.mode === 'orbit'));
    const frame = cameraFraming(view.fovDegrees, camera.aspect, fit, -1, 0, near);
    const {yaw:headYaw,lift:headPitch}=angles;
    const distance = orbit.distance;
    if (planet && view.mode === 'orbit') orbit.distance = planet.limits(mount, orbit);
    rig.place(view, ground() + frame.clearance,headYaw,headPitch);
    orbit.distance = distance;
    if (scope.body && view.target === 'subject') {
      scope.body.getWorldPosition(subjectPosition);
      camera.lookAt(subjectPosition);
      const range = camera.position.distanceTo(subjectPosition);
      rig.projection(cameraFraming(frame.vertical, camera.aspect, 0, view.framingHeight, range, near).vertical, near);
    } else rig.projection(frame.vertical, near);
    // Measure from the fixed mount through both the drag and gamepad rotations.
    if(view.mode==='firstPerson')camera.getWorldDirection(sight);
    rig.apply(view.orbit?.distance ?? mount.range, 0, false);
    if(view.mode==='firstPerson'){
      if(headYaw)camera.rotateY(headYaw);
      if(headPitch)camera.rotateX(headPitch);
      angles.offset=sight.angleTo(camera.getWorldDirection(gaze));
    }else angles.offset=0;
    return view.mode === 'firstPerson' && !view.showBody ? scope.body : undefined;
  }};
}
