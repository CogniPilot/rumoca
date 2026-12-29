import * as T from '../../vendor/three.module.mjs';
import {openAgibotPreview} from '../../agibot-preview.mjs';
import {mountAudioEffects} from '../../model-audio.mjs';
import {acceptsSceneKey, actionForKey, addCameraOptions, cycleCameraOption} from '../../presentation-system.mjs';
import {cameraSystem, modelCameraComponents} from '../../camera-system.mjs';
import {frameMeter} from '../../world-hud.mjs';
import {trainingCameraDrag} from '../../training-camera.mjs';
import {guardedFrame, showPageError} from '../../frame-errors.mjs';

function citySupport(city, surfaces) {
  const walkable = [];
  city.traverse(node => {
    if (!node.isMesh) return;
    for (let owner = node; owner; owner = owner.parent) {
      if (surfaces.includes(owner.userData.name ?? owner.name)) {
        walkable.push(node);
        break;
      }
    }
  });
  if (!walkable.length) throw Error('The scene has no walking surfaces.');
  city.updateMatrixWorld(true);
  const ray = new T.Raycaster(), origin = new T.Vector3(), down = new T.Vector3(0, -1, 0), hits = [];
  return (east, north, up, slope) => {
    ray.set(origin.set(east, up + .2, -north), down);
    hits.length = 0;
    ray.intersectObjects(walkable, false, hits);
    slope[0] = slope[1] = 0;
    return hits[0]?.point.y ?? 0;
  };
}

export async function walkCity({point, surfaces, scene, city, renderer, camera, beginTiming, canvas, menu, status, paused, musicRadio, mountActions}) {
  const lifetime = new AbortController(), {signal} = lifetime;
  addEventListener('pagehide', () => lifetime.abort(), {once: true});
  const enu = new T.Group();
  enu.rotation.x = -Math.PI / 2;
  scene.add(enu);
  const robot = await openAgibotPreview(T, enu, point?.positionENU ?? [0, 0, 0], signal, {
    heading: Math.PI / 2 - (point?.heading ?? Math.PI / 2),
    walking: true, heightAt: citySupport(city, surfaces ?? []), report: message => { status.textContent = message; },
  });
  mountActions(robot.actions);
  addCameraOptions(menu, robot.views, new URL(location.href).searchParams.get('view'), {exclusive: true, signal});
  const views = cameraSystem(T, camera, id => modelCameraComponents(robot.views.get(id)));
  const selectView = () => robot.views.has(menu.value) && views.select(menu.value);
  canvas.style.touchAction = 'none';
  trainingCameraDrag(canvas, signal, {
    orbit(dx, dy) {
      if (selectView()) views.turn(dx * .008, dy * .006);
    },
  });
  canvas.addEventListener('wheel', event => {
    event.preventDefault();
    if (selectView()) views.zoom(Math.exp(event.deltaY * .0015));
  }, {passive: false, signal});
  addEventListener('keydown', event => {
    if (!acceptsSceneKey(event)) return;
    const action = actionForKey(robot.actions, event.code);
    if (!action) return;
    event.preventDefault();
    if (event.repeat) return;
    if (action === 'cycleCamera') cycleCameraOption(menu, robot.views.keys());
    else robot.command(action);
  }, {signal});
  const audio = mountAudioEffects(signal, musicRadio);
  audio.attach(robot.audio);
  let width = 0, height = 0;
  const measure = frameMeter();
  const draw = guardedFrame(now => {
    if (signal.aborted) return;
    const timing = beginTiming?.();
    const running = !paused();
    robot.setPaused(!running);
    const w = canvas.clientWidth, h = canvas.clientHeight;
    if (w > 0 && h > 0 && (w !== width || h !== height)) {
      width = w;
      height = h;
      renderer.setSize(w, h, false);
      camera.aspect = w / h;
      camera.updateProjectionMatrix();
    }
    const view = robot.views.get(menu.value);
    if (view) {
      const entity = views.select(view.id);
      views.projection(view.fovDegrees);
      views.place(view);
      views.apply(entity.mount.range, 0, false);
      camera.updateMatrixWorld();
    }
    audio.update(camera, running);
    renderer.render(scene, camera);
    timing?.mark('scene');
    const time = robot.clock();
    timing?.end(time);
    measure(now, time);
    requestAnimationFrame(draw);
  }, error => {
    lifetime.abort();
    showPageError(error);
  });
  requestAnimationFrame(draw);
}
