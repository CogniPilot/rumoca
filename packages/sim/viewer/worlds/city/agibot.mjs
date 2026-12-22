import * as T from '../../vendor/three.module.mjs';
import {openAgibotPreview} from '../../agibot-preview.mjs';
import {createAudioSystem} from '../../audio-system.mjs';
import {acceptsSceneKey, actionForKey, addCameraOptions, cycleCameraOption} from '../../presentation-system.mjs';
import {cameraSystem, modelCameraComponents} from '../../camera-system.mjs';
import {trainingCameraDrag} from '../../training-camera.mjs';

function citySupport(city) {
  const walkable = [];
  city.traverse(node => {
    if (node.isMesh && /^(Central junction|Street approach|Block \d+ paving)/.test(node.name)) walkable.push(node);
  });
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

function cityAudio(robot, signal, musicRadio) {
  const audio = createAudioSystem();
  audio.attach(robot.audio, signal);
  let context, bus, muted = musicRadio.muted;
  musicRadio.connectEffects(value => {
    muted = value;
    if (bus) bus.gain.value = muted ? 0 : .7;
    if (!muted && navigator.userActivation?.hasBeenActive) void activate();
  }, signal);
  async function activate() {
    if (muted || signal.aborted) return;
    if (!context) {
      context = new AudioContext();
      bus = context.createGain();
      bus.gain.value = .7;
      bus.connect(context.destination);
      audio.setOutput(context, bus);
    }
    await context.resume().catch(error => {
      if (!signal.aborted) console.warn('City audio unavailable', error);
    });
  }
  for (const name of ['pointerdown', 'keydown', 'click']) {
    addEventListener(name, event => { if (event.isTrusted) void activate(); }, {signal});
  }
  signal.addEventListener('abort', () => {
    audio.dispose();
    if (context?.state !== 'closed') void context?.close().catch(() => {});
  }, {once: true});
  return (camera, running) => audio.update(camera, {active: running && !muted && !document.hidden});
}

export async function walkCity({scene, city, renderer, camera, canvas, menu, status, paused, musicRadio, mountActions}) {
  const lifetime = new AbortController(), {signal} = lifetime;
  addEventListener('pagehide', () => lifetime.abort(), {once: true});
  const enu = new T.Group();
  enu.rotation.x = -Math.PI / 2;
  scene.add(enu);
  const robot = await openAgibotPreview(T, enu, [0, 0, 0], signal, {
    walking: true, heightAt: citySupport(city), report: message => { status.textContent = message; },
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
  const updateAudio = cityAudio(robot, signal, musicRadio);
  let width = 0, height = 0;
  function draw() {
    if (signal.aborted) return;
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
    updateAudio(camera, running);
    renderer.render(scene, camera);
    requestAnimationFrame(draw);
  }
  requestAnimationFrame(draw);
}
