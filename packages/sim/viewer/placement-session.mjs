import * as T from './vendor/three.module.mjs';
import {guardedFrame} from './frame-errors.mjs';
import actions from './gui-actions.mjs';
import {createProfiledWorker} from './worker-profile.mjs';
import {linkToScene, placeChild} from './frames.mjs';
import {bindCables, glbForward} from './linked-visual.mjs';
import {acceptsSceneKey} from './presentation-system.mjs';
import {sessionAt,sessionIndex} from './session-index.mjs';

function frameBinding({body,entity}, entry) {
  const parts = entry.links.map(name => {
    const node = body.getObjectByName(name);
    if (!node) throw Error('Missing link ' + name);
    return node;
  });
  const variants = parts.map((part, slot) => ({
    slot,
    sharp: part.getObjectByName(part.name + '_Sharp'),
    swept: part.getObjectByName(part.name + '_Swept'),
  })).filter(pair => pair.sharp && pair.swept);
  for (const {swept} of variants) swept.scale.setScalar(1);
  const update = bindCables(body, entity.visualization?.cables ?? []);
  const link = new T.Object3D(), inverse = new T.Quaternion();
  const axis = new T.Quaternion().setFromAxisAngle(new T.Vector3(0,1,0),entity.preview?.yaw ?? glbForward);
  function pose(values) {
    linkToScene(values,0,body);
    for (let row = 1; row * 7 < values.length; row++) {
      linkToScene(values,row,link);
      link.quaternion.multiply(axis);
      placeChild(parts[row-1],link,inverse);
    }
    update();
  }
  function exposure(slots) {
    for (const {slot,sharp,swept} of variants) {
      swept.visible = slots.includes(slot);
      sharp.visible = !swept.visible;
    }
  }
  return {pose,exposure};
}

function bindControls(worker, info, signal, toggle, hud) {
  const list = hud.panel;
  const codes = new Set([...info.keys, 'Home', 'ShiftLeft', 'ShiftRight']);
  const held = new Map();
  function change(source, chord, down) {
    for (const code of chord) {
      const owners = held.get(code) ?? new Set();
      const wasDown = owners.size > 0;
      if (down) owners.add(source);
      else owners.delete(source);
      held.set(code, owners);
      if (wasDown !== (owners.size > 0)) worker.postMessage({code,down});
      if (!owners.size) held.delete(code);
    }
    hud.held([...held.keys()]);
  }
  function release() {
    held.clear();
    hud.held([]);
    for (const button of list.querySelectorAll('button.held')) button.classList.remove('held');
    worker.postMessage({blur:true});
  }
  for (const {label, buttons} of info.shortcuts) {
    const row = document.createElement('div');
    const title = document.createElement('span');
    title.textContent = label;
    row.append(title);
    for (const chord of buttons) {
      const key = document.createElement('button');
      key.type = 'button';
      key.textContent = chord.label;
      key.setAttribute('aria-label', label + ' (' + chord.label + ')');
      const press = (id,down) => {
        change(id, chord.keys, down);
        key.classList.toggle('held', down);
      };
      key.addEventListener('pointerdown', e => {
        if (e.button !== 0) return;
        e.preventDefault();
        key.setPointerCapture(e.pointerId);
        press(e.pointerId,true);
      }, {signal});
      key.addEventListener('lostpointercapture', e => press(e.pointerId,false), {signal});
      key.addEventListener('click', e => {
        if (e.detail === 0) {
          press(key,true);
          press(key,false);
        }
      }, {signal});
      row.append(key);
    }
    list.append(row);
  }
  addEventListener('keydown', event => {
    if (!acceptsSceneKey(event) || document.querySelector('dialog[open]')) return;
    const {code} = event;
    if (!codes.has(code) && code !== actions.pause.key) return;
    event.preventDefault();
    event.stopPropagation();
    if (event.repeat) return;
    if (code === actions.pause.key) toggle();
    else change('keyboard',[code],true);
  }, {capture:true,signal});
  addEventListener('keyup', ({code}) => {
    if (codes.has(code)) change('keyboard',[code],false);
  }, {signal});
  addEventListener('blur',release,{signal});
  return release;
}

export async function openSession(placement,canvas,signal,redraw,hud) {
  const index = await sessionIndex(signal);
  const entry = sessionAt(index,placement.world,placement.entity,placement.point);
  if (!entry || signal.aborted) return;
  const bind = frameBinding(placement,entry);
  const help = document.getElementById('cameraHelp');
  const worker = createProfiledWorker(new URL('./placement-worker.mjs',import.meta.url),placement.entity.name);
  const lifetime = new AbortController();
  let swept = [];
  let busy = true, paused = false, last, frame, release, message = '';
  function show(text) {
    placement.systemStatus = text;
    help.textContent = placement.point.label + ' · ' + text;
  }
  function stop(error) {
    lifetime.abort();
    cancelAnimationFrame(frame);
    worker.terminate();
    hud.panel.replaceChildren();
    if (error) {
      canvas.dataset.session = 'failed';
      show('Session stopped · ' + (error.message ?? error));
    }
  }
  signal.addEventListener('abort',() => stop(),{once:true});
  function schedule(limited = false) {
    if (paused || busy || document.hidden || frame !== undefined) return;
    if (limited && last !== undefined) step(performance.now());
    else frame = requestAnimationFrame(step);
  }
  const step = guardedFrame(now => {
    frame = undefined;
    if (paused || document.hidden) return;
    const dt = Math.min(.1,Math.max(0,(now - (last ?? now)) / 1000)) * hud.speed();
    last = now;
    if (!dt) return schedule();
    busy = true;
    worker.postMessage({dt});
  }, stop);
  function display() {
    canvas.dataset.session = paused ? 'paused' : 'live';
    bind.exposure(paused ? [] : swept);
    hud.pause(paused);
    show((paused ? 'Paused · ' : '') + message);
  }
  function toggle() {
    paused = !paused;
    last = undefined;
    release?.();
    display();
    redraw();
    schedule();
  }
  document.addEventListener('visibilitychange',() => {
    last = undefined;
    if (document.hidden) release?.();
    schedule();
  },{signal:lifetime.signal});

  worker.onerror = event => stop(event.message || 'Cannot open the Modelica player');
  worker.onmessage = ({data}) => {
    if (data.error) return stop(data.error);
    if (data.phase) return show(data.phase);
    try {
      bind.pose(data.poses);
      swept = data.swept ?? [];
      if (data.detail != null) hud.detail(data.detail);
      if (data.info) {
        release = bindControls(worker,data.info,lifetime.signal,toggle,hud);
        hud.connect(release,toggle,() => {
          release();
          worker.postMessage({reset:true});
        },lifetime.signal);
        help.title = [data.info.help,'Drag to orbit · Scroll to zoom'].filter(Boolean).join('\n');
        canvas.dataset.solver = JSON.stringify(data.info.receipt);
      }
      canvas.dataset.time = data.time;
      canvas.dataset.nearbySolids = data.solids;
      canvas.dataset.enu = data.poses.slice(0,3).join(',');
      canvas.dataset.links = data.poses.length/7 - 1;
      message = data.status || 'Modelica · ' + data.time.toFixed(1) + ' s';
      display();
      busy = false;
      redraw();
      schedule(data.limited);
    } catch (error) {
      stop(error);
    }
  };
  canvas.dataset.session = 'loading';
  show('Loading Modelica · ' + (entry.bytes/1e6).toFixed(1) + ' MB');
  const {solids} = placement;
  worker.postMessage({entry,version:index.version,solids},solids ? [solids.buffer] : []);
}
