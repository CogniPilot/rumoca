import {hardwareText,startup,PolicyDemand,SessionFrame,SessionTransport} from './gui-launcher.mjs';
import {pilotFor,pilotLaunch} from './catalog-placements.mjs';
import {sessionBuild} from './renderer-choice.mjs';
import {bindPaths} from './scene-paths.mjs';
import {sceneFrameSize} from './generated/scene-projections.mjs';
import {bindInstances} from './scene-instances.mjs';
import {instrumentPanel} from './session-controls.mjs';
import {bindGamepad} from './session-gamepad.mjs';
import actions from './gui-actions.mjs';
import {createProfiledWorker} from './worker-profile.mjs';
import {bindLinkPoses, linkMeshRotation} from './frames.mjs';
import {bindCables, glbForward} from './linked-visual.mjs';
import {acceptsSceneKey, presentationQueue} from './presentation-system.mjs';
import {sessionLoading} from './gui-form.mjs';
import {sessionsAt,sessionAt,sessionIndex,physicsChoices,selectPhysics} from './session-index.mjs';

function frameBinding({body,entity}, entry, signal) {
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
  const axis = linkMeshRotation(entity.visualization?.linkFrame,entity.preview?.yaw ?? glbForward);
  const apply = bindLinkPoses(body, parts, axis, signal);
  function pose(values) {
    apply(values);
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
  const codes = new Set([...info.keys, 'Home', 'ShiftLeft', 'ShiftRight', 'PadDown', 'PadRightStick']);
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
  const recenter=bindGamepad({signal,codes,change,worker,hud,bindings:info.dashboard?.buttons});
  function release({keepTaps = false} = {}) {
    recenter?.();
    // Changing control banks must release held inputs while preserving
    // completed button presses waiting for the next simulation sample.
    if (keepTaps) for (const code of held.keys()) worker.postMessage({code,down:false});
    else worker.postMessage({blur:true});
    held.clear();
    hud.held([]);
    for (const button of list.querySelectorAll('button.held')) button.classList.remove('held');
  }
  const layouts = [];
  for (const {id, label, buttons} of info.shortcuts) {
    const row = document.createElement('div');
    if (id) row.dataset.control = id;
    const title = document.createElement('span');
    title.textContent = label;
    row.append(title);
    const manual = info.dashboard?.transmitter_shortcuts?.find(row => row.id === id);
    for (const [index, initial] of buttons.entries()) {
      let chord = initial;
      const key = document.createElement('button');
      key.type = 'button';
      const text = document.createTextNode(chord.label);
      key.append(text);
      key.setAttribute('aria-label', label + ' (' + chord.label + ')');
      if (manual && manual.buttons[index]?.label !== initial.label) layouts.push(active => {
        chord = active ? manual.buttons[index] : initial;
        text.data = chord.label;
        key.dataset.key = chord.label;
        key.title = label + ' (' + chord.label + ')';
        key.setAttribute('aria-label', key.title);
      });
      if (chord.pad) {
        key.dataset.pad=chord.pad;
        key.dataset.command=label;
      }
      const pressed = new Map();
      const press = (id,down) => {
        if (down) pressed.set(id, chord.keys);
        change(id, pressed.get(id) ?? chord.keys, down);
        if (!down) pressed.delete(id);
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
  const update = instrumentPanel(list, info.dashboard, (levelId, value) => {
    worker.postMessage({levelId, value});
  },() => release({keepTaps:true}),signal,hud.mountPage,active => {
    for (const changeKeys of layouts) changeKeys(active);
  });
  return {release,update,tapKey(code,down){
    if(!codes.has(code))return;
    if(down!==undefined)return change('cockpit',[code],down);
    change('cockpit',[code],true);
    change('cockpit',[code],false);
  }};
}

export async function openSession(placement,canvas,signal,redraw,hud,connectInstruments,surface) {
  const index = await sessionIndex(signal);
  const entries = sessionsAt(index,placement.world,placement.entity,placement.point);
  if (signal.aborted) return;
  const base = entries.find(row => !row.fidelity);
  if (!base) {
    bindGamepad({signal,hud});
    return;
  }
  let current;
  const variants = physicsChoices(entries);
  const requested = new URL(location.href).searchParams.get('fidelity');
  const selected = selectPhysics(entries,requested);
  function switchModel(entry) {
    current?.abort();
    surface?.setSurface();
    current = new AbortController();
    const lifetime = current.signal;
    const id = entry.fidelity?.id ?? 'full';
    canvas.dataset.fidelity = id;
    for (const key of ['time','presentationTime','instances','solver','enu']) delete canvas.dataset[key];
    hud.pause(false);
    // The worker takes ownership of the collision buffer. Keep the original
    // with the scene when another session may be started without reloading it.
    const solids = variants.length ? placement.solids?.slice() : placement.solids;
    const shore = variants.length ? placement.district?.shore?.slice() : placement.district?.shore;
    return runSession({index,entry,placement,canvas,signal:lifetime,redraw,hud,connectInstruments,surface,solids,shore});
  }
  signal.addEventListener('abort',() => current?.abort(),{once:true});
  hud.fidelities(variants.map(row=>row.fidelity), selected.fidelity?.id ?? 'full', id => {
    const entry = selectPhysics(entries,id);
    const url = new URL(location.href);
    if (entry.fidelity) url.searchParams.set('fidelity',entry.fidelity.id);
    else url.searchParams.delete('fidelity');
    history.replaceState(history.state,'',url);
    switchModel(entry).catch(error => {
      if (signal.aborted || canvas.dataset.fidelity !== id) return;
      canvas.dataset.session='failed';
      placement.systemStatus=error.message;
      document.getElementById('cameraHelp').textContent=error.message;
    });
  }, (id,model) => {
    const point=placement.world.spawnPoints.find(p=>p.id===id);
    return !!sessionAt(index,placement.world,placement.entity,point,model);
  });
  return switchModel(selected);
}

async function runSession({index,entry,placement,canvas,signal,redraw,hud,connectInstruments,surface,solids,shore}) {
  const help = document.getElementById('cameraHelp');
  const params=new URL(location.href).searchParams;
  const request=params.get('pilot');
  const pilot=pilotFor(placement.world,placement.entity,request,entry.spawn);
  const arena=pilot && request==='match' ? await import('./air-match.mjs') : undefined;
  const match=arena?.matchSeats(placement,index,entry.fidelity?.id,pilot);
  const armed=!!match && arena.matchArmed(params);
  if (armed) {
    const {modelMetadata} = await import('./worlds.mjs');
    const {matchAsset,matchAudio,matchRadio,damageParts} = await modelMetadata(placement.entity.id);
    placement.equipment={matchAsset,matchAudio,matchRadio,damageParts};
  }
  if(signal.aborted)return;
  const lifetime = new AbortController();
  const bind = frameBinding(placement,entry,lifetime.signal);
  const worker = createProfiledWorker(match?new URL('./arena-worker.mjs',import.meta.url):new URL('./placement-worker.mjs',import.meta.url),placement.entity.name);
  let updateInstances, updatePaths;
  let swept = [];
  let paused = false, release, speed, updateControls, updateInstruments, message = '';
  function transport() {
    return SessionTransport({requested:hud.speed(),paused:+paused,hidden:+document.hidden,
      live:+(canvas.dataset.session==='live')});
  }
  const {optimize,targetHz:target}=sessionBuild(params);
  const total=match?.length??1;
  signal.addEventListener('abort',() => stop(),{once:true});
  const profile=optimize && await import('./frame-queue.mjs').then(m=>m.deploymentProfile());
  const reports=new Map(), checks=new Map();
  if(optimize){
    hud.report('remeasure');
    const api=await import('./modelica-gltf.mjs').then(m=>m.labRuntime());
    if(signal.aborted)return;
    const t=hardwareText;
    const trial=new api.SceneTrial(t.warmup,t.duration);
    let preset;
    const reset=()=>trial.restart();
    document.addEventListener('visibilitychange',reset,{signal:lifetime.signal});
    lifetime.signal.addEventListener('abort',()=>{delete placement.measureScene;trial.free();},{once:true});
    placement.measureScene=(now,time)=>{
      if(!transport().measure) return reset();
      if(preset!==hud.quality()){preset=hud.quality();reset();}
      const result=trial.sample(now,time);
      if(!result)return;
      try{
        const values={target,fps:result.fps.toFixed(1),p95:result.p95_ms.toFixed(2),pace:result.realtime.toFixed(2)};
        const active=api.meetsTarget(result.p95_ms,result.realtime,target);
        hud.report('cadence',[{values,active}]);
      }finally{result.free();}
      delete placement.measureScene;
    };
  }
  canvas.dataset.localSimulations=String(total);
  const name=optimize ? placement.entity.name+' · '+hardwareText.localCount+' '+total : placement.entity.name;
  let loading=sessionLoading(canvas,lifetime.signal,name,total);
  if(optimize)loading.update({phase:hardwareText.optimize});
  function show(text, live = false) {
    placement.systemStatus = text;
    help.textContent = live ? text : placement.point.label + ' · ' + text;
  }
  function stop(error) {
    worker.onmessage = worker.onerror = null;
    lifetime.abort();
    worker.terminate();
    hud.panel.replaceChildren();
    if (error) {
      canvas.dataset.session = 'failed';
      show('Session stopped · ' + (error.message ?? error));
    }
  }
  const updateMatch=match && await arena.mountMatch(placement,canvas,match,worker,lifetime.signal,frameBinding,hud.mountPage('players'),surface);
  if (signal.aborted) return;
  if(placement.matchAudio?.configure)hud.teamSpeech(lifetime.signal,placement.matchAudio);
  let environment;
  function sample(...fields) {
    if (!fields.every(Number.isFinite) || environment?.every((value,i)=>value===fields[i])) return;
    environment = fields;
    worker.postMessage({environment});
  }
  const frames = presentationQueue();
  placement.presentFrame = () => {
    try {
      if (frames.present(match ? drawSample : present)) redraw();
    } catch (error) {
      stop(error);
    }
  };
  lifetime.signal.addEventListener('abort',() => {
    frames.clear();
    delete placement.presentFrame;
  },{once:true});
  function syncSpeed() {
    const next = transport().rate;
    if (!release || next === speed) return;
    const latest = frames.clear();
    if (match && latest) drawSample(latest);
    speed = next;
    worker.postMessage({speed});
  }
  function display() {
    canvas.dataset.session = paused ? 'paused' : 'live';
    bind.exposure(transport().expose ? swept : []);
    hud.pause(paused);
    show((paused ? 'Paused · ' : '') + message, true);
  }
  function toggle() {
    paused = !paused;
    release?.();
    display();
    redraw();
    syncSpeed();
  }
  document.addEventListener('visibilitychange',() => {
    if (document.hidden) release?.();
    syncSpeed();
  },{signal:lifetime.signal});

  worker.onerror = event => stop(event.message || 'Cannot open the Modelica player');
  worker.onmessage = ({data}) => {
    if (data.error) return stop(data.error);
    if (data.hardware) {
      const {stats,block}=data.hardware;
      const name=match?.[data.seat]?.name??placement.entity.name;
      const active=stats?.median_ns!=null;
      reports.set(data.seat,{name,values:stats??{},active,note:block??hardwareText.unavailable});
      canvas.dataset.deployment=JSON.stringify([...reports.values()]);
      hud.report('deployment',[...reports.values()],hardwareText.webPlan);
      return;
    }
    if ('check' in data) {
      const row=reports.get(data.seat);
      if(row && data.check){
        checks.set(data.seat,{name:row.name,values:{...row.values,...data.check}});
        hud.report('execution',[...checks.values()]);
        if(data.check.warn)hud.report('mismatch',[{}]);
      }
      return;
    }
    if (data.phase) {
      loading?.update(data);
      return show(data.phase);
    }
    const {queueFrame,queuePose}=SessionFrame({formation:+!!match,starting:+!!data.info,
      terminal:+!!data.terminal,elapsed:data.time,rate:speed??0});
    if (queueFrame) frames.offer(data);
    else {
      if (!match) frames.clear();
      present(data,queuePose);
    }
    redraw();
  };
  function drawSample(data) {
    if (match) bind.pose(data.poses);
    updateMatch?.pose(data);
    updateInstruments?.(data.instruments,data.terminal);
    placement.poseTime = data.presentationTime ?? data.time;
    canvas.dataset.presentationTime = placement.poseTime;
    placement.district?.contact?.(data.poses,worker);
    canvas.dataset.enu = data.poses.slice(0,3).join(',');
  }
  function present(data,queuePose = false) {
    try {
      if (!match) bind.pose(data.poses);
      updateMatch?.commit(data);
      surface?.setSurface(data.water,data.time);
      swept = data.swept ?? [];
      if (data.detail != null) hud.detail(data.detail,data.motors);
      if (data.info) {
        if(match?.[0]?.manual && armed)arena.matchControls(data.info);
        if (data.info.dashboard?.symbols?.length) {
          placement.chart = {
            symbols:data.info.dashboard.symbols,
            hint:data.info.dashboard.chart_hint,
            gauge:data.info.dashboard.chart_gauge,
            place:(...place) => worker.postMessage({place}),
          };
          lifetime.signal.addEventListener('abort', () => { delete placement.chart; }, {once:true});
        }
        const controls = bindControls(worker,data.info,lifetime.signal,toggle,hud);
        release = controls.release;
        updateControls = controls.update;
        updateInstruments = connectInstruments?.(data.info, lifetime.signal,controls.tapKey);
        hud.connect(release,toggle,() => {
          release();
          frames.clear();
          worker.postMessage({reset:true});
        },lifetime.signal,syncSpeed,sample);
        help.title = [data.info.help,'Drag to orbit · Scroll to zoom'].filter(Boolean).join('\n');
        canvas.dataset.solver = JSON.stringify(data.info.receipt);
      }
      const size = sceneFrameSize(data.poses.length, data.instances?.length ?? 0);
      if (data.info?.groups?.length) {
        updateInstances = bindInstances(placement.body.parent, data.info.groups, {
          surface, signal:lifetime.signal, redraw, stop,
        });
        canvas.dataset.instances = size.instanceCount;
      }
      updateInstances?.(data.instances);
      if (data.info) {
        const sets = data.info.paths ?? [];
        const paths = sets.length ? bindPaths(placement.body,sets,lifetime.signal,surface) : undefined;
        const inspect = hud.bindInspection(sets,lifetime.signal,!!surface?.waterFrame?.wake?.length);
        updatePaths = (points,boxes) => { paths?.(points); inspect?.(points,boxes); };
      }
      updatePaths?.(data.points,data.boxes);
      if (placement.chart) {
        placement.chart.values = data.instruments;
        if (data.gauges) placement.chart.message = data.gauges[placement.chart.gauge];
      }
      updateControls?.(data.levels,data.gauges,data.instruments);
      if (queuePose) frames.offer(data, updateMatch.prepare);
      else drawSample(data);
      canvas.dataset.time = data.time;
      canvas.dataset.nearbySolids = data.solids;
      canvas.dataset.links = size.linkCount;
      message = data.status || 'Modelica · ' + data.time.toFixed(1) + ' s';
      if (data.pilotPhase) {
        canvas.dataset.pilot=data.pilotPhase;
        message=data.pilotPhase+' · '+message;
      }
      loading?.close();
      loading=undefined;
      display();
      syncSpeed();
    } catch (error) {
      stop(error);
    }
  }
  canvas.dataset.session = 'loading';
  show(startup.phases[0]);
  const {law}=pilotLaunch(pilot,params.get('controller'));
  if(law!==undefined)canvas.dataset.controller=law;
  else delete canvas.dataset.controller;
  try {
    let weights=[], pilotPeriod;
    if(pilot){
      const {flightTraining:task}=await import('./gui-f16-deck.mjs');
      pilotPeriod=task.dt;
      const {required}=PolicyDemand({sameEntity:+(task.entity===entry.entity),samePilot:+(task.pilot===pilot.id),
        formation:+!!match,selected:+(law===task.controller),inRoster:+!!match?.some(seat=>seat.law===task.controller)});
      if(required){
        const {selectedControllerWeights}=await import('./policy-checkpoints.mjs');
        weights=await selectedControllerWeights(task,pilot);
      }
    }
    if(signal.aborted)return;
    const transfers = [solids, shore].filter(Boolean).map(values => values.buffer);
    worker.postMessage({entry,version:index.version,solids,shore,pilot,pilotPeriod,law,weights,match,armed,optimize:profile||optimize},transfers);
  } catch (error) {
    if(!signal.aborted)stop(error);
  }
}
