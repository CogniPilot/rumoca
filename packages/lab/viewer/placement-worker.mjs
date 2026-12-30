// The worker owns the playback clock. The viewport consumes completed poses.
import {openSession} from './session-player.mjs';
import {startup,readyStep,PlayerSample,PilotSample} from './gui-launcher.mjs';
import {beginWorkerJob} from './worker-profile.mjs';
let player, checking, nextDetail = 0, controller, remainder = 0, mounts = 0;

async function start({entry,version,solids,shore,pilot,pilotPeriod,law,weights=[],carried=0,compiled,optimize}) {
  const report=(steps,phase=startup.phases[steps])=>postMessage({phase,steps});
  const createPlayer=await openSession(entry,version,compiled,report,optimize,hardware=>postMessage({hardware}));
  player = createPlayer();
  checking=optimize && player.checking?.();
  report(readyStep-1);
  mounts=carried;
  if(mounts)player.observe_carried(mounts);
  if (solids) player.mount_scenery(solids);
  if (shore) player.mount_water(shore);
  if (pilot) {
    player.fly_circuit(entry.world,pilot.runway);
    controller={period:pilotPeriod,law,weights:new Float64Array(weights)};
    if(law)player.controller(law,controller.weights);
  }
  sendFrame(0,{groups:player.render_groups(),paths:player.path_sets?.(),dashboard:player.dashboard(),audio:player.audio?.(),instruments:player.instrument_names(),keys:player.keys(),shortcuts:player.shortcuts(),help:player.help(),receipt:player.receipt()});
}

function sendFrame(dt,info,packet,suppliedMs = -1) {
  const start = performance.now();
  const {budgetMs,refresh,nextDetailMs}=PlayerSample({
    stepSize:dt,rate:speed,suppliedMs,nowMs:start,dueMs:nextDetail,
  });
  const job = beginWorkerJob('Modelica step',budgetMs,{wallClock:true});
  const poses = player.frame(dt);
  const solveMs = performance.now() - start;
  if(checking && dt>0){
    const result=player.check_result();
    if(result!=null){
      checking=false;
      postMessage({check:JSON.parse(result)});
    }
  }
  job?.phase('Modelica step','solve');
  const swept = player.swept_links();
  const detail = refresh ? player.instrument_detail() : undefined;
  const motors = refresh ? player.motor_detail() : undefined;
  if (detail != null) nextDetail = nextDetailMs;
  const instruments = player.instruments();
  const carried=mounts?player.carried():undefined;
  const levels = detail != null ? player.display_values() : undefined;
  const gauges = detail != null ? player.gauge_text() : undefined;
  const water = player.water_surface();
  const instances = player.instances();
  const points = player.path_points?.() ?? new Float32Array();
  const solids = player.active_solids();
  const boxes = solids ? player.active_boxes?.() : undefined;
  const frame={poses,info,instances,points,instruments,carried,water,levels,gauges,terminal:player.awaiting_respawn?.(),solveMs,budgetMs,solids,boxes,
    time:player.time(),presentationTime:player.presentation_time?.(),status:player.status(),pilotPhase:player.phase(),swept,detail,motors};
  if(packet)packet.push(frame);
  else postMessage(frame,[poses.buffer,instruments.buffer,water.buffer,instances.buffer,points.buffer,...(boxes ? [boxes.buffer] : [])]);
  job?.phase('Frame transfer','io');
  job?.finish();
  player.observe(dt,(performance.now() - start) / 1000);
}

function fail(error) {
  postMessage({error:error?.message ?? String(error)});
  close();
}

let timer, speed = 0, queued = false;
const ready = new MessageChannel();
ready.port1.onmessage = () => { queued = false; run(); };

function run() {
  if (!speed) return;
  try {
    const elapsed = player.tick(performance.now(), speed);
    const batch=PilotSample({elapsed,carry:remainder,period:controller?.period??0});
    remainder=batch.remainder;
    for(let i=0;i<batch.count;i++)sendFrame(batch.stepSize);
    const delay = player.wait_ms(performance.now());
    if (delay > 0) timer = setTimeout(run, Math.ceil(delay));
    else { queued = true; ready.port2.postMessage(null); }
  } catch (error) {
    fail(error);
  }
}

self.onmessage = async ({data}) => {
  try {
    if(data.calibrate) {
      const {labRuntime}=await import('./modelica-gltf.mjs');
      return postMessage({samples:(await labRuntime()).measureProcessor()});
    }
    if (data.entry) await start(data);
    else if (data.step) {
      if(data.loss)player.set_damage(data.loss);
      if(data.follow) player.follow(new Float64Array(data.follow));
      if(data.count>1){
        const packet=[];
        for(let i=0;i<data.count;i++)sendFrame(data.step,undefined,packet,data.budgetMs);
        postMessage({packet});
      }else sendFrame(data.step,undefined,undefined,data.budgetMs);
    }
    else if (data.environment) player.set_environment(...data.environment);
    else if (data.place) player.place_point(...data.place);
    else if (data.terrain) {
      player.terrain_sample(data.terrain);
      if(data.boxes)player.stream_scenery(data.boxes);
    }
    else if (data.axes) player.axes(data.axes);
    else if (data.code) player.key(data.code,data.down);
    else if (data.levelId) player.set_level(data.levelId,data.value);
    else if (data.switchId) player.set_switch(data.switchId, data.on);
    else if (data.blur) player.blur();
    else if (data.reset) {
      player.tick(performance.now(),0);
      remainder=0;
      player.blur();
      player.key('Home',true);
      player.key('Home',false);
      sendFrame(0);
      if(data.rejoin && controller?.law)player.controller(controller.law,controller.weights);
      player.tick(performance.now(),speed);
    } else if (data.speed != null && speed !== data.speed) {
      speed = data.speed;
      clearTimeout(timer);
      player.tick(performance.now(),speed);
      if (speed && !queued) run();
    }
  } catch (error) {
    fail(error);
  }
};
