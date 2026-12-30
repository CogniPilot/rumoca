import {sessionBuild} from './renderer-choice.mjs';
import widgets, {timeline} from './gui-actions.mjs';
import {createPerformancePanel, performanceHud} from './performance-hud.mjs';
import {renderProbe} from './responsiveness.mjs';

const byId = id => document.getElementById(id);

export function reportStartup(status, progress) {
  const bar = byId('startupProgress');
  if (!bar || progress < bar.value) return;
  const message = byId('startupStatus'), percent = byId('startupPercent');
  if (message) message.textContent = status;
  bar.value = progress;
  if (percent) percent.textContent = Math.floor(bar.position * 100) + '%';
}

export function mountWorldTimeline(options) {
  const panel = createPerformancePanel();
  (options.anchor ?? byId('stallWarning')).after(panel);
  options.signal.addEventListener('abort', () => panel.remove(), {once:true});
  return performanceHud(panel, {
    buttons:[byId('performanceSettings'), byId('performanceInstrument')].filter(Boolean),
    network:() => ({}), ...options,
  });
}

export function frameMeter(output = byId('runStats'), signal, runtime, {fpsOnly=false}={}) {
  if (output && !fpsOnly) output.title = timeline.stateHint;
  let counter;
  function connect({FrameMeter}){
    if(signal?.aborted)return;
    counter=new FrameMeter();
    signal?.addEventListener('abort',()=>{counter.free();counter=undefined;},{once:true});
  }
  if(runtime)connect(runtime);
  else import('./modelica-gltf.mjs').then(m=>m.labRuntime()).then(connect);
  return (now, time, rendered = true) => {
    const result=counter?.sample(now,time,rendered);
    if (!result) return;
    const [fps,updates,rate]=result;
    if (output) {
      const label = fps.toFixed(0) + ' ' + timeline.fps;
      output.textContent = fpsOnly ? label : label + ' · ' +
        updates.toFixed(0) + ' ' + timeline.newStates + ' · ' + rate.toFixed(2) + timeline.pace;
    }
    return fps;
  };
}

export function localTimeline(hud, name, gl) {
  let previous, probe;
  const params=new URL(location.href).searchParams;
  const {budgetMs}=sessionBuild(params);
  const timeline = mountWorldTimeline({
    targetMs:budgetMs || undefined,
    signal:hud.signal, anchor:hud.anchor, mode:'Local ' + name, primaryFmu:name,
    state:() => ({running:!hud.paused}),
    onToggle(open) {
      previous = undefined;
      hud.timeline?.(open);
      if (open && widgets.timeline.dismissDrawer) hud.openPanel(null);
    },
  });
  const profile = params.get('profile');
  if (profile === '1') byId('performanceInstrument').click();
  function sample(detail) {
    if (timeline.active) timeline.render(detail);
    if (profile === 'samples') dispatchEvent(new CustomEvent('rumoca-render', {detail}));
  }
  return () => {
    if (!timeline.active && profile !== 'samples') return;
    const startMs = performance.now();
    if (!probe) {
      probe = renderProbe(gl, () => {}, hud.signal, sample);
      timeline.setGpuSupported(probe.gpuSupported);
    }
    probe.begin(startMs);
    return {
      mark:probe.mark,
      end(time, inlinePhysicsMs = 0) {
        const end = performance.now();
        probe.end(end, time, {inlinePhysicsMs});
        if (!timeline.active) return;
        // The interval ending now belongs to the preceding submitted draw.
        if (previous) timeline.frame({...previous, endMs:startMs, gapMs:startMs-previous.startMs});
        previous = {startMs,time,previousDrawMs:end-startMs};
        timeline.tick(end);
      },
      startMs,
    };
  };
}
