import {harborHud} from './harbor-hud.mjs';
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

// The shell owns navigation and instrument placement. Scenarios supply the
// available panel elements, clock and profiling channels.
export function mountWorldHud(signal, role, {hidden = []} = {}) {
  for (const id of hidden) {
    const element = byId(id);
    element.hidden = true;
    element.dataset.worldHidden = '';
  }
  return harborHud(signal, role);
}

export function mountWorldTimeline(options) {
  const panel = createPerformancePanel();
  (options.anchor ?? byId('stallWarning')).after(panel);
  options.signal.addEventListener('abort', () => panel.remove(), {once:true});
  return performanceHud(panel, {
    buttons:[byId('performanceSettings'), byId('performanceInstrument')].filter(Boolean),
    targetMs:1000/60, network:() => ({}), ...options,
  });
}

export function frameMeter(output = byId('runStats')) {
  let start, previous, frames = 0, simulated = 0;
  return (now, time, rendered = true) => {
    if (start === undefined) start = now;
    if (Number.isFinite(time)) {
      if (previous !== undefined) simulated += Math.max(0, time - previous);
      previous = time;
    }
    if (rendered) frames++;
    const seconds = (now - start) / 1000;
    if (seconds < 1) return;
    const fps = frames / seconds;
    if (output) output.textContent = fps.toFixed(0) + ' FPS · ' + (simulated / seconds).toFixed(2) + '× real time';
    frames = simulated = 0;
    start = now;
    return fps;
  };
}

export function localTimeline(hud, name, gl) {
  let previous, probe;
  const timeline = mountWorldTimeline({
    signal:hud.signal, anchor:hud.anchor, mode:'Local ' + name, primaryFmu:name,
    state:() => ({running:!hud.paused}),
    onToggle(open) {
      previous = undefined;
      hud.timeline?.(open);
      if (open) hud.openPanel(null);
    },
  });
  if (new URL(location.href).searchParams.get('profile') === '1') byId('performanceInstrument').click();
  return () => {
    if (!timeline.active) return;
    const startMs = performance.now();
    if (!probe) {
      probe = renderProbe(gl, () => {}, hud.signal, sample => timeline.render(sample));
      timeline.setGpuSupported(probe.gpuSupported);
    }
    probe.begin(startMs);
    return {
      mark:probe.mark,
      end(time, inlinePhysicsMs = 0) {
        const end = performance.now();
        probe.end(end, time, {inlinePhysicsMs});
        // The interval ending now belongs to the preceding submitted draw.
        if (previous) timeline.frame({...previous, endMs:startMs, gapMs:startMs-previous.startMs});
        previous = {startMs,time,previousDrawMs:end-startMs};
        timeline.tick(end);
      },
      startMs,
    };
  };
}
