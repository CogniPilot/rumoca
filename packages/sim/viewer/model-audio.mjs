import {createAudioSystem} from './audio-system.mjs';

function playback(curve, reading) {
  if (!Number.isFinite(reading)) return {volume: 0};
  const value = Math.abs(reading);
  const upper = curve.findIndex(([input]) => input >= value);
  const [limit, rate, level] = curve[upper < 0 ? curve.length - 1 : upper];
  if (upper <= 0) return {speed: rate, volume: level};
  const [lower, baseRate, baseLevel] = curve[upper - 1];
  const weight = (value - lower) / (limit - lower);
  return {speed: baseRate + weight * (rate - baseRate), volume: baseLevel + weight * (level - baseLevel)};
}

export function telemetryAudio(definitions, clipUrl, transform, read) {
  return {
    emitters: definitions.map(({clip, referenceDistance, maxDistance, output, curve, mode = 'loop'}) => ({
      transform,
      settings: {clip: clipUrl(clip), spatial: true, mode, referenceDistance, maxDistance},
      sample() {
        const value = read(output);
        const sample = playback(curve, value);
        if (mode === 'once' && Number.isFinite(value) && value > 0) sample.trigger = value;
        return sample;
      },
    })),
  };
}

export function mountAudioEffects(signal, radio) {
  const audio = createAudioSystem();
  let context, bus, effects, ducked = false, muted = radio?.muted ?? false;
  function applyVolume() {
    if (bus) bus.gain.setTargetAtTime(muted || document.hidden ? 0 : .7, context.currentTime, .02);
  }
  function setMuted(value) {
    muted = value;
    applyVolume();
    if (navigator.userActivation?.hasBeenActive) activate();
  }
  function activate() {
    if (muted || signal.aborted || document.hidden) return;
    if (!context) {
      const Audio = globalThis.AudioContext ?? globalThis.webkitAudioContext;
      if (!Audio) return;
      context = new Audio();
      bus = context.createGain();
      bus.gain.value = .7;
      bus.connect(context.destination);
      effects = context.createGain();
      effects.connect(bus);
      audio.setOutput(context, effects, bus);
    }
    if (context.state !== 'running') void context.resume().catch(() => {});
  }
  radio?.connectEffects(setMuted, signal);
  document.addEventListener('visibilitychange', applyVolume, {signal});
  for (const name of ['pointerdown', 'keydown', 'click']) {
    addEventListener(name, event => { if (event.isTrusted) activate(); }, {signal});
  }
  signal.addEventListener('abort', () => {
    audio.dispose();
    if (ducked) radio?.setPriorityAudio(false);
    if (context?.state !== 'closed') void context?.close().catch(() => {});
  }, {once: true});
  return {
    attach: component => audio.attach(component, signal),
    setMuted,
    update(camera, running) {
      const active = running && !muted && !document.hidden;
      audio.update(camera, {active});
      const priority = active && audio.priorityPlaying;
      if (priority === ducked) return;
      ducked = priority;
      effects.gain.setTargetAtTime(ducked ? .20 : 1, context.currentTime, ducked ? .035 : .22);
      radio?.setPriorityAudio(ducked);
    },
  };
}
