import {createAudioSystem} from './audio-system.mjs';
import {cell} from './earth-grid.mjs';
import {CueCurve, CueEnvelope, CueGate, LandscapeCell, LandscapeMix} from './gui-actions.mjs';

function playback(curve, magnitude) {
  const index = curve.findIndex(([input]) => input >= magnitude);
  const end = index < 0 ? curve.at(-1) : curve[index];
  const [lower, lowerRate, lowerGain] = index > 0 ? curve[index - 1] : end;
  const [upper, upperRate, upperGain] = end;
  return CueCurve({magnitude, lower, lowerRate, lowerGain, upper, upperRate, upperGain});
}

function soundAddress(clip, resolve) {
  if (!clip.startsWith('modelica://')) return resolve(clip);
  const root = 'modelica://RumPakStd/Resources/Audio/Effects/';
  const file = clip.slice(root.length);
  if (!clip.startsWith(root) || file.split('/').some(part => !/^[a-zA-Z0-9_-][a-zA-Z0-9_.-]*$/.test(part))) {
    throw new Error('Unrecognized shared audio resource ' + clip);
  }
  return new URL('../library/audio/Effects/' + file, import.meta.url);
}

export function telemetryAudio(definitions, clipUrl, transform, read, voiceEnabled = () => true) {
  return {
    emitters: definitions.map(({clip, propagate, referenceDistance, maxDistance, output, curve, gate, muteAfter, bandpass, cabinRadius, cabinOpen, cabinCutoff, cabinGain, attack, voice = false, once, mode = once ? 'once' : 'loop'}) => ({
      transform,
      settings: {clip: soundAddress(clip, clipUrl), spatial: !voice, priority: voice, speech: voice, mode, propagate, referenceDistance, maxDistance, cabinRadius, cabinCutoff, cabinGain, attack},
      sample() {
        const value = read(output);
        if (!Number.isFinite(value)) return {volume: 0};
        const mute = muteAfter ? read(muteAfter) : undefined;
        const cue = CueGate({
          reading: value, gate: gate ? read(gate) ?? 0 : 1, muteAfter: Number.isFinite(mute) ? mute : -1,
          enabled: Number(!voice || voiceEnabled()), once: Number(mode === 'once'), rising: Number(mode === 'rising'),
        });
        const sample = cue.audible ? playback(curve, cue.magnitude) : {volume: 0};
        if (attack > 0) sample.gateOpen = Boolean(cue.gateOpen);
        if (cabinOpen) sample.opening = read(cabinOpen);
        if (bandpass > 0) sample.frequency = bandpass;
        if (mode !== 'loop') sample.trigger = cue.trigger;
        return sample;
      },
    })),
  };
}

function checkLandscape({ground, urban, width, side}) {
  if (!Number.isInteger(side) || side < 2 || !(width > 0) ||
      ground?.length !== side * side || urban?.length !== ground.length) {
    throw Error('Invalid landscape audio grid');
  }
}

// The map and sun use the same axes as the Earth renderer. Both hosts
// gather the four surrounding observations for the shared Modelica mix.
export function landscapeAudio(map) {
  checkLandscape(map);
  let mix;
  const emitters = ['outdoor', 'city', 'wind', 'crickets', 'gale'].filter(id => map[id]).map(id => ({
    settings: {clip: soundAddress(map[id], file => file), spatial: false, mode: 'loop'},
    sample: () => ({volume: mix?.[id] ?? 0}),
  }));
  return {
    emitters,
    update({x,y,z}, sunUp, weather, {ground,urban,width,side} = map) {
      const {first:a,second:b,third:c,fourth:d,u,v} = LandscapeCell({x,z,width,side});
      mix = LandscapeMix({
        altitude:y, u, v, sunUp,
        windEast:map.gale ? weather?.east ?? 0 : 0, windNorth:map.gale ? weather?.north ?? 0 : 0,
        ground1:ground[a], ground2:ground[b], ground3:ground[c], ground4:ground[d],
        urban1:urban[a], urban2:urban[b], urban3:urban[c], urban4:urban[d],
      });
    },
  };
}

// Keep the same loops and phase when crossing between pages. While the next
// observation loads, LandscapeCell clamps to the last available edge.
export function mountLandscape(effects, {world,district}, signal) {
  if (!district?.ambience) {
    if (!world.ambience) return;
    const sound = landscapeAudio(world.ambience);
    effects.attach(sound);
    return sound;
  }
  const {frame,origin:{blockSpan},ambience} = district;
  const pages = new Map();
  let sound, current, pending = false, retryAfter = 0;
  async function load(tile) {
    pending = true;
    try {
      const map = await ambience(tile,signal);
      if (signal.aborted) return;
      checkLandscape(map);
      if (!sound) {
        sound = landscapeAudio(map);
        effects.attach(sound);
      }
      pages.set(tile.id,{tile,map});
      if (pages.size > 4) pages.delete(pages.keys().next().value);
    } catch (error) {
      if (!signal.aborted) {
        retryAfter = performance.now() + 5000;
        console.warn('Landscape audio unavailable',tile.id,error);
      }
    } finally {
      pending = false;
    }
  }
  return {
    update(position,sunUp,weather) {
      if (signal.aborted) return;
      const {x,z} = frame.scene(position.x,position.z);
      const tile = cell(x,z,blockSpan);
      const page = pages.get(tile.id);
      if (page) current = page;
      else if (!pending && performance.now() >= retryAfter) void load(tile);
      if (!current) return;
      const {tile:{minX,minZ},map} = current;
      sound.update({x:x-minX-blockSpan/2, y:position.y+frame.base, z:z-minZ-blockSpan/2},sunUp,weather,map);
    },
  };
}

export function mountAudioEffects(signal, radio) {
  const audio = createAudioSystem();
  const {masterTime} = CueEnvelope({slot: 0, ducked: 0});
  let context, bus, effects, ducked = false, muted = radio?.muted ?? false;
  let volume = .7, running = true, away = document.hidden;
  const gain = () => !running || muted || away ? 0 : volume;
  function applyVolume() {
    if (bus) bus.gain.setTargetAtTime(gain(), context.currentTime, masterTime);
  }
  function setMuted(value) {
    muted = value;
    applyVolume();
    if (navigator.userActivation?.hasBeenActive) activate();
  }
  function activate() {
    if (muted || signal.aborted || away) return;
    if (!context) {
      const Audio = globalThis.AudioContext ?? globalThis.webkitAudioContext;
      if (!Audio) return;
      try { context = new Audio(); }
      catch (e) { console.warn('Audio output unavailable',e); return; }
      bus = context.createGain();
      bus.gain.value = gain();
      bus.connect(context.destination);
      effects = context.createGain();
      effects.connect(bus);
      audio.setOutput(context, effects, bus);
    }
    if (context.state !== 'running') void context.resume().catch(() => {});
  }
  radio?.connectEffects?.(setMuted, signal);
  function hide() {
    away = true;
    if (bus) bus.gain.setValueAtTime(0,context.currentTime);
    if (context?.state === 'running') void context.suspend().catch(() => {});
  }
  function visibility() {
    if (document.hidden) return hide();
    away = false;
    applyVolume();
    if (context && running) activate();
  }
  document.addEventListener('visibilitychange', visibility, {signal});
  addEventListener('pagehide', hide, {signal});
  addEventListener('pageshow', visibility, {signal});
  for (const name of ['pointerdown', 'keydown', 'click']) {
    addEventListener(name, event => { if (event.isTrusted) activate(); }, {capture:true,signal});
  }
  signal.addEventListener('abort', () => {
    audio.dispose();
    if (ducked) radio?.setPriorityAudio(false);
    if (context?.state !== 'closed') void context?.close().catch(() => {});
  }, {once: true});
  return {
    attach: component => audio.attach(component, signal),
    setMuted,
    setVolume(value) {
      if (volume === value) return;
      volume = value;
      applyVolume();
    },
    update(camera, next = true) {
      if (running !== next) {
        running = next;
        applyVolume();
      }
      const active = running && !muted && !away;
      audio.update(camera, {active});
      const priority = active && audio.priorityPlaying;
      if (priority === ducked) return;
      ducked = priority;
      const {duckGain, duckTime} = CueEnvelope({slot: 0, ducked: Number(ducked)});
      effects.gain.setTargetAtTime(duckGain, context.currentTime, duckTime);
      radio?.setPriorityAudio(ducked);
    },
  };
}
