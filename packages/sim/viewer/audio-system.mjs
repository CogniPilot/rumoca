// The world supplies a listener and output. Models own their emitter settings
// and publish playback state from their simulation adapters.
const clamp = (value, low, high) => Math.min(high, Math.max(low, value));

async function decode(context, clip) {
  const response = await fetch(clip);
  if (!response.ok) throw Error(`Audio HTTP ${response.status} for ${clip}`);
  return context.decodeAudioData(await response.arrayBuffer());
}

export function createAudioSystem({load = decode, warn = console.warn} = {}) {
  const emitters = new Map();
  const clips = new Map();
  let context, output, priorityOutput, nextUpdate = 0;

  function stop(voice) {
    if (!voice) return;
    voice.source.onended = null;
    voice.source.stop();
    for (const node of voice.nodes) node.disconnect();
  }

  function detach(emitter) {
    stop(emitters.get(emitter)?.voice);
    emitters.delete(emitter);
  }

  function bufferFor(clip) {
    const key = String(clip);
    if (!clips.has(key)) {
      const asset = {};
      clips.set(key, asset);
      void load(context, clip).then(buffer => { asset.buffer = buffer; })
        .catch(error => warn('Model audio unavailable', error));
    }
    return clips.get(key).buffer;
  }

  function start(emitter, state, buffer, now) {
    const {mode} = emitter.settings;
    const source = context.createBufferSource();
    const level = context.createGain();
    const pan = context.createStereoPanner();
    const filter = context.createBiquadFilter();
    source.buffer = buffer;
    source.loop = mode === 'loop';
    level.gain.value = 0;
    filter.type = 'bandpass';
    filter.Q.value = .65;
    const destination = emitter.settings.priority ? priorityOutput : output;
    source.connect(filter).connect(level).connect(pan).connect(destination);
    const voice = {source, level, pan, filter, nodes: [source, filter, level, pan], lastActive: now};
    source.onended = () => {
      for (const node of voice.nodes) node.disconnect();
      if (state.voice === voice) state.voice = undefined;
    };
    source.start(0, source.loop ? buffer.duration * (state.phase % 1) : 0);
    state.voice = voice;
    return voice;
  }

  function updateEmitter(emitter, state, eye, now, active, wet) {
    const {settings, transform} = emitter;
    const sample = emitter.sample();
    if (settings.mode === 'once' && sample.trigger !== state.trigger) {
      state.trigger = sample.trigger;
      state.pending = active && sample.trigger !== undefined;
    }
    if (!active) state.pending = false;
    let distance = 0, pan = 0;
    if (active && settings.spatial) {
      transform.updateWorldMatrix(true, false);
      const matrix = transform.matrixWorld.elements;
      const dx = matrix[12] - eye[12], dy = matrix[13] - eye[13], dz = matrix[14] - eye[14];
      distance = Math.hypot(dx, dy, dz);
      pan = (dx * eye[0] + dy * eye[1] + dz * eye[2]) / Math.max(2, distance);
    }
    const volume = clamp(sample.volume ?? 0, 0, 1);
    const audible = active && volume > 0 && (!settings.spatial || distance <= settings.maxDistance);
    const loop = settings.mode === 'loop';
    if (audible && (loop || state.pending) && !state.voice) {
      const buffer = bufferFor(settings.clip);
      if (buffer) {
        start(emitter, state, buffer, now);
        state.pending = false;
      }
    }
    const voice = state.voice;
    if (!voice) return;
    if (!audible) {
      voice.level.gain.setTargetAtTime(0, now, .065);
      if (now - voice.lastActive > .5) {
        stop(voice);
        state.voice = undefined;
      }
      return;
    }
    voice.lastActive = now;
    const falloff = settings.spatial ? 1 + (distance / settings.referenceDistance) ** 2 : 1;
    voice.source.playbackRate.setTargetAtTime(clamp(sample.speed ?? 1, .05, 4), now, .045);
    voice.filter.type = sample.frequency === undefined ? 'lowpass' : 'bandpass';
    voice.filter.frequency.setTargetAtTime((sample.frequency ?? 18000) * (1 - .68 * wet), now, .08);
    voice.level.gain.setTargetAtTime(volume * (1 - .75 * wet) / falloff, now, .04);
    voice.pan.pan.setTargetAtTime(clamp(pan, -1, 1), now, .07);
  }

  return {
    attach(component, signal) {
      if (signal?.aborted) return () => {};
      for (const emitter of component.emitters) {
        if (emitters.has(emitter)) throw Error('Audio emitter is already attached');
      }
      for (const emitter of component.emitters) {
        emitters.set(emitter, {phase: .17 * emitters.size});
      }
      const remove = () => {
        for (const emitter of component.emitters) detach(emitter);
        signal?.removeEventListener('abort', remove);
      };
      signal?.addEventListener('abort', remove, {once: true});
      return remove;
    },
    setOutput(audioContext, bus, priorityBus = bus) {
      if (context && context !== audioContext) throw Error('Audio context already set');
      context = audioContext;
      output = bus;
      priorityOutput = priorityBus;
    },
    get priorityPlaying() {
      for (const [emitter, state] of emitters) {
        if (emitter.settings.priority && state.voice) return true;
      }
      return false;
    },
    update(listener, {active = true, wet = 0} = {}) {
      if (!context || context.state !== 'running' || context.currentTime < nextUpdate || !emitters.size) return;
      const now = context.currentTime;
      nextUpdate = now + .032;
      listener.updateWorldMatrix(true, false);
      for (const [emitter, state] of emitters) {
        updateEmitter(emitter, state, listener.matrixWorld.elements, now, active, clamp(wet, 0, 1));
      }
    },
    dispose() {
      for (const emitter of emitters.keys()) detach(emitter);
      clips.clear();
    },
  };
}
