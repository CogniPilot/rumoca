// The world supplies a listener and output. Models own their emitter settings
// and publish playback state from their simulation adapters.
import {CueEnvelope, CueMix, CueTransition, ListenerProjection} from './gui-actions.mjs';

const envelope = CueEnvelope({slot: 0, ducked: 0});

async function decode(context, clip) {
  const response = await fetch(clip);
  if (!response.ok) throw Error(`Audio HTTP ${response.status} for ${clip}`);
  return context.decodeAudioData(await response.arrayBuffer());
}

export function createAudioSystem({load = decode, warn = console.warn} = {}) {
  const emitters = new Map();
  const clips = new Map();
  let context, output, priorityOutput, nextUpdate = 0;
  let speaker, nextSpeech = 0;

  function stop(voice) {
    if (!voice) return;
    voice.source.onended = null;
    voice.source.stop();
    voice.finish();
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
        .catch(error => {
          asset.failed = true;
          warn('Model audio unavailable', error);
        });
    }
    return clips.get(key);
  }

  function start(emitter, state, buffer, now, sample) {
    const {mode} = emitter.settings;
    const source = context.createBufferSource();
    const level = context.createGain();
    const pan = context.createStereoPanner();
    const filter = context.createBiquadFilter();
    source.buffer = buffer;
    source.loop = mode === 'loop';
    level.gain.value = 0;
    filter.type = 'lowpass';
    filter.frequency.value = envelope.fullBand;
    filter.Q.value = envelope.filterQ;
    const destination = emitter.settings.priority ? priorityOutput : output;
    source.connect(filter).connect(level).connect(pan).connect(destination);
    const voice = {source, level, pan, filter, nodes: [source, filter, level, pan], lastActive: now};
    const trigger = sample.trigger;
    voice.finish = () => {
      if (state.voice !== voice) return;
      for (const node of voice.nodes) node.disconnect();
      state.voice = undefined;
      if (speaker === voice) {
        speaker = undefined;
        nextSpeech = context.currentTime + envelope.speechGap;
      }
      emitter.onEnded?.(trigger);
    };
    source.onended = voice.finish;
    if (!source.loop && sample.duration>0) source.start(0, sample.offset ?? 0, sample.duration);
    else source.start(0, source.loop ? buffer.duration * state.phase : 0);
    state.voice = voice;
    emitter.onStarted?.(trigger);
    if (emitter.settings.speech) speaker = voice;
    return voice;
  }

  function updateEmitter(emitter, state, eye, now, active, wet) {
    const {settings, transform} = emitter;
    const sample = emitter.sample();
    const loop = settings.mode === 'loop';
    if (active && (settings.preload || !loop && settings.spatial)) bufferFor(settings.clip);
    let distance = 0, balance = 0;
    if (active && settings.spatial) {
      transform.updateWorldMatrix(true, false);
      const matrix = transform.matrixWorld.elements;
      ({distance, balance} = ListenerProjection({
        dx: matrix[12] - eye[12], dy: matrix[13] - eye[13], dz: matrix[14] - eye[14],
        rightX: eye[0], rightY: eye[1], rightZ: eye[2],
      }));
    }
    const edge = CueTransition({
      trigger: sample.trigger ?? 0, previous: state.trigger ?? 0, observed: Number(state.trigger !== undefined),
      rising: Number(settings.mode === 'rising'), gateOpen: Number(!!sample.gateOpen), wasClosed: Number(state.gateOpen === false),
    });
    if (edge.opened) state.openedAt = now;
    state.gateOpen = sample.gateOpen;
    const mix = CueMix({
      distance, balance, referenceDistance: settings.referenceDistance ?? 10, maxDistance: settings.maxDistance ?? 120,
      propagate: Number(!!settings.propagate), cabinRadius: settings.cabinRadius ?? 0, cabinGain: settings.cabinGain ?? 1,
      cabinCutoff: settings.cabinCutoff ?? 0, opening: sample.opening || 0, attack: settings.attack ?? 0,
      elapsed: state.openedAt === undefined ? -1 : now - state.openedAt, level: sample.volume ?? 0,
      rate: sample.speed ?? 1, bandpass: sample.frequency ?? 0, submerged: wet,
    });
    const audible = active && mix.audible;
    if (!loop && Number.isFinite(sample.trigger) && sample.trigger !== state.trigger) {
      state.pending = Boolean(edge.fire);
      state.trigger = sample.trigger;
      state.startAt = now + (settings.delay ?? 0);
    }
    if (!audible) {
      if (state.pending) emitter.onEnded?.(state.trigger);
      state.pending = false;
      if ((sample.duration > 0 || settings.speech) && state.voice) {
        stop(state.voice);
        state.voice=undefined;
      }
    }
    if (state.pending && state.voice && (settings.mode==='rising' || settings.speech)) {
      stop(state.voice);
      state.voice=undefined;
    }
    if (audible && (loop || (state.pending && now >= state.startAt)) && !state.voice) {
      const {buffer, failed} = sample.samples
        ? {buffer: context.createBuffer(1, sample.samples.length, 24000)}
        : bufferFor(settings.clip);
      if (sample.samples) buffer.copyToChannel(sample.samples, 0);
      if (failed && state.pending) {
        state.pending = false;
        emitter.onEnded?.(state.trigger);
      }
      if (buffer && (!settings.speech || (!speaker && now >= nextSpeech))) {
        start(emitter, state, buffer, now, sample);
        state.pending = false;
      }
    }
    const voice = state.voice;
    if (!voice) return;
    if (!audible) {
      voice.level.gain.setTargetAtTime(0, now, envelope.releaseTime);
      if (now - voice.lastActive > envelope.retireAfter) {
        stop(voice);
        state.voice = undefined;
      }
      return;
    }
    voice.lastActive = now;
    voice.source.playbackRate.setTargetAtTime(mix.speed, now, envelope.rateTime);
    voice.filter.type = sample.frequency === undefined ? 'lowpass' : 'bandpass';
    voice.filter.frequency.setTargetAtTime(mix.frequency, now, envelope.filterTime);
    voice.level.gain.setTargetAtTime(mix.gain, now, loop ? envelope.loopTime : envelope.eventTime);
    voice.pan.pan.setTargetAtTime(mix.pan, now, envelope.panTime);
  }

  return {
    attach(component, signal) {
      if (signal?.aborted) return () => {};
      for (const emitter of component.emitters) {
        if (emitters.has(emitter)) throw Error('Audio emitter is already attached');
      }
      for (const emitter of component.emitters) {
        emitters.set(emitter, {phase: CueEnvelope({slot: emitters.size, ducked: 0}).phase});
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
      if (!context || context.state !== 'running') {
        // Preserve transitions across browser audio unlock without queuing sounds while hidden.
        for (const [emitter, state] of emitters) {
          if (emitter.settings.attack>0) state.gateOpen=emitter.sample().gateOpen;
          if (emitter.settings.mode !== 'rising') continue;
          state.trigger = emitter.sample().trigger;
          state.pending = false;
        }
        return;
      }
      if (context.currentTime < nextUpdate || !emitters.size) return;
      const now = context.currentTime;
      nextUpdate = now + envelope.updatePeriod;
      listener.updateWorldMatrix(true, false);
      for (const [emitter, state] of emitters) {
        updateEmitter(emitter, state, listener.matrixWorld.elements, now, active, wet);
      }
    },
    dispose() {
      for (const emitter of emitters.keys()) detach(emitter);
      clips.clear();
    },
  };
}
