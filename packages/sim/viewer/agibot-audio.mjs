const limbs = ['left', 'right'].flatMap(side => [
  ['hip_roll', 'hip_yaw', 'knee', 'ankle_pitch', 'ankle_roll'],
  ['shoulder_pitch', 'shoulder_roll', 'shoulder_yaw', 'elbow'],
].map(chain => chain.map(joint => `${side}_${joint}_Link`)));

// Relative orientations remove whole-body motion from the speed estimate.
export function agibotServoMotion(THREE, bodies) {
  const byName = new Map(bodies.map(body => [body.name, body]));
  const current = new THREE.Quaternion();
  const channels = limbs.map(chain => {
    const links = chain.map(name => byName.get(name));
    return {body: links.at(-2), links, previous: links.slice(1).map(() => new THREE.Quaternion()), speed: 0};
  }).filter(({links}) => links.every(Boolean));
  let previousTime, updatedAt = -Infinity;
  return {
    sample(time, reset) {
      const dt = reset ? 0 : time - previousTime;
      if (!Number.isFinite(time) || time === previousTime && !reset) return;
      for (const channel of channels) {
        let speed = 0;
        const {links, previous} = channel;
        for (let i = 0; i < previous.length; i++) {
          current.copy(links[i].quaternion).invert().multiply(links[i + 1].quaternion);
          if (dt > 0 && dt < .15) speed = Math.max(speed, previous[i].angleTo(current) / dt);
          previous[i].copy(current);
        }
        channel.speed = speed;
      }
      previousTime = time;
      updatedAt = performance.now();
    },
    channels() { return performance.now() - updatedAt < 350 ? channels : []; },
  };
}

export function agibotServoMixer(context, output, recording) {
  const voices = new Map();
  let next = 0;
  function createVoice() {
    const source = context.createBufferSource(), filter = context.createBiquadFilter();
    const level = context.createGain(), pan = context.createStereoPanner();
    source.buffer = recording;
    source.loop = true;
    filter.type = 'bandpass';
    filter.Q.value = .65;
    level.gain.value = 0;
    source.connect(filter).connect(level).connect(pan).connect(output);
    source.start(0, recording.duration * (.17 * voices.size));
    return {source, filter, level, pan, lastActive: context.currentTime};
  }
  function release({source, filter, level, pan}) {
    source.stop();
    for (const node of [source, filter, level, pan]) node.disconnect();
  }
  return {
    update(channels, camera, wet) {
      const now = context.currentTime;
      if (now < next) return;
      next = now + .032;
      const eye = camera.position, right = camera.matrixWorld.elements;
      for (const {body, speed} of channels) {
        if (speed < .22) continue;
        const world = body.matrixWorld.elements;
        const dx = world[12] - eye.x, dy = world[13] - eye.y, dz = world[14] - eye.z;
        const distance = Math.hypot(dx, dy, dz);
        if (distance > 22) continue;
        let voice = voices.get(body);
        if (!voice) { voice = createVoice(); voices.set(body, voice); }
        voice.lastActive = now;
        const motion = Math.min(1, (speed - .22) / 5);
        voice.source.playbackRate.setTargetAtTime(.82 + 1.2 * motion, now, .045);
        voice.filter.frequency.setTargetAtTime((1450 + 950 * motion) * (1 - .68 * wet), now, .08);
        voice.level.gain.setTargetAtTime(.25 * motion ** .65 * (1 - .75 * wet) / (1 + (distance / 3) ** 2), now, .04);
        voice.pan.pan.setTargetAtTime((dx * right[0] + dy * right[1] + dz * right[2]) / Math.max(2, distance), now, .07);
      }
      for (const [body, voice] of voices) {
        if (voice.lastActive === now) continue;
        voice.level.gain.setTargetAtTime(0, now, .065);
        if (now - voice.lastActive > .5) { release(voice); voices.delete(body); }
      }
    },
    dispose() {
      for (const voice of voices.values()) release(voice);
      voices.clear();
    },
  };
}
