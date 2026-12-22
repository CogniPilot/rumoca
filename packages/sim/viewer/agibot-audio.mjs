const limbs = ['left', 'right'].flatMap(side => [
  ['hip_roll', 'hip_yaw', 'knee', 'ankle_pitch', 'ankle_roll'],
  ['shoulder_pitch', 'shoulder_roll', 'shoulder_yaw', 'elbow'],
].map(chain => chain.map(joint => `${side}_${joint}_Link`)));

// Relative orientations remove whole-body motion from the speed estimate.
export function agibotServoMotion(THREE, bodies, audio) {
  const byName = new Map(bodies.map(body => [body.name, body]));
  const current = new THREE.Quaternion();
  const channels = limbs.map(chain => {
    const links = chain.map(name => byName.get(name));
    return {body: links.at(-2), links, previous: links.slice(1).map(() => new THREE.Quaternion()), speed: 0};
  }).filter(({links}) => links.every(Boolean));
  let previousTime, updatedAt = -Infinity;
  const definition = audio.find(sound => sound.id === 'servo');
  const clip = definition && new URL(definition.clip, new URL('./assets/audio/', import.meta.url));
  const emitters = definition ? channels.map(channel => ({
    transform: channel.body,
    settings: {...definition, clip},
    sample() {
      const speed = performance.now() - updatedAt < 350 ? channel.speed : 0;
      const motion = Math.max(0, Math.min(1, (speed - .22) / 5));
      return {volume: .25 * motion ** .65, speed: .82 + 1.2 * motion, frequency: 1450 + 950 * motion};
    },
  })) : [];
  return {
    audio: {emitters},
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
  };
}
