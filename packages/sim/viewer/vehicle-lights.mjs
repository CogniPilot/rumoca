import {SpotLight} from './vendor/three.module.mjs';

const modes = [
  ['auto', 'Auto'], ['off', 'Off'], ['position', 'Position lights'],
  ['low', 'Dipped beam'], ['high', 'Main beam'],
];

export function lampState(mode, dark, brake, gear) {
  const beam = mode === 'high' ? 2 : mode === 'low' || (mode === 'auto' && dark) ? 1 : 0;
  return {beam, position: beam > 0 || mode === 'position', daytime: mode === 'auto' && !dark,
    stop: brake >= .025, reverse: gear < 0};
}

export function mountLightsMenu(parent) {
  const label = document.createElement('label');
  const select = document.createElement('select');
  select.replaceChildren(...modes.map(([id, name]) => new Option(name, id)));
  label.append('Lights ', select);
  label.className = 'vehicle-light-control';
  parent.append(label);
  return () => select.value;
}

// The renderer reads the lamp and pivot names from the authored chassis.
// Each vehicle owns its emissive materials so one driver cannot light another.
export function vehicleLamps(root) {
  const names = new Set(['Headlights','DaytimeRunningLights','TailLights','BrakeLights',
    'ReverseLights','LeftIndicators','RightIndicators']);
  const lenses = new Map();
  root.traverse(object => {
    if (!object.isMesh || !names.has(object.material.name)) return;
    const {name} = object.material;
    if (!lenses.has(name)) lenses.set(name, object.material.clone());
    object.material = lenses.get(name);
  });
  if (!lenses.size) return undefined;
  const beams = ['LeftHeadlampOrigin', 'RightHeadlampOrigin'].flatMap(name => {
    const origin = root.getObjectByName(name);
    if (!origin) return [];
    const beam = new SpotLight(0xfff2d5, 0, 48, Math.PI / 8, .55, 2);
    beam.position.copy(origin.position);
    root.add(beam, beam.target);
    return [beam];
  });
  function set(name, intensity) {
    const material = lenses.get(name);
    if (material) material.emissiveIntensity = intensity;
  }
  return state => {
    set('Headlights', state.beam === 2 ? 5 : state.beam ? 3 : 0);
    set('DaytimeRunningLights', state.daytime ? 1.8 : state.position ? .55 : 0);
    set('TailLights', state.position ? .9 : 0);
    set('BrakeLights', state.stop ? 3.3 : 0);
    set('ReverseLights', state.reverse ? 2.4 : 0);
    set('LeftIndicators', 0);
    set('RightIndicators', 0);
    for (const beam of beams) {
      beam.visible = state.beam > 0;
      beam.intensity = state.beam === 2 ? 650 : 340;
      beam.distance = state.beam === 2 ? 85 : 48;
      beam.target.position.copy(beam.position);
      beam.target.position.z -= state.beam === 2 ? 32 : 20;
      beam.target.position.y -= state.beam === 2 ? .7 : 1.05;
    }
  };
}
