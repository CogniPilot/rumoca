import {sceneKit as T} from './frames.mjs';
import drive from './generated/drive.json' with {type:'json'};
import {RoadSignals, RoadOptics} from './generated/flight.mjs';

const {lightEntity, lightLabel, lightKey, lightModes, lightMaterials, beamOrigins, beamColor} = drive.lighting;
const colors = new Map(lightMaterials);

export function lampState(mode = lightModes[0][0], sunUp = 1, brake = 0, gear = 0) {
  // Standalone previews supply a darkness flag in place of the world sun vector.
  if (typeof sunUp === 'boolean') sunUp = Number(!sunUp);
  const {beam, position, daytime, stop, reverse} = RoadSignals({
    mode: lightModes.findIndex(([id]) => id === mode), sunUp, brake, gear,
  });
  return {beam, position: !!position, daytime: !!daytime, stop: !!stop, reverse: !!reverse};
}

export function mountLightsMenu(parent, signal, redraw) {
  const label = document.createElement('label');
  const select = document.createElement('select');
  select.replaceChildren(...lightModes.map(([id, name]) => new Option(name, id)));
  label.append(lightLabel + ' ', select);
  label.className = 'vehicle-light-control';
  parent.append(label);
  if (redraw) select.addEventListener('change', () => redraw(), {signal});
  if (signal) {
    signal.addEventListener('abort', () => label.remove(), {once:true});
    window.addEventListener('keydown', event => {
      if (event.code !== lightKey || event.repeat || event.ctrlKey || event.metaKey ||
          event.target?.matches?.('input,select,textarea,[contenteditable]')) return;
      select.selectedIndex = (select.selectedIndex + 1) % select.length;
      redraw?.();
    }, {signal});
  }
  return () => select.value;
}

// Keep each driver's lens materials local, even when the mesh is instanced.
export function vehicleLamps(root, signal) {
  const lenses = new Map(), originals = [];
  root.traverse(object => {
    if (!object.isMesh || !colors.has(object.material?.name)) return;
    const {name} = object.material;
    if (!lenses.has(name)) {
      const lens = object.material.clone();
      lens.emissive.setHex(parseInt(colors.get(name), 16));
      lenses.set(name, lens);
    }
    originals.push([object, object.material]);
    object.material = lenses.get(name);
  });
  if (!lenses.size) return undefined;
  const beams = beamOrigins.flatMap(name => {
    const origin = root.getObjectByName(name);
    if (!origin) return [];
    const beam = new T.SpotLight(parseInt(beamColor, 16), 0);
    beam.visible = false;
    beam.position.set(0, 0, 0);
    origin.add(beam, beam.target);
    return [beam];
  });
  signal?.addEventListener('abort', () => {
    for (const [mesh, original] of originals) mesh.material = original;
    for (const lens of lenses.values()) lens.dispose();
    for (const beam of beams) {
      beam.removeFromParent();
      beam.target.removeFromParent();
      beam.dispose?.();
    }
  }, {once:true});
  return state => {
    const output = RoadOptics(state);
    for (const [name, lens] of lenses) lens.emissiveIntensity = output[name];
    for (const beam of beams) {
      beam.visible = !!output.intensity;
      beam.intensity = output.intensity;
      beam.distance = output.reach;
      beam.angle = output.angle;
      beam.penumbra = output.penumbra;
      beam.decay = output.decay;
      beam.target.position.set(0, -output.drop, -output.forward);
    }
  };
}

export function bindRoadLights({entity, body}, read, signal, redraw, sun) {
  if (entity.key !== lightEntity) return;
  const apply = vehicleLamps(body, signal);
  if (!apply) return;
  const mode = mountLightsMenu(document.querySelector('.camera'), signal, redraw);
  return () => apply(lampState(mode(), sun.z, read('braking'), read('gear')));
}
