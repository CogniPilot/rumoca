import {telemetryAudio} from './model-audio.mjs';
import {assetAddress} from './asset-pack-catalog.mjs';
import {loadFmuIndex, openFmuSession} from './fmu-session.mjs';
import {loadLinkedVisual, loadRenderedAsset} from './linked-visual.mjs';
import {renderedLayout, renderedScene, renderPrefix} from './rendered.mjs';
import {entityMeshId} from './render-system.mjs';
import {inspectParameters} from './runtime-inspector.mjs';
import {lampState} from './vehicle-lights.mjs';
import {Vector3} from './vendor/three.module.mjs';

async function readJson(url) {
  const response = await fetch(url, {signal: AbortSignal.timeout(8000)});
  if (!response.ok) throw Error('Asset unavailable at ' + url.pathname);
  return response.json();
}

export async function spawnChoices(world, manifest, location = globalThis.location.href) {
  const here = new URL(location);
  const urls = [...new Set([manifest.toString(), ...here.searchParams.getAll('pack')].map(value => assetAddress(value, here).href))];
  const catalogs = await Promise.allSettled(urls.map(async url => {
    const pack = await readJson(new URL(url));
    if (pack.schema !== 1) throw Error('Unsupported entity pack at ' + url);
    return (pack.entities ?? []).flatMap(entity => {
      const drive = entity.drives?.find(row => row.world === world && row.spawn);
      if (!drive || !entity.metadata) return [];
      return [{
        name: entity.name ?? entity.id, pack: pack.id,
        metadata: assetAddress(entity.metadata, url), runtime: assetAddress(drive.runtime, url),
        model: drive.model, spawn: drive.spawn, notice: drive.notice, builtFrom: pack.builtFrom,
      }];
    });
  }));
  return catalogs.flatMap(catalog => catalog.status === 'fulfilled' ? catalog.value : []);
}

function startingPosition({origin, spacing}, occupied) {
  if (origin?.length !== 3 || spacing?.length !== 2 || ![...origin, ...spacing].every(Number.isFinite)) {
    throw Error('The asset pack has invalid spawn coordinates.');
  }
  const [east, north, heading] = origin;
  for (let offset = 0; offset <= occupied.length + 1; offset++) {
    const x = east + offset * spacing[0], y = north + offset * spacing[1];
    if (occupied.every(([a, b]) => Math.hypot(a - x, b - y) >= 5)) return [x, y, heading];
  }
  throw Error('The spawn area is occupied.');
}

function placementMeshes(meshes, address, presentation) {
  const loaded = new Map();
  return id => {
    if (!loaded.has(id)) {
      loaded.set(id, Promise.resolve().then(() => loadRenderedAsset(assetAddress(meshes[id],address), presentation)));
    }
    return loaded.get(id);
  };
}

export function bindPlacedObstacles(session, index) {
  const port = index.variables.find(variable => variable.name === 'placedObstacles' && variable.causality === 'input');
  const [capacity, width] = port?.dimensions ?? [];
  if (!capacity || width !== 7) return undefined;
  const rows = new Float64Array(capacity * width);
  const inputs = Array.from({length:rows.length}, (_, i) =>
    `placedObstacles[${Math.floor(i / width) + 1},${i % width + 1}]`);
  const binding = session.bind_inputs(JSON.stringify(inputs));
  return {capacity, write(boxes) {
    rows.fill(0);
    boxes.forEach((box,i) => rows.set(box,i * width));
    session.write_bound(binding,rows);
  }};
}

export function spawnedModels(scene, {clock, occupied, focus, redraw, signal, audio, placementCapacity = 0}) {
  const models = [];
  let selected;
  const neutral = new Float64Array(5);
  const forward = new Vector3();
  signal?.addEventListener('abort', () => {
    for (const {session, drawn} of models) { drawn.remove(); session.free(); }
    models.length = 0;
  }, {once: true});

  async function spawn(choice) {
    const [metadata, manifest] = await Promise.all([readJson(choice.metadata), readJson(choice.runtime)]);
    const base = new URL('.', choice.runtime);
    const index = await loadFmuIndex(new URL(manifest.index, base), manifest.sha256);
    if (index.modelName !== choice.model) throw Error('The pack names a different runtime for this entity.');
    if (choice.builtFrom && ['rumocaCommit', 'librarySha256'].some(key => choice.builtFrom[key] !== index.builtFrom?.[key])) {
      throw Error('The model runtime was built for a different pack revision.');
    }
    const layout = renderedLayout(index.variables, renderPrefix(index.variables));
    if (layout.count !== 1) throw Error('The runtime must expose one spawned entity.');
    const boxPort = index.variables.find(variable => variable.name === 'placementBox'
      && variable.causality === 'output' && variable.dimensions?.[0] === 7 && variable.dimensions.length === 1);
    const visual = metadata.visualization;
    const makeVisual = visual && await loadLinkedVisual({...visual, url: assetAddress(visual.glb, choice.metadata)});
    const loadMesh = manifest.meshes && placementMeshes(manifest.meshes,choice.runtime,metadata.render);
    const position = startingPosition(choice.spawn, [...occupied(), ...models.map(({body}) => [body.position.x, -body.position.z])]);
    const names = metadata.spawn?.originParameters;
    if (names?.length !== position.length) throw Error('The pack model needs position and heading bindings.');
    const parameters = Object.fromEntries(names.map((name, i) => [name, position[i]]));
    const id = models.length + 1;
    signal?.throwIfAborted();
    const session = await openFmuSession({index, base, parameters, instanceName: 'spawned-' + id, startTime: clock()});
    let drawn;
    try {
      signal?.throwIfAborted();
      if (boxPort && placementCapacity && models.filter(model => model.box).length >= placementCapacity) {
        throw Error('All collision slots in this world are occupied.');
      }
      const box = boxPort && session.bind_outputs(JSON.stringify(Array.from({length:7},(_,i)=>`placementBox[${i+1}]`)));
      const obstacles = bindPlacedObstacles(session,index);
      const lighting = ['braking', 'gear'].every(name => index.variables.some(variable => variable.name === name));
      const hasSpeed = index.variables.some(variable => variable.name === 'speed');
      const telemetry = [...(lighting ? ['braking', 'gear'] : []), ...(hasSpeed ? ['speed'] : [])];
      const outputs = new Set(index.variables.filter(variable => variable.causality === 'output'
        && !variable.dimensions?.length).map(variable => variable.name));
      const definitions = audio ? (metadata.audio ?? []).filter(source => outputs.has(source.output)) : [];
      const observationNames = [...layout.names, ...new Set([...telemetry, ...definitions.map(source => source.output)])];
      const observation = session.bind_outputs(JSON.stringify(observationNames));
      const commands = metadata.spawn?.driverInputs;
      if (commands && commands.length !== neutral.length) throw Error('A drivable model needs the five driver inputs.');
      const control = commands && session.bind_inputs(JSON.stringify(commands));
      const fields = inspectParameters(session, index, 'system', metadata.liveParameters);
      const initial = session.read_bound(observation);
      const meshId = entityMeshId(layout,initial,0);
      if (loadMesh && meshId > 0) await loadMesh(meshId);
      signal?.throwIfAborted();
      drawn = renderedScene(scene, layout, {visuals: [makeVisual],loadMesh});
      drawn.update(initial);
      const body = drawn.body(0);
      const model = {session, drawn, body, observation, control, box, obstacles, lighting: lighting && layout.names.length,
        speedAt: observationNames.indexOf('speed'), speed: 0, values: initial};
      if (definitions.length) {
        const channels = new Map(definitions.map(source => [source.output, observationNames.indexOf(source.output)]));
        audio.attach(telemetryAudio(definitions, file => assetAddress(file, choice.metadata), body,
          name => model.values[channels.get(name)]));
      }
      models.push(model);
      return {
        label: choice.name + ' ' + id, depth: 1,
        camera: {body, views: metadata.cameras},
        focus() { selected = model; focus?.(body); redraw(); },
        properties: choice.notice
          ? [{label:'Placement',read: () => choice.notice}, ...fields.properties]
          : fields.properties,
        fixed: fields.fixed,
      };
    } catch (error) {
      drawn?.remove();
      session.free();
      throw error;
    }
  }

  return {
    spawn,
    get count() { return models.length; },
    deselect() { selected = undefined; },
    get controlled() { return selected !== undefined; },
    placementBoxes() {
      return models.flatMap(({session,box}) => box ? [session.read_bound(box)] : []);
    },
    active() {
      if (!selected) return;
      const {body, speed} = selected;
      forward.set(1, 0, 0).applyQuaternion(body.quaternion);
      return {body, speed, east: body.position.x, north: -body.position.z, heading: Math.atan2(forward.x, -forward.z)};
    },
    step(dt, commands, boxes = []) {
      for (const model of models) {
        if (model.control && commands) model.session.write_bound(model.control, model === selected ? commands : neutral);
        if (boxes.length) model.obstacles?.write(boxes.slice(0,model.obstacles.capacity));
        model.session.step(dt);
      }
    },
    update(mode = 'auto', dark = false) {
      for (const model of models) {
        const {drawn, session, observation, lighting, speedAt} = model;
        const values = model.values = session.read_bound(observation);
        model.speed = values[speedAt] ?? 0;
        drawn.update(values);
        if (lighting) drawn.lights(0, lampState(mode, dark, values[lighting], values[lighting + 1]));
      }
    },
  };
}
