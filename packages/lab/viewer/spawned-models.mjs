import {driverControls} from './keyboard-sticks.mjs';
import {telemetryAudio} from './model-audio.mjs';
import {assetAddress} from './asset-pack-catalog.mjs';
import {loadFmuIndex, openFmuSession} from './fmu-session.mjs';
import {loadLinkedVisual, loadRenderedAsset} from './linked-visual.mjs';
import {renderedLayout, renderedScene, renderPrefix} from './rendered.mjs';
import {entityMeshId, scalarBindings} from './render-system.mjs';
import {inspectParameters} from './runtime-inspector.mjs';
import {lampState} from './vehicle-lights.mjs';
import {sceneToEnu, sceneQuaternionToEnu} from './frames.mjs';
import {sceneHeading, scenePacketRows} from './generated/scene-projections.mjs';
import {SpawnSlot,placementText} from './gui-launcher.mjs';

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

export function startingPosition({origin, spacing}, occupied) {
  if (origin?.length !== 3 || spacing?.length !== 2 || ![...origin, ...spacing].every(Number.isFinite)) {
    throw Error(placementText.invalid);
  }
  const [east, north, heading] = origin;
  const [stepEast,stepNorth] = spacing;
  for (let slot = 0; slot <= occupied.length + 1; slot++) {
    const probe = ([occupiedEast,occupiedNorth]) => SpawnSlot({east,north,stepEast,stepNorth,slot,occupiedEast,occupiedNorth});
    if (occupied.some(point=>probe(point).blocked)) continue;
    const {x,y} = probe(origin);
    return [x,y,heading];
  }
  throw Error(placementText.blocked);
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

const {boxSize} = scenePacketRows(0);

function collisionPort(index, name, causality) {
  const port = index.variables.find(v => v.name === name);
  if (!port) return;
  const shape = port.dimensions ?? [];
  if (port.causality !== causality || shape.length !== (causality === 'input' ? 2 : 1)
      || shape.at(-1) !== boxSize || !Number.isSafeInteger(shape[0]) || shape[0] < 0) {
    throw Error('Invalid collision port ' + name);
  }
  return port;
}

export function bindPlacedObstacles(session, index) {
  const port = collisionPort(index, 'placedObstacles', 'input');
  if (!port?.dimensions[0]) return;
  const [capacity] = port.dimensions;
  const inputs = scalarBindings(port);
  const rows = new Float64Array(inputs.length);
  const binding = session.bind_inputs(JSON.stringify(inputs));
  return {capacity, write(boxes) {
    if (boxes.length > capacity) throw Error('All collision slots in this world are occupied.');
    rows.fill(0);
    boxes.forEach((box, i) => {
      if (box.length !== boxSize) throw Error('Invalid placementBox row');
      rows.set(box, scenePacketRows(i).box);
    });
    session.write_bound(binding,rows);
  }};
}

export function spawnedModels(scene, {clock, occupied, focus, redraw, signal, audio, pressed, placementCapacity = 0}) {
  const models = [];
  let selected;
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
    const boxPort = collisionPort(index, 'placementBox', 'output');
    const visual = metadata.visualization;
    const makeVisual = visual && await loadLinkedVisual({...visual, url: assetAddress(visual.glb, choice.metadata)});
    const loadMesh = manifest.meshes && placementMeshes(manifest.meshes,choice.runtime,metadata.render);
    const position = startingPosition(choice.spawn, [...occupied(), ...models.map(({body}) => sceneToEnu(body.position))]);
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
      const box = boxPort && session.bind_outputs(JSON.stringify(scalarBindings(boxPort)));
      const obstacles = bindPlacedObstacles(session,index);
      const lighting = ['braking', 'gear'].every(name => index.variables.some(variable => variable.name === name));
      const hasSpeed = index.variables.some(variable => variable.name === 'speed');
      const telemetry = [...(lighting ? ['braking', 'gear'] : []), ...(hasSpeed ? ['speed'] : [])];
      const outputs = new Set(index.variables.filter(variable => variable.causality === 'output'
        && !variable.dimensions?.length).map(variable => variable.name));
      const definitions = audio ? (metadata.audio ?? []).filter(source => outputs.has(source.output)) : [];
      const observationNames = [...layout.names, ...new Set([...telemetry, ...definitions.map(source => source.output)])];
      const observation = session.bind_outputs(JSON.stringify(observationNames));
      const driver = metadata.driver && pressed && driverControls(metadata.driver, pressed);
      const commands = driver?.names ?? metadata.spawn?.driverInputs;
      const neutral = driver?.neutral ?? new Float64Array(commands?.length ?? 0);
      const control = commands && session.bind_inputs(JSON.stringify(commands));
      const fields = inspectParameters(session, index, 'system', metadata.liveParameters);
      const initial = session.read_bound(observation);
      const meshId = entityMeshId(layout,initial,0);
      if (loadMesh && meshId > 0) await loadMesh(meshId);
      signal?.throwIfAborted();
      drawn = renderedScene(scene, layout, {visuals: [makeVisual], loadMesh, shadows: true});
      drawn.update(initial);
      const body = drawn.body(0);
      const model = {session, drawn, body, observation, control, driver, neutral, box, obstacles, lighting: lighting && layout.names.length,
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
        focus() { selected = model; focus?.(body, driver); redraw(); },
        properties: choice.notice
          ? [{label:placementText.placement,read: () => choice.notice}, ...fields.properties]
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
    get driver() { return selected?.driver; },
    get controlled() { return selected !== undefined; },
    placementBoxes() {
      return models.flatMap(({session,box}) => box ? [session.read_bound(box)] : []);
    },
    active() {
      if (!selected) return;
      const {body, speed} = selected;
      const [east,north] = sceneToEnu(body.position);
      const {compass:heading} = sceneHeading(...sceneQuaternionToEnu(body.quaternion));
      return {body, speed, east, north, heading};
    },
    step(dt, commands, boxes = []) {
      for (const model of models) {
        if (model.control) {
          const active = model === selected && commands?.length === model.neutral.length;
          model.session.write_bound(model.control, active ? commands : model.neutral);
        }
        if (boxes.length) model.obstacles?.write(boxes.slice(0,model.obstacles.capacity));
        model.session.step(dt);
      }
    },
    update(mode, sunUp) {
      for (const model of models) {
        const {drawn, session, observation, lighting, speedAt} = model;
        const values = model.values = session.read_bound(observation);
        model.speed = values[speedAt] ?? 0;
        drawn.update(values);
        if (lighting) drawn.lights(0, lampState(mode, sunUp, values[lighting], values[lighting + 1]));
      }
    },
  };
}
