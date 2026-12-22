import {assetAddress} from './asset-pack-catalog.mjs';
import {loadFmuIndex, openFmuSession} from './fmu-session.mjs';
import {loadLinkedVisual} from './linked-visual.mjs';
import {renderedLayout, renderedScene, renderPrefix} from './rendered.mjs';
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

export function spawnedModels(scene, {clock, occupied, focus, redraw, signal}) {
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
    const visual = metadata.visualization;
    const makeVisual = visual && await loadLinkedVisual({...visual, url: assetAddress(visual.glb, choice.metadata)});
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
      const lighting = ['braking', 'gear'].every(name => index.variables.some(variable => variable.name === name));
      const hasSpeed = index.variables.some(variable => variable.name === 'speed');
      const observation = session.bind_outputs(JSON.stringify([
        ...layout.names, ...(lighting ? ['braking', 'gear'] : []), ...(hasSpeed ? ['speed'] : []),
      ]));
      const commands = metadata.spawn?.driverInputs;
      if (commands && commands.length !== neutral.length) throw Error('A drivable model needs the five driver inputs.');
      const control = commands && session.bind_inputs(JSON.stringify(commands));
      const fields = inspectParameters(session, index, 'system', metadata.liveParameters);
      drawn = renderedScene(scene, layout, {visuals: [makeVisual]});
      drawn.update(session.read_bound(observation));
      const body = drawn.body(0);
      const model = {session, drawn, body, observation, control, lighting: lighting && layout.names.length,
        speedAt: hasSpeed ? layout.names.length + (lighting ? 2 : 0) : -1, speed: 0};
      models.push(model);
      return {
        label: choice.name + ' ' + id, depth: 1,
        focus() { selected = model; focus(body); redraw(); },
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
    active() {
      if (!selected) return;
      const {body, speed} = selected;
      forward.set(1, 0, 0).applyQuaternion(body.quaternion);
      return {body, speed, east: body.position.x, north: -body.position.z, heading: Math.atan2(forward.x, -forward.z)};
    },
    step(dt, commands) {
      for (const model of models) {
        if (model.control && commands) model.session.write_bound(model.control, model === selected ? commands : neutral);
        model.session.step(dt);
      }
    },
    update(mode = 'auto', dark = false) {
      for (const model of models) {
        const {drawn, session, observation, lighting, speedAt} = model;
        const values = session.read_bound(observation);
        model.speed = values[speedAt] ?? 0;
        drawn.update(values);
        if (lighting) drawn.lights(0, lampState(mode, dark, values[lighting], values[lighting + 1]));
      }
    },
  };
}
