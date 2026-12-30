import {tileSpawn} from './generated/scene-projections.mjs';
import presented from './world-hosts.json' with {type:'json'};
import {VariantChoice,ScenarioExport,ServiceStatus,catalogLinks,placementText} from './gui-launcher.mjs';

export const {heldVessel,noEntity} = catalogLinks;
const {catalogPrefix,scenarioNames,scenario:syntax} = catalogLinks;

export function catalogModelId(model) {
  return model.startsWith(catalogPrefix) ? model.slice(catalogPrefix.length) : model;
}

const formerModels = new Map(catalogLinks.formerModels);
const formerIds = new Map(catalogLinks.formerModels.map(pair => pair.map(catalogModelId)));

// Prefer an installed class over a redirect, even if both names are present.
function resolve(items, name, identity, aliases = formerModels) {
  if (!name) return undefined;
  const find = id => items.find(item => identity(item) === id);
  return find(name) ?? (aliases.has(name) ? find(aliases.get(name)) : undefined);
}

export function hostKey(model,table=presented) {
  return resolve(Object.keys(table), model, key => table[key].model);
}

export function placementWorld(catalog,id) {
  return resolve(catalog, id, item => item.kind === 'Worlds' ? item.id : undefined, formerIds);
}

export function variant(world, entity) {
  let missing;
  for (const {model} of entity?.variants ?? []) {
    const services = world?.systems?.[model];
    const choice = VariantChoice({missing:services?.length ?? -1, previous:missing?.length ?? -1});
    if (choice.connected) return {model,missing:services};
    if (choice.selectVariant) missing = services;
  }
  return {missing};
}

export const adapterFor = (world,entity) => variant(world,entity).model;
export function missingServices(world, entity) {
  return variant(world,entity).missing;
}

export function systemStatus(world,entity) {
  const missing = missingServices(world,entity);
  const state = ServiceStatus({hasEntity:+!!entity,missing:missing?.length ?? -1});
  if (state.freeCamera) return placementText.free;
  if (state.incomplete) return placementText.missing + ' ' + missing.join(', ');
  return state.connected ? placementText.scenario : placementText.disconnected;
}

// Only compiled EarthWorld bindings can be launched as live systems. Hosts
// with additional controllers or a held vessel opt in through their table.
export function simWorlds(catalog, table = presented) {
  const entities = new Map(catalog.filter(e => e.kind === 'Entities').map(e => [e.key, e]));
  const result = [];
  for (const entry of catalog) {
    if (entry.kind !== 'Worlds' || !entry.systems) continue;
    const id = hostKey(entry.model,table);
    if (!id) continue;
    const host = table[id];
    const bindings = new Map(), labels = new Map();
    if (host.vessel) {
      bindings.set(heldVessel, null);
      labels.set(heldVessel, host.vessel);
    }
    for (const [system, name] of Object.entries(host.entities ?? {})) {
      if (host.previewOnly?.includes(system)) continue;
      const entity = entities.get(name);
      const model = adapterFor(entry, entity);
      if (!model) continue;
      bindings.set(system, model);
      labels.set(system, entity.name);
    }
    if (bindings.size) result.push({id, name: entry.name, model: entry.model, environment:entry.environment, points:entry.spawnPoints ?? [], bindings, labels});
  }
  return result;
}

export function emptyScenario(drive) {
  const bindings = new Map([[noEntity,null], ...(drive?.bindings ?? [])]);
  const labels = new Map([[noEntity,placementText.none], ...(drive?.labels ?? [])]);
  return {id:'empty', model:presented.empty.model, name:placementText.empty, points:drive?.points ?? [], bindings, labels};
}

// A saved file selects installed catalog entries. Its text is never executed.
const classPath = new RegExp('^' + syntax.path + '$');
const spawnId = new RegExp('^' + syntax.site + '$');
const scenario = new RegExp(syntax.pattern);

function checkedPlacement(world, system, spawnPoint, writing, saved) {
  const environment = world?.environment ?? world?.model;
  const model = world?.bindings.get(system);
  const point = world?.points?.find(candidate => candidate.id === spawnPoint);
  const position = point?.positionENU;
  const {compass} = tileSpawn(0,0,0,0,0,0,point?.heading ?? 0,+(point?.heading != null));
  const pose = Array.isArray(position) ? [...position,compass] : [];
  // Native placement stores metres and radians in f32. Validate that range
  // without rounding the catalog's literals when writing the Modelica file.
  const validPose = pose.length === 4 && pose.every(x => Number.isFinite(x) && Number.isFinite(Math.fround(x)));
  const choice = ScenarioExport({
    hasEntity:+(system !== noEntity), held:+(model === null),
    bound:+([environment,model].every(name => typeof name === 'string' && classPath.test(name))),
    validName:+(typeof spawnPoint === 'string' && spawnId.test(spawnPoint)),
    namedSite:+!!spawnPoint, defaultSite:+(spawnPoint === catalogLinks.defaultSite),
    writing, storedPose:+!!saved, validPose:+validPose,
    samePose:+!!saved?.every((value,i) => value === pose[i]),
  });
  if (choice.needEntity) throw new Error(placementText.selectEntity);
  if (choice.ownsVessel) throw new Error(placementText.heldVessel);
  if (!choice.compatible) throw new Error(placementText.incompatible);
  if (choice.missingSite) throw new Error(placementText.selectSpawn);
  if (choice.movedSite) throw new Error(placementText.movedSite);
  return {environment, model, pose:choice.place ? pose : undefined};
}

export function writeScenario(world, system, multiplayer, spawnPoint) {
  const {environment,model,pose} = checkedPlacement(world,system,spawnPoint,1);
  const [name] = scenarioNames;
  return String.raw(pose ? syntax.placed : syntax.plain,
    name, environment, model, ...(pose ?? []), !!multiplayer, spawnPoint, name);
}

export function readScenario(source, worlds) {
  const match = source.trim().match(scenario);
  if (!match || !scenarioNames.includes(match[1])) throw new Error(placementText.invalidScenario);
  const [, , environment, model, east, north, up, heading, multiplayer, spawnPoint] = match;
  const world = resolve(worlds, environment, item => item.environment ?? item.model);
  if (!world) throw new Error(placementText.missingWorld);
  const binding = resolve([...world.bindings], model, item => item[1]);
  if (!binding) throw new Error(placementText.missingEntity);
  const [system] = binding;
  const saved = east === undefined ? undefined : [east,north,up,heading].map(Number);
  checkedPlacement(world,system,spawnPoint,0,saved);
  return {world: world.id, system, multiplayer: multiplayer === 'true', spawnPoint};
}
