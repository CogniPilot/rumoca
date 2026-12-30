// Catalog placement and capability checks shared with the advanced setup page.
import {discoverable, catalogLinks, placementText, Bookmark, HostSupply, SessionOffer,
  LaunchChoice, LaunchForm, LaunchTarget} from './gui-launcher.mjs';
import {formationFor, isCharacter, placementAddress, placementCatalog, suggested} from './catalog-placements.mjs';
import {installedCatalog} from './catalog-worlds.mjs';
import {fetchSessionIndex, sessionAt} from './session-index.mjs';
import {emptyScenario, simWorlds} from './scenario.mjs';
import {launchAddress, noEntity, pageWorld, stagedCoastalWorld, worlds} from './worlds.mjs';
import {setRenderer} from './renderer-choice.mjs';

export {launcher, hardwareText} from './gui-launcher.mjs';
export async function configureHardware(signal, report) {
  const {measureHardware} = await import('./weather-model.mjs');
  return measureHardware(signal, report);
}
export async function checkLighting(signal) {
  const {checkLighting}=await import('./weather-model.mjs');
  return checkLighting(signal);
}
export {resetHardware} from './frame-queue.mjs';
export {rendererMenu, sessionBuild} from './renderer-choice.mjs';
export {noEntity};

export function availablePlacements(catalog, features, index) {
  catalog = installedCatalog(catalog.filter(discoverable));
  const live = [];
  let drive;
  for (const entry of simWorlds(catalog)) {
    const {feature,emptyPage} = worlds[entry.id];
    const supply = HostSupply({catalogOnly:+!!features.catalog,optional:+!!feature,
      installed:+!!features[feature],emptyHost:+!!emptyPage});
    if (supply.includeHost) live.push(entry);
    if (supply.includeDrive) drive=entry;
  }
  live.push(emptyScenario(drive));
  const adapters = new Set(Object.keys(features).filter(key=>features[key]));
  const results = placementCatalog(catalog,live,adapters,!!features.catalog);
  for (const world of results) {
    world.catalog = !!features.catalog;
    world.actorStudio = !!features.actorStudio;
    for (const choice of world.choices?.values() ?? []) {
      if (!choice.entity || !index) continue;
      choice.sessions = new Map();
      for (const point of world.points) {
        const entry = sessionAt(index, world.entry, choice.entity, point);
        if (entry) choice.sessions.set(point.id, entry);
      }
    }
  }
  return results;
}

export async function loadPlacements(catalog) {
  const response = await fetch(new URL('./launcher.json', import.meta.url), {signal:AbortSignal.timeout(5000)});
  if (!response.ok) throw Error(placementText.noSimulation);
  const features = await response.json();
  features.agibot ||= document.body.dataset.agibotWalking==='true';
  const [coastal,index] = await Promise.all([stagedCoastalWorld(),
    features.sessions ? fetchSessionIndex(AbortSignal.timeout(8000)) : null]);
  return availablePlacements(catalog, {...features,coastal}, index);
}

function capability(choice, spawn, point, requested, world) {
  const sessions = choice?.sessions;
  const entry = sessions?.get(spawn);
  const live = +!!choice?.live;
  const offer = SessionOffer({atSite:+(spawn!=null),live,sessions:sessions?.size??0,
    exact:+!!entry,controlsHere:+!!entry?.hasControls,
    controlsAnywhere:+!!(spawn==null && sessions && [...sessions.values()].some(s=>s.hasControls))});
  return LaunchChoice({
    ...offer,live,
    suggested:+!!(choice?.entity && suggested(choice.entity,point)),
    requested:+(requested!=null && spawn===requested),
    traffic:+!!world?.entry?.traffic?.some(p=>p.entity===choice?.entity?.key && p.spawn===spawn),
  });
}

export function status(choice, spawn) {
  const {active,passive} = capability(choice,spawn);
  return active ? 'active' : passive ? 'passive' : 'preview';
}

export function launchForm(world,key,spawn,optimize) {
  const choice=world.choices.get(key);
  const {active,passive}=capability(choice,spawn);
  return LaunchForm({active,passive,hasEntity:+(key!==noEntity),optimize:+optimize,
    editor:launchTarget(world,key,spawn).editor,catalogOnly:+!!world.catalog});
}

export function worldRank(world, choice, point) {
  return capability(choice,point.id,point,undefined,world).worldRank;
}

export function preferredPoint(world, choice, requested) {
  let best, rank=-1;
  for (const point of world.points) {
    const {siteRank}=capability(choice,point.id,point,requested);
    if (siteRank>rank) { best=point; rank=siteRank; }
  }
  return best;
}

export function launchTarget(world,key,spawn) {
  const choice = world.choices.get(key);
  return LaunchTarget({catalogOnly:+!!world.catalog,hasEntity:+(key!==noEntity),
    character:+isCharacter(choice?.entity),studio:+!!world.actorStudio,
    direct:capability(choice,spawn).direct,wardrobe:+(choice?.entity?.preview?.wardrobeScene!=null),
    formation:+!!spawn,seatPrepared:+!!choice?.sessions?.has(spawn)});
}

// Always build relative to the simulation, even when invoked by the library.
export function startAddress(world, key, spawn, renderer, from = new URL(location.href)) {
  const here = new URL(import.meta.url);
  for (const pack of from.searchParams.getAll('pack')) here.searchParams.append('pack',new URL(pack,from).href);
  const choice = world.choices.get(key);
  if (!choice) throw Error(placementText.unknownEntity);
  const {host,editor} = launchTarget(world,key,spawn);
  const url = host ? new URL(launchAddress(world.id,key,spawn,null,here.href))
    : placementAddress(here,world.entry,choice.entity,spawn);
  if (!host) for (const pack of here.searchParams.getAll('pack')) url.searchParams.append('pack',pack);
  if (editor) url.searchParams.set('edit','actor');
  setRenderer(url,renderer);
  return url;
}

export function setupAddress(mode, world, key, spawn, renderer) {
  const url = new URL(worlds[catalogLinks.defaultWorld].page, import.meta.url);
  url.searchParams.set('menu', mode);
  if (world) url.searchParams.set('choose',world.id);
  if (key) url.searchParams.set('selected',key);
  if (spawn) url.searchParams.set('spawn',spawn);
  if (renderer) setRenderer(url,renderer);
  return url;
}

export function matchAddress(world, key, renderer, from) {
  const choice = world.choices.get(key);
  const spawn = formationFor(world.entry,choice?.entity)?.seats?.[0]?.[1];
  if (!launchTarget(world,key,spawn).canMatch) return;
  const url = startAddress(world,key,spawn,renderer,from);
  url.searchParams.set('camera','duel');
  url.searchParams.set('pilot','match');
  return url;
}

// Resolve bookmarks using the installed catalog, including independently installed packs.
export function bookmarkTarget(address, placements) {
  const params = address.searchParams;
  const id = params.get('world') ?? params.get('choose') ?? pageWorld(address.href) ?? catalogLinks.defaultWorld;
  const world = placements.find(w=>w.id===id);
  const key = params.get('system') ?? params.get('entity') ?? params.get('control') ?? params.get('boat');
  const alias = worlds[id]?.aliases?.[key] ?? key;
  const choice = world?.choices.get(alias) ?? [...(world?.choices.values() ?? [])].find(
    c=>c.entity && (c.entity.key===alias || c.entity.id===alias));
  const target=Bookmark({menu:+params.has('menu'),training:+params.has('training'),
    hasWorld:+!!world,requested:+!!key,resolved:+!!choice});
  if (target.library) {
    const browser = new URL('../library/',address);
    browser.search = address.search;
    browser.searchParams.set('sim','1');
    if (world) browser.searchParams.set('choose',world.id);
    const item = choice?.entity ?? world?.entry;
    if (item) browser.searchParams.set('model',item.id);
    browser.hash = address.hash;
    return browser;
  }
  const point = preferredPoint(world,choice,params.get('spawn'));
  const result = placementAddress(address,world.entry,choice?.entity,point?.id);
  for (const [name,value] of params) {
    if (!['entity','system','world','choose','spawn','control','boat','placement'].includes(name)) {
      result.searchParams.append(name,value);
    }
  }
  result.hash = address.hash;
  return result;
}

export async function bookmark(address) {
  const response = await fetch(new URL('../library/catalog.json',address));
  if (!response.ok) throw Error(placementText.noCatalog);
  return bookmarkTarget(address,await loadPlacements(await response.json()));
}
