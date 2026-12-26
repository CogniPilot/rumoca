import {catalogSites,placementAddress,placementCatalog,suggested} from './catalog-placements.mjs';
import {sessionAt,sessionIndex} from './session-index.mjs';
import {rendererMenu,setRenderer} from './renderer-choice.mjs';
import {renderLauncher} from './gui-launcher.mjs';
import {emptyScenario, readScenario, simWorlds, writeScenario} from './scenario.mjs';
import {hasEmptyDrive, hasPurdueFlight, noEntity, pageWorld, stagedCoastalWorld} from './worlds.mjs';

const $ = id => document.getElementById(id);
const dialog = $('vehiclePicker');
const world = $('worldType');
const vehicles = $('vehicleType');
const spawn = $('entrySpawn');
const status = $('scenario-status');
const file = $('scenario-file');
const download = $('scenario-download');
const load = $('scenario-load');
const launch = $('launchFleet');

async function loadWorlds() {
  const response = await fetch('../library/catalog.json', {signal: AbortSignal.timeout(5000)});
  if (!response.ok) throw new Error('The model catalog could not be loaded.');
  const catalog = await response.json();
  const worlds = simWorlds(catalog);
  const coastal = await stagedCoastalWorld();
  const empty=worlds.find(candidate=>candidate.id==='empty');
  const [emptyDrive, purdue] = await Promise.all([hasEmptyDrive(), hasPurdueFlight()]);
  const available = worlds.filter(candidate => candidate !== empty && (candidate.id!=='coastal-drive' || coastal) && (candidate.id !== 'purdue-airport' || purdue));
  const adapters = new Set();
  if (document.body.dataset.agibotWalking === 'true') adapters.add('agibot');
  const results = placementCatalog(catalog, [...available, emptyScenario(emptyDrive ? empty : undefined)], adapters);
  const sessions = await sessionIndex(AbortSignal.timeout(5000));
  if (sessions) for (const world of results) {
    for (const choice of world.choices?.values() ?? []) {
      if (choice.live) continue;
      choice.sessions = new Map();
      for (const point of world.points) {
        const entry = sessionAt(sessions,world.entry,choice.entity,point);
        if (entry) choice.sessions.set(point.id,entry);
      }
    }
  }
  return results;
}

function change(select, value) {
  select.value = value;
  select.dispatchEvent(new Event('change', {bubbles: true}));
}

const form = $('entryForm');
const advanced = $('entryOptions');
const fields = form.querySelector('.entry-fields');
const worldLabel = advanced.querySelector('label[for="worldType"]');
const systemLabel = vehicles.previousElementSibling;
const fleet = $('pickFleet');
const passwordLabel = $('fleetPasswordLabel');
const browser = $('fleetBrowser');
const sort = $('fleetSort');

function field(label, control) {
  const wrapper = document.createElement('div');
  wrapper.className = 'sim-field';
  wrapper.append(label, control);
  return wrapper;
}

// Show only the entry world until the catalog names the worlds that this
// viewer can launch. Launching is held until then.
for (const option of world.options) option.hidden = option.disabled = !option.selected;

dialog.classList.add('sim-setup');
$('entryChoice').hidden = true;
const renderer = rendererMenu(document.createElement('select'), new URL(location.href));
renderer.id = 'entryRenderer';
const controls = {
  renderer,
  solo: $('pickSolo'), multiplayer: fleet, world, entity: vehicles, spawn, start: launch,
  training: $('entryModelTraining'),
};
const selectorRows = new Map();
function selectionRow(row) {
  if (!selectorRows.has(row)) {
    const group = document.createElement('div');
    group.className = 'sim-selection';
    advanced.before(group);
    selectorRows.set(row, group);
  }
  return selectorRows.get(row);
}

renderLauncher({
  title({label}) { $('vehiclePickerTitle').textContent = label; },
  label({label}) {
    dialog.querySelector('.mode-switch').before(
      Object.assign(document.createElement('p'), {className: 'sim-mode-label', textContent: label}));
  },
  choice({id, label}) { controls[id].textContent = label; },
  selector({id, row, label}) {
    const control = controls[id];
    const caption = id === 'world' ? worldLabel : id === 'entity' ? systemLabel
      : control.labels[0] ?? Object.assign(document.createElement('label'), {htmlFor: control.id});
    caption.textContent = label;
    const content = id === 'spawn' ? $('entrySpawnFields') : field(caption, control);
    selectionRow(row).append(content);
  },
  directory({label}) { $('fleetBrowser').querySelector('legend').textContent = label; },
  disclosure({label}) { advanced.querySelector('summary').textContent = label; },
  primary({id, label, key}) {
    controls[id].textContent = label;
    controls[id].setAttribute('aria-keyshortcuts', key);
  },
  link({id, label, href}) {
    const link = controls[id];
    link.textContent = label;
    link.dataset.href = href;
    launch.after(link);
  },
});
browser.querySelector('legend').textContent = 'Servers';
browser.querySelector('[value="any"]').parentElement.lastChild.textContent = 'First available';
const sortLabel = sort.parentElement;
sortLabel.classList.add('sim-network');
advanced.querySelector('[data-fleet-network]').before(sortLabel);
sort.addEventListener('change', event => browser.onchange?.(event));
advanced.before(browser);

const serverTable = $('serverTable');
const directoryStatus = $('fleetDirectoryStatus');
const scrollHint = document.createElement('p');
scrollHint.id = 'sim-server-scroll-hint';
scrollHint.textContent = 'Scroll for more servers';
scrollHint.hidden = true;
serverTable.after(scrollHint);

function updateServerOverflow() {
  const scrolls = serverTable.scrollHeight > serverTable.clientHeight;
  scrollHint.hidden = !scrolls;
  serverTable.tabIndex = scrolls ? 0 : -1;
  if (scrolls) {
    serverTable.setAttribute('aria-describedby', scrollHint.id);
  } else {
    serverTable.removeAttribute('aria-describedby');
  }
}

new ResizeObserver(updateServerOverflow).observe(serverTable);
new MutationObserver(updateServerOverflow).observe($('publicFleets'), {childList: true});
new MutationObserver(() => {
  const count = /^(\d+) online$/.exec(directoryStatus.textContent)?.[1];
  if (count) directoryStatus.textContent = count + (count === '1' ? ' server' : ' servers');
}).observe(directoryStatus, {childList: true, characterData: true, subtree: true});
advanced.querySelector('[data-fleet-network]').classList.add('sim-network');
advanced.querySelector('[data-about-ocean]').remove();
advanced.querySelector('summary').after($('entryPlayerNameLabel'));
browser.after(passwordLabel);
advanced.append(fields.querySelector('.scenario-tools'));

// The viewer opens its own options when entering Multiplayer. The trial
// displays the directory outside Advanced, so reset the disclosure on entry.
const closeAdvanced = new MutationObserver(() => { advanced.open = false; });
closeAdvanced.observe(dialog, {attributes: true, attributeFilter: ['open']});
closeAdvanced.observe(fleet, {attributes: true, attributeFilter: ['aria-pressed']});

function initialize(worlds) {
  if (!worlds.some(candidate => candidate.id === 'indianapolis')) {
    const cities = document.createElement('a');
    cities.href = 'https://rumoca-site.jgoppert.workers.dev/sim/indianapolis.html';
    cities.textContent = 'Drive in Downtown Indianapolis on Cloudflare';
    advanced.append(cities);
  }
  const initial = new URLSearchParams(location.search).get('choose') ?? world.value;
  const selected = () => worlds.find(candidate => candidate.id === world.value);
  for (const option of [...world.options]) {
    const listed = worlds.find(candidate => candidate.id === option.value);
    if (!listed) option.remove();
    else Object.assign(option, {hidden: false, disabled: false, textContent: listed.name});
  }
  // A world that another page presents has no option in this page's markup.
  for (const listed of worlds) {
    if (![...world.options].some(option => option.value === listed.id)) world.add(new Option(listed.name, listed.id));
  }
  const desired = worlds.some(candidate => candidate.id === initial) ? initial : 'empty';
  world.value = desired;
  const initialOptions=new Map([...vehicles.options].map(o=>[o.value,o]));
  const current=()=>selected()?.choices?.get(vehicles.value);
  let listed;
  function presentSystems(reorder=false) {
    if (!selected()) return;
    const {id,bindings,labels,choices,points=[]}=selected();
    if (!reorder && listed===id) return;
    const previous=vehicles.value;
    const point=points.find(p=>p.id===spawn.value)??points[0];
    const options=choices??new Map([...labels].map(([id,label])=>[id,{label,live:true}]));
    const ranked=[...options].map(([key,{label,entity,live,solo,sessions}])=>{
      const ready=live || sessions?.has(point?.id);
      const match=entity && suggested(entity,point);
      const option=(id===pageWorld() && initialOptions.get(key))||new Option(label,key);
      option.hidden=option.disabled=false;
      if (!live || solo) option.dataset.solo = 'true';
      if(points.length && (!live || id!=='ocean'))catalogSites.set(option,points);
      else catalogSites.delete(option);
      option.textContent=label+(!ready?' (preview)':'');
      option.style.color=match?'#94e2d3':!ready?'#c1c8d0':'';
      return {option,ready,order:match?0:ready?1:2};
    });
    ranked.sort((a,b)=>a.order-b.order);
    vehicles.replaceChildren(...ranked.map(({option})=>option));
    // A world opens on a system that runs there, though a suggested preview may be listed above it.
    const first=ranked.find(({ready})=>ready)??ranked[0];
    if(first)vehicles.value=first.option.value;
    listed=id;
    if(options.has(previous) && (reorder || (options.get(previous).live && previous!==noEntity)))vehicles.value=previous;
    if(id==='empty' && !reorder)vehicles.value=noEntity;
    if(!reorder)vehicles.dispatchEvent(new Event('change',{bubbles:true}));
    download.disabled=!bindings.get(vehicles.value);
  }
  const refresh=()=>presentSystems();
  new MutationObserver(refresh).observe(dialog,{attributes:true,attributeFilter:['open']});
  world.addEventListener('change',refresh);
  spawn.addEventListener('change',() => { presentSystems(true); describeSelection(); });
  change(world, desired);
  form.addEventListener('submit', event => {
    const choice=current();
    if(choice?.live || (!choice && selected().bindings.has(vehicles.value)))return;
    event.preventDefault();
    event.stopImmediatePropagation();
    if(!choice)return;
    const url=placementAddress(location.href,selected().entry,choice.entity,spawn.value);
    if(choice.entity?.preview?.wardrobeScene != null) url.searchParams.set('edit','actor');
    setRenderer(url,renderer.value);
    location.assign(url);
  },{capture:true});

  load.disabled = false;
  function describeSelection() {
    download.disabled = !selected().bindings.get(vehicles.value);
    const choice = current();
    if (!choice || choice.live || !choice.entity) status.textContent = '';
    else if (choice.sessions?.has(spawn.value)) {
      status.textContent = choice.sessions.get(spawn.value).panel
        ? 'Interactive Modelica session.' : 'Live Modelica simulation. No manual controls.';
    }
    else if (choice.missing?.length) status.textContent = 'Preview only. Missing ' + choice.missing.join(', ') + '.';
    else status.textContent = download.disabled ? 'Preview only. No connected controller.'
      : 'Preview only. You can download the Modelica scenario.';
  }
  vehicles.addEventListener('change', describeSelection);
  describeSelection();
  load.addEventListener('click', () => file.click());
  download.addEventListener('click', () => {
    try {
      const text = writeScenario(selected(), vehicles.value, $('pickFleet').ariaPressed === 'true', spawn.value);
      const url = URL.createObjectURL(new Blob([text], {type: 'text/plain'}));
      const link = Object.assign(document.createElement('a'), {href: url, download: 'RumocaSimScenario.mo'});
      link.click();
      setTimeout(() => URL.revokeObjectURL(url), 1000);
      status.textContent = 'Scenario downloaded.';
    } catch (error) {
      status.textContent = error.message;
    }
  });
  file.addEventListener('change', async () => {
    try {
      const chosen = file.files[0];
      if (!chosen) return;
      if (chosen.size > 8192) throw new Error('Choose a scenario file smaller than 8 KiB.');
      const scenario = readScenario(await chosen.text(), worlds);
      change(world, scenario.world);
      change(vehicles, scenario.system);
      $(scenario.multiplayer ? 'pickFleet' : 'pickSolo').click();
      if ([...spawn.options].some(option => option.value === scenario.spawnPoint)) {
        change(spawn, scenario.spawnPoint);
        status.textContent = 'Scenario loaded. Start the simulation to relaunch it.';
      } else {
        status.textContent = 'Scenario loaded. Choose an available spawn point before launching.';
      }
    } catch (error) {
      status.textContent = error.message;
    } finally {
      file.value = '';
    }
  });
}

const guard = event => {
  event.preventDefault();
  event.stopImmediatePropagation();
};
dialog.querySelector('form').addEventListener('submit', guard, {capture: true});
try {
  initialize(await loadWorlds());
  dialog.querySelector('form').removeEventListener('submit', guard, {capture: true});
} catch (error) {
  initialize([emptyScenario()]);
  dialog.querySelector('form').removeEventListener('submit', guard, {capture: true});
  const launchStatus = $('fleetLaunchStatus');
  launchStatus.textContent = error.message;
  launch.setAttribute('aria-describedby', launchStatus.id);
}
