import {emptyScenario, readScenario, simWorlds, writeScenario} from './scenario.mjs';
import {hasEmptyDrive, noEntity, pageWorld, stagedCoastalWorld} from './worlds.mjs';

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
  const worlds = await simWorlds(catalog, async entry => {
    const source = await fetch(new URL('../library/' + entry.source, location.href));
    if (!source.ok) throw new Error('The catalog’s ' + entry.name + ' model could not be loaded.');
    return source.text();
  });
  const coastal = await stagedCoastalWorld();
  if (coastal) {
    const {id,name,model,entities,labels}=coastal;
    worlds.push({id,name,model,bindings:new Map(Object.entries(entities)
      .map(([key,value])=>[key,'RumPakStd.Entities.'+value+'.System'])),labels:new Map(Object.entries(labels))});
  }
  const empty=worlds.find(candidate=>candidate.id==='empty');
  return [...worlds.filter(candidate=>candidate!==empty), emptyScenario(await hasEmptyDrive() ? empty : undefined)];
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
$('vehiclePickerTitle').textContent = 'Rumoca Sim';
dialog.querySelector('.mode-switch').before(
  Object.assign(document.createElement('p'), {className: 'sim-mode-label', textContent: 'Mode'}),
);
$('entryChoice').hidden = true;
systemLabel.textContent = 'Compatible entity';

const selection = document.createElement('div');
selection.className = 'sim-selection';
selection.append(field(worldLabel, world), field(systemLabel, vehicles));
advanced.before(selection);
advanced.querySelector('summary').textContent = 'Advanced';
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
  const here = pageWorld();
  let own;

  function setAvailableSystems() {
    if (!dialog.open) return;
    const {id, bindings, labels} = selected();
    // This page's markup lists the systems of its own world only: another
    // world's are listed from the table, and this world's are put back.
    if (id === here) {
      if (own && vehicles.options[0] !== own[0]) vehicles.replaceChildren(...own);
    } else if (!vehicles.options.length || ![...vehicles.options].every(option => bindings.has(option.value))) {
      own ??= [...vehicles.options];
      vehicles.replaceChildren(...[...bindings.keys()].map(system => new Option(labels.get(system), system)));
    }
    for (const option of vehicles.options) option.disabled = !bindings.has(option.value);
    if (!bindings.has(vehicles.value)) change(vehicles, bindings.keys().next().value);
    download.disabled=vehicles.value===noEntity;
  }

  // The viewer replaces the system options when the world changes, so follow
  // the list itself as well as the dialog.
  const observer = new MutationObserver(setAvailableSystems);
  observer.observe(dialog, {attributes: true, attributeFilter: ['open']});
  observer.observe(vehicles, {childList: true});
  world.addEventListener('change', setAvailableSystems);
  change(world, desired);
  dialog.querySelector('form').addEventListener('submit', event => {
    if (selected().bindings.has(vehicles.value)) return;
    event.preventDefault();
    event.stopImmediatePropagation();
    $('fleetLaunchStatus').textContent = 'Choose a compatible entity before launching.';
  }, {capture: true});

  load.disabled = false;
  vehicles.addEventListener('change', () => { download.disabled = vehicles.value === noEntity; });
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
