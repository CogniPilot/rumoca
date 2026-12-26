import {carryRenderer} from '../../renderer-choice.mjs';
import actions from '../../gui-actions.json' with {type:'json'};
import {mountCrtFilter} from '../../crt-filter.mjs';
import {mountWorldHud} from '../../world-hud.mjs';
import {createMusicRadio} from '../../music-radio.mjs';

const $ = id => document.getElementById(id);

export function mountWorldCredits(credits = []) {
  if (!credits.length) return;
  const footer = document.createElement('aside');
  footer.className = 'world-credits';
  footer.setAttribute('aria-label', 'Scenery credits');
  for (const {text, url} of credits) {
    if (footer.childNodes.length) footer.append(' · ');
    const entry = document.createElement(url ? 'a' : 'span');
    entry.textContent = text;
    if (url) {
      entry.href = url;
      entry.target = '_blank';
      entry.rel = 'noopener noreferrer';
    }
    footer.append(entry);
  }
  document.body.append(footer);
}

// The parts of the shared HUD that belong to the Ocean's vessels and race,
// hidden in City. check-static holds City's HUD to Ocean's less these.
// Their controls, the harbor chart and the Ocean's settings are hidden too, as
// City has none of them yet.
export const oceanOnly = Object.freeze(['raceSidebar', 'hudRaceClock', 'hudRaceStatus', 'crewTrim', 'hobieQuickTrim', 'hobieTrimButton', 'hobieCockpit', 'dial',
  'harborMapButton', 'showPlayerNames', 'fleetButton', 'wreckFlowLink', 'hudPlayers']);

// City's keys, shown under Controls in place of the Ocean vessels'.
const keys = [['W or ↑', 'Accelerate'], ['S or ↓', 'Brake'], ['A D or ← →', 'Steer'], ['Shift', 'Boost'], ['R', 'Reverse'], ['P', 'Pause or resume']];

// The shared HUD, for City's vehicle. Returns the pause state its Pause button keeps.
export function mountHud(system, name) {
  // Each is marked, so a check can tell what City hides from what it lacks.
  const hide = node => { node.hidden = true; node.dataset.worldHidden = ''; };
  // The page marks what only a boat uses; City has no compass either.
  for (const node of document.querySelectorAll('[data-boat], #showCompass')) hide(node);
  for (const node of document.querySelectorAll('#setup > :not(#environmentSettings), [data-ocean-environment], #showPlanetClouds')) hide(node);
  if (system === 'f16') $('environmentSettings').querySelector('.control-fields').prepend($('sky').closest('label'));
  document.querySelector('body > header h1').textContent = name;
  $('readout').textContent = 'Starting vehicle…';
  const controls = $('vehicleControls');
  for (const child of controls.children) child.hidden = true;
  const list = document.createElement('dl');
  list.id = 'cityKeys';
  controls.append(list);
  function mountKeys(entries) {
    list.replaceChildren();
    for (const [key, action] of entries) {
      list.append(Object.assign(document.createElement('dt'), {textContent: key}),
        Object.assign(document.createElement('dd'), {textContent: action}));
    }
  }
  mountKeys(keys);
  if (system === 'agibot') {
    controls.querySelector('.control-grid').hidden = false;
    $('cameraDepth').closest('label').hidden = false;
  }
  const lifetime = new AbortController();
  addEventListener('pagehide', () => lifetime.abort(), {once: true});
  const crtFilter = $('crtFilter');
  mountCrtFilter(crtFilter, $('crtOverlay'), {signal: lifetime.signal});
  const {openPanel,section} = mountWorldHud(lifetime.signal, system, {hidden:oceanOnly});
  const display = section('settings', 'Display', crtFilter.closest('label'));
  const musicRadio = createMusicRadio($('theme'));
  musicRadio.mount(lifetime.signal);
  const state = {paused: false, musicRadio, mountKeys, openPanel, section, display, signal: lifetime.signal};
  const paused = document.createElement('button');
  paused.className = 'simulation-paused';
  paused.textContent = 'Paused · ' + actions.pause.activeLabel + ' (' + actions.pause.key.slice(3) + ')';
  paused.hidden = true;
  document.body.append(paused);
  lifetime.signal.addEventListener('abort', () => paused.remove(), {once:true});
  function pause() {
    state.paused = !state.paused;
    paused.hidden = !state.paused;
    $('play').textContent = state.paused ? actions.pause.activeLabel : actions.pause.label;
  }
  $('play').onclick = paused.onclick = pause;
  addEventListener('keydown', event => {
    if (event.repeat || event.ctrlKey || event.altKey || event.metaKey || event.isComposing) return;
    if (event.code !== actions.pause.key && event.key.toUpperCase() !== actions.pause.key.slice(3)) return;
    if (event.target.closest?.('textarea, [contenteditable], input:not([type=checkbox]):not([type=range]), dialog')) return;
    event.preventDefault();
    pause();
  }, {signal:lifetime.signal});
  $('mainMenu').onclick = () => location.assign(carryRenderer(new URL(location.href), new URL('./', location.href)));
  $('resetSimulation').onclick = () => location.reload();
  document.querySelector('[data-about-ocean]').onclick = () => $('aboutOcean').showModal();
  return state;
}
