import {mountCrtFilter} from '../../crt-filter.mjs';
import {harborHud} from '../../harbor-hud.mjs';
import {createMusicRadio} from '../../music-radio.mjs';

const $ = id => document.getElementById(id);

// The parts of the shared HUD that belong to the Ocean's vessels and race,
// hidden in City. check-static holds City's HUD to Ocean's less these.
// Their controls, the harbor chart and the Ocean's settings are hidden too, as
// City has none of them yet.
export const oceanOnly = Object.freeze(['raceSidebar', 'hudRaceClock', 'hudRaceStatus', 'crewTrim', 'hobieQuickTrim', 'hobieTrimButton', 'hobieCockpit', 'dial',
  'harborMapButton', 'settings', 'showPlayerNames', 'fleetButton', 'wreckFlowLink', 'hudPlayers']);

// City's keys, shown under Controls in place of the Ocean vessels'.
const keys = [['W or ↑', 'Accelerate'], ['S or ↓', 'Brake'], ['A D or ← →', 'Steer'], ['Shift', 'Boost'], ['R', 'Reverse'], ['P', 'Pause or resume']];

// The shared HUD, for City's vehicle. Returns the pause state its Pause button keeps.
export function mountHud(system, name) {
  // Each is marked, so a check can tell what City hides from what it lacks.
  const hide = node => { node.hidden = true; node.dataset.worldHidden = ''; };
  for (const id of oceanOnly) hide($(id));
  // The page marks what only a boat uses; City has no compass either.
  for (const node of document.querySelectorAll('[data-boat], #showCompass')) hide(node);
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
  controls.append(crtFilter.closest('label'));
  mountCrtFilter(crtFilter, $('crtOverlay'), {signal: lifetime.signal});
  harborHud(lifetime.signal, 'car');
  const musicRadio = createMusicRadio($('theme'));
  musicRadio.mount(lifetime.signal);
  const state = {paused: false, musicRadio, mountKeys, signal: lifetime.signal};
  const pause = () => { state.paused = !state.paused; $('play').textContent = state.paused ? 'Resume' : 'Pause'; };
  $('play').onclick = pause;
  addEventListener('keydown', event => event.code === 'KeyP' && !event.repeat && !event.target.closest?.('input, textarea') && pause());
  $('mainMenu').onclick = () => location.assign('./');
  $('resetSimulation').onclick = () => location.reload();
  document.querySelector('[data-about-ocean]').onclick = () => $('aboutOcean').showModal();
  return state;
}
