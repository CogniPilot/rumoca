import {rendererChoice, rendererMenu, setRenderer} from '../../renderer-choice.mjs';

const address = new URL(location.href);
if (document.body.dataset.modelicaEmpty === 'true') {
  const menu = rendererMenu(document.getElementById('sceneRenderer'), address);
  menu.addEventListener('change', event => {
    event.stopImmediatePropagation();
    setRenderer(address, menu.value);
    location.assign(address.href);
  }, {capture: true});
  if (rendererChoice(address) === 'modelica' && address.searchParams.get('system') === 'defender' && navigator.gpu) {
    await import('./empty-modelica.mjs');
  } else {
    await import('./city.mjs');
  }
} else {
  await import('./city.mjs');
}
