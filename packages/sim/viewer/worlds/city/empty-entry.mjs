const address = new URL(location.href);
if (document.body.dataset.modelicaEmpty === 'true') {
  const menu = document.getElementById('sceneRenderer');
  menu.addEventListener('change', event => {
    event.stopImmediatePropagation();
    address.searchParams.set('renderer', menu.value);
    location.assign(address.href);
  }, {capture: true});
  if (address.searchParams.get('renderer') === 'modelica') {
    await import('./empty-modelica.mjs');
  } else {
    await import('./city.mjs');
  }
} else {
  await import('./city.mjs');
}
