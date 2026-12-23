const address = new URL(location.href);
const directOcean = ['agibot', 'boat', 'control', 'demo', 'fleet', 'join', 'menu', 'room', 'runtime', 'system', 'view'];
const ocean = new URL('./ocean.html', address);
ocean.search = address.search;
ocean.hash = address.hash;

if (!document.body.hasAttribute('data-core-only') && directOcean.some(key => address.searchParams.has(key))) {
  // Existing Ocean launch links and invitations still select the Ocean viewer.
  location.replace(ocean);
} else {
  ocean.searchParams.set('menu', '1');
  ocean.searchParams.set('choose', 'empty');
  document.getElementById('worldPicker').href = ocean.href;
  try {
    const {openEmptyWorld} = await import('./empty-world.mjs');
    await openEmptyWorld(document.getElementById('view'), document.getElementById('resetView'));
  } catch (error) {
    const status = document.getElementById('viewStatus');
    status.textContent = 'The Empty World needs WebGL 2. ' + error.message;
    status.hidden = false;
  }
}
