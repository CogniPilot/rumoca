import assert from 'node:assert/strict';
import {createRequire} from 'node:module';

const [address, mode] = process.argv.slice(2);
if (!address || (mode && mode !== '--core-only')) {
  throw Error('Usage: node packages/lab/check-empty-world.mjs SIM_URL [--core-only]');
}
const {chromium} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright-core');
const browser = await chromium.launch({
  executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE,
  args: (process.env.PLAYWRIGHT_CHROMIUM_ARGS ?? '').split(' ').filter(Boolean),
});
const base = new URL(address);
if (!mode) base.searchParams.set('empty','1');
const contextOptions = {ignoreHTTPSErrors: true};

async function starter(page) {
  const requests = [];
  const track = request => requests.push(new URL(request.url()));
  page.on('request', track);
  await page.goto(base.href);
  await page.waitForSelector('#view[data-ready="true"]');
  const native = await page.evaluate(() => document.body.hasAttribute('data-core-only') || document.body.hasAttribute('data-catalog'));
  if (native) await page.waitForFunction(() => document.body.dataset.renderer === 'modelica-webgpu');
  page.off('request', track);
  if (native) {
    assert(requests.some(url => url.pathname.endsWith('/rumoca_scene_bg.wasm')));
    assert(!requests.some(url => /\/vendor\/(three|gltf-loader)/i.test(url.pathname)), 'Native scene loaded Three.js');
  }
  // The ground grid's mesh comes from the scene runtime (assets/modelica-render), whichever renderer draws
  // the page (viewer/empty-world.mjs). Nothing else comes from outside the local shell.
  assert.ok(requests.every(url => url.origin === base.origin &&
    url.pathname.startsWith(base.pathname) && (!/\/(runtime|assets)\/|\.wasm$/.test(url.pathname) ||
      /\/assets\/modelica-render\/[^/]+$/.test(url.pathname))),
  'the starter uses only the local shell');
}

async function cameraAndGrid(page) {
  await starter(page);
  const canvas = page.locator('#view');
  const grid = () => page.screenshot({clip: {x: 250, y: 250, width: 400, height: 240}});
  const initial = await grid();
  await canvas.press('ArrowRight');
  assert.notDeepEqual(await grid(), initial, 'the camera orbits');
  const orbit = await grid();
  await canvas.press('Shift+ArrowRight');
  assert.notDeepEqual(await grid(), orbit, 'the camera pans');
  await page.getByRole('button', {name: 'Ground grid'}).click();
  assert.deepEqual(await grid(), initial, 'selecting the grid focuses the viewport');
  const spacing = page.getByRole('spinbutton', {name: 'Grid spacing (m)'});
  await spacing.fill('4');
  await spacing.press('Tab');
  assert.equal(await spacing.inputValue(), '4');
  assert.notDeepEqual(await grid(), initial, 'grid spacing changes in the viewport');
}

async function nativeScene(page) {
  const result = await page.evaluate(async coreOnly => {
    const starter = new URL(document.querySelector('script[src*="starter.mjs"]').src);
    const module = name => import(new URL(name + starter.search, starter).href);
    const T = await (await module('modelica-gltf.mjs')).sceneBindings();
    const canvas = document.createElement('canvas');
    const texture = new T.CanvasTexture(canvas);
    const sprite = new T.Sprite(new T.SpriteMaterial({map: texture}));
    sprite.userData.aircraftFlare = true;
    const group = new T.Group();
    group.add(sprite);
    const clone = group.clone();
    const [copy] = clone.children;
    const flare = copy !== sprite && copy.parent === clone && copy.isSprite && copy.userData.aircraftFlare
      && copy.material === sprite.material && copy.material.map === texture && texture.image === canvas;
    if (coreOnly) return {flare};

    // A physics overlay must draw the body frame before the first sample.
    const {inspectionLayer} = await module('scene-inspection.mjs');
    const controller = new AbortController();
    document.body.append(canvas);
    const layer = inspectionLayer(canvas, group, () => {}, controller.signal, 1);
    const overlay = canvas.nextElementSibling;
    const camera = new T.PerspectiveCamera(48, 2, .1, 100);
    camera.position.set(2, 2, 3);
    camera.lookAt(0, 0, 0);
    const colors = layers => {
      layer.configure(new Set(layers));
      layer.draw(camera, {}, {});
      const {data} = overlay.getContext('2d').getImageData(0, 0, overlay.width, overlay.height);
      const channels = new Set();
      for (let i = 0; i < data.length; i += 4) {
        if (data[i+3] <= 128) continue;
        const rgb = data.subarray(i, i+3);
        channels.add(rgb.indexOf(Math.max(...rgb)));
      }
      return channels.size;
    };
    const axes = colors(['physics','bodyAxes']), hidden = colors(['physics']);
    controller.abort();
    canvas.remove();
    return {flare, axes, hidden};
  }, mode === '--core-only');
  assert.equal(result.flare, true, 'a cloned aircraft flare keeps its sprite material and canvas texture');
  if (!mode) {
    assert.equal(result.axes, 3, 'all three body axes draw');
    assert.equal(result.hidden, 0, 'clearing Body axes clears the overlay');
  }
}

async function mobileExplorer() {
  const page = await browser.newPage({...contextOptions, viewport: {width: 390, height: 740}, isMobile: true, hasTouch: true});
  try {
    await starter(page);
    const explorer = page.locator('.model-explorer');
    const summary = explorer.locator('summary').first();
    assert.equal(await explorer.getAttribute('open'), null);
    await summary.tap();
    assert.ok((await explorer.boundingBox()).height <= 740 * .46);
    await page.getByRole('button', {name: 'Ground grid'}).tap();
    await summary.tap();
    await summary.tap();
    assert.equal(await page.getByRole('button', {name: 'Ground grid'}).getAttribute('aria-current'), 'true');
  } finally {
    await page.close();
  }
}

async function addModels(page) {
  for (let i = 1; i <= 2; i++) {
    await page.getByRole('button', {name: 'Add model'}).click();
    const picker = page.getByRole('dialog', {name: 'Add model'});
    await picker.locator('option').filter({hasText: 'Defender 110'}).waitFor({state: 'attached'});
    await picker.getByRole('button', {name: 'Add', exact: true}).click();
    const model = page.getByRole('button', {name: 'Defender 110 ' + i});
    await model.waitFor();
    assert.equal(await model.getAttribute('aria-current'), 'true');
    assert.equal(page.url(), base.href);
  }
  await page.getByRole('button', {name: 'Empty World', exact: true}).click();
  assert.match(await page.locator('.explorer-properties').innerText(), /Entities\s+2/);
}

// The one address a launcher starts a world at. Each names what was chosen there, and the renderer.
const started = address => url => url.href === new URL(address, base).href;
// The setup page with the Empty World chosen. The library's "Advanced setup" link opens it with menu=configure
// (viewer/launch-catalog.mjs).
const setup = new URL('./ocean.html?menu=configure&choose=empty', base).href;

// The setup page offers the Empty World with no entity, and starts it on the starter (viewer/world-hosts.json).
async function startEmptyWorld(page) {
  await page.goto(setup);
  await page.waitForSelector('#vehiclePicker[open]');
  await page.waitForFunction(() => document.getElementById('vehicleType').value === 'none');
  await Promise.all([page.waitForURL(started('./?empty=1&renderer=three')), page.click('#launchFleet')]);
  await page.waitForSelector('#view[data-ready="true"]');
}

async function drive(page) {
  await startEmptyWorld(page);

  // The starter's own link opens the library as the launcher (viewer/catalog-landing.mjs). There the Empty
  // World has no entity chosen either, and starts the Defender on the world's page.
  const launcher = url => url.pathname === new URL('../library/', base).pathname && url.searchParams.get('sim') === '1';
  await Promise.all([page.waitForURL(launcher), page.getByRole('link', {name: 'Choose world'}).click()]);
  await page.locator('a#nav-worlds').click();
  await page.locator('#cards button', {has: page.locator('strong', {hasText: /^Empty World$/})}).click();
  await page.waitForFunction(() => document.getElementById('vehicleType')?.value === 'none');
  await page.selectOption('#vehicleType', 'defender');
  const mesh = page.waitForResponse(response => response.url().endsWith('/defender-110.glb.gz') && response.ok());
  await Promise.all([page.waitForURL(started('./empty.html?system=defender&spawn=origin&renderer=three')), page.click('#launchFleet'), mesh]);
  await page.waitForFunction(() => Number(document.getElementById('readout').dataset.time) > .1);
  await page.getByText('Model Explorer', {exact: true}).click();
  await page.getByRole('button', {name: 'Defender 110'}).click();
  const power = page.getByRole('spinbutton', {name: 'Drive power limit'});
  const readout = page.locator('#readout');
  async function setPower(value) {
    await power.fill(value);
    await power.evaluate(input => input.blur());
    assert.equal(await power.inputValue(), value, 'the runtime readback matches the edit');
    assert.equal(await page.locator('.explorer-status').textContent(), 'Drive power limit updated.');
  }
  await setPower('0');
  const start = Number(await readout.getAttribute('data-time'));
  await page.keyboard.down('w');
  await page.waitForFunction(time => Number(document.getElementById('readout').dataset.time) > time + .6, start);
  await page.keyboard.up('w');
  assert.ok(Math.abs(Number(await readout.getAttribute('data-speed'))) < .02, 'the power limit stops acceleration');
  await setPower('1');
  await page.keyboard.down('w');
  await page.waitForFunction(() => Number(document.getElementById('readout').dataset.speed) > .5);
  await page.keyboard.up('w');
  await page.getByText('Other model parameters', {exact: true}).click();
  await page.getByText('system.initialState [21]', {exact: true}).waitFor();
}

async function unavailableCatalog(page) {
  await page.route('**/library/catalog.json', route => route.fulfill({status: 503}));
  await page.route('**/runtime/empty/manifest.json', route => route.fulfill({status: 404}));
  await starter(page);
  // The library has no launcher without its catalog. The setup page still starts the Empty World.
  await startEmptyWorld(page);
}

try {
  const page = await browser.newPage({...contextOptions, viewport: {width: 1100, height: 720}});
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await cameraAndGrid(page);
  await nativeScene(page);
  await mobileExplorer();
  if (mode === '--core-only') assert.equal(await page.locator('#worldPicker').isVisible(), false);
  else {
    await addModels(page);
    await drive(page);
    await unavailableCatalog(page);
  }
  assert.deepEqual(errors, []);
  console.log('Empty World passed on desktop and mobile' + (mode ? '.' : ', including shared launch and live Defender tuning.'));
} finally {
  await browser.close();
}
