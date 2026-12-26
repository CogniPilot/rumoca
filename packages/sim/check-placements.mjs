// Smoke-test the same catalog placements as the launcher. Capture the world and
// entity separately at the same camera pose so occluded geometry fails the test.
import assert from 'node:assert/strict';
import {createRequire} from 'node:module';
import {mkdir, writeFile} from 'node:fs/promises';

const [address, ...keys] = process.argv.slice(2);
if (!address) throw Error('Usage: node packages/sim/check-placements.mjs SIM_URL [WORLD ...]');
const base = new URL(address);
const catalog = await fetch(new URL('../library/catalog.json', base)).then(r => r.json());
const worlds = catalog.filter(m => m.kind === 'Worlds' && (!keys.length || keys.includes(m.key)));
const entities = catalog.filter(m => m.kind === 'Entities');
assert.ok(worlds.length && entities.length);
const {chromium} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright-core');
const browser = await chromium.launch({
  headless: !process.env.SHOW_BROWSER,
  executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE,
  args: ['--mute-audio', ...(process.env.PLAYWRIGHT_CHROMIUM_ARGS ?? '').split(' ').filter(Boolean)],
});
const out = process.env.PLACEMENT_SHOTS;
if (out) await mkdir(out, {recursive: true});

async function prepare({world, point}) {
  const T = await import('./vendor/three.module.mjs');
  const {addCatalogWorld, addCatalogEntity} = await import('./catalog-view.mjs');
  const {mountSceneCamera} = await import('./scene-camera.mjs');
  const scene = new T.Scene();
  const status = await addCatalogWorld(scene, world, point);
  if (status.grid) {
    const {groundGrid} = await import('./ground-grid.mjs');
    scene.add(groundGrid({size: 1024, color: '#2d4347',
      grid: {size: 512, spacing: 1, center: '#8bb9b5', color: '#445d60'}}, T.MeshBasicMaterial));
  } else if (!status.worldMeshes) throw Error('No scenery for ' + world.name);
  const width = 384, height = 240;
  const renderer = new T.WebGLRenderer();
  renderer.setSize(width, height);
  const canvas = renderer.domElement;
  const gl = renderer.getContext();
  const camera = new T.PerspectiveCamera(48, width / height, .05, 6000);
  const {signal} = new AbortController();
  const pane = mountSceneCamera(canvas, camera, {world: {label: world.name}, signal, redraw() {}});
  const mask = new T.Scene();
  mask.background = new T.Color(0);
  mask.overrideMaterial = new T.MeshBasicMaterial({side:T.DoubleSide});
  function draw(body, visible, view = scene) {
    body.visible = visible;
    renderer.render(view, camera);
    const data = new Uint8Array(width * height * 4);
    gl.readPixels(0, 0, width, height, gl.RGBA, gl.UNSIGNED_BYTE, data);
    return data;
  }
  window.renderPlacement = async ({entity, shot}) => {
    const target = await addCatalogEntity(scene, entity, world, point);
    pane.select(entity.name, target);
    pane.draw();
    const background = draw(target.body, false);
    const full = draw(target.body, true);
    let changed = 0;
    for (let i = 0; i < full.length; i += 4) {
      if (Math.abs(full[i] - background[i]) + Math.abs(full[i+1] - background[i+1]) +
          Math.abs(full[i+2] - background[i+2]) > 12) changed++;
    }
    const image = shot && canvas.toDataURL('image/png').split(',')[1];
    // Compare against the complete silhouette at this same pose and camera.
    mask.add(target.body);
    const silhouette = draw(target.body, true, mask);
    let projected = 0;
    for (let i = 0; i < silhouette.length; i += 4) if (silhouette[i]) projected++;
    target.body.removeFromParent();
    target.body.traverse(n => {
      n.geometry?.dispose();
      for (const material of [n.material].flat()) {
        material?.map?.dispose();
        material?.dispose();
      }
    });
    return {changed, projected, image};
  };
}

const failures = [];
async function check(world, point) {
  const page = await browser.newPage();
  page.on('pageerror', error => failures.push([world.key, error.message]));
  page.on('console', msg => {
    if (msg.type() === 'error') console.error(msg.text().slice(0, 140));
  });
  try {
    await page.goto(base.href);
    await page.waitForSelector('#view[data-ready="true"]');
    await page.evaluate(prepare, {world, point});
    for (const entity of entities) {
      const id = [world.key, point.id, entity.key].join('-');
      try {
        const {changed, projected, image} = await page.evaluate(args => window.renderPlacement(args), {entity, shot: !!out});
        if (image) await writeFile(out + '/' + id + '.png', Buffer.from(image, 'base64'));
        console.log(id, changed, 'of', projected, 'pixels');
        assert.ok(changed >= 100 && changed >= projected / 4, 'Entity hidden or poorly framed');
      } catch (error) {
        failures.push([id, error.message.split('\n')[0]]);
        console.error(id, error.message.slice(0, 190));
      }
    }
  } catch (error) {
    failures.push([world.key, point.id, error.message.slice(0, 200)]);
  } finally {
    await page.close();
  }
}

try {
  for (const world of worlds) {
    assert.ok(world.spawnPoints.length, world.name);
    for (const point of world.spawnPoints) await check(world, point);
  }
} finally {
  await browser.close();
}
console.log(worlds.length + ' worlds, ' + entities.length + ' entities, ' + failures.length + ' failures');
assert.deepEqual(failures, []);
