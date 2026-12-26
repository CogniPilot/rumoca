import assert from 'node:assert/strict';
import test from 'node:test';
import {renderers} from '../viewer/gui-launcher.mjs';
import {rendererChoice, setRenderer} from '../viewer/renderer-choice.mjs';
import {launchAddress} from '../viewer/worlds.mjs';
import {reportStartup} from '../viewer/world-hud.mjs';
import {cityPage, oceanPage, withVersion} from '../site.mjs';
import {fileURLToPath} from 'node:url';

const viewer = fileURLToPath(new URL('../viewer/', import.meta.url));

test('the launcher carries every renderer into another world without copying menu state', () => {
  const from = new URL('https://example.org/sim/ocean.html?menu=1&choose=city');
  assert.deepEqual(Object.keys(renderers), ['three', 'modelica', 'ray', 'bevy']);
  for (const mode of ['ray', 'bevy', 'three', 'modelica']) {
    setRenderer(from, mode);
    const to = new URL(launchAddress('city', 'defender', 'street', null, from.href));
    assert.equal(rendererChoice(to), mode);
    assert.equal(to.searchParams.get('method'), ({ray: 'ray', modelica: 'raster'})[mode] ?? null);
    assert.equal(to.searchParams.get('system'), 'defender');
    assert.equal(to.searchParams.get('spawn'), 'street');
    assert.equal(to.searchParams.has('menu'), false);
  }
});

test('legacy renderer links work and unrecognized renderer names use the host default', () => {
  const read = query => rendererChoice(new URL('https://example.org/?' + query));
  assert.equal(read('renderer=modelica&method=ray'), 'ray');
  assert.equal(read('renderer=raytrace'), 'ray');
  assert.equal(read('renderer=modelica'), 'modelica');
  assert.equal(read('renderer=three&method=ray'), 'three');
  assert.equal(read('renderer=__proto__'), 'three');
});

test('generated pages retain renderer and loading controls for older cached clients', async () => {
  for (const world of ['ocean', 'empty', 'city', 'indianapolis', 'purdue-airport']) {
    const body = world === 'ocean' ? await oceanPage(viewer) : await cityPage(viewer, world);
    const html = withVersion(world + '.html', body, 'test');
    assert.match(html, /id="sceneRenderer">[^\n]*value="modelica"/);
    assert.match(html, /id="startupPercent"/);
    assert.match(html, /<script type="module" src="[^"]+\.mjs\?v=test"/);
  }
});

test('startup works with a cached page without the optional percentage label', t => {
  const elements = {startupProgress: {value: 0}, startupStatus: {}};
  globalThis.document = {getElementById: id => elements[id] ?? null};
  t.after(() => { delete globalThis.document; });
  reportStartup('Loading scene', .5);
  reportStartup('Late result', .3);
  assert.equal(elements.startupProgress.value, .5);
  assert.equal(elements.startupStatus.textContent, 'Loading scene');
});
